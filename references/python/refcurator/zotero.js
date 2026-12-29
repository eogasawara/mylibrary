// Executar no próprio Zotero, em Ferramentas > Desenvolvedor > Executar JavaScript.
// Dados são JSON; nenhum campo bibliográfico é avaliado como código.
(async function () {
  const payloadPath = __PAYLOAD_PATH__;
  const plan = JSON.parse(await Zotero.File.getContentsAsync(payloadPath));
  if (plan.schema !== 1) throw new Error("Pacote desconhecido");
  if (plan.prerequisite) {
    const prerequisite = JSON.parse(await Zotero.File.getContentsAsync(plan.prerequisite));
    if (prerequisite.apply !== true) throw new Error("A promoção dos BIBs ainda não foi aplicada");
  }
  const stable = value => JSON.stringify(value, function (_key, v) {
    if (v && typeof v === "object" && !Array.isArray(v)) return Object.fromEntries(Object.keys(v).sort().map(k => [k, v[k]]));
    return v;
  });
  if (plan.stateGuard) {
    const current = JSON.parse(await Zotero.File.getContentsAsync(plan.stateGuard.path));
    const context = current.references.map(r => ({id: r.id, status: r.status, working: r.working}));
    if (stable(context) !== stable(plan.stateGuard.context)) throw new Error("A curadoria mudou; gere um novo pacote 08/10");
  }
  const library = Zotero.Libraries.get(plan.libraryID);
  if (!library || !library.editable) throw new Error("Biblioteca não existe ou não permite edição");
  const separator = plan.outputDirectory.includes("\\") ? "\\" : "/";
  const path = name => plan.outputDirectory + separator + name;
  const norm = value => String(value || "").normalize("NFKD").toLowerCase().replace(/κ/g, "kappa").replace(/[^\p{L}\p{N}]/gu, "");
  const doi = value => String(value || "").toLowerCase().trim().replace(/^(https?:\/\/(dx\.)?doi\.org\/|doi:\s*)/, "").replace(/[.,;]+$/, "");
  const year = value => (String(value || "").match(/\b(?:1[5-9]|20|21)\d{2}\b/) || [""])[0];
  const identity = item => ({title: norm(item.getField("title")), doi: doi(item.getField("DOI")),
    year: year(item.getField("date")), authors: item.getCreators().map(c => norm(c.lastName)),
    book: item.itemTypeID === Zotero.ItemTypes.getID("book"), edition: norm(item.getField("edition"))});
  const compatible = (a, b) => {
    if (a.title !== b.title) return false;
    if (a.doi && b.doi && a.doi !== b.doi) return false;
    if (a.authors.length && b.authors.length && !a.authors.some(n => b.authors.includes(n))) return false;
    if (a.book || b.book) {
      if (a.year && b.year && a.year !== b.year) return false;
      if (a.edition && b.edition && a.edition !== b.edition) return false;
    } else if (!(a.doi && a.doi === b.doi) && a.year && b.year && a.year !== b.year) return false;
    return true;
  };
  const search = new Zotero.Search();
  search.libraryID = plan.libraryID;
  search.addCondition("noChildren", "true");
  const existing = (await Zotero.Items.getAsync(await search.search())).filter(i => i.isRegularItem() && !i.deleted);
  const prepared = [];
  // Preflight completo: nenhuma coleção/item é criado antes de conferir ambiguidades.
  for (const group of plan.groups) {
    const candidates = existing.filter(item => compatible(group.identity, identity(item)));
    if (candidates.length > 1) throw new Error("Itens duplicados na biblioteca de destino: " + group.identity.title);
    if (!candidates.length && !plan.allowVersions && existing.some(item => {
      const other = identity(item);
      return other.title === group.identity.title || (other.doi && other.doi === group.identity.doi);
    })) throw new Error("Há uma versão/edição ou metadados conflitantes no Zotero: " + group.identity.title);
    prepared.push({group, item: candidates[0] || null});
  }
  let collections = await Zotero.Collections.getByLibrary(plan.libraryID);
  const result = {status: "iniciado", libraryID: plan.libraryID, libraryName: library.name,
    entries: [], createdCollections: [], imported: 0, reused: 0};
  const checkpoint = async () => Zotero.File.putContentsAsync(path("resultado.json"), JSON.stringify(result, null, 2));
  await checkpoint();
  const ensureCollection = async (name, parentID) => {
    const matches = collections.filter(c => c.name === name && (c.parentID || false) === (parentID || false));
    if (matches.length > 1) throw new Error("Coleção ambígua: " + name);
    if (matches.length) return matches[0];
    const collection = new Zotero.Collection();
    collection.libraryID = plan.libraryID;
    collection.name = name;
    if (parentID) collection.parentID = parentID;
    await collection.saveTx();
    collections.push(collection);
    result.createdCollections.push({id: collection.id, key: collection.key, name});
    await checkpoint();
    return collection;
  };
  try {
    let parentID = false;
    for (const name of plan.parent.split("/").filter(Boolean)) parentID = (await ensureCollection(name, parentID)).id;
    const targetCollections = new Map();
    for (const group of plan.groups) {
      if (!targetCollections.has(group.collection)) targetCollections.set(group.collection, await ensureCollection(group.collection, parentID));
    }
    for (const row of prepared) {
      const target = targetCollections.get(row.group.collection);
      let item = row.item;
      if (!item) {
        // Uma referência por importação mantém a associação com seu ID de acompanhamento.
        const importer = new Zotero.Translate.Import();
        importer.setString(row.group.bib);
        importer.setTranslator(plan.translator);
        const saved = await importer.translate({libraryID: plan.libraryID, collections: [target.id]});
        const regular = saved.filter(i => i.isRegularItem());
        if (regular.length !== 1) throw new Error("A importação não retornou um único item: " + row.group.id);
        item = regular[0];
        result.imported++;
        if (!compatible(row.group.identity, identity(item))) throw new Error("Metadados importados divergiram do pacote: " + row.group.id);
      } else {
        result.reused++;
      }
      if (!item.getCollections().includes(target.id)) {
        item.addToCollection(target.id);
        await item.saveTx({skipDateModifiedUpdate: true});
      }
      result.entries.push({id: row.group.id, referenceIDs: row.group.references, itemKey: item.key,
        collectionKey: target.key, itemID: item.id});
      row.item = item;
      await checkpoint();
    }
    const exporter = new Zotero.Translate.Export();
    exporter.setItems([...new Map(prepared.map(r => [r.item.id, r.item])).values()]);
    exporter.setTranslator(plan.translator);
    exporter.setDisplayOptions({exportNotes: false, exportFileData: false, exportCharset: "UTF-8"});
    await exporter.translate();
    await Zotero.File.putContentsAsync(path("references.zotero.bib"), exporter.string);
    result.status = "concluido";
    await checkpoint();
    return JSON.stringify({status: result.status, library: library.name, imported: result.imported,
      reused: result.reused, export: path("references.zotero.bib")}, null, 2);
  } catch (error) {
    result.status = "interrompido";
    result.error = String(error);
    await checkpoint();
    throw error;
  }
})()
