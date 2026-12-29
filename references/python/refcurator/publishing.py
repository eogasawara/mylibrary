"""Etapas finais: pacote Zotero, atualização transacional dos arquivos e promoção."""
from __future__ import annotations

from collections import defaultdict
from pathlib import Path
import difflib
import json
import re
import shutil
import unicodedata

from . import bib, latex
from .bib import CuratorError, Index
from .storage import Workspace, apply_files, atomic, digest, json_read, json_write, now
from .workflow import canonical, require_valid, curation_signature, curation_context

CATEGORIES = ("Dados", "Aprendizado", "Deteccao", "Visualizacao", "Pesquisa", "Livros", "Outros")
TRANSLATOR = "9cb70025-a888-4a29-a210-93ec52da40d4"


def identity(entry):
    return {"title": bib.normal(entry["title"]), "doi": bib.doi(entry.get("doi", "")),
            "year": bib.year(entry), "authors": sorted(bib.authors(entry)), "book": entry.get("ENTRYTYPE") == "book",
            "edition": bib.normal(entry.get("edition", ""))}


def zotero_package(directory: Path, groups: list[dict], library: int, parent: str, collection: str,
                   *, translator=TRANSLATOR, allow_versions=False, collection_by_group=None, state_guard=None, prerequisite=None):
    if library < 1 or not collection.strip():
        raise CuratorError("Informe uma biblioteca Zotero e um nome de coleção válidos")
    directory.mkdir(parents=True, exist_ok=True)
    payload_groups = []
    for group in groups:
        clean = {k: v for k, v in group["entry"].items() if k not in {"file", "attachments", "pdf", "localfile"}}
        payload_groups.append({"id": group["id"], "references": group["references"], "identity": identity(clean),
                               "bib": bib.dumps([clean]), "collection": collection_by_group.get(group["id"], collection) if collection_by_group else collection})
    payload = {"schema": 1, "libraryID": library, "parent": parent, "collection": collection,
               "translator": translator, "allowVersions": allow_versions, "groups": payload_groups,
               "outputDirectory": str(directory.resolve()), "stateGuard": state_guard, "prerequisite": prerequisite}
    json_write(directory / "pacote.json", payload)
    template = Path(__file__).with_name("zotero.js").read_text(encoding="utf-8")
    script = template.replace("__PAYLOAD_PATH__", json.dumps(str((directory / "pacote.json").resolve())))
    atomic(directory / "aplicar.js", script)
    loader = "return await eval(await Zotero.File.getContentsAsync(" + json.dumps(str((directory / "aplicar.js").resolve())) + "));"
    atomic(directory / "executar_no_zotero.txt", loader + "\n")
    atomic(directory / "LEIA-ME.md", "# Aplicar no Zotero\n\n"
           "O pacote está pronto; ele ainda não foi aplicado. Abra Ferramentas > Desenvolvedor > Executar JavaScript, "
           "habilite o modo assíncrono e cole executar_no_zotero.txt. O Zotero fará a escrita por sua própria API.\n\n"
           "O script confere a biblioteca, procura itens existentes, interrompe ambiguidades antes de criar itens, "
           "associa os itens à coleção e importa somente os novos. Não altera metadados dos itens já existentes. "
           "Cada operação confirmada é registrada para retomada. Ao terminar, exporta references.zotero.bib "
           "pelo tradutor BibTeX selecionado. Não execute a etapa LaTeX antes dessa exportação.\n\n"
           "A execução é local e pode posteriormente ser sincronizada pelas configurações normais do Zotero. "
           "Teste primeiro com uma biblioteca de teste. Se a aplicação parar após operações parciais, consulte resultado.json; "
           "a repetição revalida os itens existentes em vez de importá-los novamente.\n")
    return payload


def prepare_zotero(work: Workspace, library: int, parent: str, collection: str | None,
                   translator=TRANSLATOR, allow_versions=False):
    state = work.load()
    require_valid(work, state)
    directory = work.root / "08_zotero"
    groups = canonical(state)
    payload = zotero_package(directory, groups, library, parent, collection or work.project.name,
                            translator=translator, allow_versions=allow_versions,
                            state_guard={"path": str(work.path), "context": curation_context(state)})
    atomic(directory / "references.conciliado.bib", bib.dumps([g["entry"] for g in groups]))
    json_write(directory / "origem.json", {"revision": state["revision"], "state_sha256": digest(work.path),
                                          "curation_signature": curation_signature(state)})
    return {"groups": len(groups), "references": len(state["references"]), "libraryID": library,
            "parent": parent, "collection": payload["collection"], "loader": str(directory / "executar_no_zotero.txt"), "applied": False}


def key_mapping(state: dict, exported: list[dict]):
    index = Index([{"entry": e} for e in exported])
    mapping, selected = {}, {}
    groups = canonical(state)
    group_keys = {}
    for group in groups:
        match = index.match(group["entry"])
        if match["status"] != "matched":
            raise CuratorError(f"Exportação não identifica unicamente {group['entry']['title']}: {match['method']}")
        entry = exported[match["candidates"][0]]
        group_keys[group["id"]] = entry["ID"]
        for refid in group["references"]:
            selected[refid] = entry
    # Dois grupos não conciliados não podem ser silenciosamente fundidos na exportação.
    if len(set(group_keys.values())) != len(groups):
        raise CuratorError("Dois registros finais foram associados à mesma entrada exportada; concilie explicitamente")
    for reference in state["references"]:
        mapping[reference["original"]["ID"]] = selected[reference["id"]]["ID"]
    return mapping, list({e["ID"]: e for e in selected.values()}.values())


def latex_plan(work: Workspace, exported_path: Path, main: Path | None = None):
    state = work.load()
    require_valid(work, state)
    origin_path = work.root / "08_zotero/origem.json"
    if exported_path.resolve().is_relative_to((work.root / "08_zotero").resolve()) and origin_path.exists():
        if json_read(origin_path)["curation_signature"] != curation_signature(state):
            raise CuratorError("A curadoria mudou após a etapa 08; gere e execute um novo pacote Zotero")
    if state.get("latex_application"):
        raise CuratorError("Esta rodada já atualizou o artigo. Inicie outra --trabalho para uma nova rodada.")
    main = main or (Path(state["main"]) if state.get("main") else None)
    if not main:
        raise CuratorError("Informe --main para resolver o artigo e seus includes")
    main = work.inside(main)
    keys, files = latex.literal_keys(work.project, main)
    exported = bib.read(exported_path)
    mapping, final = key_mapping(state, exported)
    unknown = keys - mapping.keys()
    if unknown:
        raise CuratorError("Citações sem mapa: " + ", ".join(sorted(unknown)))
    changes, diffs = [], []
    directory = work.root / "09_latex"
    directory.mkdir(exist_ok=True)
    for path in files:
        original = latex.read(path)
        updated = latex.replace_citations(original, mapping)
        after_keys = {k for c in latex.citations(updated) for k in c.keys if k != "*"}
        if not after_keys <= {e["ID"] for e in final}:
            raise CuratorError(f"Citação não resolvida após substituição: {path}")
        if updated != original:
            relative = path.relative_to(work.project)
            preview = directory / "previa" / relative
            atomic(preview, updated)
            changes.append({"path": str(path), "preview": str(preview), "before": digest(path), "after": digest(preview)})
            diffs.extend(difflib.unified_diff(original.splitlines(keepends=True), updated.splitlines(keepends=True),
                                             fromfile=str(relative), tofile=str(relative)))
    bib_path = Path(state["input"]["path"])
    if digest(bib_path) != state["input"]["sha256"]:
        raise CuratorError("O BIB do projeto mudou desde 01-preparar; nenhuma alteração aplicada")
    preview_bib = directory / "previa" / bib_path.relative_to(work.project)
    atomic(preview_bib, bib.dumps(final))
    changes.append({"path": str(bib_path), "preview": str(preview_bib), "before": digest(bib_path), "after": digest(preview_bib)})
    diffs.extend(difflib.unified_diff(bib_path.read_text(encoding="utf-8-sig").splitlines(keepends=True),
                                    preview_bib.read_text(encoding="utf-8").splitlines(keepends=True), fromfile=bib_path.name, tofile=bib_path.name))
    plan = {"revision": state["revision"], "state_sha256": digest(work.path), "export": str(exported_path.resolve()),
            "export_sha256": digest(exported_path), "mapping": mapping, "changes": changes, "created": now()}
    json_write(directory / "plano.json", plan)
    atomic(directory / "alteracoes.diff", "".join(diffs))
    json_write(directory / "mapa_chaves.json", mapping)
    return {"apply": False, "mapped_keys": len(mapping), "files": len(changes), "diff": str(directory / "alteracoes.diff")}


def latex_apply(work: Workspace):
    state = work.load()
    directory = work.root / "09_latex"
    plan = json_read(directory / "plano.json")
    if digest(work.path) != plan["state_sha256"] or digest(Path(plan["export"])) != plan["export_sha256"]:
        raise CuratorError("Plano obsoleto: estado ou exportação mudou. Gere outra prévia.")
    changes, expected = {}, {}
    for row in plan["changes"]:
        path = work.inside(Path(row["path"]))
        preview = Path(row["preview"]).resolve()
        if not preview.is_relative_to(directory.resolve()) or digest(preview) != row["after"]:
            raise CuratorError("Arquivo de prévia alterado ou fora da área de trabalho")
        changes[path] = preview.read_bytes()
        expected[path] = row["before"]
    backup = directory / "backup_aplicacao"
    apply_files(changes, expected, backup)
    state["latex_application"] = {"mapping": plan["mapping"], "backup": str(backup), "export": plan["export"], "at": now()}
    work.save(state, "09-latex-aplicar")
    json_write(directory / "CONCLUIDO.json", {"files": len(changes), "backup": str(backup), "mapped_keys": len(plan["mapping"])})
    return {"apply": True, "files": len(changes), "backup": str(backup)}


def promote_plan(work: Workspace, archive: Path, selection: Path | None, *, library=2):
    state = work.load()
    require_valid(work, state)
    directory = work.root / "10_global"
    directory.mkdir(exist_ok=True)
    if not selection:
        path = directory / "selecoes.modelo.json"
        json_write(path, [{"id": r["id"], "titulo": bib.plain(r["working"]["title"]), "promover": False, "categoria": None, "pdf": None}
                          for r in state["references"]])
        return {"template": str(path), "apply": False}
    archive = archive.resolve()
    targets = {c: archive / f"{c}.bib" for c in CATEGORIES}
    for path in targets.values():
        if not path.is_file():
            raise CuratorError(f"BIB temático ausente: {path}")
    records = [{"entry": e, "source": c} for c, path in targets.items() for e in bib.read(path)]
    index = Index(records)
    refs = {r["id"]: r for r in state["references"]}
    exported_path = work.root / "08_zotero/references.zotero.bib"
    if not exported_path.is_file():
        raise CuratorError("Conclua a exportação real da etapa 08 antes de promover para a base global")
    origin_path = work.root / "08_zotero/origem.json"
    if origin_path.exists() and json_read(origin_path)["curation_signature"] != curation_signature(state):
        raise CuratorError("A curadoria mudou após a exportação do Zotero")
    _, exported = key_mapping(state, bib.read(exported_path))
    exported_index = Index([{"entry": e} for e in exported])
    selected, per_category, groups, group_categories, seen = [], defaultdict(list), [], {}, set()
    copies, reserved = [], {c: {p.name.casefold() for p in (archive / c).glob("*.pdf")} for c in CATEGORIES}
    global_keys = {r["entry"]["ID"] for r in records}
    for choice in json_read(selection):
        if not choice.get("promover"):
            continue
        refid, category = choice["id"], choice.get("categoria")
        if refid in seen or refid not in refs or category not in CATEGORIES:
            raise CuratorError("Seleção repetida, referência desconhecida ou categoria inválida")
        seen.add(refid)
        reference = refs[refid]
        match = exported_index.match(reference["working"])
        if match["status"] != "matched":
            raise CuratorError("Exportação não identifica unicamente a referência a promover")
        entry = exported[match["candidates"][0]]
        global_match = index.match(entry)
        if global_match["status"] == "ambiguous":
            raise CuratorError("Conflito na base global: " + entry["title"])
        if global_match["status"] == "matched":
            existing = records[global_match["candidates"][0]]
            if existing["source"] != category:
                raise CuratorError(f"Referência já está em {existing['source']}; mudança de categoria precisa ser explícita fora da promoção")
            selected.append({"id": refid, "category": category, "status": "already_global"})
        else:
            if entry["ID"] in global_keys:
                raise CuratorError("Chave já usada por outra obra na base global: " + entry["ID"])
            global_keys.add(entry["ID"])
            per_category[category].append(entry)
            selected.append({"id": refid, "category": category, "status": "new_global"})
        group = {"id": refid, "references": [refid], "entry": entry}
        groups.append(group)
        group_categories[refid] = category
        if choice.get("pdf"):
            origin = Path(choice["pdf"])
            if not origin.is_absolute():
                origin = work.project / origin
            origin = origin.resolve()
            if not origin.is_file() or origin.suffix.lower() != ".pdf":
                raise CuratorError(f"PDF escolhido inválido: {origin}")
            with origin.open("rb") as stream:
                if stream.read(5) != b"%PDF-":
                    raise CuratorError(f"PDF escolhido inválido: {origin}")
            content_hash = digest(origin)
            existing = [p for p in (archive / category).glob("*.pdf") if p.stat().st_size == origin.stat().st_size and digest(p) == content_hash]
            if not existing and not any(p["sha256"] == content_hash and Path(p["target"]).parent == archive / category for p in copies):
                title = bib.plain(entry["title"]).replace("κ", "Kappa")
                for symbol, word in {"+": " Plus ", "&": " And ", "%": " Percent "}.items():
                    title = title.replace(symbol, word)
                title = unicodedata.normalize("NFKD", title)
                if any(c.isalpha() and ord(c) > 127 for c in title):
                    raise CuratorError("Título do PDF exige transliteração explícita")
                base = "".join(w[:1].upper() + w[1:] for w in re.findall("[A-Za-z0-9]+", title.encode("ascii", "ignore").decode()))
                name, counter = base + ".pdf", 1
                while name.casefold() in reserved[category]:
                    name = base + content_hash[:8].upper() + str(counter) + ".pdf"
                    counter += 1
                target = archive / category / name
                if len(str(target)) > 245:
                    raise CuratorError("Nome de PDF muito longo; escolha um nome em revisão manual")
                reserved[category].add(name.casefold())
                copies.append({"source": str(origin), "target": str(target), "sha256": content_hash})
    changes = []
    for category, entries in per_category.items():
        path = targets[category]
        original = path.read_bytes().decode("utf-8-sig")
        preview = directory / "previa" / path.name
        atomic(preview, original.rstrip() + "\n\n" + bib.dumps(entries))
        changes.append({"path": str(path), "preview": str(preview), "before": digest(path), "after": digest(preview)})
    plan = {"state_sha256": digest(work.path), "archive": str(archive), "changes": changes, "selected": selected, "copies": copies,
            "archive_before": {str(path): digest(path) for path in targets.values()},
            "selection": str(selection.resolve()), "selection_sha256": digest(selection),
            "export": str(exported_path), "export_sha256": digest(exported_path), "created": now()}
    json_write(directory / "plano.json", plan)
    if groups:
        zotero_package(directory / "zotero", groups, library, "", "global", collection_by_group=group_categories,
                       state_guard={"path": str(work.path), "context": curation_context(state)},
                       prerequisite=str(directory / "CONCLUIDO.json"))
    return {"new": sum(len(es) for es in per_category.values()), "already_global": sum(s["status"] == "already_global" for s in selected),
            "pdfs_to_copy": len(copies), "apply": False, "plan": str(directory / "plano.json")}


def promote_apply(work: Workspace):
    directory = work.root / "10_global"
    plan = json_read(directory / "plano.json")
    if digest(work.path) != plan["state_sha256"]:
        raise CuratorError("Estado mudou desde a prévia da promoção")
    for name, fingerprint in plan["archive_before"].items():
        if digest(Path(name)) != fingerprint:
            raise CuratorError("Um BIB temático mudou; gere nova prévia da promoção")
    if digest(Path(plan["export"])) != plan["export_sha256"] or digest(Path(plan["selection"])) != plan["selection_sha256"]:
        raise CuratorError("Exportação ou seleção mudou desde a prévia da promoção")
    archive = Path(plan["archive"]).resolve()
    for row in plan.get("copies", []):
        source, target = Path(row["source"]), Path(row["target"]).resolve()
        if target.parent not in {archive / c for c in CATEGORIES} or target.exists() or digest(source) != row["sha256"]:
            raise CuratorError("Origem de PDF mudou, destino existe ou destino fora da categoria")
    changes, expected = {}, {}
    for row in plan["changes"]:
        path = Path(row["path"]).resolve()
        if path.parent != archive or path.name not in {f"{c}.bib" for c in CATEGORIES}:
            raise CuratorError("Destino fora dos sete BIBs temáticos")
        preview = Path(row["preview"]).resolve()
        if not preview.is_relative_to(directory.resolve()) or digest(preview) != row["after"]:
            raise CuratorError("Prévia de promoção alterada")
        changes[path], expected[path] = preview.read_bytes(), row["before"]
    copied = []
    try:
        for row in plan.get("copies", []):
            source, target = Path(row["source"]), Path(row["target"])
            target.parent.mkdir(exist_ok=True)
            with source.open("rb") as input_stream, target.open("xb") as output_stream:
                shutil.copyfileobj(input_stream, output_stream)
            copied.append(row)
            if digest(target) != row["sha256"]:
                raise CuratorError("Hash da cópia de PDF divergente")
        if changes:
            apply_files(changes, expected, directory / "backup_aplicacao")
    except Exception:
        for row in copied:
            target = Path(row["target"])
            if target.is_file() and digest(target) == row["sha256"]:
                target.unlink()
        raise
    result = {"apply": True, "files": len(changes), "pdfs_copied": len(copied), "zotero_pending": bool(plan["selected"])}
    json_write(directory / "CONCLUIDO.json", result)
    return result
