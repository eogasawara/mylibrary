// Simulação isolada. Opcional: node references/tests/test_zotero.cjs
// O fluxo Python e o JavaScript executado dentro do Zotero não precisam de Node.
async function runTests(source) {
  const assert = (condition, message) => { if (!condition) throw new Error(message); };
  const code = source.replace('__PAYLOAD_PATH__', JSON.stringify('payload.json'));
  const invoke = new Function('Zotero', 'return (\n' + code + '\n)');
  function fixture() {
    const files = new Map(), collections = [], items = [], stats = {imports: 0, creates: 0};
    const makeItem = (id, title, d) => ({
      id, key: 'ITEM' + id, libraryID: 1, itemTypeID: 1, deleted: false, title, d, sets: [],
      isRegularItem() { return true; }, getCreators() { return [{lastName: 'Smith'}]; },
      getField(f) { return {title: this.title, DOI: this.d, date: '2020', edition: ''}[f] || ''; },
      getCollections() { return [...this.sets]; }, addToCollection(c) { this.sets.push(c); }, async saveTx() {}
    });
    items.push(makeItem(1, 'Work A', '10.1234/a'));
    const plan = {
      schema: 1, libraryID: 1, parent: 'papers', collection: 'project', translator: 'BibTeX',
      outputDirectory: 'C:\\test', allowVersions: false, stateGuard: null,
      groups: ['a', 'b'].map(letter => ({id: letter, references: [letter], collection: 'project',
        identity: {title: 'work' + letter, doi: '10.1234/' + letter, year: '2020', authors: ['smith'], book: false, edition: ''},
        bib: JSON.stringify({title: 'Work ' + letter.toUpperCase(), doi: '10.1234/' + letter})}))
    };
    const Zotero = {
      Libraries: {get: () => ({editable: true, name: 'Test'})}, ItemTypes: {getID: () => 2},
      Search: class { addCondition() {} async search() { return items.map(i => i.id); } },
      Items: {getAsync: async ids => ids.map(id => items.find(i => i.id === id))},
      Collections: {getByLibrary: () => [...collections]},
      Collection: class {
        async saveTx() { this.id = collections.length + 1; this.key = 'COLL' + this.id; collections.push(this); stats.creates++; }
      },
      File: {
        getContentsAsync: async path => path === 'payload.json' ? JSON.stringify(plan) : (files.get(path) || '{}'),
        putContentsAsync: async (path, text) => files.set(path, text)
      },
      Translate: {
        Import: class {
          setString(s) { this.s = s; } setTranslator() {}
          async translate() {
            const r = JSON.parse(this.s), item = makeItem(items.length + 1, r.title, r.doi);
            items.push(item); stats.imports++; return [item];
          }
        },
        Export: class {
          setItems(items) { this.items = items; } setTranslator() {} setDisplayOptions() {}
          async translate() { this.string = '@article{zotero_key,title={Export}}'; }
        }
      }
    };
    return {Zotero, plan, files, items, collections, stats};
  }
  const good = fixture();
  const first = JSON.parse(await invoke(good.Zotero)), second = JSON.parse(await invoke(good.Zotero));
  assert(first.imported === 1 && first.reused === 1, 'Primeira execução deve reutilizar um e importar um');
  assert(second.imported === 0 && second.reused === 2 && good.items.length === 2, 'Retomada não pode duplicar itens');
  const conflict = fixture(); conflict.items[0].title = 'Conflicting title';
  let blocked = false;
  try { await invoke(conflict.Zotero); } catch (_) { blocked = true; }
  assert(blocked && !conflict.stats.imports && !conflict.stats.creates, 'Conflito deve bloquear antes da escrita');
  const stale = fixture(); stale.plan.stateGuard = {path: 'state', context: [{id: 'changed'}]};
  stale.files.set('state', JSON.stringify({references: []}));
  let staleBlocked = false;
  try { await invoke(stale.Zotero); } catch (_) { staleBlocked = true; }
  assert(staleBlocked && !stale.stats.imports && !stale.stats.creates, 'Pacote obsoleto deve bloquear antes da escrita');
  const premature = fixture(); premature.plan.prerequisite = 'missing-promotion';
  let prerequisiteBlocked = false;
  try { await invoke(premature.Zotero); } catch (_) { prerequisiteBlocked = true; }
  assert(prerequisiteBlocked && !premature.stats.imports && !premature.stats.creates, 'Promoção precisa ser aplicada primeiro');
  return {first, second, conflictBlocked: blocked, staleBlocked, prerequisiteBlocked, realItemsModified: 0};
}
module.exports = runTests;
if (typeof require !== 'undefined' && require.main === module) {
  const fs = require('node:fs'), path = require('node:path');
  runTests(fs.readFileSync(path.join(__dirname, '../python/refcurator/zotero.js'), 'utf8'))
    .then(result => console.log(JSON.stringify(result, null, 2)))
    .catch(error => { console.error(error); process.exitCode = 1; });
}
