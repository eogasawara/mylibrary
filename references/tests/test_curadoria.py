"""Regressões de identidade, precedência, retomada e integridade de arquivos reais."""
from __future__ import annotations

from contextlib import redirect_stdout, redirect_stderr
from pathlib import Path
import io
import json
import sqlite3
import tempfile
import unittest

from refcurator import bib, latex, publishing as pub, utilities, workflow as flow
from refcurator.cli import main
from refcurator.storage import Workspace, digest, json_read, json_write


def entry(key="old", title="A Study of Data", doi="10.1234/example", author="Smith, John", year="2020", **fields):
    return {"ID": key, "ENTRYTYPE": "article", "title": title, "doi": doi, "author": author, "year": year, **fields}


class TempCase(unittest.TestCase):
    def setUp(self):
        self.temporary = tempfile.TemporaryDirectory()
        self.root = Path(self.temporary.name)

    def tearDown(self):
        self.temporary.cleanup()

    def write_bib(self, path, entries):
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(bib.dumps(entries), encoding="utf-8")
        return path

    def project(self, entries=None, text=r"\cite{old}"):
        project = self.root / "project"
        project.mkdir()
        self.write_bib(project / "references.bib", entries or [entry()])
        (project / "main.tex").write_bytes(text.encode("utf-8"))
        work = Workspace(project)
        flow.prepare(work, project / "references.bib", project / "main.tex", [])
        return work

    def ready(self, work):
        state = work.load()
        for r in state["references"]:
            flow.adopt(r, {"entry": r["working"], "source": "manual test"}, "curated_manual", "conferido")
        work.save(state, "test-curated")
        return state


class BibTests(TempCase):
    def test_nested_braces_latex_and_quotes(self):
        text = '@string{pub = "Publisher"}\n@article{x, title={{Ci\\^encia} and "open quotes}, publisher=pub, year={2020}}'
        result = bib.loads(text)
        self.assertEqual(result[0]["publisher"], "Publisher")
        self.assertIn('"open quotes', result[0]["title"])
        self.assertEqual(bib.loads(bib.dumps(result)), result)

    def test_reject_incomplete_or_ignored_entries(self):
        for text in ["@article{x,title={Broken}", "@article{x,title=}", "@article{x,author={A}}"]:
            with self.subTest(text=text), self.assertRaises(bib.CuratorError):
                bib.loads(text)

    def test_reject_duplicate_keys(self):
        with self.assertRaises(bib.CuratorError):
            bib.loads(bib.dumps([entry()]) + bib.dumps([entry()]))

    def test_crossref_materializes_without_dangling_keys(self):
        text='@proceedings{parent,title={Proceedings},year={2020},publisher={Press}}\n@inproceedings{child,title={Paper},crossref={parent}}'
        entries=bib.loads(text)
        self.assertEqual(entries[1]['booktitle'],'Proceedings')
        self.assertEqual(entries[1]['year'],'2020')
        self.assertNotIn('crossref',entries[1])
        with self.assertRaises(bib.CuratorError):bib.loads('@article{x,title={Paper},crossref={missing}}')

    def test_doi_and_unicode_normalization(self):
        self.assertEqual(bib.doi('https://doi.org/10.1234/ABC.'), '10.1234/abc')
        self.assertEqual(bib.normal(r'{Ci\^encia} de Dados'), bib.normal('Ciência de dados'))
        self.assertEqual(bib.normal('κ-means'), bib.normal('KappaMeans'))

    def test_wrong_doi_does_not_match_unrelated_title(self):
        result = bib.Index([{"entry": entry(title="A Completely Different Subject")}]).match(entry())
        self.assertEqual(result["status"], "ambiguous")

    def test_title_repair_can_replace_wrong_doi(self):
        index = bib.Index([{"entry": entry(doi="10.1234/correct")}])
        self.assertEqual(index.match(entry(doi="10.1234/wrong"))["status"], "ambiguous")
        self.assertEqual(index.match(entry(doi="10.1234/wrong"), repair_doi=True)["status"], "matched")

    def test_title_round_ignores_incompatible_direct_doi(self):
        records = [{"entry": entry(title="Unrelated", doi="10.1234/wrong")}, {"entry": entry(doi="10.1234/right")}]
        result = bib.Index(records).match(entry(doi="10.1234/wrong"), repair_doi=True)
        self.assertEqual(result["candidates"], [1])

    def test_same_title_different_authors_is_ambiguous(self):
        self.assertEqual(bib.Index([{"entry": entry(author="Jones, Jane", doi="")}]).match(entry(doi=""))["status"], "ambiguous")

    def test_book_edition_is_not_silently_merged(self):
        old = entry(doi="", year="2009", ENTRYTYPE="book")
        newer = entry(doi="", year="2022", ENTRYTYPE="book")
        self.assertEqual(bib.Index([{"entry": newer}]).match(old)["status"], "ambiguous")

    def test_shared_proceedings_isbn_needs_title(self):
        source = entry(doi="", isbn="978-0-123456-78-9")
        other = entry("other", title="Another Article", doi="", isbn="978-0-123456-78-9")
        self.assertEqual(bib.Index([{"entry": other}, {"entry": source}]).match(source)["candidates"], [1])

    def test_identical_exports_not_ambiguous_but_distinct_zotero_items_are(self):
        a, b = entry("a"), entry("b")
        self.assertEqual(bib.Index([{"entry": a}, {"entry": b}]).match(a)["status"], "matched")
        records = [{"entry": a, "zotero": {"libraryID": 1, "key": "A"}}, {"entry": b, "zotero": {"libraryID": 1, "key": "B"}}]
        self.assertEqual(bib.Index(records).match(a)["status"], "ambiguous")


class LatexTests(TempCase):
    def test_replacement_is_simultaneous_literal_and_scoped(self):
        source = r'old a.1 \label{a.1} \citep[see][p. 2]{a.1, b} \nocite{*} % \cite{a.1}'
        actual = latex.replace_citations(source, {"a.1": "b", "b": "c"})
        self.assertEqual(actual, r'old a.1 \label{a.1} \citep[see][p. 2]{b, c} \nocite{*} % \cite{a.1}')

    def test_comments_verbatim_and_inline_verb_untouched(self):
        source = "\\cite{a,% a\r\n b}\r\n\\verb|\\cite{a}|\r\n\\begin{verbatim}\\cite{a}\\end{verbatim}"
        expected = "\\cite{x,% a\r\n y}\r\n\\verb|\\cite{a}|\r\n\\begin{verbatim}\\cite{a}\\end{verbatim}"
        self.assertEqual(latex.replace_citations(source, {"a": "x", "b": "y"}), expected)

    def test_multicites_all_arguments(self):
        source = r'\parencites[see]{a}[p. 2]{b,c}'
        self.assertEqual(latex.replace_citations(source, {"a": "x", "b": "y", "c": "z"}), r'\parencites[see]{x}[p. 2]{y,z}')

    def test_dynamic_citation_rejected(self):
        with self.assertRaises(bib.CuratorError):
            latex.citations(r'\newcommand{\mycite}[1]{\cite{#1}}')

    def test_commented_environment_does_not_hide_real_citations(self):
        text='% \\begin{verbatim}\n\\cite{a}\n% \\end{verbatim}\n'
        self.assertIn(r'\cite{x}',latex.replace_citations(text,{'a':'x'}))
        self.assertEqual(latex.citations(r'\begin{comment}\cite{a}\end{comment}'),[])

    def test_unknown_citation_macro_fails_closed(self):
        with self.assertRaises(bib.CuratorError):latex.citations(r'\mycite{a}')

    def test_nested_inputs_and_import_directory(self):
        (self.root / "sub").mkdir()
        (self.root / "main.tex").write_text(r'\input{one}\import{sub/}{two}', encoding="utf-8")
        (self.root / "one.tex").write_text(r'\cite{a}', encoding="utf-8")
        (self.root / "sub/two.tex").write_text(r'\input{three}', encoding="utf-8")
        (self.root / "sub/three.tex").write_text(r'\cite{b}', encoding="utf-8")
        self.assertEqual(latex.literal_keys(self.root, self.root / "main.tex")[0], {"a", "b"})

    def test_cycles_missing_and_outside_project_rejected(self):
        p = self.root / "p";p.mkdir()
        main = p / "main.tex"
        for text in [r'\input{main}', r'\input{missing}', r'\input{../outside}']:
            main.write_text(text, encoding="utf-8")
            with self.subTest(text=text), self.assertRaises(bib.CuratorError):
                latex.graph(p, main)


class WorkflowTests(TempCase):
    def test_resume_input_backup_and_lock(self):
        work = self.project()
        original = (work.project / "references.bib").read_bytes()
        state = work.load()
        again = flow.prepare(work, work.project / "references.bib", work.project / "main.tex", [])
        self.assertEqual(state, again)
        self.assertEqual((work.root / "00_originais/references.bib").read_bytes(), original)
        with work.lock():
            with self.assertRaises(bib.CuratorError):
                with work.lock():
                    pass
        self.assertFalse((work.root / "operacao.lock").exists())
        (work.project / "references.bib").write_text(bib.dumps([entry(title="Changed")]), encoding="utf-8")
        with self.assertRaises(bib.CuratorError):
            flow.prepare(work, work.project / "references.bib", None, [])

    def test_custom_round_and_workdir_boundary(self):
        work = self.project()
        second = Workspace(work.project, Path('.curadoria-02'))
        flow.prepare(second, work.project / 'references.bib', work.project / 'main.tex', [])
        self.assertTrue(second.path.is_file())
        with self.assertRaises(bib.CuratorError):
            Workspace(work.project, Path('..'))

    def test_curated_base_wins_over_new_scopus(self):
        work = self.project()
        base = self.write_bib(self.root / "base.bib", [entry("curated", journal="Base curada")])
        flow.reconcile(work, [base])
        scopus = self.write_bib(self.root / "scopus.bib", [entry("new", journal="Scopus diferente")])
        flow.ingest(work, [scopus], "04-resultados-doi")
        reference = work.load()["references"][0]
        self.assertEqual(reference["working"]["journal"], "Base curada")
        self.assertEqual(reference["status"], "curated_base")

    def test_oldest_curated_zotero_item_wins_compatible_duplicates(self):
        work=self.project()
        base=self.root/'snapshot.json'
        records=[{'entry':entry('new',journal='Newer'),'zotero':{'libraryID':1,'key':'NEW','dateAdded':'2025-01-01'}},
                 {'entry':entry('old',journal='Older curated'),'zotero':{'libraryID':2,'key':'OLD','dateAdded':'2020-01-01'}}]
        json_write(base,{'schema':'curadoria-zotero-base-1','records':records})
        flow.reconcile(work,[base])
        self.assertEqual(work.load()['references'][0]['working']['journal'],'Older curated')

    def test_oldest_rule_never_resolves_wrong_doi_title(self):
        work=self.project()
        base=self.root/'snapshot.json'
        records=[{'entry':entry(str(n),title='Completely Unrelated',journal=str(n)),
                  'zotero':{'libraryID':1,'key':str(n),'dateAdded':f'202{n}-01-01'}} for n in [0,1]]
        json_write(base,{'schema':'curadoria-zotero-base-1','records':records})
        flow.reconcile(work,[base])
        self.assertEqual(work.load()['references'][0]['status'],'ambiguous')

    def test_all_offline_rounds_repair_doi_ignore_extras_and_keep_ids(self):
        entries = [entry("a"), entry("b", "Second Study", "10.1234/wrong"), entry("c", "Third Study", "")]
        work = self.project(entries, r'\cite{a,b,c}')
        before_ids = [r["id"] for r in work.load()["references"]]
        base = self.write_bib(self.root / "base.bib", [entry("canonical", journal="Curated")])
        flow.reconcile(work, [base])
        query = flow.make_queries(work, work.load(), "doi", batch=1)
        self.assertEqual(len(query['queries']), 1)
        wrong = self.write_bib(self.root / "doi.bib", [entry("wrong", "Unrelated Paper", "10.1234/wrong")])
        flow.ingest(work, [wrong], "04-resultados-doi")
        titles = json_read(work.root / "04_buscas_titulo/lotes.json")
        self.assertEqual(len(titles["queries"][0]["ids"]), 2)
        self.assertIn('Second Study', titles['queries'][0]['text'])
        correct = self.write_bib(self.root / "titles.bib", [entry("newb", "Second Study", "10.1234/right"), entry("newc", "Third Study", "10.1234/third"), entry("extra", "Irrelevant Paper", "10.1234/extra")])
        flow.ingest(work, [correct], "05-resultados-titulo")
        state = work.load()
        self.assertEqual([r['id'] for r in state['references']], before_ids)
        self.assertEqual(state['references'][1]['working']['doi'], '10.1234/right')
        self.assertEqual(len(json_read(work.root / '05_resultados_titulo/resultados_nao_adotados.json')), 1)
        self.assertTrue(flow.validate(work)['ok'])
        revision = state['revision']
        flow.ingest(work, [correct], "05-resultados-titulo")
        self.assertEqual(work.load()['revision'], revision)
        self.assertEqual((work.project/'references.bib').read_bytes(), (work.root/'00_originais/references.bib').read_bytes())

    def test_empty_doi_round_generates_title_queries(self):
        work = self.project([entry(doi="")])
        self.assertEqual(flow.make_queries(work, work.load(), 'doi')['queries'], [])
        flow.ingest(work, [], '04-resultados-doi')
        self.assertEqual(len(json_read(work.root/'04_buscas_titulo/lotes.json')['queries']), 1)

    def test_queries_batch_deduplicate_and_respect_character_budget(self):
        entries = [entry(str(n), 'Study '+str(n), '10.1234/'+str(n)) for n in range(7)]
        work = self.project(entries, r'\cite{0}')
        result = flow.make_queries(work, work.load(), 'doi', batch=2, max_chars=100)
        self.assertEqual(len(result['queries']), 4)
        self.assertTrue(all(len(q['text'])<=100 and len(q['ids'])<=2 for q in result['queries']))

    def test_review_requires_note_and_adopts_explicit_selected_entry(self):
        work = self.project()
        refid = work.load()['references'][0]['id']
        decisions = self.root/'decisions.json'
        json_write(decisions,[{'id':refid,'acao':'manter','nota':''}])
        with self.assertRaises(bib.CuratorError):flow.review(work, decisions)
        self.assertEqual(work.load()['references'][0]['status'], 'pending')
        correction = self.write_bib(self.root/'correct.bib',[entry('correct',doi='10.1234/correct')])
        json_write(decisions,[{'id':refid,'acao':'adotar','nota':'Conferido na editora','arquivo':str(correction),'chave':'correct'}])
        flow.review(work, decisions)
        self.assertEqual(work.load()['references'][0]['working']['doi'], '10.1234/correct')
        self.assertEqual(work.load()['references'][0]['original']['ID'], 'old')

    def test_validation_blocks_pending_and_unknown_citations(self):
        work = self.project(text=r'\cite{unknown}')
        self.assertFalse(flow.validate(work)['ok'])
        self.ready(work)
        self.assertIn('Citação sem entrada', ' '.join(flow.validate(work)['errors']))
        with self.assertRaises(bib.CuratorError):pub.prepare_zotero(work,1,'papers',None)

    def test_same_doi_conflicting_final_records_blocked(self):
        work = self.project([entry('a',journal='One'),entry('b',journal='Two')],r'\cite{a,b}')
        self.ready(work)
        self.assertFalse(flow.validate(work)['ok'])

    def test_identical_aliases_collapse_without_losing_original_keys(self):
        work = self.project([entry('a'),entry('b')],r'\cite{a,b}')
        self.ready(work)
        state=work.load()
        self.assertEqual(flow.validate(work)['canonical_entries'],1)
        mapping,_=pub.key_mapping(state,[entry('zotero_key')])
        self.assertEqual(mapping,{'a':'zotero_key','b':'zotero_key'})

    def test_zotero_package_is_only_a_plan_and_uses_native_windows_paths(self):
        work=self.project();self.ready(work)
        result=pub.prepare_zotero(work,2,'papers','project')
        self.assertFalse(result['applied'])
        payload=json_read(work.root/'08_zotero/pacote.json')
        self.assertEqual(payload['libraryID'],2)
        script=(work.root/'08_zotero/aplicar.js').read_text(encoding='utf-8')
        self.assertNotIn('__PAYLOAD_PATH__',script)
        self.assertFalse((work.root/'08_zotero/references.zotero.bib').exists())

    def test_curated_metadata_change_invalidates_zotero_export(self):
        work=self.project();self.ready(work)
        pub.prepare_zotero(work,1,'papers',None)
        exported=self.write_bib(work.root/'08_zotero/references.zotero.bib',[entry('new')])
        state=work.load();state['references'][0]['working']['journal']='Correction';work.save(state,'manual-correction')
        with self.assertRaises(bib.CuratorError):pub.latex_plan(work,exported)

    def test_snapshot_sqlite_read_only_preserves_editor_roles(self):
        path=self.root/'zotero.sqlite';con=sqlite3.connect(path)
        con.executescript('''CREATE TABLE items(itemID,itemTypeID,libraryID,key,dateAdded);
        CREATE TABLE itemTypes(itemTypeID,typeName); CREATE TABLE itemData(itemID,fieldID,valueID);
        CREATE TABLE fields(fieldID,fieldName);CREATE TABLE itemDataValues(valueID,value);CREATE TABLE deletedItems(itemID);
        CREATE TABLE creators(creatorID,firstName,lastName,fieldMode);CREATE TABLE creatorTypes(creatorTypeID,creatorType);
        CREATE TABLE itemCreators(itemID,creatorID,creatorTypeID,orderIndex);
        INSERT INTO items VALUES(1,1,2,'KEY','2020-01-01');INSERT INTO itemTypes VALUES(1,'book');
        INSERT INTO fields VALUES(1,'title');INSERT INTO fields VALUES(2,'date');
        INSERT INTO itemData VALUES(1,1,1);INSERT INTO itemData VALUES(1,2,2);
        INSERT INTO itemDataValues VALUES(1,'Book');INSERT INTO itemDataValues VALUES(2,'2020');
        INSERT INTO creators VALUES(1,'Jane','Smith',0);INSERT INTO creatorTypes VALUES(1,'editor');
        INSERT INTO itemCreators VALUES(1,1,1,0);''')
        con.commit();con.close();before=digest(path)
        output=self.root/'snapshot.json';self.assertEqual(flow.snapshot_sqlite(path,[2],output),1)
        record=json_read(output)['records'][0]
        self.assertEqual(record['entry']['editor'],'Smith, Jane');self.assertNotIn('author',record['entry'])
        self.assertEqual(digest(path),before)
        with self.assertRaises(bib.CuratorError):flow.snapshot_sqlite(path,[2],path)

    def test_latex_preview_apply_and_hash_guard(self):
        text='old label \\label{old}\r\n\\cite{old} % \\cite{old}\r\n'
        work=self.project(text=text);self.ready(work)
        export=self.write_bib(self.root/'zotero.bib',[entry('smith_study_2020')])
        before=(work.project/'main.tex').read_bytes()
        result=pub.latex_plan(work,export)
        self.assertFalse(result['apply'])
        self.assertEqual((work.project/'main.tex').read_bytes(),before)
        pub.latex_apply(work)
        actual=(work.project/'main.tex').read_bytes()
        self.assertEqual(actual,text.replace('\\cite{old} %','\\cite{smith_study_2020} %').encode('utf-8'))
        self.assertEqual((work.root/'09_latex/backup_aplicacao/0000_main.tex').read_bytes(),before)
        self.assertTrue(flow.validate(work)['ok'])

    def test_latex_apply_refuses_modified_source_without_touching_other_files(self):
        work=self.project();self.ready(work)
        export=self.write_bib(self.root/'zotero.bib',[entry('new')])
        pub.latex_plan(work,export)
        original_bib=(work.project/'references.bib').read_bytes()
        (work.project/'main.tex').write_text(r'Changed \cite{old}',encoding='utf-8')
        with self.assertRaises(bib.CuratorError):pub.latex_apply(work)
        self.assertEqual((work.project/'references.bib').read_bytes(),original_bib)
        self.assertFalse((work.root/'09_latex/backup_aplicacao').exists())

    def test_latex_apply_refuses_tampered_preview_and_export(self):
        work=self.project();self.ready(work)
        export=self.write_bib(self.root/'zotero.bib',[entry('new')])
        pub.latex_plan(work,export)
        (work.root/'09_latex/previa/main.tex').write_text('tampered',encoding='utf-8')
        with self.assertRaises(bib.CuratorError):pub.latex_apply(work)
        pub.latex_plan(work,export)
        export.write_text(bib.dumps([entry('another')]),encoding='utf-8')
        with self.assertRaises(bib.CuratorError):pub.latex_apply(work)

    def test_promotion_explicit_selection_preview_and_pdf_copy(self):
        work=self.project();self.ready(work)
        directory=work.root/'08_zotero';directory.mkdir()
        self.write_bib(directory/'references.zotero.bib',[entry('smith_study_2020')])
        archive=self.root/'archive';archive.mkdir()
        for c in pub.CATEGORIES:self.write_bib(archive/f'{c}.bib',[])
        pdf=work.project/'paper.pdf';pdf.write_bytes(b'%PDF-1.4\nTest fixture\n')
        refid=work.load()['references'][0]['id']
        choices=self.root/'choices.json';json_write(choices,[{'id':refid,'promover':True,'categoria':'Dados','pdf':str(pdf)}])
        before=(archive/'Dados.bib').read_bytes()
        result=pub.promote_plan(work,archive,choices)
        self.assertEqual(result['new'],1)
        self.assertEqual((archive/'Dados.bib').read_bytes(),before)
        self.assertFalse((archive/'Dados').exists())
        pub.promote_apply(work)
        self.assertEqual(bib.read(archive/'Dados.bib')[0]['ID'],'smith_study_2020')
        copies=list((archive/'Dados').glob('*.pdf'))
        self.assertEqual(len(copies),1)
        self.assertEqual(copies[0].read_bytes(),pdf.read_bytes())

    def test_promotion_refuses_conflicting_global_category(self):
        work=self.project();self.ready(work)
        self.write_bib(work.root/'08_zotero/references.zotero.bib',[entry('new')])
        archive=self.root/'archive';archive.mkdir()
        for c in pub.CATEGORIES:self.write_bib(archive/f'{c}.bib',[entry('existing')] if c=='Outros' else [])
        choices=self.root/'choices.json';json_write(choices,[{'id':work.load()['references'][0]['id'],'promover':True,'categoria':'Dados'}])
        with self.assertRaises(bib.CuratorError):pub.promote_plan(work,archive,choices)

    def test_cli_number_alias_and_exit_status(self):
        work=self.project()
        with redirect_stdout(io.StringIO()),redirect_stderr(io.StringIO()):
            self.assertEqual(main(['07','--projeto',str(work.project)]),2)
            self.assertEqual(main(['status','--projeto',str(work.project)]),0)


class UtilityTests(TempCase):
    def test_clean_copy_does_not_change_original(self):
        source=self.write_bib(self.root/'source.bib',[entry(abstract='Remove',journal='Keep',volume='1',number='2',url='https://example.org')])
        before=digest(source);output=self.root/'clean.bib'
        utilities.clean(source,output)
        self.assertEqual(digest(source),before)
        result=bib.read(output)[0]
        self.assertNotIn('abstract',result);self.assertNotIn('number',result);self.assertNotIn('url',result)
        self.assertEqual(result['journal'],'Keep')

    def test_union_conflicting_key_refuses_write(self):
        a=self.write_bib(self.root/'a.bib',[entry()]);b=self.write_bib(self.root/'b.bib',[entry(title='Another')]);out=self.root/'union.bib'
        with self.assertRaises(bib.CuratorError):utilities.union([a,b],out)
        self.assertFalse(out.exists())

    def test_outputs_cannot_destroy_bib_inputs(self):
        source=self.write_bib(self.root/'source.bib',[entry()]);before=digest(source)
        with self.assertRaises(bib.CuratorError):utilities.map_keys(source,source,source)
        with redirect_stdout(io.StringIO()),redirect_stderr(io.StringIO()):
            self.assertEqual(main(['query','--bib',str(source),'--modo','doi','--saida',str(source)]),2)
        self.assertEqual(digest(source),before)

    def test_unused_and_expand_handle_actual_graph(self):
        work=self.project([entry('a'),entry('b',doi='10.1234/b')],r'\cite{a}')
        (work.project/'main.tex').write_text(r'\input{sub}',encoding='utf-8')
        (work.project/'sub.tex').write_text(r'\cite{a}',encoding='utf-8')
        result=utilities.unused(work.project,work.project/'main.tex',work.project/'references.bib')
        self.assertEqual(result['unused'],['b'])
        out=self.root/'expanded.tex';utilities.expand(work.project,work.project/'main.tex',out)
        self.assertEqual(out.read_text(encoding='utf-8'),r'\cite{a}')


if __name__=='__main__':
    unittest.main()
