"""Uma entrada única para as dez etapas; buscas Scopus continuam humanas."""
from __future__ import annotations

import argparse
from pathlib import Path
import json
import sys

from . import __version__, bib, publishing, utilities, workflow
from .bib import CuratorError
from .storage import Workspace, atomic, json_read


def parser():
    root = argparse.ArgumentParser(prog="curadoria", description=__doc__)
    root.add_argument("--version", action="version", version=__version__)
    commands = root.add_subparsers(dest="command", required=True)

    def step(name, description):
        p = commands.add_parser(name, aliases=[name[:2]] if name[:2].isdigit() else [], help=description)
        p.add_argument("--projeto", type=Path, default=Path.cwd())
        p.add_argument("--trabalho", type=Path, help="Pasta operacional dentro do projeto; padrão .curadoria")
        return p

    p = step("01-preparar", "Preservar originais e iniciar estado retomável")
    p.add_argument("--bib", type=Path, default=Path("references.bib"))
    p.add_argument("--main", type=Path)
    p.add_argument("--base", type=Path, nargs="*", default=[])
    p = step("02-conciliar", "Reutilizar metadados de bases já curadas")
    p.add_argument("--base", type=Path, nargs="*", default=[])
    p = step("03-roteiro-doi", "Gerar roteiro e lotes para sua busca Scopus por DOI")
    p.add_argument("--lote", type=int, default=30)
    p.add_argument("--max-caracteres", type=int, default=6000)
    for name in ["04-resultados-doi", "05-resultados-titulo"]:
        p = step(name, "Incorporar exportações Scopus sem importar no Zotero")
        p.add_argument("--scopus", type=Path, nargs="*", default=[])
        p.add_argument("--sem-resultados", action="store_true")
        p.add_argument("--lote", type=int, default=30)
    p = step("06-revisar", "Produzir fila manual ou aplicar decisões explícitas")
    p.add_argument("--decisoes", type=Path)
    step("07-validar", "Conferir cobertura e gerar o BIB conciliado")
    p = step("08-zotero", "Preparar aplicação final pela API do próprio Zotero")
    p.add_argument("--biblioteca", type=int, required=True, help="ID local da biblioteca de destino")
    p.add_argument("--pai", default="papers", help="Coleção pai ou caminho separado por /; use vazio para raiz")
    p.add_argument("--colecao", help="Padrão: nome da pasta do projeto")
    p.add_argument("--tradutor", default=publishing.TRANSLATOR)
    p.add_argument("--permitir-versoes", action="store_true", help="Permitir item distinto quando já existe outra edição/versão; não faz merge")
    p = step("09-latex", "Prévia ou aplicação das chaves reais exportadas do Zotero")
    p.add_argument("--exportacao", type=Path)
    p.add_argument("--main", type=Path)
    p.add_argument("--apply", action="store_true", help="Aplicar plano já produzido, com backup e hashes")
    p = step("10-global", "Promover somente referências escolhidas para categorias globais")
    p.add_argument("--acervo", type=Path)
    p.add_argument("--selecoes", type=Path)
    p.add_argument("--biblioteca", type=int, default=2)
    p.add_argument("--apply", action="store_true")
    step("status", "Mostrar andamento da rodada")

    p = commands.add_parser("base-zotero", help="Criar snapshot com o Zotero fechado, usando SQLite somente leitura")
    p.add_argument("--banco", type=Path, required=True)
    p.add_argument("--bibliotecas", type=int, nargs="+", required=True)
    p.add_argument("--saida", type=Path, required=True)
    p = commands.add_parser("map-keys", help="Mapear chaves por identidade, não por substituição textual")
    p.add_argument("--antigo", type=Path, required=True)
    p.add_argument("--novo", type=Path, required=True)
    p.add_argument("--saida", type=Path, required=True)
    p = commands.add_parser("clean-bib", help="Limpar metadados acessórios em uma cópia")
    p.add_argument("--bib", type=Path, required=True)
    p.add_argument("--saida", type=Path, required=True)
    p = commands.add_parser("union-bibs", help="Unir BIBs sem sobrescrever conflitos de chave")
    p.add_argument("--bibs", type=Path, nargs="+", required=True)
    p.add_argument("--saida", type=Path, required=True)
    p = commands.add_parser("check-bib", help="Verificar parsing, chaves e dados básicos")
    p.add_argument("--bib", type=Path, required=True)
    p = commands.add_parser("query", help="Equivalente de queryString; modalidade título inclui DOIs falhos")
    p.add_argument("--bib", type=Path, required=True)
    p.add_argument("--modo", choices=["doi", "titulo"], required=True)
    p.add_argument("--saida", type=Path)
    p = commands.add_parser("doi-urls", help="Listar URLs DOI")
    p.add_argument("--bib", type=Path, required=True)
    for name in ["unused-refs", "expand-includes"]:
        p = commands.add_parser(name)
        p.add_argument("--projeto", type=Path, required=True)
        p.add_argument("--main", type=Path, required=True)
        if name == "unused-refs":
            p.add_argument("--bib", type=Path, required=True)
        else:
            p.add_argument("--saida", type=Path, required=True)
    return root


def summary(state):
    from collections import Counter
    return {"references": len(state["references"]), "pending": len(workflow.pending(state)),
            "states": dict(Counter(r["status"] for r in state["references"])), "revision": state["revision"]}


def execute(args):
    command = args.command
    if command == "base-zotero":
        return {"records": workflow.snapshot_sqlite(args.banco, args.bibliotecas, args.saida), "output": str(args.saida)}
    if command == "map-keys":
        return utilities.map_keys(args.antigo, args.novo, args.saida)
    if command == "clean-bib":
        return utilities.clean(args.bib, args.saida)
    if command == "union-bibs":
        return utilities.union(args.bibs, args.saida)
    if command == "check-bib":
        entries = bib.read(args.bib)
        return {"entries": len(entries), "missing_year": [e['ID'] for e in entries if not bib.year(e)],
                "missing_author": [e['ID'] for e in entries if not e.get('author') and not e.get('editor')]}
    if command in {"query", "doi-urls"}:
        entries = bib.read(args.bib)
        if command == "doi-urls":
            return {"urls": ["https://doi.org/" + bib.doi(e['doi']) for e in entries if bib.doi(e.get('doi',''))]}
        clauses = list(dict.fromkeys(filter(None, (workflow.query_value(e, "doi" if args.modo == "doi" else "title") for e in entries))))
        text = " OR ".join(clauses)
        if args.saida:
            if args.saida.resolve() == args.bib.resolve():
                raise CuratorError("A consulta não pode sobrescrever o BIB de entrada")
            atomic(args.saida, text + "\n")
        return {"query": text, "entries": len(clauses)}
    if command in {"unused-refs", "expand-includes"}:
        main = args.main if args.main.is_absolute() else args.projeto / args.main
        if command == "unused-refs":
            source = args.bib if args.bib.is_absolute() else args.projeto / args.bib
            return utilities.unused(args.projeto, main, source)
        return utilities.expand(args.projeto, main, args.saida)

    work = Workspace(args.projeto, args.trabalho)
    resolve = lambda p: p.resolve() if p.is_absolute() else (work.project / p).resolve()
    if command == "status":
        return summary(work.load())
    with work.lock():
        if command.startswith("01"):
            main = resolve(args.main) if args.main else (work.project / "main.tex" if (work.project / "main.tex").exists() else None)
            return summary(workflow.prepare(work, resolve(args.bib), main, [resolve(p) for p in args.base]))
        if command.startswith("02"):
            return summary(workflow.reconcile(work, [resolve(p) for p in args.base]))
        if command.startswith("03"):
            return workflow.make_queries(work, work.load(), "doi", args.lote, args.max_caracteres)
        if command.startswith("04") or command.startswith("05"):
            if bool(args.scopus) == bool(args.sem_resultados):
                raise CuratorError("Informe --scopus ou --sem-resultados, exclusivamente")
            stage = "04-resultados-doi" if command.startswith("04") else "05-resultados-titulo"
            return summary(workflow.ingest(work, [resolve(p) for p in args.scopus], stage, args.lote))
        if command.startswith("06"):
            return summary(workflow.review(work, resolve(args.decisoes) if args.decisoes else None))
        if command.startswith("07"):
            return workflow.validate(work)
        if command.startswith("08"):
            return publishing.prepare_zotero(work, args.biblioteca, args.pai, args.colecao, args.tradutor, args.permitir_versoes)
        if command.startswith("09"):
            if args.apply:
                return publishing.latex_apply(work)
            exported = resolve(args.exportacao) if args.exportacao else work.root / "08_zotero/references.zotero.bib"
            return publishing.latex_plan(work, exported, resolve(args.main) if args.main else None)
        if command.startswith("10"):
            if args.apply:
                return publishing.promote_apply(work)
            if not args.acervo:
                if args.selecoes:
                    raise CuratorError("Informe --acervo com os sete BIBs temáticos")
                return publishing.promote_plan(work, work.project, None, library=args.biblioteca)
            return publishing.promote_plan(work, resolve(args.acervo), resolve(args.selecoes) if args.selecoes else None, library=args.biblioteca)
    raise CuratorError("Etapa desconhecida")


def main(argv=None):
    for stream in [sys.stdout, sys.stderr]:
        if hasattr(stream, "reconfigure"):
            stream.reconfigure(encoding="utf-8")
    args = parser().parse_args(argv)
    try:
        result = execute(args)
        print(json.dumps(result, ensure_ascii=False, indent=2))
        if isinstance(result, dict) and result.get("ok") is False:
            return 2
        return 0
    except (CuratorError, OSError, KeyError, json.JSONDecodeError) as exc:
        print(f"Erro: {exc}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    raise SystemExit(main())
