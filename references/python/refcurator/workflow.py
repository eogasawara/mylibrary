"""Etapas 01–07: todo o trabalho intermediário acontece fora do Zotero."""
from __future__ import annotations

from collections import Counter, defaultdict
from pathlib import Path
import hashlib
import json
import re
import shutil
import sqlite3
import uuid

from . import bib, latex
from .bib import CuratorError, Index
from .storage import Workspace, atomic, digest, json_read, json_write, now, table

READY = {"curated_base", "curated_scopus", "curated_manual"}


def pending(state):
    return [r for r in state["references"] if r["status"] not in READY]


def adopt(reference, record, status, method):
    previous = reference["working"]
    reference["working"] = dict(record["entry"])
    reference["status"] = status
    reference["authority"] = record.get("source", "")
    reference["base_match"] = record if status == "curated_base" else None
    reference["candidates"] = []
    reference["history"].append({"at": now(), "status": status, "method": method,
                                  "source": record.get("source"), "before": previous,
                                  "after": reference["working"]})


def reports(work: Workspace, state):
    rows = [{"id": r["id"], "chave_original": r["original"]["ID"], "titulo": bib.plain(r["working"]["title"]),
             "estado": r["status"], "fonte": r.get("authority", ""),
             "doi": bib.doi(r["working"].get("doi", "")), "candidatos": len(r.get("candidates", []))}
            for r in state["references"]]
    table(work.root / "situacao.csv", rows, ["id", "chave_original", "titulo", "estado", "fonte", "doi", "candidatos"])
    json_write(work.root / "resumo.json", {"project": state["project"], "references": len(rows),
               "states": dict(Counter(r["estado"] for r in rows)), "pending": len(pending(state)), "revision": state["revision"]})


def prepare(work: Workspace, input_bib: Path, main: Path | None, bases: list[Path]):
    input_bib = work.inside(input_bib)
    entries = bib.read(input_bib)
    if not entries:
        raise CuratorError("O BIB de entrada está vazio")
    if work.path.exists():
        state = work.load()
        if state["input"]["sha256"] != digest(input_bib):
            raise CuratorError("A entrada mudou. Use outra --trabalho para iniciar uma nova rodada, preservando a anterior.")
        return state
    if main:
        main = work.inside(main)
        files = latex.graph(work.project, main)
    else:
        files = []
    state = {"schema": 1, "project": str(work.project), "created": now(), "revision": 0,
             "input": {"path": str(input_bib), "sha256": digest(input_bib)},
             "main": str(main) if main else None, "original_files": {}, "bases": [], "imports": [], "references": []}
    # Toda leitura e parsing antes de gravar o estado inicial.
    base_records = load_bases(bases)
    for path in [input_bib, *files]:
        relative = path.relative_to(work.project)
        target = work.root / "00_originais" / relative
        target.parent.mkdir(parents=True, exist_ok=True)
        shutil.copy2(path, target)
        state["original_files"][str(path)] = {"sha256": digest(path), "backup": str(target)}
    for entry in entries:
        refid = str(uuid.uuid5(uuid.NAMESPACE_URL, str(work.project) + "\0" + entry["ID"]))
        state["references"].append({"id": refid, "original": dict(entry), "working": dict(entry),
                                    "status": "pending", "history": [], "candidates": [], "base_match": None})
    state["bases"] = base_records
    work.save(state, "01-preparar", {"references": len(entries), "base_records": len(base_records)})
    reports(work, state)
    return state


def load_bases(paths: list[Path]) -> list[dict]:
    records = []
    for raw in paths:
        path = raw.resolve()
        fingerprint = digest(path)
        if path.suffix.lower() == ".json":
            data = json_read(path)
            if data.get("schema") != "curadoria-zotero-base-1":
                raise CuratorError(f"Snapshot de base desconhecido: {path}")
            for r in data["records"]:
                entry = r.get("entry")
                if not isinstance(entry, dict) or not entry.get("ID") or not entry.get("ENTRYTYPE") or not entry.get("title"):
                    raise CuratorError("Registro inválido no snapshot da base")
                if not all(isinstance(v, str) and re.fullmatch(r"[A-Za-z][A-Za-z0-9_-]*", k) for k, v in entry.items()):
                    raise CuratorError("Campo inválido no snapshot da base")
                records.append({**r, "source": str(path), "source_sha256": fingerprint})
        else:
            for entry in bib.read(path):
                records.append({"entry": entry, "source": str(path), "source_sha256": fingerprint})
    return records


def snapshot_sqlite(database: Path, libraries: list[int], output: Path):
    """Somente leitura. Zotero aberto pode bloquear: nunca contorna o bloqueio."""
    if database.resolve() == output.resolve():
        raise CuratorError("O snapshot não pode sobrescrever o banco de origem")
    uri = database.resolve().as_uri() + "?mode=ro"
    try:
        connection = sqlite3.connect(uri, uri=True, timeout=2)
        connection.execute("PRAGMA query_only=ON")
        with connection:
            placeholders = ",".join("?" for _ in libraries)
            rows = connection.execute(f"""SELECT i.itemID,i.key,i.libraryID,i.dateAdded,t.typeName,f.fieldName,v.value
                FROM items i JOIN itemTypes t ON t.itemTypeID=i.itemTypeID
                LEFT JOIN itemData d ON d.itemID=i.itemID LEFT JOIN fields f ON f.fieldID=d.fieldID
                LEFT JOIN itemDataValues v ON v.valueID=d.valueID
                WHERE i.libraryID IN ({placeholders}) AND i.itemID NOT IN (SELECT itemID FROM deletedItems)
                AND t.typeName NOT IN ('attachment','note','annotation')""", libraries).fetchall()
            items = {}
            kinds = {"journalArticle": "article", "conferencePaper": "inproceedings", "bookSection": "incollection", "book": "book",
                     "thesis": "phdthesis", "report": "techreport", "preprint": "unpublished"}
            fields = {"title": "title", "DOI": "doi", "ISBN": "isbn", "ISSN": "issn", "date": "date", "edition": "edition",
                      "publicationTitle": "journal", "proceedingsTitle": "booktitle", "publisher": "publisher", "volume": "volume",
                      "issue": "number", "pages": "pages", "url": "url", "abstractNote": "abstract"}
            for itemid, key, library, date_added, kind, field, value in rows:
                record = items.setdefault(itemid, {"entry": {"ID": key, "ENTRYTYPE": kinds.get(kind, "misc")},
                                                     "zotero": {"libraryID": library, "key": key, "dateAdded": date_added}})
                if field in fields and value:
                    record["entry"][fields[field]] = value
            # Zotero 6+ armazena os nomes em creators; não escreve em nenhuma tabela.
            for itemid, record in items.items():
                creators = connection.execute("""SELECT c.firstName,c.lastName,c.fieldMode,t.creatorType FROM itemCreators ic
                    JOIN creators c ON c.creatorID=ic.creatorID JOIN creatorTypes t ON t.creatorTypeID=ic.creatorTypeID
                    WHERE ic.itemID=? AND t.creatorType IN ('author','editor') ORDER BY ic.orderIndex""", (itemid,)).fetchall()
                for role in ["author", "editor"]:
                    names = [("{" + last + "}" if mode else last + (", " + first if first else ""))
                             for first, last, mode, creator_role in creators if creator_role == role]
                    if names:
                        record["entry"][role] = " and ".join(names)
                value = bib.year(record["entry"])
                if value:
                    record["entry"]["year"] = value
        connection.close()
    except sqlite3.Error as exc:
        raise CuratorError(f"Não foi possível ler o snapshot SQLite. Feche o Zotero ou use um backup consistente: {exc}") from exc
    valid = [r for r in items.values() if r["entry"].get("title")]
    json_write(output, {"schema": "curadoria-zotero-base-1", "created": now(), "records": valid})
    return len(valid)


def reconcile(work: Workspace, bases: list[Path]):
    state = work.load()
    if not bases and not pending(state):
        return state
    if bases:
        state["bases"] = load_bases(bases)
    if not state["bases"]:
        raise CuratorError("Informe --base (BIB curado ou snapshot Zotero)")
    index = Index(state["bases"])
    for reference in pending(state):
        match = index.match(reference["working"])
        if match["status"] == "ambiguous" and len(match["candidates"]) > 1:
            choices = [state["bases"][i] for i in match["candidates"]]
            if all(c.get("zotero", {}).get("dateAdded") for c in choices):
                def same_doi(a, b):
                    return bool(bib.doi(a.get("doi", ""))) and bib.doi(a.get("doi", "")) == bib.doi(b.get("doi", ""))
                compatible = all(bib.compatible(reference["working"], c["entry"], same_doi=same_doi(reference["working"], c["entry"])) for c in choices)
                compatible = compatible and all(bib.compatible(a["entry"], b["entry"], same_doi=same_doi(a["entry"], b["entry"]))
                                                 for a in choices for b in choices)
                if compatible:
                    dates = [c["zotero"]["dateAdded"] for c in choices]
                    oldest = [i for i in match["candidates"] if state["bases"][i]["zotero"]["dateAdded"] == min(dates)]
                    signatures = {json.dumps({k: v for k, v in state["bases"][i]["entry"].items() if k != "ID"}, sort_keys=True) for i in oldest}
                    if len(oldest) == 1 or len(signatures) == 1:
                        match = {"status": "matched", "candidates": [oldest[0]], "method": match["method"] + "; registro curado mais antigo"}
        reference["candidates"] = [state["bases"][i] for i in match["candidates"]]
        if match["status"] == "matched":
            adopt(reference, reference["candidates"][0], "curated_base", match["method"])
        else:
            reference["status"] = "ambiguous" if match["status"] == "ambiguous" else "pending"
    work.save(state, "02-conciliar")
    reports(work, state)
    return state


def query_value(entry: dict, mode: str):
    if mode == "doi":
        value = bib.doi(entry.get("doi", ""))
        # Scopus recebe apenas DOIs sintaticamente plausíveis; os demais vão por título.
        if not re.fullmatch(r"10\.\d{4,9}/[^\s\"{}]+", value):
            return None
        return 'DOI("' + value + '")'
    value = re.sub(r"[\"\\{}]", " ", bib.plain(entry["title"]))
    return 'TITLE("' + re.sub(r"\s+", " ", value).strip() + '")'


def make_queries(work: Workspace, state: dict, mode: str, batch=30, max_chars=6000):
    if batch < 1 or max_chars < 100:
        raise CuratorError("Lote deve ser positivo; limite de caracteres deve ser pelo menos 100")
    directory = work.root / ("03_buscas_doi" if mode == "doi" else "04_buscas_titulo")
    directory.mkdir(exist_ok=True)
    clauses = defaultdict(list)
    skipped = []
    for reference in pending(state):
        clause = query_value(reference["working"], mode)
        if clause:
            if len(clause) > max_chars:
                raise CuratorError(f"Consulta excede o limite: {reference['id']}")
            clauses[clause].append(reference["id"])
        else:
            skipped.append(reference["id"])
    batches, current = [], []
    for clause in clauses:
        if current and (len(current) >= batch or len(" OR ".join(current + [clause])) > max_chars):
            batches.append(current)
            current = []
        current.append(clause)
    if current:
        batches.append(current)
    manifest = {"mode": mode, "revision": state["revision"], "input_ids": sorted(r["id"] for r in pending(state)),
                "queries": [], "without_valid_doi": skipped if mode == "doi" else []}
    for number, values in enumerate(batches, 1):
        filename = f"{mode}_{number:03d}.txt"
        text = " OR ".join(values)
        atomic(directory / filename, text + "\n")
        manifest["queries"].append({"file": filename, "export": f"scopus_{mode}_{number:03d}.bib",
                                     "ids": [refid for clause in values for refid in clauses[clause]], "text": text})
    json_write(directory / "lotes.json", manifest)
    lines = [f"# Busca Scopus por {'DOI' if mode == 'doi' else 'título'}", "",
             "1. Abra a busca avançada do Scopus e cole cada consulta listada abaixo.",
             "2. Confira os resultados e exporte em BibTeX, incluindo DOI, título, autores e dados de publicação.",
             "3. Salve cada exportação com o nome indicado. Não importe os resultados no Zotero nesta fase.",
             "4. Passe os BIBs exportados à etapa 04-resultados-doi ou 05-resultados-titulo, conforme a rodada.", "",
             "Os tamanhos são configuráveis; não são uma afirmação do limite vigente do Scopus.",
             "Use os arquivos relacionados em lotes.json; TXT antigos não listados não pertencem à rodada atual.", ""]
    lines += [f"- Consulta `{q['file']}` → exportar como `{q['export']}`." for q in manifest["queries"]]
    if not batches:
        lines.append("Nenhuma busca necessária nesta modalidade.")
    if skipped:
        lines.append(f"\n{len(skipped)} referências sem DOI válido seguem para busca por título.")
    atomic(directory / "roteiro.md", "\n".join(lines) + "\n")
    return manifest


def ingest(work: Workspace, files: list[Path], stage: str, batch=30):
    state = work.load()
    fingerprints = {str(path.resolve()): digest(path) for path in files}
    if any(e.get("stage") == stage and e.get("files") == fingerprints for e in state["imports"]):
        return state
    candidates = [{"entry": entry, "source": str(path.resolve()), "source_sha256": fingerprints[str(path.resolve())]}
                  for path in files for entry in bib.read(path)]
    index, used = Index(candidates), set()
    for reference in pending(state):
        match = index.match(reference["working"], repair_doi=stage == "05-resultados-titulo")
        reference["candidates"] = [candidates[i] for i in match["candidates"]]
        if match["status"] == "matched":
            used.add(match["candidates"][0])
            adopt(reference, reference["candidates"][0], "curated_scopus", stage + ": " + match["method"])
        elif match["status"] == "ambiguous":
            reference["status"] = "ambiguous"
    work.save(state, stage, fingerprints)
    state["imports"].append({"stage": stage, "files": fingerprints})
    # Persiste imports no mesmo estado final; eventos continuam com uma revisão por etapa.
    json_write(work.path, state)
    directory = work.root / ("04_resultados_doi" if stage == "04-resultados-doi" else "05_resultados_titulo")
    directory.mkdir(exist_ok=True)
    json_write(directory / "resultados_nao_adotados.json", [r for i, r in enumerate(candidates) if i not in used])
    if stage == "04-resultados-doi":
        make_queries(work, state, "title", batch)
    reports(work, state)
    return state


def review(work: Workspace, decisions: Path | None):
    state = work.load()
    directory = work.root / "06_revisao"
    directory.mkdir(exist_ok=True)
    if decisions:
        data = json_read(decisions)
        refs = {r["id"]: r for r in state["references"]}
        seen = set()
        for decision in data:
            refid = decision["id"]
            if refid in seen or refid not in refs:
                raise CuratorError(f"ID repetido ou desconhecido: {refid}")
            seen.add(refid)
            if not decision.get("nota", "").strip():
                raise CuratorError("Toda decisão manual precisa de uma nota de curadoria")
            reference = refs[refid]
            action = decision.get("acao")
            if action == "manter":
                record = {"entry": dict(reference["working"]), "source": decision.get("fonte") or str(decisions.resolve())}
            elif action == "adotar":
                path = Path(decision["arquivo"])
                if not path.is_absolute():
                    path = decisions.resolve().parent / path
                entries = [e for e in bib.read(path) if e["ID"] == decision["chave"]]
                if len(entries) != 1:
                    raise CuratorError("A decisão não identifica uma entrada única no BIB")
                record = {"entry": entries[0], "source": str(path.resolve()), "source_sha256": digest(path)}
            else:
                raise CuratorError("Ação manual deve ser manter ou adotar")
            if reference["status"] == "curated_manual" and reference["working"] == record["entry"]:
                continue
            adopt(reference, record, "curated_manual", decision["nota"])
        work.save(state, "06-revisar", {"file": str(decisions.resolve()), "sha256": digest(decisions)})
    queue = [{"id": r["id"], "chave_original": r["original"]["ID"], "titulo": bib.plain(r["working"]["title"]),
              "doi": r["working"].get("doi", ""), "estado": r["status"], "candidatos": r["candidates"]} for r in pending(state)]
    json_write(directory / "pendencias.json", queue)
    json_write(directory / "decisoes.modelo.json", [{"id": r["id"], "acao": "manter", "nota": "", "fonte": ""} for r in queue])
    reports(work, state)
    return state


def canonical(state: dict) -> list[dict]:
    groups = {}
    for reference in state["references"]:
        entry = reference["working"]
        signature = json.dumps({k: v for k, v in entry.items() if k != "ID"}, ensure_ascii=False, sort_keys=True)
        if signature not in groups:
            groups[signature] = {"id": reference["id"], "entry": dict(entry), "references": []}
        groups[signature]["references"].append(reference["id"])
    result = list(groups.values())
    # Chave de trabalho não pretende imitar o Zotero. A chave definitiva vem da exportação real.
    for i, group in enumerate(result, 1):
        group["entry"]["ID"] = f"curadoria_{i:04d}"
    return result


def validation(work: Workspace, state: dict) -> dict:
    errors, warnings = [], []
    if not state.get("latex_application") and digest(Path(state["input"]["path"])) != state["input"]["sha256"]:
        errors.append("O BIB de entrada mudou desde 01-preparar; inicie outra rodada")
    for reference in pending(state):
        errors.append(f"Referência pendente: {reference['original']['ID']} ({reference['status']})")
    for reference in state["references"]:
        entry = reference["working"]
        if not bib.year(entry):
            warnings.append(f"Sem ano identificável: {reference['original']['ID']}")
        if not entry.get("author") and not entry.get("editor"):
            warnings.append(f"Sem autor/editor: {reference['original']['ID']}")
    groups = canonical(state)
    try:
        bib.loads(bib.dumps([g["entry"] for g in groups]))
    except CuratorError as exc:
        errors.append("Metadados finais não podem ser exportados em BibTeX: " + str(exc))
    identities = defaultdict(list)
    for group in groups:
        d = bib.doi(group["entry"].get("doi", ""))
        if d:
            identities[d].append(group)
        else:
            e = group["entry"]
            key = "title:" + bib.normal(e["title"]) + ":" + bib.year(e) + ":" + ",".join(sorted(bib.authors(e)))
            identities[key].append(group)
    for d, values in identities.items():
        if len(values) > 1:
            errors.append(f"Identidade compartilhada por metadados finais diferentes; concilie explicitamente: {d}")
    if state.get("main"):
        try:
            keys, _ = latex.literal_keys(work.project, Path(state["main"]))
            original = {r["original"]["ID"] for r in state["references"]}
            original.update(state.get("latex_application", {}).get("mapping", {}).values())
            errors.extend(f"Citação sem entrada no BIB original: {key}" for key in sorted(keys - original))
        except CuratorError as exc:
            errors.append(str(exc))
    return {"ok": not errors, "errors": errors, "warnings": warnings,
            "original_entries": len(state["references"]), "canonical_entries": len(groups)}


def validate(work: Workspace):
    state = work.load()
    result = validation(work, state)
    directory = work.root / "07_validacao"
    directory.mkdir(exist_ok=True)
    json_write(directory / "relatorio.json", result)
    if result["ok"]:
        atomic(directory / "references.conciliado.bib", bib.dumps([g["entry"] for g in canonical(state)]))
    else:
        # Um resultado antigo não deve parecer válido após uma revisão pendente.
        stale = directory / "references.conciliado.bib"
        if stale.exists():
            stale.rename(directory / f"references.obsoleto.{state['revision']}.bib")
    return result


def require_valid(work: Workspace, state: dict):
    result = validation(work, state)
    if not result["ok"]:
        raise CuratorError("Conciliação ainda não está concluída: " + "; ".join(result["errors"][:5]))
    return result


def curation_context(state):
    return [{"id": r["id"], "status": r["status"], "working": r["working"]} for r in state["references"]]


def curation_signature(state):
    return hashlib.sha256(json.dumps(curation_context(state), ensure_ascii=False, sort_keys=True).encode("utf-8")).hexdigest()
