"""Leitura estrita e identidade bibliográfica, separadas da política de curadoria."""
from __future__ import annotations

from collections import defaultdict
from difflib import SequenceMatcher
from pathlib import Path
import re
import unicodedata
from urllib.parse import unquote

import bibtexparser
from bibtexparser.bparser import BibTexParser
from bibtexparser.bwriter import BibTexWriter
from bibtexparser.bibdatabase import BibDatabase
from bibtexparser.latexenc import latex_to_unicode


class CuratorError(ValueError):
    pass


def plain(value: str) -> str:
    value = re.sub(r"\\(?:emph|textit|textbf|textrm|textsc)\s*", "", value or "")
    return latex_to_unicode(value).replace("\u00ad", "")


def normal(value: str) -> str:
    value = plain(value).casefold().replace("κ", "kappa")
    return "".join(c for c in unicodedata.normalize("NFKD", value) if c.isalnum() and not unicodedata.combining(c))


def doi(value: str) -> str:
    value = unquote(value or "").replace(r"\_", "_").replace(r"\&", "&").strip().lower()
    return re.sub(r"^(?:https?://(?:dx\.)?doi\.org/|doi:\s*)", "", value).rstrip(".,;")


def year(entry: dict) -> str:
    match = re.search(r"\b(?:1[5-9]|20|21)\d{2}\b", entry.get("year", entry.get("date", "")))
    return match[0] if match else ""


def authors(entry: dict) -> set[str]:
    names = set()
    for name in re.split(r"\s+and\s+", plain(entry.get("author", "")), flags=re.I):
        name = name.strip()
        surname = name.split(",", 1)[0] if "," in name else (name.split()[-1] if name else "")
        if normal(surname):
            names.add(normal(surname))
    return names


def isbn(entry: dict) -> set[str]:
    return {re.sub(r"[^0-9Xx]", "", v).upper() for v in re.split(r"[,;\n]", entry.get("isbn", ""))
            if len(re.sub(r"[^0-9Xx]", "", v)) in {10, 13}}


def _blocks(text: str):
    """Confere fechamento dos blocos antes do parser (que pode ignorar erros)."""
    position = 0
    pattern = re.compile(r"(?m)^[ \t]*@([A-Za-z]+)\s*([({])")
    while match := pattern.search(text, position):
        kind, opener = match[1].lower(), match[2]
        i, depth, quoted = match.end(), 1, False
        while i < len(text) and depth:
            char = text[i]
            if char == "\\":
                i += 2
                continue
            if char == '"' and depth == 1:
                quoted = not quoted
            if not quoted:
                if char == "{" or (opener == "(" and char == "(" and depth == 1):
                    depth += 1
                elif char == "}" or (opener == "(" and char == ")" and depth == 1):
                    depth -= 1
            i += 1
        if depth:
            raise CuratorError(f"Bloco BibTeX incompleto na posição {match.start()}")
        yield kind, text[match.start():i]
        position = i


def loads(text: str) -> list[dict]:
    text = text.lstrip("\ufeff")
    expected = sum(kind not in {"comment", "string", "preamble"} for kind, _ in _blocks(text))
    parser = BibTexParser(common_strings=True)
    parser.ignore_nonstandard_types = False
    try:
        database = bibtexparser.loads(text, parser=parser)
    except Exception as exc:
        raise CuratorError(f"BibTeX inválido: {exc}") from exc
    if len(database.entries) != expected or (not expected and re.search(r"@\w+\s*[{(]", text)):
        raise CuratorError("O parser não reconheceu todas as entradas do BibTeX")
    entries, keys = [], set()
    for raw in database.entries:
        entry = {k: str(v) for k, v in raw.items()}
        key = entry.get("ID", "")
        if not key or key in keys:
            raise CuratorError(f"Chave vazia ou duplicada: {key}")
        if not normal(entry.get("title", "")):
            raise CuratorError(f"Entrada sem título: {key}")
        keys.add(key)
        entries.append(entry)
    by_key = {e["ID"]: e for e in entries}

    def inherit(entry, active):
        parent_key = entry.get("crossref")
        if not parent_key:
            return entry
        if parent_key not in by_key or parent_key in active:
            raise CuratorError(f"crossref ausente ou circular: {parent_key}")
        parent = inherit(by_key[parent_key], active | {parent_key})
        fields = {k: v for k, v in parent.items() if k not in {"ID", "ENTRYTYPE", "title", "crossref"}}
        if entry.get("ENTRYTYPE") in {"incollection", "inproceedings", "inbook"}:
            fields.setdefault("booktitle", parent["title"])
        combined = {**fields, **entry}
        combined.pop("crossref", None)
        return combined

    entries = [inherit(e, {e["ID"]}) for e in entries]
    return entries


def read(path: Path) -> list[dict]:
    try:
        return loads(path.read_text(encoding="utf-8-sig"))
    except UnicodeDecodeError as exc:
        raise CuratorError(f"O arquivo deve estar em UTF-8: {path}") from exc


def dumps(entries: list[dict]) -> str:
    keys = [e["ID"] for e in entries]
    if len(keys) != len(set(keys)):
        raise CuratorError("A exportação produziria chaves duplicadas")
    database = BibDatabase()
    database.entries = [dict(e) for e in entries]
    writer = BibTexWriter()
    writer.order_entries_by = None
    writer.indent = "  "
    return bibtexparser.dumps(database, writer=writer)


def compatible(a: dict, b: dict, *, same_doi=False) -> bool:
    """DOI compartilhado sozinho não autoriza juntar obras de títulos distintos."""
    ta, tb = normal(a.get("title", "")), normal(b.get("title", ""))
    title_ok = ta == tb or (same_doi and SequenceMatcher(None, ta, tb, autojunk=False).ratio() >= .88)
    if not title_ok:
        return False
    aa, ab = authors(a), authors(b)
    if aa and ab and not aa.intersection(ab):
        return False
    if a.get("ENTRYTYPE") == "book" or b.get("ENTRYTYPE") == "book":
        if year(a) and year(b) and year(a) != year(b):
            return False
        if a.get("edition") and b.get("edition") and normal(a["edition"]) != normal(b["edition"]):
            return False
    elif not same_doi and year(a) and year(b) and year(a) != year(b):
        return False
    return True


class Index:
    def __init__(self, records: list[dict]):
        self.records = records
        self.by_doi, self.by_title, self.by_isbn = defaultdict(set), defaultdict(set), defaultdict(set)
        for i, record in enumerate(records):
            entry = record["entry"]
            d = doi(entry.get("doi", ""))
            if d:
                self.by_doi[d].add(i)
            self.by_title[normal(entry.get("title", ""))].add(i)
            for value in isbn(entry):
                self.by_isbn[value].add(i)

    def match(self, entry: dict, *, repair_doi=False) -> dict:
        d = doi(entry.get("doi", ""))
        direct = self.by_doi.get(d, set()) if d else set()
        if direct:
            candidates = {i for i in direct if compatible(entry, self.records[i]["entry"], same_doi=True)}
            if candidates:
                return self._result(candidates, "DOI")
            if not repair_doi:
                return {"status": "ambiguous", "method": "DOI com metadados incompatíveis", "candidates": sorted(direct)}
        by_title = self.by_title.get(normal(entry.get("title", "")), set())
        # ISBN de anais identifica um volume, não um artigo: exige título compatível.
        by_isbn = set().union(*(self.by_isbn.get(v, set()) for v in isbn(entry)))
        pool = by_title | by_isbn
        candidates, conflict = set(), set()
        for i in pool:
            other = self.records[i]["entry"]
            if not compatible(entry, other):
                conflict.add(i)
                continue
            od = doi(other.get("doi", ""))
            if d and od and d != od and not repair_doi:
                conflict.add(i)
                continue
            candidates.add(i)
        if candidates:
            return self._result(candidates, "Título/ano/autores" + ("; DOI reparável" if repair_doi else ""))
        if conflict:
            return {"status": "ambiguous", "method": "Título semelhante, versão/edição/autoria divergente", "candidates": sorted(conflict)}
        return {"status": "missing", "method": "Sem correspondência", "candidates": []}

    def _result(self, candidates: set[int], method: str) -> dict:
        # Repetições idênticas em exports da mesma base não criam ambiguidade.
        groups = defaultdict(list)
        for i in sorted(candidates):
            record = self.records[i]
            signature = tuple(sorted((k, v) for k, v in record["entry"].items() if k != "ID"))
            if record.get("zotero"):
                signature = ("zotero", record["zotero"]["libraryID"], record["zotero"]["key"])
            groups[signature].append(i)
        chosen = [values[0] for values in groups.values()]
        return {"status": "matched" if len(chosen) == 1 else "ambiguous", "method": method, "candidates": chosen}
