"""Equivalentes Python das utilidades BibTeX/LaTeX usadas no fluxo antigo."""
from pathlib import Path
import re

from . import bib, latex
from .bib import CuratorError
from .publishing import key_mapping
from .storage import atomic, json_write


def clean(source: Path, output: Path):
    if source.resolve() == output.resolve():
        raise CuratorError("Use uma saída diferente para preservar o BIB original")
    entries = bib.read(source)
    for entry in entries:
        for field in ["abstract", "keywords", "note", "copyright"]:
            entry.pop(field, None)
        if bib.doi(entry.get("doi", "")):
            entry.pop("url", None)
            entry.pop("urldate", None)
        if entry.get("volume") and entry.get("number"):
            entry.pop("number", None)
    atomic(output, bib.dumps(entries))
    return {"entries": len(entries), "output": str(output)}


def union(sources: list[Path], output: Path):
    if output.resolve() in {p.resolve() for p in sources}:
        raise CuratorError("A união não pode sobrescrever uma das entradas")
    entries = {}
    for path in sources:
        for entry in bib.read(path):
            if entry["ID"] in entries and entries[entry["ID"]] != entry:
                raise CuratorError("Chave repetida com metadados diferentes: " + entry["ID"])
            entries[entry["ID"]] = entry
    atomic(output, bib.dumps(list(entries.values())))
    return {"entries": len(entries), "output": str(output)}


def map_keys(old: Path, new: Path, output: Path):
    if output.resolve() in {old.resolve(), new.resolve()}:
        raise CuratorError("O mapa não pode sobrescrever um BIB de entrada")
    state = {"references": [{"id": e["ID"], "original": e, "working": e} for e in bib.read(old)]}
    mapping, _ = key_mapping(state, bib.read(new))
    json_write(output, mapping)
    return {"keys": len(mapping), "output": str(output)}


def unused(project: Path, main: Path, source: Path):
    keys, _ = latex.literal_keys(project, main)
    entries = bib.read(source)
    # nocite{*} torna todas as entradas usadas.
    if any("*" in c.keys for p in latex.graph(project, main) for c in latex.citations(latex.read(p))):
        return {"unused": [], "unknown": sorted(keys - {e['ID'] for e in entries})}
    return {"unused": sorted({e["ID"] for e in entries} - keys), "unknown": sorted(keys - {e['ID'] for e in entries})}


def expand(project: Path, main: Path, output: Path):
    # O scanner valida limites e ciclos. Expansão é uma saída separada para inspeção.
    files = latex.graph(project, main)
    if output.resolve() in {p.resolve() for p in files}:
        raise CuratorError("A expansão não pode sobrescrever um TEX de entrada")

    def visit(path: Path, base: Path):
        text = latex.read(path)
        visible, edits = latex.mask(text), []
        for match in latex.COMMAND.finditer(visible):
            name = match[1]
            if name not in {"input", "include", "import", "subimport", "subfile"}:
                continue
            start, end, final = latex.group(visible, match.end())
            relative, child_base = visible[start:end].strip(), base
            if name in {"import", "subimport"}:
                child_base = (base / relative).resolve()
                start, end, final = latex.group(visible, final)
                relative = visible[start:end].strip()
            child = Path(relative)
            if not child.suffix:
                child = child.with_suffix(".tex")
            child = (child_base / child).resolve()
            edits.append((match.start(), final, visit(child, child_base)))
        for start, end, replacement in reversed(edits):
            text = text[:start] + replacement + text[end:]
        return text

    atomic(output, visit(main.resolve(), main.resolve().parent))
    return {"files": len(files), "output": str(output)}
