"""Citações literais e grafo de includes; não substitui texto indiscriminadamente."""
from __future__ import annotations

from dataclasses import dataclass
from pathlib import Path
import re

from .bib import CuratorError

CITE = set("cite Cite citet citep citealt citealp citeauthor Citeauthor citefullauthor citeyear Citeyear citeyearpar citenum autocite Autocite parencite Parencite textcite Textcite footcite footcitetext smartcite supercite nocite fullcite footfullcite notecite pnotecite citeurl citetitle citefield".split())
MULTI = set("cites Cites autocites Autocites parencites Parencites textcites Textcites footcites smartcites".split())
COMMAND = re.compile(r"(?<!\\)\\([A-Za-z]+)(\*)?")


def mask(text: str) -> str:
    chars = list(text)
    environment = re.compile(r"\\begin\{(verbatim\*?|Verbatim|lstlisting|minted|comment)\}")
    verb = re.compile(r"\\verb\*?([^A-Za-z\s])")
    i = 0
    while i < len(text):
        if text[i] == "%":
            end = text.find("\n", i)
            end = len(text) if end < 0 else end
            chars[i:end] = " " * (end - i)
            i = end
        elif text[i] == "\\":
            begin = environment.match(text, i)
            inline = verb.match(text, i)
            if begin:
                ending = "\\end{" + begin[1] + "}"
                end = text.find(ending, begin.end())
                if end < 0:
                    raise CuratorError(f"Ambiente sem fechamento: {begin[1]}")
                end += len(ending)
                chars[i:end] = " " * (end - i)
                i = end
            elif inline:
                end = text.find(inline[1], inline.end())
                newline = text.find("\n", inline.end())
                if end < 0 or (newline >= 0 and newline < end):
                    raise CuratorError("Comando verb sem fechamento")
                end += 1
                chars[i:end] = " " * (end - i)
                i = end
            else:
                i += 2  # Também consome \% e \\ sem transformar o próximo caractere em comando.
        else:
            i += 1
    return "".join(chars)


def skip_space(text: str, position: int) -> int:
    while position < len(text) and text[position].isspace():
        position += 1
    return position


def group(text: str, position: int, opening="{", closing="}") -> tuple[int, int, int]:
    position = skip_space(text, position)
    if position >= len(text) or text[position] != opening:
        raise CuratorError(f"Argumento LaTeX literal esperado na posição {position}")
    start, depth, i = position + 1, 1, position + 1
    while i < len(text):
        if text[i] == "\\":
            i += 2
            continue
        depth += (text[i] == opening) - (text[i] == closing)
        if not depth:
            return start, i, i + 1
        i += 1
    raise CuratorError(f"Argumento LaTeX incompleto na posição {position}")


@dataclass
class Citation:
    start: int
    end: int
    keys: list[str]


def citations(text: str) -> list[Citation]:
    visible = mask(text)
    found = []
    for match in COMMAND.finditer(visible):
        name = match[1]
        if name not in CITE | MULTI:
            if "cite" in name.lower() and name not in {"citestyle", "setcitestyle", "DeclareCiteCommand", "DeclareMultiCiteCommand", "CiteCommand"}:
                raise CuratorError(f"Comando de citação não suportado; revisão necessária: \\{name}")
            continue
        position = match.end()
        while True:
            position = skip_space(visible, position)
            while position < len(visible) and visible[position] == "[":
                _, _, position = group(visible, position, "[", "]")
                position = skip_space(visible, position)
            if position >= len(visible) or visible[position] != "{":
                if name not in MULTI:
                    raise CuratorError(f"Citação sem argumento literal: \\{name}")
                break
            start, end, position = group(visible, position)
            if "#" in text[start:end] or "\\" in text[start:end]:
                raise CuratorError(f"Citação dinâmica precisa de revisão: {text[start:end]}")
            found.append(Citation(start, end, [k.strip() for k in visible[start:end].split(",") if k.strip()]))
            if name not in MULTI:
                break
    return found


def replace_citations(text: str, mapping: dict[str, str]) -> str:
    visible = mask(text)
    output = text
    for citation in reversed(citations(text)):
        source = text[citation.start:citation.end]
        # Usa posições do texto mascarado para preservar também comentários no argumento.
        replaced = source
        for token in reversed(list(re.finditer(r"[^\s,%]+", visible[citation.start:citation.end]))):
            replaced = replaced[:token.start()] + mapping.get(token[0], token[0]) + replaced[token.end():]
        output = output[:citation.start] + replaced + output[citation.end:]
    return output


def read(path: Path) -> str:
    try:
        return path.read_bytes().decode("utf-8")
    except UnicodeDecodeError as exc:
        raise CuratorError(f"TEX deve estar em UTF-8: {path}") from exc


def graph(project: Path, main: Path) -> list[Path]:
    project, main = project.resolve(), main.resolve()
    visited, active, files = set(), set(), []

    def visit(path: Path, base: Path):
        path = path.resolve()
        if not path.is_relative_to(project):
            raise CuratorError(f"Include fora do projeto: {path}")
        if not path.is_file():
            raise CuratorError(f"Include ausente: {path}")
        token = (path, base)
        if token in active:
            raise CuratorError(f"Ciclo de includes: {path}")
        if token in visited:
            return
        visited.add(token)
        active.add(token)
        if path not in files:
            files.append(path)
        text = mask(read(path))
        for match in COMMAND.finditer(text):
            name = match[1]
            if name not in {"input", "include", "import", "subimport", "subfile"}:
                continue
            start, end, position = group(text, match.end())
            first = text[start:end].strip()
            if any(c in first for c in "\\#{}"):
                raise CuratorError(f"Include dinâmico precisa de revisão: {first}")
            child_base = base
            if name in {"import", "subimport"}:
                start, end, _ = group(text, position)
                child_base = (base / first).resolve()
                first = text[start:end].strip()
            relative = Path(first)
            if not relative.suffix:
                relative = relative.with_suffix(".tex")
            visit(child_base / relative, child_base)
        active.remove(token)

    visit(main, main.parent)
    return files


def literal_keys(project: Path, main: Path) -> tuple[set[str], list[Path]]:
    files = graph(project, main)
    keys = {key for path in files for citation in citations(read(path)) for key in citation.keys if key != "*"}
    return keys, files
