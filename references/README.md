# References Utilities and Examples

## Fluxo atual de curadoria — Python

O fluxo numerado de curadoria agora tem uma entrada única em Python, sem dependência de R:

```powershell
# A partir da raiz do mylibrary; ambiente local já preparado nesta máquina.
.\references\.venv\Scripts\curadoria.exe --help
```

O [roteiro completo das dez etapas](FLUXO_CURADORIA.md) cobre conciliação com a base curada,
consultas Scopus feitas pelo usuário, revisão manual, entrada final no Zotero, atualização segura
das citações e promoção seletiva para os sete BIBs globais. O Zotero é utilizado depois da
conciliação; nenhuma mesclagem intermediária é necessária. As etapas que alteram TEX/BIBs
produzem uma prévia e exigem `--apply` para aplicar aquele plano.

O estado operacional fica em `.curadoria/` dentro de cada projeto. Isso não cria um catálogo
bibliográfico central: os sete BIBs temáticos continuam separados.

Testes do fluxo Python:

```powershell
.\references\.venv\Scripts\python.exe -m unittest discover -s references/tests -p test_curadoria.py -v
```

Para a personalização do Zotero que guarda `Cited by` em `rights`, veja também
[como recarregar os translators e conferir a versão ativa](ZOTERO_TRANSLATORS.md).
O guia registra o comando `Zotero.Translators.reinit()` e distingue importação BibTeX,
captura pelo site e importação RIS.

## Utilidades e exemplos anteriores em R

Os scripts R abaixo foram preservados para compatibilidade e consulta. O fluxo de curadoria
passou para Python; a exportação de Google Scholar continua disponível apenas no utilitário R
anterior, pois não faz parte desse fluxo. As equivalências dos demais comandos estão no roteiro.

This folder centralizes utilities, citation styles, and rendered examples to manage BibTeX/LaTeX references.

## Structure

- `ref_utils.R` — Core R utilities for BibTeX cleaning, merging, query string generation, LaTeX include expansion, key mapping, unused-reference pruning, and Google Scholar export.
  - Remote (pinned to main branch): `source("https://raw.githubusercontent.com/eogasawara/mylibrary/refs/heads/main/references/ref_utils.R")`
- `csl/` — Citation style files (`.csl`):
  - `csl/abnt.csl` — ABNT style.
  - `csl/ieee.csl` — IEEE style.
  - `csl/sbc.csl` — SBC (Brazilian Computing Society) style.
- `tools/` — Auxiliary tools (e.g., `tools/bibtex.js` BibTeX translator/utility script).
- `r/` — Extracted R scripts for each use case.

## Capabilities

- Read, clean, and merge BibTeX files.
- Build boolean query strings by DOI or title.
- Map old→new citation keys and substitute them in `.tex` files.
- Expand LaTeX includes (`\input{}`, `\include{}`, `\import{}`, `\subimport{}`).
- Detect and remove unused references.
- Export publications from Google Scholar.

## Examples

- [Build Query Strings from BibTeX](build_query_strings.md) — Generate boolean search expressions from DOI fields or normalized titles.
- [Check BibTeX File for Issues](check_bib_errors.md) — Validate entries and report missing fields or common inconsistencies.
- [Clean a Single BibTeX File](clean_bib_file.md) — Normalize one bibliography file before reuse.
- [Clean All BibTeX Files in a Directory](clean_bibs_dir.md) — Apply the cleaning workflow to every `.bib` file in a directory tree.
- [Expand LaTeX Includes](expand_tex_includes.md) — Resolve `\input{}`, `\include{}`, `\import{}`, and related directives into a single expanded file.
- [Export Google Scholar Publications](export_scholar_publications.md) — Collect an author's publications and export the result to a spreadsheet.
- [Find and Remove Unused References in a Directory](find_and_remove_unused_refs_dir.md) — Detect unused citation keys across multiple `.tex` files and prune the bibliography.
- [Find and Remove Unused References in a Single File](find_and_remove_unused_refs_single.md) — Detect unused citation keys for one main LaTeX document and prune the bibliography.
- [Map and Replace Reference Keys in a Directory](map_ref_keys_and_replace_dir.md) — Update BibTeX keys and propagate the replacements across a directory of LaTeX files.
- [Map and Replace Reference Keys in a Single File](map_ref_keys_and_replace_single.md) — Update BibTeX keys and rewrite citations in one LaTeX document.
- [Merge BibTeX Files Pairwise](merge_bibs_pairwise.md) — Reconcile multiple `.bib` files through pairwise merges.
- [Print DOI URLs](print_doi_urls.md) — Emit `https://doi.org/...` links for entries that contain DOI values.
- [Union of BibTeX Files](union_bibs.md) — Build a consolidated bibliography from a directory of source files.

## Usage & Reproducibility

- Required R packages include `RefManageR`, `dplyr`, `stringr`, `writexl`, `readxl`, `scholar`, and base R dependencies.
- Replace placeholder paths in each example (e.g., `path/to/references.bib`) with your local files.
- The rendered notebooks source `ref_utils.R` from GitHub to avoid local path issues; for offline runs, switch to `source("ref_utils.R")`.

## BibTeX cleaning

`cleanBib(path, doi = FALSE)` removes abstracts, keywords, notes, and copyright fields. It removes URL/access-date fields when a DOI is present, and issue numbers when a nonempty volume and issue number are both available. Other fields, citation keys, entry order, capitalization, and nested braces are preserved. See [the single-file example](clean_bib_file.md) for the full behavior and supported layout.

The parser processes each new line once instead of repeatedly rescanning an accumulated field. Unpaired quotes inside `{...}` are allowed. Incomplete input raises an error before writing; keep a backup because a successful call overwrites its input.

Run the cleaning regression tests from the repository root (base R only; unrelated utility packages are not loaded):

```sh
Rscript --vanilla references/tests/test_clean_bib.R
```
