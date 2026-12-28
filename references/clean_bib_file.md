---
title: "Clean a Single BibTeX File"
date: "2026-03-23"
output: html_document
---

Overview

Clean one `.bib` file while preserving citation keys, entry order, capitalization, nested braces, and the formatting of retained fields.

`cleanBib()` removes `abstract`, `keywords`, `note`, and `copyright`. When an entry has a nonempty DOI, it also removes `url` and `urldate`. It removes `number` when both `volume` and `number` are nonempty. DOI is preserved by default; use `doi = TRUE` to remove it too.

The cleaner scans field values incrementally. It supports multiline values, escaped delimiters, string concatenation, and a final field without a trailing comma. Quotes inside braced values are ordinary text and do not need to occur in pairs. Keep entry headers, individual fields, and entry-closing delimiters on separate lines; unsupported layouts and incomplete entries raise an error before the original file is rewritten.

The input file is overwritten after successful parsing. Make a backup before cleaning an important bibliography, for example `file.copy(bib_file, paste0(bib_file, ".bak"))`.

Setup


``` r
knitr::opts_chunk$set(message = FALSE, warning = FALSE)
source("https://raw.githubusercontent.com/eogasawara/mylibrary/refs/heads/main/references/ref_utils.R")
# As duas linhas abaixo sao apenas para o cenario de teste desta documentacao.
# Em uso real, basta remover esse bloco e configurar corretamente as variaveis
# de entrada para apontarem para os seus arquivos reais.
source("https://raw.githubusercontent.com/eogasawara/mylibrary/refs/heads/main/references/reference_examples_setup.R")
download_reference_example_files()
```

Inputs


``` r
bib_file <- "clean_references.bib" # arquivo .bib no diretorio atual
```

Clean


``` r
cleanBib(bib_file)
cat("Cleaning completed for:", bib_file, "\n")
```

```
## Cleaning completed for: clean_references.bib
```

