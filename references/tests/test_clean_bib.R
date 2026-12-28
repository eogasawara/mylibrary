# Run from the repository root: Rscript --vanilla references/tests/test_clean_bib.R
# Base R only: extract the function without loading unrelated utility packages.
args <- commandArgs(trailingOnly = FALSE)
script <- sub("^--file=", "", args[grepl("^--file=", args)])
if (length(script) == 0L) stop("Run this test with Rscript")
ref_dir <- dirname(dirname(normalizePath(script)))
expressions <- parse(file.path(ref_dir, "ref_utils.R"), encoding = "UTF-8")
is_clean_bib <- function(expr) {
  is.call(expr) && identical(expr[[1]], as.name("<-")) && identical(expr[[2]], as.name("cleanBib"))
}
eval(Filter(is_clean_bib, as.list(expressions))[[1]])

with_bib <- function(lines, test) {
  path <- tempfile(fileext = ".bib")
  on.exit(unlink(path))
  writeLines(enc2utf8(lines), path, useBytes = TRUE)
  test(path)
}
read_bib <- function(path) readLines(path, encoding = "UTF-8", warn = FALSE)
keys <- function(lines) grep("^@(?:article|book|misc|inproceedings)[({]", lines, value = TRUE, perl = TRUE)

# Odd quotes in braced values must not consume the following references.
fixture <- c(
  "% Keep this comment", '@string{publisher = "Example"}',
  "@article{first,", "  title = {{Preserve {Case}}},",
  '  abstract = {A review with three "quotes" and one more " here.},',
  "  keywords = {temporary},", "  note = {temporary},", "  copyright = {temporary},",
  "  volume = {10},", "  number = {2},", "  url = {https://example.org},",
  "  urldate = {2026-12-28},", "  doi = {10.1234/example}", "}",
  "@book{second,", "  title = {Ciência de dados},", '  month = jan # " and " # feb,',
  "  url = {https://example.org/book},", "  number = {3}", "}")
with_bib(fixture, function(path) {
  summary <- cleanBib(path)
  output <- read_bib(path)
  stopifnot(summary$entries == 2L, identical(keys(fixture), keys(output)),
            all(fixture[c(1, 2, 4, 17, 18, 19, 20)] %in% output),
            !any(grepl("^  (abstract|keywords|note|copyright) =", output)),
            "  volume = {10}," %in% output, !"  number = {2}," %in% output,
            !"  url = {https://example.org}," %in% output,
            !any(grepl("^  urldate", output)), "  doi = {10.1234/example}" %in% output)
  first <- readBin(path, "raw", n = file.info(path)$size)
  cleanBib(path)
  stopifnot(identical(first, readBin(path, "raw", n = file.info(path)$size)))
})

# Quoted/multiline values, escapes, concatenation, parentheses, and no final comma.
with_bib(c("@article(quoted,", '  title = "A {protected "quote"} and \\"escaped\\" title",',
           "  abstract = {First line with an odd quote: \"",
           "and an escaped brace \\{ and a percent % inside the value.", "Last line.},",
           "  note = \"remove \" #", '    "this too",',
           "  doi = {}", ")", "@misc{last,", "  year = 2026", "}"), function(path) {
  before <- read_bib(path)
  cleanBib(path, doi = TRUE)
  after <- read_bib(path)
  stopifnot(identical(keys(before), keys(after)), before[2] %in% after,
            "  year = 2026" %in% after, !any(grepl("^  (abstract|note|doi) =", after)))
})

# Empty DOI must not remove URL. Retained multiline values stay byte-for-byte.
with_bib(c("@misc{empty,", "  title = {A multiline", "    title},",
           "  doi = { },", "  volume = {},", "  number = {2},",
           "  url = {https://example.org},", "  urldate = {2026}", "}"), function(path) {
  before <- read_bib(path)
  cleanBib(path)
  stopifnot(identical(before, read_bib(path)))
})

with_bib(c("@misc{comments,", "  number = {2},", "  url = {https://example.org},",
           "  doi = {},", "  volume = { } % inline comment", "% trailing comment", "}"), function(path) {
  before <- read_bib(path)
  cleanBib(path)
  stopifnot(identical(before, read_bib(path)))
})

# Malformed/unsupported input must fail without rewriting even the good prefix.
bad_inputs <- list(
  c("@article{broken,", "  title = {Unclosed"),
  c("@article{broken,", '  title = "Unclosed', "}"),
  c("@article{broken,", "  title = {A}", "  year = 2026,", "}"),
  c("@article{broken,", "  title = {A}, year = 2026", "}"),
  c("@article{broken, title = {A}}"),
  c("@string{unclosed = {A}"))
for (bad in bad_inputs) {
  with_bib(c("@misc{good,", "  year = 2020,", "}", bad), function(path) {
    original <- readBin(path, "raw", n = file.info(path)$size)
    result <- tryCatch(cleanBib(path), error = identity)
    stopifnot(inherits(result, "error"),
              identical(original, readBin(path, "raw", n = file.info(path)$size)))
  })
}

# The repository example previously lost its final DOI/entry without a comma.
example <- read_bib(file.path(ref_dir, "example_data", "clean_references.bib"))
with_bib(example, function(path) {
  cleanBib(path)
  after <- read_bib(path)
  stopifnot(identical(keys(example), keys(after)), any(grepl("^  doi =", after)))
})
cat("cleanBib regression tests passed\n")
