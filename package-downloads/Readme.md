# Package Downloads

This folder tracks historical download counts for the Data Analytics Lab (DAL) packages published on **CRAN (R)** and **PyPI (Python)**, based on the official list at <https://eic.cefet-rj.br/~dal>.

## Tracked Packages

- **R (CRAN):** `daltoolbox`, `harbinger`, `tspredit`, `daltoolboxdp`, `heimdall`, `gstsm`, `STMotif`, `TSPred`
- **Python (PyPI):** `pydaltoolbox`, `pyharbinger`, `pytspredit`, `pydaltoolboxdp`, `dalheimdall`

## Files

- [Package Downloads CLI & Chart Generator](package_downloads.py) — Queries `cranlogs.r-pkg.org` and `pypistats.org`, prints a unified R + Python table, exports `downloads_summary.csv`, and generates publication-ready charts under `fig/`.
- [Unified Summary CSV](downloads_summary.csv) — Latest combined R + Python download counts.
- [CRAN and PyPI Package Downloads Walkthrough](package-usage.md) — R Markdown walkthrough for CRAN downloads over time and daily country distribution.

## Charts

![DAL Total Downloads](fig/dal_downloads_total.png)

![DAL Downloads by Package](fig/dal_downloads_by_package.png)

## Quick Run

```bash
python package-downloads/package_downloads.py
```

Optional flags:
- `--without-mirrors`: exclude PyPI mirrors for a stricter PyPI download count.
- `--no-charts`: skip PNG generation and print/export the unified table only.
