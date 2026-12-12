#!/usr/bin/env python3
"""Query historical download counts for DAL R (CRAN) and Python (PyPI) packages,
print a unified summary table, export CSV, and generate publication-ready charts.

Package list source: https://eic.cefet-rj.br/~dal

Usage:
    python package-downloads/package_downloads.py
    python package-downloads/package_downloads.py --without-mirrors
"""

from __future__ import annotations

import argparse
import csv
import json
import pathlib
import sys
import urllib.error
import urllib.request
from collections import defaultdict
from datetime import date, datetime

CRAN_PACKAGES = [
    "daltoolbox",
    "harbinger",
    "tspredit",
    "daltoolboxdp",
    "heimdall",
    "gstsm",
    "STMotif",
    "TSPred",
]

PYPI_PACKAGES = [
    "pydaltoolbox",
    "pyharbinger",
    "pytspredit",
    "pydaltoolboxdp",
    "dalheimdall",
]

MILESTONE_750K = 750_000
MILESTONE_1M = 1_000_000
CRAN_START_DATE = "2012-10-01"
HEADERS = {"User-Agent": "mylibrary-package-downloads/2.0"}


def fetch_json(url: str) -> dict | list:
    req = urllib.request.Request(url, headers=HEADERS)
    with urllib.request.urlopen(req, timeout=30) as resp:
        return json.loads(resp.read().decode("utf-8"))


def fetch_cran_daily(packages: list[str], start_date: str = CRAN_START_DATE) -> dict[str, dict[str, int]]:
    """Return {pkg: {'YYYY-MM': monthly_downloads}} from cranlogs.r-pkg.org."""
    end_date = date.today().isoformat()
    monthly_by_pkg: dict[str, dict[str, int]] = {}
    for pkg in packages:
        url = f"https://cranlogs.r-pkg.org/downloads/daily/{start_date}:{end_date}/{pkg}"
        data = fetch_json(url)
        monthly: dict[str, int] = defaultdict(int)
        for entry in data:
            for row in entry.get("downloads", []):
                count = int(row.get("downloads", 0))
                if count > 0:
                    ym = row["day"][:7]
                    monthly[ym] += count
        monthly_by_pkg[pkg] = dict(monthly)
    return monthly_by_pkg


def fetch_pypi_daily(packages: list[str], include_mirrors: bool = True) -> dict[str, dict[str, int]]:
    """Return {pkg: {'YYYY-MM': monthly_downloads}} from pypistats.org."""
    category = "with_mirrors" if include_mirrors else "without_mirrors"
    monthly_by_pkg: dict[str, dict[str, int]] = {}
    for pkg in packages:
        stats = fetch_json(f"https://pypistats.org/api/packages/{pkg}/overall")
        monthly: dict[str, int] = defaultdict(int)
        for row in stats.get("data", []):
            if row.get("category") == category:
                count = int(row.get("downloads", 0))
                if count > 0:
                    ym = row["date"][:7]
                    monthly[ym] += count
        monthly_by_pkg[pkg] = dict(monthly)
    return monthly_by_pkg


def build_unified_rows(
    cran_monthly: dict[str, dict[str, int]],
    pypi_monthly: dict[str, dict[str, int]],
) -> list[dict]:
    rows = []
    for pkg, m in cran_monthly.items():
        rows.append(
            {
                "package": pkg,
                "ecosystem": "R (CRAN)",
                "first_month": min(m.keys()) if m else "",
                "last_month": max(m.keys()) if m else "",
                "downloads": sum(m.values()),
                "monthly": m,
            }
        )
    for pkg, m in pypi_monthly.items():
        rows.append(
            {
                "package": pkg,
                "ecosystem": "Python (PyPI)",
                "first_month": min(m.keys()) if m else "",
                "last_month": max(m.keys()) if m else "",
                "downloads": sum(m.values()),
                "monthly": m,
            }
        )
    rows.sort(key=lambda r: r["downloads"], reverse=True)
    total = sum(r["downloads"] for r in rows) or 1
    for r in rows:
        r["share_pct"] = r["downloads"] / total * 100.0
    return rows


def print_unified_table(rows: list[dict], include_mirrors: bool) -> None:
    total = sum(r["downloads"] for r in rows)
    cran_total = sum(r["downloads"] for r in rows if r["ecosystem"] == "R (CRAN)")
    pypi_total = sum(r["downloads"] for r in rows if r["ecosystem"] == "Python (PyPI)")
    mirror_label = "with mirrors" if include_mirrors else "without mirrors"

    print(f"=== DAL Package Downloads — Unified R (CRAN) + Python (PyPI {mirror_label}) ===")
    print(f"{'Package':<18} {'Ecosystem':<15} {'Since':<9} {'Downloads':>11} {'Share':>8}")
    print("-" * 65)
    for r in rows:
        print(
            f"{r['package']:<18} {r['ecosystem']:<15} {r['first_month']:<9} "
            f"{r['downloads']:>11,} {r['share_pct']:>7.2f}%"
        )
    print("-" * 65)
    print(f"{'Subtotal R (CRAN)':<34} {'':<9} {cran_total:>11,} {cran_total / total * 100:>7.2f}%")
    print(f"{'Subtotal Python (PyPI)':<34} {'':<9} {pypi_total:>11,} {pypi_total / total * 100:>7.2f}%")
    print(f"{'GRAND TOTAL':<34} {'':<9} {total:>11,} {'100.00%':>8}")
    print()
    print(f"Progress to 1,000,000: {total / MILESTONE_1M * 100:.2f}% (remaining: {max(0, MILESTONE_1M - total):,})")


def save_csv(rows: list[dict], out_csv: pathlib.Path) -> None:
    out_csv.parent.mkdir(parents=True, exist_ok=True)
    with out_csv.open("w", newline="", encoding="utf-8") as f:
        writer = csv.writer(f)
        writer.writerow(["package", "ecosystem", "first_month", "last_month", "downloads", "share_pct"])
        for r in rows:
            writer.writerow(
                [
                    r["package"],
                    r["ecosystem"],
                    r["first_month"],
                    r["last_month"],
                    r["downloads"],
                    f"{r['share_pct']:.2f}",
                ]
            )


def month_range(start_ym: str, end_ym: str) -> list[str]:
    sy, sm = map(int, start_ym.split("-"))
    ey, em = map(int, end_ym.split("-"))
    out = []
    y, m = sy, sm
    while (y, m) <= (ey, em):
        out.append(f"{y:04d}-{m:02d}")
        m += 1
        if m > 12:
            m = 1
            y += 1
    return out


def generate_charts(rows: list[dict], fig_dir: pathlib.Path, include_mirrors: bool) -> tuple[pathlib.Path, pathlib.Path]:
    import matplotlib.dates as mdates
    import matplotlib.pyplot as plt
    import matplotlib.ticker as mticker

    fig_dir.mkdir(parents=True, exist_ok=True)

    all_months_present = sorted({ym for r in rows for ym in r["monthly"].keys()})
    months = month_range(all_months_present[0], all_months_present[-1])
    dates = [datetime.strptime(ym + "-01", "%Y-%m-%d") for ym in months]

    cran_cum = []
    pypi_cum = []
    total_cum = []
    c_acc = 0
    p_acc = 0
    for ym in months:
        c_acc += sum(r["monthly"].get(ym, 0) for r in rows if r["ecosystem"] == "R (CRAN)")
        p_acc += sum(r["monthly"].get(ym, 0) for r in rows if r["ecosystem"] == "Python (PyPI)")
        cran_cum.append(c_acc)
        pypi_cum.append(p_acc)
        total_cum.append(c_acc + p_acc)

    grand_total = total_cum[-1]
    cran_total = cran_cum[-1]
    pypi_total = pypi_cum[-1]

    plt.rcParams.update(
        {
            "font.family": "DejaVu Sans",
            "axes.edgecolor": "#CCCCCC",
            "axes.linewidth": 0.8,
        }
    )

    # ------------------------------------------------------------------
    # Chart 1: Cumulative Total Downloads (R + Python) toward 1M in 2027
    # ------------------------------------------------------------------
    fig, ax = plt.subplots(figsize=(10.5, 5.8), dpi=300)
    fig.patch.set_facecolor("white")
    ax.set_facecolor("white")

    ax.fill_between(dates, 0, cran_cum, color="#1F5AA6", alpha=0.22, label=f"R / CRAN ({cran_total:,})")
    ax.fill_between(dates, cran_cum, total_cum, color="#F2A900", alpha=0.35, label=f"Python / PyPI ({pypi_total:,})")
    ax.plot(dates, total_cum, color="#0D3B66", linewidth=2.6, label=f"Total acumulado ({grand_total:,})")

    # Milestones
    ax.axhline(MILESTONE_750K, color="#2E7D32", linestyle="--", linewidth=1.3, alpha=0.9)
    ax.text(
        dates[2],
        MILESTONE_750K + 18_000,
        "Marco atingido: 750.000 downloads",
        color="#2E7D32",
        fontsize=9.5,
        fontweight="bold",
    )

    ax.axhline(MILESTONE_1M, color="#C62828", linestyle=":", linewidth=1.5, alpha=0.9)
    ax.text(
        dates[2],
        MILESTONE_1M + 18_000,
        "Meta 2027: 1.000.000 downloads",
        color="#C62828",
        fontsize=9.5,
        fontweight="bold",
    )

    # Highlight latest point
    ax.scatter([dates[-1]], [grand_total], color="#0D3B66", s=55, zorder=5)
    ax.annotate(
        f"{grand_total:,}\n({grand_total / MILESTONE_1M * 100:.1f}% de 1M)",
        xy=(dates[-1], grand_total),
        xytext=(-145, 22),
        textcoords="offset points",
        fontsize=9.5,
        fontweight="bold",
        color="#0D3B66",
        bbox=dict(boxstyle="round,pad=0.35", facecolor="#F4F8FC", edgecolor="#0D3B66", linewidth=1.0),
        arrowprops=dict(arrowstyle="->", color="#0D3B66", lw=1.2),
    )

    ax.set_title(
        "DAL (UFCIRJ) — Histórico Acumulado de Downloads (R + Python)",
        fontsize=13.5,
        fontweight="bold",
        color="#1A1A1A",
        pad=14,
    )
    ax.set_xlabel("Ano", fontsize=10.5, color="#333333")
    ax.set_ylabel("Downloads acumulados", fontsize=10.5, color="#333333")
    ax.set_ylim(0, 1_120_000)
    ax.yaxis.set_major_formatter(mticker.FuncFormatter(lambda x, _: f"{int(x/1000):,}k" if x > 0 else "0"))
    ax.xaxis.set_major_locator(mdates.YearLocator(1))
    ax.xaxis.set_major_formatter(mdates.DateFormatter("%Y"))
    ax.grid(axis="y", linestyle="-", alpha=0.25, color="#999999")
    ax.spines["top"].set_visible(False)
    ax.spines["right"].set_visible(False)
    ax.legend(loc="center left", frameon=True, facecolor="white", edgecolor="#DDDDDD", fontsize=9.5)

    mirror_note = "com mirrors" if include_mirrors else "sem mirrors"
    fig.text(
        0.01,
        0.01,
        f"Fonte: cranlogs.r-pkg.org (8 pacotes R) e pypistats.org ({mirror_note}, 5 pacotes Python) | eic.cefet-rj.br/~dal | Atualizado em {date.today().isoformat()}",
        fontsize=7.8,
        color="#666666",
    )
    plt.tight_layout(rect=[0, 0.03, 1, 1])
    total_path = fig_dir / "dal_downloads_total.png"
    fig.savefig(total_path, dpi=300)
    plt.close(fig)

    # ------------------------------------------------------------------
    # Chart 2: Cumulative Downloads Over Time by Package (Lines)
    # ------------------------------------------------------------------
    fig, ax = plt.subplots(figsize=(11.5, 6.2), dpi=300)
    fig.patch.set_facecolor("white")
    ax.set_facecolor("white")

    r_colors = [
        "#0D3B66",
        "#1D70B8",
        "#2E8B57",
        "#6A4C93",
        "#008B8B",
        "#4E79A7",
        "#59A14F",
        "#8C564B",
    ]
    py_colors = [
        "#E67E22",
        "#D35400",
        "#F39C12",
        "#C0392B",
        "#E84393",
    ]
    r_idx = 0
    py_idx = 0

    for r in rows:
        cum = []
        acc = 0
        for ym in months:
            acc += r["monthly"].get(ym, 0)
            cum.append(acc)

        is_r = r["ecosystem"] == "R (CRAN)"
        if is_r:
            color = r_colors[r_idx % len(r_colors)]
            r_idx += 1
            ls = "-"
            lw = 2.2 if r["downloads"] >= 100_000 else 1.7
            tag = "R"
        else:
            color = py_colors[py_idx % len(py_colors)]
            py_idx += 1
            ls = "--"
            lw = 1.8
            tag = "Py"

        label = f"{r['package']} [{tag}] — {r['downloads']:,}"
        # Start plotting from first active month so lines emerge cleanly
        first_idx = next((i for i, v in enumerate(cum) if v > 0), 0)
        start_plot = max(0, first_idx - 1)
        ax.plot(dates[start_plot:], cum[start_plot:], label=label, color=color, linestyle=ls, linewidth=lw)

    ax.set_title(
        "DAL (UFCIRJ) — Downloads Acumulados por Pacote (R / CRAN e Python / PyPI)",
        fontsize=13,
        fontweight="bold",
        color="#1A1A1A",
        pad=14,
    )
    ax.set_xlabel("Ano", fontsize=10.5, color="#333333")
    ax.set_ylabel("Downloads acumulados", fontsize=10.5, color="#333333")
    ax.yaxis.set_major_formatter(mticker.FuncFormatter(lambda x, _: f"{int(x/1000):,}k" if x > 0 else "0"))
    ax.xaxis.set_major_locator(mdates.YearLocator(1))
    ax.xaxis.set_major_formatter(mdates.DateFormatter("%Y"))
    ax.grid(axis="y", linestyle="-", alpha=0.25, color="#999999")
    ax.spines["top"].set_visible(False)
    ax.spines["right"].set_visible(False)
    ax.legend(
        title="Pacote [Ecossistema] — Total",
        title_fontsize=9,
        fontsize=8.5,
        loc="center left",
        bbox_to_anchor=(1.01, 0.5),
        frameon=True,
        facecolor="white",
        edgecolor="#DDDDDD",
    )

    fig.text(
        0.01,
        0.01,
        f"Linhas sólidas: R (CRAN) | Linhas tracejadas: Python (PyPI, {mirror_note}) | Fonte: eic.cefet-rj.br/~dal | Atualizado em {date.today().isoformat()}",
        fontsize=7.8,
        color="#666666",
    )
    plt.tight_layout(rect=[0, 0.03, 0.99, 1])
    by_pkg_path = fig_dir / "dal_downloads_by_package.png"
    fig.savefig(by_pkg_path, dpi=300)
    plt.close(fig)

    return total_path, by_pkg_path


def main() -> int:
    parser = argparse.ArgumentParser(description="Fetch DAL CRAN + PyPI downloads and generate charts.")
    parser.add_argument(
        "--without-mirrors",
        action="store_true",
        help="Exclude PyPI mirrors (stricter PyPI count).",
    )
    parser.add_argument(
        "--no-charts",
        action="store_true",
        help="Skip PNG chart generation.",
    )
    args = parser.parse_args()
    include_mirrors = not args.without_mirrors

    script_dir = pathlib.Path(__file__).resolve().parent
    csv_path = script_dir / "downloads_summary.csv"
    fig_dir = script_dir / "fig"

    try:
        cran_monthly = fetch_cran_daily(CRAN_PACKAGES)
        pypi_monthly = fetch_pypi_daily(PYPI_PACKAGES, include_mirrors=include_mirrors)
    except urllib.error.URLError as exc:
        print(f"Network error while querying download APIs: {exc}", file=sys.stderr)
        return 1

    rows = build_unified_rows(cran_monthly, pypi_monthly)
    print_unified_table(rows, include_mirrors=include_mirrors)
    save_csv(rows, csv_path)
    print(f"Saved CSV: {csv_path}")

    if not args.no_charts:
        total_path, by_pkg_path = generate_charts(rows, fig_dir, include_mirrors=include_mirrors)
        print(f"Saved chart: {total_path}")
        print(f"Saved chart: {by_pkg_path}")

    return 0


if __name__ == "__main__":
    raise SystemExit(main())
