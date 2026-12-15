"""Draw figures/cohort_retention_heatmap.png from results/cohort_retention_matrix.csv."""

import argparse
import csv
from datetime import date
from pathlib import Path

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
from matplotlib.colors import LinearSegmentedColormap

ROOT = Path(__file__).resolve().parent
INK, MUTED, GRID = "#1f2a37", "#5f6b7a", "#e5e7eb"
# One blue, light to dark: magnitude, not identity.
BLUES = ["#eef5fe", "#cce3fd", "#9dc8f7", "#6aabf1", "#338ced",
         "#2370cd", "#1757ac", "#0e3d7e"]


def month_label(ym):
    return date(int(ym[:4]), int(ym[5:7]), 1).strftime("%b %Y")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--input", type=Path,
                        default=ROOT / "results" / "cohort_retention_matrix.csv")
    parser.add_argument("--output", type=Path,
                        default=ROOT / "figures" / "cohort_retention_heatmap.png")
    args = parser.parse_args()

    with args.input.open(encoding="utf-8") as f:
        rows = list(csv.DictReader(f))
    cohorts = sorted({r["cohort_month"] for r in rows})
    sizes = {r["cohort_month"]: int(r["customers"]) for r in rows}
    width = max(int(r["months_since_first"]) for r in rows)  # month 0 is always 100%
    cohorts = cohorts[:width]  # a cohort with no later full month has nothing to show

    # NaN = not yet observable; 0 = observable with no returning customers.
    grid = np.full((len(cohorts), width), np.nan)
    for i, _ in enumerate(cohorts):
        grid[i, :width - i] = 0.0
    for r in rows:
        k = int(r["months_since_first"])
        if k > 0 and r["cohort_month"] in cohorts:
            grid[cohorts.index(r["cohort_month"]), k - 1] = float(r["retention_pct"])

    vmax = 5 * np.ceil(np.nanmax(grid) / 5)
    cmap = LinearSegmentedColormap.from_list("blues", BLUES)
    cmap.set_bad("white")

    plt.rcParams.update({"font.family": "DejaVu Sans", "font.size": 10})
    fig, ax = plt.subplots(figsize=(10, 6.0), dpi=120)
    image = ax.imshow(grid, cmap=cmap, vmin=0, vmax=vmax, aspect="auto")

    # 2px white gaps between cells.
    ax.set_xticks(np.arange(-0.5, width, 1), minor=True)
    ax.set_yticks(np.arange(-0.5, len(cohorts), 1), minor=True)
    ax.grid(which="minor", color="white", linewidth=2)
    ax.tick_params(which="minor", length=0)

    for i in range(len(cohorts)):
        for j in range(width):
            value = grid[i, j]
            if np.isnan(value):
                continue
            ax.text(j, i, f"{value:.0f}", ha="center", va="center", fontsize=9,
                    color="white" if value / vmax > 0.62 else INK)

    ax.set_xticks(range(width), [str(k) for k in range(1, width + 1)])
    ax.set_yticks(range(len(cohorts)),
                  [f"{month_label(c)}   n={sizes[c]:,}" for c in cohorts])
    ax.xaxis.set_ticks_position("top")
    ax.xaxis.set_label_position("top")
    ax.set_xlabel("Months after first purchase", color=MUTED, labelpad=6)
    ax.tick_params(length=0, colors=MUTED)
    for spine in ax.spines.values():
        spine.set_visible(False)

    bar = fig.colorbar(image, ax=ax, fraction=0.03, pad=0.02)
    bar.set_label("% of cohort ordering that month", color=MUTED)
    bar.outline.set_visible(False)
    bar.ax.tick_params(length=0, colors=MUTED)

    fig.suptitle("Monthly customer retention by first-purchase cohort",
                 x=0.02, ha="left", fontsize=15, color=INK, y=0.985)
    fig.text(0.02, 0.015,
             "Known customer IDs only; cancellations and matched reversals removed. "
             "Partial Dec 2011 excluded.\nThe Dec 2010 cohort includes customers "
             "who first bought before the data begin.",
             fontsize=8.5, color=MUTED, va="bottom")
    fig.tight_layout(rect=(0, 0.065, 1, 0.985))
    args.output.parent.mkdir(parents=True, exist_ok=True)
    fig.savefig(args.output, facecolor="white")
    print(f"Wrote {args.output}")


if __name__ == "__main__":
    main()
