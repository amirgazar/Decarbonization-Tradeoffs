"""We plot surplus and unmet energy as shares of demand for each simulation and mark the pathway means."""
from pathlib import Path

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.ticker import NullLocator
import numpy as np
import pandas as pd

HERE = Path(__file__).resolve().parent
STYLE = {
    "A": ("#777777", "o"), "B1": ("#0072B2", "o"),
    "B2": ("#E69F00", "s"), "B3": ("#009E73", "^"),
    "C1": ("#56B4E9", "v"), "C2": ("#CC79A7", "P"),
    "C3": ("#D55E00", "D"), "D": ("#111111", "X"),
}
SURPLUS = "Surplus_percent_demand"
UNMET = "Unserved_percent_demand"


def save_figure(fig, path, **kwargs):
    with plt.rc_context({"svg.hashsalt": path.stem, "svg.fonttype": "none"}):
        fig.savefig(path, facecolor="white", metadata={"Date": None}, **kwargs)
    plt.close(fig)


def figure_s5(totals, means, dest):
    fig, ax = plt.subplots(figsize=(7.6, 5.5), layout="constrained")
    ax.set_axisbelow(True)
    ax.grid(axis="y", color="#dddddd", linewidth=.6)
    for path, (color, marker) in STYLE.items():
        p = totals.xs(path, level="Pathway")
        ax.scatter(p[SURPLUS], p[UNMET], s=6, marker=marker, color=color, alpha=.20,
                   linewidths=0)
    for path, (color, marker) in STYLE.items():
        ax.scatter(means.at[path, SURPLUS], means.at[path, UNMET], s=64, color=color,
                   marker=marker, edgecolor="white", linewidth=.85, label=path, zorder=3)
    # 1. We leave room for markers at zero surplus and use a log scale for unmet energy.
    ax.set_xlim(-.6, 1.1 * totals[SURPLUS].max())
    ax.set_yscale("log")
    ticks = [.02, .05, .1, .2, .5, 1, 2, 5]
    ax.set_yticks(ticks, [str(t) for t in ticks])
    ax.yaxis.set_minor_locator(NullLocator())
    ax.set_ylim(min(.019, .9 * totals[UNMET].min()), max(6, 1.1 * totals[UNMET].max()))
    ax.set_xlabel("Surplus after charging (% of cumulative demand)")
    ax.set_ylabel("Unmet energy (% of cumulative demand; log scale)")
    ax.set_title("2025 to 2050, 1,000 simulations per pathway", fontsize=11, pad=12)
    ax.legend(title="Pathway", loc="upper right", ncol=4, frameon=False, handlelength=1.25,
              handletextpad=.8, columnspacing=1.5)
    save_figure(fig, dest)


if __name__ == "__main__":
    # 2. We read the pathway totals and means generated with Figure S2.
    totals = pd.read_csv(HERE / "FigureS5.csv", index_col=["Simulation", "Pathway"], float_precision="round_trip")
    means = pd.read_csv(HERE / "FigureS5_means.csv", index_col="Pathway", float_precision="round_trip")
    with plt.rc_context({"font.size": 10, "axes.spines.right": False, "axes.spines.top": False}):
        figure_s5(totals, means, HERE / "FigureS5.svg")
