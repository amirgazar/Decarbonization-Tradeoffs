"""We estimate how much each component contributes to total cost variance at a 2% discount rate."""

import argparse
import hashlib
import json
import sys
from pathlib import Path

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from Figure_paths import data_path, svg_path


# 1. We compare nine cost cases with two assumptions for Québec hydropower.
PATHWAYS = ["A", "B1", "B2", "B3(1)", "B3(2)", "C1", "C2", "C3", "D"]
COMPONENTS = [
    "CAPEX", "FOM", "VOM", "Fuel", "Imports_NYISO", "Imports_QC", "Imports_NBSO",
    "GHG", "Air_emissions", "Unmet_demand", "CAN_CAPEX", "CAN_FOM", "CAN_VOM", "CAN_CH4",
]
LABELS = [
    "CAPEX", "Fixed O&M", "Variable O&M", "Fuel", "NYISO purchases",
    "Quebec purchases", "New Brunswick purchases", "GHG emissions", "Air emissions",
    "Unmet demand", "Canadian hydro CAPEX", "Canadian hydro fixed O&M",
    "Canadian hydro variable O&M", "Canadian reservoir methane",
]
KEYS = ["Simulation", "Pathway"]
STYLE = {
    "font.family": "DejaVu Sans", "font.size": 12,
    "axes.spines.top": False, "axes.spines.right": False, "svg.fonttype": "none",
}


def load_costs(folder):
    # 2. We check both cost files before combining contract and spot purchases from Québec.
    run = json.loads((folder / "Run.json").read_text())
    if run["simulations"] != 1000 or run["years"] != [2025, 2050]:
        raise ValueError("The SI requires the full 2025–2050 ensemble of 1,000 simulations.")
    for name in ("Detailed_costs.csv", "Costs_by_simulation.csv"):
        checksum = hashlib.sha256((folder / name).read_bytes()).hexdigest()
        if checksum != run["outputs_sha256"][name]:
            raise ValueError(f"Cost checksum differs from Run.json for {name}")
    detail = pd.read_csv(folder / "Detailed_costs.csv", float_precision="round_trip")
    costs = detail.loc[detail.Discount_rate == "2%"].set_index(KEYS).sort_index()
    totals = pd.read_csv(folder / "Costs_by_simulation.csv", float_precision="round_trip")
    totals = totals.set_index(KEYS).sort_index()
    expected = pd.MultiIndex.from_product([range(1, 1001), PATHWAYS], names=KEYS)
    if not costs.index.equals(expected) or not totals.index.equals(expected):
        raise ValueError("Expected exactly one 2% cost record per simulation and case.")
    costs["Imports_QC"] = costs.QC_contract + costs.QC_spot
    costs = costs.rename(columns={"NYISO_spot": "Imports_NYISO", "NBSO_spot": "Imports_NBSO"})
    costs = costs[COMPONENTS + ["Total"]]
    if not np.isfinite(costs.to_numpy()).all():
        raise ValueError("Missing or non-finite cost components.")
    if not np.allclose(costs[COMPONENTS].sum(axis=1), costs.Total, rtol=0, atol=1e-8):
        raise ValueError("The 14 components do not reconcile to total cost.")
    if not np.allclose(costs.Total, totals.Total, rtol=0, atol=1e-8):
        raise ValueError("The detailed and Figure 5 totals differ.")
    return costs


# 3. We calculate share of total cost variance.
def variance_shares(costs):
    shares = []
    for pathway in PATHWAYS:
        case = costs.xs(pathway, level="Pathway")
        variance = case.Total.var()
        if variance <= 0:
            raise ValueError(f"Total cost variance is zero for {pathway}")
        # 4. We divide the covariance of each component with total cost by the variance of total cost.
        shares.append([100 * case[name].cov(case.Total) / variance for name in COMPONENTS])
    shares = pd.DataFrame(shares, columns=COMPONENTS, index=pd.Index(PATHWAYS, name="Pathway"))
    if not np.isfinite(shares.to_numpy()).all() or not np.allclose(
            shares.sum(axis=1), 100, rtol=0, atol=1e-8):
        raise ValueError("Variance contributions must sum to 100% in every case.")
    return shares


def save(figure, dest):
    with plt.rc_context({"svg.hashsalt": dest.stem}):
        figure.savefig(dest, bbox_inches="tight", facecolor="white", metadata={"Date": None})
    plt.close(figure)


# 5. We plot the share of variance for each cost component.
def heatmap(figure, axis, values, palette, limit, label):
    # 6. We center the color scale at zero and draw the cells and color bar as vector shapes.
    mesh = axis.pcolormesh(values, cmap=palette, vmin=-limit, vmax=limit,
                           shading="nearest", edgecolors="face", linewidth=.15)
    axis.invert_yaxis()
    bar = figure.colorbar(mesh, ax=axis, shrink=.8, label=label)
    bar.solids.set_rasterized(False)
    bar.solids.set_edgecolor("face")


def figure_s4(shares, dest):
    values = shares[COMPONENTS].to_numpy().T
    figure, axis = plt.subplots(figsize=(8.8, 7.2))
    maximum = max(np.abs(values).max(), 1)
    heatmap(figure, axis, values, "RdBu_r", maximum, "Share of total cost variance (%)")
    axis.set_xticks(range(len(PATHWAYS)), PATHWAYS)
    axis.set_yticks(range(len(COMPONENTS)), LABELS, fontsize=10)
    for (row, col), value in np.ndenumerate(values):
        axis.text(col, row, f"{value:.2f}".replace("-0.00", "0.00"), ha="center", va="center", fontsize=9,
                  color="white" if abs(value) > maximum * .6 else "black")
    axis.set_title("Cost-component variance contributions", fontweight="bold")
    figure.tight_layout()
    save(figure, dest)


# 7. We save cost and variance tables.
def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--results", type=Path, required=True)
    parser.add_argument("--out", type=Path, required=True)
    args = parser.parse_args()
    costs = load_costs(args.results / "Costs")
    shares = variance_shares(costs)
    costs.to_csv(data_path("FigureS4_costs.csv", args.out))
    shares.to_csv(data_path("FigureS4.csv", args.out))
    with plt.rc_context(STYLE):
        figure_s4(shares, svg_path("S4", args.out))


if __name__ == "__main__":
    main()
