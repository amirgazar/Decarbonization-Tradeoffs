"""We plot annual supply and battery discharge in Figure S2 and prepare the data for Figure S5."""

import argparse
import sys
from pathlib import Path

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import Patch
import numpy as np
import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from Figure_paths import data_path, svg_path


PATHS = ["A", "B1", "B2", "B3", "C1", "C2", "C3", "D"]
KEYS = ["Simulation", "Pathway", "Year"]
SUPPLY = [
    ("Hydro_TWh", "Hydropower", "#9EB1D4"),
    ("Biomass_TWh", "Biomass", "#A2D9B1"),
    ("Nuclear_TWh", "Large nuclear", "#C27BA0"),
    ("HQ_TWh", "Québec imports", "#D1B1D6"),
    ("Calibrated_Import_NYISO_TWh", "NYISO imports", "#F4B6C2"),
    ("Calibrated_Import_NBSO_TWh", "NBSO imports", "#F2A2B0"),
    ("Old_Fossil_Fuels_adj_TWh", "Existing fossil", "#D9BCA9"),
    ("SMR_TWh", "SMRs", "#F0C78A"),
    ("New_Fossil_Fuel_TWh", "New gas", "#E9967A"),
    ("Onshore_TWh", "Onshore wind", "#B4D6E3"),
    ("Offshore_TWh", "Offshore wind", "#A9CAD6"),
    ("Solar_TWh", "Solar", "#FBE7A1"),
]
SURPLUS = "Surplus_percent_demand"
UNMET = "Unserved_percent_demand"


def chart_data(results):
    # 1. We use final generation, delivered imports and battery flows measured at the grid.
    cols = [c for c, _, _ in SUPPLY]
    links = ["Calibrated_Long_Term_Imports_HQ_TWh", "Calibrated_Spot_Market_Imports_HQ_TWh"]
    fields = ["Demand", "Calibrated_Shortage_MWh", "Final_Supply_Surplus_MWh"]
    extra = ["Hours_present", "Calibrated_Curtailments_MWh", "Calibrated_Battery_charge_grid",
             "Calibrated_Battery_discharge_grid", "Calibrated_Total_import_net_MWh"]
    raw = pd.read_csv(results / "Final" / "Yearly_Results.csv",
                      usecols=KEYS + [c for c in cols if c != "HQ_TWh"] + links + fields + extra)
    expected = pd.MultiIndex.from_product([range(1, 1001), PATHS, range(2025, 2051)], names=KEYS)
    if len(raw) != len(expected) or not pd.MultiIndex.from_frame(raw[KEYS]).sort_values().equals(expected):
        raise ValueError("Expected one year per simulation and pathway across 2025–2050.")
    if not np.isfinite(raw.drop(columns="Pathway")).all().all():
        raise ValueError("The annual dispatch contains missing or invalid values.")
    if (raw.Hours_present != 8760 + 24 * (raw.Year % 4 == 0)).any() or (raw.Demand <= 0).any():
        raise ValueError("Annual dispatch coverage or demand failed validation.")
    if not np.allclose(raw.Final_Supply_Surplus_MWh, raw.Calibrated_Curtailments_MWh, rtol=0, atol=1e-6):
        raise ValueError("Final surplus and calibrated curtailments differ.")

    raw["HQ_TWh"] = raw[links].sum(axis=1)
    delivered = raw.HQ_TWh + raw.Calibrated_Import_NYISO_TWh + raw.Calibrated_Import_NBSO_TWh
    if not np.allclose(delivered * 1e6, raw.Calibrated_Total_import_net_MWh, rtol=0, atol=1e-5):
        raise ValueError("Imports by link do not match the net delivered total.")
    residual = (raw[cols].sum(axis=1) * 1e6 + raw.Calibrated_Battery_discharge_grid
                + raw.Calibrated_Shortage_MWh - raw.Demand - raw.Calibrated_Battery_charge_grid
                - raw.Final_Supply_Surplus_MWh)
    if (residual.abs() > raw.Hours_present * .005001).any():
        raise ValueError("Annual supply exceeds the tolerance for hourly rounding.")

    # 2. We show battery discharge separately because the supply totals already include the energy used for charging.
    raw["Demand_TWh"] = raw.Demand / 1e6
    raw["Final_Supply_Surplus_TWh"] = raw.Final_Supply_Surplus_MWh / 1e6
    raw["Battery_discharge_TWh"] = raw.Calibrated_Battery_discharge_grid / 1e6
    annual = raw.groupby(["Pathway", "Year"])[cols + links + [
        "Demand_TWh", "Final_Supply_Surplus_TWh", "Battery_discharge_TWh"]].mean()

    # 3. We express surplus and unmet energy as shares of cumulative demand in each simulation and pathway.
    totals = raw.groupby(["Simulation", "Pathway"])[fields].sum()
    totals[SURPLUS] = 100 * totals.Final_Supply_Surplus_MWh / totals.Demand
    totals[UNMET] = 100 * totals.Calibrated_Shortage_MWh / totals.Demand
    if (totals[UNMET] <= 0).any():
        raise ValueError("The logarithmic scale cannot display zero unmet energy.")
    means = totals.groupby("Pathway")[[SURPLUS, UNMET]].mean()
    return annual, totals, means


def save_figure(fig, path, **kwargs):
    with plt.rc_context({"svg.hashsalt": path.stem, "svg.fonttype": "none"}):
        fig.savefig(path, facecolor="white", metadata={"Date": None}, **kwargs)
    plt.close(fig)


def figure_s2(annual, dest):
    # 4. We use the same supply order and axis scales across pathways.
    with plt.rc_context({"font.size": 19}):
        fig, axs = plt.subplots(2, 8, figsize=(19, 9), sharex="col", sharey="row",
                                gridspec_kw={"height_ratios": [3, 1]})
        for i, path in enumerate(PATHS):
            q = annual.loc[path]
            x = q.index.to_numpy()
            bot = np.zeros(len(q))
            for col, _, color in SUPPLY:
                top = bot + q[col].to_numpy()
                axs[0, i].fill_between(x, bot, top, color=color)
                bot = top
            axs[0, i].plot(x, q.Demand_TWh, color="black", ls="--", lw=1)
            # 5. We use hatching to show total surplus across all sources.
            axs[0, i].fill_between(x, bot - q.Final_Supply_Surplus_TWh.to_numpy(), bot,
                                   facecolor="none", hatch="///", edgecolor="#666", linewidth=0)
            axs[0, i].set_title(path)
            axs[1, i].bar(x, q.Battery_discharge_TWh, color="#B4D6E3")
            for ax in axs[:, i]:
                ax.set_xlim(2025, 2050)
                ax.set_xticks([2025, 2050])
            axs[1, i].tick_params(axis="x", rotation=90)
        axs[0, 0].set_ylabel("Annual supply (TWh)")
        axs[1, 0].set_ylabel("Battery discharge\n(TWh/year)")
        handles = [Patch(facecolor=c, label=label) for _, label, c in SUPPLY]
        handles += [Patch(facecolor="white", hatch="///", label="Total surplus"),
                    plt.Line2D([], [], ls="--", color="black", label="Demand")]
        fig.legend(handles=handles, ncol=4, loc="lower center", frameon=False, fontsize=17)
        fig.subplots_adjust(bottom=.30, hspace=.12, wspace=.15)
        save_figure(fig, dest, bbox_inches="tight")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--results", type=Path, required=True)
    parser.add_argument("--out", type=Path, required=True)
    args = parser.parse_args()
    annual, totals, means = chart_data(args.results)
    with plt.rc_context({"font.size": 10, "axes.spines.right": False, "axes.spines.top": False}):
        figure_s2(annual, svg_path("S2", args.out))
    annual.to_csv(data_path("FigureS2.csv", args.out))
    totals.to_csv(data_path("FigureS5.csv", args.out))
    means.to_csv(data_path("FigureS5_means.csv", args.out))
    print(f"Figures S2 and S5 cover {len(annual)} annual means and {len(totals):,} simulation-pathway pairs.")


if __name__ == "__main__":
    main()
