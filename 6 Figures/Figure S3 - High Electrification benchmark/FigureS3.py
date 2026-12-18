"""We compare B1 supply with the High Electrification scenario in the Massachusetts 2050 Roadmap."""

import argparse
import calendar
import sys
from pathlib import Path

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from Figure_paths import data_path, svg_path


YEARS = range(2025, 2051)
ROADMAP = "FigureS3_Roadmap.csv"
RESOURCES = ["solar", "onshore wind", "offshore wind", "hydro", "nuclear",
             "transmission (Quebec imports)"]
PANELS = {"solar": "Solar", "onshore wind": "Onshore wind",
          "offshore wind": "Offshore wind", "Grand Total": "Total clean supply"}


def benchmark(workbook, out):
    # 1. We read the New England totals from Massachusetts Workbook of Energy Modeling
    # Results 2024_modified.xlsx, sheet 10.1 Total Gen, cells A1:H9.
    if workbook:
        raw = pd.read_excel(workbook, sheet_name="10.1 Total Gen", header=None,
                            usecols="A:H", nrows=9)
        if not raw.iloc[0, 2:8].eq("High Electrification").all():
            raise ValueError("The workbook does not match the High Electrification scenario")
        ref = raw.iloc[2:9, 2:8].set_axis(raw.iloc[2:9, 0], axis=0).T
        ref.index = raw.iloc[1, 2:8].astype(int)
        ref.index.name = "Year"
        ref.columns.name = None
    else:
        ref = pd.read_csv(data_path(ROADMAP, out), index_col="Year")
    ref = ref[RESOURCES + ["Grand Total"]].astype(float)
    if list(ref.index) != list(range(2025, 2051, 5)) or not np.isfinite(ref).all().all():
        raise ValueError("Incomplete Roadmap series")
    # 2. We use the published total because the workbook rounds each component to 0.1 TWh.
    if not np.allclose(ref[RESOURCES].sum(axis=1), ref["Grand Total"], atol=.15, rtol=0):
        raise ValueError("The six clean resources do not match the reported totals")
    return ref


def annual_b1(results):
    fields = ["Solar_MWh", "Onshore_MWh", "Offshore_MWh", "Hydro_MWh", "Nuclear_MWh",
              "Calibrated_Long_Term_Imports_HQ_MWh", "Calibrated_Spot_Market_Imports_HQ_MWh"]
    records = pd.read_csv(results / "Final" / "Yearly_Results.csv",
                          usecols=["Year", "Pathway", "Simulation", "Hours_present"] + fields)
    b1 = records.loc[records.Pathway.eq("B1")].set_index(["Simulation", "Year"]).sort_index()
    if not b1.index.equals(pd.MultiIndex.from_product([range(1, 1001), YEARS])):
        raise ValueError("Figure S3 requires each B1 simulation and year exactly once")
    hours = [24 * (365 + calendar.isleap(year)) for year in YEARS]
    if not np.array_equal(b1.Hours_present, np.tile(hours, 1000)):
        raise ValueError("Incomplete hourly coverage in B1")
    if not np.isfinite(b1[fields]).all().all() or (b1[fields] < 0).any().any():
        raise ValueError("Invalid B1 supply values")
    # 3. We include contract and spot deliveries from Québec in total clean supply.
    # 4. We sum the six resources within each simulation before calculating percentiles.
    supply = b1[fields[:3]].set_axis(RESOURCES[:3], axis=1).copy()
    supply["Grand Total"] = b1[fields].sum(axis=1)
    return supply / 1e6


def summarize(supply, ref):
    rows = []
    for resource, title in PANELS.items():
        group = supply[resource].groupby(level="Year")
        rows.append(pd.DataFrame({
            "Resource": title, "Simulations": group.size(), "PHASED_mean_TWh": group.mean(),
            "PHASED_P05_TWh": group.quantile(.05), "PHASED_P95_TWh": group.quantile(.95),
            "Roadmap_TWh": ref[resource].reindex(YEARS),
        }).reset_index())
    return pd.concat(rows, ignore_index=True)


def render(data, dest):
    # 5. We plot the annual B1 means and the six Roadmap estimates at five-year intervals.
    plt.rcParams.update({"font.size": 10, "axes.spines.top": False,
                         "axes.spines.right": False, "svg.fonttype": "none",
                         "svg.hashsalt": "FigureS3"})
    fig, axs = plt.subplots(2, 2, figsize=(11, 7.2))
    for ax, title in zip(axs.flat, PANELS.values()):
        annual = data.loc[data.Resource.eq(title)]
        points = annual.dropna(subset=["Roadmap_TWh"])
        ax.plot(annual.Year, annual.PHASED_mean_TWh, color="#315d82", label="PHASED B1 mean")
        ax.plot(points.Year, points.Roadmap_TWh, "o--", color="#b3674c",
                label="Roadmap High Electrification")
        ax.set(title=title, ylabel="TWh/year", xticks=[2025, 2035, 2050])
    axs[0, 0].legend(frameon=False, fontsize=9)
    fig.text(.5, .012, "Total includes solar, onshore wind, offshore wind, hydro, "
             "existing nuclear and Québec imports.", ha="center", fontsize=10)
    fig.tight_layout(rect=(0, .05, 1, 1))
    fig.savefig(dest, bbox_inches="tight", facecolor="white", metadata={"Date": None})
    plt.close(fig)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--results", required=True, type=Path)
    parser.add_argument("--out", required=True, type=Path)
    parser.add_argument("--workbook", type=Path, help="Refresh the Roadmap extract from Excel")
    args = parser.parse_args()
    ref = benchmark(args.workbook, args.out)
    data = summarize(annual_b1(args.results), ref)
    render(data, svg_path("S3", args.out))
    ref.to_csv(data_path(ROADMAP, args.out))
    data.to_csv(data_path("FigureS3.csv", args.out), index=False)


if __name__ == "__main__":
    main()
