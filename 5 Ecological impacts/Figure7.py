"""We use paired dispatch and siting trials to estimate the ecological impacts in Figure 7."""
import argparse
from decimal import Decimal, ROUND_CEILING
import json
from pathlib import Path
from tempfile import TemporaryDirectory

import numpy as np
import pandas as pd

from Impacts import (CASES, DEFAULT_CASE, IMPORTS, PATHS, TOTALS, b3_sensitivity, load, physical, require,
                        sha256, verify_dispatch)
from Proximity import population_file, simulate

HERE = Path(__file__).resolve().parent

# 1. We use a separate color for people near multiple project types in panel (c).
SOLAR, WIND, BATS = "#FBE7A1", "#B4D6E3", "#89B9CF"
HYDRO, SMR, GAS = "#9EB1D4", "#EFD9B4", "#E9967A"
QC, NY, OFFSHORE, MULTIPLE = "#D1B1D6", "#F4B6C2", "#A9CAD6", "#78A99A"
PANELS = [
    ("Land", "(a) Land occupation", "Land occupation (million ha)", 1e6,
     [("Reservoir", "Canadian hydro", HYDRO), ("New gas land", "Natural gas", GAS),
      ("SMR land", "SMRs", SMR), ("Wind land", "Onshore wind", WIND),
      ("Solar land", "Solar", SOLAR)]),
    ("Mortality", "(b) Bird and bat mortality", "Annual deaths in 2050 (million)", 1e6,
     [("Wind birds", "Onshore wind birds", WIND), ("Wind bats", "Onshore wind bats", BATS),
      ("Solar birds", "Solar birds", SOLAR)]),
    ("Unique", "(c) Daytime population proximity", "Daytime population in buffers (million)", 1e6,
     [("Quebec only", "Québec line only", QC), ("NewYork only", "NYISO line only", NY),
      ("Multiple types", "Multiple types", MULTIPLE), ("Offshore only", "Offshore wind only", OFFSHORE),
      ("Solar only", "Solar only", SOLAR)]),
    ("Withdrawals", "(d) Water withdrawals", "2025–2050 withdrawals (trillion US gal)", 1e12,
     [("SMR withdrawals", "SMRs", SMR), ("Gas withdrawals", "Natural gas", GAS)]),
]


def endpoint_label(value):
    """We round each range label upward to two decimal places in the units shown on the axis."""
    return str(Decimal(str(value)).quantize(Decimal("0.01"), rounding=ROUND_CEILING))


def range_labels(field, low, high):
    # 2. We label a zero lower bound when the upper percentile is positive.
    require(0 <= low <= high, f"Invalid range for {field}")
    if high == 0:
        return "", ""
    return endpoint_label(low), endpoint_label(high)


SPATIAL_TRIALS = 1000
WHISKERS = ("P05", "P95")


def plot_interval(ax, low, high, capsize=4):
    """We draw the central 90% interval independently of the mean bar height."""
    low, high = np.asarray(low), np.asarray(high)
    require(np.isfinite(low).all() and np.isfinite(high).all()
            and (low >= 0).all() and (low <= high).all(), "Invalid percentile bounds")
    active = high > 0
    # 3. We center the line on the interval because a skewed sample can have a mean above P95.
    center = (low[active] + high[active]) / 2
    half_width = (high[active] - low[active]) / 2
    ax.errorbar(np.flatnonzero(active), center, yerr=half_width,
                fmt="none", ecolor="black", capsize=capsize)


def draw(stats, stem, n):
    """We plot the mean contribution of each source and the 5th and 95th percentiles of trial totals."""
    import matplotlib
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    # 4. We include the baseline in the data and plot the seven pathways with additions.
    paths = list(PATHS[1:])
    rows = []
    style = {"font.size": 16, "svg.fonttype": "none", "pdf.fonttype": 42,
             "axes.spines.top": False, "axes.spines.right": False, "svg.hashsalt": "Figure7"}
    with plt.rc_context(style):
        fig, axes = plt.subplots(2, 2, figsize=(13, 12))
        for ax, (field, title, unit, scale, parts) in zip(axes.flat, PANELS):
            keys, names, colors = zip(*parts)
            means = stats["Mean"].loc[paths, list(keys)] / scale
            totals = stats["Mean"].loc[paths, field] / scale
            # 5. We sum components within each trial before taking percentiles across trials.
            lo, hi = (stats[key].loc[paths, field] / scale for key in WHISKERS)
            require(np.allclose(means.sum(axis=1), totals, rtol=1e-10, atol=1e-12),
                    f"Bad {field} stack")
            means.plot(kind="bar", stacked=True, color=list(colors), width=.7, ax=ax, legend=False)
            plot_interval(ax, lo, hi)
            peak = max(hi.max(), totals.max())
            ax.set_ylim(0, peak * 1.12 if peak > 0 else 1)
            ax.set_xticklabels(paths, rotation=0)
            ax.tick_params(axis="x", pad=16)
            ax.set_xlabel("")
            ax.set_ylabel(unit)
            ax.set_title(title, loc="left")
            ax.legend(names, loc="upper left", bbox_to_anchor=(0, -.13),
                      ncol=2, frameon=False, fontsize=14)
            for i, path in enumerate(paths):
                lower, upper = range_labels(field, lo[path], hi[path])
                rows.append([SPATIAL_TRIALS if field == "Unique" else n, field, path, unit,
                             totals[path], lo[path], hi[path], stats["Min"].at[path, field] / scale,
                             stats["Max"].at[path, field] / scale, lower, upper])
                if upper:
                    # 6. We place small P05 labels below the axis to keep them clear of the whiskers.
                    ymin = lo[path] if lo[path] > .065 * ax.get_ylim()[1] else 0
                    for value, label, offset, where in ((ymin, lower, -3, "top"), (hi[path], upper, 3, "bottom")):
                        ax.annotate(label, (i, value), xytext=(0, offset), textcoords="offset points",
                                    va=where, ha="center", fontsize=12)
        fig.subplots_adjust(left=.075, right=.99, top=.96, bottom=.10, wspace=.32, hspace=.52)
        if n != SPATIAL_TRIALS:
            fig.text(.5, -.045, f"Pilot with {n:,} dispatch trials and {SPATIAL_TRIALS:,} spatial trials.",
                     ha="center", fontsize=14)
        meta = {"pdf": {"CreationDate": None, "Author": "PHASED"}, "svg": {"Date": None}}
        for ext in ("png", "pdf", "svg"):
            fig.savefig(stem.with_suffix("."+ext), dpi=600, bbox_inches="tight",
                        facecolor="white", metadata=meta.get(ext))
        plt.close(fig)
    return pd.DataFrame(rows, columns=["Simulations", "Measure", "Pathway", "Axis", "Mean",
                                       "P05", "P95", "Min", "Max", "P05_label", "P95_label"])


def summarize(data):
    # 7. We calculate each statistic across trials within a pathway.
    groups = data.groupby(level="Pathway")
    return pd.concat({"Mean": groups.mean(), "P05": groups.quantile(.05),
                      "Median": groups.median(), "P95": groups.quantile(.95),
                      "Min": groups.min(), "Max": groups.max()}, axis=1)


def combined_summary(impacts, proximity, differences=False):
    """We summarize each sample separately and pair each pathway with B1 for differences."""
    def reduce(frame):
        if differences:
            frame = frame.sub(frame.xs("B1", level="Pathway"), level="Simulation")
        return summarize(frame)
    fields = list(impacts) + list(proximity)
    combined = pd.concat([reduce(impacts), reduce(proximity)], axis=1)
    return combined.reindex(columns=pd.MultiIndex.from_product([combined.columns.unique(0), fields]))


def build(root, dispatch, out, pilot, raster=None, case=DEFAULT_CASE):
    raster = population_file(root, raster)
    cfg, trials = verify_dispatch(dispatch, pilot)
    print(f"Verified {cfg['run']} ({cfg['retirement_timing']})", flush=True)
    schedule, delta, energy = load(root, dispatch, trials)
    impacts, factors, allocations = physical(schedule, delta, energy, case)
    audit = out / "Ecology"
    audit.mkdir()
    # 8. We use the same dispatch results and random percentiles for both sets of assumptions.
    other = "reference" if case == "alternative" else "alternative"
    alt, _, _ = physical(schedule, delta, energy, other, allocations)
    comparison = {case: impacts, other: alt}
    cols = ["Land", "New gas land", "Gas withdrawals", "SMR withdrawals", "Withdrawals", "Consumption"]
    paired_cases = pd.concat({k: comparison[k][cols] for k in CASES}, axis=1)
    paired_cases.to_csv(audit / "assumptions.csv")
    # 9. We use all 1,000 site plans even in a pilot because project counts depend on capacity additions.
    print(f"Using LandScan USA 2021 daytime counts from {raster}", flush=True)
    print(f"Running {SPATIAL_TRIALS:,} spatial trials and {len(trials):,} dispatch trials.", flush=True)
    proximity = simulate(root, delta, audit, np.arange(1, SPATIAL_TRIALS+1), raster)
    matched = proximity.loc[proximity.index.isin(trials, level="Simulation")]
    require(impacts.index.equals(matched.index), "Inconsistent trial IDs")
    values = pd.concat([impacts, matched], axis=1)
    stats = combined_summary(impacts, proximity)
    proximity.to_csv(audit / "proximity_trials.csv.gz", compression={"method": "gzip", "mtime": 0})
    print(stats["Mean"][[*TOTALS, "Unique"]].to_string())
    delta.to_csv(audit / "added_MW.csv")
    schedule.loc[(slice(None), [2024, 2050]), :].to_csv(audit / "capacity_endpoints.csv")
    factors.to_csv(audit / "coefficients.csv")
    # 10. We report Québec deliveries in 2050 alongside the peak annual capacity requirement.
    imports = energy.xs(2050, level="Year")[IMPORTS].sum(axis=1).unstack("Pathway")
    hydro = allocations.assign(B1_QC_MWh_2050=imports.B1, B3_QC_MWh_2050=imports.B3,
                               incremental_QC_MWh_2050=imports.B3-imports.B1)
    hydro.to_csv(audit / "B3_hydro_MW.csv", index_label="Simulation")
    sensitivity = b3_sensitivity(impacts, factors, allocations)
    sensitivity.to_csv(audit / "B3_land_sensitivity.csv")
    values.to_csv(audit / "trials.csv.gz", compression={"method": "gzip", "mtime": 0})
    stats.to_csv(audit / "summary.csv")
    combined_summary(impacts, proximity, differences=True).to_csv(audit / "differences_from_B1.csv")
    bars = draw(stats, out / "Figure7", len(trials))
    bars.to_csv(audit / "Figure7_bars.csv", index=False)
    inputs = [
        dispatch / "Yearly_Results.csv", dispatch / "run.json", dispatch / "Final_checksums.txt",
        root / "1 Decarbonization Pathways/Decarbonization_Pathways.xlsx",
        root / "4 External Data/U.S. Census Geo Data/New_England_county_boundaries.json",
        raster, HERE / "Figure7.py",
        HERE / "Impacts.py", HERE / "Proximity.py",
    ]
    checks = {f.name: sha256(f) for f in inputs}
    # 11. We record the sources for Table 1 and the assumptions used in each sensitivity case.
    sources = {
        "Wind birds and bats": "Allison and Butryn, 2020, AWWIC bird and bat reports",
        "Solar birds": "Kosciuch et al.",
        "Flooded land": "Brothers et al. and Bilodeau et al., SI section 2.11",
        "Wind land": "Denholm et al.", "Solar land": "Ong et al.",
        "SMR land": "Dominion Engineering, LENOWISCO, Table 3-1",
        "Gas land": "California Energy Commission, 2016 IEPR Update, Table 3 (0.08 acres/MW)",
        "Solar radius": "Sullivan and Abplanalp", "Line and offshore radii": "Sullivan et al.",
        "Population": "Weber et al., LandScan USA 2021, doi:10.48690/1527701",
        "Cooling water": "Macknick et al. (2012), Tables 2 and 3, doi:10.1088/1748-9326/7/4/045802",
        "alternative": "Alternative Table 1 values for withdrawals and gas land. "
                "Consumption uses the reference case in both calculations.",
        "reference": "CEC Table 3 converted from acres per MW. Macknick et al. (2012) minima, "
                     "medians and maxima parameterize triangular distributions. We assume the median is the mode.",
    }
    (audit / "inputs.json").write_text(json.dumps(dict(
        whiskers=list(WHISKERS), bar_height="Mean", run=cfg["run"], retirement_timing=cfg["retirement_timing"], pilot=pilot,
        coefficient_case=case, cases=CASES, sources=sources, hydro_basis="peak incremental deliveries",
        hydro_method="Maximum annual positive difference in paired B3 and B1 Québec MWh "
                     "divided by 0.65 and the hours in that year.",
        hydro_sensitivity=["Incremental 2050 deliveries", "Gross transfer additions", "Net 2050 transfer gap"],
        spatial_methods="One uniform radius per project. Random corridor bends. "
                        "Each population location counted once in the union of all buffers.",
        contribution="OpenAI Codex assisted with the corridor and proximity code, "
                     "coefficient comparisons, validation and Figure 7.",
        population_source="LandScan USA 2021 daytime", population_file=raster.name,
        population=proximity.attrs["population"], spatial_simulations=SPATIAL_TRIALS,
        simulations=trials.tolist(), years=[2025, 2050], input_sha256=checks,
        seed_coefficients=20260920, seed_proximity=20261214), indent=2)+"\n")


def main():
    root = HERE.parent
    base = root.parent / "Results/PHASED"
    production = base / "Full_1000_05"
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--pilot", action="store_true", help="Use the completed ten-run v3 pilot only")
    parser.add_argument("--dispatch", type=Path, help="Path to a verified Final directory")
    parser.add_argument("--out", type=Path, help="Directory for Figure 7 and Ecology tables")
    parser.add_argument("--landscan", type=Path, help="Original ORNL 2021 daytime CONUS population GeoTIFF")
    parser.add_argument("--case", choices=list(CASES), default=DEFAULT_CASE,
                        help="Source-based coefficients (default) or alternative factors as a sensitivity")
    args = parser.parse_args()
    try:
        raster = population_file(root, args.landscan)
    except ValueError as exc:
        parser.error(str(exc))
    results = base if args.pilot else production
    dispatch = args.dispatch or results / "Final"
    if args.pilot and args.dispatch is None and not (dispatch / "run.json").is_file():
        # 12. We save results from the archived pilot in a separate folder.
        archived = base.parent / "Archive/Previous/PHASED/Final"
        if (archived / "run.json").is_file():
            dispatch = archived
            results = base / "Pilot"
    default_out = results if args.case == DEFAULT_CASE else results / "Draft"
    out = (args.out or default_out).resolve()
    if out == (production if args.pilot else base).resolve():
        parser.error("Keep the pilot and production figures in separate output directories")
    previous = out / "Ecology/inputs.json"
    if previous.exists():
        ids = json.loads(previous.read_text())["simulations"]
        require(len(ids) == (10 if args.pilot else 1000), "Output contains a different simulation count")
    if not (dispatch / "Final_checksums.txt").is_file():
        parser.error(f"Waiting for a complete dispatch in {dispatch}. Use --pilot for the ten-run figure.")
    # 13. We check the inputs and finish the calculations and figures before replacing any files.
    out.mkdir(exist_ok=True, parents=True)
    with TemporaryDirectory(dir=out) as scratch:
        stage = Path(scratch)
        build(root, dispatch, stage, args.pilot, raster, args.case)
        (out / "Ecology").mkdir(exist_ok=True)
        for item in sorted(stage.rglob("*")):
            if item.is_file():
                item.replace(out / item.relative_to(stage))
    print(f"Wrote Figure 7 and Ecology tables to {out}")


if __name__ == "__main__":
    main()
