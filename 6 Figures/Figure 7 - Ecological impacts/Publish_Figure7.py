"""We verify the ecological impact estimates and export the figure and its data."""
import argparse
import json
from pathlib import Path
from shutil import copyfile
import sys
from tempfile import TemporaryDirectory

import numpy as np
import pandas as pd

FIGURES = Path(__file__).resolve().parents[1]
IMPACTS = FIGURES.parent / "5 Ecological impacts"
sys.path.insert(0, str(IMPACTS))
from Figure7 import PANELS, SPATIAL_TRIALS, WHISKERS, draw, range_labels, summarize
from Impacts import DEFAULT_CASE, PATHS, PRODUCTION, require, sha256, verify_dispatch
from Proximity import population_file


def refresh(results, stats, bars, inputs):
    # 1. We redraw from verified trial totals and preserve every unrounded statistic.
    ecology = results / "Ecology"
    with TemporaryDirectory(dir=results) as tmp:
        stage = Path(tmp)
        rendered = draw(stats, stage / "Figure7", len(inputs["simulations"]))
        numeric = ["Simulations", "Measure", "Pathway", "Axis", "Mean", "P05", "P95", "Min", "Max"]
        pd.testing.assert_frame_equal(rendered[numeric], bars[numeric], check_exact=True)
        rendered.to_csv(stage / "Figure7_bars.csv", index=False)
        inputs["whiskers"] = list(WHISKERS)
        for script in ("Figure7.py",):
            inputs["input_sha256"][script] = sha256(IMPACTS / script)
        (stage / "inputs.json").write_text(json.dumps(inputs, indent=2) + "\n")
        for item in stage.iterdir():
            target = ecology if item.suffix in (".json", ".csv") else results
            item.replace(target / item.name)
    return rendered


def publish(results, redraw=False):
    ecology = results / "Ecology"
    if not (ecology / "inputs.json").is_file():
        raise FileNotFoundError("Run bash PHASED.command ecology to calculate the full trial records.")
    verify_dispatch(results / "Final", pilot=False)
    inputs = json.loads((ecology / "inputs.json").read_text())
    require(inputs["run"] == PRODUCTION and not inputs["pilot"]
            and inputs["coefficient_case"] == DEFAULT_CASE
            and inputs["spatial_simulations"] == SPATIAL_TRIALS
            and inputs["simulations"] == list(range(1, 1001))
            and inputs["years"] == [2025, 2050] and inputs["retirement_timing"] == "end_of_year_BC"
            and inputs["whiskers"] in (["Min", "Max"], list(WHISKERS)) and inputs["bar_height"] == "Mean"
            and inputs["seed_coefficients"] == 20260920 and inputs["seed_proximity"] == 20261214,
            "Expected the full reference case")
    root = FIGURES.parent
    # 2. We verify the input files and calculation scripts against the recorded checksums.
    for path in (results / "Final/run.json", results / "Final/Final_checksums.txt",
                 root / "1 Decarbonization Pathways/Decarbonization_Pathways.xlsx",
                 root / "4 External Data/U.S. Census Geo Data/New_England_county_boundaries.json",
                 population_file(root), IMPACTS / "Impacts.py", IMPACTS / "Proximity.py"):
        require(inputs["input_sha256"][path.name] == sha256(path),
                f"Changed Figure 7 input {path.name}. Run bash PHASED.command ecology.")
    checks = (results / "Final/Final_checksums.txt").read_text().splitlines()
    require(inputs["input_sha256"]["Yearly_Results.csv"] + "  Yearly_Results.csv" in checks,
            "Ecological trials refer to different dispatch data")

    # 3. We check the bar heights and percentile limits against all 8,000 pathway and trial records.
    trials = pd.read_csv(ecology / "trials.csv.gz", index_col=["Simulation", "Pathway"],
                         float_precision="round_trip").sort_index()
    pairs = pd.MultiIndex.from_product([inputs["simulations"], PATHS])
    require(trials.index.equals(pairs) and np.isfinite(trials).all().all(), "Incomplete ecology trials")
    stats = summarize(trials)
    bars = pd.read_csv(ecology / "Figure7_bars.csv", keep_default_na=False,
                       dtype={"P05_label": str, "P95_label": str}, float_precision="round_trip")
    require(len(bars) == 28 and bars.Simulations.eq(1000).all(), "Incomplete Figure 7 output")
    # 4. We regenerate both the image and its labels when the interval or plotting code changes.
    changed = any(inputs["input_sha256"][name] != sha256(IMPACTS / name)
                  for name in ("Figure7.py",))
    if (redraw or changed or inputs["whiskers"] != list(WHISKERS)
            or not all((results / f"Figure7.{ext}").is_file() for ext in ("pdf", "png", "svg"))):
        bars = refresh(results, stats, bars, inputs)
    components = []
    for letter, (field, _, axis, scale, parts) in zip("abcd", PANELS):
        table = bars[bars.Measure == field].set_index("Pathway")
        require(list(table.index) == list(PATHS[1:]) and table.Axis.eq(axis).all(), field)
        keys = [key for key, _, _ in parts]
        np.testing.assert_allclose(trials[keys].sum(axis=1), trials[field], rtol=1e-12)
        for stat in ("Mean", "Min", "Max", "P05", "P95"):
            np.testing.assert_allclose(table[stat], stats[stat].loc[table.index, field]/scale, rtol=1e-12)
        for path, bar in table.iterrows():
            labels = range_labels(field, bar.P05, bar.P95)
            require(labels == (bar.P05_label, bar.P95_label), f"Incorrect labels for {field} {path}")
            for position, (key, name, color) in enumerate(parts, 1):
                components.append([letter, field, path, position, key, name, color, axis,
                                   scale, stats["Mean"].at[path, key]/scale])
    stacks = pd.DataFrame(components, columns=["Panel", "Measure", "Pathway", "Stack_from_bottom",
                                              "Trial_column", "Legend", "Color_hex", "Axis",
                                              "Raw_units_per_axis_unit", "Mean"])
    data = Path(__file__).resolve().parent
    copyfile(results / "Figure7.svg", data / "Figure7.svg")
    copyfile(ecology / "Figure7_bars.csv", data / "Figure7.csv")
    stacks.to_csv(data / "Figure7_components.csv", index=False)
    copyfile(ecology / "trials.csv.gz", data / "Figure7_trials.csv.gz")
    print(f"Verified Figure 7 from {len(trials):,} trial records and {len(stacks)} stack components.")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--results", type=Path,
                        default=FIGURES.parents[1] / "Results/PHASED/Full_1000_05")
    parser.add_argument("--redraw", action="store_true", help="Render again from the verified ecological trials")
    args = parser.parse_args()
    publish(args.results, args.redraw)
