"""We report air pollution damages by source county and annual power plant emissions."""
from pathlib import Path
import argparse
import hashlib
import json
import shutil

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import Polygon
from matplotlib.colors import TwoSlopeNorm
from matplotlib.cm import ScalarMappable

import numpy as np
import pandas as pd
import sys
sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from Figure_paths import folder as figure_folder, svg_path

ROOT = Path(__file__).resolve().parents[2]
FOSSIL = ROOT / "2 Generation Expansion Model/2 Generation/2 Fossil Generation"
GEO = ROOT / "4 External Data/U.S. Census Geo Data/New_England_county_boundaries.json"
STATES = {"CT": 9, "ME": 23, "MA": 25, "NH": 33, "RI": 44, "VT": 50}
PATHS = ["A", "B1", "B2", "B3", "C1", "C2", "C3", "D"]
CASES = ["A", "B1", "B2", "B3(1)", "B3(2)", "C1", "C2", "C3", "D"]
YEARS = np.arange(2025, 2051)
PAIR = ["Simulation", "Pathway"]
KEYS = PAIR + ["Year"]
UNIT = "Facility_Unit.ID"
METRICS = ("CO2", "NOx", "SO2")
FIELDS = ["CO2_tons", "NOx_lbs", "SO2_lbs", "HI_mmBtu"]
RUN = "dispatch_0001_1000_05"
PILOT = "dispatch_v3_overnight_0001_0010_annual_05"


# 1. We read files in blocks to calculate SHA-256 checksums with limited memory.
def checksum(path):
    digest = hashlib.sha256()
    with path.open("rb") as src:
        for block in iter(lambda: src.read(1048576), b""):
            digest.update(block)
    return digest.hexdigest()


def annual_index(simulations):
    return pd.MultiIndex.from_product([simulations, PATHS, YEARS], names=KEYS)


# 2. We use the county lookup exported by the cost module.
COUNTY_LOOKUP = "Unit_county_lookup.csv"


# 3. We check that dispatch and costs use the same simulations and retirement timing.
def read_dispatch(folder, pilot):
    if not __debug__:
        raise RuntimeError("Run without -O to enable data verification.")
    run, count, timing = ((PILOT, 10, "start_of_year_BC") if pilot else (RUN, 1000, "end_of_year_BC"))
    costs = folder.parent / "Costs"
    meta = json.loads((costs / "Run.json").read_text())
    conf = json.loads((folder / "run.json").read_text())
    if (conf["run"] != run or (conf["first"], conf["last"]) != (1, count) or
            conf["retirement_timing"] != timing or meta["dispatch"] != run or
            meta["simulations"] != count or meta["retirement_timing"] != timing or
            meta["years"] != [2025, 2050]):
        raise ValueError(f"Expected {run} with {timing}. Use --pilot only for the saved 10-run pilot.")
    assert conf["reconciliation"] == "single_forward" and conf["gas_priority"] == "before_spot"
    manifest = folder / "Final_checksums.txt"
    assert meta["dispatch_manifest_sha256"] == checksum(manifest)
    files = set()
    for line in manifest.read_text().splitlines():
        sig, name = line.split("  ", 1)
        assert Path(name).name == name and name not in files
        files.add(name)
        assert checksum(folder / name) == sig, name
    assert {"run.json", "Yearly_Results.csv", "Yearly_Facility_Level_Results.csv",
            "Yearly_Results_Shortages.csv", "SUMMARY_COMPLETE.txt", "task_map.csv"} <= files
    assert pilot or "worker_map.csv" in files
    for name in ("Costs_by_simulation.csv", "Unit_factors.csv", "New_gas_factors.csv",
                 "New_gas_donors.csv", COUNTY_LOOKUP):
        assert checksum(costs / name) == meta["outputs_sha256"][name], name

    # 4. We check hourly coverage, shortages, gas output, contracted imports and capacity.
    sims = range(1, count + 1)
    index = annual_index(sims)
    cols = ["Storage", "Nuclear", "Solar", "Biomass", "Hydropower", "SMR"]
    fields = KEYS + FIELDS + [c + "_MW" for c in cols] + [
        "Calibrated_Shortage_MWh", "Hours_present", "Peak_balance_error", "New_NG_MW",
        "New_Fossil_Fuel_MWh", "Calibrated_Long_Term_Imports_HQ_MWh", "Long_Term_Imports_HQ_MW"]
    y = pd.read_csv(folder / "Yearly_Results.csv", usecols=fields).set_index(KEYS).sort_index()
    short = pd.read_csv(folder / "Yearly_Results_Shortages.csv").set_index(KEYS).sort_index()
    assert y.index.equals(index) and short.index.equals(index)
    np.testing.assert_allclose(y.Calibrated_Shortage_MWh, short.Unmet_Demand_total_MWh, rtol=0, atol=1e-5)
    assert y.groupby(PAIR).Hours_present.sum().eq(227904).all()
    assert y.Hours_present.eq(np.where(index.get_level_values("Year") % 4 == 0, 8784, 8760)).all()
    assert y.Peak_balance_error.between(0, 0.005001).all()
    assert y.New_NG_MW[index.get_level_values("Pathway") != "D"].eq(0).all()
    assert (y.New_Fossil_Fuel_MWh <= y.New_NG_MW * 0.85 * y.Hours_present + 1e-5).all()
    np.testing.assert_allclose(y.Calibrated_Long_Term_Imports_HQ_MWh,
                               y.Long_Term_Imports_HQ_MW * 0.95 * y.Hours_present, atol=1e-5, rtol=0)
    book = ROOT / "1 Decarbonization Pathways/Decarbonization_Pathways.xlsx"
    assert checksum(book) == meta["inputs_sha256"][book.relative_to(ROOT).as_posix()]
    cap = pd.read_excel(book, sheet_name=PATHS)
    expected = np.vstack([cap[p].set_index("Year").loc[YEARS, cols].values for p in PATHS])
    np.testing.assert_allclose(y[[c + "_MW" for c in cols]], np.tile(expected, (count, 1)), atol=1e-6, rtol=0)
    return y, sims, timing


# 5. We match generator IDs, counties and retirement years across the input tables.
def read_factors(costs):
    rates = pd.read_csv(costs / "Unit_factors.csv").set_index(UNIT, verify_integrity=True)
    county = pd.read_csv(costs / COUNTY_LOOKUP).set_index(UNIT, verify_integrity=True)
    new = pd.read_csv(costs / "New_gas_factors.csv").set_index("Year", verify_integrity=True).sort_index()
    fleet = pd.read_csv(next(FOSSIL.glob("1*/*/Fossil_Fuel_Facilities_Data.csv")), index_col=UNIT)
    active = fleet[fleet.Retirement_year >= 2025]
    assert set(active.index) == set(rates.index) == set(county.index)
    proxies = set(active.index[active.min_gen_MW.isna()])
    assert len(active) == 118 and len(proxies) == 8
    assert proxies == set(county.index[county.County_source.isin(["Facility data"])])
    assert proxies == set(rates.index[rates.min_gen_MW.isna()])
    source = active.State.map(STATES) * 1000 + active.FIPS_Code
    assert rates.FIPS.eq(source.loc[rates.index]).all() and rates.FIPS.eq(county.GEOID.loc[rates.index]).all()
    assert rates.Retirement_year.eq(active.Retirement_year.loc[rates.index]).all()
    plants = pd.read_csv(next(FOSSIL.glob("2*/*/New_Fossil_Fuel_Facilities_Data.csv")))
    assert plants.mean_CO2_tons_MW.nunique() == 1 and new.index.tolist() == YEARS.tolist()
    np.testing.assert_allclose(new.co2_per_MWh, plants.mean_CO2_tons_MW.iloc[0] * .90718474)
    return rates, new


# 6. We check the active units in each pathway and year in batches of ten simulations.
def iter_facilities(folder, sims, rates, timing):
    last_year = rates.Retirement_year - int(timing == "start_of_year_BC")
    expected = {(p, yr): set(rates.index if p in ("A", "D") else rates.index[last_year >= yr])
                for p in PATHS for yr in YEARS}
    per_sim = sum(map(len, expected.values()))
    fields = KEYS + [UNIT] + ["total_" + k for k in FIELDS]
    offset = 0
    with pd.read_csv(folder / "Yearly_Facility_Level_Results.csv", usecols=fields, chunksize=10 * per_sim) as batches:
        for f in batches:
            ids = sims[offset:offset + 10]
            assert len(ids) and len(f) == len(ids) * per_sim, "Wrong number of facility rows"
            assert tuple(f.Simulation.unique()) == tuple(ids), "Unexpected simulation order"
            assert not f.duplicated(KEYS + [UNIT]).any()
            groups = f.groupby(KEYS)[UNIT].agg(set)
            assert groups.index.equals(annual_index(ids))
            for (s, p, year), units in groups.items():
                assert units == expected[p, year], (s, p, year, "Mismatched facility coverage")
            yield ids, f
            offset += len(ids)
    assert offset == len(sims), "Incomplete facility summary"


# 7. We apply the damage factors used in Figure 5 and sum damages by source county.
def assign_damages(folder, y, rates, new, sims, timing):
    blocks = []
    for ids, f in iter_facilities(folder, sims, rates, timing):
        unit_sums = f.groupby(KEYS)[["total_" + k for k in FIELDS]].sum()
        np.testing.assert_allclose(unit_sums, y.loc[annual_index(ids), FIELDS], rtol=0, atol=1e-4)
        rows = f.join(rates[["NOx", "SO2", "heat", "FIPS"]], on=UNIT)
        rows["Existing"] = ((rows.total_NOx_lbs * rows.NOx + rows.total_SO2_lbs * rows.SO2) / 2204.62
                            + rows.total_HI_mmBtu * rows.heat)
        assert np.isfinite(rows.Existing).all()
        blocks.append(rows.groupby(KEYS + ["FIPS"]).Existing.sum())
    by_county = pd.concat(blocks)
    del blocks, f, rows

    # 8. We allocate new gas output to the counties of 18 reference plants by online capacity.
    gas = pd.read_csv(folder.parent / "Costs/New_gas_donors.csv")
    assert gas.Facility_ID.is_unique and len(gas) == 18 and gas.donor.isin(rates.index).all()
    r = rates.loc[gas.donor].reset_index(drop=True)
    heat = gas.mean_Heat_Input_mmBtu / gas.Estimated_NameplateCapacity_MW
    gas["FIPS"] = gas.donor.map(rates.FIPS)
    gas["Damages_per_MWh"] = (gas.mean_NOx_lbs_MW * r.NOx + gas.mean_SO2_lbs_MW * r.SO2
        + heat * (r.pm * r["PM2.5"] + .03 * r.CO + .0021 * r.VOC)) / 2204.62
    gas = gas.rename(columns={"Year": "Online"})
    g = y.loc[y.New_Fossil_Fuel_MWh > 0, ["New_Fossil_Fuel_MWh"]].reset_index().merge(gas, how="cross")
    g = g.loc[g.Year >= g.Online].copy()
    cap = g.Estimated_NameplateCapacity_MW
    g["Allocated_MWh"] = g.New_Fossil_Fuel_MWh * cap / g.groupby(KEYS).Estimated_NameplateCapacity_MW.transform("sum")
    g["New_gas"] = g.Allocated_MWh * g.Damages_per_MWh
    new_gas = g.groupby(KEYS + ["FIPS"]).New_gas.sum()
    np.testing.assert_allclose(g.groupby(KEYS).Allocated_MWh.sum().reindex(y.index, fill_value=0),
                               y.New_Fossil_Fuel_MWh, rtol=1e-10)
    np.testing.assert_allclose(g.groupby(KEYS).New_gas.sum().reindex(y.index, fill_value=0),
                               y.New_Fossil_Fuel_MWh * y.index.get_level_values("Year").map(new.Air_per_MWh), rtol=1e-10)
    annual = pd.concat([by_county, new_gas], axis=1).fillna(0)
    annual["Total"] = annual.Existing + annual.New_gas
    return annual, gas


# 9. We discount damages to 2024 at 2% and compare pathways within each simulation.
def summarize(annual, cost_file, geonames, sims):
    factor = pd.Series(1.02 ** (2024 - YEARS), index=YEARS)
    pv = annual.mul(annual.index.get_level_values("Year").map(factor) / 1e6, axis=0)
    index = pd.MultiIndex.from_product([sims, PATHS, sorted(annual.index.unique("FIPS"))],
                                       names=PAIR + ["FIPS"])
    trials = pv.groupby(PAIR + ["FIPS"]).sum().reindex(index, fill_value=0)
    # 10. We check regional sums against Figure 5 for every case, including both B3 cases.
    cost = pd.read_csv(cost_file)
    expected = pd.MultiIndex.from_product([sims, CASES], names=PAIR)
    assert cost.set_index(PAIR).sort_index().index.equals(expected)
    cost["Pathway"] = cost.Pathway.replace({"B3(1)": "B3", "B3(2)": "B3"})
    verify = cost.set_index(PAIR).Air_emissions * 1000
    regional = trials.groupby(PAIR).Total.sum()
    np.testing.assert_allclose(regional.reindex(verify.index), verify, rtol=0, atol=1e-6)
    trials = trials.rename(columns={k: k + "_million_USD2024" for k in trials})
    t = trials.Total_million_USD2024.unstack("Pathway")
    delta = t.subtract(t.A, axis=0)
    means = t.groupby("FIPS").mean()
    change = delta.groupby("FIPS").mean()
    stats = []
    for pathway in PATHS[1:]:
        v = delta[pathway].groupby("FIPS")
        d = change[pathway]
        stats.append(pd.DataFrame(dict(County=means.index.map(geonames), Pathway=pathway,
                     Mean_A_mUSD=means.A, Mean_pathway_mUSD=means[pathway], Mean_change_mUSD=d,
                     Percent_change_in_means=100 * d / means.A.replace(0, np.nan),
                     Paired_change_p05_mUSD=v.quantile(.05), Paired_change_p95_mUSD=v.quantile(.95))))
    result = pd.concat(stats).reset_index()
    assert not result.County.isna().any()
    return trials, result


# 11. We report emissions from existing units and new gas plants in metric tonnes.
def emissions(y, gas, new):
    z = y[["CO2_tons", "NOx_lbs", "SO2_lbs"]].copy()
    z.columns = ["Existing_" + v for v in METRICS]
    z.Existing_CO2 *= .90718474
    z[["Existing_NOx", "Existing_SO2"]] /= 2204.62
    z["Gas_CO2"] = y.New_Fossil_Fuel_MWh * z.index.get_level_values("Year").map(new.co2_per_MWh)
    for v in ("NOx", "SO2"):
        rates = {}
        for yr in YEARS:
            g = gas[gas.Online <= yr]
            rates[yr] = (np.average(g[f"mean_{v}_lbs_MW"], weights=g.Estimated_NameplateCapacity_MW)
                         if len(g) else 0.)
        z["Gas_" + v] = y.New_Fossil_Fuel_MWh * z.index.get_level_values("Year").map(rates) / 2204.62
    for v in METRICS:
        z["Total_" + v] = z["Existing_" + v] + z["Gas_" + v]
    assert np.isfinite(z.values).all() and (z >= 0).all().all()
    return z, z.groupby(PAIR).sum().groupby("Pathway").mean().reindex(PATHS)


# 12. We match county names and boundaries by FIPS code.
def boundaries():
    geo = json.loads(GEO.read_text())
    arcs = [np.cumsum(a, axis=0) * geo["transform"]["scale"] + geo["transform"]["translate"] for a in geo["arcs"]]
    shapes, labels = {}, {}
    states = {value: key for key, value in STATES.items()}
    for obj in geo["objects"]["counties"]["geometries"]:
        k = int(obj["id"])
        labels[k] = obj["properties"]["name"] + ", " + states[k // 1000]
        parts = obj["arcs"] if obj["type"] == "MultiPolygon" else [obj["arcs"]]
        shapes[k] = [np.concatenate([arcs[i] if i >= 0 else arcs[~i][::-1] for i in part[0]]) for part in parts]
    return shapes, labels


# 13. We map percentage changes and plot dollar changes for B1 and D relative to A.
def map_figure(folder, result, shapes, pilot=False):
    paths = ("B1", "D")
    data = result.loc[result.Pathway.isin(paths)].copy()
    percent = 100 * (data.Mean_pathway_mUSD - data.Mean_A_mUSD) / data.Mean_A_mUSD.replace(0, np.nan)
    np.testing.assert_allclose(percent, data.Percent_change_in_means, equal_nan=True)
    assert set(data.FIPS) <= shapes.keys()
    assert not data.duplicated(["Pathway", "FIPS"]).any()
    assert set(data.loc[data.Pathway == "B1", "FIPS"]) == set(data.loc[data.Pathway == "D", "FIPS"])
    # 14. We use a common color scale for the maps and a common dollar scale for the bars.
    vmax = max(1, data.Percent_change_in_means.abs().max())
    norm = TwoSlopeNorm(vmin=-vmax, vcenter=0, vmax=vmax)
    cmap = plt.get_cmap("RdBu_r")
    limit = data.Mean_change_mUSD.abs().max() * 1.1
    style = {"font.size": 16, "svg.fonttype": "none", "svg.hashsalt": "Figure6", "axes.spines.top": False, "axes.spines.right": False}
    with plt.rc_context(style):
        fig, axes = plt.subplots(2, 2, figsize=(13, 14), gridspec_kw={"width_ratios": [1, 1.25]})
        for row, path in enumerate(paths):
            by_county = data.loc[data.Pathway == path].set_index("FIPS")
            ma, ba = axes[row]
            for code, parts in shapes.items():
                value = by_county.Percent_change_in_means.get(code, np.nan)
                fill = cmap(norm(value)) if np.isfinite(value) else "#eeeeee"
                for ring in parts:
                    ma.add_patch(Polygon(ring, closed=True, facecolor=fill, edgecolor="white", lw=.35))
            ma.set(xlim=(-73.8, -66.8), ylim=(40.8, 47.6))
            ma.set_aspect(1 / np.cos(np.deg2rad(44)))
            ma.axis("off")
            ma.set_title(f"({'ac'[row]}) {path}: percentage change from A", loc="left", fontsize=16)
            change = by_county.set_index("County").Mean_change_mUSD.sort_values()
            ba.barh(change.index, change, color=["#2166ac" if v < 0 else "#b2182b" for v in change], height=.7)
            ba.axvline(0, color="#444", lw=.8)
            ba.set_xlim(-limit, limit)
            ba.tick_params(axis="both", labelsize=14)
            ba.grid(axis="x", alpha=.15)
            ba.set_axisbelow(True)
            ba.set_title(f"({'bd'[row]}) {path}: mean change from A", loc="left", fontsize=16)
            ba.set_xlabel("Million 2024 USD")
        fig.subplots_adjust(left=.025, right=.98, top=.965, bottom=.085, hspace=.20, wspace=.54)
        cax = fig.add_axes([.075, .032, .30, .014])
        bar = fig.colorbar(ScalarMappable(norm=norm, cmap=cmap), cax=cax, orientation="horizontal",
                     label="Change in mean damages (%)")
        bar.solids.set_rasterized(False)
        if pilot:
            fig.suptitle("PILOT    /    10 SIMULATIONS", y=1.015)
        for ext in ("pdf", "png", "svg"):
            fig.savefig(folder / f"Figure6.{ext}", dpi=450, bbox_inches="tight", facecolor="white",
                        metadata={"Date": None} if ext == "svg" else None)
        plt.close(fig)

    # 15. We publish the full simulation results with five digits in each county code.
    if not pilot:
        shutil.copyfile(folder / "Figure6.svg", svg_path("6"))
        data["FIPS"] = data.FIPS.astype(str).str.zfill(5)
        data.to_csv(figure_folder("6") / "Figure6.csv", index=False)
        shutil.copyfile(GEO, figure_folder("6") / "New_England_county_boundaries.json")


# 16. We export annual emissions, county damages and the data for both maps.
def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--results", type=Path, help="Directory containing Final and Costs")
    parser.add_argument("--pilot", action="store_true", help="Plot the saved 10-run pilot with January retirements")
    args = parser.parse_args()
    default = ROOT.parent / "Results/PHASED"
    if args.pilot and not (default / "Final/run.json").is_file():
        default = default.parent / "Archive/Previous/PHASED"
    root = (args.results or (default if args.pilot else default / "Full_1000_05")).resolve()
    folder, costs = root / "Final", root / "Costs"
    y, sims, timing = read_dispatch(folder, args.pilot)
    rates, new = read_factors(costs)
    shapes, labels = boundaries()
    annual, gas = assign_damages(folder, y, rates, new, sims, timing)
    trials, result = summarize(annual, costs / "Costs_by_simulation.csv", labels, sims)
    z, means = emissions(y, gas, new)
    output = root / "Emissions"
    output.mkdir(parents=True, exist_ok=True)
    trials.to_csv(output / "County_damage_draws.csv")
    result.to_csv(output / "Figure6_source.csv", index=False)
    z.to_csv(output / "Annual_emissions_metric_tonnes.csv")
    means.to_csv(output / "Cumulative_mean_emissions_metric_tonnes.csv")
    gas[["Facility_ID", "Online", "donor", "FIPS", "Damages_per_MWh"]].to_csv(
        output / "New_gas_reference_counties.csv", index=False)
    map_figure(root, result, shapes, args.pilot)
    print(f"Verified {len(sims)*len(CASES):,} air damage totals, {trials.index.unique('FIPS').size} source counties and {len(z)} pathway-years.")


if __name__ == "__main__":
    main()
