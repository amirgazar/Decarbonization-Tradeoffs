"""We estimate the ecological impacts of additions to each pathway's 2024 fleet."""
import hashlib
import json
import calendar
import math

import numpy as np
import pandas as pd

PATHS = ("A", "B1", "B2", "B3", "C1", "C2", "C3", "D")
PILOT = "dispatch_v3_overnight_0001_0010_annual_05"
PRODUCTION = "dispatch_0001_1000_05"
YEARS = range(2025, 2051)
KEYS = ["Simulation", "Pathway", "Year"]
CAPACITY = {
    "Nuclear": "Nuclear_MW", "Hydropower": "Hydropower_MW", "Biomass": "Biomass_MW",
    "Solar": "Solar_MW", "Onshore Wind": "Onshore_Wind_MW", "Offshore Wind": "Offshore_Wind_MW",
    "SMR": "SMR_MW", "New NG": "New_NG_MW", "Imports QC": "Imports_HQ_MW",
    "Imports NBSO": "Imports_NBSO_MW", "Imports NYISO": "Imports_NYISO_MW", "Storage": "Storage_MW",
}
GEN = ["SMR_MWh", "New_Fossil_Fuel_MWh"]
IMPORTS = ["Calibrated_Long_Term_Imports_HQ_MWh", "Calibrated_Spot_Market_Imports_HQ_MWh"]
TOTALS = {
    "Land": ["Reservoir", "New gas land", "SMR land", "Wind land", "Solar land"],
    "Mortality": ["Wind birds", "Wind bats", "Solar birds"],
    "Withdrawals": ["SMR withdrawals", "Gas withdrawals"],
    "Consumption": ["SMR consumption", "Gas consumption"],
}


def require(condition, message):
    if not condition:
        raise ValueError(message)


def sha256(path):
    # 1. We read large dispatch tables in blocks to limit memory use during checksum verification.
    digest = hashlib.sha256()
    with path.open("rb") as stream:
        for block in iter(lambda: stream.read(1048576), b""):
            digest.update(block)
    return digest.hexdigest()


def verify_dispatch(folder, pilot):
    """We check file hashes, dispatch settings, hourly coverage and paired draws for the selected run."""
    manifest = folder / "Final_checksums.txt"
    require(manifest.is_file(), f"No verified final dispatch in {folder}")
    inventory = {}
    for line in manifest.read_text().splitlines():
        digest, name = line.split("  ", 1)
        require(name not in inventory, f"Duplicate checksum for {name}")
        inventory[name] = digest
    for name in ("run.json", "SUMMARY_COMPLETE.txt", "stream_map.csv", "draw_audit.csv",
                 "Coverage_and_accounting.csv", "Yearly_Results.csv"):
        item = folder / name
        require(item.is_file() and sha256(item) == inventory.get(name),
                f"Missing or changed dispatch input {name}")
    cfg = json.loads((folder / "run.json").read_text())
    expected = dict(run=PILOT if pilot else PRODUCTION, first=1, last=10 if pilot else 1000,
                    retirement_timing="start_of_year_BC" if pilot else "end_of_year_BC",
                    reconciliation="single_forward", gas_priority="before_spot",
                    proxy_profiles="heat_and_wood_v1")
    for key, value in expected.items():
        require(cfg.get(key) == value, f"Expected dispatch {key}={value}, got {cfg.get(key)}")
    trials = np.arange(cfg["first"], cfg["last"] + 1)
    pairs = pd.MultiIndex.from_product([trials, PATHS])
    audit = pd.read_csv(folder / "draw_audit.csv").set_index(KEYS[:2]).sort_index()
    coverage = pd.read_csv(folder / "Coverage_and_accounting.csv").set_index(KEYS[:2]).sort_index()
    streams = pd.read_csv(folder / "stream_map.csv").set_index("Simulation").sort_index()
    require(audit.index.equals(pairs) and coverage.index.equals(pairs)
            and streams.index.equals(pd.Index(trials)), "Incomplete or duplicated trial IDs")
    require(coverage.Hours.eq(227904).all() and coverage.Peak_balance_error.between(0, .005001).all(),
            "Incomplete hours or excessive power balance error")
    shared = audit[["Stream", "Weather", "Index"]]
    require(shared.notna().all().all() and shared.groupby("Simulation").nunique().eq(1).all().all()
            and streams.SHA256.is_unique and streams.SHA256.equals(shared.groupby("Simulation").Stream.first()),
            "Dispatch draws are unpaired or repeated")
    return cfg, trials


def load(root, folder, trials):
    # 2. We define pathway capacities and additions.
    annual = folder / "Yearly_Results.csv"
    file_path = root / "1 Decarbonization Pathways/Decarbonization_Pathways.xlsx"
    all_sheets = pd.read_excel(file_path, sheet_name=list(PATHS))
    df_list = []
    for sheet_name, df in all_sheets.items():
        df["Pathway"] = sheet_name
        df_list.append(df)
    decarb_pathways = pd.concat(df_list, ignore_index=True)
    techs = list(CAPACITY)
    schedule = decarb_pathways.set_index(["Pathway", "Year"])[techs].sort_index()
    expected = pd.MultiIndex.from_product([PATHS, range(2024, 2051)])
    require(schedule.index.equals(expected) and np.isfinite(schedule).all().all(), "Bad capacity schedule")
    # 3. We include additions in 2025 by using the fleet in place at the end of 2024.
    baseline = decarb_pathways["Year"].min()
    target = 2050
    df0 = decarb_pathways.query("Year == @baseline").set_index("Pathway")
    df1 = decarb_pathways.query("Year == @target").set_index("Pathway")
    delta = df1[techs] - df0[techs]
    require((delta >= 0).all().all() and not delta.loc["A"].any(), "Check capacity additions")

    # 4. We calculate annual generation and Québec deliveries.
    energy = GEN + IMPORTS
    cols = KEYS + ["Hours_present"] + list(CAPACITY.values()) + energy
    d = pd.read_csv(annual, usecols=cols + [v.replace("_MWh", "_TWh") for v in energy])
    d = d.set_index(KEYS).sort_index()
    require(d.index.equals(pd.MultiIndex.from_product([trials, PATHS, YEARS])),
            f"Expected {len(trials):,} simulations x 8 pathways x 26 years")
    require(np.isfinite(d).all().all() and (d[energy] >= 0).all().all(), "Check dispatch inputs")
    hours = np.tile([8784 if calendar.isleap(y) else 8760 for y in YEARS], len(trials)*len(PATHS))
    np.testing.assert_array_equal(d.Hours_present, hours)
    for field in energy:
        np.testing.assert_allclose(d[field], d[field.replace("_MWh", "_TWh")]*1e6, rtol=1e-9, atol=1e-5)
    # 5. We compare installed capacity in each annual record with the workbook values in MW.
    check = d[list(CAPACITY.values())].to_numpy()
    np.testing.assert_allclose(check, schedule.reindex(d.index.droplevel(0)), rtol=0, atol=1e-6)
    for field, capacity in zip(GEN, ("SMR_MW", "New_NG_MW")):
        require((d[field] <= d[capacity] * hours + 1e-5).all(), f"{field} exceeds installed output")
    print(f"Verified {len(d):,} annual rows and {check.size:,} capacity entries.")
    print("2050 onshore wind (MW)", schedule.xs(2050, level="Year")["Onshore Wind"].to_dict())
    return schedule, delta, d


def reservoir_capacity(schedule, d):
    """We estimate the peak hydropower capacity needed for B3 deliveries from Québec above B1."""
    deliveries = d[IMPORTS].sum(axis=1).unstack("Pathway")
    hours = d.Hours_present.unstack("Pathway")
    require(hours.B3.eq(hours.B1).all() and hours.B3.gt(0).all(), "Unpaired hours for Québec deliveries")
    # 6. We divide the extra MWh delivered to B3 by the capacity factor and the hours in that year.
    cf = 0.65
    incremental = (deliveries.B3 - deliveries.B1).clip(lower=0)
    annual = (incremental / (cf * hours.B3)).unstack("Year")
    cases = pd.DataFrame({"peak": annual.max(axis=1), "delivered": annual[2050]})

    # 7. We use an 8,760-hour year for the two sensitivity cases based on transmission capacity.
    qc = schedule["Imports QC"].unstack("Pathway").loc[2025:]
    gap = (qc.B3 - qc.B1).clip(lower=0).to_numpy()
    supported = np.minimum(gap, deliveries.B3.unstack("Year").to_numpy() / 8760) / cf
    cases["gross"] = np.maximum(0, np.diff(supported, axis=1, prepend=0)).sum(axis=1)
    cases["net"] = supported[:, -1]
    require(cases.max().max() <= 9000 + 1e-7, "Attribution exceeds the 9 GW B3 assumption")
    print("B3 mean allocated hydro MW", cases.mean().round(1).to_dict())
    return cases


def b3_sensitivity(impacts, factors, allocations):
    """We vary the hydropower capacity estimate and hold other land use and hectares flooded per MW fixed."""
    b3 = impacts.xs("B3", level="Pathway")
    other = b3.Land - b3.Reservoir
    flooded = allocations.mul(factors.Reservoir, axis=0)
    land = flooded.add(other, axis=0)
    np.testing.assert_allclose(land["peak"], b3.Land, rtol=1e-12)
    return pd.concat([
        pd.DataFrame({"Basis": basis, "Hydro_MW": allocations[key],
                      "Newly_flooded_ha": flooded[key], "Total_B3_ha": land[key],
                      "Change_from_peak_ha": land[key] - land["peak"]})
        for key, basis in (("peak", "Peak incremental deliveries"), ("delivered", "Incremental 2050 deliveries"),
                           ("gross", "Gross transfer additions"), ("net", "Net 2050 transfer gap"))
    ])


def triangular(u, low, mode, high):
    # 8. We use the same percentile for withdrawals and consumption within each technology.
    return np.where(u < (mode-low)/(high-low),
                    low + np.sqrt(u*(high-low)*(mode-low)),
                    high - np.sqrt((1-u)*(high-low)*(high-mode)))


# 9. We vary land use for new gas plants and water withdrawals for gas plants and SMRs.
# 10. We convert 0.08 acres per MW to hectares before calculating land use.
DEFAULT_CASE = "reference"
CASES = {
    "alternative": {"gas_ha_MW": .033, "gas_gal_MWh": (0, 4, 20), "smr_gal_MWh": (700, 1100, 2600)},
    "reference": {"gas_ha_MW": .08 * .40468564224, "gas_gal_MWh": (0, 2, 4),
                  "smr_gal_MWh": (800, 1101, 2600)},
}


def rates(trials, case=DEFAULT_CASE):
    """We use the same ecological coefficients for every pathway in a simulation."""
    # 11. We calculate land in hectares per MW.
    # 12. We draw full blocks so the pilot and full run share their first ten simulations.
    draw = np.random.default_rng(20260920)
    n = 1000
    inputs = CASES[case]
    # 13. We exclude the 25% of Eastmain already covered by water (doi:10.1029/2011GB004074).
    # For Robert-Bourassa and Laforge-1 we use Bilodeau et al., Table 1 (doi:10.1080/20442041.2017.1401702).
    flooded = 100 * np.array([602.9 * .75 / (480+768+150), 2630/5616, 923/878])
    landrates = {
        "Solar land": draw.gamma(4.25, .82, n),
        "Wind land": draw.gamma(3.695, 9.382, n),
        "Reservoir": draw.uniform(flooded.min(), flooded.max(), n),
    }

    # 14. We calculate annual bird and bat deaths per MW.
    # 15. We skip the block reserved for large birds to keep the bat and solar bird draws paired.
    draw.gamma(.20, 2.54, n)
    birdrates = {
        "Wind bats": draw.gamma(1.538, 4.160, n),
        "Solar birds": draw.lognormal(np.log(1.214), 1.409, n),
    }
    gas = draw.random(n)
    r = pd.DataFrame({**landrates, **birdrates}, index=pd.Index(np.arange(1, n + 1), name="Simulation"))
    # 16. We use the SMR footprint range from LENOWISCO, Table 3-1, and the gas footprint for the selected case.
    r["SMR land"] = draw.uniform(.0088, .0522, n)
    r["New gas land"] = inputs["gas_ha_MW"]
    # 17. We fit the all-bird rate to the US mean of 1.83 and median of 1.26 deaths per MW per year
    # from Allison and Butryn (2020), AWWIC bird report, Table B1(a).
    sigma = math.sqrt(2 * math.log(1.83/1.26))
    r["Wind birds"] = draw.lognormal(math.log(1.26), sigma, n)

    # 18. We calculate cooling water in US gallons per MWh.
    smr = draw.random(n)
    # For the reference case, we use medians from Macknick et al. (2012), Tables 2 and 3,
    # as the modes of the triangular distributions. We use the same consumption rates in both cases.
    # 19. We use values for nuclear plants with cooling towers to represent water-cooled SMRs.
    g, s = inputs["gas_gal_MWh"], inputs["smr_gal_MWh"]
    r["Gas withdrawals"] = triangular(gas, *g)
    r["SMR withdrawals"] = triangular(smr, *s)
    r["Gas consumption"] = triangular(gas, 0, 2, 4)
    r["SMR consumption"] = triangular(smr, 581, 672, 845)
    for tech in ["Gas", "SMR"]:
        require((r[tech+" consumption"] <= r[tech+" withdrawals"]).all(), "Water mass balance")
    return r.loc[trials]


def physical(schedule, delta, d, case=DEFAULT_CASE, allocations=None):
    cases = reservoir_capacity(schedule, d) if allocations is None else allocations
    factors = rates(cases.index, case)
    # 20. We calculate land in hectares.
    # 21. We pair each pathway's capacity additions with the same rates within each simulation.
    sim_path = d.groupby(["Simulation", "Pathway"])[GEN].sum()
    techs = ["Solar", "Onshore Wind", "SMR", "New NG"]
    fields = ["Solar land", "Wind land", "SMR land", "New gas land"]
    cap_diff = delta[techs].reindex(sim_path.index, level="Pathway")
    samp = factors.reindex(sim_path.index, level="Simulation")
    land_diff_ha = cap_diff.multiply(samp[fields].set_axis(techs, axis=1), axis=0)
    out = land_diff_ha.set_axis(fields, axis=1)

    # 22. We calculate annual bird and bat deaths in 2050.
    on_cap = cap_diff["Onshore Wind"]
    sol_cap = cap_diff["Solar"]
    out["Solar birds"] = samp["Solar birds"] * sol_cap
    out["Wind birds"] = samp["Wind birds"] * on_cap
    out["Wind bats"] = samp["Wind bats"] * on_cap

    # 23. We assign the peak incremental Québec generating capacity to B3 in each simulation.
    hydro_mw = cases["peak"].reindex(sim_path.index, level="Simulation")
    out["Reservoir"] = (sim_path.index.get_level_values("Pathway") == "B3") * hydro_mw * samp["Reservoir"]

    # 24. We calculate cooling water over 2025 to 2050.
    # 25. We multiply final generation in MWh by the paired rates for each technology.
    for tech, energy in zip(["SMR", "Gas"], GEN):
        for measure in ("withdrawals", "consumption"):
            key = f"{tech} {measure}"
            out[key] = sim_path[energy] * samp[key]

    # 26. We calculate totals within each simulation and pathway.
    for total, columns in TOTALS.items():
        out[total] = out[columns].sum(axis=1)
    require(np.isfinite(out).all().all() and (out >= 0).all().all(), "Bad ecological values")
    require(not out.xs("A", level="Pathway").to_numpy().any(), "Baseline must have zero additions")
    require((out.Consumption <= out.Withdrawals).all(), "Consumption exceeds withdrawals")
    return out, factors, cases
