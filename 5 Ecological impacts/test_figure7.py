"""We test ecological calculations and Figure 7 labels using local inputs."""
from pathlib import Path
from tempfile import TemporaryDirectory
import json
import zlib
from PIL import TiffImagePlugin
import unittest
from unittest.mock import Mock, patch

import numpy as np
import pandas as pd

from Figure7 import WHISKERS, combined_summary, plot_interval, range_labels, summarize
from Impacts import (IMPORTS, KEYS, PATHS, YEARS, b3_sensitivity,
                        physical, rates, sha256)
from Proximity import (EXCLUSIVE, RASTER, STEP, _simulate_sites, daytime_population, masks,
                          population_file, population_tiles, simulate)

ROOT = Path(__file__).resolve().parents[1]


class Figure7Tests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        sheets = pd.read_excel(ROOT / "1 Decarbonization Pathways/Decarbonization_Pathways.xlsx",
                               sheet_name=list(PATHS))
        cls.schedule = pd.concat({k: v.set_index("Year") for k, v in sheets.items()},
                                 names=KEYS[1:])
        cls.delta = cls.schedule.xs(2050, level="Year") - cls.schedule.xs(2024, level="Year")

    def test_pilot_coefficients_match_full_run(self):
        pilot = rates(np.arange(1, 11))
        full = rates(np.arange(1, 1001))
        pd.testing.assert_frame_equal(pilot, full.iloc[:10])
        self.assertTrue(full["SMR land"].between(.0088, .0522).all())
        self.assertTrue(full["New gas land"].eq(.08 * .40468564224).all())
        pd.testing.assert_frame_equal(full, rates(full.index, "reference"))
        np.testing.assert_array_equal(full["Gas withdrawals"], full["Gas consumption"])
        comparison = rates(full.index, "alternative")
        self.assertTrue(comparison["New gas land"].eq(.033).all())
        for key in ("SMR consumption", "Gas consumption", "Wind birds", "SMR land"):
            pd.testing.assert_series_equal(full[key], comparison[key])
        self.assertTrue(full["Gas withdrawals"].between(0, 4).all())
        self.assertTrue(full["SMR withdrawals"].between(800, 2600).all())
        self.assertTrue((full["Gas withdrawals"] < comparison["Gas withdrawals"]).all())
        self.assertTrue((full["SMR withdrawals"] > comparison["SMR withdrawals"]).all())
        self.assertTrue((full["SMR withdrawals"] >= full["SMR consumption"]).all())

    def test_landscan_required(self):
        with TemporaryDirectory() as tmp, patch.dict("os.environ", {"PHASED_LANDSCAN": ""}):
            root = Path(tmp) / "repo"
            folder = root / "4 External Data/ORNL LandScan/landscan-usa-2021-day"
            folder.mkdir(parents=True)
            for name in ("landscan-usa-2021-gu-day.tif", "landscan-usa-2021-conus-day-colorized.tif",
                         "landscan-usa-2021-conus-night.tif", "landscan-global-2026.tif",
                         "conus_day_metadata.xml"):
                candidate = folder / name
                candidate.touch()
                with self.assertRaisesRegex(ValueError, RASTER):
                    population_file(root, candidate)
            with self.assertRaisesRegex(ValueError, RASTER):
                population_file(root)
            with self.assertRaisesRegex(ValueError, RASTER):
                simulate(root, self.delta, None, [1])
            (folder / RASTER).touch()
            self.assertEqual(population_file(root), folder / RASTER)
            with self.assertRaisesRegex(ValueError, RASTER):
                population_file(root, folder / "landscan-usa-2021-gu-day.tif")

    def test_daytime_reader_and_input_validation(self):
        # 1. We build a small GeoTIFF with horizontal differencing and one cell marked as missing.
        with TemporaryDirectory() as tmp:
            path = Path(tmp) / RASTER
            with self.assertRaises(ValueError):
                population_file(ROOT, path)
            values = np.array([[10, 0, -32768, 7], [3, 1, 0, 0]], dtype="<i2")
            diff = np.diff(values, axis=1, prepend=np.zeros((2, 1), dtype="<i2"))
            raw = zlib.compress(diff.tobytes())
            tags = TiffImagePlugin.ImageFileDirectory_v2()
            for key, value in {256:4, 257:2, 258:16, 259:8, 262:1, 277:1, 317:2, 322:4, 323:2,
                               324:1024, 325:len(raw), 339:2, 33550:(1/1200, 1/1200, 0.),
                               33922:(0., 0., 0., -72., 44., 0.),
                               34735:(1, 1, 0, 2, 1025, 0, 1, 1, 2048, 0, 1, 4326),
                               42113:"-32768"}.items():
                tags[key] = value
            with path.open("wb") as stream:
                tags.save(stream)
                stream.seek(1024)
                stream.write(raw)
            self.assertEqual(population_file(ROOT, path), path)
            bounds = (-73, 43, -71, 45)
            with self.assertRaisesRegex(ValueError, "extent"):
                list(population_tiles(path, bounds))
            lon, lat, pop = next(population_tiles(path, bounds, conus=False))
            np.testing.assert_array_equal(pop, [10, 7, 3, 1])
            self.assertAlmostEqual(lon[0], -72+.5/1200)
            self.assertAlmostEqual(lat[0], 44-.5/1200)

    def test_original_conus(self):
        try:
            source = population_file(ROOT)
        except ValueError:
            import os
            if os.environ.get("PHASED_LANDSCAN"):
                raise
            self.skipTest("Original CONUS raster is absent. Figure 7 will refuse to run.")
        # 2. We compare the grid totals with an independent reading of the ORNL data using libtiff.
        self.assertEqual(sha256(source), "45710edff9f379aeebdd1087dac48510d04f6f5fc8d147543cc7ed02e672ecc1")
        land, _ = masks(ROOT)
        xy, population = daytime_population(source, land)
        self.assertEqual(len(xy), 234952)
        self.assertEqual(int(population.sum()), 15165753)

    def test_mixed_sample_sizes(self):
        def table(count, name):
            idx = pd.MultiIndex.from_product([range(1, count+1), ["B1", "B2"]], names=KEYS[:2])
            return pd.DataFrame({name: np.arange(len(idx))}, index=idx)
        a, b = table(10, "Land"), table(1000, "Unique")
        totals = combined_summary(a, b)
        self.assertEqual(totals.at["B2", ("Max", "Unique")], 1999)
        self.assertEqual(totals.at["B2", ("Max", "Land")], 19)
        diff = combined_summary(a, b, differences=True)
        self.assertTrue(diff.loc["B2"].eq(1).all())

    def test_paired_proximity(self):
        # 3. We use fixed grid points to test how the model counts people in overlapping buffers.
        # We use the same county boundaries as Figure 6 for this offline test.
        relative = Path("4 External Data/U.S. Census Geo Data/New_England_county_boundaries.json")
        source, = (ROOT / "6 Figures").glob("Figure 6 */" + relative.name)
        archive = json.loads((ROOT / "Input_archive.json").read_text(encoding="utf-8"))
        self.assertEqual(sha256(source), archive["files"][relative.as_posix()]["sha256"])
        with TemporaryDirectory() as work:
            target = Path(work) / relative
            target.parent.mkdir(parents=True)
            target.write_bytes(source.read_bytes())
            land, sea = masks(Path(work))
        points = np.argwhere(land)[::60, ::-1] * STEP - 500
        pop = np.arange(1, len(points) + 1, dtype=float)
        p = _simulate_sites(self.delta, None, [1, 2], land, sea, points, pop)
        self.assertEqual(len(p), 16)
        np.testing.assert_array_equal(p[EXCLUSIVE].sum(axis=1), p.Unique)
        self.assertTrue((p.Contacts >= p.Unique).all())
        self.assertTrue((p.Unique <= pop.sum()).all())
        self.assertTrue((p.Contacts > p.Unique).any())
        self.assertTrue((p["Multiple types"] > 0).any())

    def test_workbook_and_allocation(self):
        # 4. We check 2050 onshore wind capacity and additions since 2024 in B1 and B2.
        for path in ("B1", "B2"):
            self.assertEqual(self.schedule.at[(path, 2050), "Onshore Wind"], 15278)
            self.assertEqual(self.delta.at[path, "Onshore Wind"], 12045)
        self.assertEqual(self.schedule.at[("C1", 2030), "SMR"], 0)
        self.assertGreater(self.schedule.at[("C1", 2031), "SMR"], 0)
        idx = pd.MultiIndex.from_product([[1, 2], PATHS, YEARS], names=KEYS)
        # 5. We test a leap-year peak, lower deliveries in 2050 and a negative B3 minus B1 difference in trial 2.
        d = pd.DataFrame(0., index=idx, columns=[*IMPORTS, "SMR_MWh", "New_Fossil_Fuel_MWh"])
        d["Hours_present"] = 8760
        d.loc[(1, "B3"), IMPORTS[0]] = 2000 * 8760
        d.loc[(1, "B1"), IMPORTS[0]] = 500 * 8760
        d.loc[(slice(None), slice(None), 2028), "Hours_present"] = 8784
        d.loc[(1, "B3", 2028), IMPORTS[1]] = 1800 * 8784 - 1500 * 8760
        d.loc[(2, "B1"), IMPORTS[1]] = 100 * 8760
        d.loc[(1, "C1", 2031), "SMR_MWh"] = 100
        impacts, factors, cases = physical(self.schedule, self.delta, d)
        np.testing.assert_allclose(cases.loc[1, ["peak", "delivered", "gross", "net"]],
                                   np.array([1800, 1500, 2400, 1900]) / .65)
        self.assertAlmostEqual(impacts.at[(1, "B3"), "Reservoir"], 1800 / .65 * factors.at[1, "Reservoir"])
        no_gap = self.schedule.copy()
        no_gap["Imports QC"] = 0
        changed, _, _ = physical(no_gap, self.delta, d)
        pd.testing.assert_frame_equal(impacts, changed)
        self.assertTrue(cases.loc[2].eq(0).all())
        self.assertEqual(impacts.at[(1, "C1"), "Withdrawals"], 100 * factors.at[1, "SMR withdrawals"])
        self.assertEqual(impacts.at[(1, "B1"), "Mortality"], impacts.at[(1, "B2"), "Mortality"])
        cases_ha = b3_sensitivity(impacts, factors, cases)
        self.assertEqual(len(cases_ha), 8)
        change = cases_ha.loc[1].set_index("Basis").Change_from_peak_ha
        self.assertEqual(change["Peak incremental deliveries"], 0)
        self.assertGreater(change["Gross transfer additions"], 0)
        self.assertLess(change["Incremental 2050 deliveries"], 0)

    def test_interval_uses_total_percentiles(self):
        # 6. We separate the extremes from both percentiles and include a mean above P95.
        idx = pd.MultiIndex.from_product([range(1, 101), ["B1", "B2", "C1"]], names=KEYS[:2])
        data = pd.DataFrame({"Land": np.column_stack((np.arange(100), np.zeros(100),
                             np.r_[np.ones(99), 500])).ravel()}, index=idx)
        stats = summarize(data)
        self.assertEqual(WHISKERS, ("P05", "P95"))
        ax = Mock()
        plot_interval(ax, *(stats[q]["Land"] for q in WHISKERS))
        positions, centers = ax.errorbar.call_args.args
        errors = ax.errorbar.call_args.kwargs["yerr"]
        np.testing.assert_array_equal(positions, [0, 2])
        np.testing.assert_allclose(centers - errors, [4.95, 1])
        np.testing.assert_allclose(centers + errors, [94.05, 1])
        self.assertGreater(stats.at["C1", ("Mean", "Land")], 1)

    def test_range_labels(self):
        self.assertEqual(range_labels("Land", 0, 0), ("", ""))
        self.assertEqual(range_labels("Mortality", 0, .60534), ("0.00", "0.61"))
        self.assertEqual(range_labels("Land", .000651626, .002094435), ("0.01", "0.01"))
        self.assertEqual(range_labels("Withdrawals", .000102042, .0030277), ("0.01", "0.01"))
        self.assertEqual(range_labels("Unique", 8.8, 11.2101), ("8.80", "11.22"))
        with self.assertRaises(ValueError):
            range_labels("Unique", 1, 0)

    def test_total_extrema_and_percentiles(self):
        idx = pd.MultiIndex.from_product([range(1, 11), ["B1"]], names=KEYS[:2])
        data = pd.DataFrame({"Solar": np.arange(10), "Wind": np.arange(9, -1, -1)}, index=idx)
        data["Land"] = data.sum(axis=1)
        stats = summarize(data).loc["B1"].unstack()
        self.assertEqual(stats.at["Min", "Land"], 9)
        self.assertEqual(stats.at["Max", "Land"], 9)
        np.testing.assert_allclose(stats.loc[["Min", "P05", "Mean", "Median", "P95", "Max"], "Solar"],
                                   [0, .45, 4.5, 4.5, 8.55, 9])


if __name__ == "__main__":
    unittest.main()
