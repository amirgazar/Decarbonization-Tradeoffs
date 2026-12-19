"""We compare the published figures, supplemental tables and study scope offline."""
import calendar
import csv
import hashlib
import json
import statistics
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parent
FIGURES = ROOT / "6 Figures"
TABLES = ROOT / "7 Supplemental tables"
GUIDE = json.loads((ROOT / "phased-agent-runner.json").read_text(encoding="utf-8"))
STUDY = GUIDE["full_analysis_scope"]


def rows(folder, pattern):
    path, = folder.glob(pattern)
    with path.open(encoding="utf-8-sig", newline="") as stream:
        return list(csv.DictReader(stream))


class PublicationTests(unittest.TestCase):
    def test_inventory(self):
        # 1. We check the published files without downloading the model inputs.
        manifest = json.loads((FIGURES / "Figure_manifest.json").read_text(encoding="utf-8"))
        self.assertEqual(manifest["simulations"], STUDY["simulation_ids"]["last"])
        self.assertEqual(manifest["hours_per_pathway_per_simulation"], STUDY["hours_per_pair"])
        self.assertEqual(manifest["pathways"], len(STUDY["dispatch_pathways"]))
        for name, expected in manifest["sha256"].items():
            self.assertEqual(hashlib.sha256((FIGURES / name).read_bytes()).hexdigest(), expected, name)
        for n in range(1, 8):
            table = rows(TABLES, f"Table G{n} - *.csv")
            self.assertTrue(table)
            self.assertTrue(all(None not in row and None not in row.values() for row in table))
        for path in GUIDE["entry_points"].values():
            self.assertTrue((ROOT / path).is_file(), path)
        for mode in GUIDE["run_modes"].values():
            for step in mode["steps"]:
                self.assertIn(step, GUIDE["command_templates"])

    def test_cost_comparisons(self):
        # 2. We compare the 2% totals and paired differences with Figure 5.
        totals = {r["Cost_case"]: r for r in rows(TABLES, "Table G1 - *.csv")
                  if r["Discount_rate_pct"] == "2" and r["Row_type"] == "Total"}
        paired = {r["Cost_case"]: r for r in rows(TABLES, "Table G6 - *.csv")
                  if r["Discount_rate_pct"] == "2"}
        chart = {r["Pathway"]: r for r in rows(FIGURES, "Figure 5 */Figure5.csv")}
        draws = rows(FIGURES, "Figure 5 */Figure5_paired_differences.csv")
        cases = set(STUDY["dispatch_pathways"]) - {"B3"} | {"B3(1)", "B3(2)"}
        self.assertEqual(set(chart), cases)
        self.assertEqual(set(totals), cases)
        self.assertEqual(set(paired), cases - {"B1"})
        self.assertEqual(sorted(int(r["Simulation"]) for r in draws), list(range(1, 1001)))
        for case, record in chart.items():
            for column, field in [("Total", "Mean"), ("Cost_P05", "P05"), ("Cost_P95", "P95")]:
                self.assertAlmostEqual(float(record[column]), float(totals[case][field + "_billion_USD_2024"]), 7)
            differences = [float(r[case]) for r in draws]
            if case == "B1":
                self.assertTrue(all(x == 0 for x in differences))
                continue
            row = paired[case]
            self.assertEqual(row["Reference"], "B1")
            self.assertEqual(int(row["Paired_simulations"]), len(draws))
            self.assertEqual(int(row["Lower_total_count"]), sum(x < 0 for x in differences))
            mean = float(row["Mean_total_difference_bn_USD_2024"])
            self.assertAlmostEqual(mean, statistics.mean(differences), 7)
            self.assertAlmostEqual(mean, float(record["Total"]) - float(chart["B1"]["Total"]), 7)
            for pct in ("P05", "P95"):
                self.assertAlmostEqual(float(row[pct + "_total_difference_bn_USD_2024"]),
                                       float(record["Minus_B1_" + pct]), 7)
        # 3. We verify the rounded results reported in the study abstract.
        expansion = [float(r["Total"]) for k, r in chart.items() if k != "A"]
        self.assertEqual((round(min(expansion)), round(max(expansion))), (389, 480))
        self.assertEqual([int(paired[k]["Lower_total_count"]) for k in ("B3(1)", "B3(2)")], [1000, 998])
        self.assertEqual(round(statistics.median(float(r["SD_reduction_pct"]) for r in paired.values())), 58)

    def test_weather_years(self):
        # 4. We check the calendar length of every sampled year in Table G7.
        weather = rows(TABLES, "Table G7 - *.csv")
        self.assertEqual(sorted(int(r["Simulation"]) for r in weather), list(range(1, 1001)))
        for row in weather:
            for year in range(2025, 2051):
                sample = int(row[str(year)])
                self.assertTrue(2000 <= sample <= 2023)
                self.assertEqual(calendar.isleap(year), calendar.isleap(sample))


if __name__ == "__main__":
    unittest.main()
