import unittest
from pathlib import Path

from event_study import earlier_timing_scenario, estimate, read_panel, sensitivity, treatment_cohorts


class EventStudyTest(unittest.TestCase):
    def test_cohort_weighting_and_never_treated_controls(self):
        panel = {}
        cohorts = {"a": 1997, "b": 1997, "c": 2001}
        for county, changes in {
            "a": {1996: 0, 1997: 2},
            "b": {1996: 0, 1997: 4},
            "c": {1996: 100, 1997: 1000, 2000: 0, 2001: 10},
            "x": {1996: 0, 1997: 1, 2000: 0, 2001: 3},
            "y": {1996: 0, 1997: 3, 2000: 0, 2001: 1},
        }.items():
            for year, value in changes.items():
                panel[county, year] = {"emprat": value}
        result = estimate(panel, cohorts, "emprat", [-1, 0])
        self.assertEqual(result[0]["estimate"], 0)
        self.assertAlmostEqual(result[1]["estimate"], (2 * 1 + 8) / 3)
        self.assertEqual(result[1]["treated_counties"], 3)
        self.assertEqual(result[1]["control_counties_min"], 2)

    def test_missing_pairs_change_cohort_weights(self):
        panel = {
            (county, year): {"emprat": value}
            for county, year, value in [
                ("a", 1996, 0), ("a", 1997, 2),
                ("b", 1996, 0), ("b", 1997, 1.7015e38),
                ("c", 2000, 0), ("c", 2001, 10),
                ("x", 1996, 0), ("x", 1997, 1),
                ("x", 2000, 0), ("x", 2001, 2),
            ]
        }
        result = estimate(panel, {"a": 1997, "b": 1997, "c": 2001}, "emprat", [0])[0]
        self.assertEqual(result["estimate"], 4.5)
        self.assertEqual(result["treated_counties"], 2)

    def test_archived_panel_cohorts_and_pairs(self):
        panel = read_panel(Path(__file__).with_name("HolmquistData.dta"))
        cohorts = treatment_cohorts(panel)
        self.assertEqual(len(cohorts), 14)
        self.assertEqual([list(cohorts.values()).count(y) for y in (1997, 1998, 2001)], [12, 1, 1])
        for outcome in ("emprat", "logrpci"):
            for row in estimate(panel, cohorts, outcome):
                self.assertEqual(row["treated_counties"], 14)
                self.assertEqual(row["control_counties_min"], 69)

    def test_timing_and_leave_one_out_sensitivity(self):
        panel = read_panel(Path(__file__).with_name("HolmquistData.dta"))
        cohorts = treatment_cohorts(panel)
        alternative = earlier_timing_scenario(cohorts)
        self.assertEqual(set(alternative.values()), {1997})
        results = sensitivity(panel, cohorts, "emprat")
        controls = {county for county, _ in panel} - cohorts.keys()
        def change(county):
            return panel[county, 2002]["emprat"] - panel[county, 1996]["emprat"]
        manual = (sum(change(c) for c in cohorts) / len(cohorts)
                  - sum(change(c) for c in controls) / len(controls))
        year_five = next(row for row in results if row["event_time"] == 5)
        self.assertAlmostEqual(year_five["all_1997_assumption"], manual)
        excluded_estimates = []
        for excluded in cohorts:
            subset = {key: value for key, value in panel.items() if key[0] != excluded}
            remaining = {c: year for c, year in cohorts.items() if c != excluded}
            excluded_estimates.append(estimate(subset, remaining, "emprat", [5])[0]["estimate"])
        self.assertEqual(year_five["leave_one_out_min"], min(excluded_estimates))
        self.assertEqual(year_five["leave_one_out_max"], max(excluded_estimates))
        for result, base, other in zip(results, estimate(panel, cohorts, "emprat"),
                                       estimate(panel, alternative, "emprat")):
            self.assertEqual(result["archived_flag_timing"], base["estimate"])
            self.assertEqual(result["all_1997_assumption"], other["estimate"])
            for bound, name in (("leave_one_out_min", "min_excluded_county"),
                                ("leave_one_out_max", "max_excluded_county")):
                excluded = result[name]
                remaining_panel = {key: value for key, value in panel.items() if key[0] != excluded}
                remaining_cohorts = {c: year for c, year in cohorts.items() if c != excluded}
                check = estimate(remaining_panel, remaining_cohorts, "emprat",
                                 [result["event_time"]])[0]
                self.assertEqual(check["treated_counties"], 13)
                self.assertEqual(check["control_counties_min"], 69)
                self.assertEqual(check["estimate"], result[bound])


if __name__ == "__main__":
    unittest.main()
