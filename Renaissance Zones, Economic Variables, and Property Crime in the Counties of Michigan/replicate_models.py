"""Reproduce the thesis regressions from HolmquistData.dta in Python.

County fixed-effects panel regressions (83 Michigan counties, 1985-2010) with
year indicators and county-clustered standard errors, matching the Stata
command `xtreg ..., fe cluster(county2)`.

Run from this folder:
    python -m pip install pandas linearmodels
    python replicate_models.py

Writes model_results.csv and prints each model.
"""
import warnings
from pathlib import Path

import pandas as pd
from linearmodels.panel import PanelOLS

warnings.filterwarnings("ignore", category=FutureWarning)
HERE = Path(__file__).resolve().parent
CONTROLS = ["medianage", "percent_black", "percent_male"]

# name: (outcome, regressors, year effects?, clustered SEs?)
MODELS = {
    "1. Employment ratio": ("emprat", ["renaissancezonegeneral"] + CONTROLS, True, True),
    "2. Log real per-capita income": ("logrpci", ["renaissancezonegeneral"] + CONTROLS, True, True),
    "3. Property crime per 100": ("propcrimeper100", ["rpci_10k", "emprat"] + CONTROLS, True, True),
    "4. Property crime, young/low-income counties": (
        "propcrimeper100",
        ["rpci_10k", "emprat"] + CONTROLS + ["below_medage", "below_rpci", "belowmedageandrpci"],
        True, True,
    ),
    "3a. Property crime, 2017 slide version (no year effects, unclustered)": (
        "propcrimeper100", ["rpci_10k", "emprat"] + CONTROLS, False, False,
    ),
}


def main():
    data = pd.read_stata(HERE / "HolmquistData.dta").set_index(["county2", "year"])
    data["rpci_10k"] = data["realpercapitaincome"] / 10_000
    years = pd.get_dummies(data.index.get_level_values("year"), prefix="year",
                           drop_first=True, dtype=float)
    years.index = data.index

    rows = []
    for name, (outcome, regressors, year_effects, clustered) in MODELS.items():
        parts = [data[outcome], data[regressors]] + ([years] if year_effects else [])
        sample = pd.concat(parts, axis=1).dropna()
        model = PanelOLS(sample[outcome], sample.drop(columns=outcome), entity_effects=True)
        fit = (model.fit(cov_type="clustered", cluster_entity=True, debiased=True)
               if clustered else model.fit(debiased=True))
        print(f"\n{name}  (N = {fit.nobs:,}, within R-squared = {fit.rsquared_within:.2f})")
        for term in regressors:
            print(f"  {term:24s} {fit.params[term]: .4f}  (SE {fit.std_errors[term]:.4f})  p = {fit.pvalues[term]:.3f}")
            rows.append({
                "model": name, "term": term, "estimate": round(fit.params[term], 5),
                "std_error": round(fit.std_errors[term], 5), "p_value": round(fit.pvalues[term], 4),
                "n": fit.nobs, "within_r2": round(fit.rsquared_within, 3),
                "year_effects": year_effects, "clustered_se": clustered,
            })
    pd.DataFrame(rows).to_csv(HERE / "model_results.csv", index=False)


if __name__ == "__main__":
    main()
