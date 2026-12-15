"""Inference suited to few treated counties: a wild cluster bootstrap and synthetic controls.

Only 14 of 83 counties are ever flagged as Renaissance Zone counties, and
conventional clustered standard errors can be too small when so few clusters are
treated. This script adds two checks on the zone results in the README.

1. Wild cluster restricted bootstrap (WCR; Cameron, Gelbach and Miller 2008;
   MacKinnon and Webb 2017) for models 1 and 2. The null of no zone effect is
   imposed, residuals are flipped by county with Webb's six-point weights, and
   the observed t-statistic is compared with 9,999 bootstrap t-statistics.
2. Synthetic control (Abadie, Diamond and Hainmueller 2010) for each treated
   county, built from never-flagged counties to match its pre-zone path.
   Placebo runs on never-flagged counties show how large gaps are when there
   is no zone at all. They are a yardstick, not a formal test: zone placement
   was not random, so the counties are not exchangeable.

Run from this folder:
    python -m pip install pandas numpy scipy matplotlib
    python few_treated_inference.py

Writes wild_bootstrap_results.csv, synthetic_control_results.csv,
synthetic_control_counties.csv and synthetic_control.png.
"""
from pathlib import Path

import numpy as np
import pandas as pd
from scipy.optimize import minimize

HERE = Path(__file__).resolve().parent
CONTROLS = ["medianage", "percent_black", "percent_male"]
OUTCOMES = {"emprat": "Employment ratio", "logrpci": "Log real income per person"}
REPS = 9_999
SEED = 1997
EVENT_TIMES = range(-5, 6)
WEBB = np.array([-np.sqrt(1.5), -1.0, -np.sqrt(0.5), np.sqrt(0.5), 1.0, np.sqrt(1.5)])
# Same timing as event_study.py: first flag, with the four 1996 flags moved to
# 1997, the zones' effective year.
EARLY_CODING = {"Genesee", "Gratiot", "Houghton", "Ingham"}


def load():
    data = pd.read_stata(HERE / "HolmquistData.dta")
    data = data.dropna(subset=["county", "year"])
    data["county"] = data["county"].astype(str)
    data["year"] = data["year"].astype(int)
    return data


def cohorts(data):
    first = data.loc[data.renaissancezonegeneral == 1].groupby("county").year.min()
    if set(first[first == 1996].index) != EARLY_CODING or first.min() < 1996:
        raise ValueError("Unexpected pre-1997 treatment flags")
    return first.clip(lower=1997).astype(int).to_dict()


# ---------------------------------------------------------------------------
# Wild cluster restricted bootstrap
# ---------------------------------------------------------------------------
def wild_cluster_bootstrap(data, outcome, reps=REPS, seed=SEED):
    """WCR bootstrap p-value for the zone coefficient in the county and year FE model."""
    sample = data[[outcome, "renaissancezonegeneral", "county", "year"] + CONTROLS].dropna()
    y = sample[outcome].to_numpy(float)
    x = sample["renaissancezonegeneral"].to_numpy(float)
    # Nuisance regressors: controls, county and year indicators.
    z = np.column_stack([
        sample[CONTROLS].to_numpy(float),
        pd.get_dummies(sample.county, dtype=float).to_numpy(),
        pd.get_dummies(sample.year, drop_first=True, dtype=float).to_numpy(),
    ])
    q, _ = np.linalg.qr(z)
    annihilate = lambda v: v - q @ (q.T @ v)
    x_t, y_t = annihilate(x), annihilate(y)
    clusters = pd.factorize(sample.county)[0]
    g, n = clusters.max() + 1, len(y)
    # Small-sample factor as in xtreg, fe: county effects are nested in the
    # clusters, so they are not counted in k. It rescales the observed and
    # bootstrap t-statistics alike and so does not change the p-value.
    k = np.linalg.matrix_rank(z) + 1 - g + 1
    scale = g / (g - 1) * (n - 1) / (n - k)
    xx = x_t @ x_t

    def t_stat(y_tilde):
        beta = (x_t @ y_tilde) / xx
        score = np.bincount(clusters, weights=x_t * (y_tilde - beta * x_t), minlength=g)
        return beta, beta / np.sqrt(scale * (score @ score) / xx**2)

    beta, t_obs = t_stat(y_t)
    # Under the null, y = (fitted from nuisance terms) + restricted residuals, and
    # the fitted part drops out after partialling, so only residuals are resampled.
    restricted_residuals = y_t
    rng = np.random.default_rng(seed)
    t_boot = np.empty(reps)
    for r in range(reps):
        flips = WEBB[rng.integers(0, 6, size=g)][clusters]
        t_boot[r] = t_stat(annihilate(flips * restricted_residuals))[1]
    p_value = (np.sum(np.abs(t_boot) >= abs(t_obs)) + 1) / (reps + 1)
    treated_clusters = sample.loc[sample.renaissancezonegeneral == 1, "county"].nunique()
    return {
        "outcome": OUTCOMES[outcome],
        "zone_estimate": round(beta, 5),
        "clustered_t": round(t_obs, 3),
        "wild_bootstrap_p": round(p_value, 4),
        "bootstrap_reps": reps,
        "weights": "Webb six-point",
        "n": n,
        "counties": g,
        "treated_counties": treated_clusters,
    }


# ---------------------------------------------------------------------------
# Synthetic control
# ---------------------------------------------------------------------------
def synthetic_weights(target, donors):
    """Non-negative donor weights summing to one that best match the target's pre-period."""
    j = donors.shape[1]
    objective = lambda w: np.sum((target - donors @ w) ** 2)
    gradient = lambda w: -2 * donors.T @ (target - donors @ w)
    result = minimize(
        objective, np.full(j, 1 / j), jac=gradient, method="SLSQP",
        bounds=[(0, 1)] * j, constraints=[{"type": "eq", "fun": lambda w: w.sum() - 1}],
        options={"maxiter": 1000, "ftol": 1e-12},
    )
    if not result.success:
        raise RuntimeError(result.message)
    return result.x


def synthetic_gap(wide, unit, start, donors):
    years = wide.columns.to_numpy()
    pre = years < start
    weights = synthetic_weights(wide.loc[unit, pre].to_numpy(), wide.loc[donors, pre].to_numpy().T)
    synthetic = weights @ wide.loc[donors].to_numpy()
    gap = pd.Series(wide.loc[unit].to_numpy() - synthetic, index=years)
    pre_rmspe = np.sqrt(np.mean(gap[pre] ** 2))
    # Mean gap over the first six years (event times 0-5), the window charted.
    post = (years >= start) & (years <= start + 5)
    mean_gap_0_5 = gap[post].mean()
    top = pd.Series(weights, index=donors).sort_values(ascending=False)
    top = top[top > 0.05]
    return gap, pre_rmspe, mean_gap_0_5, "; ".join(f"{c} {w:.2f}" for c, w in top.items())


def synthetic_controls(data, timing, outcome):
    wide = data.pivot(index="county", columns="year", values=outcome)
    wide = wide.dropna()  # synthetic control needs every year for every county
    treated = [c for c in timing if c in wide.index]
    donors = [c for c in wide.index if c not in timing]

    county_rows, gaps = [], {}
    for county in treated:
        gap, pre, post, top = synthetic_gap(wide, county, timing[county], donors)
        gaps[county] = gap.rename(lambda year, s=timing[county]: year - s)
        county_rows.append({"outcome": OUTCOMES[outcome], "county": county, "role": "treated",
                            "start_year": timing[county], "pre_rmspe": pre,
                            "mean_gap_years_0_5": post, "main_donors": top})
    placebo_gaps = {}
    for county in donors:
        others = [c for c in donors if c != county]
        gap, pre, post, top = synthetic_gap(wide, county, 1997, others)
        placebo_gaps[county] = gap.rename(lambda year: year - 1997)
        county_rows.append({"outcome": OUTCOMES[outcome], "county": county, "role": "placebo",
                            "start_year": 1997, "pre_rmspe": pre,
                            "mean_gap_years_0_5": post, "main_donors": top})
    counties = pd.DataFrame(county_rows)

    treated_gaps = pd.DataFrame(gaps).loc[list(EVENT_TIMES)]
    placebo = pd.DataFrame(placebo_gaps).loc[list(EVENT_TIMES)]
    # Yardstick for the treated average: averages of same-sized random sets of
    # placebo counties.
    rng = np.random.default_rng(SEED)
    draws = np.array([
        placebo.iloc[:, rng.choice(placebo.shape[1], size=len(treated), replace=False)].mean(axis=1)
        for _ in range(5_000)
    ])
    results = pd.DataFrame({
        "outcome": OUTCOMES[outcome],
        "event_time": list(EVENT_TIMES),
        "treated_counties": len(treated),
        "mean_gap_treated": treated_gaps.mean(axis=1).to_numpy(),
        "placebo_mean_p05": np.percentile(draws, 5, axis=0),
        "placebo_mean_p95": np.percentile(draws, 95, axis=0),
        "placebo_counties": placebo.shape[1],
    })
    return results, counties, treated_gaps, draws


def plot(curves, path):
    import matplotlib

    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    fig, axes = plt.subplots(1, 2, figsize=(10, 3.8))
    for ax, (label, frame) in zip(axes, curves.items()):
        ax.fill_between(frame.event_time, frame.placebo_mean_p05, frame.placebo_mean_p95,
                        color="#c9d6e3", label="90% range, placebo averages")
        ax.plot(frame.event_time, frame.mean_gap_treated, color="#1f4e79", marker="o",
                label="Zone counties, average gap")
        ax.axhline(0, color="#555555", linewidth=0.8)
        ax.axvline(-0.5, color="#999999", linewidth=0.8, linestyle="--")
        ax.set_title(label, fontsize=11)
        ax.set_xlabel("Years since zone start")
        ax.set_ylabel("Actual minus synthetic")
    axes[0].legend(fontsize=8, loc="lower left")
    fig.suptitle("Synthetic control gaps: Renaissance Zone counties against placebo counties",
                 fontsize=11)
    fig.tight_layout()
    fig.savefig(path, dpi=150)


def main():
    data = load()
    timing = cohorts(data)

    bootstrap = pd.DataFrame([wild_cluster_bootstrap(data, outcome) for outcome in OUTCOMES])
    bootstrap.to_csv(HERE / "wild_bootstrap_results.csv", index=False)
    print(bootstrap.to_string(index=False))

    results, counties, curves = [], [], {}
    for outcome, label in OUTCOMES.items():
        result, county_table, _, _ = synthetic_controls(data, timing, outcome)
        results.append(result)
        counties.append(county_table)
        curves[label] = result
    results = pd.concat(results).round(5)
    counties = pd.concat(counties).round(5)
    results.to_csv(HERE / "synthetic_control_results.csv", index=False)
    counties.to_csv(HERE / "synthetic_control_counties.csv", index=False)
    plot(curves, HERE / "synthetic_control.png")
    print(results.to_string(index=False))
    print(counties.loc[counties.role == "treated"].to_string(index=False))


if __name__ == "__main__":
    main()
