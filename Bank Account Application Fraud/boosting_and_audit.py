"""Gradient boosting, SHAP, benchmark recall, fairness, calibration and cost ratios.

Adds a LightGBM model to the three R models in baseline_models.R and audits
all four on the held-out month 7:

* recall at 5% false-positive rate, the BAF benchmark metric
* false-positive rates by age group (predictive equality)
* calibration of the raw scores
* how the cost-minimizing threshold moves as the cost ratio changes

The data preparation, chronological split and cost-threshold rule match
baseline_models.R. The R models' scores are read from
outputs/r_model_scores.csv when the R script has been run, and otherwise
from the committed copy in results/.

Usage, from this folder:
    python boosting_and_audit.py
"""

from __future__ import annotations

import json
from pathlib import Path

import lightgbm as lgb
import matplotlib
import matplotlib.ticker

matplotlib.use("Agg")
import matplotlib.pyplot as plt  # noqa: E402
import numpy as np  # noqa: E402
import pandas as pd  # noqa: E402
import shap  # noqa: E402
from matplotlib.colors import LinearSegmentedColormap  # noqa: E402
from sklearn.metrics import brier_score_loss, roc_auc_score, roc_curve  # noqa: E402

HERE = Path(__file__).resolve().parent
DATA_FILE = HERE / "data with eliminated variables for working with.xlsx"
SHEET = "Base potamus experiment"
OUT = HERE / "outputs"

SEED = 123
SOURCE_PREVALENCE = 0.011029  # BAF Base fraud rate
MISSED_FRAUD_COST = 10
FALSE_ALARM_COST = 1
TARGET_FPR = 0.05
COST_RATIOS = [5, 10, 25, 50, 100, 250, 500]
N_BOOT = 1000

CATEGORICAL = [
    "payment_type", "employment_status", "housing_status",
    "foreign_request", "source",
]

# Fixed model order and colors (validated categorical palette, slots 1-4).
MODELS = ["LightGBM", "Random forest", "Decision tree", "KNN"]
SCORE_COLUMN = {
    "LightGBM": "lightgbm",
    "Random forest": "random_forest",
    "Decision tree": "decision_tree",
    "KNN": "knn",
}
COLORS = {
    "LightGBM": "#257de0",
    "Random forest": "#f47230",
    "Decision tree": "#00b894",
    "KNN": "#f2a600",
}
TEXT = "#191919"
TEXT_2 = "#666666"
GRID = "#e6e6e6"

plt.rcParams.update({
    "font.size": 10,
    "text.color": TEXT,
    "axes.labelcolor": TEXT_2,
    "axes.edgecolor": GRID,
    "axes.titlesize": 11,
    "axes.titleweight": "bold",
    "axes.titlelocation": "left",
    "axes.spines.top": False,
    "axes.spines.right": False,
    "axes.grid": True,
    "grid.color": GRID,
    "grid.linewidth": 0.8,
    "xtick.color": TEXT_2,
    "ytick.color": TEXT_2,
    "legend.frameon": False,
    "lines.linewidth": 2,
    "savefig.dpi": 180,
    "savefig.bbox": "tight",
    "figure.facecolor": "white",
})


# ---------------------------------------------------------------- data ---

def load_splits() -> tuple[pd.DataFrame, pd.DataFrame, pd.DataFrame, list[str]]:
    data = pd.read_excel(DATA_FILE, sheet_name=SHEET)
    data.insert(0, "row_id", np.arange(1, len(data) + 1))  # R row names
    assert set(data["month"]) <= set(range(8))
    data["fraud"] = data.pop("fraud_bool").astype(int)
    data.loc[data["session_length_in_minutes"] < 0, "session_length_in_minutes"] = np.nan

    train = data[data["month"] <= 5].copy()
    val = data[data["month"] == 6].copy()
    test = data[data["month"] == 7].copy()

    median_session = train["session_length_in_minutes"].median()
    features = [c for c in data.columns if c not in ("row_id", "fraud", "month")]
    for frame in (train, val, test):
        frame["session_length_in_minutes"] = frame["session_length_in_minutes"].fillna(median_session)
    for column in CATEGORICAL:
        levels = sorted(train[column].astype(str).unique())
        for frame in (train, val, test):
            frame[column] = pd.Categorical(frame[column].astype(str), categories=levels)
            assert not frame[column].isna().any(), f"unseen level in {column}"
    return train, val, test, features


# ------------------------------------------------------------- metrics ---

def adjust_prevalence(p: np.ndarray, sample_rate: float, target_rate: float = SOURCE_PREVALENCE) -> np.ndarray:
    """Prior-shift adjustment from the rebalanced sample to the real-world rate."""
    ratio = (target_rate / (1 - target_rate)) / (sample_rate / (1 - sample_rate))
    return p * ratio / (1 - p + p * ratio)


def share_at_or_above(scores: np.ndarray, thresholds: np.ndarray) -> np.ndarray:
    ordered = np.sort(scores)
    return 1 - np.searchsorted(ordered, thresholds, side="left") / len(ordered)


def choose_cost_threshold(y: np.ndarray, p: np.ndarray, ratio: float) -> float:
    """Same rule as baseline_models.R: minimize expected cost at the real-world rate.

    `ratio` is the cost of a missed fraud in units of one false alarm. Ties go
    to the highest threshold, as in R's which.min over descending thresholds.
    """
    thresholds = np.unique(np.concatenate([[np.inf, 0.0, 1.0], p]))[::-1]
    fnr = 1 - share_at_or_above(p[y == 1], thresholds)
    fpr = share_at_or_above(p[y == 0], thresholds)
    cost = ratio * SOURCE_PREVALENCE * fnr + (1 - SOURCE_PREVALENCE) * fpr
    return float(thresholds[np.argmin(cost)])


def threshold_at_fpr(y: np.ndarray, p: np.ndarray, target: float = TARGET_FPR) -> float:
    """Lowest threshold whose false-positive rate does not exceed the target."""
    negatives = np.sort(p[y == 0])[::-1]
    k = int(np.floor(target * len(negatives)))
    # Alert on scores strictly above the (k+1)th highest negative.
    return float(np.nextafter(negatives[k], np.inf))


def recall_at_fpr(y: np.ndarray, p: np.ndarray, target: float = TARGET_FPR) -> float:
    """TPR at a fixed FPR, read off the ROC curve (the BAF benchmark metric)."""
    fpr, tpr, _ = roc_curve(y, p)
    return float(np.interp(target, fpr, tpr))


def pr_auc_at_prevalence(y: np.ndarray, p: np.ndarray, target: float = SOURCE_PREVALENCE) -> float:
    thresholds = np.unique(p)[::-1]
    recall = share_at_or_above(p[y == 1], thresholds)
    fpr = share_at_or_above(p[y == 0], thresholds)
    precision = recall * target / (recall * target + fpr * (1 - target))
    return float(np.sum(np.diff(np.concatenate([[0.0], recall])) * precision))


def operating_point(y: np.ndarray, p: np.ndarray, threshold: float) -> dict:
    alert = p >= threshold
    tpr = alert[y == 1].mean()
    fpr = alert[y == 0].mean()
    tp_w, fp_w = tpr * SOURCE_PREVALENCE, fpr * (1 - SOURCE_PREVALENCE)
    return {
        "recall": tpr,
        "fpr": fpr,
        "precision_at_1_1pct": tp_w / (tp_w + fp_w) if tp_w + fp_w else np.nan,
        "flags_per_1000": 1000 * (tp_w + fp_w),
        "tp": int((alert & (y == 1)).sum()),
        "fp": int((alert & (y == 0)).sum()),
        "fn": int((~alert & (y == 1)).sum()),
        "tn": int((~alert & (y == 0)).sum()),
    }


def stratified_bootstrap(y: np.ndarray, rng: np.random.Generator, n: int = N_BOOT):
    pos, neg = np.flatnonzero(y == 1), np.flatnonzero(y == 0)
    for _ in range(n):
        yield np.concatenate([rng.choice(pos, len(pos)), rng.choice(neg, len(neg))])


# ------------------------------------------------------------ LightGBM ---

def fit_lightgbm(train, val, features, params_grid):
    base = {
        "objective": "binary",
        "learning_rate": 0.03,
        "feature_fraction": 0.8,
        "bagging_fraction": 0.8,
        "bagging_freq": 1,
        "lambda_l2": 1.0,
        "seed": SEED,
        "deterministic": True,
        "force_row_wise": True,
        "num_threads": 2,
        "verbosity": -1,
    }
    dtrain = lgb.Dataset(train[features], train["fraud"], categorical_feature=[c for c in CATEGORICAL if c in features], free_raw_data=False)
    dval = lgb.Dataset(val[features], val["fraud"], reference=dtrain)
    results = []
    best = None
    for grid_params in params_grid:
        # Early stopping on validation ROC AUC, the same criterion used to
        # tune the R models.
        booster = lgb.train(
            {**base, **grid_params, "metric": "auc"}, dtrain,
            num_boost_round=3000, valid_sets=[dval],
            callbacks=[lgb.early_stopping(200, verbose=False)],
        )
        auc = roc_auc_score(val["fraud"], booster.predict(val[features], num_iteration=booster.best_iteration))
        results.append({**grid_params, "best_iteration": booster.best_iteration, "validation_roc_auc": round(auc, 6)})
        if best is None or auc > best[0]:
            best = (auc, booster, grid_params)
    return best[1], best[2], pd.DataFrame(results)


# ---------------------------------------------------------------- main ---

def main() -> None:
    OUT.mkdir(exist_ok=True)
    rng = np.random.default_rng(SEED)
    train, val, test, features = load_splits()
    sample_rate = train["fraud"].mean()
    print(f"Train {len(train):,} rows ({sample_rate:.1%} fraud); "
          f"validation {len(val):,}; test {len(test):,}")

    grid = [
        {"num_leaves": leaves, "min_child_samples": child}
        for leaves in (7, 15, 31, 63)
        for child in (20, 100)
    ]
    booster, best_params, tuning = fit_lightgbm(train, val, features, grid)
    tuning.to_csv(OUT / "lightgbm_tuning.csv", index=False)
    print("LightGBM best:", best_params, "trees:", booster.best_iteration)

    # The same model refit without customer_age: does dropping the attribute
    # close the age gap, or do other features carry it?
    no_age_features = [f for f in features if f != "customer_age"]
    booster_no_age, _, _ = fit_lightgbm(train, val, no_age_features, [best_params])

    # ---- assemble scores for all models on validation and test --------
    r_scores_path = OUT / "r_model_scores.csv"
    if not r_scores_path.exists():
        r_scores_path = HERE / "results" / "r_model_scores.csv"
    r_scores = pd.read_csv(r_scores_path)
    frames = {}
    for name, frame in (("validation", val), ("test", test)):
        scores = r_scores[r_scores["split"] == name].set_index("row_id")
        frame = frame.set_index("row_id")
        assert scores.index.equals(frame.index) or set(scores.index) == set(frame.index)
        scores = scores.loc[frame.index]
        assert (scores["fraud"].values == frame["fraud"].values).all()
        scores["lightgbm"] = booster.predict(frame[features], num_iteration=booster.best_iteration)
        scores["lightgbm_no_age"] = booster_no_age.predict(frame[no_age_features], num_iteration=booster_no_age.best_iteration)
        frames[name] = scores
    val_s, test_s = frames["validation"], frames["test"]
    y_val, y_test = val_s["fraud"].to_numpy(), test_s["fraud"].to_numpy()
    test_s.reset_index().to_csv(OUT / "model_scores_test.csv", index=False, float_format="%.6f")

    adj = {
        split: {m: adjust_prevalence(s[col].to_numpy(), sample_rate) for m, col in {**SCORE_COLUMN, "LightGBM (no age)": "lightgbm_no_age"}.items()}
        for split, s in (("validation", val_s), ("test", test_s))
    }

    # ---- test-month summary: R columns plus benchmark recall ----------
    rows = []
    boot_idx = list(stratified_bootstrap(y_test, rng))
    boot_recall = {}
    for model in MODELS + ["LightGBM (no age)"]:
        pv, pt = adj["validation"][model], adj["test"][model]
        threshold = choose_cost_threshold(y_val, pv, MISSED_FRAUD_COST)
        op = operating_point(y_test, pt, threshold)
        frozen_t = threshold_at_fpr(y_val, pv)
        frozen = operating_point(y_test, pt, frozen_t)
        recalls = np.array([recall_at_fpr(y_test[i], pt[i]) for i in boot_idx])
        boot_recall[model] = recalls
        label = {
            "LightGBM": f"LightGBM ({booster.best_iteration} trees, {best_params['num_leaves']} leaves)",
            "Random forest": "Random forest (600 trees)",
            "KNN": "KNN (k = 51)",
        }.get(model, model)
        rows.append({
            "Model": label,
            "Threshold": threshold,
            "ROC_AUC": roc_auc_score(y_test, pt),
            "PR_AUC_at_1_1pct": pr_auc_at_prevalence(y_test, pt),
            "Recall_at_5pct_FPR": recall_at_fpr(y_test, pt),
            "Recall_at_5pct_FPR_ci_low": np.quantile(recalls, 0.025),
            "Recall_at_5pct_FPR_ci_high": np.quantile(recalls, 0.975),
            "Recall_5pct_FPR_threshold_from_validation": frozen["recall"],
            "FPR_5pct_FPR_threshold_from_validation": frozen["fpr"],
            "Accuracy_test_sample": ((pt >= threshold) == y_test).mean(),
            "Precision_test_sample": op["tp"] / (op["tp"] + op["fp"]) if op["tp"] + op["fp"] else np.nan,
            "Precision_at_1_1pct": op["precision_at_1_1pct"],
            "Recall": op["recall"],
            "Specificity": 1 - op["fpr"],
            "Flags_per_1000_at_1_1pct": op["flags_per_1000"],
            "TP": op["tp"], "FP": op["fp"], "FN": op["fn"], "TN": op["tn"],
        })
    summary = pd.DataFrame(rows).round(6)
    summary["source_prevalence"] = SOURCE_PREVALENCE
    summary["missed_fraud_cost"] = MISSED_FRAUD_COST
    summary["false_alarm_cost"] = FALSE_ALARM_COST
    summary.to_csv(OUT / "test_results.csv", index=False)
    print(summary[["Model", "ROC_AUC", "PR_AUC_at_1_1pct", "Recall_at_5pct_FPR", "Recall", "Precision_at_1_1pct", "TP", "FP"]].to_string(index=False))

    diff = boot_recall["LightGBM"] - boot_recall["Random forest"]
    comparison = {
        "lightgbm_minus_rf_recall_at_5pct_fpr": round(float(recall_at_fpr(y_test, adj["test"]["LightGBM"]) - recall_at_fpr(y_test, adj["test"]["Random forest"])), 6),
        "ci_low": round(float(np.quantile(diff, 0.025)), 6),
        "ci_high": round(float(np.quantile(diff, 0.975)), 6),
        "bootstrap_resamples": N_BOOT,
        "lightgbm_params": {**best_params, "trees": booster.best_iteration, "learning_rate": 0.03},
    }
    (OUT / "lightgbm_vs_rf.json").write_text(json.dumps(comparison, indent=2))
    print("LightGBM - RF recall at 5% FPR:", comparison)

    # ---- SHAP -----------------------------------------------------------
    explainer = shap.TreeExplainer(booster)
    shap_values = explainer.shap_values(test.set_index("row_id").loc[test_s.index, features])
    if isinstance(shap_values, list):
        shap_values = shap_values[1]
    shap_importance = (
        pd.DataFrame({"feature": features, "mean_abs_shap": np.abs(shap_values).mean(axis=0)})
        .sort_values("mean_abs_shap", ascending=False)
        .round(6)
    )
    shap_importance.to_csv(OUT / "lightgbm_shap_importance.csv", index=False)
    display = test.set_index("row_id").loc[test_s.index, features].copy()
    for column in CATEGORICAL:
        # Unordered categories have no high or low: plot them in gray.
        display[column] = np.nan
    blues = LinearSegmentedColormap.from_list("blues", ["#b6d5f8", "#519ced", "#1757ac", "#0e3d7e"])
    plt.figure()
    shap.summary_plot(shap_values, display, max_display=12, show=False, cmap=blues, plot_size=(8, 5.5))
    fig = plt.gcf()
    fig.axes[0].set_title("LightGBM: what drives each test-month score", loc="left")
    fig.axes[0].set_xlabel("SHAP value (effect on log-odds of fraud)")
    fig.savefig(OUT / "lightgbm_shap_summary.png")
    plt.close("all")

    # ---- fairness: false-positive rate by age -------------------------
    age = test_s["customer_age"].to_numpy()
    # Ages are 10-year bins; 60 and over is merged because the 70s, 80s
    # and 90s hold few honest applicants in one month.
    band = np.where(age >= 60, "60+", age.astype(str))
    bands = ["10", "20", "30", "40", "50", "60+"]
    fair_rows = []
    ratio_rows = []
    for model in MODELS + ["LightGBM (no age)"]:
        pv, pt = adj["validation"][model], adj["test"][model]
        points = {
            "cost threshold (10:1)": choose_cost_threshold(y_val, pv, MISSED_FRAUD_COST),
            "5% FPR threshold (test month)": threshold_at_fpr(y_test, pt),
        }
        for point, t in points.items():
            alert = pt >= t
            for b in bands:
                neg = (band == b) & (y_test == 0)
                pos = (band == b) & (y_test == 1)
                fair_rows.append({
                    "Model": model, "Operating_point": point, "Age_band": b,
                    "Non_fraud": int(neg.sum()), "Fraud": int(pos.sum()),
                    "FPR": alert[neg].mean(), "Recall": alert[pos].mean() if pos.any() else np.nan,
                })
            for cut_name, older in (("over 50 (60+) vs 50 and under", age > 50), ("50+ vs under 50", age >= 50)):
                fpr_old = alert[older & (y_test == 0)].mean()
                fpr_young = alert[~older & (y_test == 0)].mean()
                boot = []
                for i in boot_idx:
                    a, o, yy = alert[i], older[i], y_test[i]
                    f1, f0 = a[o & (yy == 0)].mean(), a[~o & (yy == 0)].mean()
                    boot.append(min(f1, f0) / max(f1, f0) if max(f1, f0) > 0 else np.nan)
                ratio_rows.append({
                    "Model": model, "Operating_point": point, "Groups": cut_name,
                    "FPR_older": fpr_old, "FPR_younger": fpr_young,
                    "FPR_ratio_min_over_max": min(fpr_old, fpr_young) / max(fpr_old, fpr_young),
                    "ci_low": np.nanquantile(boot, 0.025), "ci_high": np.nanquantile(boot, 0.975),
                })
    fairness = pd.DataFrame(fair_rows).round(6)
    fairness.to_csv(OUT / "fairness_fpr_by_age.csv", index=False)
    ratios = pd.DataFrame(ratio_rows).round(6)
    ratios.to_csv(OUT / "fairness_fpr_ratio.csv", index=False)
    print(ratios.to_string(index=False))

    fig, ax = plt.subplots(figsize=(8, 4.5))
    point = "5% FPR threshold (test month)"
    for model in MODELS:
        sub = fairness[(fairness["Model"] == model) & (fairness["Operating_point"] == point)]
        ax.plot(sub["Age_band"], 100 * sub["FPR"], marker="o", markersize=6, color=COLORS[model], label=model,
                markeredgewidth=0)
    ax.axhline(5, color=TEXT_2, linewidth=1, linestyle=(0, (4, 3)))
    ax.text(len(bands) - 1, 5.4, "overall 5%", color=TEXT_2, ha="right", va="bottom", fontsize=9)
    counts = fairness[(fairness["Model"] == MODELS[0]) & (fairness["Operating_point"] == point)]["Non_fraud"].tolist()
    names = ["Under 20" if b == "10" else b if b == "60+" else f"{b}s" for b in bands]
    ax.set_xticks(range(len(bands)), [f"{n}\n{c:,} honest" for n, c in zip(names, counts)])
    ax.set_xlabel("Applicant age")
    ax.set_ylabel("False-positive rate (%)")
    ax.set_ylim(bottom=0)
    ax.set_title("Honest applicants flagged, by age, with each model set to a 5% overall false-positive rate")
    ax.legend(loc="upper left")
    fig.savefig(OUT / "fpr_by_age.png")
    plt.close(fig)

    # ---- calibration ----------------------------------------------------
    cal_rows = []
    fig, ax = plt.subplots(figsize=(6, 5.5))
    ax.plot([0, 1], [0, 1], color=TEXT_2, linewidth=1, linestyle=(0, (4, 3)))
    for model in MODELS:
        p = test_s[SCORE_COLUMN[model]].to_numpy()
        bins = pd.qcut(p, 10, duplicates="drop")
        table = pd.DataFrame({"p": p, "y": y_test, "bin": bins}).groupby("bin", observed=True).agg(
            mean_score=("p", "mean"), fraud_rate=("y", "mean"), n=("y", "size"))
        table.insert(0, "Model", model)
        cal_rows.append(table.reset_index(drop=True))
        brier = brier_score_loss(y_test, p)
        ax.plot(table["mean_score"], table["fraud_rate"], marker="o", markersize=6, color=COLORS[model],
                markeredgewidth=0, label=f"{model} (Brier {brier:.3f})")
    ax.axhline(y_test.mean(), color=GRID, linewidth=1)
    ax.text(0.98, y_test.mean() + 0.01, f"test-month fraud rate {y_test.mean():.1%}", color=TEXT_2,
            ha="right", va="bottom", fontsize=9)
    ax.text(0.98, 0.94, "perfect calibration", color=TEXT_2, ha="right", fontsize=9, rotation=0)
    ax.set_xlim(0, 1)
    ax.set_ylim(0, 1)
    ax.set_xlabel("Mean model score in bin (rebalanced-sample scale)")
    ax.set_ylabel("Observed fraud rate in bin")
    ax.set_title("Calibration on the test month (score deciles)")
    ax.legend(loc="upper left")
    fig.savefig(OUT / "calibration.png")
    plt.close(fig)
    calibration = pd.concat(cal_rows).round(6)
    calibration.to_csv(OUT / "calibration_by_decile.csv", index=False)

    # ---- thresholds under other cost ratios ----------------------------
    sweep = []
    for model in MODELS:
        pv, pt = adj["validation"][model], adj["test"][model]
        for ratio in COST_RATIOS:
            t = choose_cost_threshold(y_val, pv, ratio)
            op = operating_point(y_test, pt, t)
            sweep.append({
                "Model": model, "Cost_ratio": ratio, "Threshold": t,
                "Bayes_threshold_if_calibrated": FALSE_ALARM_COST / (FALSE_ALARM_COST + ratio * FALSE_ALARM_COST),
                "Recall": op["recall"], "FPR": op["fpr"],
                "Precision_at_1_1pct": op["precision_at_1_1pct"],
                "Flags_per_1000_at_1_1pct": op["flags_per_1000"],
            })
    sweep = pd.DataFrame(sweep).round(6)
    sweep.to_csv(OUT / "cost_ratio_sweep.csv", index=False)

    fig, axes = plt.subplots(1, 3, figsize=(13, 4.2))
    for model in MODELS:
        sub = sweep[sweep["Model"] == model]
        style = dict(marker="o", markersize=5, color=COLORS[model], markeredgewidth=0)
        axes[0].plot(sub["Cost_ratio"], sub["Threshold"], label=model, **style)
        axes[1].plot(sub["Cost_ratio"], 100 * sub["Recall"], **style)
        axes[2].plot(sub["Cost_ratio"], sub["Flags_per_1000_at_1_1pct"], **style)
    ref = sweep[sweep["Model"] == MODELS[0]]
    axes[0].plot(ref["Cost_ratio"], ref["Bayes_threshold_if_calibrated"], color=TEXT_2, linewidth=1,
                 linestyle=(0, (4, 3)), label="1 / (1 + ratio), if calibrated")
    axes[0].set_yscale("log")
    axes[0].yaxis.set_major_formatter(matplotlib.ticker.FuncFormatter(lambda v, _: f"{v:g}"))
    axes[0].yaxis.set_minor_formatter(matplotlib.ticker.NullFormatter())
    axes[0].set_title("Alert threshold")
    axes[0].set_ylabel("Threshold (real-world-rate probability)")
    axes[1].set_title("Fraud caught (test month)")
    axes[1].set_ylabel("Recall (%)")
    axes[1].set_ylim(0, 100)
    axes[2].set_title("Applications flagged")
    axes[2].set_ylabel("Flags per 1,000 at 1.1% fraud")
    axes[2].set_ylim(bottom=0)
    for ax in axes:
        ax.set_xscale("log")
        ax.set_xticks(COST_RATIOS, [f"{r}:1" for r in COST_RATIOS])
        ax.minorticks_off()
        ax.set_xlabel("Cost of a missed fraud : cost of a false alarm")
        ax.axvline(MISSED_FRAUD_COST, color=GRID, linewidth=1.5, zorder=0)
    axes[0].legend(loc="lower left", fontsize=8.5)
    fig.suptitle("How the cost-minimizing threshold moves with the cost ratio (chosen on validation, scored on month 7)",
                 x=0.01, ha="left", fontweight="bold", fontsize=11)
    fig.tight_layout()
    fig.savefig(OUT / "cost_ratio_thresholds.png")
    plt.close(fig)
    print(sweep.to_string(index=False))


if __name__ == "__main__":
    main()
