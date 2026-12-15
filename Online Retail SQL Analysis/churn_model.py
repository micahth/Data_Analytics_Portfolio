"""Predict which customers will not order in the next 90 days, and compare with the RFM rule.

Each snapshot date splits a customer's history in two: features come from orders
before the snapshot, and the label is whether the customer orders again in the 90
days after it. The model is trained on one snapshot and tested on a later one, so
it never sees the period it is scored on.

    python churn_model.py outputs/retail.duckdb --results results

Writes churn_model_metrics.csv, churn_model_importance.csv and
churn_model_by_rfm_segment.csv.
"""

import argparse
from pathlib import Path

import duckdb
import numpy as np
import pandas as pd
from sklearn.ensemble import HistGradientBoostingClassifier
from sklearn.inspection import permutation_importance
from sklearn.linear_model import LogisticRegression
from sklearn.metrics import average_precision_score, roc_auc_score
from sklearn.pipeline import make_pipeline
from sklearn.preprocessing import StandardScaler

DAY = 1440
EPOCH = pd.Timestamp("1899-12-30")  # invoice_minute counts minutes from the Excel epoch (extract.py)
HORIZON_DAYS = 90
SEED = 2011
FEATURES = [
    "recency_days", "frequency", "monetary_gbp", "tenure_days", "avg_order_gbp",
    "orders_last_90d", "revenue_last_90d_gbp", "mean_gap_days", "distinct_products",
    "uk_customer",
]

FEATURE_SQL = """
WITH history AS (
    SELECT * FROM customer_orders WHERE invoice_minute < $snapshot
), per_customer AS (
    SELECT customer_id,
           ($snapshot - MAX(invoice_minute)) / 1440.0 AS recency_days,
           COUNT(*) AS frequency,
           SUM(revenue) AS monetary_gbp,
           ($snapshot - MIN(invoice_minute)) / 1440.0 AS tenure_days,
           AVG(revenue) AS avg_order_gbp,
           SUM(CASE WHEN invoice_minute >= $snapshot - 90 * 1440 THEN 1 ELSE 0 END)
               AS orders_last_90d,
           SUM(CASE WHEN invoice_minute >= $snapshot - 90 * 1440 THEN revenue ELSE 0 END)
               AS revenue_last_90d_gbp,
           CASE WHEN COUNT(*) > 1
                THEN (MAX(invoice_minute) - MIN(invoice_minute)) / 1440.0 / (COUNT(*) - 1)
           END AS mean_gap_days,
           MAX(CASE WHEN country = 'United Kingdom' THEN 1 ELSE 0 END) AS uk_customer
    FROM history GROUP BY customer_id
), products AS (
    SELECT o.customer_id, COUNT(DISTINCT p.stock_code) AS distinct_products
    FROM product_lines p JOIN history o ON p.invoice_no = o.invoice_no
    GROUP BY o.customer_id
), future AS (
    SELECT DISTINCT customer_id FROM customer_orders
    WHERE invoice_minute >= $snapshot AND invoice_minute < $snapshot + 90 * 1440
)
SELECT c.*, COALESCE(p.distinct_products, 0) AS distinct_products,
       CASE WHEN f.customer_id IS NULL THEN 1 ELSE 0 END AS churned
FROM per_customer c
LEFT JOIN products p USING (customer_id)
LEFT JOIN future f USING (customer_id)
ORDER BY c.customer_id
"""


def rfm_segment(frame):
    """The same fixed rules as customer_segments in model.sql, as of the snapshot."""
    recent = frame.recency_days <= 90
    repeat = frame.frequency >= 2
    return np.select(
        [recent & (frame.frequency >= 3) & (frame.monetary_gbp >= 1000), recent & repeat,
         ~recent & repeat, recent],
        ["High-value repeat", "Active repeat", "At-risk repeat", "Recent one-order"],
        default="Inactive one-order",
    )


def snapshot_frame(con, snapshot):
    frame = con.execute(FEATURE_SQL, {"snapshot": snapshot}).fetchdf()
    # A single order has no gap; the snapshot's tenure is the best stand-in.
    frame["mean_gap_days"] = frame.mean_gap_days.fillna(frame.tenure_days).astype(float)
    frame["segment"] = rfm_segment(frame)
    return frame


def matrix(frame):
    x = frame[FEATURES].astype(float).copy()
    for column in ["monetary_gbp", "avg_order_gbp", "revenue_last_90d_gbp", "frequency",
                   "distinct_products"]:
        x[column] = np.log1p(x[column].clip(lower=0))
    return x


def evaluate(name, flagged, score, frame):
    """Precision and recall of a churn flag, plus ranking metrics when there is a score."""
    y = frame.churned.to_numpy(dtype=bool)
    flagged = np.asarray(flagged, dtype=bool)
    return {
        "method": name,
        "customers": len(frame),
        "churn_rate": round(y.mean(), 3),
        "flagged": int(flagged.sum()),
        "precision": round(y[flagged].mean(), 3),
        "recall": round(y[flagged].sum() / y.sum(), 3),
        "roc_auc": round(roc_auc_score(y, score), 3) if score is not None else None,
        "avg_precision": round(average_precision_score(y, score), 3) if score is not None else None,
    }


def as_date(minute):
    return (EPOCH + pd.Timedelta(minutes=int(minute))).strftime("%Y-%m-%d %H:%M")


def top_k(score, k):
    flagged = np.zeros(len(score), dtype=bool)
    flagged[np.argsort(-score, kind="stable")[:k]] = True
    return flagged


def run(con):
    last_minute = con.execute("SELECT MAX(invoice_minute) FROM customer_orders").fetchone()[0]
    test_snapshot = last_minute - HORIZON_DAYS * DAY  # label window ends at the last observation
    train_snapshot = test_snapshot - HORIZON_DAYS * DAY  # label window ends at the test snapshot
    train, test = snapshot_frame(con, train_snapshot), snapshot_frame(con, test_snapshot)

    logit = make_pipeline(StandardScaler(), LogisticRegression(max_iter=2000))
    logit.fit(matrix(train), train.churned)
    gbm = HistGradientBoostingClassifier(
        learning_rate=0.05, max_iter=300, max_leaf_nodes=15, min_samples_leaf=40,
        l2_regularization=1.0, early_stopping=True, validation_fraction=0.2,
        random_state=SEED,
    )
    gbm.fit(matrix(train), train.churned)
    logit_score = logit.predict_proba(matrix(test))[:, 1]
    gbm_score = gbm.predict_proba(matrix(test))[:, 1]

    # The RFM rule calls a customer lapsed after 90 days without an order. The
    # models are compared with it at the same number of flagged customers.
    rule = (test.recency_days > 90).to_numpy()
    k = int(rule.sum())
    metrics = pd.DataFrame([
        evaluate("RFM rule: no order in the last 90 days", rule,
                 test.recency_days.to_numpy(float), test),
        evaluate("Logistic regression, same number flagged", top_k(logit_score, k), logit_score, test),
        evaluate("Gradient boosting, same number flagged", top_k(gbm_score, k), gbm_score, test),
    ])
    metrics.insert(1, "train_snapshot", as_date(train_snapshot))
    metrics.insert(2, "test_snapshot", as_date(test_snapshot))

    test = test.assign(gbm_score=gbm_score, gbm_flag=top_k(gbm_score, k))
    by_segment = (
        test.groupby("segment")
        .agg(customers=("customer_id", "size"), churn_rate=("churned", "mean"),
             mean_model_score=("gbm_score", "mean"), model_flagged=("gbm_flag", "sum"),
             rule_flagged=("recency_days", lambda r: int((r > 90).sum())))
        .round(3).reset_index().sort_values("churn_rate", ascending=False)
    )

    importance = permutation_importance(
        gbm, matrix(test), test.churned, scoring="average_precision", n_repeats=10,
        random_state=SEED,
    )
    importance = (
        pd.DataFrame({"feature": FEATURES,
                      "avg_precision_drop": importance.importances_mean.round(4),
                      "std": importance.importances_std.round(4)})
        .sort_values("avg_precision_drop", ascending=False, kind="stable")
    )
    return metrics, by_segment, importance


def main():
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("database", type=Path, help="retail.duckdb built by run.py")
    parser.add_argument("--results", type=Path, default=Path("outputs"),
                        help="directory for the CSV outputs")
    args = parser.parse_args()
    con = duckdb.connect(str(args.database), read_only=True)
    try:
        metrics, by_segment, importance = run(con)
    finally:
        con.close()
    args.results.mkdir(parents=True, exist_ok=True)
    metrics.to_csv(args.results / "churn_model_metrics.csv", index=False)
    by_segment.to_csv(args.results / "churn_model_by_rfm_segment.csv", index=False)
    importance.to_csv(args.results / "churn_model_importance.csv", index=False)
    print(metrics.to_string(index=False))
    print(by_segment.to_string(index=False))
    print(importance.to_string(index=False))


if __name__ == "__main__":
    main()
