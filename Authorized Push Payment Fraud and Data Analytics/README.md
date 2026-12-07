# Authorized Push Payment Fraud and Data Analytics

**Question:** Can decision trees, random forests and KNN identify likely authorized push payment (APP) fraud in a transaction dataset?

**Answer:** The random forest ranked transactions best by test ROC AUC (0.790). The stratified 60/20/20 split held out 8,000 transactions for testing; 2,000 (25%) were labeled potential fraud, so always predicting non-fraud would give 75% accuracy.

| Model | Test ROC AUC | Accuracy | Precision | Recall |
|---|---:|---:|---:|---:|
| Random forest (600 trees) | 0.790 | 0.801 | 0.654 | 0.436 |
| KNN (k = 49) | 0.776 | 0.795 | 0.653 | 0.386 |
| Decision tree | 0.721 | 0.767 | 0.534 | 0.536 |

At the thresholds used here, the forest caught 44% of potential fraud and 65% of its alerts were correct; the decision tree caught more (54%) but raised 934 false alarms to the forest's 461.

For historical context, the paper's random forest had 0.662 precision and 0.430 recall on its **validation** set (figure 12).

Limitations:
- Random train/validation/test split, with features measured at the same time as the label. This does not support the claim of catching scams "before they happen"; that would need a time-based split (the data has a `month` column) and a leakage audit. Neither was done.
- The models are not like-for-like: the tree uses all columns, the random forest an explicit 16-predictor formula, KNN dummy-encoded columns, and classification thresholds differ (tree: Youden on validation; random forest: 0.5; KNN: majority vote).
- Random forest tuning covers `ntree` only (no `mtry`).

## Data

`data with eliminated variables for working with.xlsx`: 40,000 rows, 17 columns, sheet `Base potamus experiment`. Described in the paper as synthetic transactions. The column set resembles the public Bank Account Fraud (BAF) dataset, but the exact source, URL, license and retrieval date are **not recorded** and should be confirmed. Which variables were eliminated, and why, is also not documented.

| Column | Notes |
|---|---|
| `fraud_bool` | Label (1 = potential fraud) |
| `income`, `customer_age`, `employment_status`, `housing_status`, `credit_risk_score`, `proposed_credit_limit` | Customer-level |
| `days_since_request`, `intended_balcon_amount`, `payment_type`, `source`, `foreign_request`, `session_length_in_minutes`, `month` | Request/session-level (negative session lengths are set to missing and median-imputed) |
| `velocity_6h`, `velocity_24h`, `velocity_4w` | Request-velocity measures |

Meanings are inferred from names; no codebook is available.

## Run

```r
# from this folder
install.packages(c("readxl","dplyr","caret","ggplot2","rpart","pROC",
  "randomForest","class","e1071","tidyr","scales"))
# install.packages("rpart.plot")  # Optional: draw the pruned tree diagram
source("r_script_for_final_paper.R")
```

The [test results CSV](APP%20fraud%20test%20results.csv) is a snapshot of `outputs/model_summary_test_set.csv` from R 4.3.3, randomForest 4.7-1.1 and caret 6.0-94. Its `Sensitivity` column is recall for potential fraud. Other versions may give slightly different results. The script also writes `outputs/rf_variable_importance.csv`.
