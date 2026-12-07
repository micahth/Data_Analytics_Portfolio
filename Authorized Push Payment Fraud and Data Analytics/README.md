# Authorized Push Payment Fraud and Data Analytics

**Question:** Can decision trees, random forests and KNN identify likely authorized push payment (APP) fraud in a transaction dataset?

**Answer, with caveats:** The original presentation reported a random forest test ROC AUC of 0.8054. Its reported test accuracy was 0.8090; the dataset contains 10,000 potential-fraud and 30,000 non-fraud records, so always predicting non-fraud would achieve 75% accuracy on a test set with the same class proportions.

| Model | Historical test ROC AUC | Historical test accuracy |
|---|---:|---:|
| Random forest | 0.8054 | 0.8090 |
| Decision tree | 0.6081 | 0.7622 |

These historical figures are from the included presentation's test-set comparison (slide 10), not a rerun of the current script. The script now uses a stratified 60/20/20 split and calculates test-set AUC, accuracy, precision and recall (sensitivity) for potential fraud in `outputs/model_summary_test_set.csv`. Its results, including KNN, must be obtained from a run rather than mixed with the historical figures above.

The paper does report validation-set confusion counts for two models. These give the following potential-fraud precision (true positives / predicted positives) and recall (true positives / actual positives); they are **not test-set results**:

| Model | Validation precision | Validation recall | Source |
|---|---:|---:|---|
| Decision tree | 0.667 | 0.392 | Paper, figure 11: 392 true positives, 196 false positives, 608 false negatives |
| Random forest (600 trees) | 0.662 | 0.430 | Paper, figure 12: 430 true positives, 220 false positives, 570 false negatives |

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
install.packages(c("readxl","dplyr","caret","ggplot2","rpart","rpart.plot",
  "pROC","ISLR","randomForest","class","e1071","tidyr","scales"))
source("r_script_for_final_paper.R")
```

Outputs: `outputs/model_summary_test_set.csv`, `outputs/rf_variable_importance.csv`. The paper (`bus_598_final_draft_micah_holmquist_pdf.pdf`) and slides are included.
