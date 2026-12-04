# Authorized Push Payment Fraud and Data Analytics

**Question:** Can decision trees, random forests and KNN identify likely authorized push payment (APP) fraud in a transaction dataset?

**Answer, with caveats:** In the original test-set comparison, the random forest had the highest reported accuracy and AUC. The dataset contains 10,000 potential-fraud and 30,000 non-fraud records, so always predicting non-fraud would achieve 75% accuracy on a test set with the same class proportions.

| Model | Test accuracy | Test ROC AUC | Test precision | Test recall |
|---|---:|---:|---:|---:|
| Decision tree | 0.7622 | 0.6081 | Not reported | Not reported |
| Random forest | 0.8090 | 0.8054 | Not reported | Not reported |
| KNN | 0.7975 | 0.7986 | Not reported | Not reported |

Accuracy and AUC are from the included presentation's test-set comparison (slide 10). The paper's prose instead gives KNN AUC as 0.7896, so that value needs reconciliation. Test-set precision and recall are not reported in the paper or presentation; accuracy and AUC alone cannot establish them. The current script calculates these metrics for potential fraud and writes them to `outputs/model_summary_test_set.csv`, but its results should not be mixed with the historical figures above: it uses an 80/10/10 split rather than the presentation's stated 60/20/20 split.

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
