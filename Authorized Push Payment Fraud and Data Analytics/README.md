# Authorized Push Payment Fraud and Data Analytics

This project explores fraud-modeling methods relevant to APP fraud, but its data describe **synthetic bank account opening applications, not APP payments**. These results do not demonstrate APP-fraud detection performance.

## Data and evaluation

The paper cites Jesus et al. (2022), [Bank Account Fraud Dataset Suite (NeurIPS 2022), Kaggle](https://www.kaggle.com/datasets/sgpjesus/bank-account-fraud-dataset-neurips-2022); see also the [dataset documentation and paper](https://github.com/feedzai/bank-account-fraud). The workbook's columns match BAF, but its exact variant and sampling procedure are not recorded. The source suite contains one-million-row synthetic datasets; the BAF Base variant has approximately 1.1029% fraud.

The workbook contains 40,000 records: 30,000 non-fraud and 10,000 fraud. This **25% fraud rate is a rebalanced sample**, not the source prevalence. Months 0–5 are used for training, month 6 for validation and month 7 for testing:

| Split | Months | Rows | Fraud | Fraud rate |
|---|---|---:|---:|---:|
| Train | 0–5 | 31,203 | 7,396 | 23.7% |
| Validation | 6 | 4,558 | 1,320 | 29.0% |
| Test | 7 | 4,239 | 1,284 | 30.3% |

Negative session lengths are treated as missing and imputed using the training median. All models use the same 16 predictors, including month. The tree pruning level, forest size and KNN neighbor count are chosen using validation ROC AUC. Each model's alert threshold is chosen on validation to minimize expected cost at **1.1029%** prevalence, assuming a missed fraud costs **10 times** a false alarm. These costs are illustrative, not bank loss estimates.

## Held-out month 7 results

| Model | ROC AUC | PR AUC¹ | Accuracy² | Precision² | Precision¹ | Recall |
|---|---:|---:|---:|---:|---:|---:|
| Random forest (900 trees) | 0.801 | 0.075 | 0.723 | 0.910 | 0.206 | 0.094 |
| KNN (k = 45) | 0.791 | 0.051 | 0.727 | 0.808 | 0.097 | 0.131 |
| Decision tree | 0.771 | 0.071 | 0.741 | 0.838 | 0.117 | 0.181 |

¹ Estimated at 1.1029% prevalence. PR AUC is average precision: the sum of each recall increment multiplied by the precision at that threshold. ² Measured on the rebalanced month 7 test sample.

The forest has the highest test ROC AUC, not the highest accuracy or recall. Its selected threshold is approximately 0.095173 on prior-adjusted scores. On the rebalanced test set it catches 121 of 1,284 fraud cases and raises 12 false alarms; estimated precision falls from 91.0% in that sample to 20.6% at 1.1029% prevalence. Low recall reflects the chosen costs and prevalence. Always predicting non-fraud would achieve 69.7% accuracy on the rebalanced test set, but catch no fraud.

For prevalence adjustment, each model's scores are adjusted by the ratio of target to training-sample prior odds. The cost criterion is `10 × prevalence × false-negative rate + 1 × (1 − prevalence) × false-positive rate`; thresholds are frozen before testing. Precision and PR AUC at 1.1029% reweight test sensitivity and false-positive rates, rather than measuring performance on an actual 1.1029%-fraud test set. This assumes class-conditional sampling and that those rates transport to the assumed population; the unknown sampling process prevents verifying that assumption. Prior-adjusted scores are not guaranteed calibrated probabilities.

Other limitations: one later test month cannot establish stability; features have not been audited for availability before a decision or for leakage; sensitive proxies need fairness review. Real APP labels, institution-specific costs, probability calibration, operational capacity and independent temporal validation are needed before deployment. The revised paper includes the original draft as clearly marked historical context; its random-split results are superseded.

## Files and reproduction

- [Revised paper](APP_Fraud_Paper.pdf) and [presentation](bus_598_presentation_micah_holmquist.pptx)
- [Test results](APP%20fraud%20test%20results.csv)
- `data with eliminated variables for working with.xlsx`, sheet `Base potamus experiment`
- `r_script_for_final_paper.R`

From this folder, in R:

```r
install.packages(c("readxl", "randomForest", "rpart", "class", "pROC", "ggplot2"))
source("r_script_for_final_paper.R")
```

The script uses seed 123 and writes the test summary (rounded to six decimal places), permutation-importance CSV and bar chart to `outputs/`. The tracked results CSV is a snapshot from R 4.3.3, randomForest 4.7-1.1 and class 7.3-22; other versions may differ. Thresholds shown in the CSV are rounded for reporting, not for reproducing predictions.
