# Bank Account Application Fraud: Cost-Sensitive Modeling

**Question:** Can simple machine-learning models rank bank account applications by fraud risk well enough to focus manual review?

**Answer:** LightGBM ranks best (test ROC AUC 0.822), ahead of the random forest (0.804). With an illustrative rule that a missed fraud costs 10 times a false alarm, LightGBM would flag about **19 of every 1,000 applications** and catch about **23% of fraud**. At the real-world fraud rate, roughly **1 in 7.5 flags** would be fraud. At a 5% false positive rate, the benchmark measure for this dataset, it catches **39% of fraud**. But honest applicants aged 50 and over are about **three times as likely** to be flagged as younger ones.

**Why it matters:** Banks need to stop fraud without slowing honest customers. Authorized push payment (APP) fraud, where victims are tricked into sending money, was the motivating case for this BUS 598 project. The public data available model a related problem, fraudulent account applications, so the results describe that problem rather than APP payments.

![Random forest permutation importance](rf_variable_importance.png)

Housing status, credit risk score and proposed credit limit carry the most predictive weight. Importance is model- and sample-dependent and is not a causal effect.

## Data

Jesus et al. (2022), [Bank Account Fraud Dataset Suite (NeurIPS 2022), Kaggle](https://www.kaggle.com/datasets/sgpjesus/bank-account-fraud-dataset-neurips-2022); see also the [dataset documentation](https://github.com/feedzai/bank-account-fraud). The source suite contains one-million-row synthetic datasets; the Base variant has about 1.1029% fraud. The workbook's columns match BAF, but its exact variant and sampling procedure were not recorded.

The working sample has 40,000 applications: 30,000 non-fraud and 10,000 fraud. This **25% fraud rate is a deliberate rebalance**, not the source rate, so results are also reported at the real-world rate.

## Method

| Split | Months | Rows | Fraud | Fraud rate |
|---|---|---:|---:|---:|
| Train | 0–5 | 31,203 | 7,396 | 23.7% |
| Validation | 6 | 4,558 | 1,320 | 29.0% |
| Test | 7 | 4,239 | 1,284 | 30.3% |

- **Chronological split.** Models train on earlier months and are tested on a later month they never saw. `month` defines the split and is not used as a predictor, leaving 15 inputs.
- **Tuning on validation only.** Tree pruning, forest size and KNN neighbor count are chosen by validation ROC AUC.
- **Thresholds chosen by cost.** Each model's alert threshold minimizes expected cost at the 1.1029% real-world fraud rate, assuming a missed fraud costs 10 times a false alarm. The costs are illustrative, not bank loss estimates. Thresholds are frozen before the test month is scored.
- Negative session lengths are treated as missing and filled with the training median.

## Results on held-out month 7

| Model | ROC AUC | PR AUC¹ | Recall at 5% FPR² | Recall³ | Precision¹ ³ | Flags per 1,000 applications¹ ³ |
|---|---:|---:|---:|---:|---:|---:|
| **LightGBM (31 leaves, 169 rounds)** | **0.822** | **0.100** | **39.2%** | **23.4%** | 13.4% | 19 |
| Logistic regression | 0.805 | 0.082 | 32.3% | 9.7% | 15.9% | 7 |
| Random forest (600 trees) | 0.804 | 0.078 | 35.2% | 22.9% | 11.9% | 21 |
| KNN (k = 51) | 0.793 | 0.061 | 29.3%⁴ | 11.1% | 12.3% | 10 |
| Decision tree | 0.771 | 0.071 | 36.1% | 18.1% | 11.7% | 17 |

¹ Estimated at the 1.1029% real-world fraud rate. PR AUC is average precision.
² Share of fraud caught when 5% of honest applications are flagged, the headline measure of the BAF benchmark (Jesus et al., 2022). It is computed within each class, so the rebalanced sample does not affect it.
³ At each model's cost-based threshold.
⁴ KNN's scores have many ties, so its realized false positive rate is 4.4% rather than 5%.

LightGBM leads on every ranking measure. At its cost-based threshold it catches 301 of 1,284 fraud cases with 50 false alarms, slightly more fraud than the random forest with fewer false alarms. Logistic regression ranks almost as well as the random forest, but its cost-based threshold is far more cautious, so it catches less than a tenth of fraud. The gain from LightGBM over the simpler models is real but not large, which is perhaps unsurprising with only 15 inputs and 31,000 training rows. Full figures, including accuracy on the rebalanced sample, are in [test_results.csv](test_results.csv). LightGBM's number of leaves is chosen by validation ROC AUC, and its number of rounds by early stopping on the validation month.

## Fairness by age

A false positive sends an honest applicant to manual review, so the question is whether that burden falls evenly. Following the BAF paper's predictive-equality check, the table compares false positive rates for applicants aged 50 and over with those under 50.

| Model | Threshold | FPR, under 50 | FPR, 50 and over | Ratio |
|---|---|---:|---:|---:|
| LightGBM | Cost-based | 1.2% | 4.8% | 0.26 |
| LightGBM | 5% overall FPR | 3.8% | 12.8% | 0.30 |
| Random forest | Cost-based | 1.4% | 5.3% | 0.26 |
| Random forest | 5% overall FPR | 3.8% | 12.8% | 0.30 |
| Logistic regression | Cost-based | 0.3% | 2.4% | 0.13 |
| Logistic regression | 5% overall FPR | 3.8% | 13.1% | 0.29 |

Every model flags honest older applicants more often than younger ones. For the three models above the gap is three to eight times, and the ratios fall far below the 0.8 commonly used as a rule of thumb for disparate impact. Fraud is also more common amongst older applicants in this sample, which is presumably what the models are picking up, but a bank would still have to justify the extra reviews. Age is a direct input here, and removing it would not necessarily fix the problem, since other inputs can act as proxies. The test month has only 374 honest applicants aged 50 and over, so these rates are rough. All five models and both thresholds are in [fairness_by_age.csv](fairness_by_age.csv).

## Limitations

- **Synthetic account applications, not APP payments.** These results do not show APP-fraud detection performance.
- **Real-world-rate figures are estimates.** They reweight test-set error rates to 1.1029% fraud, assuming the rebalancing sampled each class at random. The unknown sampling process means that assumption can't be checked. Scores are not calibrated probabilities.
- **One test month.** A single later month cannot establish stability over time.
- **Not deployment-ready.** Features have not been audited for availability at decision time or for leakage. The age audit above shows a large disparity, and housing status, another possible proxy, has not been audited. Deployment would also need real outcomes, institution-specific costs and review-capacity limits.

## Files and reproduction

- [Paper](APP_Fraud_Paper.pdf) and [presentation](Bank_Account_Fraud_Presentation.pptx). The paper's results table was produced before `month` was removed as a predictor and before LightGBM, logistic regression and the age audit were added. Its first page is now an addendum with the current results; this README, the presentation and `test_results.csv` match it.
- [`fairness_by_age.csv`](fairness_by_age.csv): false positive rates and recall by age group.
- [`test_results.csv`](test_results.csv): held-out results for all three models.
- `data with eliminated variables for working with.xlsx`, sheet `Base potamus experiment`: the 40,000-row sample.
- [`r_script_for_final_paper.R`](r_script_for_final_paper.R): the full analysis.

From this folder, in R:

```r
install.packages(c("readxl", "randomForest", "rpart", "class", "pROC", "ggplot2", "lightgbm"))
source("r_script_for_final_paper.R")
```

The script uses seed 123 and writes the test summary, the age audit, permutation importance and chart to `outputs/`. The committed results were produced with R 4.3.3, randomForest 4.7-1.1, class 7.3-22 and lightgbm 4.6.0. A full run takes about 10 minutes.
