# Bank Account Application Fraud: Cost-Sensitive Modeling and Fairness Audit

**Question:** Can machine-learning models rank bank account applications by fraud risk well enough to focus manual review, and do they treat applicants of different ages evenly?

**Answer:** LightGBM ranks best (test ROC AUC 0.823). At the dataset's benchmark operating point, a 5% false-positive rate, it catches **39% of fraud**, against 35% for the random forest. But at that point it flags honest applicants aged 50 and over **3 times as often** as younger ones (12.0% vs 4.0%). Dropping age as an input narrows that gap to 6.1% vs 4.8% and costs about 2 points of recall.

**Why it matters:** Banks need to stop fraud without slowing honest customers, and a model that turns away older applicants more often creates a fair-lending problem as well as a customer-service one.

![LightGBM SHAP summary](figures/lightgbm_shap_summary.png)

Housing status, income and intended balance amount move LightGBM's scores the most. Age is fifth, and older applicants push scores up. Gray points are unordered categories, which have no high or low value. SHAP values describe the model, not causes.

## Data

Jesus et al. (2022), [Bank Account Fraud Dataset Suite (NeurIPS 2022), Kaggle](https://www.kaggle.com/datasets/sgpjesus/bank-account-fraud-dataset-neurips-2022); see also the [paper](https://arxiv.org/abs/2211.13358) and [dataset documentation](https://github.com/feedzai/bank-account-fraud). The suite contains one-million-row synthetic datasets of account-opening applications; the Base variant has about 1.1029% fraud. The workbook's columns match BAF, but its exact variant and sampling procedure were not recorded.

The working sample has 40,000 applications: 30,000 non-fraud and 10,000 fraud, with 15 of BAF's 30 input features. This **25% fraud rate is a deliberate rebalance**, not the source rate, so results are also reported at the real-world rate. Age is recorded in 10-year bins.

## Method

| Split | Months | Rows | Fraud | Fraud rate |
|---|---|---:|---:|---:|
| Train | 0–5 | 31,203 | 7,396 | 23.7% |
| Validation | 6 | 4,558 | 1,320 | 29.0% |
| Test | 7 | 4,239 | 1,284 | 30.3% |

- **Chronological split.** Models train on earlier months and are tested on a later month they never saw. `month` defines the split and is not used as a predictor, leaving 15 inputs.
- **Four models.** A decision tree, random forest and KNN in R, and LightGBM in Python, all on the same split and preprocessing. The Python script reproduces the R models' thresholds and confusion counts exactly.
- **Tuning on validation only.** Tree pruning, forest size, KNN neighbor count and LightGBM's leaves, minimum leaf size and number of trees (by early stopping) are chosen by validation ROC AUC.
- **Two operating points.** The benchmark point fixes the false-positive rate at 5%, as in Jesus et al. (2022). The cost point picks the threshold that minimizes expected cost at the 1.1029% real-world fraud rate, assuming a missed fraud costs 10 times a false alarm. Cost thresholds are chosen on validation and frozen before the test month is scored.
- **Uncertainty.** 95% intervals come from 1,000 stratified bootstrap resamples of the test month.
- Negative session lengths are treated as missing and filled with the training median.

## Results on held-out month 7

| Model | ROC AUC | PR AUC¹ | Recall at 5% FPR (95% CI) | Recall at 10:1 cost threshold | Precision¹ | Flags per 1,000¹ |
|---|---:|---:|---:|---:|---:|---:|
| LightGBM (390 trees, 7 leaves) | **0.823** | **0.103** | **39.2%** (34.9–42.6) | **23.4%** | 11.9% | 22 |
| Random forest (600 trees) | 0.804 | 0.078 | 35.3% (32.0–39.7) | 22.9% | 11.9% | 21 |
| Decision tree | 0.771 | 0.071 | 36.4% (32.7–39.6) | 18.1% | 11.7% | 17 |
| KNN (k = 51) | 0.793 | 0.061 | 30.9% (27.6–34.7) | 11.1% | 12.3% | 10 |

¹ Estimated at the 1.1029% real-world fraud rate, at the cost threshold. PR AUC is average precision.

LightGBM catches 3.9 more points of fraud than the random forest at 5% FPR (bootstrap 95% CI 0.3 to 6.2 points). At the 10:1 cost threshold the two are close: 301 vs 294 of 1,284 test fraud cases. A 5% FPR threshold set on validation holds up in the test month, at 5.3% FPR and 39.8% recall for LightGBM. Full figures are in [results/test_results.csv](results/test_results.csv).

**Compared with published results:** LightGBM trained on the full Base dataset does much better: [Alves et al. (2023)](https://arxiv.org/abs/2312.13218) report 57.9% recall at 5% FPR, and Jesus et al. (2022, Fig. 1) plot results for 100 LightGBM configurations. This project's 39% comes from half the features, about 4% of the training rows and one test month, so it is a scaled-down replication rather than a competing result.

## Fairness: false-positive rates by age

BAF was built for fairness testing. Its standard check is predictive equality: the false-positive rate of the less-flagged group divided by that of the more-flagged group, where 1.0 is parity.

![False-positive rate by age](figures/fpr_by_age.png)

| Model, at 5% FPR | FPR, 50 and over | FPR, under 50 | FPR ratio (95% CI) |
|---|---:|---:|---:|
| LightGBM | 12.0% | 4.0% | 0.33 (0.25–0.47) |
| Random forest | 12.8% | 3.8% | 0.30 (0.22–0.43) |
| Decision tree | 13.6% | 3.5% | 0.26 (0.18–0.36) |
| KNN | 8.0% | 3.9% | 0.49 (0.34–0.76) |
| LightGBM without age | 6.1% | 4.8% | 0.78 (0.53–0.99) |

- **Every model flags older honest applicants more often.** False-positive rates climb with each decade from the 20s through the 50s. Jesus et al. report a ratio of about 0.3 for their best models, which matches what these models show.
- **Dropping age mostly closes the gap here.** LightGBM without age keeps most of its performance (ROC AUC 0.816, recall at 5% FPR 37.3%) and lifts the ratio from 0.33 to 0.78. Other features can still carry age information, and the intervals are wide, so this needs checking on more data.
- **Group sizes are small.** Month 7 has 374 honest applicants aged 50 and over, and 88 aged 60 and over. Results for the paper's own split, over 50 (60+ in this binned data) vs 50 and under, and at the cost threshold are in [results/fairness_fpr_ratio.csv](results/fairness_fpr_ratio.csv).

## Calibration and the cost ratio

![Calibration on the test month](figures/calibration.png)

On the rebalanced-sample scale, LightGBM's scores track observed fraud rates closely and have the lowest Brier score (0.148). The random forest overstates risk in its middle deciles. Calibration matters because a well-calibrated model needs no threshold search: with a missed fraud costing R false alarms, the cost-minimizing threshold is simply 1 / (1 + R). Calibration at the 1.1% real-world rate rests on the rebalancing assumption and can't be checked with this sample.

![Threshold under other cost ratios](figures/cost_ratio_thresholds.png)

A 10:1 cost ratio is low for fraud, where a missed case can cost far more than a manual review. As the ratio rises, the threshold falls roughly along 1 / (1 + R), and review volume climbs quickly:

| Cost ratio | LightGBM threshold | Recall | Flags per 1,000¹ | Precision¹ |
|---|---:|---:|---:|---:|
| 10:1 | 0.077 | 23% | 22 | 11.9% |
| 25:1 | 0.047 | 38% | 53 | 8.0% |
| 50:1 | 0.025 | 61% | 140 | 4.8% |
| 100:1 | 0.014 | 77% | 261 | 3.3% |

At 50:1 or more, the cost rule would send a seventh to a quarter of all applications to review. In practice review capacity, not the cost ratio, would set the threshold, which is why a fixed false-positive rate is the benchmark. All four models are in [results/cost_ratio_sweep.csv](results/cost_ratio_sweep.csv).

## Limitations

- **Synthetic, scaled-down data.** A rebalanced 40,000-row sample with 15 features; the exact BAF variant and sampling are unverified.
- **Real-world-rate figures are estimates.** They reweight test-set error rates to 1.1029% fraud, assuming the rebalancing sampled each class at random.
- **One test month.** A single later month cannot establish stability over time, and fairness estimates for older groups rest on a few hundred applicants.
- **Not deployment-ready.** Features have not been audited for availability at decision time or for leakage. Housing status, the strongest predictor, may also proxy for protected characteristics and was not audited here. Deployment would need real outcomes, institution-specific costs, review-capacity limits and a legal review of using age.

## Files and reproduction

- [`baseline_models.R`](baseline_models.R): decision tree, random forest and KNN; writes their scores for the Python script.
- [`boosting_and_audit.py`](boosting_and_audit.py): LightGBM, SHAP, recall at 5% FPR, fairness, calibration and the cost-ratio sweep.
- [`results/`](results): committed outputs, including [`test_results.csv`](results/test_results.csv) for all models and the R models' scores ([`r_model_scores.csv`](results/r_model_scores.csv)).
- [`figures/`](figures): the charts above and the random forest's permutation importance.
- `data with eliminated variables for working with.xlsx`, sheet `Base potamus experiment`: the 40,000-row sample.
- [Presentation](Bank_Account_Fraud_Presentation.pptx): the March 2026 BUS 598 presentation, covering the three original models.

This started as a BUS 598 project motivated by authorized push payment (APP) fraud. The public data model account-opening fraud instead, so the project now focuses on that. The original course paper predates the current results and is kept in the [repository history](https://github.com/micahth/Data_Analytics_Portfolio/blob/f38bc4137601acca9120580f75b096c58f8dc470/Authorized%20Push%20Payment%20Fraud%20and%20Data%20Analytics/APP_Fraud_Paper.pdf).

From this folder, run the R models first (optional: the Python script falls back to the committed R scores):

```r
install.packages(c("readxl", "randomForest", "rpart", "class", "pROC", "ggplot2"))
source("baseline_models.R")
```

Then:

```bash
python -m pip install -r requirements.txt
python boosting_and_audit.py
```

Both scripts write to `outputs/`. The committed results were produced with R 4.3.3, randomForest 4.7-1.1 and class 7.3-22 (about 10 minutes), and Python 3.13 with the versions in `requirements.txt` (about 20 seconds).
