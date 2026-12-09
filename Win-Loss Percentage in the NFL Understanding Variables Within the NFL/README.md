# Win-Loss Percentage in the NFL

**Context:** Group project for CIS 422 Data Mining, Northern Michigan University (2024), with Morgan Thomas and Brayden Tyler. The scripts here were later revised to use a year-based holdout.

**Question:** Which team statistics are associated with NFL win percentage (2003–2023)?

**Answer:** Without using points, offensive efficiency and turnovers explain about two-thirds of the variation in win percentage. On 2019–2023 seasons the model was not trained on, it predicts win percentage within about 0.095 on average, roughly 1.6 games in a 17-game season. Predicting every team at the training-period average would miss by 0.151, so the model cuts the error by about a third.

## Results

Models are trained on 2003–2018 (512 team-seasons) and tested on 2019–2023 (160 team-seasons).

| Model | Training R² | Test mean absolute error |
|---|---:|---:|
| No-skill baseline (training mean) | — | 0.151 |
| **Without points: backward stepwise** | 0.69 | **0.095** |
| Without points: forward stepwise | 0.68 | 0.097 |
| With points scored and allowed (comparison only) | 0.85 | 0.068 |

The models without points are the ones to rely on. Points scored and allowed come from the same games that decide win percentage, so they nearly restate the outcome.

In the backward stepwise model without points, scoring-drive percentage, passing and rushing touchdowns per game and rushing attempts per game have positive coefficients; turnover percentage has a negative one. With about 22 correlated predictors and stepwise selection, individual coefficients are unstable and should not be read as causal.

## Data

[`modified_nfl_team_stats_2003_2023.xlsx`](modified_nfl_team_stats_2003_2023.xlsx): 672 team-seasons and 28 columns (year, team, win percentage, per-game offensive and penalty statistics, scoring and turnover percentages). Source: Cantalupa, N. (2024), [NFL Team Data 2003–2023](https://www.kaggle.com/datasets/nickcantalupa/nfl-team-data-2003-2023), Kaggle, retrieved April 1, 2024. Three column names in the workbook are misspelled (`points_opp_pe_rgame`, `turnsover_per_game`, `peanalties_per_game`); the scripts rename them on load.

## Files

- [Paper](Win-Loss%20Percentage%20in%20the%20NFL.pdf). Its results come from the original random 80/20 split, which mixed seasons of the same team across training and test data; the figures above use the year-based holdout and supersede them.
- [`nfl_winning_percentage_analysis_script_MLR.R`](nfl_winning_percentage_analysis_script_MLR.R): multiple regression, stepwise selection and holdout evaluation.
- [`nfl_team_preanalysis_script.R`](nfl_team_preanalysis_script.R): single- and few-variable regressions and scatterplots.

## Run

```r
# from this folder
install.packages(c("readxl", "caret"))
source("nfl_winning_percentage_analysis_script_MLR.R")
```

## Next steps

Compare against the Pythagorean expectation, a standard sports-analytics baseline, and replace stepwise selection with lasso or ridge regression cross-validated by season.
