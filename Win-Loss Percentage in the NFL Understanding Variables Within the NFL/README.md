# Win-Loss Percentage in the NFL

**Context:** Group project for CIS 422 Data Mining, Northern Michigan University (2024), with Morgan Thomas and Brayden Tyler. The scripts were later revised to use a year-based holdout, to remove scoring statistics that leak the outcome, and to add a next-season forecast.

**Questions:** Which team statistics are associated with NFL win percentage in the same season (2003–2023)? And can a season's statistics predict the next season?

**Answers:** Without points, touchdowns or scoring percentage, offensive efficiency, rushing volume and turnovers still explain about 65% of the variation in same-season win percentage. On 2019–2023 seasons the model was not trained on, it misses by about 0.097, roughly 1.6 games in a 17-game season. Predicting next season is much harder. The best approach was simply last season's win percentage pulled toward the league average, which misses by 0.138 (about 2.3 games). A lasso over every statistic did no better, and kept only the Pythagorean expectation.

## Same season

Models are trained on 2003–2018 (512 team-seasons) and tested on 2019–2023 (160 team-seasons).

| Model | Predictors | Training R² | Test mean absolute error |
|---|---:|---:|---:|
| No-skill baseline (training mean) | 0 | — | 0.151 |
| Pythagorean expectation (uses points; comparison only) | 1 | 0.84 | 0.069 |
| With points scored and allowed (comparison only) | 22 | 0.86 | 0.069 |
| Without points, but with touchdowns and scoring % (2024 version) | 20 | 0.69 | 0.094 |
| **Without points or scoring stats: all variables** | 17 | 0.65 | **0.097** |
| Without points or scoring stats: backward stepwise | 10 | 0.65 | 0.098 |
| Without points or scoring stats: forward stepwise | 6 | 0.62 | 0.104 |

Points scored and allowed come from the same games that decide win percentage, so they nearly restate the outcome. The Pythagorean expectation, a one-variable formula built from points, does as well as the 22-variable regression. Touchdowns per game and the share of drives that end in a score add up to most of a team's points, so the 2024 "without points" model still let the score in through the side door. Removing them costs less than one might expect, though: training R² falls only from 0.69 to 0.65, and test error rises from 0.094 to 0.097. Yardage, first downs and turnovers carry most of the same information.

Forward stepwise selection now searches the full set of variables. In the 2024 script its upper bound was the backward-stepwise result, so it could only choose amongst variables backward selection had already kept.

In the backward stepwise model, yards per play, rushing attempts and first downs have positive coefficients, and turnover percentage has a negative one. Coefficients are in [`results/backward_no_scoring_coefficients.csv`](results/backward_no_scoring_coefficients.csv). They should not be read as causal, and several are unstable. Turnovers per game and turnover percentage have opposite signs because they measure nearly the same thing. And rushing attempts are at least partly a result of winning, since teams with a lead run the ball to use up the clock.

## Next season

Each team-season is paired with the same franchise's next season (relocated and renamed franchises are linked). The model predicts 2019–2023 from the season before and is trained on 2004–2018. Since last season's statistics are known before the next season starts, points and touchdowns are fair predictors here.

| Model | Test mean absolute error | Games per 17 |
|---|---:|---:|
| No-skill baseline (training mean) | 0.151 | 2.57 |
| Last season's win percentage, unchanged | 0.163 | 2.77 |
| Last season's Pythagorean expectation, unchanged | 0.147 | 2.50 |
| **Last season's win percentage, regressed toward the mean** | **0.138** | **2.35** |
| Last season's Pythagorean expectation, regressed toward the mean | 0.139 | 2.36 |
| Lasso, all statistics | 0.143 | 2.43 |
| Ridge, all statistics | 0.142 | 2.41 |

Lasso and ridge pick their penalty by cross-validation in which each fold holds out whole seasons, and use the largest penalty within one standard error of the best (`lambda.1se`). Carrying last season's record forward unchanged is worse than knowing nothing at all, because team quality regresses strongly toward the average from one season to the next. The regressed forecasts shrink last season toward the mean, and none of the other 22 statistics adds anything beyond that. To put it another way, how good a team was last year is useful, but only once it has been discounted heavily.

## Data

[`modified_nfl_team_stats_2003_2023.xlsx`](modified_nfl_team_stats_2003_2023.xlsx): 672 team-seasons and 28 columns (year, team, win percentage, per-game offensive and penalty statistics, scoring and turnover percentages). Source: Cantalupa, N. (2024), [NFL Team Data 2003–2023](https://www.kaggle.com/datasets/nickcantalupa/nfl-team-data-2003-2023), Kaggle, retrieved April 1, 2024. Three column names in the workbook are misspelled (`points_opp_pe_rgame`, `turnsover_per_game`, `peanalties_per_game`); the scripts rename them on load.

The dataset has no defensive statistics besides points allowed. The same-season models without points therefore describe offense only, which is at least partly why they explain less than the models with points.

## Files

- [Paper](Win-Loss%20Percentage%20in%20the%20NFL.pdf). Its results come from the original random 80/20 split, which mixed seasons of the same team across training and test data; the figures above use the year-based holdout and supersede them.
- [`nfl_winning_percentage_analysis_script_MLR.R`](nfl_winning_percentage_analysis_script_MLR.R): same-season regressions and stepwise selection, then the next-season forecasts.
- [`nfl_team_preanalysis_script.R`](nfl_team_preanalysis_script.R): single- and few-variable regressions and scatterplots.
- [`results/`](results/): the result tables above, copied from a run of the scripts.

## Run

```r
# from this folder
install.packages(c("readxl", "glmnet"))
source("nfl_winning_percentage_analysis_script_MLR.R")
source("nfl_team_preanalysis_script.R")
```

The scripts write CSV tables and a PDF of scatterplots to `outputs/`. The committed results were produced with R 4.3.3 and glmnet 4.1-8.
