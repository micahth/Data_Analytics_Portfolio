# NFL win percentage, 2003-2023
#
# Part 1 (same season): which team statistics are associated with win
#   percentage in the same season? Trained on 2003-2018, tested on 2019-2023.
# Part 2 (next season): how well can this season's statistics predict next
#   season's win percentage? Lasso, cross-validated by season, against a
#   no-skill baseline, last season's win percentage and the Pythagorean
#   expectation.
#
# Run from this folder (setwd to it, or open the folder as the RStudio project).
# Requires: readxl, glmnet. Writes CSVs to outputs/.

library(readxl)
library(glmnet)

dir.create("outputs", showWarnings = FALSE)

nfl_R <- as.data.frame(read_excel("modified_nfl_team_stats_2003_2023.xlsx"))

# Fix misspelled column names in the source workbook so the models below match.
names(nfl_R)[names(nfl_R) == "points_opp_pe_rgame"] <- "points_opp_per_game"
names(nfl_R)[names(nfl_R) == "turnsover_per_game"]  <- "turnovers_per_game"
names(nfl_R)[names(nfl_R) == "peanalties_per_game"] <- "penalties_per_game"

mae <- function(prediction, actual) mean(abs(prediction - actual))

# Pythagorean expectation: points scored and allowed predict win percentage.
# 2.37 is the exponent commonly used for the NFL.
pythagorean <- function(scored, allowed, exponent = 2.37) {
  scored^exponent / (scored^exponent + allowed^exponent)
}
nfl_R$pythagorean <- pythagorean(nfl_R$points_scored_per_game, nfl_R$points_opp_per_game)

# ---------------------------------------------------------------------------
# Variable groups
# ---------------------------------------------------------------------------
points_vars <- c("points_scored_per_game", "points_opp_per_game")

# Touchdowns and the share of drives ending in a score add up to most of a
# team's points, so leaving out points while keeping these still lets the
# model see the score. They are dropped from the primary model.
scoring_vars <- c("pass_td_per_game", "rush_td_per_game", "score_pct")

play_vars <- c(
  "total_yards_per_game", "plays_offense_per_game", "yds_per_play_offense",
  "turnovers_per_game", "fumbles_lost_per_game", "first_downs_per_game",
  "pass_cmp_per_game", "pass_att_per_game", "pass_yds_per_game",
  "pass_net_yds_per_att", "pass_fd_per_game", "rush_att_per_game",
  "rush_yds_per_att", "rush_fd_per_game", "penalties_per_game",
  "penalties_yds_per_game", "turnover_pct"
)

# ---------------------------------------------------------------------------
# Part 1: same-season models
# ---------------------------------------------------------------------------
# Year-based holdout: train on seasons 2003-2018, test on 2019-2023.
# A random split would mix seasons of the same team across train and test.
train_years <- 2003:2018
training_data <- nfl_R[nfl_R$year %in% train_years, ]
testing_data  <- nfl_R[!(nfl_R$year %in% train_years), ]
cat("Training rows:", nrow(training_data), " Testing rows:", nrow(testing_data), "\n")

fit_lm <- function(vars) {
  lm(reformulate(vars, response = "win_loss_perc"), data = training_data)
}

model_with_points   <- fit_lm(c(points_vars, play_vars, scoring_vars))
model_no_points     <- fit_lm(c(play_vars, scoring_vars))  # 2024 version, for comparison
model_no_scoring    <- fit_lm(play_vars)                   # primary model

# Stepwise selection on the primary model. Forward selection searches the same
# full set of variables as backward selection (its upper scope is the full
# model, not the backward result).
empty_model <- lm(win_loss_perc ~ 1, data = training_data)
backward_no_scoring <- step(model_no_scoring, direction = "backward", trace = 0)
forward_no_scoring <- step(
  empty_model, direction = "forward", trace = 0,
  scope = list(lower = formula(empty_model), upper = formula(model_no_scoring))
)

summary(backward_no_scoring)
summary(forward_no_scoring)

same_season <- data.frame(
  model = c(
    "No-skill baseline (training mean)",
    "Pythagorean expectation (uses points)",
    "With points scored and allowed (comparison only)",
    "Without points, with touchdowns and scoring % (2024 version)",
    "Without points or scoring stats: all variables",
    "Without points or scoring stats: backward stepwise",
    "Without points or scoring stats: forward stepwise"
  ),
  predictors = c(
    0, 1,
    length(coef(model_with_points)) - 1,
    length(coef(model_no_points)) - 1,
    length(coef(model_no_scoring)) - 1,
    length(coef(backward_no_scoring)) - 1,
    length(coef(forward_no_scoring)) - 1
  ),
  training_r2 = c(
    NA,
    cor(training_data$pythagorean, training_data$win_loss_perc)^2,
    summary(model_with_points)$r.squared,
    summary(model_no_points)$r.squared,
    summary(model_no_scoring)$r.squared,
    summary(backward_no_scoring)$r.squared,
    summary(forward_no_scoring)$r.squared
  ),
  test_mae = c(
    mae(mean(training_data$win_loss_perc), testing_data$win_loss_perc),
    mae(testing_data$pythagorean, testing_data$win_loss_perc),
    mae(predict(model_with_points, testing_data), testing_data$win_loss_perc),
    mae(predict(model_no_points, testing_data), testing_data$win_loss_perc),
    mae(predict(model_no_scoring, testing_data), testing_data$win_loss_perc),
    mae(predict(backward_no_scoring, testing_data), testing_data$win_loss_perc),
    mae(predict(forward_no_scoring, testing_data), testing_data$win_loss_perc)
  )
)
same_season$training_r2 <- round(same_season$training_r2, 3)
same_season$test_mae <- round(same_season$test_mae, 3)
write.csv(same_season, "outputs/same_season_results.csv", row.names = FALSE)

backward_coefficients <- data.frame(
  term = names(coef(backward_no_scoring)),
  estimate = round(unname(coef(backward_no_scoring)), 5)
)
write.csv(backward_coefficients, "outputs/backward_no_scoring_coefficients.csv", row.names = FALSE)

cat("\nSame-season results (test seasons 2019-2023):\n")
print(same_season, row.names = FALSE)

# ---------------------------------------------------------------------------
# Part 2: predicting next season
# ---------------------------------------------------------------------------
# Link each team-season to the same franchise's next season. Relocated and
# renamed franchises are mapped to one name.
franchise_names <- c(
  "Oakland Raiders" = "Raiders", "Las Vegas Raiders" = "Raiders",
  "San Diego Chargers" = "Chargers", "Los Angeles Chargers" = "Chargers",
  "St. Louis Rams" = "Rams", "Los Angeles Rams" = "Rams",
  "Washington Redskins" = "Washington", "Washington Football Team" = "Washington",
  "Washington Commanders" = "Washington"
)
nfl_R$franchise <- ifelse(
  nfl_R$team %in% names(franchise_names),
  franchise_names[nfl_R$team],
  nfl_R$team
)
stopifnot(!any(duplicated(nfl_R[, c("franchise", "year")])))
stopifnot(length(unique(nfl_R$franchise)) == 32)

next_season <- nfl_R[, c("franchise", "year", "win_loss_perc")]
names(next_season) <- c("franchise", "year", "next_win_loss_perc")
next_season$year <- next_season$year - 1
pairs <- merge(nfl_R, next_season, by = c("franchise", "year"))
stopifnot(nrow(pairs) == 32 * 20)

# The predicted season (year + 1) defines the split: 2004-2018 to train,
# 2019-2023 to test, the same test seasons as Part 1.
pairs$target_year <- pairs$year + 1
pair_train <- pairs[pairs$target_year <= 2018, ]
pair_test  <- pairs[pairs$target_year >= 2019, ]

# Last season's statistics are known before next season starts, so points,
# touchdowns and the Pythagorean expectation are fair predictors here.
lasso_vars <- c("win_loss_perc", "pythagorean", points_vars, scoring_vars, play_vars)
x_train <- as.matrix(pair_train[, lasso_vars])
x_test  <- as.matrix(pair_test[, lasso_vars])

# Cross-validate by season: every fold holds out whole seasons, so a team's
# season is never split between fitting and validation.
season_folds <- as.integer(factor(pair_train$target_year))
set.seed(2024)
lasso_cv <- cv.glmnet(
  x_train, pair_train$next_win_loss_perc,
  alpha = 1, foldid = season_folds, type.measure = "mae"
)
ridge_cv <- cv.glmnet(
  x_train, pair_train$next_win_loss_perc,
  alpha = 0, foldid = season_folds, type.measure = "mae"
)

# Simple shrinkage baselines, each fitted on training seasons only.
regress_last  <- lm(next_win_loss_perc ~ win_loss_perc, data = pair_train)
regress_pythag <- lm(next_win_loss_perc ~ pythagorean, data = pair_train)

next_results <- data.frame(
  model = c(
    "No-skill baseline (training mean)",
    "Last season's win percentage, unchanged",
    "Last season's Pythagorean expectation, unchanged",
    "Last season's win percentage, regressed toward the mean",
    "Last season's Pythagorean expectation, regressed toward the mean",
    "Lasso, all statistics (lambda chosen by season-blocked CV)",
    "Ridge, all statistics (lambda chosen by season-blocked CV)"
  ),
  test_mae = c(
    mae(mean(pair_train$next_win_loss_perc), pair_test$next_win_loss_perc),
    mae(pair_test$win_loss_perc, pair_test$next_win_loss_perc),
    mae(pair_test$pythagorean, pair_test$next_win_loss_perc),
    mae(predict(regress_last, pair_test), pair_test$next_win_loss_perc),
    mae(predict(regress_pythag, pair_test), pair_test$next_win_loss_perc),
    mae(as.numeric(predict(lasso_cv, x_test, s = "lambda.1se")), pair_test$next_win_loss_perc),
    mae(as.numeric(predict(ridge_cv, x_test, s = "lambda.1se")), pair_test$next_win_loss_perc)
  )
)
next_results$test_mae <- round(next_results$test_mae, 3)
next_results$games_per_17 <- round(17 * next_results$test_mae, 2)
write.csv(next_results, "outputs/next_season_results.csv", row.names = FALSE)

lasso_coefficients <- as.matrix(coef(lasso_cv, s = "lambda.1se"))
lasso_coefficients <- data.frame(
  term = rownames(lasso_coefficients),
  estimate = round(lasso_coefficients[, 1], 5),
  row.names = NULL
)
write.csv(lasso_coefficients, "outputs/next_season_lasso_coefficients.csv", row.names = FALSE)

cat("\nNext-season results (predicting 2019-2023 from the season before):\n")
print(next_results, row.names = FALSE)
cat("\nLasso coefficients kept (lambda.1se):\n")
print(lasso_coefficients[lasso_coefficients$estimate != 0, ], row.names = FALSE)
