# 08_evaluate_model.R
# Evaluate match prediction models on held-out test set
#
# Computes goals metrics (MAE, RMSE), outcome metrics (log-loss, accuracy,
# Brier score), calibration tables, and feature importance analysis.

# 1. Setup ----

library(dplyr)
devtools::load_all()

# 2. Configuration ----

if (!exists("cache_dir")) cache_dir <- file.path("data-raw", "cache-predictions-opta")
output_path <- file.path(cache_dir, "08_evaluation.rds")

# 3. Load Models and Data ----

message("\n=== Model Evaluation ===\n")

match_dataset <- readRDS(file.path(cache_dir, "04_match_dataset.rds"))
goals_models <- readRDS(file.path(cache_dir, "05_goals_model.rds"))
outcome_result <- readRDS(file.path(cache_dir, "06_outcome_model.rds"))

feature_cols <- goals_models$feature_cols
augmented_features <- outcome_result$augmented_features

# One-shot block so the early exits below can `break` out of it. A top-level
# return() inside a source()d script does NOT stop the script (review R068); break
# does, and unlike a function wrapper it keeps <<- and variable scope unchanged.
# (Body deliberately not re-indented, to keep the diff reviewable.)
repeat {
# 4. Prepare Test Data ----

test_data <- as.data.frame(match_dataset[match_dataset$split == "test" &
                           !is.na(match_dataset$outcome_label), ])

if (nrow(test_data) == 0) {
  message("No test data available.")
  saveRDS(list(), output_path)
  break
}

message(sprintf("  Test set: %d matches", nrow(test_data)))

outcome_native_na <- isTRUE(outcome_result$native_na)
X_test_raw <- as.matrix(test_data[, feature_cols, drop = FALSE])
X_test <- X_test_raw
X_test[is.na(X_test)] <- 0

# 5. Goals Model Evaluation ----

message("\n--- Goals Model Evaluation ---\n")

# Routed + blended prediction: domestic test matches use the pooled model;
# international matches use the pooled + specialist blend. Goals and outcome
# probabilities are produced together so the blend is consistent.
predict_pair <- function(X_g, X_raw, gm, om) {
  d <- xgboost::xgb.DMatrix(data = X_g)
  hg <- stats::predict(gm$home$model, d)
  ag <- stats::predict(gm$away$model, d)
  Xa <- cbind(if (outcome_native_na) X_raw else X_g,
              pred_home_goals = hg, pred_away_goals = ag,
              pred_goal_diff = hg - ag, pred_total_goals = hg + ag)
  # Same structural invariant as .ko_predict() and 07_predict_fixtures.R: Xa
  # carries feature_cols + the four goal columns, which IS augmented_features
  # (06_fit_outcome_model.R:39). Without this the bare subscript below still
  # errors on a vintage mismatch, but with an opaque "undefined columns
  # selected" that names neither the columns nor the cause.
  miss <- setdiff(augmented_features, colnames(Xa))
  if (length(miss) > 0) {
    stop(sprintf(
      paste0("Goals and outcome models disagree on the feature set: %d of %d ",
             "outcome-model features absent from the goals-model matrix (%s%s). ",
             "Refit steps 05 and 06 from the same match dataset."),
      length(miss), length(augmented_features),
      paste(utils::head(miss, 10), collapse = ", "),
      if (length(miss) > 10) ", ..." else ""))
  }
  Xa <- Xa[, augmented_features, drop = FALSE]
  pr <- softprob_matrix(
    stats::predict(om$model$model, xgboost::xgb.DMatrix(data = Xa)),
    nrow(Xa)
  )
  list(home_goals = hg, away_goals = ag, probs = pr)
}
w_intl <- MATCH_INTL_BLEND_WEIGHT
is_intl <- match_is_international(test_data$league)
test_mir <- mirror_match_rows(test_data)
X_mir_raw <- as.matrix(test_mir[, feature_cols, drop = FALSE])
X_mir <- X_mir_raw
X_mir[is.na(X_mir)] <- 0
pred_home  <- numeric(nrow(test_data))
pred_away  <- numeric(nrow(test_data))
test_probs <- matrix(0, nrow = nrow(test_data), ncol = 3)
for (grp in c(FALSE, TRUE)) {
  idx <- which(is_intl == grp)
  if (length(idx) == 0) next
  score_orient <- function(Xg, Xr) {
    pooled <- predict_pair(Xg, Xr, goals_models$pooled, outcome_result$pooled)
    if (!grp) return(pooled)
    intl <- predict_pair(Xg, Xr, goals_models$international, outcome_result$international)
    list(
      home_goals = (1 - w_intl) * pooled$home_goals + w_intl * intl$home_goals,
      away_goals = (1 - w_intl) * pooled$away_goals + w_intl * intl$away_goals,
      probs = (1 - w_intl) * pooled$probs + w_intl * intl$probs
    )
  }
  orig <- score_orient(X_test[idx, , drop = FALSE], X_test_raw[idx, , drop = FALSE])
  mir  <- score_orient(X_mir[idx, , drop = FALSE], X_mir_raw[idx, , drop = FALSE])
  pred_home[idx]    <- 0.5 * (orig$home_goals + mir$away_goals)
  pred_away[idx]    <- 0.5 * (orig$away_goals + mir$home_goals)
  test_probs[idx, 1] <- 0.5 * (orig$probs[, 1] + mir$probs[, 3])
  test_probs[idx, 2] <- 0.5 * (orig$probs[, 2] + mir$probs[, 2])
  test_probs[idx, 3] <- 0.5 * (orig$probs[, 3] + mir$probs[, 1])
}

# Apply optional mirrored Elastic-Net head + motivation calibrator (exact step 07 parity)
enet_head <- outcome_result$pooled$mirrored_enet_head
if (!is.null(enet_head) && requireNamespace("glmnet", quietly = TRUE)) {
  dom_idx <- which(!is_intl)
  if (length(dom_idx) > 0L) {
    ep <- tryCatch(
      predict_mirrored_enet_head(
        enet_head, test_data[dom_idx, , drop = FALSE],
        test_probs[dom_idx, 1], test_probs[dom_idx, 2], test_probs[dom_idx, 3]
      ),
      error = function(e) NULL
    )
    if (!is.null(ep)) {
      test_probs[dom_idx, 1] <- ep$prob_H
      test_probs[dom_idx, 2] <- ep$prob_D
      test_probs[dom_idx, 3] <- ep$prob_A
    }
  }
}
mot_cal <- outcome_result$pooled$motivation_calibrator
if (!is.null(mot_cal) &&
    all(c("stakes_diff", "dead_diff", "rel_fight_diff") %in% names(test_data))) {
  dom_idx <- which(!is_intl)
  if (length(dom_idx) > 0L) {
    cal_p <- apply_motivation_calibrator(
      mot_cal, test_probs[dom_idx, 1], test_probs[dom_idx, 2], test_probs[dom_idx, 3],
      test_data$stakes_diff[dom_idx], test_data$dead_diff[dom_idx], test_data$rel_fight_diff[dom_idx]
    )
    test_probs[dom_idx, 1] <- cal_p$prob_H
    test_probs[dom_idx, 2] <- cal_p$prob_D
    test_probs[dom_idx, 3] <- cal_p$prob_A
  }
}

# RMSE
home_rmse <- sqrt(mean((test_data$home_goals - pred_home)^2))
away_rmse <- sqrt(mean((test_data$away_goals - pred_away)^2))

message(sprintf("  Home goals RMSE: %.3f", home_rmse))
message(sprintf("  Away goals RMSE: %.3f", away_rmse))

# Baseline: training set average
train_data <- as.data.frame(match_dataset[match_dataset$split == "train" &
                            !is.na(match_dataset$home_goals), ])
avg_home <- mean(train_data$home_goals)
avg_away <- mean(train_data$away_goals)
base_home_rmse <- sqrt(mean((test_data$home_goals - avg_home)^2))
base_away_rmse <- sqrt(mean((test_data$away_goals - avg_away)^2))

message(sprintf("  Baseline Home RMSE: %.3f, Away RMSE: %.3f", base_home_rmse, base_away_rmse))
message(sprintf("  Improvement: Home %.1f%%, Away %.1f%%",
                100 * (1 - home_rmse / base_home_rmse),
                100 * (1 - away_rmse / base_away_rmse)))

# 6. Outcome Model Evaluation ----

message("\n--- Outcome Model Evaluation ---\n")

# test_probs was computed above (routed + blended alongside the goal preds).
y_test <- test_data$outcome_label

# Multi-class log loss
test_logloss <- compute_multiclass_logloss(y_test, test_probs)
message(sprintf("  Test log loss: %.4f", test_logloss))

# Accuracy
test_pred_class <- apply(test_probs, 1, which.max) - 1L
test_accuracy <- mean(test_pred_class == y_test)
message(sprintf("  Test accuracy: %.1f%%", 100 * test_accuracy))

# Brier score
y_onehot <- matrix(0, nrow = length(y_test), ncol = 3)
for (i in seq_along(y_test)) y_onehot[i, y_test[i] + 1L] <- 1
test_brier <- mean(rowSums((test_probs - y_onehot)^2))
message(sprintf("  Test Brier score: %.4f", test_brier))

# Baselines
train_dist <- table(train_data$outcome_label[!is.na(train_data$outcome_label)]) /
  sum(!is.na(train_data$outcome_label))
naive_probs <- matrix(rep(as.numeric(train_dist), each = length(y_test)), ncol = 3)
naive_logloss <- compute_multiclass_logloss(y_test, naive_probs)
naive_accuracy <- mean(which.max(train_dist) - 1L == y_test)

message(sprintf("  Baseline log loss: %.4f (improvement: %.1f%%)",
                naive_logloss, 100 * (1 - test_logloss / naive_logloss)))
message(sprintf("  Baseline accuracy: %.1f%%", 100 * naive_accuracy))

# Elo-only baseline. Use train-set H/D/A base rates rather than the
# hardcoded 0.72 / 0.26 from earlier seasons — when the train mix shifts
# (more international fixtures, more low-scoring leagues), hardcoded
# constants make the published "model beats Elo by X" comparison misleading.
# Code-review item 19.
base_decisive_rate <- 1 - as.numeric(train_dist["1"])  # 1 = Draw label
elo_home_prob <- 1 / (1 + 10^(-test_data$elo_diff / 400))
elo_probs <- cbind(elo_home_prob * base_decisive_rate,
                   rep(1 - base_decisive_rate, length(elo_home_prob)),
                   (1 - elo_home_prob) * base_decisive_rate)
elo_probs <- elo_probs / rowSums(elo_probs)  # Normalize
elo_logloss <- compute_multiclass_logloss(y_test, elo_probs)
message(sprintf("  Elo-only log loss: %.4f (base decisive rate from train = %.3f)",
                elo_logloss, base_decisive_rate))

# 7. Calibration ----

message("\n--- Calibration ---\n")

cal_table <- calibration_table(y_test, test_probs, n_bins = 5L)
cal_df <- as.data.frame(cal_table)

for (out in c("Home", "Draw", "Away")) {
  cal_out <- cal_df[cal_df$outcome == out, ]
  message(sprintf("  %s calibration:", out))
  for (j in seq_len(nrow(cal_out))) {
    message(sprintf("    Bin %s: pred=%.3f, actual=%.3f, n=%d",
                    cal_out$bin[j], cal_out$pred_mean[j],
                    cal_out$actual_mean[j], cal_out$n[j]))
  }
}

# 8. Feature Importance ----

message("\n--- Top Features ---\n")

for (seg in c("pooled", "international")) {
  message(sprintf("Goals model (home) [%s]:", seg))
  home_imp <- head(goals_models[[seg]]$home$importance, 8)
  for (i in seq_len(nrow(home_imp))) {
    message(sprintf("  %2d. %-35s %.4f", i, home_imp$Feature[i], home_imp$Gain[i]))
  }
  message(sprintf("Outcome model [%s]:", seg))
  out_imp <- head(outcome_result[[seg]]$model$importance, 8)
  for (i in seq_len(nrow(out_imp))) {
    message(sprintf("  %2d. %-35s %.4f", i, out_imp$Feature[i], out_imp$Gain[i]))
  }
}

# 9. Per-League Breakdown ----

message("\n--- Per-League Test Accuracy ---\n")

for (lg in sort(unique(test_data$league))) {
  lg_idx <- test_data$league == lg
  lg_n <- sum(lg_idx)
  if (lg_n < 10) next
  lg_acc <- mean(test_pred_class[lg_idx] == y_test[lg_idx])
  lg_ll <- compute_multiclass_logloss(y_test[lg_idx], test_probs[lg_idx, , drop = FALSE])
  message(sprintf("  %-20s n=%4d  acc=%.1f%%  logloss=%.4f", lg, lg_n, 100 * lg_acc, lg_ll))
}

# 10. Save ----

evaluation <- list(
  goals = list(
    home_rmse = home_rmse, away_rmse = away_rmse,
    baseline_home_rmse = base_home_rmse, baseline_away_rmse = base_away_rmse
  ),
  outcome = list(
    test_logloss = test_logloss, test_accuracy = test_accuracy,
    test_brier = test_brier,
    naive_logloss = naive_logloss, naive_accuracy = naive_accuracy,
    elo_logloss = elo_logloss,
    calibration = cal_table
  ),
  n_test = nrow(test_data),
  test_probs = test_probs,
  test_labels = y_test
)

saveRDS(evaluation, output_path)

# 11. Summary ----

message("\n========================================")
message("Evaluation complete!")
message("========================================")
message(sprintf("Test set: %d matches", nrow(test_data)))
message(sprintf("Goals: Home RMSE=%.3f (baseline %.3f), Away RMSE=%.3f (baseline %.3f)",
                home_rmse, base_home_rmse, away_rmse, base_away_rmse))
message(sprintf("Outcome: LogLoss=%.4f (naive %.4f, Elo %.4f)",
                test_logloss, naive_logloss, elo_logloss))
message(sprintf("Accuracy: %.1f%% (baseline %.1f%%)",
                100 * test_accuracy, 100 * naive_accuracy))
message(sprintf("\nSaved to: %s", output_path))

break  # end of one-shot block
}
