# 06_fit_outcome_model.R
# Fit XGBoost multinomial models for match outcome (H/D/A)
#
# Trains a POOLED outcome model (all competitions) and an INTERNATIONAL
# outcome model, each on top of that segment's goals models from step 05.
# Out-of-fold goal predictions avoid leakage; training rows are mirrored
# (orientation-symmetric) before fitting.

# 1. Setup ----

library(dplyr)
devtools::load_all()

# 2. Configuration ----

if (!exists("cache_dir")) cache_dir <- file.path("data-raw", "cache-predictions-opta")
output_path <- file.path(cache_dir, "06_outcome_model.rds")

# 3. Check Cache ----

# NOTE (review R060/R068/R076): there is deliberately NO cache-hit early exit here.
# A top-level return() inside a source()d script does not stop the script, so the
# old "Cache exists - loading" branch only logged and then rebuilt anyway. Making it
# work would serve a stale outcome model: the key is file existence only, so it would survive a rebuilt training dataset.
# Always rebuild; clear_cache_files()/force_rebuild_from only governs downstream files.

# 4. Load Data and Goals Models ----

message("\n=== Fitting Outcome Models (pooled + international) ===\n")

match_dataset <- readRDS(file.path(cache_dir, "04_match_dataset.rds"))
goals_models  <- readRDS(file.path(cache_dir, "05_goals_model.rds"))

feature_cols <- goals_models$feature_cols
augmented_features <- c(feature_cols, "pred_home_goals", "pred_away_goals",
                        "pred_goal_diff", "pred_total_goals")

# Goal-model params for the out-of-fold refit (match fit_goals_xgb defaults).
oof_goal_params <- list(objective = "count:poisson",
                        eval_metric = "poisson-nloglik",
                        max_depth = 5L, eta = 0.05, subsample = 0.8,
                        colsample_bytree = 0.8, min_child_weight = 10)

# 5. Segment-fitting helper ----

fit_outcome_segment <- function(seg_name, train_df, val_df, goals_seg) {
  message(sprintf("\n--- Segment: %s ---", seg_name))

  # Out-of-fold goal predictions on the ORIGINAL (un-mirrored) training rows,
  # so a match and its mirror later share the same OOF preds (no leakage).
  X_tr <- as.matrix(train_df[, feature_cols, drop = FALSE]); X_tr[is.na(X_tr)] <- 0
  set.seed(42)
  folds <- sample(rep(seq_len(5L), length.out = nrow(train_df)))
  oof_h <- numeric(nrow(train_df))
  oof_a <- numeric(nrow(train_df))
  for (f in seq_len(5L)) {
    iv <- folds == f; it <- !iv
    dva <- xgboost::xgb.DMatrix(X_tr[iv, , drop = FALSE])
    mh <- xgboost::xgb.train(oof_goal_params,
                             xgboost::xgb.DMatrix(X_tr[it, , drop = FALSE],
                                                  label = train_df$home_goals[it]),
                             nrounds = goals_seg$home$best_nrounds, verbose = 0L)
    oof_h[iv] <- stats::predict(mh, dva)
    ma <- xgboost::xgb.train(oof_goal_params,
                             xgboost::xgb.DMatrix(X_tr[it, , drop = FALSE],
                                                  label = train_df$away_goals[it]),
                             nrounds = goals_seg$away$best_nrounds, verbose = 0L)
    oof_a[iv] <- stats::predict(ma, dva)
  }
  train_df$pred_home_goals  <- oof_h
  train_df$pred_away_goals  <- oof_a
  train_df$pred_goal_diff   <- oof_h - oof_a
  train_df$pred_total_goals <- oof_h + oof_a

  # Mirror AFTER attaching OOF preds (orientation-symmetric training).
  train_orig <- train_df
  n_orig <- nrow(train_orig)
  train_df <- rbind(train_orig, mirror_match_rows(train_orig))
  message(sprintf("  Train: %d (%d original + %d mirrored) | Val: %d",
                  nrow(train_df), n_orig, n_orig, nrow(val_df)))

  # Val goal predictions from the full segment goals models (out-of-sample).
  # A segment can have no val rows (see 05: a walk-forward league month leaves
  # the international segment empty); xgb.DMatrix() fails on a 0-row matrix,
  # so val is scored only when present and the metrics are otherwise NA.
  has_val <- nrow(val_df) > 0
  X_va <- as.matrix(val_df[, feature_cols, drop = FALSE]); X_va[is.na(X_va)] <- 0
  if (has_val) {
    dva_full <- xgboost::xgb.DMatrix(X_va)
    val_df$pred_home_goals  <- stats::predict(goals_seg$home$model, dva_full)
    val_df$pred_away_goals  <- stats::predict(goals_seg$away$model, dva_full)
  } else {
    val_df$pred_home_goals <- val_df$pred_away_goals <- numeric(0)
  }
  val_df$pred_goal_diff   <- val_df$pred_home_goals - val_df$pred_away_goals
  val_df$pred_total_goals <- val_df$pred_home_goals + val_df$pred_away_goals

  # Keep native NAs for XGBoost outcome splits (proven -0.00056 LL across 10 Euro
  # leagues vs NA->0; 07_predict_fixtures.R checks outcome_result$native_na for
  # exact train/serve parity) and apply 4-year exponential recency weighting.
  X_train <- as.matrix(train_df[, augmented_features, drop = FALSE])
  X_val   <- as.matrix(val_df[, augmented_features, drop = FALSE])

  w_train <- if ("match_date" %in% names(train_df)) {
    dts <- as.Date(train_df$match_date)
    ref_d <- max(dts, na.rm = TRUE)
    age_y <- pmax(0, as.numeric(ref_d - dts) / 365.25)
    age_y[!is.finite(age_y)] <- 0
    0.5^(age_y / 4.0)
  } else NULL

  # group_ids = match_id: same fix as 05_fit_goals_model.R -- keeps a match and
  # its mirror_match_rows() twin in the same CV fold (leakage-audit finding,
  # 2026-08-27). Request OOF predictions on the pooled segment to train the
  # orthogonal mirrored Elastic-Net head with zero extra XGBoost fits.
  want_enet <- identical(seg_name, "pooled") && requireNamespace("glmnet", quietly = TRUE)
  outcome_model <- fit_outcome_xgb(X = X_train, y = train_df$outcome_label,
                                   nfolds = 5L, nrounds = 500L,
                                   early_stopping = 30L, verbose = 0L,
                                   group_ids = train_df$match_id,
                                   weight = w_train,
                                   return_oof = want_enet)

  # Orthogonal 2x H/A mirrored sparse Elastic-Net head (exp13_mirrored_enet_maxsharpe)
  # fitted on strictly as-of domestic pre-match features over the most recent 4
  # complete seasons using out-of-fold XGBoost probabilities for zero-intercept-drift
  # logit alignment and max-Sharpe worst-season LOSO CV weight selection.
  enet_head <- NULL
  if (want_enet && !is.null(outcome_model$oof_pred)) {
    oof_m <- softprob_matrix(outcome_model$oof_pred, nrow(X_train))
    outcome_model$oof_pred <- NULL
    oof_orig <- oof_m[seq_len(n_orig), , drop = FALSE]
    oof_mir  <- oof_m[(n_orig + 1L):(2L * n_orig), , drop = FALSE]
    oof_sym  <- cbind(
      0.5 * (oof_orig[, 1] + oof_mir[, 3]),
      0.5 * (oof_orig[, 2] + oof_mir[, 2]),
      0.5 * (oof_orig[, 3] + oof_mir[, 1])
    )
    dom_tr <- !match_is_international(train_orig$league)
    if (sum(dom_tr) >= 500L) {
      enet_head <- tryCatch(
        fit_mirrored_enet_head(
          train_orig[dom_tr, , drop = FALSE],
          base_pH = oof_sym[dom_tr, 1],
          base_pD = oof_sym[dom_tr, 2],
          base_pA = oof_sym[dom_tr, 3],
          max_cv_seasons = 4L,
          max_train_seasons = 4L
        ),
        error = function(e) {
          warning("Mirrored Elastic-Net head fit failed (continuing with XGBoost only): ",
                  conditionMessage(e), call. = FALSE)
          NULL
        }
      )
      if (!is.null(enet_head)) {
        message(sprintf(
          "  Mirrored Elastic-Net head fitted (n=%d, p=%d): alpha=%.2f, lambda=%.4f, w=%.3f, cv_dLL=%+.6f",
          enet_head$n_train, enet_head$n_features,
          enet_head$best_alpha, enet_head$best_lam, enet_head$best_w,
          enet_head$cv_delta_ll
        ))
      }
    }
  } else if (!is.null(outcome_model$oof_pred)) {
    outcome_model$oof_pred <- NULL
  }

  ll <- acc <- NA_real_
  mot_cal <- NULL
  if (has_val) {
    vp_raw <- stats::predict(outcome_model$model, xgboost::xgb.DMatrix(X_val))
    vp <- softprob_matrix(vp_raw, nrow(X_val))
    # Orientation-symmetrize val predictions to match step 07 serving
    val_mir <- mirror_match_rows(val_df)
    X_va_mg <- as.matrix(val_mir[, feature_cols, drop = FALSE]); X_va_mg[is.na(X_va_mg)] <- 0
    dm_full <- xgboost::xgb.DMatrix(X_va_mg)
    val_mir$pred_home_goals  <- stats::predict(goals_seg$home$model, dm_full)
    val_mir$pred_away_goals  <- stats::predict(goals_seg$away$model, dm_full)
    val_mir$pred_goal_diff   <- val_mir$pred_home_goals - val_mir$pred_away_goals
    val_mir$pred_total_goals <- val_mir$pred_home_goals + val_mir$pred_away_goals
    vp_m <- softprob_matrix(
      stats::predict(outcome_model$model,
                     xgboost::xgb.DMatrix(as.matrix(val_mir[, augmented_features, drop = FALSE]))),
      nrow(val_mir)
    )
    vp <- cbind(
      0.5 * (vp[, 1] + vp_m[, 3]),
      0.5 * (vp[, 2] + vp_m[, 2]),
      0.5 * (vp[, 3] + vp_m[, 1])
    )
    ll_xgb <- compute_multiclass_logloss(val_df$outcome_label, vp)

    if (!is.null(enet_head)) {
      dom_va <- which(!match_is_international(val_df$league))
      if (length(dom_va) > 0L) {
        ep <- tryCatch(
          predict_mirrored_enet_head(
            enet_head, val_df[dom_va, , drop = FALSE],
            vp[dom_va, 1], vp[dom_va, 2], vp[dom_va, 3]
          ),
          error = function(e) NULL
        )
        if (!is.null(ep)) {
          vp[dom_va, 1] <- ep$prob_H
          vp[dom_va, 2] <- ep$prob_D
          vp[dom_va, 3] <- ep$prob_A
          ll_enet <- compute_multiclass_logloss(val_df$outcome_label, vp)
          message(sprintf("  Val logloss (XGB -> XGB+MirroredENet): %.5f -> %.5f (dLL=%+.5f)",
                          ll_xgb, ll_enet, ll_enet - ll_xgb))
        }
      }
    }

    ll  <- compute_multiclass_logloss(val_df$outcome_label, vp)
    acc <- mean(apply(vp, 1, which.max) - 1L == val_df$outcome_label)
    if (identical(seg_name, "pooled") && nrow(val_df) >= 200L &&
        all(c("stakes_diff", "dead_diff", "rel_fight_diff") %in% names(val_df))) {
      res_str <- c("H", "D", "A")[val_df$outcome_label + 1L]
      mot_cal <- tryCatch(
        fit_motivation_calibrator(res_str, vp[, 1], vp[, 2], vp[, 3],
                                  val_df$stakes_diff, val_df$dead_diff, val_df$rel_fight_diff),
        error = function(e) NULL
      )
      if (!is.null(mot_cal)) {
        message(sprintf("  Motivation calibrator fitted on val (n=%d): stakes=%.3f, dead=%.3f, rel=%.3f",
                        nrow(val_df), mot_cal$beta[["stakes_diff"]],
                        mot_cal$beta[["dead_diff"]], mot_cal$beta[["rel_fight_diff"]]))
      }
    }
  }
  message(sprintf("  Outcome model: %d rounds | val logloss=%.4f, accuracy=%.1f%%",
                  outcome_model$best_nrounds, ll, 100 * acc))

  list(model = outcome_model,
       mirrored_enet_head = enet_head,
       motivation_calibrator = mot_cal,
       val_metrics = list(logloss = ll, accuracy = acc, n_val = nrow(val_df)))
}

# 6. Fit each segment ----

played <- match_dataset[match_dataset$match_status == "Played" &
                          !is.na(match_dataset$outcome_label), ]
train_all <- as.data.frame(played[played$split == "train", ])
val_all   <- as.data.frame(played[played$split == "val", ])
is_intl_train <- match_is_international(train_all$league)
is_intl_val   <- match_is_international(val_all$league)

outcome_result <- list(
  pooled = fit_outcome_segment("pooled", train_all, val_all,
                               goals_models$pooled),
  international = fit_outcome_segment("international",
                                     train_all[is_intl_train, ],
                                     val_all[is_intl_val, ],
                                     goals_models$international),
  augmented_features = augmented_features,
  segments = c("pooled", "international"),
  native_na = TRUE
)

# 7. Save ----

saveRDS(outcome_result, output_path)

# 8. Summary ----

message("\n========================================")
message("Outcome models complete (pooled + international)!")
message("========================================")
for (seg in outcome_result$segments) {
  vm <- outcome_result[[seg]]$val_metrics
  message(sprintf("  [%-13s] val logloss=%.4f, accuracy=%.1f%% (n_val=%d)",
                  seg, vm$logloss, 100 * vm$accuracy, vm$n_val))
}
message(sprintf("\nSaved to: %s", output_path))
