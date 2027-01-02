# xG (Expected Goals) Model for EPV
#
# Builds an xG model from Opta shot data since Opta doesn't provide xG values.
# Uses XGBoost to predict goal probability from shot location and context.

#' @importFrom cli cli_alert_info cli_alert_success cli_abort cli_warn
NULL


#' Create shot features from coordinates and context
#'
#' Shared helper for building xG prediction features. Used by both
#' \code{prepare_shots_for_xg()} (training) and \code{add_xg_to_spadl()} (inference).
#'
#' @param x,y Numeric vectors of shot coordinates
#' @param bodypart Character vector of body part (e.g., "head", "foot_right", "right foot")
#' @param situation Character vector of shot situation (e.g., "open play", "set piece")
#' @param is_big_chance Integer vector (0/1) for big chances
#' @return Data frame of xG features (location, body part, situation)
#' @keywords internal
.create_shot_features <- function(x, y, bodypart = NULL, situation = NULL,
                                  is_big_chance = 0L) {
  # Clamp coordinates to valid pitch range
  x <- pmin(pmax(x, 0), 100)
  y <- pmin(pmax(y, 0), 100)

  features <- data.frame(
    x = x,
    y = y,
    distance_to_goal = calculate_distance_to_goal(x, y),
    angle_to_goal = calculate_angle_to_goal(x, y),
    in_penalty_area = as.integer(is_in_penalty_area(x, y)),
    in_six_yard_box = as.integer(
      x > SIX_YARD_X_MIN & y > SIX_YARD_Y_MIN & y < SIX_YARD_Y_MAX
    )
  )

  # Body part: use grepl for consistent matching across naming conventions
  if (!is.null(bodypart)) {
    bp_lower <- tolower(bodypart)
    features$is_header <- as.integer(grepl("head", bp_lower))
    features$is_right_foot <- as.integer(grepl("right", bp_lower))
    features$is_left_foot <- as.integer(grepl("left", bp_lower))
  } else {
    features$is_header <- 0L
    features$is_right_foot <- 0L
    features$is_left_foot <- 0L
  }

  # Situation.
  #
  # `is_direct_freekick` was REMOVED on 2026-09-03: it was `grepl("free", ...)`
  # and the only values Opta supplies are Corner / OpenPlay / Penalty / SetPiece.
  # None contains "free", so the column was constant 0 across all 3,289,256
  # shots -- a dead slot in a 14-feature model.
  #
  # `is_open_play` and `is_set_piece` are LEFT AS-IS despite strong evidence the
  # two source labels are transposed, because inverting them here would be a
  # silent semantic change on a guess about a third party's feed. The evidence
  # (2026-09-03, full corpus):
  #
  #   situation   shots      %headers   mean_dist
  #   SetPiece    2,189,191    10.3%      18.93
  #   OpenPlay      831,295    29.7%      17.99
  #   Corner        216,889    42.7%      14.98
  #
  # Genuine set pieces produce MORE headers, not fewer -- Corner at 42.7%
  # confirms the test works. So the 66.6% labelled "SetPiece" behaves like open
  # play (and 66.6% matches open play's expected share), while the 25.3%
  # labelled "OpenPlay" behaves like set-piece-derived shots.
  #
  # It costs little in accuracy: a tree learns whichever split helps regardless
  # of the name, and controlling for geometry the flag is worth a coefficient of
  # 0.0451 (se 0.0044) -- significant on 3M rows, negligible in practice. It
  # costs a lot in interpretation, since feature importances read backwards.
  # Tracked so the mapping is fixed at the source rather than inverted here.
  if (!is.null(situation)) {
    sit_lower <- tolower(situation)
    features$is_open_play <- as.integer(grepl("open", sit_lower))
    features$is_set_piece <- as.integer(grepl("set", sit_lower))
    features$is_corner <- as.integer(grepl("corner", sit_lower))
  } else {
    features$is_open_play <- 1L
    features$is_set_piece <- 0L
    features$is_corner <- 0L
  }

  features$is_big_chance <- as.integer(is_big_chance)

  features
}


#' Prepare Shot Data for xG Model
#'
#' Prepares Opta shot event data with features needed for xG modeling.
#'
#' @param shot_events Data frame from load_opta_shot_events()
#'
#' @return Data frame with xG features:
#'   \itemize{
#'     \item x, y: Shot coordinates (normalized)
#'     \item distance_to_goal: Distance from shot to goal center
#'     \item angle_to_goal: Visible angle to goal
#'     \item is_header: Binary indicator for headed shots
#'     \item is_big_chance: Binary indicator for big chances
#'     \item is_penalty: Binary flag used to EXCLUDE penalties from training
#'       (\code{exclude_penalties = TRUE}); they are scored at
#'       \code{\link{PENALTY_XG}} instead, since every penalty is taken from the
#'       same spot and there is nothing for the geometry features to learn
#'     \item is_open_play, is_set_piece, is_corner: situation flags. NOTE the
#'       source labels for open play and set piece appear transposed -- see
#'       \code{.create_shot_features()} for the evidence and why they are left
#'       as-is rather than silently inverted
#'     \item is_goal: Target variable (1 = goal)
#'   }
#'
#' @keywords internal
#' @examples
#' \dontrun{
#' shots <- load_opta_shot_events("ENG", "2024-2025")
#' shot_features <- prepare_shots_for_xg(shots)
#' }
prepare_shots_for_xg <- function(shot_events) {
  if (is.null(shot_events) || nrow(shot_events) == 0) {
    cli::cli_abort("No shot events provided")
  }

  cli::cli_alert_info("Preparing {format(nrow(shot_events), big.mark=',')} shots for xG modeling...")

  # Ensure required columns
  required <- c("x", "y", "is_goal")
  if (!all(required %in% names(shot_events))) {
    missing <- setdiff(required, names(shot_events))
    cli::cli_abort("Missing required columns: {paste(missing, collapse=', ')}")
  }

  # Drop own goals from TRAINING: an own goal enters as a guaranteed-goal row
  # at the scorer's own end, which the model reads as a point-blank chance
  # and learns to predict ~0.98 there -- exactly the degenerate pattern
  # `prepare_shots_for_xgot()` already excludes and epv_model.R's own-goal
  # override compensates for at serving time. pannadata#105: prefer the real
  # Opta qualifier-28 marker (`is_own_goal`) over a positional heuristic;
  # positional fallback for any shot_events snapshot that predates the
  # backfill.
  if ("is_own_goal" %in% names(shot_events)) {
    is_og <- shot_events$is_own_goal %in% TRUE
  } else if ("type_id" %in% names(shot_events)) {
    cli::cli_warn("shot_events lacks is_own_goal -- using positional own-goal fallback (type-16 goal at x < 50); re-sync opta_shot_events.parquet for qualifier-based detection.")
    is_og <- shot_events$type_id == 16L & !is.na(shot_events$x) & shot_events$x < 50
  } else {
    is_og <- rep(FALSE, nrow(shot_events))
  }
  if (any(is_og)) {
    cli::cli_alert_info("Dropping {sum(is_og)} own goal{?s} from xG training.")
    shot_events <- shot_events[!is_og, , drop = FALSE]
  }

  # Validate and clamp coordinate range
  n_oob <- sum(shot_events$x < 0 | shot_events$x > 100 |
               shot_events$y < 0 | shot_events$y > 100, na.rm = TRUE)
  if (n_oob > 0) {
    cli::cli_warn("Clamping {n_oob} shot{?s} with x/y coordinates outside [0, 100].")
    shot_events$x <- pmin(pmax(shot_events$x, 0), 100)
    shot_events$y <- pmin(pmax(shot_events$y, 0), 100)
  }

  # Create features using shared helper
  bodypart <- if ("body_part" %in% names(shot_events)) shot_events$body_part else NULL
  situation <- if ("situation" %in% names(shot_events)) shot_events$situation else NULL
  big_chance <- if ("big_chance" %in% names(shot_events)) as.integer(shot_events$big_chance) else 0L

  features <- .create_shot_features(
    x = shot_events$x, y = shot_events$y,
    bodypart = bodypart, situation = situation,
    is_big_chance = big_chance
  )

  # Season as a numeric year, for the optional season term in fit_xg_model().
  # Carried here rather than derived at fit time so training and inference build
  # it identically -- divergent feature construction is what made SPM xG-blind.
  if ("season" %in% names(shot_events)) {
    features$season_num <- suppressWarnings(
      as.integer(extract_season_end_year(shot_events$season)))
  }

  # Add metadata columns
  features$match_id <- shot_events$match_id
  features$event_id <- if ("event_id" %in% names(shot_events)) shot_events$event_id else seq_len(nrow(shot_events))
  features$player_id <- shot_events$player_id
  features$player_name <- shot_events$player_name

  # Penalty flag (from situation)
  if ("situation" %in% names(shot_events)) {
    features$is_penalty <- as.integer(grepl("penalty", tolower(shot_events$situation)))
  } else {
    features$is_penalty <- 0L
  }

  # Shot type from type_id (if available)
  if ("type_id" %in% names(shot_events)) {
    features$shot_miss <- as.integer(shot_events$type_id == 13)
    features$shot_post <- as.integer(shot_events$type_id == 14)
    features$shot_saved <- as.integer(shot_events$type_id == 15)
  }

  # Target variable
  features$is_goal <- as.integer(shot_events$is_goal)

  # Handle missing values
  numeric_cols <- sapply(features, is.numeric)
  features[numeric_cols] <- lapply(features[numeric_cols], function(x) {
    ifelse(is.na(x), 0, x)
  })

  cli::cli_alert_success("Prepared shot features: {sum(features$is_goal)} goals from {nrow(features)} shots")

  features
}


#' Fit xG Model using XGBoost
#'
#' Trains an XGBoost classifier to predict goal probability from shot features.
#' Uses cross-validation to find optimal number of boosting rounds.
#'
#' @param shot_features Data frame from prepare_shots_for_xg()
#' @param exclude_penalties Whether to exclude penalties from training (default TRUE).
#'   Every penalty is taken from the same spot, so the geometry features carry no
#'   information on them; they are scored at \code{\link{PENALTY_XG}} instead.
#' @param season_feature Add a \code{season_num} term (default FALSE). See the
#'   comment at the feature list for the evidence and the extrapolation caveat.
#' @param nfolds Number of CV folds (default 5)
#' @param max_depth Maximum tree depth (default 6)
#' @param eta Learning rate (default 0.05)
#' @param subsample Row subsampling (default 0.8)
#' @param colsample_bytree Column subsampling (default 0.8)
#' @param nrounds Maximum boosting rounds (default 500)
#' @param early_stopping_rounds Early stopping patience (default 50)
#' @param verbose Print progress (0=silent, 1=progress)
#'
#' @return List with:
#'   \itemize{
#'     \item model: Fitted XGBoost model
#'     \item cv_result: Cross-validation results
#'     \item importance: Feature importance
#'     \item calibration: Calibration metrics
#'     \item panna_metadata: Model metadata
#'   }
#'
#' @family epv
#' @export
#' @examples
#' \dontrun{
#' shots <- load_opta_shot_events("ENG", "2024-2025")
#' shot_features <- prepare_shots_for_xg(shots)
#' xg_model <- fit_xg_model(shot_features)
#' }
fit_xg_model <- function(shot_features,
                          exclude_penalties = TRUE,
                          season_feature = FALSE,
                          nfolds = 5,
                          max_depth = 6,
                          eta = 0.05,
                          subsample = 0.8,
                          colsample_bytree = 0.8,
                          nrounds = 500,
                          early_stopping_rounds = 50,
                          verbose = 1) {
  # xgboost draws its seed, CV folds and subsampling from R's random stream; fix it
  # so a retrain on the same data gives the same model, and restore the caller's
  # stream on exit (panna#360).
  withr::local_seed(MODEL_FIT_SEED)

  if (!requireNamespace("xgboost", quietly = TRUE)) {
    cli::cli_abort("xgboost package required. Install with: install.packages('xgboost')")
  }

  # Filter out penalties if requested
  if (exclude_penalties && "is_penalty" %in% names(shot_features)) {
    shot_features <- shot_features[shot_features$is_penalty == 0, ]
    cli::cli_alert_info("Excluded penalties, {nrow(shot_features)} shots remaining")
  }

  # Define feature columns
  feature_cols <- c(
    "x", "y", "distance_to_goal", "angle_to_goal",
    "in_penalty_area", "in_six_yard_box",
    "is_header", "is_right_foot", "is_left_foot",
    "is_open_play", "is_set_piece", "is_corner",
    # is_direct_freekick removed 2026-09-03: constant 0 on every shot
    # (no Opta `situation` value contains "free"). See .create_shot_features().
    "is_big_chance"
  )

  # Optional season term (panna#229). `is_big_chance` is an Opta JUDGEMENT flag
  # whose meaning has drifted -- its rate went 12.42% (2015) to 17.82% (2026) --
  # so a season term lets the model learn that a 2025 big chance is not a 2015
  # one. That is modelling a known label shift, not absorbing mystery drift.
  #
  # Validated on a TEMPORAL holdout (train <=2022, test 2023-26), which is the
  # honest test: random CV lets season INTERPOLATE (2019 rows in both folds) and
  # flatters it. Out of time it still won -- logloss -0.42%, calibration
  # -10.3% -> -5.6%. A league term did nothing (+0.02%) and is not offered:
  # league belongs in the offsets, not in chance quality.
  #
  # Caveat that must stay attached: season CANNOT extrapolate. Scoring a season
  # beyond the training range, xgboost holds it at the last split it learned. It
  # de-biases the training corpus rather than predicting forward, so it helps
  # historical scoring (career ratings, backfill) far more than live scoring.
  if (isTRUE(season_feature)) {
    if (!"season_num" %in% names(shot_features)) {
      cli::cli_warn(paste("season_feature = TRUE but no {.field season_num} column;",
                          "fitting without it."))
    } else {
      feature_cols <- c(feature_cols, "season_num")
      cli::cli_alert_info("Season term enabled (range {min(shot_features$season_num, na.rm = TRUE)}-{max(shot_features$season_num, na.rm = TRUE)})")
    }
  }

  # Use available features
  available_features <- intersect(feature_cols, names(shot_features))
  if (length(available_features) < 3) {
    cli::cli_abort("Insufficient features available for xG model")
  }

  cli::cli_alert_info("Fitting xG model with {length(available_features)} features on {nrow(shot_features)} shots...")

  # Prepare data
  X <- as.matrix(shot_features[, available_features, drop = FALSE])
  y <- shot_features$is_goal

  # Remove rows with NA
  complete_idx <- stats::complete.cases(X, y)
  X <- X[complete_idx, , drop = FALSE]
  y <- y[complete_idx]

  # Create DMatrix
  dtrain <- xgboost::xgb.DMatrix(data = X, label = y)

  # XGBoost parameters for binary classification
  params <- list(
    objective = "binary:logistic",
    eval_metric = "logloss",
    max_depth = max_depth,
    eta = eta,
    subsample = subsample,
    colsample_bytree = colsample_bytree,
    min_child_weight = 10  # More conservative for probability estimation
  )

  # Cross-validation
  cv_result <- xgboost::xgb.cv(
    params = params,
    data = dtrain,
    nrounds = nrounds,
    nfold = nfolds,
    early_stopping_rounds = early_stopping_rounds,
    verbose = verbose,
    print_every_n = 50,
    prediction = TRUE
  )

  # Get best iteration
  best_nrounds <- cv_result$best_iteration
  if (is.null(best_nrounds) || length(best_nrounds) == 0) {
    eval_log <- cv_result$evaluation_log
    best_nrounds <- which.min(eval_log$test_logloss_mean)
  }
  best_logloss <- cv_result$evaluation_log$test_logloss_mean[best_nrounds]

  cli::cli_alert_info("XGBoost CV: best iteration = {best_nrounds}, CV LogLoss = {round(best_logloss, 4)}")

  # Fit final model
  final_model <- xgboost::xgb.train(
    params = params,
    data = dtrain,
    nrounds = best_nrounds,
    verbose = 0
  )

  # Get CV predictions for calibration (avoids optimistic in-sample estimate)
  y_pred <- cv_result$pred
  if (is.null(y_pred) || length(y_pred) == 0) {
    cli::cli_warn("CV predictions not available; using in-sample predictions for calibration (may be optimistic).")
    y_pred <- stats::predict(final_model, dtrain)
  }

  calibration <- calculate_xg_calibration(y, y_pred)

  # Feature importance
  importance <- xgboost::xgb.importance(
    feature_names = available_features,
    model = final_model
  )

  # Summary statistics
  cli::cli_alert_success(paste0(
    "xG model fit complete. ",
    "LogLoss: ", round(best_logloss, 4), ", ",
    "Mean xG: ", round(mean(y_pred), 4), ", ",
    "Actual rate: ", round(mean(y), 4)
  ))

  result <- list(
    model = final_model,
    cv_result = cv_result,
    importance = importance,
    calibration = calibration,
    best_nrounds = best_nrounds,
    best_logloss = best_logloss,
    panna_metadata = list(
      type = "xg_model",
      feature_cols = available_features,
      n_shots = length(y),
      n_goals = sum(y),
      goal_rate = mean(y),
      params = params,
      exclude_penalties = exclude_penalties,
      # Single source for the penalty override (panna#91): downstream consumers
      # (pannadata enrich_shots_xg.R / build_shot_data.R, worker xg-model.json)
      # read this from the artifact instead of hardcoding 0.80.
      penalty_xg = PENALTY_XG
    )
  )

  class(result) <- c("xg_model", "list")
  result
}


#' Calculate xG Model Calibration
#'
#' Assesses how well predicted probabilities match actual goal rates.
#'
#' @param actual Binary vector of actual outcomes (0/1)
#' @param predicted Predicted probabilities
#' @param n_bins Number of calibration bins (default 10)
#'
#' @return List with calibration metrics
#' @keywords internal
calculate_xg_calibration <- function(actual, predicted, n_bins = 10) {
  # Create bins
  breaks <- seq(0, 1, length.out = n_bins + 1)
  bins <- cut(predicted, breaks = breaks, include.lowest = TRUE, labels = FALSE)

  # Calculate actual rate per bin
  calibration_df <- stats::aggregate(
    data.frame(actual = actual, predicted = predicted),
    by = list(bin = bins),
    FUN = function(x) c(mean = mean(x), n = length(x))
  )

  # Flatten
  cal_data <- data.frame(
    bin = calibration_df$bin,
    actual_rate = calibration_df$actual[, "mean"],
    predicted_rate = calibration_df$predicted[, "mean"],
    n_shots = calibration_df$actual[, "n"]
  )

  # Calibration error (weighted by bin size)
  weights <- cal_data$n_shots / sum(cal_data$n_shots)
  calibration_error <- sum(weights * abs(cal_data$actual_rate - cal_data$predicted_rate))

  # Brier score
  brier_score <- mean((predicted - actual)^2)

  list(
    calibration_data = cal_data,
    calibration_error = calibration_error,
    brier_score = brier_score,
    mean_predicted = mean(predicted),
    mean_actual = mean(actual)
  )
}


#' Predict xG for Shots
#'
#' Applies trained xG model to predict goal probability for shots.
#'
#' @param xg_model Fitted xG model from fit_xg_model()
#' @param shot_features Data frame with shot features (same format as training)
#'
#' @return Vector of xG predictions (probabilities)
#'
#' @family epv
#' @export
#' @examples
#' \dontrun{
#' xg_model <- fit_xg_model(training_shots)
#' new_shots <- prepare_shots_for_xg(new_shot_events)
#' xg_pred <- predict_xg(xg_model, new_shots)
#' }
predict_xg <- function(xg_model, shot_features) {
  feature_cols <- xg_model$panna_metadata$feature_cols

  # Ensure all required columns exist.
  #
  # A 0 fill is defensible for the binary flags -- 0 genuinely means "not a
  # header", "not a corner". It is NOT defensible for `season_num`, where 0 is
  # not a season at all: the model has never seen a year below 2014, so every
  # split sends the row down its earliest-era branch and the whole prediction
  # surface shifts. That is exactly what happened on 2026-09-03 (goals/xG
  # 1.0000 -> 1.1265 across 3.0M shots) and the only signal was a cli_warn that
  # R deferred into "There were 50 or more warnings" -- invisible in a 70-minute
  # log. So continuous features abort; flags warn.
  missing_cols <- setdiff(feature_cols, names(shot_features))
  if (length(missing_cols) > 0) {
    continuous <- intersect(missing_cols, c("season_num", "distance_to_goal",
                                            "angle_to_goal", "x", "y"))
    if (length(continuous) > 0) {
      # cli pluralisation needs the quantity in the SAME string, so qty() is
      # carried into each line -- otherwise cli aborts with "Cannot pluralize
      # without a quantity" and hides the real error.
      n_cont <- length(continuous)
      cli::cli_abort(c(
        "xG prediction: {n_cont} continuous feature{?s} missing: {paste(continuous, collapse=', ')}.",
        "x" = "{cli::qty(n_cont)}Filling {?it/them} with 0 would put every row outside the training range.",
        "i" = "{cli::qty(n_cont)}Build {?it/them} in the caller, the way the training path does."
      ))
    }
    # cli_alert_warning prints immediately; cli_warn is deferred by R and gets
    # swallowed by the \"50 or more warnings\" summary in long pipeline runs.
    cli::cli_alert_warning(
      "xG prediction: {length(missing_cols)} flag{?s} missing, defaulting to 0: {paste(missing_cols, collapse=', ')}")
    cli::cli_warn("xG prediction: {length(missing_cols)} feature{?s} missing, defaulting to 0: {paste(missing_cols, collapse=', ')}")
    for (col in missing_cols) {
      shot_features[[col]] <- 0
    }
  }

  # Prepare prediction matrix
  X <- as.matrix(shot_features[, feature_cols, drop = FALSE])
  # Models trained with missing values left missing (xG v5: no assist, too few
  # earlier foot shots, ...) learned a branch for NA; zero-filling would score an
  # unassisted shot as assisted from the goal line and every new shooter as on
  # his weakest foot. Older models were trained on complete cases, so keep
  # their zero fill exactly as it was.
  if (!isTRUE(xg_model$panna_metadata$na_is_missing)) X[is.na(X)] <- 0

  # Predict
  xg_pred <- stats::predict(xg_model$model, X)

  xg_pred
}


#' Add xG to SPADL Actions
#'
#' Adds xG predictions to shot actions in SPADL data.
#'
#' @param spadl_actions SPADL actions data frame
#' @param xg_model Fitted xG model
#' @param season Season label for these actions (e.g. "2025-2026", "2026",
#'   "2026 Canada-Mexico-USA"). SPADL carries no season or date column, so a
#'   season-aware model cannot derive it and this must be supplied; the end year
#'   is read with \code{extract_season_end_year()}, exactly as training does.
#'   Required when the model's features include \code{season_num} - it aborts
#'   rather than score without it.
#' @param shot_lookup Optional data frame keyed by (\code{match_id},
#'   \code{event_id}) carrying \code{body_part} and \code{situation} for shot
#'   events, e.g. \code{opta_shot_events}. Strongly recommended: SPADL's own
#'   \code{bodypart} is a stub that labels every shot "foot", so without this
#'   the header and footedness flags are dead and set pieces score as open play.
#'   Joined on \code{original_event_id}, the same key
#'   \code{add_xgot_to_spadl()} uses.
#'
#' @param events Full Opta events for these matches. Needed only by a model
#'   that reads pre-shot context (xG v5: assist, possession, rebound, score);
#'   such a model aborts without it. See \code{.shot_context()}.
#' @param foot_history Each shooter's earlier foot shots
#'   (\code{.shot_foot_history()}). Needed only by a model that reads
#'   \code{foot_share}.
#' @return SPADL actions with xg column added for shots
#' @keywords internal
add_xg_to_spadl <- function(spadl_actions, xg_model, season = NULL,
                            shot_lookup = NULL, events = NULL, foot_history = NULL) {
  # Initialize xG column
  spadl_actions$xg <- 0

  # Find shots
  shot_idx <- spadl_actions$action_type == "shot"

  if (sum(shot_idx) == 0) {
    cli::cli_warn("No shots found in SPADL actions")
    return(spadl_actions)
  }

  # Prepare shot features
  shots <- spadl_actions[shot_idx, ]

  # Build shot features using shared helper (consistent with training)
  is_big_chance <- if ("is_big_chance" %in% names(shots)) {
    as.integer(shots$is_big_chance)
  } else {
    0L
  }

  # Body part and situation, joined back from the shot events.
  #
  # SPADL's own `bodypart` is USELESS for shots: map_opta_bodypart()
  # (spadl_conversion.R:627) is a stub that returns "foot" for everything except
  # aerials (type 44) and keeper actions, and shots are types 13/14/15/16 -- so
  # every shot, header included, comes through as "foot". Measured on ENG
  # 2015-2016: is_header 0.0% in SPADL vs 15.7% in the shot events, with
  # is_right_foot and is_left_foot dead the same way. Training reads the real
  # Opta `body_part` (RightFoot / LeftFoot / Head), so all three flags were a
  # pure train/serve skew worth +6.30% on total xG (goals/xG 0.8837 vs 0.9394).
  # `situation` was never passed either, worth a further -4.69%.
  #
  # Joined by (match_id, original_event_id), the same key add_xgot_to_spadl()
  # uses for goal-mouth coords. Opta's labels pass straight through
  # .create_shot_features()'s grepl() matching: "RightFoot" -> right,
  # "LeftFoot" -> left, "Head" -> head.
  bodypart  <- NULL
  situation <- NULL
  if (!is.null(shot_lookup)) {
    if (!all(c("match_id", "event_id") %in% names(shot_lookup))) {
      cli::cli_abort("{.arg shot_lookup} needs {.field match_id} and {.field event_id}.")
    }
    if (!"original_event_id" %in% names(shots)) {
      cli::cli_abort("SPADL must carry {.field original_event_id} to join {.arg shot_lookup}.")
    }
    idx <- match(paste(shots$match_id, shots$original_event_id),
                 paste(shot_lookup$match_id, shot_lookup$event_id))
    hit <- mean(!is.na(idx))
    if ("body_part" %in% names(shot_lookup)) bodypart  <- shot_lookup$body_part[idx]
    if ("situation" %in% names(shot_lookup)) situation <- shot_lookup$situation[idx]
    cli::cli_alert_info(
      "Shot lookup matched {round(100 * hit, 1)}% of shots (body_part: {!is.null(bodypart)}, situation: {!is.null(situation)})")
    if (hit < 0.9) {
      cli::cli_alert_warning(
        "Only {round(100 * hit, 1)}% of shots matched the lookup - the rest lose body part and situation.")
    }
  } else {
    # cli_alert_warning prints immediately; cli_warn alone is deferred by R into
    # the "50 or more warnings" summary and is invisible in a long pipeline log.
    cli::cli_alert_warning(
      "No {.arg shot_lookup}: headers scored as foot shots and set pieces as open play (train/serve skew, ~6% on xG).")
    cli::cli_warn("add_xg_to_spadl(): no shot_lookup - body part and situation features are dead.")
  }

  shot_features <- .create_shot_features(
    x = shots$start_x, y = shots$start_y,
    bodypart = bodypart,
    situation = situation,
    is_big_chance = is_big_chance
  )

  # Season term. SPADL carries no season or date column, so it has to be passed
  # in; prepare_shots_for_xg() (the TRAINING path) builds it from the shot
  # events' own `season`, and for a while this inference path simply did not
  # build it at all. predict_xg() then filled it with 0 -- every shot scored as
  # "year 0", far outside the 2014-2026 training range -- and the resulting
  # train/serve skew cost a full 70-minute rebuild on 2026-09-03: overall
  # goals/xG 1.0000 -> 1.1265 and by-season spread 1.3 -> 25.8 points, i.e. it
  # undid the entire reason the season term was added. Use the same
  # extract_season_end_year() training uses, never a date heuristic.
  if ("season_num" %in% xg_model$panna_metadata$feature_cols) {
    if (is.null(season)) {
      cli::cli_abort(c(
        "This xG model needs {.field season_num} but no {.arg season} was given.",
        "x" = "Scoring without it silently biases every xG (measured: goals/xG 1.00 -> 1.13).",
        "i" = "Pass the league's season label, e.g. {.code add_xg_to_spadl(spadl, m, season = \"2025-2026\")}."
      ))
    }
    yr <- suppressWarnings(as.integer(extract_season_end_year(season)))
    if (length(yr) != 1L || is.na(yr)) {
      cli::cli_abort("Could not read a season end year from {.val {season}}.")
    }
    shot_features$season_num <- yr
  }

  # Pre-shot context (xG v5 and later): built from the events by the same
  # .shot_context() the training features came from. Older models need none.
  ctx_need <- intersect(xg_model$panna_metadata$feature_cols, .SHOT_CONTEXT_FEATURES)
  if (length(ctx_need)) {
    shot_features <- .add_shot_context_features(shot_features, shots, ctx_need,
                                                events = events, foot_history = foot_history, what = "xG")
  }

  # Predict xG
  xg_pred <- predict_xg(xg_model, shot_features)

  # Add to SPADL
  spadl_actions$xg[shot_idx] <- xg_pred

  # Penalty override: the xG model is trained with exclude_penalties = TRUE, so it
  # scores a penalty like a contested ~12m open-play shot (~0.23) instead of the
  # empirical conversion rate. Force penalties to a fixed value (carried via the
  # qualifier-9 is_penalty flag, propagated through SPADL). EPV uses epv := xg on
  # shots, so this also corrects the displayed penalty EPV.
  if ("is_penalty" %in% names(spadl_actions)) {
    pen_idx <- shot_idx & (spadl_actions$is_penalty %in% TRUE)   # %in% TRUE is NA-safe
    n_pen <- sum(pen_idx)
    if (n_pen > 0) {
      pen_xg <- .penalty_xg_for(xg_model, season)
      spadl_actions$xg[pen_idx] <- pen_xg
      cli::cli_alert_info("Overrode {n_pen} penalt{?y/ies} to xG = {pen_xg}")
    }
  }

  # Direct-corner override (panna#277): Opta logs a corner kick as a shot only
  # when it threatens the goal, so the model learned 0.875 xG at the corner flag
  # from 238 goals in 272 logged attempts, out of 1,253,311 corners taken.
  dc <- .flag_direct_corners(shots, situation, events)
  if (any(dc)) {
    spadl_actions$xg[which(shot_idx)[dc]] <- DIRECT_CORNER_XG
    cli::cli_alert_info("Overrode {sum(dc)} direct corner{?s} to xG = {DIRECT_CORNER_XG}")
  }

  cli::cli_alert_success("Added xG to {sum(shot_idx)} shots (mean xG: {round(mean(spadl_actions$xg[shot_idx]), 3)})")

  spadl_actions
}


# A shot straight from a corner kick: Opta's direct-corner tag (qualifier 263),
# or an untagged Corner-situation shot inside the corner-flag box. The box rule
# catches 65 untagged corner-flag shots in the v5.1 training set (61 of them
# situation Corner, 17 goals). Coordinates are Opta 0-100. NULL inputs count as
# "not known", never as a match.
.is_direct_corner <- function(x, y, situation = NULL, q263 = NULL) {
  n <- length(x)
  tagged <- if (is.null(q263)) rep(FALSE, n) else q263 %in% TRUE
  in_box <- x >= DIRECT_CORNER_X_MIN & (y <= DIRECT_CORNER_Y_EDGE | y >= 100 - DIRECT_CORNER_Y_EDGE)
  corner <- if (is.null(situation)) rep(FALSE, n) else grepl("corner", tolower(situation))
  tagged | (corner & in_box %in% TRUE)
}

# .is_direct_corner() for SPADL shot rows, shared by add_xg_to_spadl() and
# add_xgot_to_spadl() so the two overrides always flag the same shots. Reads
# qualifier 263 from `events` when given; penalties are never flagged.
.flag_direct_corners <- function(shots, situation = NULL, events = NULL) {
  q263 <- NULL
  if (!is.null(events) && all(c("match_id", "event_id", "qualifier_json") %in% names(events))) {
    ev_idx <- match(paste(shots$match_id, shots$original_event_id),
                    paste(events$match_id, as.character(events$event_id)))   # integer64-safe
    q263 <- .has_q(events$qualifier_json[ev_idx], "263") %in% TRUE
    ev_hit <- mean(!is.na(ev_idx))
    if (ev_hit < 0.9) {
      cli::cli_alert_warning(
        "Direct-corner check: only {round(100 * ev_hit, 1)}% of shots matched {.arg events} - the rest use the box rule only.")
    }
  }
  dc <- .is_direct_corner(shots$start_x, shots$start_y, situation, q263)
  if ("is_penalty" %in% names(shots)) dc <- dc & !(shots$is_penalty %in% TRUE)
  dc
}


# Build the shot lookup that add_xg_to_spadl() and add_xgot_to_spadl() need.
#
# Internal, and deliberately NOT exported: it exists so the five pipeline steps
# that score xG through calculate_action_epv() build the lookup identically
# instead of each rolling its own (the sister-script drift that has bitten this
# repo before). Plain function, no roxygen, so it needs no .Rd or _pkgdown entry.
#
# Uses load_opta_shot_events(), never a direct parquet read: the parquet returns
# `event_id` as integer64 and merge() against SPADL's numeric original_event_id
# matches 0% in silence.
#
# Returns NULL (with a visible warning) when shot events are unavailable, so a
# caller degrades to the old skewed behaviour loudly rather than aborting a
# whole pipeline run.
.epv_shot_lookup <- function(league, season, source = "local") {
  se <- tryCatch(
    load_opta_shot_events(league, season = season, source = source),
    error = function(e) {
      cli::cli_alert_warning(
        "shot_events unavailable for {league} {season} ({conditionMessage(e)}) - xG loses body part and situation.")
      NULL
    }
  )
  if (is.null(se) || nrow(se) == 0) return(NULL)
  cols <- intersect(c("match_id", "event_id", "body_part", "situation",
                      "type_id", "goalmouth_y", "goalmouth_z", "is_blocked"),
                    names(se))
  if (!all(c("match_id", "event_id") %in% cols)) {
    cli::cli_alert_warning(
      "shot_events for {league} {season} lack match_id/event_id - cannot build the xG lookup.")
    return(NULL)
  }
  as.data.frame(se)[, cols, drop = FALSE]
}


#' Load Pre-trained xG Model
#'
#' Loads xG model from saved RDS file or downloads from GitHub releases.
#'
#' @param path Path to model RDS file. If NULL, attempts to download from releases.
#' @param name Release asset to load when \code{path} is NULL: \code{"xg_model"}
#'   (the default model every caller has always read), \code{"xg_model_v5"}
#'   (pre-shot context with Opta \code{is_big_chance}), \code{"xg_model_v6_nobc"}
#'   (leak-free pre-shot context + assist/cutback/tempo geometry), or
#'   \code{"xg_model_v7_nobc"} (leak-free v6 + EB weak-foot \code{foot_share_eb},
#'   \code{q328} first-touch, and 14 strictly pre-shot \code{dt >= 1s} rebound,
#'   regain, and take-on geometry features; callers must pass \code{events} and
#'   \code{foot_history} to \code{add_xg_to_spadl()}). A named model never falls
#'   back to a differently named one.
#'
#' @return Fitted xG model
#' @family epv
#' @export
load_xg_model <- function(path = NULL, name = "xg_model") {
  if (!is.null(path) && file.exists(path)) {
    model <- readRDS(path)
    cli::cli_alert_success("Loaded xG model from {path}")
    return(model)
  }

  # Try pannamodels package first (preferred)
  if (requireNamespace("pannamodels", quietly = TRUE)) {
    model <- .load_from_pannamodels(name)
    if (!is.null(model)) {
      cli::cli_alert_success("Loaded xG model {.val {name}} from pannamodels")
      return(model)
    }
  }

  # Fall back to local pannadata path
  default_path <- file.path(opta_data_dir(), "models", paste0(name, ".rds"))
  if (file.exists(default_path)) {
    model <- readRDS(default_path)
    cli::cli_alert_success("Loaded xG model from {default_path}")
    return(model)
  }

  cli::cli_abort(c(
    "xG model {.val {name}} not found.",
    "i" = "Install pannamodels: devtools::install_github('peteowen1/pannamodels')",
    "i" = "Or download with pb_download_epv_models()"
  ))
}


#' Save xG Model
#'
#' Saves trained xG model to RDS file.
#'
#' @param xg_model Fitted xG model from fit_xg_model()
#' @param path Path to save model. If NULL, saves to pannadata/opta/models/
#'
#' @return Invisibly returns the path
#' @keywords internal
save_xg_model <- function(xg_model, path = NULL) {
  if (is.null(path)) {
    model_dir <- file.path(opta_data_dir(), "models")
    dir.create(model_dir, showWarnings = FALSE, recursive = TRUE)
    path <- file.path(model_dir, "xg_model.rds")
  }

  saveRDS(xg_model, path)
  cli::cli_alert_success("Saved xG model to {path}")

  invisible(path)
}


#' Validate xG Model Performance
#'
#' Evaluates xG model on held-out test data.
#'
#' @param xg_model Fitted xG model
#' @param test_shots Shot features for validation
#'
#' @return List with validation metrics
#' @keywords internal
validate_xg_model <- function(xg_model, test_shots) {
  # Predict
  xg_pred <- predict_xg(xg_model, test_shots)
  actual <- test_shots$is_goal

  # Calibration
  calibration <- calculate_xg_calibration(actual, xg_pred)

  # Log loss
  eps <- 1e-15
  xg_pred_clipped <- pmax(pmin(xg_pred, 1 - eps), eps)
  logloss <- -mean(actual * log(xg_pred_clipped) + (1 - actual) * log(1 - xg_pred_clipped))

  # AUC (if pROC available)
  auc <- NA
  if (requireNamespace("pROC", quietly = TRUE)) {
    roc_obj <- pROC::roc(actual, xg_pred, quiet = TRUE)
    auc <- pROC::auc(roc_obj)
  }

  results <- list(
    n_shots = length(actual),
    n_goals = sum(actual),
    goal_rate = mean(actual),
    mean_xg = mean(xg_pred),
    logloss = logloss,
    brier_score = calibration$brier_score,
    calibration_error = calibration$calibration_error,
    auc = auc,
    calibration_data = calibration$calibration_data
  )

  cli::cli_alert_success(paste0(
    "xG validation: LogLoss=", round(logloss, 4),
    ", Brier=", round(calibration$brier_score, 4),
    if (!is.na(auc)) paste0(", AUC=", round(auc, 3)) else ""
  ))

  results
}


#' Derive Expected Assists (xA) from SPADL Actions
#'
#' For each shot in SPADL data, checks if the preceding action was a completed
#' pass by a teammate. If so, credits the passer with the shot's xG as xA.
#'
#' @param spadl_actions SPADL actions data frame with xG column already added.
#'   Must contain: action_id, action_type, result, team_id, player_id,
#'   player_name, match_id, xg.
#'
#' @return The same SPADL data frame with additional columns:
#'   \itemize{
#'     \item xa: Expected assists value (shot's xG credited to passer)
#'     \item is_key_pass: Whether this pass led to a shot
#'     \item is_assist: Whether this pass led to a goal
#'   }
#'
#' @keywords internal
derive_xa <- function(spadl_actions) {
  dt <- data.table::as.data.table(spadl_actions)

  # Initialize columns
  dt[, `:=`(xa = 0, is_key_pass = 0L, is_assist = 0L)]

  # For each shot, look at the previous action in the same match/period
  dt[, prev_action_type := data.table::shift(action_type, 1, type = "lag"), by = .(match_id, period_id)]
  dt[, prev_result := data.table::shift(result, 1, type = "lag"), by = .(match_id, period_id)]
  dt[, prev_team_id := data.table::shift(team_id, 1, type = "lag"), by = .(match_id, period_id)]
  dt[, prev_player_id := data.table::shift(player_id, 1, type = "lag"), by = .(match_id, period_id)]
  dt[, prev_player_name := data.table::shift(player_name, 1, type = "lag"), by = .(match_id, period_id)]
  dt[, prev_action_id := data.table::shift(action_id, 1, type = "lag"), by = .(match_id, period_id)]

  # A key pass is a completed pass by same team immediately before a shot
  # NAs arise from shift() on first action per match/period -- replace with FALSE
  shot_mask <- dt$action_type == "shot"
  key_pass_mask <- shot_mask &
    dt$prev_action_type == "pass" &
    dt$prev_result == "success" &
    dt$prev_team_id == dt$team_id &
    dt$prev_player_id != dt$player_id  # different player
  key_pass_mask[is.na(key_pass_mask)] <- FALSE

  # Credit the passer with the shot's xG as xA
  # We need to mark the PASS row, not the shot row
  if (sum(key_pass_mask) > 0) {
    # Build lookup of key pass credits (vectorized, O(k) instead of O(n*k))
    key_passes <- data.table::data.table(
      match_id = dt$match_id[key_pass_mask],
      action_id = dt$prev_action_id[key_pass_mask],
      kp_xa = dt$xg[key_pass_mask],
      kp_is_goal = dt$result[key_pass_mask] == "success"
    )

    # Join back to main table on (match_id, action_id)
    dt[key_passes, on = .(match_id, action_id), `:=`(
      xa = i.kp_xa,
      is_key_pass = 1L,
      is_assist = fifelse(i.kp_is_goal, 1L, is_assist)
    )]
  }

  # Clean up temp columns
  dt[, c("prev_action_type", "prev_result", "prev_team_id",
         "prev_player_id", "prev_player_name", "prev_action_id") := NULL]

  n_key_passes <- sum(dt$is_key_pass)
  total_xa <- sum(dt$xa)
  cli::cli_alert_success("Derived xA: {n_key_passes} key passes, total xA = {round(total_xa, 1)}")

  as.data.frame(dt)
}


#' Aggregate Player-Level xG/xA/xPass Metrics
#'
#' Aggregates SPADL-level predictions to player-season totals.
#' Produces shooting, assisting, and passing metrics per player.
#'
#' @param spadl SPADL actions data frame with xg, xa, xpass columns.
#' @param lineups Lineup data from load_opta_lineups() for minutes played.
#' @param min_minutes Minimum minutes for inclusion (default 0, no filter).
#' @param by_match Logical. If \code{TRUE}, aggregate to one row per player per
#'   \emph{match} (keys include \code{match_id}); if \code{FALSE} (default),
#'   one row per player across the supplied SPADL (season-level, the form
#'   consumed by player-ratings / blog / compare_players). The per-match form
#'   feeds the skills pipeline's xG join (one row per player-match).
#'
#' @return Data frame with one row per player (or player-match if
#'   \code{by_match}) containing:
#'   \itemize{
#'     \item \strong{Identity}: player_id, player_name, team_name, minutes
#'     \item \strong{Shooting}: shots, goals, xg, npxg, goals_minus_xg, xg_per90
#'     \item \strong{Assisting}: key_passes, assists, xa, xa_per90
#'     \item \strong{Passing}: passes_attempted, passes_completed, sum_xpass,
#'       xpass_overperformance, xpass_avg
#'   }
#'
#' @family epv
#' @export
aggregate_player_xmetrics <- function(spadl, lineups, min_minutes = 0,
                                       by_match = FALSE) {
  dt <- data.table::as.data.table(spadl)
  lineup_dt <- data.table::as.data.table(lineups)

  # Grouping / join keys. by_match adds match_id so every component aggregates
  # per player-match instead of per player. join_keys (no player_name) are used
  # for the data.table merges to avoid duplicate-name columns.
  grp <- if (by_match) c("player_id", "player_name", "team_id", "match_id")
         else c("player_id", "player_name", "team_id")
  join_keys <- if (by_match) c("player_id", "team_id", "match_id")
               else c("player_id", "team_id")

  # Filter SPADL to only (match_id, player_id) pairs with valid lineup minutes
  # This ensures passes/shots/assists are counted from the same matches as minutes
  valid_appearances <- unique(lineup_dt[
    !is.na(minutes_played) & minutes_played > 0, .(match_id, player_id)
  ])
  n_before <- nrow(dt)
  dt <- dt[valid_appearances, on = c("match_id", "player_id"), nomatch = NULL]
  n_dropped <- n_before - nrow(dt)
  if (n_dropped > 0) {
    cli::cli_alert_info("Filtered {n_dropped} SPADL actions without valid lineup minutes")
  }

  # One name per player (R043). Each component below groups by player_name but
  # the merges join without it, so a player spelled two ways (an Opta rename,
  # SPADL vs lineups) came out as a cross product -- 2 spellings across 4
  # tables = 16 rows, each one summed by every season-level consumer. Use the
  # most frequent spelling, ties alphabetical.
  canon <- data.table::rbindlist(list(
    lineup_dt[!is.na(player_name), .(player_id, player_name)],
    dt[!is.na(player_name), .(player_id, player_name)]
  ))[, .N, by = .(player_id, player_name)][
    order(player_id, -N, player_name)][, .(canon_name = player_name[1L]), by = player_id]
  if (nrow(canon) > 0) {
    lineup_dt <- data.table::copy(lineup_dt)  # never edit the caller's lineups
    dt[canon, player_name := i.canon_name, on = "player_id"]
    lineup_dt[canon, player_name := i.canon_name, on = "player_id"]
  }

  # --- Shooting stats ---
  shots_dt <- dt[action_type == "shot"]
  # Own goals are logged as a "shot" (type-16 Goal, qualifier 28) attributed to
  # the own-scorer's team, but represent zero shooting output by that player --
  # exclude them from the shooter's shots/goals/xG family entirely (a stronger
  # version of the is_penalty carve-out below, which keeps penalties in the raw
  # totals and only excludes them from the non-penalty variants).
  if ("is_own_goal" %in% names(shots_dt)) {
    n_og <- sum(shots_dt$is_own_goal %in% TRUE)
    if (n_og > 0) {
      shots_dt <- shots_dt[!(is_own_goal %in% TRUE)]
      cli::cli_alert_info("Excluded {n_og} own goal{?s} from shooter shooting stats")
    }
  }
  if (nrow(shots_dt) > 0) {
    # Handle is_penalty column potentially missing
    if (!"is_penalty" %in% names(shots_dt)) {
      shots_dt[, is_penalty := 0L]
    }
    # In-box flag from shot coordinates (Opta 0-100 SPADL frame); same 18-yard
    # box definition used by epv_features.R / spadl_conversion.R::is_in_penalty_area.
    if (all(c("start_x", "start_y") %in% names(shots_dt))) {
      shots_dt[, in_box := start_x > 83 & start_y > 21 & start_y < 79]
    } else {
      shots_dt[, in_box := NA]
    }
    shooting <- shots_dt[, .(
      shots = .N,
      # On-target = Attempt Saved (15) + Goal (16) per OPTA_TYPE_NAMES; 13 is
      # a Miss (was incorrectly counted here — verified vs goal-mouth data).
      shots_on_target = sum(opta_type_id %in% c(15L, 16L), na.rm = TRUE),
      goals = sum(result == "success", na.rm = TRUE),
      penalty_goals = sum(result == "success" & is_penalty == 1L, na.rm = TRUE),
      xg = sum(xg, na.rm = TRUE),
      npxg = sum(data.table::fifelse(is.na(is_penalty) | is_penalty == 0L, xg, 0), na.rm = TRUE),
      # Zonal xG (bucket existing per-shot xG by shot location — no model change)
      # and zonal goals, for volume-correct finishing over-performance features.
      ibox_goals = sum(result == "success" & in_box %in% TRUE, na.rm = TRUE),
      ibox_xg = sum(data.table::fifelse(in_box %in% TRUE, xg, 0), na.rm = TRUE),
      obox_goals = sum(result == "success" & in_box %in% FALSE, na.rm = TRUE),
      obox_xg = sum(data.table::fifelse(in_box %in% FALSE, xg, 0), na.rm = TRUE)
    ), by = grp]
    shooting[, npgoals := goals - penalty_goals]
    # Finishing over-performance (volume of goals above expectation, additive —
    # replaces scale-free ratios like ibox_goal_rate). Penalty-free overall.
    shooting[, npg_minus_npxg := (goals - penalty_goals) - npxg]
    shooting[, ibox_g_minus_xg := ibox_goals - ibox_xg]
    shooting[, obox_g_minus_xg := obox_goals - obox_xg]

    # --- xGOT / placement decomposition (only if add_xgot_to_spadl ran) ---
    # Non-penalty shots only (mirrors npxg). Per shot: off-target xgot = 0
    # (delta = -xg), on-target xgot = model pred, missing-coord on-target = NA
    # (dropped by na.rm, never imputed). placement_added is the zero-sum
    # shooter skill; xgot_placement is the stable "finds-corners" component.
    if (all(c("xgot", "shot_on_target") %in% names(shots_dt))) {
      np <- shots_dt[is.na(is_penalty) | is_penalty == 0L]
      # R013/R053: a team-match where ANY shot has an unknown xGOT (on-target
      # with no goalmouth coords) has only its off-target zeros left in the
      # decomposition -- the negative half -- so every shooter on that side
      # reads as a poor finisher. Null out xgot for the whole team-match so
      # those shots drop out together (n_xgot_shots == 0 below then yields NA).
      incomplete <- np[, .(.xgot_incomplete = any(is.na(xgot))),
                       by = .(match_id, team_id)]
      np <- incomplete[np, on = c("match_id", "team_id")]
      n_inc <- sum(np$.xgot_incomplete & !is.na(np$xgot))
      if (n_inc > 0L) {
        cli::cli_alert_info("{n_inc} scored shot{?s} in team-matches with missing goalmouth coords excluded from the xGOT decomposition")
      }
      np[.xgot_incomplete == TRUE, xgot := NA_real_]
      # Denominators/goals that match the xGOT numerators: minutes and goals from
      # the unflagged team-matches only (else per90 is diluted and
      # goals_minus_xgot counts goals whose xGOT was excluded).
      flagged <- incomplete[.xgot_incomplete == TRUE, .(match_id, team_id)]
      shots_dt[, .xf := FALSE]
      if (nrow(flagged) > 0L) shots_dt[flagged, .xf := TRUE, on = c("match_id", "team_id")]
      goals_cov <- shots_dt[, .(xgot_goals = sum(result == "success" & !.xf, na.rm = TRUE)), by = grp]
      shots_dt[, .xf := NULL]
      lu_cov <- if (nrow(flagged) > 0L) lineup_dt[!flagged, on = c("match_id", "team_id")] else lineup_dt
      mins_cov <- lu_cov[, .(placement_added_minutes = sum(minutes_played, na.rm = TRUE)), by = grp]
      xgot_agg <- np[, .(
        n_xgot_shots = sum(!is.na(xgot)),   # shots with a defined xGOT (off-target 0s count; missing-coord NAs don't)
        xgot = sum(xgot, na.rm = TRUE),
        placement_added = sum(xgot - xg, na.rm = TRUE),
        xgot_placement = sum(data.table::fifelse(
          shot_on_target %in% TRUE, xgot - xg, 0), na.rm = TRUE)
      ), by = grp]
      xgot_agg[, targeting := placement_added - xgot_placement]
      xgot_agg <- goals_cov[xgot_agg, on = grp]
      xgot_agg <- mins_cov[xgot_agg, on = grp]
      # No usable xGOT signal (all non-pen shots missing coords) -> the na.rm
      # sums collapse to a fake 0; surface as NA, never impute (CLAUDE.md rule).
      xgot_agg[n_xgot_shots == 0L,
               c("xgot", "placement_added", "xgot_placement", "targeting") := NA_real_]
      shooting <- xgot_agg[shooting, on = grp]
    }
  } else {
    shooting <- data.table::data.table(
      player_id = character(), player_name = character(), team_id = character(),
      shots = integer(), shots_on_target = integer(), goals = integer(),
      penalty_goals = integer(), xg = numeric(), npxg = numeric(),
      ibox_goals = integer(), ibox_xg = numeric(),
      obox_goals = integer(), obox_xg = numeric(), npgoals = integer(),
      npg_minus_npxg = numeric(), ibox_g_minus_xg = numeric(),
      obox_g_minus_xg = numeric()
    )
  }

  # --- Assisting stats ---
  passes_dt <- dt[action_type == "pass"]
  if (nrow(passes_dt) > 0) {
    assisting <- passes_dt[, .(
      key_passes = sum(is_key_pass, na.rm = TRUE),
      assists = sum(is_assist, na.rm = TRUE),
      xa = sum(xa, na.rm = TRUE)
    ), by = grp]
  } else {
    assisting <- data.table::data.table(
      player_id = character(), player_name = character(), team_id = character(),
      key_passes = integer(), assists = integer(), xa = numeric()
    )
  }

  # --- Passing stats ---
  if (nrow(passes_dt) > 0 && "xpass" %in% names(passes_dt)) {
    passing <- passes_dt[, .(
      passes_attempted = .N,
      passes_completed = sum(result == "success", na.rm = TRUE),
      sum_xpass = sum(xpass, na.rm = TRUE)
    ), by = grp]
    passing[, xpass_overperformance := passes_completed - sum_xpass]
    passing[, xpass_avg := sum_xpass / passes_attempted]
  } else {
    passing <- data.table::data.table(
      player_id = character(), player_name = character(), team_id = character(),
      passes_attempted = integer(), passes_completed = integer(),
      sum_xpass = numeric(), xpass_overperformance = numeric(), xpass_avg = numeric()
    )
  }

  # --- Minutes from lineups ---
  minutes_df <- lineup_dt[, .(
    minutes = sum(minutes_played, na.rm = TRUE),
    team_name = team_name[1]
  ), by = grp]

  # Defensive: an empty-component fallback (no shots / no passes in the whole
  # SPADL) lacks match_id, which would break the per-match join. Add it back.
  if (by_match) {
    for (cmp in list(shooting, assisting, passing)) {
      if (!"match_id" %in% names(cmp)) cmp[, match_id := character()]
    }
  }

  # --- Merge all (join on player_id + team_id to avoid Cartesian product for transfers) ---
  result <- shooting[minutes_df, on = join_keys]
  result <- assisting[result, on = join_keys]
  result <- passing[result, on = join_keys]
  n_dup <- sum(duplicated(result[, join_keys, with = FALSE]))
  if (n_dup > 0) {
    cli::cli_abort("aggregate_player_xmetrics: {n_dup} duplicate {.val {join_keys}} row{?s} after the merges (R043 fan-out).")
  }

  # Drop duplicate player_name columns from data.table joins
  i_cols <- grep("^i\\.", names(result), value = TRUE)
  if (length(i_cols) > 0) result[, (i_cols) := NULL]
  # The surviving player_name comes from the outermost table (passing), which
  # is NA for a player with no passes; take it from the one-name map instead.
  if (nrow(canon) > 0) result[canon, player_name := i.canon_name, on = "player_id"]

  # Fill NAs with 0
  # NOTE: the xGOT decomposition columns (xgot/placement_added/xgot_placement/
  # targeting) are deliberately NOT in this NA->0 fill — for them a 0 is a
  # meaningful value ("placed exactly at xG"), so a player with no xGOT data
  # must stay NA, not be imputed to 0 (CLAUDE.md no-silent-impute rule). Only
  # the coverage count n_xgot_shots is filled (0 = genuinely no such shots).
  num_cols <- c("shots", "shots_on_target", "goals", "penalty_goals", "npgoals",
                "xg", "npxg", "key_passes", "assists", "xa",
                "passes_attempted", "passes_completed", "sum_xpass",
                "xpass_overperformance", "xpass_avg", "n_xgot_shots")
  for (col in num_cols) {
    if (col %in% names(result)) {
      data.table::set(result, which(is.na(result[[col]])), col, 0)
    }
  }

  # --- Chain stats (optional, only if chain_id exists in SPADL) ---
  if ("chain_id" %in% names(dt)) {
    # data.table rejects an inline if/else in `by=`; assign the keys first.
    chain_grp <- if (by_match) c("player_id", "team_id", "match_id")
                 else c("player_id", "team_id")
    chain_src <- dt
    # Chain twin of the shooter own-goal exclusion above: the OG action
    # carries the CONCEDING side's team_id, so its chain is a possession
    # artifact of the team it hurt. Drop the OG rows and strip the chain's
    # "goal" outcome so chain_goals/successful_chains/chain_xg (SPM input
    # features via 05_spm.R) don't credit a concession as chain production.
    if ("is_own_goal" %in% names(chain_src)) {
      og_rows <- chain_src$is_own_goal %in% TRUE
      if (any(og_rows)) {
        og_chain_keys <- unique(paste(chain_src$match_id, chain_src$chain_id)[og_rows])
        chain_src <- chain_src[!og_rows]
        chain_src[paste(match_id, chain_id) %in% og_chain_keys & chain_outcome == "goal",
                  chain_outcome := "own_goal"]
      }
    }
    chain_dt <- chain_src[, .(
      chains_involved = data.table::uniqueN(paste(match_id, chain_id)),
      chain_actions = .N,
      successful_chains = data.table::uniqueN(paste(match_id, chain_id)[
        chain_outcome %in% c("shot", "goal")]),
      chain_goals = data.table::uniqueN(paste(match_id, chain_id)[
        chain_outcome == "goal"]),
      chain_starts = sum(action_in_chain == 1L, na.rm = TRUE),
      chain_xg = sum(xg[action_type == "shot"], na.rm = TRUE)
    ), by = chain_grp]

    result <- chain_dt[result, on = join_keys]

    # Fill NAs with 0 for players with no chain data
    chain_cols <- c("chains_involved", "chain_actions", "successful_chains",
                    "chain_goals", "chain_starts", "chain_xg")
    for (col in chain_cols) {
      if (col %in% names(result)) {
        data.table::set(result, which(is.na(result[[col]])), col, 0)
      }
    }
  }

  # --- Derived stats ---
  # Per-90 forms keep these on the same scale as the box-score *_p90 features the
  # PSR/PSV model trains on (PSV's scale_to_minutes restores additivity at output).
  result[, `:=`(
    goals_minus_xg = goals - xg,
    xg_per90 = round(xg / minutes * 90, 2),
    npxg_per90 = round(npxg / minutes * 90, 2),
    xa_per90 = round(xa / minutes * 90, 2),
    xpass_overperformance_per90 = round(xpass_overperformance / minutes * 90, 2),
    # Finishing over-performance (volume of goals above xG), per-90
    npg_minus_npxg_per90 = round(npg_minus_npxg / minutes * 90, 3),
    ibox_g_minus_xg_per90 = round(ibox_g_minus_xg / minutes * 90, 3),
    obox_g_minus_xg_per90 = round(obox_g_minus_xg / minutes * 90, 3)
  )]

  # xGOT-derived (only if the columns were produced upstream)
  if ("placement_added" %in% names(result)) {
    result[, `:=`(
      # keeper/luck residual, over the matches whose xGOT is defined
      goals_minus_xgot = if ("xgot_goals" %in% names(result)) xgot_goals - xgot else goals - xgot,
      placement_added_per90 = round(placement_added /
        (if ("placement_added_minutes" %in% names(result)) placement_added_minutes else minutes) * 90, 3)
    )]
    data.table::set(result, which(is.infinite(result[["placement_added_per90"]]) |
                                  is.nan(result[["placement_added_per90"]])),
                    "placement_added_per90", 0)
  }

  # Chain derived stats (only if chain data present)
  if ("chains_involved" %in% names(result)) {
    result[, `:=`(
      chain_shot_pct = round(successful_chains / chains_involved * 100, 1),
      chain_goal_pct = round(chain_goals / chains_involved * 100, 1),
      avg_actions_per_chain = round(chain_actions / chains_involved, 1),
      chains_p90 = round(chains_involved / minutes * 90, 1)
    )]
    # Handle NaN/Inf from 0-chain players
    chain_derived <- c("chain_shot_pct", "chain_goal_pct",
                       "avg_actions_per_chain", "chains_p90")
    for (col in chain_derived) {
      data.table::set(result,
                      which(is.infinite(result[[col]]) | is.nan(result[[col]])),
                      col, 0)
    }
  }

  # Handle Inf/NaN from 0-minute players
  inf_cols <- c("xg_per90", "xa_per90", "xpass_overperformance_per90")
  for (col in inf_cols) {
    data.table::set(result, which(is.infinite(result[[col]]) | is.nan(result[[col]])), col, 0)
  }

  # Filter by min_minutes

  # --- Keeper shot-stopping (GSAA = expected goals faced - goals conceded) ---
  # Cross-team: opponent shots are attributed to the conceding team's keeper.
  # Replaces save_percentage (a scale-free ratio) with a volume-correct value.
  #
  # LOUD whenever the GK columns don't land, not just when an exception was
  # thrown. This used to be `error = function(e) NULL` with no warning: a broken
  # GSAA computation dropped gsaa/gsaa_per90/xgot_faced/goals_conceded from the
  # output ENTIRELY, and the only downstream signal was a memoized .get_col()
  # warning buried in a 40-minute log. The GK PSR/PSV sub-model is built on
  # gsaa_per90 -- losing it silently scores every keeper with no shot-stopping
  # credit at all.
  #
  # The warning deliberately does NOT live in the error handler. Most of the
  # ways this returns nothing are ordinary control flow, not exceptions:
  # .compute_keeper_gsaa() has six `return(NULL)` early exits (missing
  # spadl/lineup columns, no shots, no conceding-team match, no keepers in
  # lineups, no matched keeper-matches). Warning only on `error` left every one
  # of those producing the identical silent column-drop this guard exists to
  # catch -- the rare path was covered and the common ones weren't. So the
  # warning is gated on "the join block did not run", whatever the cause.
  gsaa_err <- NULL
  gsaa <- tryCatch(
    .compute_keeper_gsaa(spadl, lineup_dt, by_match = by_match),
    error = function(e) { gsaa_err <<- conditionMessage(e); NULL }
  )
  if (is.null(gsaa) || nrow(gsaa) == 0) {
    why <- if (!is.null(gsaa_err)) {
      paste0("it errored: ", gsaa_err)
    } else {
      paste0("it returned no rows -- a precondition failed (spadl missing ",
             "match_id/team_id/action_type/result, lineups missing position/",
             "minutes_played, no shots, or no goalkeepers with minutes)")
    }
    cli::cli_warn(c(
      "Keeper GSAA unavailable: {why}",
      "!" = "gsaa/gsaa_per90/xgot_faced/goals_conceded are ABSENT from the output.",
      "i" = "The GK PSR/PSV sub-model reads gsaa_per90 -- keepers will score
             without shot-stopping credit until this is fixed."
    ))
  }
  if (!is.null(gsaa) && nrow(gsaa) > 0) {
    gk_cols <- intersect(c("gsaa", "gsaa_per90", "xgot_faced", "goals_conceded",
                           "gsaa_minutes"),
                         names(gsaa))
    result <- gsaa[, c(join_keys, gk_cols), with = FALSE][result, on = join_keys]

    # Fill 0 for OUTFIELD players only. An outfielder faces no shots, so 0 GSAA
    # is the true value. A KEEPER missing from the gsaa table is a different
    # thing entirely -- 0 there is a fabricated "exactly league-average
    # shot-stopping" rating, which is silent imputation of the kind that hides
    # an upstream gap behind a plausible number. Leave those NA so the gap
    # surfaces instead of scoring as average.
    #
    # Keeper identity comes from the LINEUPS, not from `result`: `result` is a
    # per-player aggregate with no position column, so .detect_gk_rows() would
    # return all-FALSE here and the split would be inert. Same GK predicate
    # .compute_keeper_gsaa() uses, so the two agree by construction. When
    # lineups carry no position at all, gk_ids is empty and every row is
    # filled -- exactly the old behaviour, no regression.
    lu_gk <- data.table::as.data.table(lineup_dt)
    gk_ids <- if (all(c("position", "minutes_played", "player_id") %in% names(lu_gk))) {
      unique(lu_gk[grepl("GK|Goalkeeper", position, ignore.case = TRUE) &
                     !is.na(minutes_played) & minutes_played > 0, player_id])
    } else character(0)

    # A substitute keeper reads "Substitute" in the lineup, so the position
    # test above misses him; every keeper .compute_keeper_gsaa() credited counts.
    gk_ids <- union(gk_ids, gsaa$player_id)
    is_gk_row <- result$player_id %in% gk_ids
    outfield_idx <- which(!is_gk_row)
    for (col in gk_cols) {
      data.table::set(result, intersect(outfield_idx, which(is.na(result[[col]]))),
                      col, 0)
    }
    n_gk_missing <- sum(is_gk_row & is.na(result[[gk_cols[1]]]))
    if (n_gk_missing > 0) {
      cli::cli_warn(c(
        "{n_gk_missing} goalkeeper row{?s} {?has/have} no GSAA record -- left as NA.",
        "i" = "NA (not 0) so a missing keeper isn't scored as league-average
               shot-stopping. Check the lineup/event join if this is unexpected."
      ))
    }
  }

  if (min_minutes > 0) {
    result <- result[minutes >= min_minutes]
  }

  # Sort by minutes
  data.table::setorder(result, -minutes)

  cli::cli_alert_success("Aggregated xmetrics for {nrow(result)} players")

  as.data.frame(result)
}


#' Compute keeper shot-stopping (GSAA) from SPADL + lineups
#'
#' Goals Saved Above Average = expected goals faced - goals conceded, attributed
#' to the keeper who was in goal when each shot was taken. "Expected goals
#' faced" uses post-shot xGOT when available (what the keeper actually had to
#' stop), else pre-shot xG. Positive = saved more than expected. Replaces the
#' scale-free save_percentage.
#'
#' Each conceded shot goes to the keeper on the pitch at its time, from his
#' on-pitch span (kick-off, or `sub_on_minute`, to `sub_off_minute`; a red card
#' with no off-minute ends the span at `start + minutes_played` when another
#' keeper played). A keeper who came off the bench has `position = "Substitute"`
#' in the lineup, so he is recognised by keeper-only events (Opta types 11, 41,
#' 52, 53, 54, 59), by being a keeper in the rest of the lineups, or by being
#' the single substitute who came on at the minute a keeper went off; a keeper
#' who goes off with no identifiable replacement triggers a warning naming the
#' match, and the later shots stay with the starter. Without
#' `time_seconds` on the shots, or where no identified keeper's span covers a
#' shot, the shot falls back to the team-match's keeper with most minutes (the
#' old one-keeper-per-match rule).
#'
#' @param spadl SPADL actions with xg (and optionally xgot), result, team_id.
#'   `time_seconds` (match clock) and `period_id` place each shot in a keeper's
#'   span; `player_id` plus `action_type`/`opta_type_id` find substitute keepers.
#' @param lineups Lineups with position, team_id, match_id, minutes_played, and
#'   `sub_on_minute` / `sub_off_minute` for the spans.
#' @param by_match Logical. One row per keeper-match if TRUE, else per keeper.
#' @return data.table keyed by `player_id` + `team_id` (and `match_id` when
#'   `by_match = TRUE`) with gsaa, gsaa_per90, xgot_faced, goals_conceded; or
#'   NULL if not computable.
#' @keywords internal
.compute_keeper_gsaa <- function(spadl, lineups, by_match = FALSE) {
  dt <- data.table::as.data.table(spadl)
  lu <- data.table::as.data.table(lineups)
  if (!all(c("match_id", "team_id", "action_type", "result") %in% names(dt))) return(NULL)
  if (!all(c("position", "minutes_played", "player_id") %in% names(lu))) return(NULL)

  shots <- dt[action_type == "shot"]
  if (nrow(shots) == 0) return(NULL)
  has_xgot <- "xgot" %in% names(shots)
  has_og <- "is_own_goal" %in% names(shots)
  has_time <- "time_seconds" %in% names(shots)

  match_teams <- unique(lu[!is.na(team_id), .(match_id, team_id)])
  st <- shots[, .(
    match_id, shooter_team = team_id, xg = xg,
    xgot = if (has_xgot) xgot else NA_real_,
    is_goal = result == "success",
    is_own_goal = if (has_og) is_own_goal %in% TRUE else FALSE,
    t_min = if (has_time) suppressWarnings(as.numeric(time_seconds)) / 60 else NA_real_,
    period = if ("period_id" %in% names(shots)) suppressWarnings(as.integer(period_id)) else NA_integer_
  )]
  # Own goals are logged with team_id = the own-scorer's team, which is
  # already the CONCEDING side (unlike a normal shot, where team_id is the
  # attacking side and the OTHER team concedes). Flip which team an own-goal
  # shot is attached to so GSAA lands on the keeper who actually faced it,
  # mirroring the own-goal flip in wp_model.R's
  # .build_match_results_from_events().
  conc <- match_teams[st, on = "match_id", allow.cartesian = TRUE]
  conc <- conc[!is.na(team_id) & data.table::fifelse(
    is_own_goal, team_id == shooter_team, team_id != shooter_team
  )]
  if (nrow(conc) == 0) return(NULL)

  # Keepers per (match_id, team_id), each with an on-pitch span in match minutes.
  num <- function(v) suppressWarnings(as.numeric(v))
  gk_pat <- "GK|Goalkeeper"
  lk <- lu[!is.na(team_id) & !is.na(minutes_played) & num(minutes_played) > 0]
  lk <- unique(lk, by = c("match_id", "team_id", "player_id"))
  if (nrow(lk) == 0) return(NULL)
  lk[, `:=`(
    mins = num(minutes_played),
    on = if ("sub_on_minute" %in% names(lk)) num(sub_on_minute) else NA_real_,
    off = if ("sub_off_minute" %in% names(lk)) num(sub_off_minute) else NA_real_
  )]
  lk[, is_keeper := grepl(gk_pat, position, ignore.case = TRUE)]
  # A keeper who came off the bench reads "Substitute" in the lineup, so his
  # own position cannot say. Two evidence sources: he is a keeper in the other
  # lineup rows, or he made a keeper-only action (types 11/41/52/53/54/59) in
  # this match. Only rows with no real position are re-examined.
  no_pos <- is.na(lk$position) | lk$position %in% c("Substitute", "")
  if (any(no_pos)) {
    real <- lu[!is.na(position) & !position %in% c("Substitute", "")]
    gk_career <- real[, .(share = mean(grepl(gk_pat, position, ignore.case = TRUE))),
                      by = player_id][share > 0.5, player_id]
    kact <- NULL
    if ("player_id" %in% names(dt)) {
      is_kact <- dt$action_type %in% c("keeper_claim", "keeper_punch", "keeper_pick_up")
      if ("opta_type_id" %in% names(dt)) {
        # Note: 53L/59L are dropped upstream in OPTA_NON_GAMEPLAY_TYPES; kept here
        # for raw-event callers while is_sweeper_keeper carries type 59 on SPADL.
        is_kact <- is_kact | dt$opta_type_id %in% c(11L, 41L, 52L, 53L, 54L, 59L)
      }
      if ("is_sweeper_keeper" %in% names(dt)) {
        is_kact <- is_kact | (dt$is_sweeper_keeper %in% TRUE)
      }
      kact <- unique(paste(dt$match_id[is_kact], dt$player_id[is_kact]))
    }
    lk[, is_keeper := is_keeper | (no_pos & (
      player_id %in% gk_career | paste(match_id, player_id) %in% kact))]
  }
  # Substitution data, for a bench keeper with no keeper actions and no keeper
  # rows elsewhere: when a keeper goes off at minute M, the one substitute who
  # came on at M is his replacement (same rule epv_net_goals.R uses for the
  # keeper of a goal). Two or more substitutes at M cannot be told apart, so
  # nobody is named and the match is reported below, never guessed.
  unresolved <- data.table::data.table(match_id = character(), team_id = character())
  for (pass in 1:3) {
    gone <- unique(lk[is_keeper %in% TRUE & !is.na(off) & off > 0,
                      .(match_id, team_id, m = off)])
    if (nrow(gone) == 0) break
    cover <- lk[is_keeper %in% TRUE & !is.na(on) & on > 0, .(match_id, team_id, m = on)]
    gone <- gone[!cover, on = c("match_id", "team_id", "m")]
    if (nrow(gone) == 0) break
    cand <- merge(
      lk[!(is_keeper %in% TRUE) & !is.na(on) & on > 0,
         .(match_id, team_id, player_id, m = on)],
      gone, by = c("match_id", "team_id", "m"))
    one <- cand[, if (.N == 1L) .SD, by = .(match_id, team_id, m)]
    unresolved <- unique(gone[, .(match_id, team_id)])
    if (nrow(one) == 0) break
    lk[one, is_keeper := TRUE, on = c("match_id", "team_id", "player_id")]
    unresolved <- unique(gone[!one, on = c("match_id", "team_id", "m")][, .(match_id, team_id)])
  }
  # A keeper who went off with no identifiable replacement: the shots after the
  # change fall back to the starter (the pre-fix behaviour), so say so.
  if (nrow(unresolved) > 0L) {
    ids <- unique(as.character(unresolved$match_id))
    cli::cli_warn(c(
      "{length(ids)} match{?es} had a keeper substituted off with no identifiable replacement keeper: {.val {utils::head(ids, 10)}}{if (length(ids) > 10) ' ...'}",
      "i" = "Shots after the change are credited to the starting keeper, as before.",
      "i" = "The replacement was not listed as a keeper, made no keeper-only action, and is not the single substitute who came on at that minute."
    ))
  }
  lk <- lk[is_keeper %in% TRUE]
  if (nrow(lk) == 0) return(NULL)
  lk[, start := data.table::fifelse(!is.na(on) & on > 0, on, 0)]
  lk[, n_gk := .N, by = .(match_id, team_id)]
  # A red card leaves off == 0 ("not substituted"), so it ends the span at
  # start + minutes -- but only when another keeper played, else nobody takes
  # the shots after it and the span runs on.
  lk[, end := data.table::fcase(
    !is.na(off) & off > 0, off,
    n_gk > 1L & start + mins < 85, start + mins,
    default = Inf)]
  data.table::setorder(lk, match_id, team_id, -mins)

  # Credit each shot to the keeper on the pitch when it was taken.
  conc[, .rid := .I]
  conc[, player_id := NA_character_]
  if (has_time && any(!is.na(conc$t_min))) {
    cand <- merge(conc[!is.na(t_min), .(.rid, match_id, team_id, t_min, period)],
                  lk[, .(match_id, team_id, kid = as.character(player_id), mins, start, end)],
                  by = c("match_id", "team_id"), allow.cartesian = TRUE)
    cand <- cand[(start <= 0 | .gk_after_minute(start, t_min, period)) &
                   (is.infinite(end) | !.gk_after_minute(end, t_min, period))]
    data.table::setorder(cand, .rid, -mins)
    cand <- cand[, .(kid = kid[1L]), by = .rid]
    conc[cand, player_id := i.kid, on = ".rid"]
  }
  primary <- lk[, .(pid = as.character(player_id[1L])), by = .(match_id, team_id)]
  conc[primary, player_id := data.table::fcoalesce(player_id, i.pid),
       on = c("match_id", "team_id")]

  # An unscored shot (xgot NA, own goals aside -- those are NA by design) is an
  # on-target shot with no goalmouth coords, or one that never matched the
  # shot-event table. Its goal still counts in goals_conceded but its expected
  # value is unknown, so exp_faced for that keeper-match is incomplete.
  # Off-target shots carry xgot = 0 and used to make n_xgot > 0 even when every
  # on-target shot was unscored, giving gsaa = -goals_conceded (review R013).
  # Such matches get NA gsaa (never imputed, never a fake zero).
  conc[, unscored := if (has_xgot) is.na(xgot) & !is_own_goal else FALSE]
  conceded <- conc[!is.na(player_id), .(
    xg_faced = sum(xg, na.rm = TRUE),
    xgot_faced = sum(xgot, na.rm = TRUE),
    goals_conceded = sum(is_goal, na.rm = TRUE),
    n_xgot = sum(!is.na(xgot)),
    n_unscored = sum(unscored)
  ), by = .(match_id, team_id, player_id)]

  # One row per keeper in every team-match that faced a shot, so a keeper who
  # played but faced nothing reads 0 expected / 0 conceded, not missing.
  base <- lk[unique(conc[, .(match_id, team_id)]), on = c("match_id", "team_id"), nomatch = NULL][
    , .(match_id, team_id, player_id = as.character(player_id), gk_minutes = mins)]
  km <- conceded[base, on = c("match_id", "team_id", "player_id")]
  for (col in c("xg_faced", "xgot_faced", "goals_conceded", "n_xgot", "n_unscored")) {
    data.table::set(km, which(is.na(km[[col]])), col, 0)
  }
  # expected goals faced: post-shot xGOT if any defined, else pre-shot xG;
  # NA where any non-own-goal shot's xGOT is unknown.
  km[, exp_faced := data.table::fifelse(n_xgot > 0L, xgot_faced, xg_faced)]
  km[n_unscored > 0L, exp_faced := NA_real_]
  km[, gsaa := exp_faced - goals_conceded]
  n_na <- sum(is.na(km$gsaa))
  if (n_na > 0L) {
    cli::cli_alert_warning(
      "{n_na}/{nrow(km)} keeper-match{?es} have shots with unknown xGOT (no goalmouth coords): GSAA left NA, excluded from keeper totals")
  }
  if (nrow(km) == 0) return(NULL)

  if (by_match) {
    km[, gsaa_per90 := round(gsaa / pmax(gk_minutes, 1) * 90, 3)]
    km[, gsaa_minutes := data.table::fifelse(is.na(gsaa), 0, as.numeric(gk_minutes))]
    km[, .(player_id, team_id, match_id, gsaa,
           gsaa_per90, xgot_faced = exp_faced, goals_conceded, gsaa_minutes)]
  } else {
    # Totals over matches with a defined gsaa only (minutes too, so per90 is
    # not diluted by excluded matches); all-excluded -> NA, not a fake 0.
    km[, .(gsaa = if (all(is.na(gsaa))) NA_real_ else sum(gsaa, na.rm = TRUE),
           xgot_faced = if (all(is.na(exp_faced))) NA_real_ else sum(exp_faced, na.rm = TRUE),
           goals_conceded = sum(goals_conceded, na.rm = TRUE),
           gsaa_minutes = sum(gk_minutes[!is.na(gsaa)]),
           gsaa_per90 = if (all(is.na(gsaa))) NA_real_ else
             round(sum(gsaa, na.rm = TRUE) /
                   pmax(sum(gk_minutes[!is.na(gsaa)]), 1) * 90, 3)),
       by = .(player_id, team_id)]
  }
}


# Is a shot at match minute `t` (period `p`) strictly after a keeper change at
# minute `m`? A change at minute m leaves shots at minute m with the outgoing
# keeper, except at a period break: Opta stamps a half-time change 45 and the
# second half starts at minute 45 too, so a period-2 shot at 45 belongs to the
# incoming keeper (likewise 90 / 105 into extra time). Stoppage-time shots carry
# minutes past their period's end (47' in period 1), so they are capped at it --
# else every half-time change would hand first-half stoppage shots to the
# incoming keeper. Shootout shots (period 5) come after every change.
.gk_after_minute <- function(m, t, p) {
  p <- data.table::fifelse(is.na(p), 1L, p)
  pc <- pmin(p, 4L)
  te <- data.table::fifelse(p >= 5L, Inf, pmin(t, c(45, 90, 105, 120)[pc]))
  te > m | (te == m & p >= 2L & p <= 4L & m == c(0, 45, 90, 105)[pc])
}


#' Extract Shots from xG-Scored SPADL for Splint Pipeline
#'
#' Extracts shot rows from SPADL data that has been scored with xG predictions,
#' and formats them for the splint creation pipeline. This bridges the xMetrics
#' infrastructure (SPADL + xG model) with the RAPM/splint pipeline.
#'
#' @param spadl SPADL actions data frame with \code{xg} and \code{is_penalty} columns
#'   (from \code{add_xg_to_spadl()} and penalty detection).
#' @param lineups Lineup data from \code{load_opta_lineups()} for team_name mapping.
#'
#' @return Data frame with one row per shot containing:
#'   \itemize{
#'     \item match_id, minute, team, player_id, player_name
#'     \item xg: Model-predicted xG (penalties overridden to \code{PENALTY_XG})
#'     \item is_goal: Whether the shot resulted in a goal
#'     \item is_penalty: Whether the shot was a penalty
#'   }
#'
#' @keywords internal
extract_shots_from_spadl <- function(spadl, lineups) {
  if (is.null(spadl) || nrow(spadl) == 0) {
    cli::cli_warn("No SPADL actions provided")
    return(data.frame(
      match_id = character(0), minute = numeric(0), team = character(0),
      player_id = character(0), player_name = character(0),
      xg = numeric(0), is_goal = logical(0), is_penalty = logical(0)
    ))
  }

  # Filter to shots only

  shots <- spadl[spadl$action_type == "shot", ]

  if (nrow(shots) == 0) {
    cli::cli_warn("No shots found in SPADL data")
    return(data.frame(
      match_id = character(0), minute = numeric(0), team = character(0),
      player_id = character(0), player_name = character(0),
      xg = numeric(0), is_goal = logical(0), is_penalty = logical(0)
    ))
  }

  # Build team_id -> team_name lookup from lineups
  if (!is.null(lineups) && "team_name" %in% names(lineups) && "team_id" %in% names(lineups)) {
    team_lookup <- unique(lineups[, c("team_id", "team_name")])
    team_lookup <- stats::setNames(team_lookup$team_name, as.character(team_lookup$team_id))
  } else {
    team_lookup <- NULL
  }

  # Map team_id to team_name
  team_names <- if (!is.null(team_lookup)) {
    unname(team_lookup[as.character(shots$team_id)])
  } else {
    as.character(shots$team_id)
  }

  # Handle is_penalty column
  is_pen <- if ("is_penalty" %in% names(shots)) {
    as.logical(shots$is_penalty)
  } else {
    rep(FALSE, nrow(shots))
  }

  result <- data.frame(
    match_id = shots$match_id,
    minute = floor(shots$time_seconds / 60),
    team = team_names,
    player_id = shots$player_id,
    player_name = shots$player_name,
    xg = shots$xg,
    is_goal = shots$result == "success",
    is_penalty = is_pen
  )
  # Exact time and period, so splint creation can place each shot on the
  # continuous match clock (review R009); `minute` stays for older callers.
  result$time_min <- shots$time_seconds / 60
  if ("period_id" %in% names(shots)) result$period_id <- as.integer(shots$period_id)

  cli::cli_alert_success(
    "Extracted {nrow(result)} shots from SPADL (mean xG: {round(mean(result$xg, na.rm = TRUE), 3)})"
  )

  result
}
