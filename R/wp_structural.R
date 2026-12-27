# Structural (home-frame) win probability model (panna#273).
#
# The published WP model (train_wp_model()) predicts P(possession team wins) and,
# because teams that keep the ball are mostly the better teams, learned to pay
# 6-8 points of win chance for simply having the ball at 0-0. Every turnover then
# swings that premium between the teams, so a goal ends up worth ~6 lost passes.
#
# The structural model instead predicts H = P(home wins, draw = 0.5) from the
# scoreboard (home score margin, time remaining, stoppage time, red cards, half,
# extra time) plus the pre-match team-strength gap (Elo, home minus away).
# Optionally it also sees who has the ball (`use_possession = TRUE`), which with
# strength in the model measures what possession is worth NET of team quality.
# The possession team's win chance is H (home) or 1 - H (away), and live threat
# enters as the chance of the next goal: (1 - e) * H(margin) + e * H(margin + 1),
# with smooth stoppage-time damping past 90:00 so full half-horizon EPV does not
# overstate comeback probability deep in added time.
#
# A 3-way companion (train_wp_structural_3way / predict_wp_structural_3way) fits
# (P_A, P_D, P_H) via multi:softprob for exact 3-1-0 league expected points
# (3*P_H + P_D) and neutral win-probability collapse (P_H + 0.5*P_D).

.WP_STRUCTURAL_BASE <- c("time_remaining", "stoppage_seconds", "m_home", "red_home",
                         "is_second_half", "is_extra_time", "elo_diff")
# Team-strength inputs: zeroed for the team-agnostic view. A new strength input
# (a lineup rating, pre-match goal expectation, or 3-way prior) must be added
# here too, or the agnostic view quietly keeps it.
.WP_STRENGTH_FEATURES <- c("elo_diff", "xi_diff", "pred_gd",
                           "pre_p_home", "pre_p_draw", "pre_p_away",
                           "pre_lambda_home", "pre_lambda_away")

# Seconds elapsed past regulation/half boundary (45:00 in H1, 90:00 in H2,
# 105:00 in ET1, 120:00 in ET2). Falls back to 0 when timestamps are absent
# (e.g. minimal synthetic probe rows).
.wp_stoppage_seconds <- function(dt) {
  n <- nrow(dt)
  if ("stoppage_seconds" %in% names(dt)) {
    s <- suppressWarnings(as.numeric(dt$stoppage_seconds))
    s[!is.finite(s) | s < 0] <- 0
    return(s)
  }
  if ("time_seconds" %in% names(dt)) {
    ts <- suppressWarnings(as.numeric(dt$time_seconds))
    if ("period_id" %in% names(dt)) {
      pid <- suppressWarnings(as.integer(dt$period_id))
      s <- data.table::fcase(
        pid == 1L, pmax(0, ts - 2700),
        pid == 2L, pmax(0, ts - 5400),
        pid == 3L, pmax(0, ts - 6300),
        pid == 4L, pmax(0, ts - 7200),
        default = 0
      )
    } else if ("is_second_half" %in% names(dt)) {
      s <- data.table::fifelse(dt$is_second_half == 1L, pmax(0, ts - 5400), pmax(0, ts - 2700))
    } else {
      s <- pmax(0, ts - 5400)
    }
    s[!is.finite(s) | s < 0] <- 0
    return(s)
  }
  rep(0, n)
}

# End-of-match stoppage seconds (past 90:00 in H2 or past 120:00 in ET2), used
# to smoothly damp half-horizon EPV mixture as the final whistle approaches.
.wp_end_stoppage_seconds <- function(dt, stop_sec = NULL) {
  if (is.null(stop_sec)) stop_sec <- .wp_stoppage_seconds(dt)
  if ("period_id" %in% names(dt)) {
    pid <- suppressWarnings(as.integer(dt$period_id))
    return(data.table::fifelse(pid %in% c(2L, 4L), stop_sec, 0))
  }
  if (all(c("is_second_half", "time_remaining") %in% names(dt))) {
    return(data.table::fifelse(dt$is_second_half == 1L & dt$time_remaining <= 0, stop_sec, 0))
  }
  rep(0, nrow(dt))
}

# Smoothly damp half-horizon EPV in 90+ stoppage time.
.wp_damp_epv <- function(e, stop_end, tau) {
  if (is.null(tau) || !is.finite(tau) || tau <= 0) return(e)
  e * exp(-pmax(stop_end, 0) / tau)
}

# Solve 1D logit intercept shift so weighted mean(plogis(qlogis(p) + d)) == target.
.wp_fit_logit_offset <- function(p, target, w = NULL) {
  p <- pmin(pmax(as.numeric(p), 1e-6), 1 - 1e-6)
  lp <- stats::qlogis(p)
  if (is.null(w)) w <- rep(1, length(p))
  w <- as.numeric(w)
  ok <- is.finite(lp) & is.finite(w) & w > 0
  if (!any(ok) || !is.finite(target) || target <= 1e-6 || target >= 1 - 1e-6) return(0)
  lp <- lp[ok]; w <- w[ok]; wsum <- sum(w)
  fn <- function(d) sum(w * stats::plogis(lp + d)) / wsum - target
  if (abs(fn(0)) < 1e-9) return(0)
  if (fn(-5) * fn(5) > 0) return(0)
  stats::uniroot(fn, interval = c(-5, 5), tol = 1e-9)$root
}

# Solve 3-class log-probability shift (0, d_D, d_H) so weighted mean class
# probabilities match target_props = c(p_A, p_D, p_H).
.wp_fit_multiclass_offset <- function(P, target_props, w = NULL, max_iter = 50L) {
  P <- pmax(as.matrix(P), 1e-9)
  P <- P / rowSums(P)
  if (is.null(w)) w <- rep(1, nrow(P))
  w <- as.numeric(w)
  ok <- is.finite(w) & w > 0 & apply(P, 1L, function(r) all(is.finite(r)))
  if (!any(ok) || any(!is.finite(target_props)) || any(target_props <= 1e-6)) {
    return(c(0, 0, 0))
  }
  lp <- log(P[ok, , drop = FALSE])
  w <- w[ok] / sum(w[ok])
  d <- c(0, 0, 0)
  for (it in seq_len(max_iter)) {
    z <- sweep(lp, 2L, d, "+")
    z <- z - apply(z, 1L, max)
    ez <- exp(z)
    Q <- ez / rowSums(ez)
    cur <- as.numeric(crossprod(w, Q))
    if (max(abs(cur - target_props)) < 1e-8) break
    d <- d + log(pmax(target_props, 1e-9) / pmax(cur, 1e-9))
    d <- d - d[1L]
  }
  d
}

.wp_apply_multiclass_offset <- function(P, offset) {
  if (is.null(offset) || length(offset) != 3L || all(offset == 0)) return(P)
  lp <- log(pmax(P, 1e-9))
  z <- sweep(lp, 2L, offset, "+")
  z <- z - apply(z, 1L, max)
  ez <- exp(z)
  ez / rowSums(ez)
}

#' Join pre-match team strength onto WP features
#'
#' Adds \code{elo_diff} (home Elo minus away Elo, BEFORE the match) to the rows
#' of \code{wp_features} by \code{match_id}, for \code{\link{train_wp_structural}}
#' and the structural branch of \code{\link{predict_wp}}. Rows whose match has no
#' Elo are reported and, by default, dropped (never filled with 0, which would
#' silently read as "evenly matched").
#'
#' @param wp_features Output of \code{\link{create_wp_features}}.
#' @param match_elo Data frame with \code{match_id} and \code{elo_diff}, or with
#'   \code{home_elo} and \code{away_elo}; e.g. the \code{per_match} element of
#'   \code{\link{compute_match_elos}}, whose values are pre-match.
#' @param min_coverage Abort when fewer than this share of matches get an Elo
#'   (default 0.95).
#' @param drop_missing Drop rows with no Elo (default \code{TRUE}).
#'
#' @return \code{wp_features} as a data.table with an \code{elo_diff} column.
#' @family win probability
#' @export
add_wp_match_elo <- function(wp_features, match_elo, min_coverage = 0.95,
                             drop_missing = TRUE) {
  dt <- data.table::as.data.table(wp_features)
  me <- data.table::as.data.table(match_elo)
  if (!"elo_diff" %in% names(me)) {
    if (!all(c("home_elo", "away_elo") %in% names(me))) {
      cli::cli_abort("{.arg match_elo} needs {.val elo_diff} or {.val home_elo} + {.val away_elo}.")
    }
    me[, elo_diff := home_elo - away_elo]
  }
  me <- unique(me[!is.na(elo_diff), .(match_id, elo_diff)], by = "match_id")
  if ("elo_diff" %in% names(dt)) dt[, elo_diff := NULL]
  dt[me, elo_diff := i.elo_diff, on = "match_id"]
  n_m <- data.table::uniqueN(dt$match_id)
  miss <- unique(dt$match_id[is.na(dt$elo_diff)])
  cov <- if (n_m > 0L) 1 - length(miss) / n_m else 0
  if (length(miss) > 0L) {
    cli::cli_alert_warning("No pre-match Elo for {length(miss)} of {n_m} match{?es} ({round(100 * cov, 1)}% covered){if (drop_missing) '; their rows are dropped' else ''}.")
  }
  if (cov < min_coverage) {
    cli::cli_abort("Pre-match Elo covers only {round(100 * cov, 1)}% of matches (need {round(100 * min_coverage)}%).")
  }
  if (isTRUE(drop_missing)) dt <- dt[!is.na(elo_diff)]
  dt
}

#' Join starting-XI strength onto WP features
#'
#' Adds \code{xi_diff} = home XI strength minus away XI strength. A team's XI
#' strength is 11 x the mean rating of its rated starters, each starter's rating
#' taken from the latest as-of snapshot dated BEFORE match day
#' (\code{snapshot <= match_date - 1}, at most \code{roll_days} old). Use a
#' leak-free as-of rating such as \code{career_panna_asof.parquet} (each monthly
#' snapshot fitted only on matches up to its date); the weekly PSR is NOT
#' leak-free for model evaluation, because its coefficients are fitted on all
#' seasons (panna#273, 2026-11-10). A team with fewer than \code{min_rated}
#' rated starters gets \code{NA}, never 0.
#'
#' @param wp_features Output of \code{\link{create_wp_features}} (needs
#'   \code{match_id}, \code{team_id}, \code{is_home}).
#' @param lineups Lineups with \code{match_id}, \code{team_id},
#'   \code{player_id}, \code{match_date}, \code{is_starter}.
#' @param ratings As-of ratings: \code{player_id}, \code{ref_date} (or
#'   \code{snapshot_date}) and \code{panna} (or \code{rating}).
#' @param roll_days Oldest snapshot accepted, in days (default 62: monthly
#'   snapshots).
#' @param min_rated Fewest rated starters for a team value (default 9).
#'
#' @return \code{wp_features} as a data.table with \code{xi_diff}; attribute
#'   \code{xi_table} holds the per team-match values.
#' @family win probability
#' @export
add_wp_xi_strength <- function(wp_features, lineups, ratings, roll_days = 62L,
                               min_rated = 9L) {
  dt <- data.table::as.data.table(wp_features)
  lu <- data.table::as.data.table(lineups)
  rt <- data.table::as.data.table(ratings)
  dcol <- intersect(c("ref_date", "snapshot_date"), names(rt))[1]
  vcol <- intersect(c("panna", "rating"), names(rt))[1]
  if (is.na(dcol) || is.na(vcol) || !"player_id" %in% names(rt)) {
    cli::cli_abort("{.arg ratings} needs {.val player_id}, a date ({.val ref_date}) and a value ({.val panna}).")
  }
  need_lu <- c("match_id", "team_id", "player_id", "match_date", "is_starter")
  miss <- setdiff(need_lu, names(lu))
  if (length(miss)) cli::cli_abort("{.arg lineups} is missing {.val {miss}}.")
  rt <- rt[!is.na(get(vcol)), .(player_id, snap = as.Date(get(dcol)), r = as.numeric(get(vcol)))]
  # A repeated (player_id, snap) row would join a starter twice and inflate n_rated.
  rt <- unique(rt, by = c("player_id", "snap"))
  data.table::setkey(rt, player_id, snap)
  st <- unique(lu[is_starter %in% TRUE & match_id %in% unique(dt$match_id),
                  .(match_id, team_id, player_id, snap = as.Date(substr(as.character(match_date), 1, 10)) - 1L)])
  j <- rt[st, on = .(player_id, snap), roll = roll_days, .(match_id, team_id, r = x.r)]
  xi <- j[, .(n_starters = .N, n_rated = sum(!is.na(r)), xi = 11 * mean(r, na.rm = TRUE)), by = .(match_id, team_id)]
  xi[n_rated < min_rated, xi := NA_real_]
  home <- dt[is_home == 1L, .(home_team_id = team_id[1]), by = match_id]
  away <- dt[is_home == 0L, .(away_team_id = team_id[1]), by = match_id]
  m <- merge(home, away, by = "match_id", all = TRUE)
  m[xi, xi_home := i.xi, on = .(match_id, home_team_id = team_id)]
  m[xi, xi_away := i.xi, on = .(match_id, away_team_id = team_id)]
  m[, xi_diff := xi_home - xi_away]
  n_na <- m[is.na(xi_diff), .N]
  if (n_na > 0L) {
    cli::cli_alert_warning("No XI strength for {n_na} of {nrow(m)} match{?es} (fewer than {min_rated} rated starters on a side, or no lineup); left NA.")
  }
  if ("xi_diff" %in% names(dt)) dt[, xi_diff := NULL]
  dt[m, xi_diff := i.xi_diff, on = "match_id"]
  data.table::setattr(dt, "xi_table", xi)
  dt
}

# Home-frame model inputs from create_wp_features() output. score_diff and
# red_card_diff are already home frame there (R/wp_model.R).
.wp_structural_frame <- function(dt, extra = character()) {
  need <- c("time_remaining", "score_diff", "red_card_diff", "is_second_half",
            "is_extra_time", "is_home", "elo_diff", extra)
  miss <- setdiff(need, names(dt))
  if (length(miss) > 0L) {
    cli::cli_abort(c("WP features missing {.val {miss}} for the structural model.",
                     "i" = "Build them with {.fn create_wp_features} and join Elo with {.fn add_wp_match_elo}."))
  }
  x <- dt[, .(time_remaining, stoppage_seconds = .wp_stoppage_seconds(dt),
              m_home = as.numeric(score_diff),
              red_home = as.numeric(red_card_diff), is_second_half, is_extra_time,
              elo_diff = as.numeric(elo_diff), home_has_ball = as.integer(is_home == 1L))]
  # Extra inputs pass through as numbers; NA is kept (xgboost learns a direction for missing).
  for (f in extra) data.table::set(x, j = f, value = as.numeric(dt[[f]]))
  x
}

#' Train the structural (home-frame) win probability model
#'
#' Fits \eqn{H} = P(home team wins; draw = 0.5) from home score margin, time
#' remaining, stoppage seconds elapsed past 45:00/90:00, red-card difference,
#' half, extra time and the pre-match Elo gap, optionally plus who has the ball.
#' See \code{\link{predict_wp}} for how \eqn{H} becomes the possession team's
#' win chance, and panna#273 for why. Nrounds is chosen by 5-fold match-grouped
#' CV with early stopping, as in \code{\link{train_wp_model}}.
#'
#' @param wp_features Output of \code{\link{create_wp_features}} with
#'   \code{wp_label}, joined to Elo by \code{\link{add_wp_match_elo}}.
#' @param use_possession Add \code{home_has_ball} as an input (default
#'   \code{TRUE}: the SEP model Pete chose 2026-11-10).
#' @param nrounds,max_depth,eta,nfolds,min_child_weight,early_stopping_rounds,seed
#'   XGBoost / CV settings.
#' @param weight Optional per-row training weights (same length as the rows kept
#'   after dropping NA labels), e.g. to undo row subsampling.
#' @param extra_features Names of further numeric columns in \code{wp_features}
#'   to use as inputs, in the HOME frame or frame-free. No monotone constraint;
#'   NA allowed. Stored on the model, so prediction needs the same columns.
#' @param epv_stoppage_tau Exponential damping time constant (seconds) applied to
#'   the live-threat EPV mixture during end-of-match stoppage time (past 90:00
#'   in H2 or 120:00 in ET2). Default 180 seconds; set \code{Inf} to disable.
#' @param center_agnostic Fit a logit-space intercept shift on training data so
#'   the team-agnostic predictions satisfy \code{mean(p_agn) == mean(y)}
#'   (correcting Jensen's inequality / home-advantage bias when strength inputs
#'   are zeroed). Default \code{TRUE}.
#'
#' @return A list of class \code{panna_wp_structural} with \code{model},
#'   \code{feature_names}, \code{use_possession}, \code{extra_features},
#'   \code{cv_logloss}, \code{optimal_nrounds}, \code{epv_stoppage_tau},
#'   \code{agnostic_logit_offset} and \code{type = "structural"}.
#' @family win probability
#' @export
train_wp_structural <- function(wp_features, use_possession = TRUE,
                                nrounds = 600L, max_depth = 4L, eta = 0.1,
                                nfolds = 5L, min_child_weight = 50L,
                                early_stopping_rounds = 20L, seed = 42L,
                                weight = NULL, extra_features = character(),
                                epv_stoppage_tau = 180,
                                center_agnostic = TRUE) {
  if (!requireNamespace("xgboost", quietly = TRUE)) {
    cli::cli_abort("Package {.pkg xgboost} required for WP model training")
  }
  dt <- data.table::as.data.table(wp_features)
  if (!all(c("wp_label", "match_id") %in% names(dt))) {
    cli::cli_abort("wp_features must contain {.val wp_label} and {.val match_id}.")
  }
  keep <- !is.na(dt$wp_label)
  if (!is.null(weight) && length(weight) != sum(keep)) {
    cli::cli_abort("{.arg weight} has {length(weight)} values for {sum(keep)} labelled rows.")
  }
  dt <- dt[keep]
  extra_features <- as.character(extra_features)
  clash <- intersect(extra_features, c(.WP_STRUCTURAL_BASE, "home_has_ball"))
  if (length(clash)) cli::cli_abort("{.arg extra_features} repeats built-in input{?s} {.val {clash}}.")
  x <- .wp_structural_frame(dt, extra_features)
  feature_names <- c(.WP_STRUCTURAL_BASE, if (isTRUE(use_possession)) "home_has_ball", extra_features)
  # Home frame label: the possession-POV wp_label flipped for away rows.
  y <- data.table::fifelse(dt$is_home == 1L, dt$wp_label, 1 - dt$wp_label)
  # More home goals and a stronger home side must never LOWER the home win chance;
  # more home red cards must never RAISE it. red_home is red_card_diff, home reds
  # minus away reds (R/wp_model.R), so red_home > 0 = HOME down to fewer: -1L.
  mono <- c(time_remaining = 0L, stoppage_seconds = 0L, m_home = 1L, red_home = -1L,
            is_second_half = 0L, is_extra_time = 0L, elo_diff = 1L, home_has_ball = 0L,
            stats::setNames(rep(0L, length(extra_features)), extra_features))[feature_names]
  params <- list(booster = "gbtree", objective = "binary:logistic", eval_metric = "logloss",
                 tree_method = "hist", max_depth = max_depth, eta = eta, subsample = 0.8,
                 colsample_bytree = 0.8, min_child_weight = min_child_weight,
                 monotone_constraints = paste0("(", paste(mono, collapse = ","), ")"))
  dtrain <- xgboost::xgb.DMatrix(as.matrix(x[, ..feature_names]), label = y, weight = weight)
  um <- unique(dt$match_id)
  set.seed(seed)
  fold_of <- stats::setNames(sample(rep(seq_len(nfolds), length.out = length(um))), um)
  row_fold <- fold_of[dt$match_id]
  folds <- lapply(seq_len(nfolds), function(k) which(row_fold == k))
  set.seed(seed)
  cv <- xgboost::xgb.cv(params = params, data = dtrain, nrounds = nrounds, folds = folds,
                        early_stopping_rounds = early_stopping_rounds, verbose = 0)
  ll <- cv$evaluation_log[["test_logloss_mean"]]
  best <- which.min(ll)
  set.seed(seed)
  model <- xgboost::xgb.train(params = params, data = dtrain, nrounds = best, verbose = 0)

  obj <- structure(list(model = model, feature_names = feature_names,
                        use_possession = isTRUE(use_possession),
                        extra_features = extra_features,
                        cv_logloss = min(ll),
                        optimal_nrounds = best,
                        epv_stoppage_tau = epv_stoppage_tau,
                        agnostic_logit_offset = 0,
                        type = "structural"),
                   class = c("panna_wp_structural", "list"))

  if (isTRUE(center_agnostic)) {
    # Calibrate team_agnostic home-frame mean to the training home outcome mean.
    # Zeroing elo_diff/xi_diff inside a nonlinear logistic model with positive
    # home advantage shifts the mean up by ~1.3-1.5 pp via Jensen's inequality.
    y_bar <- if (is.null(weight)) mean(y) else stats::weighted.mean(y, weight)
    if ("epv" %in% names(dt)) {
      p_agn_poss <- predict_wp_structural(obj, dt, team_agnostic = TRUE)
      p_agn_home <- data.table::fifelse(dt$is_home == 1L, p_agn_poss, 1 - p_agn_poss)
    } else {
      x0 <- data.table::copy(x)
      for (f in intersect(.WP_STRENGTH_FEATURES, names(x0))) data.table::set(x0, j = f, value = 0)
      p_agn_home <- stats::predict(model, as.matrix(x0[, ..feature_names]))
    }
    obj$agnostic_logit_offset <- .wp_fit_logit_offset(p_agn_home, y_bar, weight)
  }

  cli::cli_alert_success(
    "Structural WP model ({if (isTRUE(use_possession)) 'with' else 'without'} possession): {nrow(x)} actions, {length(um)} matches, nrounds {best}, CV log loss {round(min(ll), 5)}, agnostic logit offset {round(obj$agnostic_logit_offset, 4)}")
  obj
}

.is_wp_structural <- function(wp_model) identical(wp_model$type, "structural")
.is_wp_structural_3way <- function(wp_model) identical(wp_model$type, "structural_3way")

#' @rdname train_wp_structural
#' @param wp_model A model from \code{train_wp_structural()}.
#' @param team_agnostic Score with every team-strength input set to 0 (the
#'   Elo gap and, when the model has it, the starting-XI gap \code{xi_diff})
#'   with the fitted logit intercept centering applied so \code{mean(p_agn) == mean(y)}.
#' @param return_components If \code{TRUE}, return a list with \code{wp},
#'   \code{p0}, \code{pu}, \code{pd}, and \code{wp_goal_value = pmax(pu - p0, 0)}
#'   instead of a numeric vector. Default \code{FALSE}.
#' @return \code{predict_wp_structural()}: the possession team's win chance per
#'   row, live threat included via the next-goal mixture.
#' @export
predict_wp_structural <- function(wp_model, wp_features, team_agnostic = FALSE,
                                  return_components = FALSE) {
  dt <- data.table::as.data.table(wp_features)
  x <- .wp_structural_frame(dt, as.character(wp_model$extra_features))
  if (isTRUE(team_agnostic)) {
    for (f in intersect(.WP_STRENGTH_FEATURES, names(x))) data.table::set(x, j = f, value = 0)
  }
  fn <- wp_model$feature_names
  sgn <- data.table::fifelse(x$home_has_ball == 1L, 1, -1)
  agn_off <- if (isTRUE(team_agnostic) && !is.null(wp_model$agnostic_logit_offset) &&
                 is.finite(wp_model$agnostic_logit_offset)) {
    wp_model$agnostic_logit_offset
  } else 0
  H_at <- function(add) {
    xx <- data.table::copy(x)[, m_home := m_home + add * sgn]
    h <- stats::predict(wp_model$model, as.matrix(xx[, ..fn]))
    if (agn_off != 0) {
      h <- stats::plogis(stats::qlogis(pmin(pmax(h, 1e-6), 1 - 1e-6)) + agn_off)
    }
    h
  }
  to_poss <- function(h) data.table::fifelse(x$home_has_ball == 1L, h, 1 - h)
  p0 <- to_poss(H_at(0)); pu <- to_poss(H_at(1)); pd <- to_poss(H_at(-1))
  if (!"epv" %in% names(dt)) {
    cli::cli_abort("wp_features has no {.val epv}: the structural model needs live threat.")
  }
  e <- dt$epv
  n_na <- sum(is.na(e))
  if (n_na > 0L) {
    cli::cli_alert_warning("{n_na} row{?s} with NA epv scored on the scoreboard alone (no threat term).")
    e[is.na(e)] <- 0
  }
  stop_end <- .wp_end_stoppage_seconds(dt, stop_sec = x$stoppage_seconds)
  e_eff <- .wp_damp_epv(e, stop_end, wp_model$epv_stoppage_tau)
  # epv is possession-POV: + = possessor more likely to score next, - = conceding.
  p <- ifelse(e_eff >= 0, (1 - e_eff) * p0 + e_eff * pu, (1 + e_eff) * p0 - e_eff * pd)
  p <- pmax(pmin(p, 1), 0)
  if (isTRUE(return_components)) {
    return(list(wp = p, p0 = p0, pu = pu, pd = pd, wp_goal_value = pmax(pu - p0, 0)))
  }
  p
}

#' Train a 3-way (Home / Draw / Away) structural win probability model
#'
#' Fits 3-class outcome probabilities \code{(P_A, P_D, P_H)} using XGBoost
#' \code{multi:softprob} on the same structural home-frame features as
#' \code{\link{train_wp_structural}}. Enables exact 3-1-0 league expected points
#' (\code{3 * P_H + P_D}) and neutral win-probability collapse
#' (\code{P_H + 0.5 * P_D}).
#'
#' @inheritParams train_wp_structural
#' @return A list of class \code{panna_wp_structural_3way} with \code{model},
#'   \code{feature_names}, \code{use_possession}, \code{extra_features},
#'   \code{cv_mlogloss}, \code{optimal_nrounds}, \code{epv_stoppage_tau},
#'   \code{agnostic_log_offset}, and \code{type = "structural_3way"}.
#' @family win probability
#' @export
train_wp_structural_3way <- function(wp_features, use_possession = TRUE,
                                     nrounds = 600L, max_depth = 4L, eta = 0.1,
                                     nfolds = 5L, min_child_weight = 50L,
                                     early_stopping_rounds = 20L, seed = 42L,
                                     weight = NULL, extra_features = character(),
                                     epv_stoppage_tau = 180,
                                     center_agnostic = TRUE) {
  if (!requireNamespace("xgboost", quietly = TRUE)) {
    cli::cli_abort("Package {.pkg xgboost} required for 3-way WP model training")
  }
  dt <- data.table::as.data.table(wp_features)
  if (!all(c("wp_label", "match_id") %in% names(dt))) {
    cli::cli_abort("wp_features must contain {.val wp_label} and {.val match_id}.")
  }
  keep <- !is.na(dt$wp_label)
  if (!is.null(weight) && length(weight) != sum(keep)) {
    cli::cli_abort("{.arg weight} has {length(weight)} values for {sum(keep)} labelled rows.")
  }
  dt <- dt[keep]
  extra_features <- as.character(extra_features)
  clash <- intersect(extra_features, c(.WP_STRUCTURAL_BASE, "home_has_ball"))
  if (length(clash)) cli::cli_abort("{.arg extra_features} repeats built-in input{?s} {.val {clash}}.")
  x <- .wp_structural_frame(dt, extra_features)
  feature_names <- c(.WP_STRUCTURAL_BASE, if (isTRUE(use_possession)) "home_has_ball", extra_features)

  # Home-frame 3-class target: 0 = Away win, 1 = Draw, 2 = Home win.
  y_home <- data.table::fifelse(dt$is_home == 1L, dt$wp_label, 1 - dt$wp_label)
  y_cls <- data.table::fcase(
    y_home < 0.25, 0L,
    y_home > 0.75, 2L,
    default = 1L
  )

  params <- list(booster = "gbtree", objective = "multi:softprob", num_class = 3L,
                 eval_metric = "mlogloss", tree_method = "hist",
                 max_depth = max_depth, eta = eta, subsample = 0.8,
                 colsample_bytree = 0.8, min_child_weight = min_child_weight)
  dtrain <- xgboost::xgb.DMatrix(as.matrix(x[, ..feature_names]), label = y_cls, weight = weight)
  um <- unique(dt$match_id)
  set.seed(seed)
  fold_of <- stats::setNames(sample(rep(seq_len(nfolds), length.out = length(um))), um)
  row_fold <- fold_of[dt$match_id]
  folds <- lapply(seq_len(nfolds), function(k) which(row_fold == k))
  set.seed(seed)
  cv <- xgboost::xgb.cv(params = params, data = dtrain, nrounds = nrounds, folds = folds,
                        early_stopping_rounds = early_stopping_rounds, verbose = 0)
  mll <- cv$evaluation_log[["test_mlogloss_mean"]]
  best <- which.min(mll)
  set.seed(seed)
  model <- xgboost::xgb.train(params = params, data = dtrain, nrounds = best, verbose = 0)

  obj <- structure(list(model = model, feature_names = feature_names,
                        use_possession = isTRUE(use_possession),
                        extra_features = extra_features,
                        cv_mlogloss = min(mll),
                        optimal_nrounds = best,
                        epv_stoppage_tau = epv_stoppage_tau,
                        agnostic_log_offset = c(0, 0, 0),
                        type = "structural_3way"),
                   class = c("panna_wp_structural_3way", "list"))

  if (isTRUE(center_agnostic)) {
    w_eff <- if (is.null(weight)) rep(1, length(y_cls)) else as.numeric(weight)
    w_eff <- w_eff / sum(w_eff)
    target_props <- c(sum(w_eff[y_cls == 0L]), sum(w_eff[y_cls == 1L]), sum(w_eff[y_cls == 2L]))
    if ("epv" %in% names(dt)) {
      pr <- predict_wp_structural_3way(obj, dt, team_agnostic = TRUE)
      P_agn <- cbind(pr$p_away, pr$p_draw, pr$p_home)
    } else {
      x0 <- data.table::copy(x)
      for (f in intersect(.WP_STRENGTH_FEATURES, names(x0))) data.table::set(x0, j = f, value = 0)
      raw <- stats::predict(model, as.matrix(x0[, ..feature_names]))
      P_agn <- if (is.matrix(raw) && ncol(raw) == 3L) raw else matrix(raw, ncol = 3L, byrow = TRUE)
    }
    obj$agnostic_log_offset <- .wp_fit_multiclass_offset(P_agn, target_props, weight)
  }

  cli::cli_alert_success(
    "3-way Structural WP model ({if (isTRUE(use_possession)) 'with' else 'without'} possession): {nrow(x)} actions, {length(um)} matches, nrounds {best}, CV mlogloss {round(min(mll), 5)}")
  obj
}

#' Predict 3-way (Home / Draw / Away) structural win probabilities and expected points
#'
#' Applies the same next-goal EPV mixture and stoppage-time damping as
#' \code{\link{predict_wp_structural}} directly on the 3-outcome simplex
#' \code{(P_A, P_D, P_H)}.
#'
#' @param wp_model A model from \code{\link{train_wp_structural_3way}}.
#' @param wp_features Output of \code{\link{create_wp_features}} with Elo (and
#'   any \code{extra_features}) joined.
#' @param team_agnostic Score with every team-strength input zeroed and the
#'   fitted 3-class intercept centering applied. Default \code{FALSE}.
#'
#' @return A data.table with one row per action: \code{p_home}, \code{p_draw},
#'   \code{p_away} (summing to 1), \code{xpts_home = 3 * p_home + p_draw},
#'   \code{xpts_away = 3 * p_away + p_draw}, \code{wp_home = p_home + 0.5 * p_draw},
#'   and \code{wp} (possession-POV neutral win probability).
#' @family win probability
#' @export
predict_wp_structural_3way <- function(wp_model, wp_features, team_agnostic = FALSE) {
  dt <- data.table::as.data.table(wp_features)
  x <- .wp_structural_frame(dt, as.character(wp_model$extra_features))
  if (isTRUE(team_agnostic)) {
    for (f in intersect(.WP_STRENGTH_FEATURES, names(x))) data.table::set(x, j = f, value = 0)
  }
  fn <- wp_model$feature_names
  sgn <- data.table::fifelse(x$home_has_ball == 1L, 1, -1)
  off <- if (isTRUE(team_agnostic)) wp_model$agnostic_log_offset else NULL
  Q_at <- function(add) {
    xx <- data.table::copy(x)[, m_home := m_home + add * sgn]
    raw <- stats::predict(wp_model$model, as.matrix(xx[, ..fn]))
    P <- if (is.matrix(raw) && ncol(raw) == 3L) raw else matrix(raw, ncol = 3L, byrow = TRUE)
    if (!is.null(off)) P <- .wp_apply_multiclass_offset(P, off)
    P
  }
  Q0 <- Q_at(0); Qu <- Q_at(1); Qd <- Q_at(-1)
  if (!"epv" %in% names(dt)) {
    cli::cli_abort("wp_features has no {.val epv}: the 3-way structural model needs live threat.")
  }
  e <- dt$epv
  n_na <- sum(is.na(e))
  if (n_na > 0L) {
    cli::cli_alert_warning("{n_na} row{?s} with NA epv scored on the scoreboard alone (no threat term).")
    e[is.na(e)] <- 0
  }
  stop_end <- .wp_end_stoppage_seconds(dt, stop_sec = x$stoppage_seconds)
  e_eff <- .wp_damp_epv(e, stop_end, wp_model$epv_stoppage_tau)
  pos <- e_eff >= 0
  w_up <- ifelse(pos, e_eff, 0)
  w_dn <- ifelse(pos, 0, -e_eff)
  w_0  <- 1 - w_up - w_dn
  Q <- Q0 * w_0 + Qu * w_up + Qd * w_dn
  Q <- pmax(Q, 0)
  rs <- rowSums(Q)
  rs[rs <= 0] <- 1
  Q <- Q / rs
  p_away <- Q[, 1L]
  p_draw <- Q[, 2L]
  p_home <- Q[, 3L]
  wp_home <- p_home + 0.5 * p_draw
  wp_poss <- data.table::fifelse(x$home_has_ball == 1L, wp_home, 1 - wp_home)
  data.table::data.table(
    p_home = p_home,
    p_draw = p_draw,
    p_away = p_away,
    xpts_home = 3 * p_home + p_draw,
    xpts_away = 3 * p_away + p_draw,
    wp_home = wp_home,
    wp = wp_poss
  )
}
