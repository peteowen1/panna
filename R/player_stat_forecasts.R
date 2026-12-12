# Next-Game Player Stat Forecast Matchup & Competition Calibration
# ============================================================================
# Causal Bayesian decay skills (estimate_player_skills()) beat raw prior-season
# averages on 11/11 core stats, but raw skill predictions ignore two major
# match-level drivers:
#   1. Team-strength / opponent-Elo matchup (own_elo - opp_elo): correlates
#      r = -0.243 with GK saves_p90 (2.5x stronger than keeper skill), +0.350
#      with passes_accurate_p90, +0.346 with touches_p90, +0.147 with shots_p90,
#      and +0.117 with xg_per90.
#   2. Venue (home/away), starter-vs-sub rate calibration, and competition
#      difficulty: removes the systematic +2% to +11% positive mean bias when
#      projecting per-90 skills onto starter appearances.
#
# All parameters are fitted strictly on matches before `train_cutoff` (zero
# temporal leakage) and applied cleanly to causal `estimate_player_skills()`.


#' Default stat columns for next-game player stat forecasting
#'
#' The 11 core player match-stat targets (per-90 rates). Callers may also pass
#' bare stat names (e.g. \code{"goals"}, \code{"xg"}, \code{"saves"}) or any
#' custom per-90 stat columns present in \code{match_stats} and \code{skills}.
#'
#' @keywords internal
FORECAST_DEFAULT_STATS <- c(
  "goals", "xg", "assists", "xa", "shots", "shots_on_target",
  "passes_accurate", "touches", "tackles", "interceptions", "saves"
)


# Normalize a position string (Opta full names or 4-group codes) to GK/DEF/MID/FWD
.forecast_pos_group <- function(pos) {
  p <- trimws(as.character(pos))
  out <- .simplify_position(p)
  already <- p %chin% c("GK", "DEF", "MID", "FWD")
  out[already] <- p[already]
  out
}


# Resolve canonical stat name and matching realized/skill columns.
# Accepts bare names ("goals", "xg") or suffixed names ("goals_p90", "xg_per90").
.resolve_forecast_stat_col <- function(stat, available_cols) {
  base <- sub("(_p90|_per90)$", "", stat)
  cands <- unique(c(
    stat,
    paste0(base, "_p90"),
    paste0(base, "_per90"),
    base
  ))
  hit <- intersect(cands, available_cols)
  if (length(hit) > 0L) hit[1L] else NA_character_
}


# Extract realized per-90 rate for a stat from match_stats (handles pre-computed
# _p90 / _per90 columns OR raw count columns divided by minutes / 90).
.extract_realized_p90 <- function(dt, stat, mins_vec) {
  base <- sub("(_p90|_per90)$", "", stat)
  p90_cands <- unique(c(
    if (grepl("(_p90|_per90)$", stat)) stat else character(0),
    paste0(base, "_p90"),
    paste0(base, "_per90")
  ))
  hit_p90 <- intersect(p90_cands, names(dt))
  if (length(hit_p90) > 0L) {
    v <- as.numeric(dt[[hit_p90[1L]]])
    v[!is.finite(v)] <- NA_real_
    return(v)
  }
  if (base %in% names(dt)) {
    raw <- as.numeric(dt[[base]])
    out <- ifelse(is.finite(raw) & is.finite(mins_vec) & mins_vec > 0,
                  raw * 90 / mins_vec, NA_real_)
    return(out)
  }
  rep(NA_real_, nrow(dt))
}


# Weighted ridge-stabilized OLS solver: min_b sum(w * (y - X b)^2) + ridge * sum(b[-1]^2)
.fit_wls_ridge <- function(X, y, w, ridge = 1e-4) {
  p <- ncol(X)
  w_norm <- w / mean(w)
  Xw <- X * sqrt(w_norm)
  yw <- y * sqrt(w_norm)
  XtX <- crossprod(Xw)
  if (p > 1L) {
    pen <- c(0, rep(ridge * nrow(X), p - 1L))
    XtX <- XtX + diag(pen, nrow = p, ncol = p)
  }
  Xty <- crossprod(Xw, yw)
  beta <- tryCatch(
    as.numeric(solve(XtX, Xty)),
    error = function(e) {
      as.numeric(solve(XtX + diag(1e-2, nrow = p, ncol = p), Xty))
    }
  )
  names(beta) <- colnames(X)
  beta
}


#' Fit leak-free matchup and competition calibration models for player match stats
#'
#' Fits per-stat, position-stratified matchup and calibration adjustments
#' strictly on historical appearances before \code{train_cutoff}. Accounts for:
#' \enumerate{
#'   \item \strong{Team-strength / opponent-Elo matchup} (\code{elo_diff = own_elo - opp_elo}),
#'     including an optional multiplicative \code{skill * elo_diff} interaction so
#'     high-volume players scale proportionally against weak or strong opponents.
#'   \item \strong{Home/away venue effect} (\code{is_home}).
#'   \item \strong{Starter-vs-sub rate calibration} (\code{is_starter}) and
#'     skill-shrinkage calibration slope/intercept, eliminating the systematic
#'     positive mean bias of raw per-90 Bayesian decay skills.
#'   \item \strong{Competition-difficulty calibration}: empirical-Bayes shrunk
#'     per-competition residual offsets fitted strictly on training data.
#' }
#'
#' @param match_stats Historical player-match data.frame / data.table containing
#'   \code{match_id}, \code{match_date}, \code{player_id}, \code{total_minutes}
#'   (or \code{minutes_played}), \code{elo_diff} (or \code{own_elo} +
#'   \code{opp_elo}), \code{is_home}, and the target stat columns (either raw
#'   counts or \code{_p90}/\code{_per90} rates). Recommended additional columns:
#'   \code{position}, \code{competition} (or \code{league}), \code{is_starter}.
#' @param skills Causal prior player skill estimates (e.g. output of
#'   \code{\link{estimate_player_skills}}). Supports four join modes:
#'   \itemize{
#'     \item \code{(match_id, player_id)}: exact per-match causal skill join;
#'     \item \code{(player_id, ref_date)} or \code{(player_id, snapshot_date)}:
#'       causal rolling join using the latest snapshot strictly before match day
#'       (\code{snapshot <= match_date - 1});
#'     \item \code{(player_id, season)} or \code{(player_id, season_end_year)}:
#'       season-level causal join;
#'     \item \code{player_id} only: single-snapshot join (caller must ensure the
#'       snapshot predates the training evaluation window).
#'   }
#'   If \code{NULL}, walk-forward causal skills are estimated automatically per
#'   season inside the training window via \code{\link{estimate_player_skills}}
#'   using only matches strictly before each season.
#' @param stat_cols Character vector of target stats (bare names like
#'   \code{"goals"}, \code{"xg"}, \code{"saves"} or per-90 names like
#'   \code{"goals_p90"}). Defaults to \code{FORECAST_DEFAULT_STATS} intersected
#'   with columns available in \code{match_stats}.
#' @param train_cutoff Date (or character \code{"YYYY-MM-DD"}). Only matches
#'   with \code{match_date < train_cutoff} are used for fitting (strictly
#'   leak-free). If \code{NULL}, uses all rows in \code{match_stats}.
#' @param decay_params Optional decay parameters passed to
#'   \code{\link{estimate_player_skills}} when \code{skills = NULL}.
#' @param by_position Fit separate matchup models per position group
#'   (\code{GK}, \code{DEF}, \code{MID}, \code{FWD}) with an \code{"ALL"}
#'   fallback. Default \code{TRUE}.
#' @param include_league Fit empirical-Bayes shrunk per-competition calibration
#'   offsets. Default \code{TRUE}.
#' @param include_starter Include \code{is_starter} indicator when present and
#'   varying in the training slice. Default \code{TRUE}.
#' @param include_interaction Include \code{skill * (elo_diff / 100)}
#'   interaction term so matchup impact scales with player volume. Default
#'   \code{TRUE}.
#' @param min_n Minimum training observations required to fit a position-specific
#'   model (otherwise falls back to the \code{"ALL"} model for that stat).
#'   Default \code{50L}.
#' @param league_shrink_n Empirical-Bayes shrinkage denominator (in equivalent
#'   90-minute appearances) for per-competition calibration offsets. Default
#'   \code{200}.
#' @param min_minutes Minimum minutes played for a training row to be included.
#'   Default \code{15} (avoids extreme per-90 noise from 1-minute cameos).
#' @param verbose Print fitting summary. Default \code{TRUE}.
#'
#' @return An S3 object of class \code{panna_stat_matchup_model} with:
#'   \describe{
#'     \item{models}{data.table of fitted coefficients per \code{(stat, pos_group)}}
#'     \item{league_offsets}{data.table of shrunk competition offsets per
#'       \code{(stat, competition)}}
#'     \item{stat_cols}{Character vector of canonical stat names fitted}
#'     \item{skill_col_map}{Named character vector mapping canonical stat -> skill column name}
#'     \item{train_cutoff}{Cutoff date used for training}
#'     \item{meta}{List of fit metadata and sample sizes}
#'   }
#'
#' @seealso \code{\link{predict_player_match_stats}}, \code{\link{estimate_player_skills}}
#' @family estimated skills
#' @export
fit_stat_matchup_adjustments <- function(match_stats,
                                         skills = NULL,
                                         stat_cols = NULL,
                                         train_cutoff = NULL,
                                         decay_params = NULL,
                                         by_position = TRUE,
                                         include_league = TRUE,
                                         include_starter = TRUE,
                                         include_interaction = TRUE,
                                         min_n = 50L,
                                         league_shrink_n = 200,
                                         min_minutes = 15,
                                         verbose = TRUE) {
  dt <- data.table::copy(data.table::as.data.table(match_stats))

  # Standardize core columns
  if (!"player_id" %in% names(dt)) {
    cli::cli_abort("{.arg match_stats} must contain {.field player_id}.")
  }
  if (!"match_date" %in% names(dt)) {
    cli::cli_abort("{.arg match_stats} must contain {.field match_date}.")
  }
  dt[, player_id := as.character(player_id)]
  dt[, .md := as.Date(substr(as.character(match_date), 1, 10))]
  dt <- dt[!is.na(.md)]

  cutoff_date <- if (!is.null(train_cutoff)) as.Date(train_cutoff) else NULL
  if (!is.null(cutoff_date)) {
    dt <- dt[.md < cutoff_date]
  }
  if (nrow(dt) == 0L) {
    cli::cli_abort("No training rows remain in {.arg match_stats} before {.val {cutoff_date}}.")
  }

  # Minutes column
  min_col <- intersect(c("total_minutes", "minutes_played", "minutes"), names(dt))[1]
  if (is.na(min_col)) {
    cli::cli_abort("{.arg match_stats} must contain {.field total_minutes} or {.field minutes_played}.")
  }
  dt[, .mins := as.numeric(get(min_col))]
  dt <- dt[is.finite(.mins) & .mins >= min_minutes]
  if (nrow(dt) == 0L) {
    cli::cli_abort("No training rows with at least {min_minutes} minutes played.")
  }

  # Elo differential (own_elo - opp_elo)
  if ("elo_diff" %in% names(dt)) {
    dt[, .elo_diff := as.numeric(elo_diff)]
  } else if (all(c("own_elo", "opp_elo") %in% names(dt))) {
    dt[, .elo_diff := as.numeric(own_elo) - as.numeric(opp_elo)]
  } else {
    cli::cli_warn("No {.field elo_diff} (or {.field own_elo}/{.field opp_elo}) in {.arg match_stats}; Elo matchup slope set to 0.")
    dt[, .elo_diff := 0]
  }
  dt[!is.finite(.elo_diff), .elo_diff := 0]
  dt[, .elo_100 := .elo_diff / 100]

  # Venue indicator
  if ("is_home" %in% names(dt)) {
    dt[, .is_home := as.numeric(as.integer(is_home %in% c(1L, 1, TRUE, "home", "Home")))]
  } else {
    dt[, .is_home := 0.5]
  }

  # Starter indicator
  if ("is_starter" %in% names(dt)) {
    dt[, .is_starter := as.numeric(is_starter %in% c(TRUE, 1L, 1))]
  } else if ("gameStarted" %in% names(dt)) {
    dt[, .is_starter := as.numeric(gameStarted %in% c(TRUE, 1L, 1))]
  } else {
    dt[, .is_starter := NA_real_]
  }

  # Competition column
  comp_col <- intersect(c("competition", "league"), names(dt))[1]
  dt[, .comp := if (!is.na(comp_col)) as.character(get(comp_col)) else NA_character_]

  # Position group
  if ("position" %in% names(dt)) {
    dt[, .pos_group := .forecast_pos_group(position)]
  } else if ("primary_position" %in% names(dt)) {
    dt[, .pos_group := .forecast_pos_group(primary_position)]
  } else {
    dt[, .pos_group := NA_character_]
  }
  # Fill Substitute / NA positions from player's modal starting position strictly in training data
  if (any(is.na(dt$.pos_group))) {
    mp <- dt[!is.na(.pos_group), .N, by = .(player_id, .pos_group)]
    if (nrow(mp) > 0L) {
      data.table::setorder(mp, player_id, -N, .pos_group)
      mp <- unique(mp, by = "player_id")
      dt[mp, .pos_fill := i..pos_group, on = "player_id"]
      dt[is.na(.pos_group) & !is.na(.pos_fill), .pos_group := .pos_fill]
      dt[, .pos_fill := NULL]
    }
  }

  # Resolve target stat columns
  if (is.null(stat_cols)) {
    cand <- FORECAST_DEFAULT_STATS
    keep <- vapply(cand, function(s) !is.na(.resolve_forecast_stat_col(s, names(dt))), logical(1))
    stat_cols <- cand[keep]
  }
  if (length(stat_cols) == 0L) {
    cli::cli_abort("No matching stat columns found in {.arg match_stats}.")
  }
  canonical_stats <- unique(sub("(_p90|_per90)$", "", stat_cols))

  # Resolve or build causal player skills for training rows
  if (is.null(skills)) {
    # Walk-forward causal estimation per season_end_year strictly from earlier dates
    dt[, .sey := data.table::fifelse(
      data.table::month(.md) >= 7L,
      data.table::year(.md) + 1L,
      data.table::year(.md)
    )]
    seys <- sort(unique(dt$.sey))
    if (length(seys) < 2L) {
      cli::cli_abort("Need at least 2 seasons in {.arg match_stats} when {.arg skills} is NULL (or pass precomputed causal {.arg skills}).")
    }
    dp <- if (!is.null(decay_params)) decay_params else get_default_decay_params()
    # Build required p90 columns on training data for estimate_player_skills
    ms_for_est <- data.table::copy(dt)
    if (!"total_minutes" %in% names(ms_for_est)) ms_for_est[, total_minutes := .mins]
    if (!"match_date" %in% names(ms_for_est)) ms_for_est[, match_date := .md]
    est_stat_cols <- character(0)
    for (st in canonical_stats) {
      sc_hit <- .resolve_forecast_stat_col(paste0(st, "_p90"), names(ms_for_est))
      if (is.na(sc_hit) || !grepl("(_p90|_per90)$", sc_hit)) {
        sc_new <- paste0(st, "_p90")
        ms_for_est[, (sc_new) := .extract_realized_p90(dt, st, dt$.mins)]
        est_stat_cols <- c(est_stat_cols, sc_new)
      } else {
        est_stat_cols <- c(est_stat_cols, sc_hit)
      }
    }
    skill_list <- vector("list", length(seys) - 1L)
    for (idx_s in seq.int(2L, length(seys))) {
      s_yr <- seys[idx_s]
      s_start <- min(dt[.sey == s_yr, .md], na.rm = TRUE)
      sk_s <- suppressMessages(estimate_player_skills(
        match_stats = ms_for_est[.md < s_start],
        decay_params = dp,
        target_date = s_start,
        stat_cols = unique(est_stat_cols),
        min_weighted_90s = 0
      ))
      if (!is.null(sk_s) && nrow(sk_s) > 0L) {
        sk_s[, .sey := s_yr]
        skill_list[[idx_s - 1L]] <- sk_s
      }
    }
    sk_dt <- data.table::rbindlist(skill_list, fill = TRUE)
    sk_dt[, player_id := as.character(player_id)]
    dt <- dt[.sey >= seys[2L]]
    join_mode <- "sey"
  } else {
    sk_dt <- data.table::copy(data.table::as.data.table(skills))
    if (!"player_id" %in% names(sk_dt)) {
      cli::cli_abort("{.arg skills} must contain {.field player_id}.")
    }
    sk_dt[, player_id := as.character(player_id)]
    if ("match_id" %in% names(sk_dt) && "match_id" %in% names(dt)) {
      join_mode <- "match"
    } else if (any(c("ref_date", "snapshot_date") %in% names(sk_dt))) {
      dcol <- intersect(c("ref_date", "snapshot_date"), names(sk_dt))[1]
      sk_dt[, .snap := as.Date(substr(as.character(get(dcol)), 1, 10))]
      join_mode <- "rolling"
    } else if ("season_end_year" %in% names(sk_dt) && "season_end_year" %in% names(dt)) {
      sk_dt[, .sey := as.integer(season_end_year)]
      dt[, .sey := as.integer(season_end_year)]
      join_mode <- "sey"
    } else if ("season" %in% names(sk_dt) && "season" %in% names(dt)) {
      join_mode <- "season"
    } else {
      join_mode <- "player"
    }
  }

  # Map each canonical stat to its skill column in sk_dt
  skill_col_map <- stats::setNames(character(length(canonical_stats)), canonical_stats)
  for (st in canonical_stats) {
    skill_col_map[st] <- .resolve_forecast_stat_col(st, names(sk_dt))
  }
  valid_stats <- canonical_stats[!is.na(skill_col_map)]
  if (length(valid_stats) == 0L) {
    cli::cli_abort("None of the requested stats matched any column in {.arg skills}.")
  }
  skill_col_map <- skill_col_map[valid_stats]

  # Join causal skill columns onto training rows with `.sk_` prefix
  sk_keep <- unique(unname(skill_col_map))
  sk_ren <- paste0(".sk_", valid_stats)
  sk_pos_col <- intersect(c("primary_position", "pos_group", "position"), names(sk_dt))[1]

  if (join_mode == "match") {
    sk_sub <- unique(sk_dt[, c("match_id", "player_id", sk_keep, sk_pos_col), with = FALSE],
                     by = c("match_id", "player_id"))
    for (ii in seq_along(valid_stats)) {
      data.table::set(sk_sub, j = sk_ren[ii], value = as.numeric(sk_sub[[skill_col_map[ii]]]))
    }
    keep_j <- unique(c("match_id", "player_id", sk_ren, if (!is.na(sk_pos_col)) sk_pos_col))
    dt <- merge(dt, sk_sub[, ..keep_j], by = c("match_id", "player_id"), all.x = TRUE, sort = FALSE)
  } else if (join_mode == "rolling") {
    sk_sub <- unique(sk_dt[!is.na(.snap), c("player_id", ".snap", sk_keep, sk_pos_col), with = FALSE],
                     by = c("player_id", ".snap"))
    for (ii in seq_along(valid_stats)) {
      data.table::set(sk_sub, j = sk_ren[ii], value = as.numeric(sk_sub[[skill_col_map[ii]]]))
    }
    keep_j <- unique(c("player_id", ".snap", sk_ren, if (!is.na(sk_pos_col)) sk_pos_col))
    sk_sub <- sk_sub[, ..keep_j]
    data.table::setkey(sk_sub, player_id, .snap)
    dt[, .snap := .md - 1L]
    dt <- sk_sub[dt, on = .(player_id, .snap), roll = Inf]
    dt[, .snap := NULL]
  } else if (join_mode == "sey") {
    sk_sub <- unique(sk_dt[, c("player_id", ".sey", sk_keep, sk_pos_col), with = FALSE],
                     by = c("player_id", ".sey"))
    for (ii in seq_along(valid_stats)) {
      data.table::set(sk_sub, j = sk_ren[ii], value = as.numeric(sk_sub[[skill_col_map[ii]]]))
    }
    keep_j <- unique(c("player_id", ".sey", sk_ren, if (!is.na(sk_pos_col)) sk_pos_col))
    dt <- merge(dt, sk_sub[, ..keep_j], by = c("player_id", ".sey"), all.x = TRUE, sort = FALSE)
  } else if (join_mode == "season") {
    sk_sub <- unique(sk_dt[, c("player_id", "season", sk_keep, sk_pos_col), with = FALSE],
                     by = c("player_id", "season"))
    for (ii in seq_along(valid_stats)) {
      data.table::set(sk_sub, j = sk_ren[ii], value = as.numeric(sk_sub[[skill_col_map[ii]]]))
    }
    keep_j <- unique(c("player_id", "season", sk_ren, if (!is.na(sk_pos_col)) sk_pos_col))
    dt <- merge(dt, sk_sub[, ..keep_j], by = c("player_id", "season"), all.x = TRUE, sort = FALSE)
  } else {
    sk_sub <- unique(sk_dt[, c("player_id", sk_keep, sk_pos_col), with = FALSE], by = "player_id")
    for (ii in seq_along(valid_stats)) {
      data.table::set(sk_sub, j = sk_ren[ii], value = as.numeric(sk_sub[[skill_col_map[ii]]]))
    }
    keep_j <- unique(c("player_id", sk_ren, if (!is.na(sk_pos_col)) sk_pos_col))
    dt <- merge(dt, sk_sub[, ..keep_j], by = "player_id", all.x = TRUE, sort = FALSE)
  }

  # Backfill missing position group from skills table if available
  if (!is.na(sk_pos_col) && sk_pos_col %in% names(dt) && any(is.na(dt$.pos_group))) {
    dt[is.na(.pos_group), .pos_group := .forecast_pos_group(get(sk_pos_col))]
  }

  # Fit per-(stat, pos_group) models + competition calibration offsets
  model_rows <- list()
  league_rows <- list()
  pos_groups <- if (isTRUE(by_position)) c("ALL", "GK", "DEF", "MID", "FWD") else "ALL"
  w_all <- pmax(dt$.mins, 1) / 90

  for (st in valid_stats) {
    y_vec <- .extract_realized_p90(dt, st, dt$.mins)
    sk_vec <- as.numeric(dt[[paste0(".sk_", st)]])
    ok_base <- is.finite(y_vec) & is.finite(sk_vec) & is.finite(w_all) & w_all > 0
    if (sum(ok_base) < 10L) next

    # Fit per position group (including "ALL" fallback)
    stat_models <- list()
    for (pg in pos_groups) {
      sel <- if (pg == "ALL") ok_base else (ok_base & dt$.pos_group %in% pg)
      n_pg <- sum(sel)
      if (pg != "ALL" && n_pg < min_n) next

      y_sub <- y_vec[sel]
      sk_sub_v <- sk_vec[sel]
      elo_sub <- dt$.elo_100[sel]
      hm_sub <- dt$.is_home[sel]
      st_sub <- dt$.is_starter[sel]
      w_sub <- w_all[sel]

      # Degenerate zero-stat subgroup (e.g. saves for outfield positions)
      if (max(abs(y_sub)) < 1e-12) {
        row_m <- data.table::data.table(
          stat = st, pos_group = pg, n = as.integer(n_pg),
          intercept = 0, beta_skill = 0, beta_elo = 0,
          beta_home = 0, beta_starter = 0, beta_elo_x_skill = 0,
          r2_train = 0
        )
        stat_models[[pg]] <- row_m
        model_rows[[length(model_rows) + 1L]] <- row_m
        next
      }

      cols_X <- list("(Intercept)" = rep(1, n_pg))
      if (stats::sd(sk_sub_v) > 1e-9) cols_X[["beta_skill"]] <- sk_sub_v
      if (stats::sd(elo_sub) > 1e-9) cols_X[["beta_elo"]] <- elo_sub
      if (stats::sd(hm_sub) > 1e-9) cols_X[["beta_home"]] <- hm_sub
      use_st <- isTRUE(include_starter) && all(is.finite(st_sub)) && stats::sd(st_sub) > 1e-9
      if (use_st) cols_X[["beta_starter"]] <- st_sub
      use_int <- isTRUE(include_interaction) &&
        ("beta_skill" %in% names(cols_X)) && ("beta_elo" %in% names(cols_X)) &&
        stats::sd(sk_sub_v * elo_sub) > 1e-9
      if (use_int) cols_X[["beta_elo_x_skill"]] <- sk_sub_v * elo_sub

      X_mat <- do.call(cbind, cols_X)
      beta <- .fit_wls_ridge(X_mat, y_sub, w_sub)
      yhat <- as.numeric(X_mat %*% beta)
      r2_val <- if (stats::sd(yhat) > 1e-12 && stats::sd(y_sub) > 1e-12) {
        stats::cor(yhat, y_sub)^2
      } else 0

      get_b <- function(nm) if (nm %in% names(beta)) unname(beta[nm]) else 0
      row_m <- data.table::data.table(
        stat = st, pos_group = pg, n = as.integer(n_pg),
        intercept = get_b("(Intercept)"),
        beta_skill = get_b("beta_skill"),
        beta_elo = get_b("beta_elo"),
        beta_home = get_b("beta_home"),
        beta_starter = get_b("beta_starter"),
        beta_elo_x_skill = get_b("beta_elo_x_skill"),
        r2_train = r2_val
      )
      stat_models[[pg]] <- row_m
      model_rows[[length(model_rows) + 1L]] <- row_m
    }

    # Competition-difficulty residual calibration (strictly on training rows)
    if (isTRUE(include_league) && any(!is.na(dt$.comp[ok_base])) && length(stat_models) > 0L) {
      idx_ok <- which(ok_base)
      pg_ok <- dt$.pos_group[idx_ok]
      # Score each training row with its matched (stat, pos_group) or "ALL" model
      pred_ok <- rep(NA_real_, length(idx_ok))
      avail_pgs <- names(stat_models)
      use_pg <- ifelse(pg_ok %in% avail_pgs, pg_ok, "ALL")
      for (pg_u in unique(use_pg)) {
        m_pg <- stat_models[[pg_u]]
        ii <- which(use_pg == pg_u)
        r_idx <- idx_ok[ii]
        st_v <- dt$.is_starter[r_idx]
        st_v[!is.finite(st_v)] <- 0
        pred_ok[ii] <- m_pg$intercept +
          m_pg$beta_skill * sk_vec[r_idx] +
          m_pg$beta_elo * dt$.elo_100[r_idx] +
          m_pg$beta_home * dt$.is_home[r_idx] +
          m_pg$beta_starter * st_v +
          m_pg$beta_elo_x_skill * sk_vec[r_idx] * dt$.elo_100[r_idx]
      }
      resid_dt <- data.table::data.table(
        competition = dt$.comp[idx_ok],
        resid = y_vec[idx_ok] - pred_ok,
        w = w_all[idx_ok]
      )[!is.na(competition) & is.finite(resid)]
      if (nrow(resid_dt) > 0L) {
        lg_agg <- resid_dt[, .(
          n_eff = sum(w),
          raw_offset = sum(w * resid) / sum(w)
        ), by = competition]
        lg_agg[, `:=`(
          stat = st,
          league_offset = raw_offset * (n_eff / (n_eff + league_shrink_n))
        )]
        league_rows[[length(league_rows) + 1L]] <- lg_agg[, .(stat, competition, n_eff, league_offset)]
      }
    }
  }

  models_dt <- data.table::rbindlist(model_rows, use.names = TRUE)
  league_dt <- if (length(league_rows) > 0L) {
    data.table::rbindlist(league_rows, use.names = TRUE)
  } else {
    data.table::data.table(stat = character(0), competition = character(0),
                           n_eff = numeric(0), league_offset = numeric(0))
  }

  out <- structure(
    list(
      models = models_dt,
      league_offsets = league_dt,
      stat_cols = valid_stats,
      skill_col_map = skill_col_map,
      train_cutoff = cutoff_date,
      meta = list(
        n_train_rows = nrow(dt),
        n_stats = length(valid_stats),
        by_position = isTRUE(by_position),
        include_league = isTRUE(include_league),
        include_starter = isTRUE(include_starter),
        include_interaction = isTRUE(include_interaction),
        min_n = as.integer(min_n),
        league_shrink_n = league_shrink_n,
        min_minutes = min_minutes
      )
    ),
    class = c("panna_stat_matchup_model", "list")
  )

  if (isTRUE(verbose)) {
    cli::cli_alert_success(paste0(
      "Fitted matchup & calibration models for {length(valid_stats)} stat{?s} ",
      "across {format(nrow(dt), big.mark = ',')} training appearances",
      if (!is.null(cutoff_date)) " (< {cutoff_date})" else "",
      " ({nrow(models_dt)} stat x position fits, {nrow(league_dt)} league offsets)."))
  }

  out
}


#' Predict next-game player match stats with matchup and competition calibration
#'
#' Applies a fitted \code{\link{fit_stat_matchup_adjustments}} model to causal
#' player skill estimates (e.g. from \code{\link{estimate_player_skills}}) and
#' upcoming/test fixture context (\code{elo_diff}, \code{is_home},
#' \code{position}, \code{competition}, \code{is_starter}).
#'
#' @param matchup_model Object of class \code{panna_stat_matchup_model} from
#'   \code{\link{fit_stat_matchup_adjustments}}.
#' @param fixtures_players Data.frame / data.table of player-match rows to
#'   predict. Must contain \code{player_id} and matchup context: \code{elo_diff}
#'   (or \code{own_elo} + \code{opp_elo}), \code{is_home}, and optionally
#'   \code{match_id}, \code{position}, \code{competition} (or \code{league}),
#'   \code{is_starter}, and \code{expected_minutes} (or \code{total_minutes}).
#' @param skills Optional data.frame / data.table of causal player skill
#'   estimates (e.g. from \code{\link{estimate_player_skills}}). If \code{NULL},
#'   skill columns are read directly from \code{fixtures_players}.
#' @param stat_cols Optional subset of stats from \code{matchup_model$stat_cols}
#'   to predict. Defaults to all fitted stats.
#' @param expected_minutes Optional numeric vector of expected minutes (same
#'   length as \code{nrow(fixtures_players)}) used when \code{scale = "match"}.
#'   If \code{NULL}, looks for \code{expected_minutes}, \code{total_minutes}, or
#'   \code{minutes_played} on \code{fixtures_players}, defaulting to 90.
#' @param scale \code{"per90"} (default) returns calibrated per-90 rate
#'   forecasts (\code{<stat>_p90_pred}); \code{"match"} scales by
#'   \code{expected_minutes / 90} and returns match-count forecasts
#'   (\code{<stat>_pred}).
#' @param clamp_nonneg Clamp negative predictions to 0 (default \code{TRUE}).
#'
#' @return A data.table with key columns from \code{fixtures_players} plus one
#'   prediction column per stat (\code{<stat>_p90_pred} for \code{scale = "per90"}
#'   or \code{<stat>_pred} for \code{scale = "match"}).
#'
#' @seealso \code{\link{fit_stat_matchup_adjustments}}, \code{\link{estimate_player_skills}}
#' @family estimated skills
#' @export
predict_player_match_stats <- function(matchup_model,
                                       fixtures_players,
                                       skills = NULL,
                                       stat_cols = NULL,
                                       expected_minutes = NULL,
                                       scale = c("per90", "match"),
                                       clamp_nonneg = TRUE) {
  if (!inherits(matchup_model, "panna_stat_matchup_model")) {
    cli::cli_abort("{.arg matchup_model} must be a {.cls panna_stat_matchup_model} from {.fn fit_stat_matchup_adjustments}.")
  }
  scale <- match.arg(scale)
  dt <- data.table::copy(data.table::as.data.table(fixtures_players))
  if (!"player_id" %in% names(dt)) {
    cli::cli_abort("{.arg fixtures_players} must contain {.field player_id}.")
  }
  dt[, player_id := as.character(player_id)]

  target_stats <- if (is.null(stat_cols)) {
    matchup_model$stat_cols
  } else {
    intersect(unique(sub("(_p90|_per90)$", "", stat_cols)), matchup_model$stat_cols)
  }
  if (length(target_stats) == 0L) {
    cli::cli_abort("None of {.arg stat_cols} were fitted in {.arg matchup_model}.")
  }

  # Join external skills table if provided
  if (!is.null(skills)) {
    sk <- data.table::copy(data.table::as.data.table(skills))
    if (!"player_id" %in% names(sk)) {
      cli::cli_abort("{.arg skills} must contain {.field player_id}.")
    }
    sk[, player_id := as.character(player_id)]
    sk_pos_col <- intersect(c("primary_position", "pos_group", "position"), names(sk))[1]
    sk_cols_found <- vapply(target_stats, function(st) {
      pref <- matchup_model$skill_col_map[st]
      if (!is.na(pref) && pref %in% names(sk)) pref else .resolve_forecast_stat_col(st, names(sk))
    }, character(1))
    sk_keep <- unique(sk_cols_found[!is.na(sk_cols_found)])
    if ("match_id" %in% names(sk) && "match_id" %in% names(dt)) {
      sk_sub <- unique(sk[, unique(c("match_id", "player_id", sk_keep, sk_pos_col)), with = FALSE],
                       by = c("match_id", "player_id"))
      # Avoid clobbering existing columns other than join keys
      dup_c <- setdiff(intersect(names(dt), names(sk_sub)), c("match_id", "player_id"))
      if (length(dup_c)) sk_sub[, (dup_c) := NULL]
      dt <- merge(dt, sk_sub, by = c("match_id", "player_id"), all.x = TRUE, sort = FALSE)
    } else {
      sk_sub <- unique(sk[, unique(c("player_id", sk_keep, sk_pos_col)), with = FALSE], by = "player_id")
      dup_c <- setdiff(intersect(names(dt), names(sk_sub)), "player_id")
      if (length(dup_c)) sk_sub[, (dup_c) := NULL]
      dt <- merge(dt, sk_sub, by = "player_id", all.x = TRUE, sort = FALSE)
    }
  }

  # Context covariates
  elo_diff <- if ("elo_diff" %in% names(dt)) {
    as.numeric(dt$elo_diff)
  } else if (all(c("own_elo", "opp_elo") %in% names(dt))) {
    as.numeric(dt$own_elo) - as.numeric(dt$opp_elo)
  } else {
    rep(0, nrow(dt))
  }
  elo_diff[!is.finite(elo_diff)] <- 0
  elo_100 <- elo_diff / 100

  is_home <- if ("is_home" %in% names(dt)) {
    as.numeric(as.integer(dt$is_home %in% c(1L, 1, TRUE, "home", "Home")))
  } else {
    rep(0.5, nrow(dt))
  }

  is_starter <- if ("is_starter" %in% names(dt)) {
    as.numeric(dt$is_starter %in% c(TRUE, 1L, 1))
  } else if ("gameStarted" %in% names(dt)) {
    as.numeric(dt$gameStarted %in% c(TRUE, 1L, 1))
  } else {
    rep(1, nrow(dt))
  }
  is_starter[!is.finite(is_starter)] <- 1

  pos_group <- rep(NA_character_, nrow(dt))
  for (pc in intersect(c("position", "primary_position", "pos_group"), names(dt))) {
    miss <- is.na(pos_group)
    if (any(miss)) pos_group[miss] <- .forecast_pos_group(dt[[pc]][miss])
  }

  comp_col <- intersect(c("competition", "league"), names(dt))[1]
  comp_vec <- if (!is.na(comp_col)) as.character(dt[[comp_col]]) else rep(NA_character_, nrow(dt))

  # Expected minutes scaling factor for scale = "match"
  mins_scale <- rep(1, nrow(dt))
  if (scale == "match") {
    if (!is.null(expected_minutes)) {
      em <- as.numeric(expected_minutes)
    } else {
      em_col <- intersect(c("expected_minutes", "total_minutes", "minutes_played", "minutes"), names(dt))[1]
      em <- if (!is.na(em_col)) as.numeric(dt[[em_col]]) else rep(90, nrow(dt))
    }
    em[!is.finite(em) | em < 0] <- 90
    mins_scale <- em / 90
  }

  key_cols <- intersect(c("match_id", "match_date", "player_id", "player_name",
                          "team_id", "team_name", "competition", "league", "position"),
                        names(dt))
  out <- dt[, ..key_cols]
  mods <- matchup_model$models
  l_offs <- matchup_model$league_offsets
  suffix <- if (scale == "per90") "_p90_pred" else "_pred"

  for (st in target_stats) {
    sk_col <- matchup_model$skill_col_map[st]
    if (is.na(sk_col) || !sk_col %in% names(dt)) {
      sk_col <- .resolve_forecast_stat_col(st, names(dt))
    }
    if (is.na(sk_col)) {
      data.table::set(out, j = paste0(st, suffix), value = rep(NA_real_, nrow(dt)))
      next
    }
    sk_v <- as.numeric(dt[[sk_col]])

    m_st <- mods[stat == st]
    avail_pgs <- m_st$pos_group
    use_pg <- ifelse(pos_group %in% avail_pgs, pos_group, "ALL")
    pred_v <- rep(NA_real_, nrow(dt))

    for (pg_u in unique(use_pg)) {
      row_m <- m_st[pos_group == pg_u]
      if (nrow(row_m) == 0L) next
      ii <- which(use_pg == pg_u)
      pred_v[ii] <- row_m$intercept +
        row_m$beta_skill * sk_v[ii] +
        row_m$beta_elo * elo_100[ii] +
        row_m$beta_home * is_home[ii] +
        row_m$beta_starter * is_starter[ii] +
        row_m$beta_elo_x_skill * sk_v[ii] * elo_100[ii]
    }

    # Add competition calibration offset (skip zero-stat subgroups like outfield saves)
    if (nrow(l_offs) > 0L && any(!is.na(comp_vec))) {
      lo_st <- l_offs[stat == st]
      if (nrow(lo_st) > 0L) {
        m_lo <- match(comp_vec, lo_st$competition)
        add_lo <- ifelse(!is.na(m_lo), lo_st$league_offset[m_lo], 0)
        # Do not add league offset to structurally zero position models (e.g. outfield saves)
        zero_pgs <- m_st[intercept == 0 & beta_skill == 0 & beta_elo == 0, pos_group]
        if (length(zero_pgs) > 0L) add_lo[use_pg %in% zero_pgs] <- 0
        pred_v <- pred_v + add_lo
      }
    }

    if (isTRUE(clamp_nonneg)) pred_v <- pmax(pred_v, 0)
    pred_v <- pred_v * mins_scale
    data.table::set(out, j = paste0(st, suffix), value = pred_v)
  }

  out[]
}


#' @export
print.panna_stat_matchup_model <- function(x, ...) {
  cat(sprintf("<panna_stat_matchup_model>: %d stats, %d training rows%s\n",
              length(x$stat_cols), x$meta$n_train_rows,
              if (!is.null(x$train_cutoff)) sprintf(" (< %s)", x$train_cutoff) else ""))
  cat("  Stats:", paste(x$stat_cols, collapse = ", "), "\n")
  if (nrow(x$models) > 0L) {
    all_m <- x$models[pos_group == "ALL", .(stat, n, intercept = round(intercept, 4),
                                            beta_skill = round(beta_skill, 3),
                                            beta_elo = round(beta_elo, 4),
                                            beta_home = round(beta_home, 4))]
    print(all_m, row.names = FALSE)
  }
  invisible(x)
}
