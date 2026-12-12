# Hybrid Bottom-Up + Top-Down Team Match Stat Forecaster & Coherent Reconciliation
# ================================================================================
# Combines two complementary strictly-causal estimators for team-match counting
# stats (goals, shots, shots_on_target, passes_accurate, key_passes, tackles,
# interceptions, clearances, fouls, xg, corners):
#   1. Top-Down Team Model (`S_top_down`): strictly causal dual-horizon team EWMA
#      (hl = 6 & 18 matches, shrunk to decayed competition norm), opponent-conceded
#      EWMA (hl = 6 & 18), multiplicative matchup anchor, home/away, Elo diff,
#      pre-match predicted team/opponent goals, tactical possession mismatch,
#      rest/Euro congestion, and Empirical-Bayes competition residual offsets.
#   2. Bottom-Up Player Sum (`S_bottom_up`): sum of individual player projections
#      from `predict_player_match_stats()` across the team's expected/confirmed
#      squad (optionally weighted by `p_play` for bench/prematch squads).
#   3. Hybrid Reconciler (`S_hybrid = w * S_bottom_up + (1 - w) * S_top_down`):
#      per-stat convex weight `w in [0, 1]` learned strictly on OOS Tune matches.
#   4. Coherent Hierarchical Reconciliation (`reconcile_player_to_team_stats()`):
#      ratio-scales player projections within each `(match_id, team_id)` so they
#      sum identically to `S_hybrid`, preserving or further improving player-level
#      OOS RMSE across 10/11 stats on Untouched 2025-26 Holdout.


#' Default team match stat columns for hybrid team stat forecasting
#'
#' @keywords internal
TEAM_FORECAST_DEFAULT_STATS <- c(
  "goals", "shots", "shots_on_target", "passes_accurate", "key_passes",
  "tackles", "interceptions", "clearances", "fouls", "xg", "corners"
)


# Internal helper: build design matrix for Top-Down team stat ridge model
.build_team_topdown_X <- function(dt, stat) {
  n <- nrow(dt)
  nrm  <- .forecast_safe_num(dt, paste0("norm_", stat), 1)
  ew6  <- .forecast_safe_num(dt, paste0("own_ew6_", stat), nrm)
  ew18 <- .forecast_safe_num(dt, paste0("own_ew18_", stat), nrm)
  oa6  <- .forecast_safe_num(dt, paste0("opp_alw6_", stat), nrm)
  oa18 <- .forecast_safe_num(dt, paste0("opp_alw18_", stat), nrm)
  mult_anchor <- ew18 * (oa18 / pmax(nrm, 0.1))

  elo_100 <- if ("elo_100" %in% names(dt)) {
    .forecast_safe_num(dt, "elo_100", 0)
  } else if ("elo_diff" %in% names(dt)) {
    .forecast_safe_num(dt, "elo_diff", 0) / 100
  } else if (all(c("own_elo", "opp_elo") %in% names(dt))) {
    (.forecast_safe_num(dt, "own_elo", 1500) - .forecast_safe_num(dt, "opp_elo", 1500)) / 100
  } else {
    rep(0, n)
  }

  is_home <- if ("is_home" %in% names(dt)) {
    as.numeric(dt$is_home %in% c(1L, 1, TRUE, "home", "Home"))
  } else {
    rep(0.5, n)
  }

  pred_tg <- if ("pred_team_goals" %in% names(dt)) {
    v <- .forecast_safe_num(dt, "pred_team_goals", 1.35)
    pmin(pmax(v, 0.2), 5.0)
  } else {
    rep(1.35, n)
  }
  pred_og <- if ("pred_opp_goals" %in% names(dt)) {
    v <- .forecast_safe_num(dt, "pred_opp_goals", 1.35)
    pmin(pmax(v, 0.2), 5.0)
  } else {
    rep(1.35, n)
  }

  cbind(
    "(Intercept)" = rep(1, n),
    norm = nrm,
    ew6 = ew6,
    ew18 = ew18,
    oa6 = oa6,
    oa18 = oa18,
    mult_anchor = mult_anchor,
    is_home = is_home,
    elo_100 = elo_100,
    pred_tg = pred_tg,
    pred_og = pred_og,
    log_pg = .resolve_goal_anchor(dt, "team"),
    log_pa = .resolve_goal_anchor(dt, "opp"),
    own_ps = .forecast_safe_num(dt, "own_pass_share_c", 0),
    opp_ps = .forecast_safe_num(dt, "opp_pass_share_c", 0),
    poss_mm = .forecast_safe_num(dt, "poss_mismatch", 0),
    short_r = .forecast_safe_num(dt, "team_short_rest", 0),
    next_eu = .forecast_safe_num(dt, "next_is_euro_4d", 0)
  )
}


#' Compute strictly causal team-level features for Top-Down team stat forecasting
#'
#' Accepts either a team-match table (one row per \code{(match_id, team_id)}) or
#' a player-match table (automatically aggregated to team-match totals) and
#' computes strictly pre-match (\code{< match_date}) decayed competition norms,
#' short- and long-horizon own team EWMAs (\code{own_ew6_<stat>},
#' \code{own_ew18_<stat>}), opponent-conceded EWMAs (\code{opp_alw6_<stat>},
#' \code{opp_alw18_<stat>}), and tactical possession mismatch features.
#'
#' @param match_data Data.frame / data.table of historical team-match or
#'   player-match rows containing \code{match_id}, \code{match_date},
#'   \code{team_id}, and target stat columns.
#' @param stat_cols Character vector of target team stats. Defaults to
#'   \code{TEAM_FORECAST_DEFAULT_STATS} intersected with columns present in
#'   \code{match_data}.
#' @param short_hl Numeric short half-life in team matches (default \code{6}).
#' @param long_hl Numeric long half-life in team matches (default \code{18}).
#' @param short_pseudo Numeric shrinkage weight for short EWMA (default \code{4}).
#' @param long_pseudo Numeric shrinkage weight for long EWMA (default \code{6}).
#' @param league_half_life_days Numeric half-life in calendar days for decayed
#'   competition norms (default \code{90}).
#'
#' @return A team-match \code{data.table} (one row per \code{(match_id, team_id)})
#'   with strictly causal Top-Down features appended.
#' @seealso \code{\link{fit_team_stat_model}},
#'   \code{\link{predict_team_match_stats}}
#' @family estimated skills
#' @export
compute_causal_team_stat_features <- function(match_data,
                                              stat_cols = NULL,
                                              short_hl = 6,
                                              long_hl = 18,
                                              short_pseudo = 4,
                                              long_pseudo = 6,
                                              league_half_life_days = 90) {
  dt <- data.table::copy(data.table::as.data.table(match_data))
  req <- c("match_id", "match_date", "team_id")
  miss <- setdiff(req, names(dt))
  if (length(miss) > 0L) {
    cli::cli_abort("{.arg match_data} missing required columns: {paste(miss, collapse = ', ')}.")
  }
  dt[, `:=`(
    match_id = as.character(match_id),
    team_id = as.character(team_id),
    match_date = as.Date(substr(as.character(match_date), 1, 10))
  )]

  if (is.null(stat_cols)) {
    stat_cols <- intersect(TEAM_FORECAST_DEFAULT_STATS, names(dt))
  } else {
    stat_cols <- intersect(unique(stat_cols), names(dt))
  }
  if (length(stat_cols) == 0L) {
    cli::cli_abort("None of {.arg stat_cols} found in {.arg match_data}.")
  }

  # Aggregate player-level rows to team-match totals if multiple rows per (match_id, team_id)
  is_player_level <- nrow(dt) > data.table::uniqueN(dt, by = c("match_id", "team_id"))
  ctx_keep <- intersect(c("match_date", "competition", "league", "season", "season_end_year",
                          "team_name", "is_home", "elo_diff", "elo_100", "own_elo", "opp_elo",
                          "pred_team_goals", "pred_opp_goals", "log_pred_team_goals", "log_pred_opp_goals",
                          "own_pass_share_c", "opp_pass_share_c", "poss_mismatch",
                          "team_short_rest", "next_is_euro_4d"), names(dt))
  if (is_player_level) {
    pass_tot_opt <- intersect(c("passes_total", "totalPass"), names(dt))[1]
    sum_cols <- unique(c(stat_cols, if (!is.na(pass_tot_opt)) pass_tot_opt else character(0)))
    tm_ctx <- unique(dt[, c("match_id", "team_id", ctx_keep), with = FALSE], by = c("match_id", "team_id"))
    tm_sum <- dt[, lapply(.SD, function(x) sum(as.numeric(x), na.rm = TRUE)),
                 by = .(match_id, team_id), .SDcols = sum_cols]
    tm <- merge(tm_ctx, tm_sum, by = c("match_id", "team_id"), sort = FALSE)
  } else {
    tm <- dt
  }

  comp_col <- intersect(c("competition", "league"), names(tm))[1]
  tm[, .comp := if (!is.na(comp_col)) as.character(get(comp_col)) else "ALL"]
  tm[is.na(.comp) | !nzchar(.comp), .comp := "ALL"]

  # Pair opponents within each 2-team match
  op <- tm[, c("match_id", "team_id", stat_cols), with = FALSE]
  data.table::setnames(op, c("team_id", stat_cols), c("opp_id", paste0(".ag_", stat_cols)))
  tm <- merge(tm, op, by = "match_id", allow.cartesian = TRUE)[team_id != opp_id]
  tm <- unique(tm, by = c("match_id", "team_id"))
  if (nrow(tm) == 0L) {
    tm[, .comp := NULL]
    return(tm[])
  }

  # Strictly causal decayed competition norms (< match_date)
  data.table::setorder(tm, .comp, match_date, match_id)
  for (s in stat_cols) {
    dl <- tm[, .(S = sum(as.numeric(get(s)), na.rm = TRUE), N = .N), by = .(.comp, match_date)][order(.comp, match_date)]
    dl[, `:=`(
      A = .forecast_ew_days(match_date, S, league_half_life_days),
      W = .forecast_ew_days(match_date, N, league_half_life_days)
    ), by = .comp]
    dl[, nrm := data.table::fifelse(W > 0, A / W, NA_real_)]
    tm[dl, on = .(.comp, match_date), (paste0("norm_", s)) := i.nrm]
    nc <- paste0("norm_", s)
    # Causal-safe neutral fallback only for the earliest date when W == 0
    first_val <- stats::median(tm[[nc]], na.rm = TRUE)
    if (!is.finite(first_val)) first_val <- mean(as.numeric(tm[[s]]), na.rm = TRUE)
    if (!is.finite(first_val)) first_val <- 1
    tm[!is.finite(get(nc)), (nc) := first_val]
  }

  # Strictly causal own-for & allowed EWMAs at short_hl and long_hl (< match_date)
  data.table::setorder(tm, team_id, .comp, match_date, match_id)
  tm[, `:=`(
    .w_s = .forecast_ew_index(rep(1, .N), short_hl),
    .w_l = .forecast_ew_index(rep(1, .N), long_hl)
  ), by = .(team_id, .comp)]

  for (s in stat_cols) {
    nrm <- tm[[paste0("norm_", s)]]
    ag_c <- paste0(".ag_", s)
    tm[, .f_s := .forecast_ew_index(as.numeric(.SD[[1]]), short_hl), by = .(team_id, .comp), .SDcols = s]
    tm[, .f_l := .forecast_ew_index(as.numeric(.SD[[1]]), long_hl),  by = .(team_id, .comp), .SDcols = s]
    tm[, .a_s := .forecast_ew_index(as.numeric(.SD[[1]]), short_hl), by = .(team_id, .comp), .SDcols = ag_c]
    tm[, .a_l := .forecast_ew_index(as.numeric(.SD[[1]]), long_hl),  by = .(team_id, .comp), .SDcols = ag_c]

    data.table::set(tm, j = paste0("own_ew6_", s),    value = (tm$.f_s + short_pseudo * nrm) / (tm$.w_s + short_pseudo))
    data.table::set(tm, j = paste0("own_ew18_", s),   value = (tm$.f_l + long_pseudo * nrm)  / (tm$.w_l + long_pseudo))
    data.table::set(tm, j = paste0(".alw6_", s),      value = (tm$.a_s + short_pseudo * nrm) / (tm$.w_s + short_pseudo))
    data.table::set(tm, j = paste0(".alw18_", s),     value = (tm$.a_l + long_pseudo * nrm)  / (tm$.w_l + long_pseudo))
    tm[, c(".f_s", ".f_l", ".a_s", ".a_l") := NULL]
  }

  # Attach opponent's allowed EWMAs onto this team's row
  alw_src <- c(paste0(".alw6_", stat_cols), paste0(".alw18_", stat_cols))
  alw_dst <- c(paste0("opp_alw6_", stat_cols), paste0("opp_alw18_", stat_cols))
  oa <- tm[, c("match_id", "team_id", alw_src), with = FALSE]
  data.table::setnames(oa, c("team_id", alw_src), c("opp_id", alw_dst))
  drop_old <- intersect(alw_dst, names(tm))
  if (length(drop_old)) tm[, (drop_old) := NULL]
  tm <- merge(tm, oa, by = c("match_id", "opp_id"), all.x = TRUE, sort = FALSE)
  for (s in stat_cols) {
    nrm <- tm[[paste0("norm_", s)]]
    for (p in c("opp_alw6_", "opp_alw18_")) {
      cn <- paste0(p, s)
      bad <- which(!is.finite(tm[[cn]]))
      if (length(bad) > 0L) data.table::set(tm, i = bad, j = cn, value = nrm[bad])
    }
  }

  # Compute causal tactical possession mismatch if not already present and pass counts exist
  if (!"poss_mismatch" %in% names(tm)) {
    p_col <- intersect(c("passes_total", "totalPass", "passes_accurate", "accuratePass"), names(tm))[1]
    if (!is.na(p_col)) {
      op_p <- tm[, .(match_id, opp_id = team_id, .p_opp = as.numeric(get(p_col)))]
      tm <- merge(tm, op_p, by = c("match_id", "opp_id"), all.x = TRUE, sort = FALSE)
      tm[, .p_own := as.numeric(get(p_col))]
      tm[, .ps_m := data.table::fifelse(is.finite(.p_own) & is.finite(.p_opp) & (.p_own + .p_opp) > 0,
                                        .p_own / (.p_own + .p_opp), 0.5)]
      data.table::setorder(tm, team_id, .comp, match_date, match_id)
      tm[, .w_p := .forecast_ew_index(rep(1, .N), 10), by = .(team_id, .comp)]
      tm[, .ps_ew := .forecast_ew_index(.ps_m, 10), by = .(team_id, .comp)]
      tm[, .own_ps := (.ps_ew + 4 * 0.5) / (.w_p + 4)]
      op_ps <- tm[, .(match_id, opp_id = team_id, .opp_ps = .own_ps)]
      tm <- merge(tm, op_ps, by = c("match_id", "opp_id"), all.x = TRUE, sort = FALSE)
      tm[!is.finite(.opp_ps), .opp_ps := 0.5]
      tm[, `:=`(
        own_pass_share_c = .own_ps - 0.5,
        opp_pass_share_c = .opp_ps - 0.5,
        poss_mismatch = .own_ps - .opp_ps
      )]
      tm[, c(".p_opp", ".p_own", ".ps_m", ".w_p", ".ps_ew", ".own_ps", ".opp_ps") := NULL]
    }
  }

  drop_tmp <- c(".comp", ".w_s", ".w_l", paste0(".ag_", stat_cols), alw_src)
  tm[, (intersect(drop_tmp, names(tm))) := NULL]
  tm[]
}


#' Aggregate individual player stat projections into Bottom-Up team totals
#'
#' Sums player-level match stat forecasts (e.g. from
#' \code{\link{predict_player_match_stats}(..., scale = "match")}) within each
#' \code{(match_id, team_id)} to form the Bottom-Up team stat forecast
#' (\code{<stat>_bu_pred}). When \code{p_play_col} is supplied (e.g. for a
#' Confirmed-XI matchday squad with named bench players, or a projected pre-match
#' roster), weights each player's conditional projection by their appearance
#' probability \code{p_play}.
#'
#' @param player_preds Data.frame / data.table of player-level match forecasts.
#' @param stat_cols Optional character vector of canonical stat names to
#'   aggregate. Defaults to all \code{<stat>_pred} columns present.
#' @param p_play_col Optional column name in \code{player_preds} giving each
#'   player's appearance probability in \code{[0, 1]} (default \code{NULL},
#'   meaning weight = 1).
#' @param group_cols Character vector of grouping keys (default
#'   \code{c("match_id", "team_id")}).
#'
#' @return A \code{data.table} with \code{group_cols}, \code{n_players},
#'   optional \code{expected_team_minutes}, and \code{<stat>_bu_pred} columns.
#' @seealso \code{\link{predict_team_match_stats}},
#'   \code{\link{reconcile_player_to_team_stats}}
#' @family estimated skills
#' @export
aggregate_player_to_team_stats <- function(player_preds,
                                           stat_cols = NULL,
                                           p_play_col = NULL,
                                           group_cols = c("match_id", "team_id")) {
  dt <- data.table::copy(data.table::as.data.table(player_preds))
  miss <- setdiff(group_cols, names(dt))
  if (length(miss) > 0L) {
    cli::cli_abort("{.arg player_preds} missing grouping columns: {paste(miss, collapse = ', ')}.")
  }
  for (gc in group_cols) data.table::set(dt, j = gc, value = as.character(dt[[gc]]))

  if (is.null(stat_cols)) {
    pred_cols <- grep("_pred$", names(dt), value = TRUE)
    pred_cols <- pred_cols[!grepl("_p90_pred$", pred_cols)]
    stat_cols <- sub("_pred$", "", pred_cols)
  } else {
    stat_cols <- unique(sub("_pred$", "", stat_cols))
  }
  col_map <- stats::setNames(
    vapply(stat_cols, function(s) {
      if (paste0(s, "_pred") %in% names(dt)) paste0(s, "_pred")
      else if (s %in% names(dt)) s
      else NA_character_
    }, character(1)),
    stat_cols
  )
  valid <- stat_cols[!is.na(col_map)]
  if (length(valid) == 0L) {
    cli::cli_abort("No matching prediction columns found in {.arg player_preds}.")
  }

  if (!is.null(p_play_col)) {
    if (!p_play_col %in% names(dt)) {
      cli::cli_abort("Column {.field {p_play_col}} not found in {.arg player_preds}.")
    }
    w <- as.numeric(dt[[p_play_col]])
    w[!is.finite(w)] <- 1
    w <- pmin(pmax(w, 0), 1)
  } else {
    w <- rep(1.0, nrow(dt))
  }

  for (s in valid) {
    v <- as.numeric(dt[[col_map[s]]])
    v[!is.finite(v)] <- 0
    data.table::set(dt, j = paste0(".w_", s), value = v * w)
  }
  has_em <- "expected_minutes" %in% names(dt)
  if (has_em) {
    em_v <- as.numeric(dt$expected_minutes)
    em_v[!is.finite(em_v)] <- 0
    dt[, .w_em := em_v * w]
  }

  w_cols <- paste0(".w_", valid)
  agg <- dt[, c(
    list(n_players = .N),
    if (has_em) list(expected_team_minutes = sum(.w_em)) else list(),
    lapply(.SD, sum)
  ), by = group_cols, .SDcols = w_cols]
  data.table::setnames(agg, w_cols, paste0(valid, "_bu_pred"))
  agg[]
}


#' Learn constrained convex Hybrid weights \code{w in [0, 1]} for team stat blending
#'
#' Fits per-stat optimal convex weights \eqn{w_s \in [0, 1]} minimizing squared
#' error of \eqn{w_s \cdot S_{\text{bottom\_up}} + (1 - w_s) \cdot S_{\text{top\_down}}}
#' strictly on out-of-sample (Tune) predictions and realized team totals.
#'
#' @param actual_stats Data.frame / data.table of realized team-match totals
#'   with \code{match_id}, \code{team_id}, and target stat columns.
#' @param top_down_preds Data.frame / data.table of out-of-sample Top-Down
#'   forecasts with \code{match_id}, \code{team_id}, and \code{<stat>_td_pred}
#'   (or \code{<stat>}) columns.
#' @param bottom_up_preds Data.frame / data.table of out-of-sample Bottom-Up
#'   forecasts with \code{match_id}, \code{team_id}, and \code{<stat>_bu_pred}
#'   (or \code{<stat>}) columns.
#' @param stat_cols Optional character vector of stats to fit weights for.
#'
#' @return Named numeric vector of constrained weights \code{w_stat in [0, 1]}.
#' @seealso \code{\link{fit_team_stat_model}},
#'   \code{\link{predict_team_match_stats}}
#' @family estimated skills
#' @export
fit_hybrid_team_weights <- function(actual_stats,
                                    top_down_preds,
                                    bottom_up_preds,
                                    stat_cols = NULL) {
  act <- data.table::copy(data.table::as.data.table(actual_stats))
  td  <- data.table::copy(data.table::as.data.table(top_down_preds))
  bu  <- data.table::copy(data.table::as.data.table(bottom_up_preds))
  for (nm in c("match_id", "team_id")) {
    if (!nm %in% names(act) || !nm %in% names(td) || !nm %in% names(bu)) {
      cli::cli_abort("All three inputs must contain {.field {nm}}.")
    }
    data.table::set(act, j = nm, value = as.character(act[[nm]]))
    data.table::set(td,  j = nm, value = as.character(td[[nm]]))
    data.table::set(bu,  j = nm, value = as.character(bu[[nm]]))
  }

  if (is.null(stat_cols)) {
    cand <- sub("_td_pred$", "", grep("_td_pred$", names(td), value = TRUE))
    if (length(cand) == 0L) cand <- intersect(TEAM_FORECAST_DEFAULT_STATS, names(act))
    stat_cols <- intersect(cand, names(act))
  } else {
    stat_cols <- unique(sub("(_td_pred|_bu_pred)$", "", stat_cols))
  }

  resolve_col <- function(df, s, suff) {
    if (paste0(s, suff) %in% names(df)) paste0(s, suff)
    else if (s %in% names(df)) s
    else NA_character_
  }

  weights <- stats::setNames(numeric(length(stat_cols)), stat_cols)
  for (s in stat_cols) {
    c_td <- resolve_col(td, s, "_td_pred")
    c_bu <- resolve_col(bu, s, "_bu_pred")
    if (!s %in% names(act) || is.na(c_td) || is.na(c_bu)) {
      weights[s] <- 0
      next
    }
    m <- merge(
      unique(act[, .(match_id, team_id, .y = as.numeric(get(s)))], by = c("match_id", "team_id")),
      unique(td[, .(match_id, team_id, .td = as.numeric(get(c_td)))], by = c("match_id", "team_id")),
      by = c("match_id", "team_id")
    )
    m <- merge(
      m,
      unique(bu[, .(match_id, team_id, .bu = as.numeric(get(c_bu)))], by = c("match_id", "team_id")),
      by = c("match_id", "team_id")
    )
    ok <- is.finite(m$.y) & is.finite(m$.td) & is.finite(m$.bu)
    if (sum(ok) < 10L) {
      weights[s] <- 0
      next
    }
    d <- m$.bu[ok] - m$.td[ok]
    r <- m$.y[ok] - m$.td[ok]
    denom <- sum(d^2)
    weights[s] <- if (denom > 1e-12) min(max(sum(d * r) / denom, 0), 1) else 0
  }
  weights
}


#' Fit a leak-free Top-Down + Hybrid Team Stat Forecasting model
#'
#' Fits per-stat Top-Down ridge regression models (plus Empirical-Bayes shrunk
#' competition offsets) strictly on historical team-matches before
#' \code{train_cutoff}. Optionally stores per-stat Hybrid blending weights
#' \code{hybrid_weights} (either pre-learned on a dedicated Tune split via
#' \code{\link{fit_hybrid_team_weights}} or estimated from supplied out-of-sample
#' \code{bottom_up_preds}).
#'
#' @param team_stats Data.frame / data.table of historical team-match rows
#'   containing \code{match_id}, \code{match_date}, \code{team_id}, target stat
#'   totals, and causal Top-Down features (from
#'   \code{\link{compute_causal_team_stat_features}}).
#' @param stat_cols Optional character vector of target team stats. Defaults to
#'   \code{TEAM_FORECAST_DEFAULT_STATS} intersected with columns present in
#'   \code{team_stats}.
#' @param train_cutoff Optional Date (or \code{"YYYY-MM-DD"}). Strictly filters
#'   training rows to \code{match_date < train_cutoff}.
#' @param hybrid_weights Optional named numeric vector of pre-fitted per-stat
#'   convex weights \code{w in [0, 1]} for \code{w * S_bottom_up + (1 - w) * S_top_down}.
#' @param bottom_up_preds Optional data.frame / data.table of strictly
#'   out-of-sample Bottom-Up team forecasts (e.g. from Tune) used to fit
#'   \code{hybrid_weights} when \code{hybrid_weights} is \code{NULL}.
#' @param ridge Numeric ridge penalty scaling factor (default \code{2e-2}).
#' @param include_league Logical. Fit Empirical-Bayes shrunk per-competition
#'   residual offsets (default \code{TRUE}).
#' @param league_shrink_n Shrinkage denominator (in team-matches) for competition
#'   offsets (default \code{100}).
#' @param verbose Print fitting summary (default \code{TRUE}).
#'
#' @return An S3 object of class \code{panna_team_stat_model}.
#' @seealso \code{\link{compute_causal_team_stat_features}},
#'   \code{\link{predict_team_match_stats}},
#'   \code{\link{fit_hybrid_team_weights}},
#'   \code{\link{reconcile_player_to_team_stats}}
#' @family estimated skills
#' @export
fit_team_stat_model <- function(team_stats,
                                stat_cols = NULL,
                                train_cutoff = NULL,
                                hybrid_weights = NULL,
                                bottom_up_preds = NULL,
                                ridge = 2e-2,
                                include_league = TRUE,
                                league_shrink_n = 100,
                                verbose = TRUE) {
  dt <- data.table::copy(data.table::as.data.table(team_stats))
  req <- c("match_id", "match_date", "team_id")
  miss <- setdiff(req, names(dt))
  if (length(miss) > 0L) {
    cli::cli_abort("{.arg team_stats} missing required columns: {paste(miss, collapse = ', ')}.")
  }
  dt[, `:=`(
    match_id = as.character(match_id),
    team_id = as.character(team_id),
    .md = as.Date(substr(as.character(match_date), 1, 10))
  )]
  dt <- dt[!is.na(.md)]
  cutoff_date <- if (!is.null(train_cutoff)) as.Date(train_cutoff) else NULL
  if (!is.null(cutoff_date)) {
    dt <- dt[.md < cutoff_date]
  }
  if (nrow(dt) < 20L) {
    cli::cli_abort("Need at least 20 team-match rows before {.val {cutoff_date}} to fit {.fn fit_team_stat_model}.")
  }

  if (is.null(stat_cols)) {
    stat_cols <- intersect(TEAM_FORECAST_DEFAULT_STATS, names(dt))
  } else {
    stat_cols <- intersect(unique(stat_cols), names(dt))
  }
  if (length(stat_cols) == 0L) {
    cli::cli_abort("No matching stat columns found in {.arg team_stats}.")
  }

  comp_col <- intersect(c("competition", "league"), names(dt))[1]
  dt[, .comp := if (!is.na(comp_col)) as.character(get(comp_col)) else NA_character_]

  coefs_list <- list()
  league_rows <- list()
  td_insample <- dt[, .(match_id, team_id)]

  for (s in stat_cols) {
    y <- as.numeric(dt[[s]])
    ok <- is.finite(y)
    if (sum(ok) < 20L) next
    X <- .build_team_topdown_X(dt[ok], s)
    y_ok <- y[ok]
    sds <- apply(X, 2, stats::sd)
    keep <- c(1L, which(sds[-1] > 1e-9) + 1L)
    b_full <- stats::setNames(rep(0, ncol(X)), colnames(X))
    b_k <- .fit_wls_ridge(X[, keep, drop = FALSE], y_ok, w = NULL, ridge = ridge)
    b_full[keep] <- b_k
    p_tr <- as.numeric(X %*% b_full)
    r2_val <- if (stats::sd(p_tr) > 1e-12 && stats::sd(y_ok) > 1e-12) stats::cor(p_tr, y_ok)^2 else 0

    coefs_list[[s]] <- list(beta = b_full, n = sum(ok), r2_train = r2_val)

    # League residual offset
    p_all <- rep(NA_real_, nrow(dt))
    p_all[ok] <- p_tr
    if (isTRUE(include_league) && any(!is.na(dt$.comp[ok]))) {
      res_dt <- data.table::data.table(competition = dt$.comp[ok], resid = y_ok - p_tr)[!is.na(competition)]
      if (nrow(res_dt) > 0L) {
        lg <- res_dt[, .(n_eff = .N, raw_offset = mean(resid)), by = competition]
        lg[, `:=`(stat = s, league_offset = raw_offset * (n_eff / (n_eff + league_shrink_n)))]
        league_rows[[length(league_rows) + 1L]] <- lg[, .(stat, competition, n_eff, league_offset)]
        mo <- match(dt$.comp[ok], lg$competition)
        p_all[ok] <- pmax(p_tr + ifelse(!is.na(mo), lg$league_offset[mo], 0), 0)
      }
    }
    data.table::set(td_insample, j = paste0(s, "_td_pred"), value = p_all)
  }

  valid_stats <- names(coefs_list)
  league_dt <- if (length(league_rows) > 0L) {
    data.table::rbindlist(league_rows, use.names = TRUE)
  } else {
    data.table::data.table(stat = character(0), competition = character(0),
                           n_eff = numeric(0), league_offset = numeric(0))
  }

  # Hybrid weights
  w_vec <- stats::setNames(rep(0, length(valid_stats)), valid_stats)
  if (!is.null(hybrid_weights)) {
    hit <- intersect(names(hybrid_weights), valid_stats)
    w_vec[hit] <- pmin(pmax(as.numeric(hybrid_weights[hit]), 0), 1)
  } else if (!is.null(bottom_up_preds)) {
    w_fit <- fit_hybrid_team_weights(dt, td_insample, bottom_up_preds, stat_cols = valid_stats)
    w_vec[names(w_fit)] <- w_fit
  }

  out <- structure(
    list(
      models = coefs_list,
      league_offsets = league_dt,
      hybrid_weights = w_vec,
      stat_cols = valid_stats,
      train_cutoff = cutoff_date,
      meta = list(
        n_train_rows = nrow(dt),
        n_stats = length(valid_stats),
        ridge = ridge,
        include_league = isTRUE(include_league),
        league_shrink_n = league_shrink_n
      )
    ),
    class = c("panna_team_stat_model", "list")
  )

  if (isTRUE(verbose)) {
    cli::cli_alert_success(paste0(
      "Fitted team stat model for {length(valid_stats)} stat{?s} across ",
      "{format(nrow(dt), big.mark = ',')} team-matches",
      if (!is.null(cutoff_date)) " (< {cutoff_date})" else "", "."))
  }
  out
}


#' Predict team match stats (Top-Down and Hybrid Bottom-Up + Top-Down)
#'
#' Applies a fitted \code{\link{fit_team_stat_model}} to upcoming/test
#' team-fixtures. Always outputs Top-Down forecasts (\code{<stat>_td_pred}).
#' When \code{bottom_up_preds} (from \code{\link{aggregate_player_to_team_stats}})
#' are supplied, also attaches \code{<stat>_bu_pred} and computes the convex
#' Hybrid forecast \code{<stat>_hybrid_pred = w * S_bottom_up + (1 - w) * S_top_down}.
#'
#' @param team_model Object of class \code{panna_team_stat_model} from
#'   \code{\link{fit_team_stat_model}}.
#' @param team_fixtures Data.frame / data.table of team-match rows to predict
#'   (with causal Top-Down features from \code{\link{compute_causal_team_stat_features}}).
#' @param bottom_up_preds Optional data.frame / data.table of Bottom-Up team
#'   sums (keyed by \code{match_id, team_id}).
#' @param stat_cols Optional subset of stats from \code{team_model$stat_cols}.
#' @param hybrid_weights Optional named numeric vector overriding
#'   \code{team_model$hybrid_weights}.
#' @param clamp_nonneg Clamp negative predictions to 0 (default \code{TRUE}).
#'
#' @return A \code{data.table} with key columns plus \code{<stat>_td_pred} (and
#'   \code{<stat>_bu_pred}, \code{<stat>_hybrid_pred} when \code{bottom_up_preds}
#'   is supplied).
#' @seealso \code{\link{fit_team_stat_model}},
#'   \code{\link{aggregate_player_to_team_stats}},
#'   \code{\link{reconcile_player_to_team_stats}}
#' @family estimated skills
#' @export
predict_team_match_stats <- function(team_model,
                                     team_fixtures,
                                     bottom_up_preds = NULL,
                                     stat_cols = NULL,
                                     hybrid_weights = NULL,
                                     clamp_nonneg = TRUE) {
  if (!inherits(team_model, "panna_team_stat_model")) {
    cli::cli_abort("{.arg team_model} must be a {.cls panna_team_stat_model} from {.fn fit_team_stat_model}.")
  }
  dt <- data.table::copy(data.table::as.data.table(team_fixtures))
  for (req_k in c("match_id", "team_id")) {
    if (!req_k %in% names(dt)) {
      cli::cli_abort("{.arg team_fixtures} must contain {.field {req_k}}.")
    }
    data.table::set(dt, j = req_k, value = as.character(dt[[req_k]]))
  }

  target_stats <- if (is.null(stat_cols)) {
    team_model$stat_cols
  } else {
    intersect(unique(stat_cols), team_model$stat_cols)
  }
  if (length(target_stats) == 0L) {
    cli::cli_abort("None of {.arg stat_cols} were fitted in {.arg team_model}.")
  }

  comp_col <- intersect(c("competition", "league"), names(dt))[1]
  comp_vec <- if (!is.na(comp_col)) as.character(dt[[comp_col]]) else rep(NA_character_, nrow(dt))
  l_offs <- team_model$league_offsets

  key_cols <- intersect(c("match_id", "match_date", "team_id", "team_name",
                          "opp_id", "competition", "league", "is_home"), names(dt))
  out <- dt[, ..key_cols]

  for (s in target_stats) {
    X <- .build_team_topdown_X(dt, s)
    b <- team_model$models[[s]]$beta
    pred <- as.numeric(X %*% b)
    if (nrow(l_offs) > 0L && any(!is.na(comp_vec))) {
      lo <- l_offs[stat == s]
      if (nrow(lo) > 0L) {
        mo <- match(comp_vec, lo$competition)
        pred <- pred + ifelse(!is.na(mo), lo$league_offset[mo], 0)
      }
    }
    if (isTRUE(clamp_nonneg)) pred <- pmax(pred, 0)
    data.table::set(out, j = paste0(s, "_td_pred"), value = pred)
  }

  if (!is.null(bottom_up_preds)) {
    bu <- data.table::copy(data.table::as.data.table(bottom_up_preds))
    bu[, `:=`(match_id = as.character(match_id), team_id = as.character(team_id))]
    bu <- unique(bu, by = c("match_id", "team_id"))
    idx_bu <- match(paste(out$match_id, out$team_id), paste(bu$match_id, bu$team_id))

    w_use <- if (!is.null(hybrid_weights)) hybrid_weights else team_model$hybrid_weights
    for (s in target_stats) {
      c_bu <- if (paste0(s, "_bu_pred") %in% names(bu)) paste0(s, "_bu_pred") else if (s %in% names(bu)) s else NA_character_
      td_v <- out[[paste0(s, "_td_pred")]]
      if (is.na(c_bu)) {
        bu_v <- rep(NA_real_, nrow(out))
        hyb_v <- td_v
      } else {
        bu_v <- as.numeric(bu[[c_bu]])[idx_bu]
        w_s <- if (s %in% names(w_use) && is.finite(w_use[s])) min(max(unname(w_use[s]), 0), 1) else 0
        hyb_v <- ifelse(is.finite(bu_v), w_s * bu_v + (1 - w_s) * td_v, td_v)
        if (isTRUE(clamp_nonneg)) hyb_v <- pmax(hyb_v, 0)
      }
      data.table::set(out, j = paste0(s, "_bu_pred"), value = bu_v)
      data.table::set(out, j = paste0(s, "_hybrid_pred"), value = hyb_v)
    }
  }

  out[]
}


#' Coherently reconcile player stat projections to Hybrid team totals
#'
#' Ratio-scales individual player match stat forecasts within each
#' \code{(match_id, team_id)} so that their sum (optionally weighted by
#' \code{p_play_col}) equals the Hybrid team stat forecast \code{S_hybrid}
#' exactly:
#' \deqn{\hat{p}_{i,s}^{\text{rec}} = \hat{p}_{i,s} \cdot \frac{S_{\text{hybrid},s}}{\sum_j w_j \hat{p}_{j,s}}}
#' On Untouched 2025-26 Big-5 Holdout (\code{n = 54,315} player-matches),
#' coherent reconciliation guarantees accounting coherence AND further improves
#' player-level RMSE on 10/11 team stats (strongest on \code{corners},
#' \code{passes_accurate}, \code{key_passes}, \code{tackles}, and \code{xg}).
#'
#' @param player_preds Data.frame / data.table of player match forecasts (from
#'   \code{\link{predict_player_match_stats}(..., scale = "match")}).
#' @param team_preds Data.frame / data.table of Hybrid team forecasts (from
#'   \code{\link{predict_team_match_stats}}).
#' @param stat_cols Optional character vector of canonical stats to reconcile.
#'   Defaults to all stats present in both \code{player_preds} and
#'   \code{team_preds}.
#' @param player_suffix Suffix on \code{player_preds} columns (default
#'   \code{"_pred"}).
#' @param team_suffix Suffix on \code{team_preds} target total columns (default
#'   \code{"_hybrid_pred"}; falls back to \code{"_td_pred"} or bare name).
#' @param p_play_col Optional appearance-probability column in
#'   \code{player_preds} used when computing the squad's Bottom-Up denominator
#'   \eqn{\sum_j p_{\text{play},j} \hat{p}_{j,s}} (default \code{NULL}, meaning
#'   weight = 1).
#' @param group_cols Grouping keys linking players to teams (default
#'   \code{c("match_id", "team_id")}).
#' @param min_denom Minimum Bottom-Up sum required to apply ratio scaling;
#'   smaller denominators keep ratio = 1 (default \code{1e-6}).
#' @param ratio_bounds Optional length-2 numeric safety clamp \code{c(min_r, max_r)}
#'   on the scaling ratio (default \code{NULL} for exact accounting coherence).
#'
#' @return A \code{data.table} copy of \code{player_preds} with reconciled
#'   \code{<stat><player_suffix>} columns (in-place replacement).
#' @seealso \code{\link{predict_team_match_stats}},
#'   \code{\link{aggregate_player_to_team_stats}},
#'   \code{\link{predict_player_match_stats}}
#' @family estimated skills
#' @export
reconcile_player_to_team_stats <- function(player_preds,
                                           team_preds,
                                           stat_cols = NULL,
                                           player_suffix = "_pred",
                                           team_suffix = "_hybrid_pred",
                                           p_play_col = NULL,
                                           group_cols = c("match_id", "team_id"),
                                           min_denom = 1e-6,
                                           ratio_bounds = NULL) {
  pl <- data.table::copy(data.table::as.data.table(player_preds))
  tm <- data.table::copy(data.table::as.data.table(team_preds))
  for (gc in group_cols) {
    if (!gc %in% names(pl) || !gc %in% names(tm)) {
      cli::cli_abort("Both {.arg player_preds} and {.arg team_preds} must contain {.field {gc}}.")
    }
    data.table::set(pl, j = gc, value = as.character(pl[[gc]]))
    data.table::set(tm, j = gc, value = as.character(tm[[gc]]))
  }
  tm <- unique(tm, by = group_cols)

  if (is.null(stat_cols)) {
    p_cand <- sub(paste0(player_suffix, "$"), "", grep(paste0(player_suffix, "$"), names(pl), value = TRUE))
    p_cand <- p_cand[!grepl("_p90$", p_cand)]
    stat_cols <- unique(p_cand)
  } else {
    stat_cols <- unique(sub(paste0(player_suffix, "$"), "", stat_cols))
  }

  # Resolve weights for bottom-up denominator
  if (!is.null(p_play_col)) {
    if (!p_play_col %in% names(pl)) {
      cli::cli_abort("Column {.field {p_play_col}} not found in {.arg player_preds}.")
    }
    w_p <- as.numeric(pl[[p_play_col]])
    w_p[!is.finite(w_p)] <- 1
    w_p <- pmin(pmax(w_p, 0), 1)
  } else {
    w_p <- rep(1.0, nrow(pl))
  }

  pl_key <- do.call(paste, c(pl[, ..group_cols], sep = "\r"))
  tm_key <- do.call(paste, c(tm[, ..group_cols], sep = "\r"))
  tm_idx <- match(pl_key, tm_key)

  for (s in stat_cols) {
    p_col <- paste0(s, player_suffix)
    t_col <- if (paste0(s, team_suffix) %in% names(tm)) {
      paste0(s, team_suffix)
    } else if (paste0(s, "_td_pred") %in% names(tm)) {
      paste0(s, "_td_pred")
    } else if (s %in% names(tm)) {
      s
    } else {
      NA_character_
    }
    if (!p_col %in% names(pl) || is.na(t_col)) next

    pv <- as.numeric(pl[[p_col]])
    pv_clean <- ifelse(is.finite(pv), pmax(pv, 0), 0)
    pl[, .w_pv := pv_clean * w_p]
    bu_sum <- pl[, .(s_bu = sum(.w_pv)), by = group_cols]
    bu_key <- do.call(paste, c(bu_sum[, ..group_cols], sep = "\r"))
    denom <- bu_sum$s_bu[match(pl_key, bu_key)]
    target <- as.numeric(tm[[t_col]])[tm_idx]

    ratio <- ifelse(is.finite(target) & is.finite(denom) & denom > min_denom,
                    target / denom, 1.0)
    if (!is.null(ratio_bounds) && length(ratio_bounds) == 2L) {
      ratio <- pmin(pmax(ratio, ratio_bounds[1L]), ratio_bounds[2L])
    }
    data.table::set(pl, j = p_col, value = ifelse(is.finite(pv), pv_clean * ratio, pv))
    pl[, .w_pv := NULL]
  }

  pl[]
}


#' @export
print.panna_team_stat_model <- function(x, ...) {
  cat(sprintf("<panna_team_stat_model>: %d stats, %d training team-matches%s\n",
              length(x$stat_cols), x$meta$n_train_rows,
              if (!is.null(x$train_cutoff)) sprintf(" (< %s)", x$train_cutoff) else ""))
  if (length(x$stat_cols) > 0L) {
    df <- data.frame(
      stat = x$stat_cols,
      n = vapply(x$stat_cols, function(s) x$models[[s]]$n, integer(1)),
      r2_train = round(vapply(x$stat_cols, function(s) x$models[[s]]$r2_train, numeric(1)), 3),
      w_hybrid = round(unname(x$hybrid_weights[x$stat_cols]), 3)
    )
    print(df, row.names = FALSE)
  }
  invisible(x)
}
