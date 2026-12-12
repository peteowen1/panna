# Next-Game Player Stat Forecast Matchup, Minutes & Competition Calibration
# ============================================================================
# Causal Bayesian decay skills (estimate_player_skills()) beat raw prior-season
# averages on core stats, and adding strictly causal pre-match context + club
# expected minutes delivers consistent OOS MAE & RMSE gains across all 10 top
# counting stats plus xG/xA:
#   1. Club Expected Minutes model (`fit_club_expected_minutes()` /
#      `predict_club_expected_minutes()`): predicts pre-match E[mins | plays]
#      from exponentially-decayed start/sub history, recent minutes (last 1/5/10),
#      position group, home/away, Elo differential, short rest, 9-day fatigue,
#      and midweek European congestion (UCL/UEL/Conference League).
#   2. Causal opponent-conceded log-ratios (`log_opp_<stat>`), exponentially
#      decayed (half-life = 10 matches, shrunk to league norm with pseudo = 4).
#   3. Team match-context goal anchor (`log_pred_team_goals`,
#      `log_pred_opp_goals`) from pre-match team expected goals.
#   4. Position-stratified direct match-count ridge regression
#      (`target_mode = "count"`) and per-90 WLS ridge (`target_mode = "per90"`),
#      with multiplicative `base * context` interactions and competition offsets.
#
# All parameters are fitted strictly on matches before `train_cutoff` (zero
# temporal leakage) and applied cleanly to causal player skills.


#' Default stat columns for next-game player stat forecasting
#'
#' Core player match-stat targets (per-90 rates or match counts). Callers may
#' pass bare stat names (e.g. \code{"goals"}, \code{"xg"}, \code{"key_passes"})
#' or any custom stat columns present in \code{match_stats} and \code{skills}.
#'
#' @keywords internal
FORECAST_DEFAULT_STATS <- c(
  "goals", "xg", "assists", "xa", "shots", "shots_on_target",
  "passes_accurate", "key_passes", "touches", "tackles",
  "interceptions", "clearances", "fouls", "saves", "corners"
)

#' Specialist 8-bucket role levels used for Phase 2 player stat forecasting
#' @keywords internal
FORECAST_ROLE8_LEVELS <- c("GK", "CB", "FB", "DM", "CM", "AM", "W", "ST")

#' Attacking and dead-ball stats eligible for causal set-piece taker features
#' @keywords internal
FORECAST_SETPIECE_STATS <- c(
  "goals", "xg", "assists", "xa", "shots", "shots_on_target",
  "passes_accurate", "key_passes", "touches", "corners"
)

#' Stats excluded from teammate-absence usage vacuum (opponent-driven volume)
#' @keywords internal
FORECAST_VACUUM_SKIP_STATS <- c("clearances", "touches", "saves")

#' Default European club competitions used for midweek congestion features
#' @keywords internal
FORECAST_EURO_COMPS <- c("UCL", "UEL", "Conference_League", "UEFA_Super_Cup")


# Normalize a position string (Opta full names or 4-group codes) to GK/DEF/MID/FWD
.forecast_pos_group <- function(pos) {
  p <- trimws(as.character(pos))
  out <- .simplify_position(p)
  already <- p %chin% c("GK", "DEF", "MID", "FWD")
  out[already] <- p[already]
  out
}


# Resolve 8-bucket specialist role (GK, CB, FB, DM, CM, AM, W, ST) from a table.
# In "confirmed" mode prefers announced starter role8 (confirmed_role8 / match_role8
# / position+position_side); in "prematch" mode strictly uses causal asof_role8
# (or pre-supplied role8), falling back cleanly to 4-group mapping when absent.
.forecast_resolve_role8 <- function(dt, xi_mode = c("prematch", "confirmed")) {
  xi_mode <- match.arg(xi_mode)
  n <- nrow(dt)
  r8 <- rep(NA_character_, n)

  cand_cols <- if (xi_mode == "confirmed") {
    c("confirmed_role8", "match_role8", "asof_role8", "role8")
  } else {
    c("asof_role8", "role8")
  }
  for (cc in intersect(cand_cols, names(dt))) {
    miss <- is.na(r8)
    if (!any(miss)) break
    v <- trimws(as.character(dt[[cc]][miss]))
    ok <- v %chin% FORECAST_ROLE8_LEVELS
    r8[miss][ok] <- v[ok]
  }

  # In confirmed mode, derive starter role8 directly from position + position_side
  if (xi_mode == "confirmed" && all(c("position", "position_side") %in% names(dt)) && any(is.na(r8))) {
    is_st <- if ("is_starter" %in% names(dt)) {
      dt$is_starter %in% c(TRUE, 1L, 1)
    } else if ("gameStarted" %in% names(dt)) {
      dt$gameStarted %in% c(TRUE, 1L, 1)
    } else {
      rep(TRUE, n)
    }
    need <- is.na(r8) & is_st
    if (any(need)) {
      pr <- position_roles(dt$position[need], dt$position_side[need])$role8
      r8[need] <- pr
    }
  }

  # Fallback to coarse role4 -> role8 mapping so output is never NA
  if (any(is.na(r8))) {
    pg <- rep(NA_character_, n)
    for (pc in intersect(c("pos_group", "asof_role4", "confirmed_role4", "position", "primary_position"), names(dt))) {
      miss_p <- is.na(pg)
      if (any(miss_p)) pg[miss_p] <- .forecast_pos_group(dt[[pc]][miss_p])
    }
    pg[is.na(pg)] <- "MID"
    map4to8 <- c(GK = "GK", DEF = "CB", MID = "CM", FWD = "ST")
    miss <- is.na(r8)
    r8[miss] <- unname(map4to8[pg[miss]])
  }
  r8[is.na(r8) | !(r8 %chin% FORECAST_ROLE8_LEVELS)] <- "CM"
  r8
}


# Check whether a table has genuine role8 signal beyond coarse 4-group codes
.forecast_has_role8 <- function(dt) {
  any(c("asof_role8", "confirmed_role8", "match_role8", "role8") %in% names(dt)) ||
    all(c("position", "position_side") %in% names(dt))
}


# Resolve canonical stat name and matching realized/skill columns.
# Accepts bare names ("goals", "xg") or suffixed names ("goals_p90", "xg_per90").
.resolve_forecast_stat_col <- function(stat, available_cols) {
  base <- sub("(_p90|_per90|_sk_upd)$", "", stat)
  cands <- unique(c(
    if (grepl("(_sk_upd|_p90|_per90)$", stat)) stat else character(0),
    paste0(base, "_sk_upd"),
    paste0(base, "_p90"),
    paste0(base, "_per90"),
    paste0(base, "_per90_xmetrics"),
    stat,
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


# Extract realized match count for a stat from match_stats
.extract_realized_count <- function(dt, stat, mins_vec) {
  base <- sub("(_p90|_per90)$", "", stat)
  if (base %in% names(dt)) {
    raw <- as.numeric(dt[[base]])
    raw[!is.finite(raw)] <- NA_real_
    return(raw)
  }
  p90 <- .extract_realized_p90(dt, stat, mins_vec)
  ifelse(is.finite(p90) & is.finite(mins_vec) & mins_vec > 0, p90 * mins_vec / 90, NA_real_)
}


# Fast strictly-past exponentially-decayed sum by match index (O(n))
.forecast_ew_index <- function(x, hl) {
  n <- length(x)
  out <- numeric(n)
  acc <- 0
  dk <- 0.5^(1 / hl)
  for (i in seq_len(n)) {
    out[i] <- acc
    acc <- dk * acc + x[i]
  }
  out
}


# Fast strictly-past exponentially-decayed sum by calendar days (O(n))
.forecast_ew_days <- function(dates, x, hl) {
  n <- length(dates)
  out <- numeric(n)
  acc <- 0
  if (n > 1L) {
    for (i in 2:n) {
      acc <- 0.5^(as.numeric(dates[i] - dates[i - 1L]) / hl) * (acc + x[i - 1L])
      out[i] <- acc
    }
  }
  out
}


# Weighted ridge-stabilized OLS solver: min_b sum(w * (y - X b)^2) + ridge * sum(b[-1]^2)
.fit_wls_ridge <- function(X, y, w = NULL, ridge = 1e-4) {
  p <- ncol(X)
  if (!is.null(w)) {
    w_norm <- w / mean(w)
    Xw <- X * sqrt(w_norm)
    yw <- y * sqrt(w_norm)
  } else {
    Xw <- X
    yw <- y
  }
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


# Safe numeric extraction with finite fallback
.forecast_safe_num <- function(dt, col, default = 0) {
  if (is.na(col) || !col %in% names(dt)) return(rep(default, nrow(dt)))
  v <- as.numeric(dt[[col]])
  v[!is.finite(v)] <- default
  v
}


# Resolve causal opponent-conceded log-ratio column for a stat
.resolve_opp_log_col <- function(dt, stat) {
  base <- sub("(_p90|_per90)$", "", stat)
  cands <- c(paste0("log_opp_", base), paste0("opp_allowed_", base), paste0("log_opp_", stat))
  hit <- intersect(cands, names(dt))
  if (length(hit) > 0L) .forecast_safe_num(dt, hit[1L], 0) else rep(0, nrow(dt))
}


# Resolve causal team match-context expected goal log-ratios
.resolve_goal_anchor <- function(dt, which = c("team", "opp")) {
  which <- match.arg(which)
  if (which == "team") {
    if ("log_pred_team_goals" %in% names(dt)) return(.forecast_safe_num(dt, "log_pred_team_goals", 0))
    if ("pred_team_goals" %in% names(dt)) {
      v <- pmin(pmax(.forecast_safe_num(dt, "pred_team_goals", 1.35), 0.25), 4.5)
      return(log(v / 1.35))
    }
  } else {
    if ("log_pred_opp_goals" %in% names(dt)) return(.forecast_safe_num(dt, "log_pred_opp_goals", 0))
    if ("pred_opp_goals" %in% names(dt)) {
      v <- pmin(pmax(.forecast_safe_num(dt, "pred_opp_goals", 1.35), 0.25), 4.5)
      return(log(v / 1.35))
    }
  }
  rep(0, nrow(dt))
}


#' Compute strictly causal pre-match features for Football player stat forecasting
#'
#' Builds strictly pre-match (\code{< match_date}) features from historical
#' player-match appearances across club competitions:
#' \itemize{
#'   \item \strong{Minutes & role history}: \code{m5}, \code{m10},
#'     \code{prev_mins}, \code{prev_started}, \code{st5}, \code{st10},
#'     \code{p_start_ew}, \code{ms_hat}, \code{msb_hat}, \code{em_prior_mix},
#'     and \code{in_season_apps_prior}.
#'   \item \strong{Rest days & European congestion}: \code{team_short_rest},
#'     \code{player_short_rest}, \code{prev_played_euro},
#'     \code{next_is_euro_4d} (schedule lookahead for known upcoming European
#'     fixtures within 4 days), and \code{player_mins_9d}.
#'   \item \strong{Opponent-conceded log-ratios} (\code{log_opp_<stat>}):
#'     exponentially decayed (\code{opp_half_life} matches, shrunk with
#'     \code{opp_pseudo} pseudo-matches) of what the opponent conceded relative
#'     to the decayed competition norm.
#' }
#'
#' @param match_stats Data.frame / data.table of historical player-match rows
#'   with \code{match_id}, \code{match_date}, \code{player_id}, \code{team_id},
#'   \code{total_minutes} (or \code{minsPlayed}/\code{minutes_played}), and
#'   target stat count columns. Optional: \code{competition}/\code{league},
#'   \code{is_starter}/\code{gameStarted}, \code{position}.
#' @param stat_cols Character vector of target stat count columns for causal
#'   opponent-conceded ratios. Defaults to \code{FORECAST_DEFAULT_STATS}
#'   intersected with columns present in \code{match_stats}.
#' @param opp_half_life Numeric half-life in team matches for opponent conceded
#'   decay (default \code{10}).
#' @param opp_pseudo Numeric pseudo-match shrinkage weight toward league norm
#'   (default \code{4}).
#' @param league_half_life_days Numeric half-life in calendar days for decayed
#'   competition norm (default \code{90}).
#' @param euro_comps Character vector of European club competition codes used
#'   for midweek congestion indicators (default \code{FORECAST_EURO_COMPS}).
#'
#' @return A \code{data.table} copy of \code{match_stats} augmented with
#'   strictly causal minutes, rest/congestion, and \code{log_opp_<stat>}
#'   columns.
#' @seealso \code{\link{fit_club_expected_minutes}},
#'   \code{\link{fit_stat_matchup_adjustments}}
#' @family estimated skills
#' @export
compute_causal_football_stat_features <- function(match_stats,
                                                  stat_cols = NULL,
                                                  opp_half_life = 10,
                                                  opp_pseudo = 4,
                                                  league_half_life_days = 90,
                                                  euro_comps = FORECAST_EURO_COMPS) {
  dt <- data.table::copy(data.table::as.data.table(match_stats))
  req <- c("match_id", "match_date", "player_id", "team_id")
  miss <- setdiff(req, names(dt))
  if (length(miss) > 0L) {
    cli::cli_abort("{.arg match_stats} missing required columns: {paste(miss, collapse = ', ')}.")
  }
  min_col <- intersect(c("total_minutes", "minsPlayed", "minutes_played", "minutes"), names(dt))[1]
  if (is.na(min_col)) {
    cli::cli_abort("{.arg match_stats} must contain {.field total_minutes}, {.field minsPlayed}, or {.field minutes_played}.")
  }
  dt[, player_id := as.character(player_id)]
  dt[, team_id := as.character(team_id)]
  dt[, .md := as.Date(substr(as.character(match_date), 1, 10))]
  dt[, .mins := as.numeric(get(min_col))]
  dt[!is.finite(.mins), .mins := 0]
  dt[, .sey := data.table::fifelse(
    data.table::month(.md) >= 7L,
    data.table::year(.md) + 1L,
    data.table::year(.md)
  )]

  comp_col <- intersect(c("competition", "league"), names(dt))[1]
  dt[, .comp := if (!is.na(comp_col)) as.character(get(comp_col)) else "ALL"]
  dt[is.na(.comp) | !nzchar(.comp), .comp := "ALL"]

  if ("is_starter" %in% names(dt)) {
    dt[, .st := as.integer(is_starter %in% c(TRUE, 1L, 1))]
  } else if ("gameStarted" %in% names(dt)) {
    dt[, .st := as.integer(gameStarted %in% c(TRUE, 1L, 1))]
  } else {
    dt[, .st := as.integer(.mins >= 60)]
  }

  # 1. Team schedule rest & European congestion (strictly pre-match schedule)
  tm_s <- unique(dt[, .(team_id, match_id, .md, .comp)], by = c("team_id", "match_id"))
  data.table::setorder(tm_s, team_id, .md, match_id)
  tm_s[, `:=`(
    team_days_rest = as.numeric(.md - data.table::shift(.md)),
    next_md = data.table::shift(.md, type = "lead"),
    next_comp = data.table::shift(.comp, type = "lead")
  ), by = team_id]
  tm_s[, `:=`(
    team_short_rest = as.integer(!is.na(team_days_rest) & team_days_rest <= 4),
    next_is_euro_4d = as.integer(!is.na(next_comp) & next_comp %in% euro_comps &
                                   as.numeric(next_md - .md) <= 4)
  )]
  tm_s[is.na(team_short_rest), team_short_rest := 0L]
  tm_s[is.na(next_is_euro_4d), next_is_euro_4d := 0L]

  # 2. Player minutes, start probability, rest & 9-day fatigue (played rows only, strictly prior)
  pl <- dt[.mins > 0, .(player_id, match_id, .md, .sey, .comp, .st, .mins)]
  pl <- unique(pl, by = c("player_id", "match_id"))
  data.table::setorder(pl, player_id, .md, match_id)
  pl[, `:=`(
    player_days_rest = as.numeric(.md - data.table::shift(.md)),
    prev_mins = data.table::shift(.mins),
    prev_started = data.table::shift(.st),
    prev_played_euro = as.integer(data.table::shift(.comp) %in% euro_comps &
                                    data.table::shift(.mins) >= 45 &
                                    as.numeric(.md - data.table::shift(.md)) <= 5),
    m5 = data.table::shift(data.table::frollmean(.mins, 5L, align = "right", partial = TRUE)),
    m10 = data.table::shift(data.table::frollmean(.mins, 10L, align = "right", partial = TRUE)),
    st5 = data.table::shift(data.table::frollmean(.st, 5L, align = "right", partial = TRUE)),
    st10 = data.table::shift(data.table::frollmean(.st, 10L, align = "right", partial = TRUE)),
    w_st_ew = .forecast_ew_index(as.numeric(.st == 1L), 6),
    m_st_ew = .forecast_ew_index(.mins * as.numeric(.st == 1L), 6),
    w_sb_ew = .forecast_ew_index(as.numeric(.st == 0L), 6),
    m_sb_ew = .forecast_ew_index(.mins * as.numeric(.st == 0L), 6),
    w_all_ew = .forecast_ew_index(rep(1, .N), 5),
    st_ew_num = .forecast_ew_index(as.numeric(.st == 1L), 5),
    mins_prev1 = data.table::fifelse(!is.na(data.table::shift(.md)) &
                                       as.numeric(.md - data.table::shift(.md)) <= 5,
                                     data.table::shift(.mins), 0),
    mins_prev2 = data.table::fifelse(!is.na(data.table::shift(.md, 2L)) &
                                       as.numeric(.md - data.table::shift(.md, 2L)) <= 9,
                                     data.table::shift(.mins, 2L), 0)
  ), by = player_id]
  pl[, `:=`(
    in_season_apps_prior = seq_len(.N) - 1L,
    in_season_mins_prior = data.table::shift(cumsum(.mins), 1L, fill = 0)
  ), by = .(player_id, .sey)]
  pl[, `:=`(
    ms_hat = data.table::fifelse(w_st_ew > 0.2, (m_st_ew + 0.5 * 82) / (w_st_ew + 0.5), 82),
    msb_hat = data.table::fifelse(w_sb_ew > 0.2, (m_sb_ew + 0.5 * 20) / (w_sb_ew + 0.5), 20),
    p_start_ew = data.table::fifelse(w_all_ew > 0.1, (st_ew_num + 0.5 * 0.72) / (w_all_ew + 0.5), 0.72),
    player_short_rest = as.integer(!is.na(player_days_rest) & player_days_rest <= 4 & prev_mins >= 45),
    player_mins_9d = mins_prev1 + mins_prev2
  )]
  pl[is.na(prev_played_euro), prev_played_euro := 0L]
  pl[is.na(player_short_rest), player_short_rest := 0L]
  pl[, em_prior_mix := p_start_ew * ms_hat + (1 - p_start_ew) * msb_hat]

  pl_keep <- c("player_id", "match_id", "player_days_rest", "prev_mins", "prev_started",
               "prev_played_euro", "m5", "m10", "st5", "st10", "ms_hat", "msb_hat",
               "p_start_ew", "em_prior_mix", "player_short_rest", "player_mins_9d",
               "in_season_apps_prior", "in_season_mins_prior")
  drop_pl <- intersect(setdiff(pl_keep, c("player_id", "match_id")), names(dt))
  if (length(drop_pl)) dt[, (drop_pl) := NULL]
  dt <- merge(dt, pl[, ..pl_keep], by = c("player_id", "match_id"), all.x = TRUE, sort = FALSE)

  # Fill strictly-prior played history onto unused-sub rows (total_minutes == 0)
  un_idx <- which(dt$.mins <= 0)
  if (length(un_idx) > 0L && nrow(pl) > 0L) {
    pl_last <- pl[, .(player_id, .md_int = as.integer(.md),
                      prev_mins, prev_started, prev_played_euro, m5, m10, st5, st10,
                      ms_hat, msb_hat, p_start_ew, em_prior_mix, player_short_rest,
                      player_mins_9d)]
    data.table::setorder(pl_last, player_id, .md_int)
    pl_last <- unique(pl_last, by = c("player_id", ".md_int"), fromLast = TRUE)
    data.table::setkey(pl_last, player_id, .md_int)
    q_un <- data.table::data.table(player_id = dt$player_id[un_idx],
                                   .md_int = as.integer(dt$.md[un_idx]) - 1L)
    hit <- pl_last[q_un, on = .(player_id, .md_int), roll = Inf]
    fill_cols <- c("prev_mins", "prev_started", "prev_played_euro", "m5", "m10", "st5", "st10",
                   "ms_hat", "msb_hat", "p_start_ew", "em_prior_mix", "player_short_rest",
                   "player_mins_9d")
    for (fc in fill_cols) {
      v <- dt[[fc]]
      v[un_idx] <- hit[[fc]]
      data.table::set(dt, j = fc, value = v)
    }
  }

  # 2b. Causal squad & bench sub-on appearance rates (all squad rows including unused subs)
  sq <- unique(dt[, .(player_id, match_id, .md, .st, .played = as.integer(.mins > 0), .mins)],
               by = c("player_id", "match_id"))
  data.table::setorder(sq, player_id, .md, match_id)
  sq[, `:=`(
    .w_sq_ew = .forecast_ew_index(rep(1, .N), 8),
    .play_sq_ew = .forecast_ew_index(.played, 8),
    .w_bn_ew = .forecast_ew_index(as.numeric(.st == 0L), 8),
    .sub_on_ew = .forecast_ew_index(as.numeric(.st == 0L & .played == 1L), 8),
    .m_all_sq_ew = .forecast_ew_index(.mins, 8)
  ), by = player_id]
  sq[, `:=`(
    p_play_sq_ew = (.play_sq_ew + 1.0 * 0.73) / (.w_sq_ew + 1.0),
    p_sub_on_ew  = (.sub_on_ew + 1.5 * 0.45) / (.w_bn_ew + 1.5),
    m_all_sq_hat = (.m_all_sq_ew + 1.0 * 50) / (.w_sq_ew + 1.0)
  )]
  sq_keep <- c("player_id", "match_id", "p_play_sq_ew", "p_sub_on_ew", "m_all_sq_hat")
  drop_sq <- intersect(setdiff(sq_keep, c("player_id", "match_id")), names(dt))
  if (length(drop_sq)) dt[, (drop_sq) := NULL]
  dt <- merge(dt, sq[, ..sq_keep], by = c("player_id", "match_id"), all.x = TRUE, sort = FALSE)

  # 2c. Strictly causal asof_role8 & confirmed_role8 (when position + position_side present)
  if (all(c("position", "position_side") %in% names(dt))) {
    pr <- position_roles(dt$position, dt$position_side)
    dt[, .mr8 := pr$role8]
    votes <- dt[!is.na(.mr8) & .mins > 0,
                .(m = sum(.mins)),
                by = .(player_id, code = .mr8, md = as.integer(.md))]
    if (nrow(votes) > 0L) {
      data.table::setorder(votes, player_id, code, md)
      votes[, cs := cumsum(m), by = .(player_id, code)]
      data.table::setkey(votes, player_id, code, md)
      queries <- unique(dt[, .(player_id, md = as.integer(.md))])
      pc <- unique(votes[, .(player_id, code)])
      q <- pc[queries, on = "player_id", allow.cartesian = TRUE, nomatch = NULL]
      if (nrow(q) > 0L) {
        q[, before := votes[.(q$player_id, q$code, q$md - 1L), cs, roll = TRUE]]
        q[, win_start := votes[.(q$player_id, q$code, q$md - 366L), cs, roll = TRUE]]
        q[is.na(before), before := 0]
        q[is.na(win_start), win_start := 0]
        q[, win := before - win_start]
        tot <- q[, .(win_tot = sum(win), all_tot = sum(before)), by = .(player_id, md)]
        q[tot, `:=`(win_tot = i.win_tot, all_tot = i.all_tot), on = c("player_id", "md")]
        q[, score := data.table::fifelse(win_tot > 0, win, before)]
        q[, lev := match(code, FORECAST_ROLE8_LEVELS)]
        data.table::setorder(q, player_id, md, -score, lev)
        best_r8 <- q[score > 0, .(asof_role8 = code[1L]), by = .(player_id, md)]
        drop_r8 <- intersect(c("asof_role8", "confirmed_role8"), names(dt))
        if (length(drop_r8)) dt[, (drop_r8) := NULL]
        dt[, .md_int := as.integer(.md)]
        dt[best_r8, asof_role8 := i.asof_role8, on = c("player_id", ".md_int" = "md")]
        dt[, .md_int := NULL]
      } else {
        dt[, asof_role8 := NA_character_]
      }
    } else {
      dt[, asof_role8 := NA_character_]
    }
    dt[, confirmed_role8 := data.table::fifelse(.st == 1L & !is.na(.mr8), .mr8, asof_role8)]
    dt[, .mr8 := NULL]
  }

  tm_keep <- c("team_id", "match_id", "team_days_rest", "team_short_rest", "next_is_euro_4d")
  drop_tm <- intersect(setdiff(tm_keep, c("team_id", "match_id")), names(dt))
  if (length(drop_tm)) dt[, (drop_tm) := NULL]
  dt <- merge(dt, tm_s[, ..tm_keep], by = c("team_id", "match_id"), all.x = TRUE, sort = FALSE)

  # 3. Causal opponent-conceded log-ratios per stat
  if (is.null(stat_cols)) {
    stat_cols <- intersect(FORECAST_DEFAULT_STATS, names(dt))
  } else {
    stat_cols <- intersect(unique(sub("(_p90|_per90)$", "", stat_cols)), names(dt))
  }
  if (length(stat_cols) > 0L) {
    tm <- dt[, c(list(.md = .md[1], .comp = .comp[1]),
                 lapply(.SD, function(x) sum(as.numeric(x), na.rm = TRUE))),
             by = .(match_id, team_id), .SDcols = stat_cols]
    op <- tm[, c("match_id", "team_id", stat_cols), with = FALSE]
    data.table::setnames(op, c("team_id", stat_cols), c("opp_id", paste0("ag_", stat_cols)))
    tm <- merge(tm, op, by = "match_id", allow.cartesian = TRUE)[team_id != opp_id]
    # Keep only standard 2-team matches
    tm <- unique(tm, by = c("match_id", "team_id"))

    if (nrow(tm) > 0L) {
      data.table::setorder(tm, .comp, .md, match_id)
      for (s in stat_cols) {
        dl <- tm[, .(S = sum(get(s)), N = .N), by = .(.comp, .md)][order(.comp, .md)]
        dl[, `:=`(
          A = .forecast_ew_days(.md, S, league_half_life_days),
          W = .forecast_ew_days(.md, N, league_half_life_days)
        ), by = .comp]
        dl[, nrm := data.table::fifelse(W > 0, A / W, NA_real_)]
        tm[dl, on = .(.comp, .md), (paste0(".norm_", s)) := i.nrm]
      }
      data.table::setorder(tm, team_id, .comp, .md, match_id)
      tm[, .w_tm := .forecast_ew_index(rep(1, .N), opp_half_life), by = .(team_id, .comp)]
      for (s in stat_cols) {
        nrm <- tm[[paste0(".norm_", s)]]
        sa <- paste0("ag_", s)
        tm[, (paste0(".ag_ew_", s)) := .forecast_ew_index(.SD[[1]], opp_half_life),
           by = .(team_id, .comp), .SDcols = sa]
        # Safe fallback strictly using prior/neutral ratio 1.0 when league norm is not yet populated
        ag_v <- tm[[paste0(".ag_ew_", s)]]
        la <- ifelse(is.finite(nrm) & nrm > 0,
                     log((ag_v + opp_pseudo * nrm + 0.05) / ((tm$.w_tm + opp_pseudo) * nrm + 0.05)),
                     0)
        tm[, (paste0(".allow_", s)) := la]
      }
      oa <- tm[, c("match_id", "team_id", paste0(".allow_", stat_cols)), with = FALSE]
      data.table::setnames(oa, c("team_id", paste0(".allow_", stat_cols)),
                           c("opp_id", paste0("log_opp_", stat_cols)))
      tm <- merge(tm, oa, by = c("match_id", "opp_id"), all.x = TRUE)
      opp_cols <- paste0("log_opp_", stat_cols)
      for (oc in opp_cols) tm[!is.finite(get(oc)), (oc) := 0]
      drop_oc <- intersect(opp_cols, names(dt))
      if (length(drop_oc)) dt[, (drop_oc) := NULL]
      dt <- merge(dt, tm[, c("match_id", "team_id", opp_cols), with = FALSE],
                  by = c("match_id", "team_id"), all.x = TRUE, sort = FALSE)
      for (oc in opp_cols) dt[!is.finite(get(oc)), (oc) := 0]
    }
  }

  # 4. Causal tactical possession / pass-volume style (own & opponent pass share)
  pass_tot_col <- intersect(c("passes_total", "totalPass", "passes_accurate", "accuratePass"), names(dt))[1]
  pass_acc_col <- intersect(c("passes_accurate", "accuratePass", "passes_total", "totalPass"), names(dt))[1]
  if (!is.na(pass_tot_col)) {
    tm_p <- dt[, .(
      .md = .md[1L],
      .comp = .comp[1L],
      .pf = sum(as.numeric(get(pass_acc_col)), na.rm = TRUE),
      .pt = sum(as.numeric(get(pass_tot_col)), na.rm = TRUE)
    ), by = .(match_id, team_id)]
    op_p <- tm_p[, .(match_id, opp_id = team_id, .pa = .pf, .pta = .pt)]
    tm_p <- merge(tm_p, op_p, by = "match_id", allow.cartesian = TRUE)[team_id != opp_id]
    tm_p <- unique(tm_p, by = c("match_id", "team_id"))
    if (nrow(tm_p) > 0L) {
      tm_p[, .ps_m := data.table::fifelse(.pt + .pta > 0, .pt / (.pt + .pta), 0.5)]
      data.table::setorder(tm_p, .comp, .md, match_id)
      dl_p <- tm_p[, .(S = sum(.pf), N = .N), by = .(.comp, .md)][order(.comp, .md)]
      dl_p[, `:=`(A = .forecast_ew_days(.md, S, league_half_life_days),
                  W = .forecast_ew_days(.md, N, league_half_life_days)), by = .comp]
      dl_p[, nrm := data.table::fifelse(W > 0, A / W, NA_real_)]
      tm_p[dl_p, .nrm := i.nrm, on = .(.comp, .md)]

      data.table::setorder(tm_p, team_id, .comp, .md, match_id)
      tm_p[, `:=`(
        .w = .forecast_ew_index(rep(1, .N), opp_half_life),
        .pf_ew = .forecast_ew_index(.pf, opp_half_life),
        .ps_ew = .forecast_ew_index(.ps_m, opp_half_life)
      ), by = .(team_id, .comp)]
      tm_p[, `:=`(
        .own_ps = (.ps_ew + opp_pseudo * 0.5) / (.w + opp_pseudo),
        log_own_passes_for = data.table::fifelse(
          is.finite(.nrm) & .nrm > 0,
          log((.pf_ew + opp_pseudo * .nrm + 1) / ((.w + opp_pseudo) * .nrm + 1)),
          0
        )
      )]
      opp_tac <- tm_p[, .(match_id, opp_id = team_id,
                          .opp_ps = .own_ps,
                          log_opp_passes_for = log_own_passes_for)]
      tm_p <- merge(tm_p, opp_tac, by = c("match_id", "opp_id"), all.x = TRUE)
      tm_p[!is.finite(.opp_ps), .opp_ps := 0.5]
      tm_p[!is.finite(log_opp_passes_for), log_opp_passes_for := 0]
      tm_p[, `:=`(
        own_pass_share_c = .own_ps - 0.5,
        opp_pass_share_c = .opp_ps - 0.5,
        poss_mismatch    = .own_ps - .opp_ps
      )]
      tac_cols <- c("own_pass_share_c", "opp_pass_share_c", "log_own_passes_for",
                    "log_opp_passes_for", "poss_mismatch")
      drop_tc <- intersect(tac_cols, names(dt))
      if (length(drop_tc)) dt[, (drop_tc) := NULL]
      dt <- merge(dt, tm_p[, c("match_id", "team_id", tac_cols), with = FALSE],
                  by = c("match_id", "team_id"), all.x = TRUE, sort = FALSE)
      for (tc in tac_cols) dt[!is.finite(get(tc)), (tc) := 0]
    }
  }

  # 5. Causal rolling set-piece taker shares & rates (when Opta set-piece columns exist)
  c_col <- intersect(c("corners", "cornerTaken"), names(dt))[1]
  fk_cols <- intersect(c("fk_shots", "fk_crosses", "attFreekickTotal", "freekickCross"), names(dt))
  pen_cols <- intersect(c("pen_attempts", "attPenGoal", "attPenTarget", "attPenMiss", "attPenPost"), names(dt))
  if (!is.na(c_col) || length(fk_cols) > 0L || length(pen_cols) > 0L) {
    znum <- function(v) { x <- as.numeric(v); x[!is.finite(x)] <- 0; x }
    c_vec <- if (!is.na(c_col)) znum(dt[[c_col]]) else rep(0, nrow(dt))
    fk_vec <- if (length(fk_cols) > 0L) {
      Reduce(`+`, lapply(fk_cols, function(cc) znum(dt[[cc]])))
    } else rep(0, nrow(dt))
    pen_vec <- if (length(pen_cols) > 0L) {
      if ("pen_attempts" %in% pen_cols) znum(dt$pen_attempts)
      else Reduce(`+`, lapply(pen_cols, function(cc) znum(dt[[cc]])))
    } else rep(0, nrow(dt))

    dt[, `:=`(.sp_c = c_vec, .sp_fk = fk_vec, .sp_pen = pen_vec)]
    tm_sp <- dt[, .(.tm_c = sum(.sp_c), .tm_fk = sum(.sp_fk), .tm_pen = sum(.sp_pen)),
                by = .(match_id, team_id)]
    dt <- merge(dt, tm_sp, by = c("match_id", "team_id"), all.x = TRUE, sort = FALSE)
    pl_sp <- unique(dt[.mins > 0, .(player_id, match_id, .md, .mins, .sp_c, .sp_fk, .sp_pen,
                                    .tm_c, .tm_fk, .tm_pen)], by = c("player_id", "match_id"))
    data.table::setorder(pl_sp, player_id, .md, match_id)
    pl_sp[, `:=`(
      .m_ew = .forecast_ew_index(.mins / 90, 12),
      .c_ew = .forecast_ew_index(.sp_c, 12),
      .fk_ew = .forecast_ew_index(.sp_fk, 12),
      .pen_ew = .forecast_ew_index(.sp_pen, 20),
      .tc_ew = .forecast_ew_index(.tm_c * (.mins / 90), 12),
      .tfk_ew = .forecast_ew_index(.tm_fk * (.mins / 90), 12),
      .tpen_ew = .forecast_ew_index(.tm_pen * (.mins / 90), 20)
    ), by = player_id]
    pl_sp[, `:=`(
      sp_corner_share = data.table::fifelse(.tc_ew > 1, .c_ew / (.tc_ew + 6), 0),
      sp_fk_share     = data.table::fifelse(.tfk_ew > 1, .fk_ew / (.tfk_ew + 4), 0),
      sp_pen_share    = data.table::fifelse(.tpen_ew > 0.2, .pen_ew / (.tpen_ew + 1.5), 0),
      sp_corner_p90   = .c_ew / (.m_ew + 4),
      sp_fk_p90       = .fk_ew / (.m_ew + 4),
      sp_pen_p90      = .pen_ew / (.m_ew + 8)
    )]
    sp_keep <- c("player_id", "match_id", "sp_corner_share", "sp_fk_share", "sp_pen_share",
                 "sp_corner_p90", "sp_fk_p90", "sp_pen_p90")
    drop_sp <- intersect(setdiff(sp_keep, c("player_id", "match_id")), names(dt))
    if (length(drop_sp)) dt[, (drop_sp) := NULL]
    dt <- merge(dt, pl_sp[, ..sp_keep], by = c("player_id", "match_id"), all.x = TRUE, sort = FALSE)
    for (sc in setdiff(sp_keep, c("player_id", "match_id"))) dt[!is.finite(get(sc)), (sc) := 0]
    dt[, c(".sp_c", ".sp_fk", ".sp_pen", ".tm_c", ".tm_fk", ".tm_pen") := NULL]
  }

  dt[, c(".md", ".mins", ".sey", ".comp", ".st") := NULL]
  dt[]
}


#' Compute strictly causal teammate-absence usage vacuum features for Confirmed-XI mode
#'
#' For each team-match and target stat, compares the active named starting XI's
#' summed prior player skills (excluding player \eqn{i} themselves for starters)
#' against the club's strictly prior exponentially-decayed baseline XI summed
#' skill (\code{< match_date}). Positive \code{vac_<stat>} indicates high-usage
#' teammates are absent from the starting XI, creating a usage vacuum for
#' remaining starters (strongest OOS gains on \code{corners}, \code{key_passes},
#' \code{tackles}, \code{shots}, and \code{shots_on_target}).
#'
#' @param match_stats Data.frame / data.table with \code{match_id},
#'   \code{match_date}, \code{team_id}, \code{is_starter} (or \code{gameStarted}),
#'   and causal prior skill columns (\code{<stat>_sk_upd} or \code{<stat>_p90}).
#' @param stat_cols Character vector of canonical stats. Defaults to
#'   \code{setdiff(FORECAST_DEFAULT_STATS, FORECAST_VACUUM_SKIP_STATS)}.
#' @param half_life Numeric half-life in team matches for the club's rolling
#'   baseline XI skill (default \code{8}).
#' @param clamp Numeric symmetric clamp for log-ratio vacuum values (default
#'   \code{0.6}).
#'
#' @return A \code{data.table} copy of \code{match_stats} with strictly causal
#'   \code{vac_<stat>} columns added.
#' @seealso \code{\link{compute_causal_football_stat_features}},
#'   \code{\link{update_skills_in_season_causal}},
#'   \code{\link{fit_stat_matchup_adjustments}}
#' @family estimated skills
#' @export
compute_usage_vacuum_features <- function(match_stats,
                                          stat_cols = NULL,
                                          half_life = 8,
                                          clamp = 0.6) {
  dt <- data.table::copy(data.table::as.data.table(match_stats))
  req <- c("match_id", "match_date", "team_id")
  miss <- setdiff(req, names(dt))
  if (length(miss) > 0L) {
    cli::cli_abort("{.arg match_stats} missing required columns: {paste(miss, collapse = ', ')}.")
  }
  dt[, `:=`(
    team_id = as.character(team_id),
    .md = as.Date(substr(as.character(match_date), 1, 10))
  )]
  if ("is_starter" %in% names(dt)) {
    dt[, .st := as.integer(is_starter %in% c(TRUE, 1L, 1))]
  } else if ("gameStarted" %in% names(dt)) {
    dt[, .st := as.integer(gameStarted %in% c(TRUE, 1L, 1))]
  } else {
    cli::cli_abort("{.arg match_stats} must contain {.field is_starter} or {.field gameStarted} for usage vacuum.")
  }

  if (is.null(stat_cols)) {
    stat_cols <- setdiff(FORECAST_DEFAULT_STATS, FORECAST_VACUUM_SKIP_STATS)
  } else {
    stat_cols <- unique(sub("(_p90|_per90|_sk_upd)$", "", stat_cols))
  }
  sk_map <- stats::setNames(
    vapply(stat_cols, function(s) .resolve_forecast_stat_col(s, names(dt)), character(1)),
    stat_cols
  )
  valid <- stat_cols[!is.na(sk_map)]
  if (length(valid) == 0L) {
    dt[, c(".md", ".st") := NULL]
    return(dt[])
  }

  xi_rows <- dt[.st == 1L]
  if (nrow(xi_rows) == 0L) {
    for (s in valid) data.table::set(dt, j = paste0("vac_", s), value = 0)
    dt[, c(".md", ".st") := NULL]
    return(dt[])
  }

  xi_sums <- xi_rows[, c(
    list(.md = .md[1L]),
    lapply(valid, function(s) sum(pmax(as.numeric(get(sk_map[s])), 0), na.rm = TRUE))
  ), by = .(match_id, team_id)]
  data.table::setnames(xi_sums, paste0("V", seq_along(valid) + 1L), paste0(".xi_", valid))
  data.table::setorder(xi_sums, team_id, .md, match_id)
  xi_sums[, .w_xi := .forecast_ew_index(rep(1, .N), half_life), by = team_id]

  pseudo_map <- stats::setNames(numeric(length(valid)), valid)
  for (s in valid) {
    xc <- paste0(".xi_", s)
    bc <- paste0(".bs_", s)
    xi_sums[, .tmp_ew := .forecast_ew_index(.SD[[1]], half_life), by = team_id, .SDcols = xc]
    xi_sums[, (bc) := data.table::fifelse(.w_xi > 0.5, .tmp_ew / .w_xi, get(xc))]
    xi_sums[, .tmp_ew := NULL]
    med_v <- stats::median(xi_sums[[xc]], na.rm = TRUE)
    pseudo_map[s] <- max(0.5, if (is.finite(med_v)) 0.25 * med_v else 0.5)
  }

  keep_xi <- c("match_id", "team_id", paste0(".xi_", valid), paste0(".bs_", valid))
  dt <- merge(dt, xi_sums[, ..keep_xi], by = c("match_id", "team_id"), all.x = TRUE, sort = FALSE)
  for (s in valid) {
    sk_i <- pmax(as.numeric(dt[[sk_map[s]]]), 0)
    sk_i[!is.finite(sk_i)] <- 0
    xi_s <- as.numeric(dt[[paste0(".xi_", s)]])
    bs_s <- as.numeric(dt[[paste0(".bs_", s)]])
    others_xi <- data.table::fifelse(dt$.st == 1L, pmax(xi_s - sk_i, 0), pmax(xi_s, 0))
    others_bs <- data.table::fifelse(dt$.st == 1L, pmax(bs_s - sk_i, 0), pmax(bs_s, 0))
    ps_s <- pseudo_map[s]
    vac <- ifelse(is.finite(others_xi) & is.finite(others_bs),
                  log((others_bs + ps_s) / (others_xi + ps_s)), 0)
    vac <- pmin(pmax(vac, -clamp), clamp)
    data.table::set(dt, j = paste0("vac_", s), value = vac)
  }
  drop_tmp <- c(".md", ".st", paste0(".xi_", valid), paste0(".bs_", valid))
  dt[, (intersect(drop_tmp, names(dt))) := NULL]
  dt[]
}


#' Causally update prior-season player skills with strictly-earlier in-season stats
#'
#' Blends strictly prior-season player skill rates (e.g. from
#' \code{\link{estimate_player_skills}} / \code{opta_skills.parquet}, falling
#' back to prior-season competition-by-position averages) with strictly prior
#' in-season appearances (\code{match_date < current_date}) via Bayesian
#' conjugate updating:
#' \deqn{r_{\text{upd}} = \frac{w_{\text{prior}} \cdot r_0 + \sum_{j < i} y_j}{w_{\text{prior}} + \sum_{j < i} m_j / 90}}
#'
#' @param match_stats Data.frame / data.table of historical played player-match
#'   rows containing \code{match_id}, \code{match_date}, \code{player_id},
#'   \code{total_minutes} (or \code{minsPlayed}/\code{minutes_played}), and raw
#'   stat count columns.
#' @param skills Optional data.frame / data.table of prior-season player skills
#'   keyed by \code{(player_id, season_end_year)} or \code{player_id}.
#' @param stat_cols Character vector of canonical stat names to update.
#' @param prior_90s Bayesian prior weight (in 90-minute appearances) for players
#'   with a prior skill row (default \code{12}).
#' @param fallback_90s Bayesian prior weight (in 90-minute appearances) for
#'   players using the prior-season competition-by-position fallback (default
#'   \code{3}).
#'
#' @return A \code{data.table} copy of \code{match_stats} with strictly causal
#'   \code{<stat>_sk_upd} columns added.
#' @family estimated skills
#' @export
update_skills_in_season_causal <- function(match_stats,
                                           skills = NULL,
                                           stat_cols = NULL,
                                           prior_90s = 12,
                                           fallback_90s = 3) {
  dt <- data.table::copy(data.table::as.data.table(match_stats))
  req <- c("match_id", "match_date", "player_id")
  miss <- setdiff(req, names(dt))
  if (length(miss) > 0L) {
    cli::cli_abort("{.arg match_stats} missing required columns: {paste(miss, collapse = ', ')}.")
  }
  min_col <- intersect(c("total_minutes", "minsPlayed", "minutes_played", "minutes"), names(dt))[1]
  if (is.na(min_col)) {
    cli::cli_abort("{.arg match_stats} must contain {.field total_minutes}, {.field minsPlayed}, or {.field minutes_played}.")
  }
  dt[, player_id := as.character(player_id)]
  dt[, .md := as.Date(substr(as.character(match_date), 1, 10))]
  dt[, .mins := as.numeric(get(min_col))]
  dt[!is.finite(.mins), .mins := 0]
  if (!"season_end_year" %in% names(dt)) {
    dt[, .sey := data.table::fifelse(
      data.table::month(.md) >= 7L,
      data.table::year(.md) + 1L,
      data.table::year(.md)
    )]
  } else {
    dt[, .sey := as.integer(season_end_year)]
  }
  comp_col <- intersect(c("competition", "league"), names(dt))[1]
  dt[, .comp := if (!is.na(comp_col)) as.character(get(comp_col)) else "ALL"]
  dt[is.na(.comp) | !nzchar(.comp), .comp := "ALL"]

  pg <- rep(NA_character_, nrow(dt))
  for (pc in intersect(c("pos_group", "position", "primary_position"), names(dt))) {
    miss_p <- is.na(pg)
    if (any(miss_p)) pg[miss_p] <- .forecast_pos_group(dt[[pc]][miss_p])
  }
  pg[is.na(pg)] <- "MID"
  dt[, .pg := pg]

  if (is.null(stat_cols)) {
    stat_cols <- intersect(FORECAST_DEFAULT_STATS, names(dt))
  } else {
    stat_cols <- intersect(unique(sub("(_p90|_per90)$", "", stat_cols)), names(dt))
  }
  if (length(stat_cols) == 0L) {
    cli::cli_abort("None of {.arg stat_cols} found in {.arg match_stats}.")
  }

  # Join prior-season skills if provided
  sk_map <- stats::setNames(rep(NA_character_, length(stat_cols)), stat_cols)
  if (!is.null(skills)) {
    sk <- data.table::copy(data.table::as.data.table(skills))
    sk[, player_id := as.character(player_id)]
    for (st in stat_cols) sk_map[st] <- .resolve_forecast_stat_col(st, names(sk))
    sk_keep <- unique(sk_map[!is.na(sk_map)])
    if (length(sk_keep) > 0L) {
      sk_ren <- paste0(".r0_", names(sk_map[!is.na(sk_map)]))
      if ("season_end_year" %in% names(sk)) {
        sk_sub <- unique(sk[, c("player_id", "season_end_year", sk_keep), with = FALSE],
                         by = c("player_id", "season_end_year"))
        sk_sub[, .sey := as.integer(season_end_year)]
        for (nm in names(sk_map[!is.na(sk_map)])) {
          data.table::set(sk_sub, j = paste0(".r0_", nm), value = as.numeric(sk_sub[[sk_map[nm]]]))
        }
        dt <- merge(dt, sk_sub[, c("player_id", ".sey", sk_ren), with = FALSE],
                    by = c("player_id", ".sey"), all.x = TRUE, sort = FALSE)
      } else {
        sk_sub <- unique(sk[, c("player_id", sk_keep), with = FALSE], by = "player_id")
        for (nm in names(sk_map[!is.na(sk_map)])) {
          data.table::set(sk_sub, j = paste0(".r0_", nm), value = as.numeric(sk_sub[[sk_map[nm]]]))
        }
        dt <- merge(dt, sk_sub[, c("player_id", sk_ren), with = FALSE],
                    by = "player_id", all.x = TRUE, sort = FALSE)
      }
    }
  }

  # Strictly prior-season competition x position per-90 fallback
  pm <- dt[.mins > 0, lapply(.SD, function(x) sum(as.numeric(x), na.rm = TRUE) / sum(.mins) * 90),
           by = .(.comp, .sey, .pg), .SDcols = stat_cols]
  pm[, .sey_next := .sey + 1L]
  data.table::setnames(pm, stat_cols, paste0(".pm_", stat_cols))
  dt <- merge(dt, pm[, c(".comp", ".sey_next", ".pg", paste0(".pm_", stat_cols)), with = FALSE],
              by.x = c(".comp", ".sey", ".pg"), by.y = c(".comp", ".sey_next", ".pg"),
              all.x = TRUE, sort = FALSE)

  # Strictly causal cumulative in-season minutes & stat sums (< current match)
  data.table::setorder(dt, player_id, .sey, .md, match_id)
  dt[, .in_mins := data.table::shift(cumsum(.mins), 1L, fill = 0), by = .(player_id, .sey)]
  w90_in <- dt$.in_mins / 90

  for (st in stat_cols) {
    r0_col <- paste0(".r0_", st)
    pm_col <- paste0(".pm_", st)
    r0 <- if (r0_col %in% names(dt)) as.numeric(dt[[r0_col]]) else rep(NA_real_, nrow(dt))
    miss_r0 <- !is.finite(r0)
    r0[miss_r0] <- as.numeric(dt[[pm_col]])[miss_r0]
    r0[!is.finite(r0)] <- 0
    r0 <- pmax(r0, 0)

    yv <- as.numeric(dt[[st]])
    yv[!is.finite(yv)] <- 0
    dt[, .yv_tmp := yv]
    dt[, .cs_tmp := data.table::shift(cumsum(.yv_tmp), 1L, fill = 0), by = .(player_id, .sey)]
    w_p <- ifelse(miss_r0, fallback_90s, prior_90s)
    data.table::set(dt, j = paste0(st, "_sk_upd"), value = pmax((w_p * r0 + dt$.cs_tmp) / (w_p + w90_in), 0))
    dt[, c(".yv_tmp", ".cs_tmp") := NULL]
  }

  drop_tmp <- intersect(c(".md", ".mins", ".sey", ".comp", ".pg", ".in_mins",
                          paste0(".r0_", stat_cols), paste0(".pm_", stat_cols)), names(dt))
  dt[, (drop_tmp) := NULL]
  dt[]
}


# Internal helper: build standardized covariate table for club expected minutes
.prepare_club_minutes_df <- function(dt,
                                     pos_levels = c("GK", "DEF", "MID", "FWD"),
                                     xi_mode = c("prematch", "confirmed")) {
  xi_mode <- match.arg(xi_mode)
  n <- nrow(dt)
  use_r8 <- all(FORECAST_ROLE8_LEVELS %in% pos_levels)
  if (use_r8) {
    pg <- .forecast_resolve_role8(dt, xi_mode = xi_mode)
    pg[is.na(pg) | !pg %in% pos_levels] <- "CM"
  } else {
    pg <- rep(NA_character_, n)
    for (pc in intersect(c("pos_group", "asof_role4", "confirmed_role4", "position", "primary_position"), names(dt))) {
      miss <- is.na(pg)
      if (any(miss)) pg[miss] <- .forecast_pos_group(dt[[pc]][miss])
    }
    pg[is.na(pg) | !pg %in% pos_levels] <- "MID"
  }

  m5 <- .forecast_safe_num(dt, "m5", NA_real_)
  m5_def <- ifelse(pg == "GK", 90, 65)
  m5[!is.finite(m5)] <- m5_def[!is.finite(m5)]

  m10 <- .forecast_safe_num(dt, "m10", NA_real_)
  m10[!is.finite(m10)] <- m5[!is.finite(m10)]

  prev_mins <- .forecast_safe_num(dt, "prev_mins", NA_real_)
  prev_mins[!is.finite(prev_mins)] <- m5[!is.finite(prev_mins)]

  prev_started <- .forecast_safe_num(dt, "prev_started", NA_real_)
  prev_started[!is.finite(prev_started)] <- as.numeric(m5[!is.finite(prev_started)] >= 60)

  st5 <- .forecast_safe_num(dt, "st5", NA_real_)
  st5[!is.finite(st5)] <- prev_started[!is.finite(st5)]

  st10 <- .forecast_safe_num(dt, "st10", NA_real_)
  st10[!is.finite(st10)] <- st5[!is.finite(st10)]

  p_start_ew <- .forecast_safe_num(dt, "p_start_ew", NA_real_)
  p_start_ew[!is.finite(p_start_ew)] <- st5[!is.finite(p_start_ew)]

  ms_hat <- .forecast_safe_num(dt, "ms_hat", 82)
  msb_hat <- .forecast_safe_num(dt, "msb_hat", 20)
  em_prior_mix <- .forecast_safe_num(dt, "em_prior_mix", NA_real_)
  em_prior_mix[!is.finite(em_prior_mix)] <- m5[!is.finite(em_prior_mix)]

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

  first_app <- if ("in_season_apps_prior" %in% names(dt)) {
    as.numeric(.forecast_safe_num(dt, "in_season_apps_prior", 1) == 0)
  } else {
    rep(0, n)
  }

  data.table::data.table(
    em_prior_mix = em_prior_mix,
    m5 = m5,
    m10 = m10,
    prev_mins = prev_mins,
    p_start_ew = p_start_ew,
    st5 = st5,
    st10 = st10,
    prev_started = prev_started,
    ms_hat = ms_hat,
    msb_hat = msb_hat,
    p_play_sq_ew = .forecast_safe_num(dt, "p_play_sq_ew", 0.73),
    p_sub_on_ew = .forecast_safe_num(dt, "p_sub_on_ew", 0.45),
    pos_group = factor(pg, levels = pos_levels),
    is_home = is_home,
    elo_100 = elo_100,
    first_season_app = first_app,
    team_short_rest = .forecast_safe_num(dt, "team_short_rest", 0),
    player_short_rest = .forecast_safe_num(dt, "player_short_rest", 0),
    prev_played_euro = .forecast_safe_num(dt, "prev_played_euro", 0),
    next_is_euro_4d = .forecast_safe_num(dt, "next_is_euro_4d", 0),
    player_mins_9d = .forecast_safe_num(dt, "player_mins_9d", 0)
  )
}


# Internal helper: fit a compact stripped lm on active non-constant terms
.fit_compact_lm <- function(df, target_col, cand_terms) {
  active <- character(0)
  for (tm in cand_terms) {
    if (!tm %in% names(df)) next
    v <- df[[tm]]
    if (is.factor(v)) {
      if (data.table::uniqueN(v) >= 2L) active <- c(active, tm)
    } else if (is.numeric(v)) {
      if (stats::sd(v, na.rm = TRUE) > 1e-9) active <- c(active, tm)
    }
  }
  rhs <- if (length(active) > 0L) paste(active, collapse = " + ") else "1"
  fit <- stats::lm(stats::as.formula(paste(target_col, "~", rhs)), data = df)
  fit$y <- NULL; fit$model <- NULL; fit$residuals <- NULL
  fit$fitted.values <- NULL; fit$effects <- NULL
  attr(fit$terms, ".Environment") <- asNamespace("stats")
  list(fit = fit, active = active)
}


# Internal helper: fit a compact stripped logistic glm on active non-constant terms
.fit_compact_glm <- function(df, target_col, cand_terms) {
  active <- character(0)
  for (tm in cand_terms) {
    if (!tm %in% names(df)) next
    v <- df[[tm]]
    if (is.factor(v)) {
      if (data.table::uniqueN(v) >= 2L) active <- c(active, tm)
    } else if (is.numeric(v)) {
      if (stats::sd(v, na.rm = TRUE) > 1e-9) active <- c(active, tm)
    }
  }
  rhs <- if (length(active) > 0L) paste(active, collapse = " + ") else "1"
  fit <- suppressWarnings(stats::glm(
    stats::as.formula(paste(target_col, "~", rhs)),
    data = df, family = stats::binomial()
  ))
  fit$y <- NULL; fit$model <- NULL; fit$residuals <- NULL
  fit$fitted.values <- NULL; fit$effects <- NULL; fit$linear.predictors <- NULL
  fit$weights <- NULL; fit$prior.weights <- NULL; fit$data <- NULL
  attr(fit$terms, ".Environment") <- asNamespace("stats")
  list(fit = fit, active = active)
}


#' Fit a strictly causal club expected-minutes model (Pre-Match or Confirmed-XI)
#'
#' Predicts expected minutes played (given appearance) strictly from pre-match
#' workload, start/sub history, specialist role (\code{role8} or \code{role4}),
#' venue/Elo context, short rest, 9-day minutes fatigue, and midweek European
#' fixture congestion.
#'
#' When \code{xi_mode = "confirmed"} (T-55m announced starting XI + bench), fits
#' separate expected-minutes models for named starters (\code{is_starter == 1})
#' and substitutes (\code{is_starter == 0}), cutting OOS minutes RMSE roughly in
#' half (25.0 -> 12.6 mins on 2025-26 Big-5 Holdout). When \code{match_stats}
#' also contains unused squad rows (\code{total_minutes == 0}), fits an embedded
#' logistic appearance-probability model for \code{\link{predict_club_play_probability}}.
#'
#' @param match_stats Data.frame / data.table of historical player-match rows
#'   containing \code{total_minutes} (or \code{minsPlayed} /
#'   \code{minutes_played}) and causal minutes/rest features (e.g. from
#'   \code{\link{compute_causal_football_stat_features}}). May include unused
#'   squad rows (\code{total_minutes == 0}) to train appearance probabilities.
#' @param train_cutoff Optional Date (or \code{"YYYY-MM-DD"}). Strictly filters
#'   training rows to \code{match_date < train_cutoff}.
#' @param xi_mode \code{"prematch"} (default, no knowledge of today's starting
#'   XI) or \code{"confirmed"} (conditions on \code{is_starter} at T-55m).
#' @param use_role8 Logical. Use specialist 8-bucket role (\code{GK, CB, FB, DM,
#'   CM, AM, W, ST}) when available in \code{match_stats}, falling back cleanly
#'   to 4-group \code{pos_group} otherwise. Default \code{TRUE}.
#'
#' @return An S3 object of class \code{panna_club_minutes_model}.
#' @seealso \code{\link{predict_club_expected_minutes}},
#'   \code{\link{predict_club_play_probability}},
#'   \code{\link{compute_causal_football_stat_features}}
#' @family estimated skills
#' @export
fit_club_expected_minutes <- function(match_stats,
                                      train_cutoff = NULL,
                                      xi_mode = c("prematch", "confirmed"),
                                      use_role8 = TRUE) {
  xi_mode <- match.arg(xi_mode)
  dt <- data.table::copy(data.table::as.data.table(match_stats))
  if (!is.null(train_cutoff)) {
    if (!"match_date" %in% names(dt)) {
      cli::cli_abort("{.arg match_stats} must contain {.field match_date} when {.arg train_cutoff} is set.")
    }
    dt[, .md := as.Date(substr(as.character(match_date), 1, 10))]
    dt <- dt[!is.na(.md) & .md < as.Date(train_cutoff)]
    dt[, .md := NULL]
  }
  min_col <- intersect(c("total_minutes", "minsPlayed", "minutes_played", "minutes"), names(dt))[1]
  if (is.na(min_col)) {
    cli::cli_abort("{.arg match_stats} must contain {.field total_minutes}, {.field minsPlayed}, or {.field minutes_played}.")
  }
  dt[, .mins := as.numeric(get(min_col))]
  dt[!is.finite(.mins), .mins := 0]

  if ("is_starter" %in% names(dt)) {
    dt[, .st := as.integer(is_starter %in% c(TRUE, 1L, 1))]
  } else if ("gameStarted" %in% names(dt)) {
    dt[, .st := as.integer(gameStarted %in% c(TRUE, 1L, 1))]
  } else {
    dt[, .st := as.integer(.mins >= 60)]
  }

  use_r8 <- isTRUE(use_role8) && .forecast_has_role8(dt)
  pos_levels <- if (use_r8) FORECAST_ROLE8_LEVELS else c("GK", "DEF", "MID", "FWD")

  dt_pl <- dt[.mins > 0]
  if (nrow(dt_pl) < 30L) {
    cli::cli_abort("Need at least 30 played rows to fit {.fn fit_club_expected_minutes}.")
  }

  covs <- .prepare_club_minutes_df(dt_pl, pos_levels = pos_levels, xi_mode = xi_mode)
  covs[, y_mins := pmin(dt_pl$.mins, 95)]

  pre_terms <- c("em_prior_mix", "m5", "m10", "prev_mins", "p_start_ew", "st5", "st10",
                 "prev_started", "ms_hat", "msb_hat", "pos_group", "is_home", "elo_100",
                 "first_season_app", "team_short_rest", "player_short_rest",
                 "prev_played_euro", "next_is_euro_4d", "player_mins_9d")
  st_terms <- c("ms_hat", "m5", "m10", "prev_mins", "p_start_ew", "st5", "pos_group",
                "is_home", "elo_100", "first_season_app", "team_short_rest",
                "player_short_rest", "prev_played_euro", "next_is_euro_4d", "player_mins_9d")
  sb_terms <- c("msb_hat", "m5", "m10", "prev_mins", "p_start_ew", "st5", "pos_group",
                "is_home", "elo_100", "first_season_app", "team_short_rest",
                "player_short_rest", "prev_played_euro", "next_is_euro_4d", "player_mins_9d")

  fit_all <- .fit_compact_lm(covs, "y_mins", pre_terms)
  fit_starter <- NULL
  fit_sub <- NULL
  if (xi_mode == "confirmed") {
    idx_st <- which(dt_pl$.st == 1L)
    idx_sb <- which(dt_pl$.st == 0L)
    if (length(idx_st) >= 20L) fit_starter <- .fit_compact_lm(covs[idx_st], "y_mins", st_terms)$fit
    if (length(idx_sb) >= 20L) fit_sub <- .fit_compact_lm(covs[idx_sb], "y_mins", sb_terms)$fit
  }

  # Optional appearance-probability logistic model when unused squad rows (mins == 0) exist
  play_model <- NULL
  play_base_rate <- NULL
  has_unused <- any(dt$.mins <= 0)
  if (has_unused) {
    if (xi_mode == "confirmed") {
      dt_bn <- dt[.st == 0L]
      if (nrow(dt_bn) >= 30L && data.table::uniqueN(dt_bn$.mins > 0) == 2L) {
        c_bn <- .prepare_club_minutes_df(dt_bn, pos_levels = pos_levels, xi_mode = xi_mode)
        c_bn[, .played := as.integer(dt_bn$.mins > 0)]
        bn_terms <- c("p_sub_on_ew", "p_play_sq_ew", "p_start_ew", "m5", "st5", "msb_hat",
                      "pos_group", "is_home", "elo_100", "team_short_rest",
                      "prev_played_euro", "next_is_euro_4d")
        play_model <- .fit_compact_glm(c_bn, ".played", bn_terms)$fit
        play_base_rate <- mean(c_bn$.played)
      }
    } else {
      if (nrow(dt) >= 30L && data.table::uniqueN(dt$.mins > 0) == 2L) {
        c_sq <- .prepare_club_minutes_df(dt, pos_levels = pos_levels, xi_mode = xi_mode)
        c_sq[, .played := as.integer(dt$.mins > 0)]
        sq_terms <- c("p_play_sq_ew", "p_start_ew", "p_sub_on_ew", "m5", "st5",
                      "pos_group", "is_home", "elo_100", "team_short_rest",
                      "prev_played_euro", "next_is_euro_4d")
        play_model <- .fit_compact_glm(c_sq, ".played", sq_terms)$fit
        play_base_rate <- mean(c_sq$.played)
      }
    }
  }

  structure(
    list(
      fit = fit_all$fit,
      fit_starter = fit_starter,
      fit_sub = fit_sub,
      play_model = play_model,
      play_base_rate = play_base_rate,
      xi_mode = xi_mode,
      active_terms = fit_all$active,
      pos_levels = pos_levels,
      train_cutoff = if (!is.null(train_cutoff)) as.Date(train_cutoff) else NULL,
      n_train = nrow(dt_pl),
      n_train_squad = nrow(dt)
    ),
    class = c("panna_club_minutes_model", "list")
  )
}


#' Predict club expected minutes from a fitted \code{panna_club_minutes_model}
#'
#' Supports both \code{xi_mode = "prematch"} (unconditioned on today's XI) and
#' \code{xi_mode = "confirmed"} (routes starters through \code{fit_starter} and
#' bench players through \code{fit_sub}).
#'
#' @param minutes_model Object of class \code{panna_club_minutes_model} from
#'   \code{\link{fit_club_expected_minutes}}.
#' @param newdata Data.frame / data.table of upcoming/test player-match rows
#'   with pre-match minutes and rest/congestion covariates (plus
#'   \code{is_starter}/\code{gameStarted} in \code{"confirmed"} mode).
#' @param min_cap Numeric lower bound for predicted minutes (default \code{5}).
#' @param max_cap Numeric upper bound for predicted minutes (default \code{90}).
#'
#' @return Numeric vector of predicted expected minutes (given appearance).
#' @family estimated skills
#' @export
predict_club_expected_minutes <- function(minutes_model,
                                          newdata,
                                          min_cap = 5,
                                          max_cap = 90) {
  if (!inherits(minutes_model, "panna_club_minutes_model")) {
    cli::cli_abort("{.arg minutes_model} must be a {.cls panna_club_minutes_model}.")
  }
  dt <- data.table::as.data.table(newdata)
  xi_mode <- if (!is.null(minutes_model$xi_mode)) minutes_model$xi_mode else "prematch"
  covs <- .prepare_club_minutes_df(dt, pos_levels = minutes_model$pos_levels, xi_mode = xi_mode)

  if (xi_mode == "confirmed" && (!is.null(minutes_model$fit_starter) || !is.null(minutes_model$fit_sub))) {
    is_st <- if ("is_starter" %in% names(dt)) {
      dt$is_starter %in% c(TRUE, 1L, 1)
    } else if ("gameStarted" %in% names(dt)) {
      dt$gameStarted %in% c(TRUE, 1L, 1)
    } else {
      rep(TRUE, nrow(dt))
    }
    pred <- rep(NA_real_, nrow(dt))
    if (any(is_st)) {
      mod_s <- if (!is.null(minutes_model$fit_starter)) minutes_model$fit_starter else minutes_model$fit
      pred[is_st] <- suppressWarnings(as.numeric(stats::predict(mod_s, newdata = covs[is_st])))
    }
    if (any(!is_st)) {
      mod_b <- if (!is.null(minutes_model$fit_sub)) minutes_model$fit_sub else minutes_model$fit
      pred[!is_st] <- suppressWarnings(as.numeric(stats::predict(mod_b, newdata = covs[!is_st])))
    }
  } else {
    pred <- suppressWarnings(as.numeric(stats::predict(minutes_model$fit, newdata = covs)))
  }

  bad <- !is.finite(pred)
  if (any(bad)) pred[bad] <- covs$m5[bad]
  pmin(pmax(pred, min_cap), max_cap)
}


#' Predict match appearance probability \code{P(play)} from a fitted \code{panna_club_minutes_model}
#'
#' In \code{xi_mode = "confirmed"}, returns \code{1.0} for named starters and
#' the calibrated sub-on probability \code{P(play | bench)} for named substitutes.
#' In \code{xi_mode = "prematch"}, returns the causal squad appearance probability.
#' Used for zero-inflated player prop probabilities (\code{\link{predict_player_stat_probs}})
#' and Confirmed-XI bottom-up team aggregation (\code{\link{aggregate_player_to_team_stats}}).
#'
#' @param minutes_model Object of class \code{panna_club_minutes_model} fitted on
#'   squad data containing both played and unused-sub rows.
#' @param newdata Data.frame / data.table of player-match rows.
#' @param eps Numeric lower probability floor (default \code{1e-4}).
#'
#' @return Numeric vector of appearance probabilities in \code{[eps, 1]}.
#' @seealso \code{\link{fit_club_expected_minutes}},
#'   \code{\link{predict_player_stat_probs}},
#'   \code{\link{aggregate_player_to_team_stats}}
#' @family estimated skills
#' @export
predict_club_play_probability <- function(minutes_model, newdata, eps = 1e-4) {
  if (!inherits(minutes_model, "panna_club_minutes_model")) {
    cli::cli_abort("{.arg minutes_model} must be a {.cls panna_club_minutes_model}.")
  }
  dt <- data.table::as.data.table(newdata)
  n <- nrow(dt)
  xi_mode <- if (!is.null(minutes_model$xi_mode)) minutes_model$xi_mode else "prematch"
  covs <- .prepare_club_minutes_df(dt, pos_levels = minutes_model$pos_levels, xi_mode = xi_mode)

  if (xi_mode == "confirmed") {
    is_st <- if ("is_starter" %in% names(dt)) {
      dt$is_starter %in% c(TRUE, 1L, 1)
    } else if ("gameStarted" %in% names(dt)) {
      dt$gameStarted %in% c(TRUE, 1L, 1)
    } else {
      rep(TRUE, n)
    }
    p <- rep(1.0, n)
    bn <- !is_st
    if (any(bn)) {
      if (!is.null(minutes_model$play_model)) {
        pb <- suppressWarnings(as.numeric(stats::predict(
          minutes_model$play_model, newdata = covs[bn], type = "response"
        )))
      } else {
        pb <- covs$p_sub_on_ew[bn]
      }
      bad <- !is.finite(pb)
      if (any(bad)) pb[bad] <- if (!is.null(minutes_model$play_base_rate)) minutes_model$play_base_rate else 0.44
      p[bn] <- pb
    }
    return(pmin(pmax(p, eps), 1.0))
  }

  if (!is.null(minutes_model$play_model)) {
    p <- suppressWarnings(as.numeric(stats::predict(
      minutes_model$play_model, newdata = covs, type = "response"
    )))
  } else {
    p <- covs$p_play_sq_ew
  }
  bad <- !is.finite(p)
  if (any(bad)) p[bad] <- if (!is.null(minutes_model$play_base_rate)) minutes_model$play_base_rate else 0.73
  pmin(pmax(p, eps), 1.0)
}


#' Fit leak-free matchup and competition calibration models for player match stats
#'
#' Fits per-stat, position-stratified matchup and calibration adjustments
#' strictly on historical appearances before \code{train_cutoff}. Accounts for:
#' \enumerate{
#'   \item \strong{Team-strength / opponent-Elo matchup} (\code{elo_diff = own_elo - opp_elo}),
#'     including multiplicative \code{skill * elo_diff} interaction.
#'   \item \strong{Causal opponent-conceded adjustment} (\code{log_opp_<stat>})
#'     when present in \code{match_stats} (e.g. from
#'     \code{\link{compute_causal_football_stat_features}}).
#'   \item \strong{Team match-context goal anchor}
#'     (\code{log_pred_team_goals} / \code{pred_team_goals} and
#'     \code{log_pred_opp_goals} / \code{pred_opp_goals}) when present.
#'   \item \strong{Home/away venue effect} (\code{is_home}) and
#'     \strong{competition-difficulty calibration} offsets.
#'   \item \strong{Expected minutes & direct match-count mode}: when
#'     \code{target_mode = "count"}, trains directly on realized match counts
#'     against \code{b0 = skill * expected_minutes / 90} with multiplicative
#'     \code{b0 * context} interactions (eliminating per-90 low-minutes
#'     filtering bias) and optionally embeds a
#'     \code{\link{fit_club_expected_minutes}} model.
#' }
#'
#' @param match_stats Historical player-match data.frame / data.table containing
#'   \code{match_id}, \code{match_date}, \code{player_id}, \code{total_minutes}
#'   (or \code{minutes_played} / \code{minsPlayed}), \code{elo_diff} (or
#'   \code{own_elo} + \code{opp_elo}), \code{is_home}, and the target stat
#'   columns (either raw counts or \code{_p90}/\code{_per90} rates). Recommended
#'   additional columns: \code{position}, \code{competition} (or \code{league}),
#'   \code{is_starter}, \code{log_opp_<stat>}, \code{log_pred_team_goals},
#'   \code{log_pred_opp_goals}, and \code{expected_minutes}.
#' @param skills Causal prior player skill estimates (e.g. output of
#'   \code{\link{estimate_player_skills}}). Supports \code{(match_id, player_id)},
#'   rolling \code{(player_id, ref_date/snapshot_date)}, \code{(player_id, season)},
#'   or single-snapshot \code{player_id} joins. If \code{NULL}, walk-forward
#'   causal skills are estimated automatically per season inside the training
#'   window.
#' @param stat_cols Character vector of target stats. Defaults to
#'   \code{FORECAST_DEFAULT_STATS} intersected with columns available in
#'   \code{match_stats}.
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
#'   varying in the training slice (used in \code{target_mode = "per90"}).
#'   Default \code{TRUE}.
#' @param include_interaction Include multiplicative \code{skill * context}
#'   interaction terms (\code{elo_diff}, opponent conceded, expected team goals).
#'   Default \code{TRUE}.
#' @param min_n Minimum training observations required to fit a position-specific
#'   model (otherwise falls back to the \code{"ALL"} model for that stat).
#'   Default \code{50L}.
#' @param league_shrink_n Empirical-Bayes shrinkage denominator (in equivalent
#'   90-minute appearances) for per-competition calibration offsets. Default
#'   \code{200}.
#' @param min_minutes Minimum minutes played for a training row to be included
#'   when \code{target_mode = "per90"}. Default \code{15}.
#' @param target_mode \code{"per90"} (default, backward-compatible per-90 WLS
#'   ridge model) or \code{"count"} (OOS-proven direct match-count ridge model
#'   trained on ALL played rows with \code{b0 = skill * expected_minutes / 90}
#'   and multiplicative matchup interactions).
#' @param fit_minutes Logical. When \code{target_mode = "count"} and
#'   \code{expected_minutes} is not already provided, also fit and embed a
#'   \code{\link{fit_club_expected_minutes}} model strictly on pre-cutoff rows.
#'   Default \code{FALSE}.
#' @param xi_mode \code{"prematch"} (default) or \code{"confirmed"} (T-55m
#'   lineup-conditioned expected minutes, announced starter role8, and
#'   teammate-absence usage vacuum).
#' @param role_granularity Stratification granularity when \code{by_position = TRUE}:
#'   \code{"auto"} (default: uses \code{"role8"} in \code{"count"} mode when
#'   role8 / \code{position_side} columns are available, otherwise \code{"role4"}),
#'   \code{"role8"} (\code{GK, CB, FB, DM, CM, AM, W, ST}), or \code{"role4"}
#'   (\code{GK, DEF, MID, FWD}).
#' @param include_tactical Logical. Include causal possession-mismatch terms
#'   (\code{poss_mismatch} and \code{b0 * poss_mismatch}) when present in
#'   \code{match_stats}. Default \code{TRUE}.
#' @param include_setpiece Logical. Include causal set-piece taker share/rate
#'   terms (\code{sp_corner_share}, \code{sp_fk_share}, \code{sp_pen_share},
#'   \code{sp_*_p90}) on eligible attacking/dead-ball stats when present.
#'   Default \code{TRUE}.
#' @param include_vacuum Optional logical. Include multiplicative
#'   teammate-absence usage vacuum (\code{b0 * vac_<stat>}) in
#'   \code{xi_mode = "confirmed"} on eligible stats. Defaults to
#'   \code{xi_mode == "confirmed"}.
#' @param ridge Numeric ridge penalty scaling factor (default \code{1e-4} for
#'   \code{"per90"}, \code{2e-3} when \code{NULL} in \code{"count"} mode).
#' @param verbose Print fitting summary. Default \code{TRUE}.
#'
#' @return An S3 object of class \code{panna_stat_matchup_model}.
#'
#' @seealso \code{\link{predict_player_match_stats}},
#'   \code{\link{fit_club_expected_minutes}},
#'   \code{\link{compute_causal_football_stat_features}},
#'   \code{\link{compute_usage_vacuum_features}},
#'   \code{\link{fit_stat_count_dispersion}}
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
                                         target_mode = c("per90", "count"),
                                         fit_minutes = FALSE,
                                         xi_mode = c("prematch", "confirmed"),
                                         role_granularity = c("auto", "role8", "role4"),
                                         include_tactical = TRUE,
                                         include_setpiece = TRUE,
                                         include_vacuum = NULL,
                                         ridge = NULL,
                                         verbose = TRUE) {
  target_mode <- match.arg(target_mode)
  xi_mode <- match.arg(xi_mode)
  role_granularity <- match.arg(role_granularity)
  if (is.null(include_vacuum)) include_vacuum <- (xi_mode == "confirmed")
  ridge_use <- if (!is.null(ridge)) ridge else if (target_mode == "count") 2e-3 else 1e-4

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
  min_col <- intersect(c("total_minutes", "minutes_played", "minsPlayed", "minutes"), names(dt))[1]
  if (is.na(min_col)) {
    cli::cli_abort("{.arg match_stats} must contain {.field total_minutes} or {.field minutes_played}.")
  }
  dt[, .mins := as.numeric(get(min_col))]

  # Resolve role granularity before filtering
  use_role8 <- if (role_granularity == "role8") {
    TRUE
  } else if (role_granularity == "role4") {
    FALSE
  } else {
    target_mode == "count" && .forecast_has_role8(dt)
  }

  # Fit embedded club expected-minutes model on full pre-cutoff squad (including unused subs if present)
  minutes_model <- NULL
  if (isTRUE(fit_minutes)) {
    minutes_model <- fit_club_expected_minutes(dt, train_cutoff = NULL, xi_mode = xi_mode, use_role8 = use_role8)
  }

  min_floor <- if (target_mode == "count") 1e-9 else min_minutes
  dt <- dt[is.finite(.mins) & .mins >= min_floor]
  if (nrow(dt) == 0L) {
    cli::cli_abort("No training rows with sufficient minutes played.")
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

  # Position / role stratification group
  if (use_role8) {
    dt[, .pos_group := .forecast_resolve_role8(dt, xi_mode = xi_mode)]
  } else {
    if ("pos_group" %in% names(dt)) {
      dt[, .pos_group := .forecast_pos_group(pos_group)]
    } else if ("position" %in% names(dt)) {
      dt[, .pos_group := .forecast_pos_group(position)]
    } else if ("primary_position" %in% names(dt)) {
      dt[, .pos_group := .forecast_pos_group(primary_position)]
    } else {
      dt[, .pos_group := NA_character_]
    }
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
  }

  # Match-context team goal anchors & tactical possession mismatch (0 when absent)
  dt[, .log_pg := .resolve_goal_anchor(dt, "team")]
  dt[, .log_pa := .resolve_goal_anchor(dt, "opp")]
  dt[, .poss_mm := if (isTRUE(include_tactical)) .forecast_safe_num(dt, "poss_mismatch", 0) else 0]
  dt[, `:=`(
    .sp_c     = if (isTRUE(include_setpiece)) .forecast_safe_num(dt, "sp_corner_share", 0) else 0,
    .sp_fk    = if (isTRUE(include_setpiece)) .forecast_safe_num(dt, "sp_fk_share", 0) else 0,
    .sp_pn    = if (isTRUE(include_setpiece)) .forecast_safe_num(dt, "sp_pen_share", 0) else 0,
    .sp_c_p90 = if (isTRUE(include_setpiece)) .forecast_safe_num(dt, "sp_corner_p90", 0) else 0,
    .sp_fk_p90 = if (isTRUE(include_setpiece)) .forecast_safe_num(dt, "sp_fk_p90", 0) else 0,
    .sp_pn_p90 = if (isTRUE(include_setpiece)) .forecast_safe_num(dt, "sp_pen_p90", 0) else 0
  )]

  # Expected minutes fraction for target_mode == "count"
  if (target_mode == "count") {
    if ("expected_minutes" %in% names(dt)) {
      em_tr <- as.numeric(dt$expected_minutes)
    } else if (!is.null(minutes_model)) {
      em_tr <- predict_club_expected_minutes(minutes_model, dt)
    } else if ("em_prior_mix" %in% names(dt)) {
      em_tr <- as.numeric(dt$em_prior_mix)
    } else if ("m5" %in% names(dt)) {
      em_tr <- as.numeric(dt$m5)
    } else {
      em_tr <- dt$.mins
    }
    em_tr[!is.finite(em_tr) | em_tr <= 0] <- 70
    dt[, .em_frac := pmin(pmax(em_tr, 1), 95) / 90]
  } else {
    dt[, .em_frac := 1]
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
  sk_pos_opt <- if (!is.na(sk_pos_col)) sk_pos_col else character(0)

  if (join_mode == "match") {
    sk_sub <- unique(sk_dt[, c("match_id", "player_id", sk_keep, sk_pos_opt), with = FALSE],
                     by = c("match_id", "player_id"))
    for (ii in seq_along(valid_stats)) {
      data.table::set(sk_sub, j = sk_ren[ii], value = as.numeric(sk_sub[[skill_col_map[ii]]]))
    }
    keep_j <- unique(c("match_id", "player_id", sk_ren, sk_pos_opt))
    dt <- merge(dt, sk_sub[, ..keep_j], by = c("match_id", "player_id"), all.x = TRUE, sort = FALSE)
  } else if (join_mode == "rolling") {
    sk_sub <- unique(sk_dt[!is.na(.snap), c("player_id", ".snap", sk_keep, sk_pos_opt), with = FALSE],
                     by = c("player_id", ".snap"))
    for (ii in seq_along(valid_stats)) {
      data.table::set(sk_sub, j = sk_ren[ii], value = as.numeric(sk_sub[[skill_col_map[ii]]]))
    }
    keep_j <- unique(c("player_id", ".snap", sk_ren, sk_pos_opt))
    sk_sub <- sk_sub[, ..keep_j]
    data.table::setkey(sk_sub, player_id, .snap)
    dt[, .snap := .md - 1L]
    dt <- sk_sub[dt, on = .(player_id, .snap), roll = Inf]
    dt[, .snap := NULL]
  } else if (join_mode == "sey") {
    sk_sub <- unique(sk_dt[, c("player_id", ".sey", sk_keep, sk_pos_opt), with = FALSE],
                     by = c("player_id", ".sey"))
    for (ii in seq_along(valid_stats)) {
      data.table::set(sk_sub, j = sk_ren[ii], value = as.numeric(sk_sub[[skill_col_map[ii]]]))
    }
    keep_j <- unique(c("player_id", ".sey", sk_ren, sk_pos_opt))
    dt <- merge(dt, sk_sub[, ..keep_j], by = c("player_id", ".sey"), all.x = TRUE, sort = FALSE)
  } else if (join_mode == "season") {
    sk_sub <- unique(sk_dt[, c("player_id", "season", sk_keep, sk_pos_opt), with = FALSE],
                     by = c("player_id", "season"))
    for (ii in seq_along(valid_stats)) {
      data.table::set(sk_sub, j = sk_ren[ii], value = as.numeric(sk_sub[[skill_col_map[ii]]]))
    }
    keep_j <- unique(c("player_id", "season", sk_ren, sk_pos_opt))
    dt <- merge(dt, sk_sub[, ..keep_j], by = c("player_id", "season"), all.x = TRUE, sort = FALSE)
  } else {
    sk_sub <- unique(sk_dt[, c("player_id", sk_keep, sk_pos_opt), with = FALSE], by = "player_id")
    for (ii in seq_along(valid_stats)) {
      data.table::set(sk_sub, j = sk_ren[ii], value = as.numeric(sk_sub[[skill_col_map[ii]]]))
    }
    keep_j <- unique(c("player_id", sk_ren, sk_pos_opt))
    dt <- merge(dt, sk_sub[, ..keep_j], by = "player_id", all.x = TRUE, sort = FALSE)
  }

  if (!is.na(sk_pos_col) && sk_pos_col %in% names(dt) && any(is.na(dt$.pos_group))) {
    dt[is.na(.pos_group), .pos_group := .forecast_pos_group(get(sk_pos_col))]
  }

  # Fit per-(stat, pos_group) models + competition calibration offsets
  model_rows <- list()
  league_rows <- list()
  pos_groups <- if (isTRUE(by_position)) {
    if (use_role8) c("ALL", FORECAST_ROLE8_LEVELS) else c("ALL", "GK", "DEF", "MID", "FWD")
  } else {
    "ALL"
  }
  w_all <- if (target_mode == "per90") pmax(dt$.mins, 1) / 90 else rep(1, nrow(dt))

  zero_model_row <- function(st, pg, n_pg) {
    data.table::data.table(
      stat = st, pos_group = pg, n = as.integer(n_pg),
      intercept = 0, beta_skill = 0, beta_em = 0,
      beta_elo = 0, beta_home = 0, beta_starter = 0,
      beta_opp = 0, beta_pg = 0, beta_pa = 0,
      beta_elo_x_skill = 0, beta_home_x_skill = 0,
      beta_opp_x_skill = 0, beta_pg_x_skill = 0, beta_pa_x_skill = 0,
      beta_poss = 0, beta_poss_x_skill = 0, beta_vac_x_skill = 0,
      beta_sp_c = 0, beta_sp_fk = 0, beta_sp_pn = 0,
      beta_sp_c_p90 = 0, beta_sp_fk_p90 = 0, beta_sp_pn_p90 = 0,
      r2_train = 0
    )
  }

  for (st in valid_stats) {
    y_vec <- if (target_mode == "count") {
      .extract_realized_count(dt, st, dt$.mins)
    } else {
      .extract_realized_p90(dt, st, dt$.mins)
    }
    sk_raw <- as.numeric(dt[[paste0(".sk_", st)]])
    # Base predictor: per-90 skill in "per90" mode, b0 = skill * em_frac in "count" mode
    sk_vec <- if (target_mode == "count") pmax(sk_raw, 0) * dt$.em_frac else sk_raw
    opp_vec <- .resolve_opp_log_col(dt, st)
    vac_vec <- if (isTRUE(include_vacuum) && !(st %in% FORECAST_VACUUM_SKIP_STATS)) {
      .forecast_safe_num(dt, paste0("vac_", st), 0)
    } else {
      rep(0, nrow(dt))
    }
    use_sp_st <- isTRUE(include_setpiece) && (st %in% FORECAST_SETPIECE_STATS)

    ok_base <- is.finite(y_vec) & is.finite(sk_vec) & is.finite(w_all) & w_all > 0
    if (sum(ok_base) < 10L) next

    stat_models <- list()
    for (pg in pos_groups) {
      sel <- if (pg == "ALL") ok_base else (ok_base & dt$.pos_group %in% pg)
      n_pg <- sum(sel)
      if (pg != "ALL" && n_pg < min_n) next

      y_sub <- y_vec[sel]
      sk_sub_v <- sk_vec[sel]
      em_sub <- dt$.em_frac[sel]
      elo_sub <- dt$.elo_100[sel]
      hm_sub <- dt$.is_home[sel]
      st_sub <- dt$.is_starter[sel]
      opp_sub <- opp_vec[sel]
      pg_sub <- dt$.log_pg[sel]
      pa_sub <- dt$.log_pa[sel]
      pm_sub <- dt$.poss_mm[sel]
      vac_sub <- vac_vec[sel]
      w_sub <- w_all[sel]

      if (max(abs(y_sub)) < 1e-12) {
        row_m <- zero_model_row(st, pg, n_pg)
        stat_models[[pg]] <- row_m
        model_rows[[length(model_rows) + 1L]] <- row_m
        next
      }

      cols_X <- list("(Intercept)" = rep(1, n_pg))
      if (stats::sd(sk_sub_v) > 1e-9) cols_X[["beta_skill"]] <- sk_sub_v
      if (target_mode == "count" && stats::sd(em_sub) > 1e-9) cols_X[["beta_em"]] <- em_sub
      if (stats::sd(elo_sub) > 1e-9) cols_X[["beta_elo"]] <- elo_sub
      if (stats::sd(hm_sub) > 1e-9) cols_X[["beta_home"]] <- hm_sub
      use_st <- target_mode == "per90" && isTRUE(include_starter) &&
        all(is.finite(st_sub)) && stats::sd(st_sub) > 1e-9
      if (use_st) cols_X[["beta_starter"]] <- st_sub
      if (stats::sd(opp_sub) > 1e-9) cols_X[["beta_opp"]] <- opp_sub
      if (stats::sd(pg_sub) > 1e-9) cols_X[["beta_pg"]] <- pg_sub
      if (stats::sd(pa_sub) > 1e-9) cols_X[["beta_pa"]] <- pa_sub
      if (stats::sd(pm_sub) > 1e-9) cols_X[["beta_poss"]] <- pm_sub

      if (isTRUE(include_interaction) && ("beta_skill" %in% names(cols_X))) {
        if (("beta_elo" %in% names(cols_X)) && stats::sd(sk_sub_v * elo_sub) > 1e-9) {
          cols_X[["beta_elo_x_skill"]] <- sk_sub_v * elo_sub
        }
        if (target_mode == "count" && ("beta_home" %in% names(cols_X)) && stats::sd(sk_sub_v * hm_sub) > 1e-9) {
          cols_X[["beta_home_x_skill"]] <- sk_sub_v * hm_sub
        }
        if (("beta_opp" %in% names(cols_X)) && stats::sd(sk_sub_v * opp_sub) > 1e-9) {
          cols_X[["beta_opp_x_skill"]] <- sk_sub_v * opp_sub
        }
        if (("beta_pg" %in% names(cols_X)) && stats::sd(sk_sub_v * pg_sub) > 1e-9) {
          cols_X[["beta_pg_x_skill"]] <- sk_sub_v * pg_sub
        }
        if (("beta_pa" %in% names(cols_X)) && stats::sd(sk_sub_v * pa_sub) > 1e-9) {
          cols_X[["beta_pa_x_skill"]] <- sk_sub_v * pa_sub
        }
        if (("beta_poss" %in% names(cols_X)) && stats::sd(sk_sub_v * pm_sub) > 1e-9) {
          cols_X[["beta_poss_x_skill"]] <- sk_sub_v * pm_sub
        }
        if (stats::sd(sk_sub_v * vac_sub) > 1e-9) {
          cols_X[["beta_vac_x_skill"]] <- sk_sub_v * vac_sub
        }
      }

      if (use_sp_st) {
        sp_c_v     <- em_sub * dt$.sp_c[sel]
        sp_fk_v    <- em_sub * dt$.sp_fk[sel]
        sp_pn_v    <- em_sub * dt$.sp_pn[sel]
        sp_c_p90_v <- em_sub * dt$.sp_c_p90[sel]
        sp_fk_p90_v <- em_sub * dt$.sp_fk_p90[sel]
        sp_pn_p90_v <- em_sub * dt$.sp_pn_p90[sel]
        if (stats::sd(sp_c_v) > 1e-9) cols_X[["beta_sp_c"]] <- sp_c_v
        if (stats::sd(sp_fk_v) > 1e-9) cols_X[["beta_sp_fk"]] <- sp_fk_v
        if (stats::sd(sp_pn_v) > 1e-9) cols_X[["beta_sp_pn"]] <- sp_pn_v
        if (stats::sd(sp_c_p90_v) > 1e-9) cols_X[["beta_sp_c_p90"]] <- sp_c_p90_v
        if (stats::sd(sp_fk_p90_v) > 1e-9) cols_X[["beta_sp_fk_p90"]] <- sp_fk_p90_v
        if (stats::sd(sp_pn_p90_v) > 1e-9) cols_X[["beta_sp_pn_p90"]] <- sp_pn_p90_v
      }

      X_mat <- do.call(cbind, cols_X)
      beta <- .fit_wls_ridge(X_mat, y_sub, if (target_mode == "per90") w_sub else NULL, ridge = ridge_use)
      yhat <- as.numeric(X_mat %*% beta)
      r2_val <- if (stats::sd(yhat) > 1e-12 && stats::sd(y_sub) > 1e-12) {
        stats::cor(yhat, y_sub)^2
      } else 0

      get_b <- function(nm) if (nm %in% names(beta)) unname(beta[nm]) else 0
      row_m <- data.table::data.table(
        stat = st, pos_group = pg, n = as.integer(n_pg),
        intercept = get_b("(Intercept)"),
        beta_skill = get_b("beta_skill"),
        beta_em = get_b("beta_em"),
        beta_elo = get_b("beta_elo"),
        beta_home = get_b("beta_home"),
        beta_starter = get_b("beta_starter"),
        beta_opp = get_b("beta_opp"),
        beta_pg = get_b("beta_pg"),
        beta_pa = get_b("beta_pa"),
        beta_elo_x_skill = get_b("beta_elo_x_skill"),
        beta_home_x_skill = get_b("beta_home_x_skill"),
        beta_opp_x_skill = get_b("beta_opp_x_skill"),
        beta_pg_x_skill = get_b("beta_pg_x_skill"),
        beta_pa_x_skill = get_b("beta_pa_x_skill"),
        beta_poss = get_b("beta_poss"),
        beta_poss_x_skill = get_b("beta_poss_x_skill"),
        beta_vac_x_skill = get_b("beta_vac_x_skill"),
        beta_sp_c = get_b("beta_sp_c"),
        beta_sp_fk = get_b("beta_sp_fk"),
        beta_sp_pn = get_b("beta_sp_pn"),
        beta_sp_c_p90 = get_b("beta_sp_c_p90"),
        beta_sp_fk_p90 = get_b("beta_sp_fk_p90"),
        beta_sp_pn_p90 = get_b("beta_sp_pn_p90"),
        r2_train = r2_val
      )
      stat_models[[pg]] <- row_m
      model_rows[[length(model_rows) + 1L]] <- row_m
    }

    # Competition-difficulty residual calibration (strictly on training rows)
    if (isTRUE(include_league) && any(!is.na(dt$.comp[ok_base])) && length(stat_models) > 0L) {
      idx_ok <- which(ok_base)
      pg_ok <- dt$.pos_group[idx_ok]
      pred_ok <- rep(NA_real_, length(idx_ok))
      avail_pgs <- names(stat_models)
      use_pg <- ifelse(pg_ok %in% avail_pgs, pg_ok, "ALL")
      for (pg_u in unique(use_pg)) {
        m_pg <- stat_models[[pg_u]]
        ii <- which(use_pg == pg_u)
        r_idx <- idx_ok[ii]
        st_v <- dt$.is_starter[r_idx]
        st_v[!is.finite(st_v)] <- 0
        sk_r <- sk_vec[r_idx]
        em_r <- dt$.em_frac[r_idx]
        pred_ok[ii] <- m_pg$intercept +
          m_pg$beta_skill * sk_r +
          m_pg$beta_em * em_r +
          m_pg$beta_elo * dt$.elo_100[r_idx] +
          m_pg$beta_home * dt$.is_home[r_idx] +
          m_pg$beta_starter * st_v +
          m_pg$beta_opp * opp_vec[r_idx] +
          m_pg$beta_pg * dt$.log_pg[r_idx] +
          m_pg$beta_pa * dt$.log_pa[r_idx] +
          m_pg$beta_elo_x_skill * sk_r * dt$.elo_100[r_idx] +
          m_pg$beta_home_x_skill * sk_r * dt$.is_home[r_idx] +
          m_pg$beta_opp_x_skill * sk_r * opp_vec[r_idx] +
          m_pg$beta_pg_x_skill * sk_r * dt$.log_pg[r_idx] +
          m_pg$beta_pa_x_skill * sk_r * dt$.log_pa[r_idx] +
          m_pg$beta_poss * dt$.poss_mm[r_idx] +
          m_pg$beta_poss_x_skill * sk_r * dt$.poss_mm[r_idx] +
          m_pg$beta_vac_x_skill * sk_r * vac_vec[r_idx] +
          m_pg$beta_sp_c * em_r * dt$.sp_c[r_idx] +
          m_pg$beta_sp_fk * em_r * dt$.sp_fk[r_idx] +
          m_pg$beta_sp_pn * em_r * dt$.sp_pn[r_idx] +
          m_pg$beta_sp_c_p90 * em_r * dt$.sp_c_p90[r_idx] +
          m_pg$beta_sp_fk_p90 * em_r * dt$.sp_fk_p90[r_idx] +
          m_pg$beta_sp_pn_p90 * em_r * dt$.sp_pn_p90[r_idx]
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
      minutes_model = minutes_model,
      stat_cols = valid_stats,
      skill_col_map = skill_col_map,
      train_cutoff = cutoff_date,
      meta = list(
        n_train_rows = nrow(dt),
        n_stats = length(valid_stats),
        target_mode = target_mode,
        xi_mode = xi_mode,
        role_granularity = if (use_role8) "role8" else "role4",
        ridge = ridge_use,
        by_position = isTRUE(by_position),
        include_league = isTRUE(include_league),
        include_starter = isTRUE(include_starter),
        include_interaction = isTRUE(include_interaction),
        include_tactical = isTRUE(include_tactical),
        include_setpiece = isTRUE(include_setpiece),
        include_vacuum = isTRUE(include_vacuum),
        min_n = as.integer(min_n),
        league_shrink_n = league_shrink_n,
        min_minutes = min_minutes
      )
    ),
    class = c("panna_stat_matchup_model", "list")
  )

  if (isTRUE(verbose)) {
    cli::cli_alert_success(paste0(
      "Fitted matchup & calibration models ({target_mode}/{xi_mode}/{out$meta$role_granularity}) for {length(valid_stats)} stat{?s} ",
      "across {format(nrow(dt), big.mark = ',')} training appearances",
      if (!is.null(cutoff_date)) " (< {cutoff_date})" else "",
      " ({nrow(models_dt)} stat x role fits, {nrow(league_dt)} league offsets)."))
  }

  out
}


#' Predict next-game player match stats with matchup, minutes, and competition calibration
#'
#' Applies a fitted \code{\link{fit_stat_matchup_adjustments}} model to causal
#' player skill estimates (e.g. from \code{\link{estimate_player_skills}}) and
#' upcoming/test fixture context (\code{elo_diff}, \code{is_home},
#' \code{log_opp_<stat>}, \code{log_pred_team_goals}, \code{log_pred_opp_goals},
#' \code{position}, \code{competition}, \code{is_starter}, and expected minutes).
#'
#' @param matchup_model Object of class \code{panna_stat_matchup_model} from
#'   \code{\link{fit_stat_matchup_adjustments}}.
#' @param fixtures_players Data.frame / data.table of player-match rows to
#'   predict.
#' @param skills Optional data.frame / data.table of causal player skill
#'   estimates. If \code{NULL}, skill columns are read directly from
#'   \code{fixtures_players}.
#' @param stat_cols Optional subset of stats from \code{matchup_model$stat_cols}
#'   to predict. Defaults to all fitted stats.
#' @param expected_minutes Optional numeric vector of expected minutes (same
#'   length as \code{nrow(fixtures_players)}). If \code{NULL}, uses
#'   \code{minutes_model} (or \code{matchup_model$minutes_model}) if available,
#'   else reads \code{expected_minutes} / \code{total_minutes} / \code{m5},
#'   defaulting to 90.
#' @param minutes_model Optional \code{panna_club_minutes_model} from
#'   \code{\link{fit_club_expected_minutes}} used to predict expected minutes
#'   when \code{expected_minutes} is \code{NULL}.
#' @param scale \code{"per90"} (default) returns calibrated per-90 rate
#'   forecasts (\code{<stat>_p90_pred}); \code{"match"} returns match-count
#'   forecasts (\code{<stat>_pred}).
#' @param clamp_nonneg Clamp negative predictions to 0 (default \code{TRUE}).
#'
#' @return A data.table with key columns from \code{fixtures_players} plus one
#'   prediction column per stat (\code{<stat>_p90_pred} for \code{scale = "per90"}
#'   or \code{<stat>_pred} for \code{scale = "match"}).
#'
#' @seealso \code{\link{fit_stat_matchup_adjustments}},
#'   \code{\link{fit_club_expected_minutes}}
#' @family estimated skills
#' @export
predict_player_match_stats <- function(matchup_model,
                                       fixtures_players,
                                       skills = NULL,
                                       stat_cols = NULL,
                                       expected_minutes = NULL,
                                       minutes_model = NULL,
                                       scale = c("per90", "match"),
                                       clamp_nonneg = TRUE) {
  if (!inherits(matchup_model, "panna_stat_matchup_model")) {
    cli::cli_abort("{.arg matchup_model} must be a {.cls panna_stat_matchup_model} from {.fn fit_stat_matchup_adjustments}.")
  }
  scale <- match.arg(scale)
  target_mode <- if (!is.null(matchup_model$meta$target_mode)) matchup_model$meta$target_mode else "per90"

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
    sk_pos_opt <- if (!is.na(sk_pos_col)) sk_pos_col else character(0)
    sk_cols_found <- vapply(target_stats, function(st) {
      pref <- matchup_model$skill_col_map[st]
      if (!is.na(pref) && pref %in% names(sk)) pref else .resolve_forecast_stat_col(st, names(sk))
    }, character(1))
    sk_keep <- unique(sk_cols_found[!is.na(sk_cols_found)])
    if ("match_id" %in% names(sk) && "match_id" %in% names(dt)) {
      sk_sub <- unique(sk[, unique(c("match_id", "player_id", sk_keep, sk_pos_opt)), with = FALSE],
                       by = c("match_id", "player_id"))
      dup_c <- setdiff(intersect(names(dt), names(sk_sub)), c("match_id", "player_id"))
      if (length(dup_c)) sk_sub[, (dup_c) := NULL]
      dt <- merge(dt, sk_sub, by = c("match_id", "player_id"), all.x = TRUE, sort = FALSE)
    } else {
      sk_sub <- unique(sk[, unique(c("player_id", sk_keep, sk_pos_opt)), with = FALSE], by = "player_id")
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

  xi_mode <- if (!is.null(matchup_model$meta$xi_mode)) matchup_model$meta$xi_mode else "prematch"
  role_gran <- if (!is.null(matchup_model$meta$role_granularity)) matchup_model$meta$role_granularity else "role4"
  if (role_gran == "role8") {
    pos_group <- .forecast_resolve_role8(dt, xi_mode = xi_mode)
  } else {
    pos_group <- rep(NA_character_, nrow(dt))
    for (pc in intersect(c("pos_group", "position", "primary_position"), names(dt))) {
      miss <- is.na(pos_group)
      if (any(miss)) pos_group[miss] <- .forecast_pos_group(dt[[pc]][miss])
    }
  }

  comp_col <- intersect(c("competition", "league"), names(dt))[1]
  comp_vec <- if (!is.na(comp_col)) as.character(dt[[comp_col]]) else rep(NA_character_, nrow(dt))

  log_pg <- .resolve_goal_anchor(dt, "team")
  log_pa <- .resolve_goal_anchor(dt, "opp")
  poss_mm <- .forecast_safe_num(dt, "poss_mismatch", 0)
  sp_c <- .forecast_safe_num(dt, "sp_corner_share", 0)
  sp_fk <- .forecast_safe_num(dt, "sp_fk_share", 0)
  sp_pn <- .forecast_safe_num(dt, "sp_pen_share", 0)
  sp_c_p90 <- .forecast_safe_num(dt, "sp_corner_p90", 0)
  sp_fk_p90 <- .forecast_safe_num(dt, "sp_fk_p90", 0)
  sp_pn_p90 <- .forecast_safe_num(dt, "sp_pen_p90", 0)

  # Resolve expected minutes
  active_min_mod <- if (!is.null(minutes_model)) minutes_model else matchup_model$minutes_model
  if (!is.null(expected_minutes)) {
    em <- as.numeric(expected_minutes)
  } else if (!is.null(active_min_mod)) {
    em <- predict_club_expected_minutes(active_min_mod, dt)
  } else {
    em_col <- intersect(c("expected_minutes", "total_minutes", "minutes_played", "minsPlayed", "minutes", "m5"), names(dt))[1]
    em <- if (!is.na(em_col)) as.numeric(dt[[em_col]]) else rep(90, nrow(dt))
  }
  em[!is.finite(em) | em < 0] <- 90
  em_frac <- em / 90

  key_cols <- intersect(c("match_id", "match_date", "player_id", "player_name",
                          "team_id", "team_name", "competition", "league", "position"),
                        names(dt))
  out <- dt[, ..key_cols]
  if (target_mode == "count" || !is.null(active_min_mod)) {
    out[, expected_minutes := em]
  }
  if (!is.null(active_min_mod) && !is.null(active_min_mod$play_model)) {
    out[, p_play := predict_club_play_probability(active_min_mod, dt)]
  }
  mods <- matchup_model$models
  l_offs <- matchup_model$league_offsets
  suffix <- if (scale == "per90") "_p90_pred" else "_pred"

  get_coef <- function(row_m, nm) if (nm %in% names(row_m)) row_m[[nm]] else 0

  for (st in target_stats) {
    sk_col <- matchup_model$skill_col_map[st]
    if (is.na(sk_col) || !sk_col %in% names(dt)) {
      sk_col <- .resolve_forecast_stat_col(st, names(dt))
    }
    if (is.na(sk_col)) {
      data.table::set(out, j = paste0(st, suffix), value = rep(NA_real_, nrow(dt)))
      next
    }
    sk_raw <- as.numeric(dt[[sk_col]])
    sk_v <- if (target_mode == "count") pmax(sk_raw, 0) * em_frac else sk_raw
    opp_v <- .resolve_opp_log_col(dt, st)
    vac_v <- .forecast_safe_num(dt, paste0("vac_", st), 0)

    m_st <- mods[stat == st]
    avail_pgs <- m_st$pos_group
    use_pg <- ifelse(pos_group %in% avail_pgs, pos_group, "ALL")
    pred_v <- rep(NA_real_, nrow(dt))

    for (pg_u in unique(use_pg)) {
      row_m <- m_st[pos_group == pg_u]
      if (nrow(row_m) == 0L) next
      ii <- which(use_pg == pg_u)
      pred_v[ii] <- get_coef(row_m, "intercept") +
        get_coef(row_m, "beta_skill") * sk_v[ii] +
        get_coef(row_m, "beta_em") * em_frac[ii] +
        get_coef(row_m, "beta_elo") * elo_100[ii] +
        get_coef(row_m, "beta_home") * is_home[ii] +
        get_coef(row_m, "beta_starter") * is_starter[ii] +
        get_coef(row_m, "beta_opp") * opp_v[ii] +
        get_coef(row_m, "beta_pg") * log_pg[ii] +
        get_coef(row_m, "beta_pa") * log_pa[ii] +
        get_coef(row_m, "beta_elo_x_skill") * sk_v[ii] * elo_100[ii] +
        get_coef(row_m, "beta_home_x_skill") * sk_v[ii] * is_home[ii] +
        get_coef(row_m, "beta_opp_x_skill") * sk_v[ii] * opp_v[ii] +
        get_coef(row_m, "beta_pg_x_skill") * sk_v[ii] * log_pg[ii] +
        get_coef(row_m, "beta_pa_x_skill") * sk_v[ii] * log_pa[ii] +
        get_coef(row_m, "beta_poss") * poss_mm[ii] +
        get_coef(row_m, "beta_poss_x_skill") * sk_v[ii] * poss_mm[ii] +
        get_coef(row_m, "beta_vac_x_skill") * sk_v[ii] * vac_v[ii] +
        get_coef(row_m, "beta_sp_c") * em_frac[ii] * sp_c[ii] +
        get_coef(row_m, "beta_sp_fk") * em_frac[ii] * sp_fk[ii] +
        get_coef(row_m, "beta_sp_pn") * em_frac[ii] * sp_pn[ii] +
        get_coef(row_m, "beta_sp_c_p90") * em_frac[ii] * sp_c_p90[ii] +
        get_coef(row_m, "beta_sp_fk_p90") * em_frac[ii] * sp_fk_p90[ii] +
        get_coef(row_m, "beta_sp_pn_p90") * em_frac[ii] * sp_pn_p90[ii]
    }

    # Add competition calibration offset (skip zero-stat subgroups like outfield saves)
    if (nrow(l_offs) > 0L && any(!is.na(comp_vec))) {
      lo_st <- l_offs[stat == st]
      if (nrow(lo_st) > 0L) {
        m_lo <- match(comp_vec, lo_st$competition)
        add_lo <- ifelse(!is.na(m_lo), lo_st$league_offset[m_lo], 0)
        zero_pgs <- m_st[intercept == 0 & beta_skill == 0 & beta_elo == 0, pos_group]
        if (length(zero_pgs) > 0L) add_lo[use_pg %in% zero_pgs] <- 0
        pred_v <- pred_v + add_lo
      }
    }

    if (isTRUE(clamp_nonneg)) pred_v <- pmax(pred_v, 0)
    if (target_mode == "per90" && scale == "match") {
      pred_v <- pred_v * em_frac
    } else if (target_mode == "count" && scale == "per90") {
      pred_v <- ifelse(em_frac > 0, pred_v / em_frac, 0)
    }
    data.table::set(out, j = paste0(st, suffix), value = pred_v)
  }

  out[]
}


#' Fit per-stat Negative Binomial overdispersion (\code{theta}) for player props
#'
#' Fits per-stat Negative Binomial dispersion parameters \code{theta_stat}
#' (\eqn{\text{Var}(X) = \mu + \mu^2 / \theta}) via maximum likelihood strictly
#' on out-of-sample (Tune / pre-cutoff) player match count predictions and
#' realized counts. Should be fitted separately for \code{xi_mode = "prematch"}
#' and \code{xi_mode = "confirmed"} because pre-match minutes uncertainty
#' induces stronger overdispersion (\code{theta_prematch < theta_confirmed}).
#'
#' @param match_stats Data.frame / data.table of realized played player-match
#'   rows containing \code{match_id}, \code{player_id}, and integer count stat
#'   columns (plus \code{match_date} when \code{train_cutoff} is supplied).
#' @param pred_stats Data.frame / data.table of out-of-sample mean predictions
#'   (e.g. from \code{\link{predict_player_match_stats}(..., scale = "match")})
#'   containing \code{match_id}, \code{player_id}, and \code{<stat>_pred} (or
#'   bare \code{<stat>}) columns.
#' @param stat_cols Optional character vector of count stats to calibrate.
#'   Defaults to all matching stats present in both \code{match_stats} and
#'   \code{pred_stats}.
#' @param train_cutoff Optional Date (or \code{"YYYY-MM-DD"}) to restrict
#'   fitting strictly to \code{match_date < train_cutoff}.
#' @param theta_bounds Numeric length-2 vector of optimization bounds for
#'   \code{theta} (default \code{c(0.1, 200)}).
#' @param xi_mode Label stored in metadata (\code{"prematch"} or
#'   \code{"confirmed"}).
#'
#' @return An S3 object of class \code{panna_stat_dispersion} with named numeric
#'   vector \code{thetas}, per-stat sample sizes \code{n_obs}, and metadata.
#' @seealso \code{\link{predict_player_stat_probs}},
#'   \code{\link{predict_player_match_stats}}
#' @family estimated skills
#' @export
fit_stat_count_dispersion <- function(match_stats,
                                      pred_stats,
                                      stat_cols = NULL,
                                      train_cutoff = NULL,
                                      theta_bounds = c(0.1, 200),
                                      xi_mode = c("prematch", "confirmed")) {
  xi_mode <- match.arg(xi_mode)
  obs <- data.table::copy(data.table::as.data.table(match_stats))
  prd <- data.table::copy(data.table::as.data.table(pred_stats))
  for (req_k in c("match_id", "player_id")) {
    if (!req_k %in% names(obs) || !req_k %in% names(prd)) {
      cli::cli_abort("Both {.arg match_stats} and {.arg pred_stats} must contain {.field {req_k}}.")
    }
  }
  obs[, `:=`(match_id = as.character(match_id), player_id = as.character(player_id))]
  prd[, `:=`(match_id = as.character(match_id), player_id = as.character(player_id))]

  if (!is.null(train_cutoff)) {
    if (!"match_date" %in% names(obs)) {
      cli::cli_abort("{.arg match_stats} must contain {.field match_date} when {.arg train_cutoff} is set.")
    }
    obs[, .md := as.Date(substr(as.character(match_date), 1, 10))]
    obs <- obs[!is.na(.md) & .md < as.Date(train_cutoff)]
    obs[, .md := NULL]
  }

  if (is.null(stat_cols)) {
    cand_p <- sub("_pred$", "", grep("_pred$", names(prd), value = TRUE))
    stat_cols <- intersect(cand_p, names(obs))
    stat_cols <- setdiff(stat_cols, c("xg", "xa"))
  } else {
    stat_cols <- unique(sub("_pred$", "", stat_cols))
  }
  if (length(stat_cols) == 0L) {
    cli::cli_abort("No matching count stat columns found between {.arg match_stats} and {.arg pred_stats}.")
  }

  # Join predicted means onto observed rows
  p_cols_map <- stats::setNames(
    vapply(stat_cols, function(s) {
      if (paste0(s, "_pred") %in% names(prd)) paste0(s, "_pred")
      else if (s %in% names(prd)) s
      else NA_character_
    }, character(1)),
    stat_cols
  )
  valid <- stat_cols[!is.na(p_cols_map) & stat_cols %in% names(obs)]
  if (length(valid) == 0L) {
    cli::cli_abort("None of {.arg stat_cols} exist in both {.arg match_stats} and {.arg pred_stats}.")
  }

  prd_sub <- unique(prd[, c("match_id", "player_id", unname(p_cols_map[valid])), with = FALSE],
                    by = c("match_id", "player_id"))
  data.table::setnames(prd_sub, unname(p_cols_map[valid]), paste0(".mu_", valid))
  m <- merge(obs[, c("match_id", "player_id", valid), with = FALSE],
             prd_sub, by = c("match_id", "player_id"), sort = FALSE)
  if (nrow(m) < 20L) {
    cli::cli_abort("Need at least 20 matched player-match rows to fit Negative Binomial dispersion.")
  }

  thetas <- stats::setNames(numeric(length(valid)), valid)
  n_obs <- stats::setNames(integer(length(valid)), valid)
  log_b <- log(theta_bounds)

  for (s in valid) {
    yv <- as.numeric(m[[s]])
    mv <- as.numeric(m[[paste0(".mu_", s)]])
    ok <- is.finite(yv) & is.finite(mv) & yv >= 0 & mv >= 0
    n_obs[s] <- sum(ok)
    if (n_obs[s] < 20L) {
      thetas[s] <- theta_bounds[2L]
      next
    }
    y_int <- as.integer(round(yv[ok]))
    mu_c <- pmax(mv[ok], 1e-4)
    opt <- stats::optimize(
      function(lth) -mean(stats::dnbinom(y_int, size = exp(lth), mu = mu_c, log = TRUE)),
      interval = log_b
    )
    thetas[s] <- exp(opt$minimum)
  }

  structure(
    list(
      thetas = thetas,
      n_obs = n_obs,
      xi_mode = xi_mode,
      train_cutoff = if (!is.null(train_cutoff)) as.Date(train_cutoff) else NULL
    ),
    class = c("panna_stat_dispersion", "list")
  )
}


#' Predict calibrated player prop tail probabilities \code{P(X >= k)}
#'
#' Computes \code{P(X >= k)} for player counting-stat prop lines using a
#' calibrated Negative Binomial distribution (with optional zero-inflation from
#' \code{1 - p_play} when evaluating full squads or pre-match rosters):
#' \deqn{P(X \ge k) = p_{\text{play}} \cdot P_{\text{NB}}(X \ge k \mid \mu, \theta_{\text{stat}})}
#'
#' @param pred_stats Data.frame / data.table of player mean forecasts (e.g. from
#'   \code{\link{predict_player_match_stats}(..., scale = "match")}).
#' @param dispersion Object of class \code{panna_stat_dispersion} from
#'   \code{\link{fit_stat_count_dispersion}}, OR a named numeric vector of
#'   per-stat \code{theta} values. Ignored when \code{method = "poisson"}.
#' @param lines Specification of prop thresholds: either a named list of integer
#'   threshold vectors (e.g. \code{list(shots = c(1, 2, 3), goals = 1, passes_accurate = c(40, 60))})
#'   or a data.frame with columns \code{stat} and \code{k}.
#' @param p_play Optional numeric vector of appearance probabilities in
#'   \code{[0, 1]} (or column name in \code{pred_stats}). When \code{NULL},
#'   assumes Void-if-DNP conditional-on-playing (\code{p_play = 1}).
#' @param method \code{"negbin"} (default, OOS-calibrated Negative Binomial +
#'   optional zero-inflation) or \code{"poisson"} (naive Poisson benchmark).
#' @param clamp_eps Numeric probability clamp margin (default \code{1e-6}).
#'
#' @return A \code{data.table} containing key columns from \code{pred_stats}
#'   plus one probability column \code{p_<stat>_ge_<k>} per requested prop line.
#' @seealso \code{\link{fit_stat_count_dispersion}},
#'   \code{\link{predict_club_play_probability}},
#'   \code{\link{predict_player_match_stats}}
#' @family estimated skills
#' @export
predict_player_stat_probs <- function(pred_stats,
                                      dispersion = NULL,
                                      lines = list(
                                        shots = c(1L, 2L, 3L),
                                        shots_on_target = c(1L, 2L),
                                        goals = 1L,
                                        tackles = c(2L, 3L),
                                        passes_accurate = c(40L, 60L)
                                      ),
                                      p_play = NULL,
                                      method = c("negbin", "poisson"),
                                      clamp_eps = 1e-6) {
  method <- match.arg(method)
  dt <- data.table::as.data.table(pred_stats)
  n <- nrow(dt)

  # Normalize lines into a (stat, k) data.table
  if (is.data.frame(lines)) {
    if (!all(c("stat", "k") %in% names(lines))) {
      cli::cli_abort("Data.frame {.arg lines} must have columns {.field stat} and {.field k}.")
    }
    line_dt <- data.table::data.table(stat = as.character(lines$stat), k = as.integer(lines$k))
  } else if (is.list(lines) && !is.null(names(lines))) {
    line_dt <- data.table::rbindlist(lapply(names(lines), function(s) {
      data.table::data.table(stat = s, k = as.integer(lines[[s]]))
    }))
  } else {
    cli::cli_abort("{.arg lines} must be a named list of integer thresholds or a data.frame(stat, k).")
  }
  if (any(!is.finite(line_dt$k) | line_dt$k < 1L)) {
    cli::cli_abort("All prop line thresholds {.field k} must be integers >= 1.")
  }

  # Resolve dispersion vector
  theta_vec <- if (inherits(dispersion, "panna_stat_dispersion")) {
    dispersion$thetas
  } else if (is.numeric(dispersion)) {
    dispersion
  } else {
    numeric(0)
  }

  # Resolve p_play vector (zero-inflation weight)
  pp <- rep(1.0, n)
  if (!is.null(p_play)) {
    if (is.character(p_play) && length(p_play) == 1L) {
      if (!p_play %in% names(dt)) {
        cli::cli_abort("Column {.field {p_play}} not found in {.arg pred_stats}.")
      }
      pp <- as.numeric(dt[[p_play]])
    } else {
      pp <- as.numeric(p_play)
      if (length(pp) == 1L) pp <- rep(pp, n)
      if (length(pp) != n) {
        cli::cli_abort("{.arg p_play} length ({length(pp)}) must match nrow(pred_stats) ({n}).")
      }
    }
    pp[!is.finite(pp)] <- 1.0
    pp <- pmin(pmax(pp, 0.0), 1.0)
  }

  key_cols <- intersect(c("match_id", "match_date", "player_id", "player_name",
                          "team_id", "team_name", "competition", "league"),
                        names(dt))
  out <- if (length(key_cols) > 0L) dt[, ..key_cols] else data.table::data.table(.row = seq_len(n))

  for (i in seq_len(nrow(line_dt))) {
    s <- line_dt$stat[i]
    k <- line_dt$k[i]
    mu_col <- if (paste0(s, "_pred") %in% names(dt)) paste0(s, "_pred") else if (s %in% names(dt)) s else NA_character_
    col_out <- sprintf("p_%s_ge_%d", s, k)
    if (is.na(mu_col)) {
      data.table::set(out, j = col_out, value = rep(NA_real_, n))
      next
    }
    mu <- pmax(as.numeric(dt[[mu_col]]), 1e-6)
    mu[!is.finite(mu)] <- 1e-6

    if (method == "poisson") {
      prob <- pp * stats::ppois(k - 1L, lambda = mu, lower.tail = FALSE)
    } else {
      th <- if (s %in% names(theta_vec) && is.finite(theta_vec[s]) && theta_vec[s] > 0) {
        unname(theta_vec[s])
      } else {
        Inf
      }
      if (is.finite(th)) {
        prob <- pp * stats::pnbinom(k - 1L, size = th, mu = mu, lower.tail = FALSE)
      } else {
        prob <- pp * stats::ppois(k - 1L, lambda = mu, lower.tail = FALSE)
      }
    }
    prob <- pmin(pmax(prob, clamp_eps), 1 - clamp_eps)
    data.table::set(out, j = col_out, value = prob)
  }

  if (".row" %in% names(out)) out[, .row := NULL]
  out[]
}


#' @export
print.panna_club_minutes_model <- function(x, ...) {
  xi_m <- if (!is.null(x$xi_mode)) x$xi_mode else "prematch"
  cat(sprintf("<panna_club_minutes_model> [%s]: %d training appearances%s | %d active terms%s\n",
              xi_m, x$n_train,
              if (!is.null(x$train_cutoff)) sprintf(" (< %s)", x$train_cutoff) else "",
              length(x$active_terms),
              if (!is.null(x$play_model)) " | play_model" else ""))
  invisible(x)
}


#' @export
print.panna_stat_dispersion <- function(x, ...) {
  cat(sprintf("<panna_stat_dispersion> [%s]: %d stats%s\n",
              x$xi_mode, length(x$thetas),
              if (!is.null(x$train_cutoff)) sprintf(" (< %s)", x$train_cutoff) else ""))
  if (length(x$thetas) > 0L) {
    df <- data.frame(stat = names(x$thetas), theta = round(unname(x$thetas), 3),
                     n_obs = unname(x$n_obs))
    print(df, row.names = FALSE)
  }
  invisible(x)
}


#' @export
print.panna_stat_matchup_model <- function(x, ...) {
  tm <- if (!is.null(x$meta$target_mode)) x$meta$target_mode else "per90"
  xi <- if (!is.null(x$meta$xi_mode)) x$meta$xi_mode else "prematch"
  rg <- if (!is.null(x$meta$role_granularity)) x$meta$role_granularity else "role4"
  cat(sprintf("<panna_stat_matchup_model>: %d stats (%s/%s/%s), %d training rows%s%s\n",
              length(x$stat_cols), tm, xi, rg, x$meta$n_train_rows,
              if (!is.null(x$train_cutoff)) sprintf(" (< %s)", x$train_cutoff) else "",
              if (!is.null(x$minutes_model)) " | embedded minutes_model" else ""))
  cat("  Stats:", paste(x$stat_cols, collapse = ", "), "\n")
  if (nrow(x$models) > 0L) {
    all_m <- x$models[pos_group == "ALL", .(stat, n, intercept = round(intercept, 4),
                                            beta_skill = round(beta_skill, 3),
                                            beta_elo = round(beta_elo, 4),
                                            beta_opp = round(beta_opp, 4),
                                            beta_home = round(beta_home, 4))]
    print(all_m, row.names = FALSE)
  }
  invisible(x)
}
