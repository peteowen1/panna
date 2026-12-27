# Dual-Track xG (Track A Player-Blind vs Track B Causal Player/GK-Aware)
# & Football Finishing / Goalkeeper Shot-Stopping Ratings
#
# Implements MODELING-PLAYBOOK.md Section 11 for football:
#   - Track A (`xg_geo` / `xgot_geo`): existing 100% player-blind shot quality
#     from `fit_xg_model()` / `fit_xgot_model()`. Zero skill absorption.
#   - Track B (`xg_full` / `xgot_full`): adds strictly causal pre-match
#     Empirical-Bayes shooter finishing skill (`npgoals` vs `npxg`) and
#     goalkeeper shot-stopping skill (`goals_conceded` vs `xgot_faced`) via
#     7-point Gauss-Hermite quadrature.
#   - Sign convention: POSITIVE = GOOD everywhere (panna#235). Shooters with
#     positive skill score MORE than expected; goalkeepers with positive skill
#     CONCEDE FEWER goals than expected (`xgot_faced - goals_conceded`).

# 7-point Gauss-Hermite nodes and weights for Z ~ N(0, 1)
.PANNA_GH7_Z <- c(-3.7504397177, -2.3667594107, -1.1544053947, 0.0,
                   1.1544053947,  2.3667594107,  3.7504397177)
.PANNA_GH7_W <- c(0.0005482689, 0.0307571240, 0.2401231786, 0.4571428571,
                  0.2401231786, 0.0307571240, 0.0005482689)

#' Predict Track B Player- & Keeper-Aware xG via Gauss-Hermite Quadrature
#'
#' Anchors on Track A player-blind `xg_geo` and integrates over strictly causal
#' pre-match shooter finishing skill (`shooter_log_mult`, positive = better
#' finisher) and opposing goalkeeper shot-stopping skill (`gk_log_skill`,
#' positive = better shot-stopper, which lowers goal probability).
#'
#' @param xg_geo Numeric vector of Track A player-blind xG probabilities in
#'   `(0, 1)`.
#' @param shooter_log_mult Numeric vector (or scalar) of causal pre-match
#'   shooter finishing log-odds / log-rate skill. Default `0`.
#' @param shooter_log_sd Numeric vector (or scalar) of posterior SD for the
#'   shooter skill. Default `0`.
#' @param gk_log_skill Numeric vector (or scalar) of causal pre-match
#'   goalkeeper shot-stopping skill (positive = concedes fewer goals). Default `0`.
#' @param gk_log_sd Numeric vector (or scalar) of posterior SD for the
#'   goalkeeper skill. Default `0`.
#' @return Numeric vector of Track B `xg_full` probabilities in `(0, 1)`.
#' @export
predict_xg_full <- function(xg_geo,
                            shooter_log_mult = 0,
                            shooter_log_sd = 0,
                            gk_log_skill = 0,
                            gk_log_sd = 0) {
  n <- length(xg_geo)
  if (n == 0L) return(numeric(0))
  p0 <- pmin(pmax(as.numeric(xg_geo), 1e-6), 1 - 1e-6)
  eta0 <- stats::qlogis(p0)

  s_mu <- rep_len(as.numeric(shooter_log_mult), n)
  s_sd <- pmax(0, rep_len(as.numeric(shooter_log_sd), n))
  g_mu <- rep_len(as.numeric(gk_log_skill), n)
  g_sd <- pmax(0, rep_len(as.numeric(gk_log_sd), n))

  s_mu[!is.finite(s_mu)] <- 0
  s_sd[!is.finite(s_sd)] <- 0
  g_mu[!is.finite(g_mu)] <- 0
  g_sd[!is.finite(g_sd)] <- 0

  mu_shift <- s_mu - g_mu
  tot_sd <- sqrt(s_sd^2 + g_sd^2)

  out <- numeric(n)
  for (k in seq_along(.PANNA_GH7_Z)) {
    out <- out + .PANNA_GH7_W[k] * stats::plogis(eta0 + mu_shift + tot_sd * .PANNA_GH7_Z[k])
  }
  out[is.na(xg_geo)] <- NA_real_
  pmin(pmax(out, 1e-6), 1 - 1e-6)
}

#' Predict Track B Keeper-Aware xGOT via Gauss-Hermite Quadrature
#'
#' Anchors on Track A keeper-blind `xgot_geo` and adjusts for the opposing
#' goalkeeper's strictly causal shot-stopping skill (`gk_log_skill`, positive =
#' concedes fewer goals).
#'
#' @param xgot_geo Numeric vector of Track A keeper-blind xGOT probabilities.
#' @param gk_log_skill Numeric vector (or scalar) of causal pre-match
#'   goalkeeper shot-stopping skill (positive = better keeper).
#' @param gk_log_sd Numeric vector (or scalar) of posterior SD for `gk_log_skill`.
#' @return Numeric vector of Track B `xgot_full` probabilities.
#' @export
predict_xgot_full <- function(xgot_geo, gk_log_skill = 0, gk_log_sd = 0) {
  predict_xg_full(
    xg_geo = xgot_geo,
    shooter_log_mult = 0,
    shooter_log_sd = 0,
    gk_log_skill = gk_log_skill,
    gk_log_sd = gk_log_sd
  )
}

#' Compute Strictly Causal Football Finishing Ratings (Track A -> Track B)
#'
#' Estimates every outfield player's non-penalty finishing skill strictly
#' chronologically (matches on `match_date` only see history `< match_date`)
#' using time-decayed Gamma-Poisson Empirical Bayes centred on the running
#' global goals-to-xG rate so league-average finishing stays at `0.0`.
#'
#' @param match_xmetrics Data frame of per-player-match xMetrics containing
#'   `player_id`, `match_id`, `match_date`, `shots`, `npgoals`, `npxg`, and
#'   optionally `player_name`, `team_name`, `league`, `penalty_goals`,
#'   `ibox_goals`, `ibox_xg`, `obox_goals`, `obox_xg`, `placement_added`.
#' @param k_prior Prior pseudo-xG shrinkage strength (default `50`, tuned
#'   out-of-sample on 2022-23 across 31 Opta leagues).
#' @param half_life_days Exponential decay half-life in days for career skill
#'   (default `1460`, 4 years).
#' @param fast_half_life_days Exponential decay half-life in days for recent
#'   form (default `180`).
#' @param min_shots Minimum career tracked non-penalty shots to appear on the
#'   published leaderboard (default `40L`).
#' @param trajectory_from Earliest date (`YYYY-MM-DD`) to record monthly causal
#'   trajectory snapshots (default `"2019-08-01"`).
#' @return A list with:
#'   - `leaderboard`: `data.table` of current player finishing ratings
#'     (`sign_convention = "positive_is_good"`).
#'   - `monthly`: `data.table` of causal month-end rating snapshots for players
#'     meeting `min_shots`.
#'   - `match_preds`: `data.table` of strictly pre-match `npxg_full`,
#'     `shooter_mult`, `shooter_log_mult`, `shooter_log_sd` aligned to valid
#'     input rows.
#' @export
compute_causal_football_finishing <- function(match_xmetrics,
                                              k_prior = 50,
                                              half_life_days = 1460,
                                              fast_half_life_days = 180,
                                              min_shots = 40L,
                                              trajectory_from = "2019-08-01") {
  req <- c("player_id", "match_id", "match_date", "shots", "npgoals", "npxg")
  miss <- setdiff(req, names(match_xmetrics))
  if (length(miss) > 0L) {
    cli::cli_abort("match_xmetrics missing required column(s): {.val {miss}}")
  }

  dt <- data.table::as.data.table(match_xmetrics)
  dt <- dt[!is.na(player_id) & !is.na(match_date) & !is.na(npxg) & npxg > 0 &
             !is.na(npgoals) & !is.na(shots) & shots > 0]
  if (nrow(dt) == 0L) {
    return(list(
      leaderboard = data.table::data.table(),
      monthly = data.table::data.table(),
      match_preds = data.table::data.table()
    ))
  }

  dt[, match_date := as.Date(match_date)]
  dt[, player_id := as.character(player_id)]
  dt[, match_id := as.character(match_id)]
  if (!"player_name" %in% names(dt)) dt[, player_name := player_id]
  if (!"team_name" %in% names(dt)) dt[, team_name := NA_character_]
  if (!"league" %in% names(dt)) dt[, league := NA_character_]
  if (!"penalty_goals" %in% names(dt)) dt[, penalty_goals := 0]
  if (!"ibox_goals" %in% names(dt)) dt[, ibox_goals := NA_real_]
  if (!"ibox_xg" %in% names(dt)) dt[, ibox_xg := NA_real_]
  if (!"obox_goals" %in% names(dt)) dt[, obox_goals := NA_real_]
  if (!"obox_xg" %in% names(dt)) dt[, obox_xg := NA_real_]
  if (!"placement_added" %in% names(dt)) dt[, placement_added := NA_real_]

  dt[, np_shots := pmax(0, as.numeric(shots) - ifelse(is.na(penalty_goals), 0, as.numeric(penalty_goals)))]
  dt <- dt[np_shots > 0]
  data.table::setorder(dt, match_date, match_id, player_id)

  n <- nrow(dt)
  up <- unique(dt$player_id)
  pi <- match(dt$player_id, up)
  n_p <- length(up)
  days <- as.numeric(dt$match_date)
  g_obs <- as.numeric(dt$npgoals)
  xg_obs <- as.numeric(dt$npxg)
  sh_obs <- as.numeric(dt$np_shots)
  ib_g <- ifelse(is.na(dt$ibox_goals), 0, as.numeric(dt$ibox_goals))
  ib_x <- ifelse(is.na(dt$ibox_xg), 0, as.numeric(dt$ibox_xg))
  ob_g <- ifelse(is.na(dt$obox_goals), 0, as.numeric(dt$obox_goals))
  ob_x <- ifelse(is.na(dt$obox_xg), 0, as.numeric(dt$obox_xg))
  pl_a <- ifelse(is.na(dt$placement_added), 0, as.numeric(dt$placement_added))

  acc_g <- numeric(n_p); acc_xg <- numeric(n_p); acc_sh <- numeric(n_p)
  fast_g <- numeric(n_p); fast_xg <- numeric(n_p)
  ib_acc_g <- numeric(n_p); ib_acc_x <- numeric(n_p)
  ob_acc_g <- numeric(n_p); ob_acc_x <- numeric(n_p)
  pl_acc <- numeric(n_p)
  tot_sh <- numeric(n_p); tot_g <- numeric(n_p); tot_xg <- numeric(n_p)
  last_day <- rep(NA_real_, n_p)

  global_g <- 0.0
  global_xg <- 0.0
  ln2 <- log(2)

  pred_mult <- rep(1.0, n)
  pred_log_mult <- numeric(n)
  pred_log_sd <- rep(1 / sqrt(k_prior), n)
  cum_g_minus_xg_arr <- numeric(n)
  cum_shots_arr <- numeric(n)

  d_chg <- c(1L, which(days[-1L] != days[-n]) + 1L, n + 1L)
  for (b in seq_len(length(d_chg) - 1L)) {
    idx <- d_chg[b]:(d_chg[b + 1L] - 1L)
    cur_day <- days[idx[1L]]
    p_idx <- pi[idx]
    u_p <- unique(p_idx)

    # Running global baseline rate (strictly prior to cur_day)
    alpha_t <- if (global_xg > 100) global_g / global_xg else 1.0

    # Decay existing accumulators to cur_day
    has_prev <- !is.na(last_day[u_p])
    if (any(has_prev)) {
      up_prev <- u_p[has_prev]
      dd <- pmax(0, cur_day - last_day[up_prev])
      dec_s <- if (is.finite(half_life_days)) exp(-ln2 * dd / half_life_days) else rep(1.0, length(up_prev))
      dec_f <- if (is.finite(fast_half_life_days)) exp(-ln2 * dd / fast_half_life_days) else rep(1.0, length(up_prev))
      acc_g[up_prev]    <- acc_g[up_prev] * dec_s
      acc_xg[up_prev]   <- acc_xg[up_prev] * dec_s
      acc_sh[up_prev]   <- acc_sh[up_prev] * dec_s
      ib_acc_g[up_prev] <- ib_acc_g[up_prev] * dec_s
      ib_acc_x[up_prev] <- ib_acc_x[up_prev] * dec_s
      ob_acc_g[up_prev] <- ob_acc_g[up_prev] * dec_s
      ob_acc_x[up_prev] <- ob_acc_x[up_prev] * dec_s
      pl_acc[up_prev]   <- pl_acc[up_prev] * dec_s
      fast_g[up_prev]   <- fast_g[up_prev] * dec_f
      fast_xg[up_prev]  <- fast_xg[up_prev] * dec_f
    }

    # Pre-match causal predictions (centred on alpha_t -> skill_mult ~ 1.0 for avg)
    raw_rate <- (k_prior * alpha_t + acc_g[p_idx]) / (k_prior + acc_xg[p_idx])
    skill_mult <- raw_rate / alpha_t
    pred_mult[idx] <- raw_rate
    pred_log_mult[idx] <- log(pmax(skill_mult, 0.25))
    pred_log_sd[idx] <- 1 / sqrt(pmax(1, k_prior * alpha_t + acc_g[p_idx]))
    cum_g_minus_xg_arr[idx] <- tot_g[p_idx] - tot_xg[p_idx]
    cum_shots_arr[idx] <- tot_sh[p_idx]

    # Update accumulators AFTER cur_day matches
    for (j in idx) {
      pp <- pi[j]
      acc_g[pp]    <- acc_g[pp] + g_obs[j]
      acc_xg[pp]   <- acc_xg[pp] + xg_obs[j]
      acc_sh[pp]   <- acc_sh[pp] + sh_obs[j]
      fast_g[pp]   <- fast_g[pp] + g_obs[j]
      fast_xg[pp]  <- fast_xg[pp] + xg_obs[j]
      ib_acc_g[pp] <- ib_acc_g[pp] + ib_g[j]
      ib_acc_x[pp] <- ib_acc_x[pp] + ib_x[j]
      ob_acc_g[pp] <- ob_acc_g[pp] + ob_g[j]
      ob_acc_x[pp] <- ob_acc_x[pp] + ob_x[j]
      pl_acc[pp]   <- pl_acc[pp] + pl_a[j]
      tot_sh[pp]   <- tot_sh[pp] + sh_obs[j]
      tot_g[pp]    <- tot_g[pp] + g_obs[j]
      tot_xg[pp]   <- tot_xg[pp] + xg_obs[j]
      last_day[pp] <- cur_day
      global_g     <- global_g + g_obs[j]
      global_xg    <- global_xg + xg_obs[j]
    }
  }

  # Final snapshot decayed to max(match_date)
  end_day <- max(days)
  alpha_end <- if (global_xg > 100) global_g / global_xg else 1.0
  dd_end <- pmax(0, end_day - last_day)
  dec_s_end <- if (is.finite(half_life_days)) exp(-ln2 * dd_end / half_life_days) else rep(1.0, n_p)
  dec_f_end <- if (is.finite(fast_half_life_days)) exp(-ln2 * dd_end / fast_half_life_days) else rep(1.0, n_p)

  eg <- acc_g * dec_s_end; exg <- acc_xg * dec_s_end; esh <- acc_sh * dec_s_end
  fg <- fast_g * dec_f_end; fxg <- fast_xg * dec_f_end
  ibg <- ib_acc_g * dec_s_end; ibx <- ib_acc_x * dec_s_end
  obg <- ob_acc_g * dec_s_end; obx <- ob_acc_x * dec_s_end
  epl <- pl_acc * dec_s_end

  # Mean xG per shot across population (~0.10) to translate multiplicative skill into goals / 100 shots
  avg_xg_per_shot <- global_xg / sum(sh_obs)
  avg_g_per_100 <- 100 * avg_xg_per_shot * alpha_end

  skill_mult_end <- ((k_prior * alpha_end + eg) / (k_prior + exg)) / alpha_end
  skill_log_end <- log(pmax(skill_mult_end, 0.25))
  skill_sd_end <- 1 / sqrt(pmax(1, k_prior * alpha_end + eg))
  fin_g_100 <- (skill_mult_end - 1) * avg_g_per_100
  fin_sd_100 <- skill_sd_end * avg_g_per_100

  k_fast <- k_prior * 0.5
  form_mult_end <- ((k_fast * alpha_end + fg) / (k_fast + fxg)) / alpha_end
  form_g_100 <- (form_mult_end - 1) * avg_g_per_100

  k_ctx <- k_prior * 0.65
  ib_mult <- ((k_ctx * alpha_end + ibg) / (k_ctx + ibx)) / alpha_end
  ob_mult <- ((k_ctx * alpha_end + obg) / (k_ctx + obx)) / alpha_end
  ib_g_100 <- (ib_mult - 1) * 100 * (sum(ib_x) / pmax(1, sum(sh_obs))) * alpha_end * 1.4
  ob_g_100 <- (ob_mult - 1) * 100 * (sum(ob_x) / pmax(1, sum(sh_obs))) * alpha_end * 2.5
  pl_100 <- 100 * epl / (esh + 120)

  # Latest club identity per player (avoid World Cup / Euros overwriting club & league)
  intl_leagues <- c("WC", "World_Cup", "UEFA_Euros", "Copa_America", "AFCON", "AFC_Asian_Cup", "EURO")
  club_dt <- dt[!league %in% intl_leagues & !is.na(team_name)]
  club_meta <- if (nrow(club_dt) > 0L) {
    club_dt[, .SD[.N], by = player_id, .SDcols = c("team_name", "league")]
  } else {
    data.table::data.table(player_id = character(), team_name = character(), league = character())
  }
  last_meta <- dt[, .SD[.N], by = player_id, .SDcols = c("player_name", "team_name", "league", "match_date")]
  last_meta <- merge(last_meta, club_meta, by = "player_id", all.x = TRUE, suffixes = c("", "_club"))
  last_meta[, team_name := ifelse(!is.na(team_name_club) & nzchar(team_name_club), team_name_club, team_name)]
  last_meta[, league := ifelse(!is.na(league_club) & nzchar(league_club), league_club, league)]
  last_meta <- last_meta[match(up, player_id)]

  lb <- data.table::data.table(
    player_id = up,
    player_name = last_meta$player_name,
    team = last_meta$team_name,
    league = last_meta$league,
    last_match_date = as.character(last_meta$match_date),
    n_shots = as.integer(round(tot_sh)),
    np_goals = as.integer(round(tot_g)),
    npxg_sum = round(tot_xg, 2),
    g_minus_xg = round(tot_g - tot_xg, 2),
    finishing_goals_per_100 = round(fin_g_100, 2),
    finishing_sd_100 = round(fin_sd_100, 2),
    finishing_pct = round((skill_mult_end - 1) * 100, 1),
    finishing_log_mult = round(skill_log_end, 4),
    finishing_log_sd = round(skill_sd_end, 4),
    form_180d_goals_100 = round(form_g_100, 2),
    ibox_goals_per_100 = round(ib_g_100, 2),
    obox_goals_per_100 = round(ob_g_100, 2),
    placement_per_100 = round(pl_100, 2),
    sign_convention = "positive_is_good"
  )
  lb <- lb[n_shots >= as.integer(min_shots)]
  data.table::setorder(lb, -finishing_goals_per_100, -g_minus_xg)
  lb[, rank := seq_len(.N)]
  data.table::setcolorder(lb, c("rank", setdiff(names(lb), "rank")))

  match_preds <- data.table::data.table(
    match_id = dt$match_id,
    match_date = dt$match_date,
    player_id = dt$player_id,
    player_name = dt$player_name,
    team = dt$team_name,
    league = dt$league,
    np_shots = dt$np_shots,
    np_goals = g_obs,
    npxg_geo = xg_obs,
    npxg_full = xg_obs * pred_mult,
    shooter_mult = pred_mult,
    shooter_log_mult = pred_log_mult,
    shooter_log_sd = pred_log_sd,
    finishing_goals_per_100 = round((exp(pred_log_mult) - 1) * avg_g_per_100, 2),
    finishing_sd_100 = round(pred_log_sd * avg_g_per_100, 2),
    cum_g_minus_xg = round(cum_g_minus_xg_arr, 2),
    cum_shots = as.integer(round(cum_shots_arr))
  )

  # Compact monthly trajectory snapshots for ranked players (last match per player-month)
  elig_ids <- lb$player_id
  mp_sub <- match_preds[player_id %in% elig_ids & match_date >= as.Date(trajectory_from)]
  mp_sub[, ym := format(match_date, "%Y-%m")]
  monthly <- mp_sub[, .SD[.N], by = .(player_id, ym), .SDcols = c(
    "match_date", "player_name", "team", "league",
    "finishing_goals_per_100", "finishing_sd_100", "cum_g_minus_xg", "cum_shots"
  )]
  monthly[, match_date := as.character(match_date)]
  monthly[, sign_convention := "positive_is_good"]
  data.table::setorder(monthly, player_id, ym)

  list(leaderboard = lb, monthly = monthly, match_preds = match_preds)
}

#' Compute Strictly Causal Goalkeeper Shot-Stopping Ratings (Track A -> Track B)
#'
#' Estimates every goalkeeper's shot-stopping skill strictly chronologically
#' (`goals_conceded` vs `xgot_faced`, strictly `< match_date`) using time-decayed
#' Gamma-Poisson Empirical Bayes centred on the running global concession rate.
#' Follows `panna`'s **positive = good** convention (`sign_convention = "positive_is_good"`):
#' positive values mean the keeper prevents MORE goals than an average keeper.
#'
#' @param match_xmetrics Data frame of per-player-match xMetrics containing
#'   `player_id`, `match_id`, `match_date`, `xgot_faced`, `goals_conceded`, and
#'   optionally `player_name`, `team_name`, `league`, `gsaa`, `gsaa_minutes`.
#' @param k_prior Prior pseudo-xGOT-faced shrinkage strength (default `120`,
#'   tuned out-of-sample on 2022-23 across 31 Opta leagues).
#' @param half_life_days Exponential decay half-life in days (default `1460`).
#' @param fast_half_life_days Fast form half-life in days (default `180`).
#' @param min_xgot Minimum career xGOT faced to appear on the published
#'   leaderboard (default `20`).
#' @param trajectory_from Earliest date (`YYYY-MM-DD`) to record monthly causal
#'   trajectory snapshots (default `"2019-08-01"`).
#' @return A list with `leaderboard`, `monthly`, and `match_preds` (`data.table`s).
#' @export
compute_causal_gk_shotstopping <- function(match_xmetrics,
                                           k_prior = 120,
                                           half_life_days = 1460,
                                           fast_half_life_days = 180,
                                           min_xgot = 20,
                                           trajectory_from = "2019-08-01") {
  req <- c("player_id", "match_id", "match_date", "xgot_faced", "goals_conceded")
  miss <- setdiff(req, names(match_xmetrics))
  if (length(miss) > 0L) {
    cli::cli_abort("match_xmetrics missing required column(s): {.val {miss}}")
  }

  dt <- data.table::as.data.table(match_xmetrics)
  dt <- dt[!is.na(player_id) & !is.na(match_date) & !is.na(xgot_faced) & xgot_faced > 0 &
             !is.na(goals_conceded)]
  if (nrow(dt) == 0L) {
    return(list(
      leaderboard = data.table::data.table(),
      monthly = data.table::data.table(),
      match_preds = data.table::data.table()
    ))
  }

  dt[, match_date := as.Date(match_date)]
  dt[, player_id := as.character(player_id)]
  dt[, match_id := as.character(match_id)]
  if (!"player_name" %in% names(dt)) dt[, player_name := player_id]
  if (!"team_name" %in% names(dt)) dt[, team_name := NA_character_]
  if (!"league" %in% names(dt)) dt[, league := NA_character_]
  if (!"gsaa_minutes" %in% names(dt)) dt[, gsaa_minutes := 90]
  data.table::setorder(dt, match_date, match_id, player_id)

  n <- nrow(dt)
  up <- unique(dt$player_id)
  pi <- match(dt$player_id, up)
  n_p <- length(up)
  days <- as.numeric(dt$match_date)
  gc_obs <- as.numeric(dt$goals_conceded)
  xf_obs <- as.numeric(dt$xgot_faced)
  mins_obs <- ifelse(is.na(dt$gsaa_minutes), 90, as.numeric(dt$gsaa_minutes))

  acc_gc <- numeric(n_p); acc_xf <- numeric(n_p)
  fast_gc <- numeric(n_p); fast_xf <- numeric(n_p)
  tot_gc <- numeric(n_p); tot_xf <- numeric(n_p); tot_m <- integer(n_p); tot_min <- numeric(n_p)
  last_day <- rep(NA_real_, n_p)

  global_gc <- 0.0
  global_xf <- 0.0
  ln2 <- log(2)

  pred_mult <- rep(1.0, n)
  pred_log_skill <- numeric(n)
  pred_log_sd <- rep(1 / sqrt(k_prior), n)
  cum_gsaa_arr <- numeric(n)
  cum_xf_arr <- numeric(n)

  d_chg <- c(1L, which(days[-1L] != days[-n]) + 1L, n + 1L)
  for (b in seq_len(length(d_chg) - 1L)) {
    idx <- d_chg[b]:(d_chg[b + 1L] - 1L)
    cur_day <- days[idx[1L]]
    p_idx <- pi[idx]
    u_p <- unique(p_idx)

    alpha_t <- if (global_xf > 100) global_gc / global_xf else 1.0

    has_prev <- !is.na(last_day[u_p])
    if (any(has_prev)) {
      up_prev <- u_p[has_prev]
      dd <- pmax(0, cur_day - last_day[up_prev])
      dec_s <- if (is.finite(half_life_days)) exp(-ln2 * dd / half_life_days) else rep(1.0, length(up_prev))
      dec_f <- if (is.finite(fast_half_life_days)) exp(-ln2 * dd / fast_half_life_days) else rep(1.0, length(up_prev))
      acc_gc[up_prev]  <- acc_gc[up_prev] * dec_s
      acc_xf[up_prev]  <- acc_xf[up_prev] * dec_s
      fast_gc[up_prev] <- fast_gc[up_prev] * dec_f
      fast_xf[up_prev] <- fast_xf[up_prev] * dec_f
    }

    raw_rate <- (k_prior * alpha_t + acc_gc[p_idx]) / (k_prior + acc_xf[p_idx])
    conc_mult <- raw_rate / alpha_t  # < 1 means concedes fewer goals = BETTER keeper!
    pred_mult[idx] <- raw_rate
    # Positive = good convention: gk_log_skill = -log(conc_mult)
    pred_log_skill[idx] <- -log(pmax(conc_mult, 0.35))
    pred_log_sd[idx] <- 1 / sqrt(pmax(1, k_prior * alpha_t + acc_gc[p_idx]))
    cum_gsaa_arr[idx] <- tot_xf[p_idx] * alpha_t - tot_gc[p_idx]
    cum_xf_arr[idx] <- tot_xf[p_idx]

    for (j in idx) {
      pp <- pi[j]
      acc_gc[pp]  <- acc_gc[pp] + gc_obs[j]
      acc_xf[pp]  <- acc_xf[pp] + xf_obs[j]
      fast_gc[pp] <- fast_gc[pp] + gc_obs[j]
      fast_xf[pp] <- fast_xf[pp] + xf_obs[j]
      tot_gc[pp]  <- tot_gc[pp] + gc_obs[j]
      tot_xf[pp]  <- tot_xf[pp] + xf_obs[j]
      tot_m[pp]   <- tot_m[pp] + 1L
      tot_min[pp] <- tot_min[pp] + mins_obs[j]
      last_day[pp] <- cur_day
      global_gc   <- global_gc + gc_obs[j]
      global_xf   <- global_xf + xf_obs[j]
    }
  }

  end_day <- max(days)
  alpha_end <- if (global_xf > 100) global_gc / global_xf else 1.0
  dd_end <- pmax(0, end_day - last_day)
  dec_s_end <- if (is.finite(half_life_days)) exp(-ln2 * dd_end / half_life_days) else rep(1.0, n_p)
  dec_f_end <- if (is.finite(fast_half_life_days)) exp(-ln2 * dd_end / fast_half_life_days) else rep(1.0, n_p)

  egc <- acc_gc * dec_s_end; exf <- acc_xf * dec_s_end
  fgc <- fast_gc * dec_f_end; fxf <- fast_xf * dec_f_end

  # Goals prevented per 100 expected goals faced (100 * (1 - conc_mult)):
  # e.g., +10.0 = prevents 10% more goals than an average keeper (~+4 goals/season).
  conc_mult_end <- ((k_prior * alpha_end + egc) / (k_prior + exf)) / alpha_end
  gk_log_end <- -log(pmax(conc_mult_end, 0.35))
  gk_sd_end <- 1 / sqrt(pmax(1, k_prior * alpha_end + egc))
  saved_per_100 <- (1 - conc_mult_end) * 100
  sd_per_100 <- gk_sd_end * 100

  k_fast <- k_prior * 0.5
  form_conc_end <- ((k_fast * alpha_end + fgc) / (k_fast + fxf)) / alpha_end
  form_saved_100 <- (1 - form_conc_end) * 100

  intl_leagues <- c("WC", "World_Cup", "UEFA_Euros", "Copa_America", "AFCON", "AFC_Asian_Cup", "EURO")
  club_dt <- dt[!league %in% intl_leagues & !is.na(team_name)]
  club_meta <- if (nrow(club_dt) > 0L) {
    club_dt[, .SD[.N], by = player_id, .SDcols = c("team_name", "league")]
  } else {
    data.table::data.table(player_id = character(), team_name = character(), league = character())
  }
  last_meta <- dt[, .SD[.N], by = player_id, .SDcols = c("player_name", "team_name", "league", "match_date")]
  last_meta <- merge(last_meta, club_meta, by = "player_id", all.x = TRUE, suffixes = c("", "_club"))
  last_meta[, team_name := ifelse(!is.na(team_name_club) & nzchar(team_name_club), team_name_club, team_name)]
  last_meta[, league := ifelse(!is.na(league_club) & nzchar(league_club), league_club, league)]
  last_meta <- last_meta[match(up, player_id)]

  lb <- data.table::data.table(
    player_id = up,
    player_name = last_meta$player_name,
    team = last_meta$team_name,
    league = last_meta$league,
    last_match_date = as.character(last_meta$match_date),
    matches = tot_m,
    xgot_faced = round(tot_xf, 1),
    goals_conceded = as.integer(round(tot_gc)),
    gsaa_total = round(tot_xf * alpha_end - tot_gc, 1),
    saved_per_100_xgot = round(saved_per_100, 1),
    saved_sd_100 = round(sd_per_100, 1),
    form_180d_saved_100 = round(form_saved_100, 1),
    gk_log_skill = round(gk_log_end, 4),
    gk_log_sd = round(gk_sd_end, 4),
    sign_convention = "positive_is_good"
  )
  lb <- lb[xgot_faced >= min_xgot]
  data.table::setorder(lb, -saved_per_100_xgot, -gsaa_total)
  lb[, rank := seq_len(.N)]
  data.table::setcolorder(lb, c("rank", setdiff(names(lb), "rank")))

  match_preds <- data.table::data.table(
    match_id = dt$match_id,
    match_date = dt$match_date,
    player_id = dt$player_id,
    player_name = dt$player_name,
    team = dt$team_name,
    league = dt$league,
    xgot_faced_geo = xf_obs,
    xgot_faced_full = xf_obs * pred_mult,
    goals_conceded = gc_obs,
    gk_mult = pred_mult,
    gk_log_skill = pred_log_skill,
    gk_log_sd = pred_log_sd,
    saved_per_100_xgot = round((1 - exp(-pred_log_skill)) * 100, 1),
    saved_sd_100 = round(pred_log_sd * 100, 1),
    cum_gsaa = round(cum_gsaa_arr, 1),
    cum_xgot_faced = round(cum_xf_arr, 1)
  )

  elig_ids <- lb$player_id
  mp_sub <- match_preds[player_id %in% elig_ids & match_date >= as.Date(trajectory_from)]
  mp_sub[, ym := format(match_date, "%Y-%m")]
  monthly <- mp_sub[, .SD[.N], by = .(player_id, ym), .SDcols = c(
    "match_date", "player_name", "team", "league",
    "saved_per_100_xgot", "saved_sd_100", "cum_gsaa", "cum_xgot_faced"
  )]
  monthly[, match_date := as.character(match_date)]
  monthly[, sign_convention := "positive_is_good"]
  data.table::setorder(monthly, player_id, ym)

  list(leaderboard = lb, monthly = monthly, match_preds = match_preds)
}

#' Compute Strictly-Causal Pre-Match Confirmed-XI Finishing & Starting GK Features
#'
#' Aggregates strictly as-of (`< match_date`, zero future peek, zero same-day
#' bleed) Empirical-Bayes outfielder non-penalty finishing skill and starting
#' goalkeeper shot-stopping skill (including backup-GK detection and dropoff vs
#' each team's regular #1 GK) for every match in `matches`.
#'
#' Every column follows `panna`'s **positive = good** convention (`sign_convention =
#' "positive_is_good"`) and [mirror_match_rows()] orientation-symmetry naming
#' (`home_*`, `away_*`, `*_diff`, plus match-total `tot_*` columns).
#'
#' Crucially, unlike joining `compute_causal_football_finishing()$match_preds`
#' on `(match_id, player_id)` (which conditions on whether a starter took a shot
#' during that match — post-match leakage), this builder maintains a chronological
#' day-by-day player & team accumulator strictly `< match_date` and evaluates
#' every confirmed starter from `lineups` weighted by their strictly-prior
#' expected non-penalty xG per start.
#'
#' @param matches Data frame / `data.table` with `match_id`, `match_date`,
#'   `home_team_id`, `away_team_id`.
#' @param lineups Data frame / `data.table` of starting lineups with `match_id`,
#'   `match_date`, `team_id`, `player_id`, `is_starter`, and optionally
#'   `position`, `formation_place`.
#' @param match_xmetrics Data frame / `data.table` of per-player-match xMetrics
#'   with `match_id`, `player_id`, `shots`, `npgoals`, `npxg`, `xgot_faced`,
#'   `goals_conceded`, and optionally `penalty_goals`, `match_date`.
#' @param k_fin Prior pseudo-xG shrinkage for outfielder finishing (default `50`).
#' @param k_gk Prior pseudo-xGOT shrinkage for GK shot-stopping (default `120`).
#' @param half_life_days Decay half-life in days for career skill (default `1460`).
#' @param rate_half_life_days Decay half-life in days for starter shot-share
#'   weighting (`exp_npxg` per start, default `365`).
#' @param reg_gk_window_days Trailing window in days (`< match_date`) used to
#'   identify each team's regular #1 goalkeeper (default `180L`).
#' @param reg_gk_min_starts Minimum team GK starts in `reg_gk_window_days`
#'   required before flagging `backup_gk` (default `3L`).
#' @param min_outfield_starters Minimum outfield starters required to emit
#'   non-`NA` XI finishing features (default `8L`).
#' @return A `data.table` keyed by `match_id` with `home_*`/`away_*`/`*_diff`
#'   and `tot_*` pre-match finishing & GK features, stamped with
#'   `attr(out, "sign_convention") <- "positive_is_good"`.
#' @export
compute_causal_xi_finishing_gk <- function(matches,
                                           lineups,
                                           match_xmetrics,
                                           k_fin = 50,
                                           k_gk = 120,
                                           half_life_days = 1460,
                                           rate_half_life_days = 365,
                                           reg_gk_window_days = 180L,
                                           reg_gk_min_starts = 3L,
                                           min_outfield_starters = 8L) {
  req_m <- c("match_id", "match_date", "home_team_id", "away_team_id")
  miss_m <- setdiff(req_m, names(matches))
  if (length(miss_m) > 0L) cli::cli_abort("matches missing {.val {miss_m}}.")
  req_l <- c("match_id", "team_id", "player_id", "is_starter")
  miss_l <- setdiff(req_l, names(lineups))
  if (length(miss_l) > 0L) cli::cli_abort("lineups missing {.val {miss_l}}.")

  fast_date <- function(x) {
    if (inherits(x, "Date")) return(x)
    s <- substr(as.character(x), 1L, 10L)
    u <- unique(s)
    as.Date(u)[match(s, u)]
  }

  m_dt <- data.table::as.data.table(matches)[, .(
    match_id     = as.character(match_id),
    match_date   = fast_date(match_date),
    home_team_id = as.character(home_team_id),
    away_team_id = as.character(away_team_id)
  )]
  m_dt <- unique(m_dt[!is.na(match_date)], by = "match_id")
  nm <- nrow(m_dt)
  if (nm == 0L) return(data.table::data.table(match_id = character()))
  max_mdate <- max(m_dt$match_date)

  lu <- data.table::as.data.table(lineups)
  lu <- lu[is_starter %in% TRUE]
  lu[, `:=`(
    match_id  = as.character(match_id),
    team_id   = as.character(team_id),
    player_id = as.character(player_id)
  )]
  if ("match_date" %in% names(lu)) {
    lu[, match_date := fast_date(match_date)]
  } else {
    lu[m_dt, match_date := i.match_date, on = "match_id"]
  }
  lu <- lu[!is.na(match_date) & match_date <= max_mdate & !is.na(player_id)]
  has_pos <- "position" %in% names(lu)
  has_fp  <- "formation_place" %in% names(lu)
  lu[, is_gk := (if (has_pos) (as.character(position) == "Goalkeeper") else FALSE) |
                  (if (has_fp) (!is.na(formation_place) & as.character(formation_place) == "1") else FALSE)]
  lu[is.na(is_gk), is_gk := FALSE]
  lu <- unique(lu, by = c("match_id", "team_id", "player_id"))

  target_ids  <- m_dt$match_id
  lu_tgt      <- lu[match_id %chin% target_ids]
  rel_players <- unique(lu_tgt$player_id)
  rel_teams   <- unique(c(m_dt$home_team_id, m_dt$away_team_id))
  lu_hist     <- lu[player_id %chin% rel_players | (is_gk & team_id %chin% rel_teams)]

  xm <- data.table::as.data.table(match_xmetrics)
  xm[, `:=`(match_id = as.character(match_id), player_id = as.character(player_id))]
  if (!"match_date" %in% names(xm)) {
    md_map <- unique(rbind(lu[, .(match_id, match_date)], m_dt[, .(match_id, match_date)]), by = "match_id")
    xm[md_map, match_date := i.match_date, on = "match_id"]
  } else {
    xm[, match_date := fast_date(match_date)]
  }
  xm <- xm[!is.na(match_date) & match_date <= max_mdate & !is.na(player_id)]
  if (!"penalty_goals" %in% names(xm)) xm[, penalty_goals := 0]
  if (!"shots" %in% names(xm)) xm[, shots := 0]
  if (!"npgoals" %in% names(xm)) xm[, npgoals := NA_real_]
  if (!"npxg" %in% names(xm)) xm[, npxg := NA_real_]
  if (!"xgot_faced" %in% names(xm)) xm[, xgot_faced := NA_real_]
  if (!"goals_conceded" %in% names(xm)) xm[, goals_conceded := NA_real_]
  xm[, np_shots := pmax(0, data.table::fifelse(is.na(shots), 0, as.numeric(shots)) -
                          data.table::fifelse(is.na(penalty_goals), 0, as.numeric(penalty_goals)))]

  xm_sh <- xm[!is.na(npxg) & npxg > 0 & !is.na(npgoals) & np_shots > 0,
              .(g = sum(as.numeric(npgoals)), xg = sum(as.numeric(npxg)), sh = sum(as.numeric(np_shots))),
              by = .(day = as.integer(match_date), player_id)]
  xm_gk <- xm[!is.na(xgot_faced) & xgot_faced > 0 & !is.na(goals_conceded),
              .(gc = sum(as.numeric(goals_conceded)), xf = sum(as.numeric(xgot_faced))),
              by = .(day = as.integer(match_date), player_id)]

  all_p <- unique(c(lu_hist$player_id, xm_sh$player_id, xm_gk$player_id))
  n_p <- length(all_p)
  lu_hist[, `:=`(p_idx = match(player_id, all_p), day = as.integer(match_date))]
  lu_tgt[,  `:=`(p_idx = match(player_id, all_p), day = as.integer(match_date),
                 m_idx = match(match_id, m_dt$match_id))]
  xm_sh[, p_idx := match(player_id, all_p)]
  xm_gk[, p_idx := match(player_id, all_p)]
  m_dt[, day := as.integer(match_date)]

  lu_st_agg  <- lu_hist[player_id %chin% rel_players, .(n_st = .N), by = .(day, p_idx)]
  lu_gk_only <- lu_hist[is_gk & team_id %chin% rel_teams, .(day, team_id, p_idx)]

  all_days <- sort(unique(c(m_dt$day, lu_st_agg$day, lu_gk_only$day, xm_sh$day, xm_gk$day)))
  n_days <- length(all_days)

  make_idx_list <- function(keys, n_bins) {
    out_l <- vector("list", n_bins)
    if (length(keys) == 0L) return(out_l)
    sp <- split(seq_along(keys), keys)
    out_l[as.integer(names(sp))] <- sp
    out_l
  }

  lu_t_by_m   <- make_idx_list(lu_tgt$m_idx, nm)
  m_by_day    <- make_idx_list(match(m_dt$day, all_days), n_days)
  st_by_day   <- make_idx_list(match(lu_st_agg$day, all_days), n_days)
  gklu_by_day <- make_idx_list(match(lu_gk_only$day, all_days), n_days)
  sh_by_day   <- make_idx_list(match(xm_sh$day, all_days), n_days)
  gk_by_day   <- make_idx_list(match(xm_gk$day, all_days), n_days)

  m_id_v <- m_dt$match_id; m_ht_v <- m_dt$home_team_id; m_at_v <- m_dt$away_team_id
  lt_tid <- lu_tgt$team_id; lt_pid <- lu_tgt$p_idx; lt_gk <- lu_tgt$is_gk
  st_pid <- lu_st_agg$p_idx; st_n <- as.numeric(lu_st_agg$n_st)
  gklu_tid <- lu_gk_only$team_id; gklu_pid <- lu_gk_only$p_idx
  sh_pid <- xm_sh$p_idx; sh_g <- xm_sh$g; sh_xg <- xm_sh$xg; sh_n <- xm_sh$sh
  gk_pid <- xm_gk$p_idx; gk_gc <- xm_gk$gc; gk_xf <- xm_gk$xf

  acc_g <- numeric(n_p); acc_xg <- numeric(n_p); acc_sh <- numeric(n_p)
  acc_xg_r <- numeric(n_p); acc_st_r <- numeric(n_p)
  last_sh_day <- rep(NA_real_, n_p); last_st_day <- rep(NA_real_, n_p)
  acc_gc <- numeric(n_p); acc_xf <- numeric(n_p); tot_xf <- numeric(n_p)
  last_gk_day <- rep(NA_real_, n_p)

  global_g <- 0.0; global_xg <- 0.0; global_gc <- 0.0; global_xf <- 0.0
  ln2 <- log(2)
  team_gk_hist <- new.env(hash = TRUE, parent = emptyenv(), size = 4096L)

  h_fin_w <- rep(NA_real_, nm); a_fin_w <- rep(NA_real_, nm)
  h_fin_xg <- rep(NA_real_, nm); a_fin_xg <- rep(NA_real_, nm)
  h_fin_mn <- rep(NA_real_, nm); a_fin_mn <- rep(NA_real_, nm)
  h_fin_t3 <- rep(NA_real_, nm); a_fin_t3 <- rep(NA_real_, nm)
  h_fin_sd <- rep(NA_real_, nm); a_fin_sd <- rep(NA_real_, nm)
  h_gk_sk <- rep(NA_real_, nm); a_gk_sk <- rep(NA_real_, nm)
  h_gk_sd <- rep(NA_real_, nm); a_gk_sd <- rep(NA_real_, nm)
  h_gk_exp <- rep(NA_real_, nm); a_gk_exp <- rep(NA_real_, nm)
  h_bk_gk <- rep(NA_real_, nm); a_bk_gk <- rep(NA_real_, nm)
  h_gk_vs_reg <- rep(NA_real_, nm); a_gk_vs_reg <- rep(NA_real_, nm)
  h_gk_vs_reg_exp <- rep(NA_real_, nm); a_gk_vs_reg_exp <- rep(NA_real_, nm)

  get_gk_skill <- function(gp, cur_d, alpha_gk) {
    ld <- last_gk_day[gp]
    if (is.na(ld)) return(list(sk = 0.0, sd = 1 / sqrt(k_gk * alpha_gk), exp_log = 0.0))
    dec <- if (is.finite(half_life_days)) exp(-ln2 * max(0, cur_d - ld) / half_life_days) else 1.0
    gc_d <- acc_gc[gp] * dec; xf_d <- acc_xf[gp] * dec
    cm <- ((k_gk * alpha_gk + gc_d) / (k_gk + xf_d)) / alpha_gk
    list(sk = -log(max(cm, 0.35)), sd = 1 / sqrt(max(1, k_gk * alpha_gk + gc_d)),
         exp_log = log1p(tot_xf[gp]))
  }

  score_side <- function(pids, gks, tid, cur_d, alpha_sh, alpha_gk) {
    gk_i <- which(gks)
    if (length(gk_i) == 0L) {
      xf_s <- tot_xf[pids]
      if (any(xf_s > 0)) gk_i <- which.max(xf_s)
    } else if (length(gk_i) > 1L) {
      gk_i <- gk_i[which.max(tot_xf[pids[gk_i]])]
    }
    of_pids <- if (length(gk_i) == 1L) pids[-gk_i] else pids
    fin_w <- fin_xg <- fin_mn <- fin_t3 <- fin_sd <- NA_real_
    if (length(of_pids) >= min_outfield_starters) {
      ld_sh <- last_sh_day[of_pids]; has_sh <- !is.na(ld_sh)
      dd_sh <- pmax(0, cur_d - ifelse(has_sh, ld_sh, cur_d))
      dec_s <- ifelse(has_sh, if (is.finite(half_life_days)) exp(-ln2 * dd_sh / half_life_days) else 1.0, 0)
      dec_r <- ifelse(has_sh, if (is.finite(rate_half_life_days)) exp(-ln2 * dd_sh / rate_half_life_days) else 1.0, 0)
      g_d <- ifelse(has_sh, acc_g[of_pids] * dec_s, 0)
      xg_d <- ifelse(has_sh, acc_xg[of_pids] * dec_s, 0)
      xgr_d <- ifelse(has_sh, acc_xg_r[of_pids] * dec_r, 0)

      ld_st <- last_st_day[of_pids]; has_st <- !is.na(ld_st)
      dd_st <- pmax(0, cur_d - ifelse(has_st, ld_st, cur_d))
      dec_st <- ifelse(has_st, if (is.finite(rate_half_life_days)) exp(-ln2 * dd_st / rate_half_life_days) else 1.0, 0)
      st_d <- ifelse(has_st, acc_st_r[of_pids] * dec_st, 0)

      exp_npxg <- (0.15 + xgr_d) / (3.0 + st_d)
      s_mult <- ((k_fin * alpha_sh + g_d) / (k_fin + xg_d)) / alpha_sh
      f_log <- log(pmax(s_mult, 0.25))
      f_sd <- 1 / sqrt(pmax(1, k_fin * alpha_sh + g_d))
      w_norm <- exp_npxg / sum(exp_npxg)
      fin_w <- sum(w_norm * f_log)
      fin_xg <- sum(exp_npxg * (s_mult - 1.0))
      fin_mn <- mean(f_log)
      ord3 <- order(exp_npxg, decreasing = TRUE)[seq_len(min(3L, length(of_pids)))]
      fin_t3 <- mean(f_log[ord3])
      fin_sd <- sqrt(sum((w_norm^2) * (f_sd^2)))
    }

    gk_sk <- gk_sd <- gk_exp <- bk_gk <- gk_vs_reg <- gk_vs_reg_exp <- NA_real_
    if (length(gk_i) == 1L) {
      gp <- pids[gk_i]
      gs <- get_gk_skill(gp, cur_d, alpha_gk)
      gk_sk <- gs$sk; gk_sd <- gs$sd; gk_exp <- gs$exp_log
      hist <- team_gk_hist[[tid]]
      if (!is.null(hist)) {
        keep <- (cur_d - hist$day) <= reg_gk_window_days & hist$day < cur_d
        if (sum(keep) >= reg_gk_min_starts) {
          hp <- hist$pid[keep]; hd <- hist$day[keep]
          u_hp <- unique(hp); tab <- tabulate(match(hp, u_hp))
          cands <- u_hp[tab == max(tab)]
          reg_gp <- if (length(cands) == 1L) cands else {
            cands[which.max(vapply(cands, function(cc) max(hd[hp == cc]), integer(1L)))]
          }
          bk_gk <- as.numeric(gp != reg_gp)
          if (gp == reg_gp) {
            gk_vs_reg <- 0.0; gk_vs_reg_exp <- 0.0
          } else {
            rs <- get_gk_skill(reg_gp, cur_d, alpha_gk)
            gk_vs_reg <- gk_sk - rs$sk
            gk_vs_reg_exp <- gk_exp - rs$exp_log
          }
        }
      }
    }
    list(fin_w = fin_w, fin_xg = fin_xg, fin_mn = fin_mn, fin_t3 = fin_t3, fin_sd = fin_sd,
         gk_sk = gk_sk, gk_sd = gk_sd, gk_exp = gk_exp, bk_gk = bk_gk,
         gk_vs_reg = gk_vs_reg, gk_vs_reg_exp = gk_vs_reg_exp)
  }

  for (di in seq_len(n_days)) {
    d_val <- all_days[di]
    alpha_sh <- if (global_xg > 100) global_g / global_xg else 1.0
    alpha_gk <- if (global_xf > 100) global_gc / global_xf else 1.0

    m_rows <- m_by_day[[di]]
    if (!is.null(m_rows)) {
      for (mi in m_rows) {
        lr <- lu_t_by_m[[mi]]
        if (is.null(lr)) next
        tids <- lt_tid[lr]; pids <- lt_pid[lr]; gks <- lt_gk[lr]
        hi <- which(tids == m_ht_v[mi]); ai <- which(tids == m_at_v[mi])
        if (length(hi) > 0L) {
          sH <- score_side(pids[hi], gks[hi], m_ht_v[mi], d_val, alpha_sh, alpha_gk)
          h_fin_w[mi] <- sH$fin_w; h_fin_xg[mi] <- sH$fin_xg; h_fin_mn[mi] <- sH$fin_mn
          h_fin_t3[mi] <- sH$fin_t3; h_fin_sd[mi] <- sH$fin_sd
          h_gk_sk[mi] <- sH$gk_sk; h_gk_sd[mi] <- sH$gk_sd; h_gk_exp[mi] <- sH$gk_exp
          h_bk_gk[mi] <- sH$bk_gk; h_gk_vs_reg[mi] <- sH$gk_vs_reg; h_gk_vs_reg_exp[mi] <- sH$gk_vs_reg_exp
        }
        if (length(ai) > 0L) {
          sA <- score_side(pids[ai], gks[ai], m_at_v[mi], d_val, alpha_sh, alpha_gk)
          a_fin_w[mi] <- sA$fin_w; a_fin_xg[mi] <- sA$fin_xg; a_fin_mn[mi] <- sA$fin_mn
          a_fin_t3[mi] <- sA$fin_t3; a_fin_sd[mi] <- sA$fin_sd
          a_gk_sk[mi] <- sA$gk_sk; a_gk_sd[mi] <- sA$gk_sd; a_gk_exp[mi] <- sA$gk_exp
          a_bk_gk[mi] <- sA$bk_gk; a_gk_vs_reg[mi] <- sA$gk_vs_reg; a_gk_vs_reg_exp[mi] <- sA$gk_vs_reg_exp
        }
      }
    }

    st_rows <- st_by_day[[di]]
    if (!is.null(st_rows)) {
      pp <- st_pid[st_rows]; has_p <- !is.na(last_st_day[pp])
      if (any(has_p)) {
        pp_h <- pp[has_p]
        if (is.finite(rate_half_life_days)) {
          acc_st_r[pp_h] <- acc_st_r[pp_h] * exp(-ln2 * pmax(0, d_val - last_st_day[pp_h]) / rate_half_life_days)
        }
      }
      acc_st_r[pp] <- acc_st_r[pp] + st_n[st_rows]
      last_st_day[pp] <- d_val
    }
    gl_rows <- gklu_by_day[[di]]
    if (!is.null(gl_rows)) {
      for (idx in gl_rows) {
        tid <- gklu_tid[idx]; pp <- gklu_pid[idx]
        h <- team_gk_hist[[tid]]
        if (is.null(h)) {
          team_gk_hist[[tid]] <- list(pid = pp, day = d_val)
        } else {
          keep <- (d_val - h$day) <= reg_gk_window_days
          team_gk_hist[[tid]] <- list(pid = c(h$pid[keep], pp), day = c(h$day[keep], d_val))
        }
      }
    }
    s_rows <- sh_by_day[[di]]
    if (!is.null(s_rows)) {
      pp <- sh_pid[s_rows]; has_p <- !is.na(last_sh_day[pp])
      if (any(has_p)) {
        pp_h <- pp[has_p]; dd <- pmax(0, d_val - last_sh_day[pp_h])
        dec_s <- if (is.finite(half_life_days)) exp(-ln2 * dd / half_life_days) else 1.0
        dec_r <- if (is.finite(rate_half_life_days)) exp(-ln2 * dd / rate_half_life_days) else 1.0
        acc_g[pp_h] <- acc_g[pp_h] * dec_s; acc_xg[pp_h] <- acc_xg[pp_h] * dec_s
        acc_sh[pp_h] <- acc_sh[pp_h] * dec_s; acc_xg_r[pp_h] <- acc_xg_r[pp_h] * dec_r
      }
      acc_g[pp] <- acc_g[pp] + sh_g[s_rows]; acc_xg[pp] <- acc_xg[pp] + sh_xg[s_rows]
      acc_sh[pp] <- acc_sh[pp] + sh_n[s_rows]; acc_xg_r[pp] <- acc_xg_r[pp] + sh_xg[s_rows]
      last_sh_day[pp] <- d_val
      global_g <- global_g + sum(sh_g[s_rows]); global_xg <- global_xg + sum(sh_xg[s_rows])
    }
    g_rows <- gk_by_day[[di]]
    if (!is.null(g_rows)) {
      pp <- gk_pid[g_rows]; has_p <- !is.na(last_gk_day[pp])
      if (any(has_p)) {
        pp_h <- pp[has_p]
        dec <- if (is.finite(half_life_days)) exp(-ln2 * pmax(0, d_val - last_gk_day[pp_h]) / half_life_days) else 1.0
        acc_gc[pp_h] <- acc_gc[pp_h] * dec; acc_xf[pp_h] <- acc_xf[pp_h] * dec
      }
      acc_gc[pp] <- acc_gc[pp] + gk_gc[g_rows]; acc_xf[pp] <- acc_xf[pp] + gk_xf[g_rows]
      tot_xf[pp] <- tot_xf[pp] + gk_xf[g_rows]; last_gk_day[pp] <- d_val
      global_gc <- global_gc + sum(gk_gc[g_rows]); global_xf <- global_xf + sum(gk_xf[g_rows])
    }
  }

  out <- data.table::data.table(
    match_id = m_id_v,
    home_xi_fin_weighted = h_fin_w,   away_xi_fin_weighted = a_fin_w,   xi_fin_weighted_diff = h_fin_w - a_fin_w,
    home_xi_fin_xgoals   = h_fin_xg,  away_xi_fin_xgoals   = a_fin_xg,  xi_fin_xgoals_diff   = h_fin_xg - a_fin_xg,
    home_xi_fin_mean     = h_fin_mn,  away_xi_fin_mean     = a_fin_mn,  xi_fin_mean_diff     = h_fin_mn - a_fin_mn,
    home_xi_fin_top3     = h_fin_t3,  away_xi_fin_top3     = a_fin_t3,  xi_fin_top3_diff     = h_fin_t3 - a_fin_t3,
    home_xi_fin_sd       = h_fin_sd,  away_xi_fin_sd       = a_fin_sd,  xi_fin_sd_diff       = h_fin_sd - a_fin_sd,
    home_gk_skill        = h_gk_sk,   away_gk_skill        = a_gk_sk,   gk_skill_diff        = h_gk_sk - a_gk_sk,
    home_gk_sd           = h_gk_sd,   away_gk_sd           = a_gk_sd,   gk_sd_diff           = h_gk_sd - a_gk_sd,
    home_gk_exp_log      = h_gk_exp,  away_gk_exp_log      = a_gk_exp,  gk_exp_log_diff      = h_gk_exp - a_gk_exp,
    home_backup_gk       = h_bk_gk,   away_backup_gk       = a_bk_gk,   backup_gk_diff       = h_bk_gk - a_bk_gk,
    home_gk_vs_reg       = h_gk_vs_reg, away_gk_vs_reg     = a_gk_vs_reg, gk_vs_reg_diff     = h_gk_vs_reg - a_gk_vs_reg,
    home_gk_vs_reg_exp   = h_gk_vs_reg_exp, away_gk_vs_reg_exp = a_gk_vs_reg_exp, gk_vs_reg_exp_diff = h_gk_vs_reg_exp - a_gk_vs_reg_exp,
    tot_xi_fin_xgoals    = h_fin_xg + a_fin_xg,
    tot_gk_skill         = h_gk_sk + a_gk_sk,
    tot_backup_gk        = h_bk_gk + a_bk_gk
  )
  data.table::setattr(out, "sign_convention", "positive_is_good")
  out
}
