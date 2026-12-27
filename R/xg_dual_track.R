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
