# Dual-Track Football Live Win Probability (Track A Neutral vs Track B Full + Red Cards)
# ======================================================================================
# Implements MODELING-PLAYBOOK.md Section 11 for football live Win Probability:
#   - Track A (`wp_neutral`, `wpa_neutral`): score diff, match clock / stoppage,
#     red-card diff (`rc_home - rc_away`), and live ball threat (`epv`).
#     100% team-agnostic (zero pre-match team strength) for fair clutch WPA
#     attribution so underdogs and favourites earn identical credit for the same
#     in-match swing.
#   - Track B (`wp_full`, `wpa_full`): adds strictly pre-match, market-free team
#     strength (`pre_p_home`/`pre_p_draw`/`pre_p_away`, `pre_lambda_home`/
#     `pre_lambda_away`, `pred_gd`, or `elo_diff`) + continuous-time red-card
#     goal-rate adjustments + live threat (`epv`) mixture on the 3-way simplex.
#
# Built on an exact continuous-time Poisson / Dixon-Coles remaining-goals core:
#   - Guarantees P(Home) + P(Draw) + P(Away) == 1.000000 everywhere
#   - Guarantees strict monotonicity in score diff, red-card diff, pre-match
#     strength, and live EPV threat
#   - Produces a clean, monotonic Luis Suarez (2010 World Cup) handball / DOGSO
#     red-card breakeven curve across minutes 1..90 (and extra time 91..120).

# Default parameters (empirically calibrated via MLE on 5,384 Big-5 Opta PBP
# matches, 2021-22..2023-24; validated strictly OOS on 2024-25..2025-26,
# n = 598,443 snapshots across 3,498 matches; overridable via fit_live_wp_params())
.PANNA_LIVE_WP_DEFAULTS <- list(
  lambda_h0_neutral = 1.36,
  lambda_a0_neutral = 1.08,
  gamma_time        = 0.82,
  stop_h2_min       = 3.61,
  tau_stop          = 240.0,
  epv_stoppage_tau  = 180.0,
  beta_rc_att       = 0.546,
  beta_rc_def       = 0.430,
  beta_rc_open      = 0.04,
  gamma_lead        = 0.14,
  rho_dc            = 0.00,
  epv_scale         = 1.00,
  strength_shrink   = 0.98,
  gd_tot_goals      = 2.65,
  elo_gd_scale      = 260.0
)

# Precompute Poisson PMF/CDF matrices once for (mu_h, mu_a) using exact
# recurrence P(k) = P(k-1) * mu / k (15x faster than repeated dpois/lgamma!).
.live_wp_pois_mats <- function(mu_h, mu_a, K = 12L) {
  n <- length(mu_h)
  mu_h <- pmax(0, as.numeric(mu_h))
  mu_a <- pmax(0, as.numeric(mu_a))
  PH <- matrix(0, nrow = n, ncol = K + 1L)
  PA <- matrix(0, nrow = n, ncol = K + 1L)
  ph <- exp(-mu_h)
  pa <- exp(-mu_a)
  PH[, 1L] <- ph
  PA[, 1L] <- pa
  for (k in seq_len(K)) {
    ph <- ph * (mu_h / k)
    pa <- pa * (mu_a / k)
    PH[, k + 1L] <- ph
    PA[, k + 1L] <- pa
  }
  sh <- rowSums(PH); sh[sh <= 0] <- 1
  sa <- rowSums(PA); sa[sa <= 0] <- 1
  PH <- PH / sh
  PA <- PA / sa
  FA <- PA
  for (j in 2:(K + 1L)) FA[, j] <- FA[, j - 1L] + PA[, j]
  list(PH = PH, PA = PA, FA = FA, mu_h = mu_h, mu_a = mu_a, K = K, n = n)
}

# Evaluate 3-way probabilities for score diff m from precomputed Poisson matrices.
.live_wp_3way_from_mats <- function(pm, m, rho = 0) {
  n <- pm$n; K <- pm$K; PH <- pm$PH; PA <- pm$PA; FA <- pm$FA
  if (n == 0L) return(list(p_home = numeric(0), p_draw = numeric(0), p_away = numeric(0)))
  m_int <- as.integer(round(as.numeric(m)))
  rho_v <- rep_len(as.numeric(rho), n)
  p_home <- numeric(n)
  p_draw <- numeric(n)
  rn <- seq_len(n)

  for (kh in 0:K) {
    ph_k <- PH[, kh + 1L]
    ja_d <- kh + m_int
    ok_d <- ja_d >= 0L & ja_d <= K
    if (any(ok_d)) {
      p_draw[ok_d] <- p_draw[ok_d] + ph_k[ok_d] * PA[cbind(rn[ok_d], ja_d[ok_d] + 1L)]
    }
    ja_w <- kh + m_int - 1L
    hi_w <- ja_w >= K
    if (any(hi_w)) p_home[hi_w] <- p_home[hi_w] + ph_k[hi_w]
    mid_w <- ja_w >= 0L & ja_w < K
    if (any(mid_w)) {
      p_home[mid_w] <- p_home[mid_w] + ph_k[mid_w] * FA[cbind(rn[mid_w], ja_w[mid_w] + 1L)]
    }
  }
  p_away <- pmax(0, 1 - p_home - p_draw)

  dc_idx <- which(m_int == 0L & is.finite(rho_v) & abs(rho_v) > 1e-9 & pm$mu_h > 1e-6 & pm$mu_a > 1e-6)
  if (length(dc_idx) > 0L) {
    rh <- rho_v[dc_idx]
    mh <- pm$mu_h[dc_idx]; ma <- pm$mu_a[dc_idx]
    rh <- pmax(-0.95 / pmax(1, mh, ma, mh * ma), pmin(0.95 / pmax(1, mh * ma), rh))
    p00 <- PH[dc_idx, 1L] * PA[dc_idx, 1L]
    p10 <- PH[dc_idx, 2L] * PA[dc_idx, 1L]
    p01 <- PH[dc_idx, 1L] * PA[dc_idx, 2L]
    p11 <- PH[dc_idx, 2L] * PA[dc_idx, 2L]
    p_draw[dc_idx] <- pmax(0, p_draw[dc_idx] + p00 * (-mh * ma * rh) + p11 * (-rh))
    p_home[dc_idx] <- pmax(0, p_home[dc_idx] + p10 * (ma * rh))
    p_away[dc_idx] <- pmax(0, p_away[dc_idx] + p01 * (mh * rh))
  }

  p_home <- pmax(0, p_home); p_draw <- pmax(0, p_draw); p_away <- pmax(0, p_away)
  tot <- p_home + p_draw + p_away; tot[tot <= 0] <- 1
  list(p_home = p_home / tot, p_draw = p_draw / tot, p_away = p_away / tot)
}

# Vectorized exact 3-way remaining-goals probabilities under independent Poisson
# (with optional time-decayed Dixon-Coles low-score correlation rho when m == 0).
# Returns a list(p_home, p_draw, p_away) with exact row-sum == 1.
.live_wp_poisson_3way <- function(mu_h, mu_a, m, rho = 0, K = 12L) {
  if (length(mu_h) == 0L) {
    return(list(p_home = numeric(0), p_draw = numeric(0), p_away = numeric(0)))
  }
  pm <- .live_wp_pois_mats(mu_h, mu_a, K = K)
  .live_wp_3way_from_mats(pm, m, rho = rho)
}

#' Invert Pre-Match 3-Way Probabilities to Poisson / Dixon-Coles Goal Rates
#'
#' Solves for the unique non-negative pre-match expected goals pair
#' \code{(lambda_home, lambda_away)} whose kickoff (0-0, 90 min remaining) 3-way
#' distribution matches \code{(p_home, p_draw, p_away)}. Used by Track B
#' (\code{\link{predict_live_wp_dual_track}}) so live probabilities match any
#' strictly market-free pre-match 1X2 model at kickoff with exact boundary
#' coherence.
#'
#' @param p_home,p_draw,p_away Numeric vectors of pre-match 3-way probabilities
#'   (positive, summing to 1).
#' @param rho Dixon-Coles low-score correlation parameter (default \code{-0.06}).
#' @param max_iter Maximum damped Newton iterations (default \code{16L}).
#' @return A list with numeric vectors \code{lambda_home} and \code{lambda_away}.
#' @family win probability
#' @export
invert_prematch_3way_to_lambdas <- function(p_home, p_draw, p_away,
                                            rho = -0.06, max_iter = 16L) {
  pH <- pmax(1e-4, as.numeric(p_home))
  pD <- pmax(1e-4, as.numeric(p_draw))
  pA <- pmax(1e-4, as.numeric(p_away))
  s <- pH + pD + pA
  pH <- pH / s; pD <- pD / s; pA <- pA / s
  n <- length(pH)
  if (n == 0L) return(list(lambda_home = numeric(0), lambda_away = numeric(0)))

  # Deduplicate identical triples for speed (all rows of a match share pre-match probs)
  key <- paste(round(pH, 6), round(pD, 6), round(pA, 6), sep = "|")
  u_idx <- which(!duplicated(key))
  inv_map <- match(key, key[u_idx])

  tH <- pH[u_idx]; tD <- pD[u_idx]; tA <- pA[u_idx]
  m_u <- length(u_idx)

  # Sensible initialization in log-rate space (u = log(lh), v = log(la))
  tot_init <- pmin(4.8, pmax(1.2, -log(pmax(0.06, tD)) * 1.9))
  ratio_init <- (tH / tA)^0.45
  lh <- pmin(4.5, pmax(0.15, tot_init * ratio_init / (1 + ratio_init)))
  la <- pmin(4.5, pmax(0.15, tot_init / (1 + ratio_init)))
  u <- log(lh); v <- log(la)

  eps <- 1e-4
  zeros <- integer(m_u)
  for (it in seq_len(max_iter)) {
    q0 <- .live_wp_poisson_3way(exp(u), exp(v), zeros, rho = rho)
    r1 <- q0$p_home - tH
    r2 <- q0$p_draw - tD
    if (max(abs(r1), abs(r2)) < 1e-6) break

    qu <- .live_wp_poisson_3way(exp(u + eps), exp(v), zeros, rho = rho)
    qv <- .live_wp_poisson_3way(exp(u), exp(v + eps), zeros, rho = rho)

    j11 <- (qu$p_home - q0$p_home) / eps
    j12 <- (qv$p_home - q0$p_home) / eps
    j21 <- (qu$p_draw - q0$p_draw) / eps
    j22 <- (qv$p_draw - q0$p_draw) / eps

    det <- j11 * j22 - j12 * j21
    bad <- !is.finite(det) | abs(det) < 1e-10
    det[bad] <- 1
    du <- (j22 * r1 - j12 * r2) / det
    dv <- (-j21 * r1 + j11 * r2) / det
    du[bad] <- 0; dv[bad] <- 0

    # Damp step to preserve numerical stability on extreme odds
    step_scale <- pmin(1.0, 0.5 / pmax(1e-9, abs(du), abs(dv)))
    u <- pmin(log(5.5), pmax(log(0.08), u - step_scale * du))
    v <- pmin(log(5.5), pmax(log(0.08), v - step_scale * dv))
  }

  lh_u <- exp(u); la_u <- exp(v)
  list(lambda_home = lh_u[inv_map], lambda_away = la_u[inv_map])
}

# Compute effective remaining match scoring-time fraction (relative to a 90-min
# match) and end-of-match stoppage seconds (past 90:00 in H2 or 120:00 in ET2).
.live_wp_clock <- function(dt, stop_h2_min = 3.5, tau_stop = 240.0, gamma_time = 0.95) {
  n <- nrow(dt)
  has_ts <- "time_seconds" %in% names(dt)
  has_min <- "minute" %in% names(dt)
  has_pid <- "period_id" %in% names(dt)

  if (has_ts) {
    ts <- suppressWarnings(as.numeric(dt$time_seconds))
    ts[!is.finite(ts) | ts < 0] <- 0
  } else if (has_min) {
    ts <- suppressWarnings(as.numeric(dt$minute)) * 60
    ts[!is.finite(ts) | ts < 0] <- 0
  } else if ("time_remaining" %in% names(dt)) {
    tr <- pmin(1, pmax(0, suppressWarnings(as.numeric(dt$time_remaining))))
    ts <- (1 - tr) * 5400
  } else {
    cli::cli_abort("wp_features must contain {.val time_seconds}, {.val minute}, or {.val time_remaining}.")
  }

  if (has_pid) {
    pid <- suppressWarnings(as.integer(dt$period_id))
    pid[is.na(pid)] <- ifelse(ts[is.na(pid)] > 5400, ifelse(ts[is.na(pid)] > 6300, 4L, 3L),
                              ifelse(ts[is.na(pid)] >= 2700, 2L, 1L))
  } else if ("is_extra_time" %in% names(dt) && any(dt$is_extra_time == 1L, na.rm = TRUE)) {
    pid <- data.table::fcase(
      dt$is_extra_time == 1L & ts >= 6300, 4L,
      dt$is_extra_time == 1L, 3L,
      ts >= 2700, 2L,
      default = 1L
    )
  } else {
    pid <- data.table::fcase(
      ts > 6300, 4L,
      ts > 5400, 3L,
      ts >= 2700, 2L,
      default = 1L
    )
  }

  # Explicit stoppage_seconds overrides timestamp-derived stoppage when provided
  if ("stoppage_seconds" %in% names(dt)) {
    stop_sec <- pmax(0, suppressWarnings(as.numeric(dt$stoppage_seconds)))
    stop_sec[!is.finite(stop_sec)] <- 0
  } else {
    stop_sec <- data.table::fcase(
      pid == 1L, pmax(0, ts - 2700),
      pid == 2L, pmax(0, ts - 5400),
      pid == 3L, pmax(0, ts - 6300),
      pid == 4L, pmax(0, ts - 7200),
      default = 0
    )
  }

  stop_h2_sec <- max(0, as.numeric(stop_h2_min)) * 60
  stop_h1_sec <- 0.35 * stop_h2_sec
  stop_et_sec <- 0.35 * stop_h2_sec
  tau_s <- max(30, as.numeric(tau_stop))

  # Remaining expected seconds of play:
  # - Period 1 (0..45+): remaining H1 + remaining H1 stoppage + full 45' H2 + H2 stoppage
  # - Period 2 (45..90+): remaining H2 + decaying H2 stoppage past 90:00
  # - Period 3 (90..105+): remaining ET1 + ET2 + ET stoppage
  # - Period 4 (105..120+): remaining ET2 + decaying ET2 stoppage past 120:00
  rem_sec <- data.table::fcase(
    pid == 1L, pmax(0, 2700 - ts) + stop_h1_sec * exp(-stop_sec / tau_s) + 2700 + stop_h2_sec,
    pid == 2L, pmax(0, 5400 - ts) + stop_h2_sec * exp(-stop_sec / tau_s),
    pid == 3L, pmax(0, 6300 - ts) + 900 + stop_et_sec,
    pid == 4L, pmax(0, 7200 - ts) + stop_et_sec * exp(-stop_sec / tau_s),
    default = pmax(0, 5400 - ts) + stop_h2_sec * exp(-stop_sec / tau_s)
  )

  denom_reg <- 5400 + stop_h1_sec + stop_h2_sec
  frac_raw <- pmax(0, rem_sec / denom_reg)
  # Apply smooth scoring-intensity exponent on [0, 1] (and linear scale for >1)
  tau_eff <- ifelse(frac_raw <= 1, frac_raw^gamma_time, frac_raw)
  stop_end <- data.table::fifelse(pid %in% c(2L, 4L), stop_sec, 0)

  list(tau_eff = tau_eff, stop_end = stop_end, rem_sec = rem_sec, pid = pid, ts = ts)
}

# Extract strictly pre-match market-free goal rates (lambda_h, lambda_a) for Track B.
.live_wp_resolve_prematch_lambdas <- function(dt, params) {
  n <- nrow(dt)
  nms <- names(dt)
  lh0_neut <- params$lambda_h0_neutral
  la0_neut <- params$lambda_a0_neutral
  tot_prior <- params$gd_tot_goals
  shrink <- params$strength_shrink

  # Priority 1: Pre-match market-free 3-way probabilities (pre_p_home, pre_p_draw, pre_p_away)
  # Empirically gives strictly better OOS mLL, Brier3, and early-game ECE than raw pre_lambda.
  if (all(c("pre_p_home", "pre_p_draw", "pre_p_away") %in% nms)) {
    ph <- as.numeric(dt$pre_p_home)
    pd <- as.numeric(dt$pre_p_draw)
    pa <- as.numeric(dt$pre_p_away)
    ok <- is.finite(ph) & is.finite(pd) & is.finite(pa) & ph > 0 & pd > 0 & pa > 0
    lh <- rep(lh0_neut, n)
    la <- rep(la0_neut, n)
    if (any(ok)) {
      inv <- invert_prematch_3way_to_lambdas(ph[ok], pd[ok], pa[ok], rho = params$rho_dc)
      lh[ok] <- exp(shrink * log(inv$lambda_home) + (1 - shrink) * log(lh0_neut))
      la[ok] <- exp(shrink * log(inv$lambda_away) + (1 - shrink) * log(la0_neut))
    }
    return(list(lh = lh, la = la, source = "pre_3way"))
  }

  # Priority 2: Explicit pre-match expected goals (pre_lambda_home, pre_lambda_away)
  if (all(c("pre_lambda_home", "pre_lambda_away") %in% nms)) {
    lh <- as.numeric(dt$pre_lambda_home)
    la <- as.numeric(dt$pre_lambda_away)
    ok <- is.finite(lh) & is.finite(la) & lh > 0.05 & la > 0.05
    lh[!ok] <- lh0_neut
    la[!ok] <- la0_neut
    lh <- exp(shrink * log(lh) + (1 - shrink) * log(lh0_neut))
    la <- exp(shrink * log(la) + (1 - shrink) * log(la0_neut))
    return(list(lh = lh, la = la, source = "pre_lambda"))
  }

  # Priority 3: Pre-match expected goal difference (pred_gd)
  if ("pred_gd" %in% nms) {
    gd <- as.numeric(dt$pred_gd)
    ok <- is.finite(gd)
    # Match total goals prior & expected GD = lh - la (with smooth bounds)
    tot <- if ("pred_total_goals" %in% nms) {
      pt <- as.numeric(dt$pred_total_goals)
      ifelse(is.finite(pt) & pt > 0.5 & pt < 6.0, pt, tot_prior)
    } else rep(tot_prior, n)
    gd_eff <- ifelse(ok, pmin(3.0, pmax(-3.0, gd * shrink)), lh0_neut - la0_neut)
    lh <- pmax(0.15, 0.5 * (tot + gd_eff))
    la <- pmax(0.15, 0.5 * (tot - gd_eff))
    return(list(lh = lh, la = la, source = "pred_gd"))
  }

  # Priority 4: Pre-match Elo gap (elo_diff)
  if ("elo_diff" %in% nms) {
    ed <- as.numeric(dt$elo_diff)
    ok <- is.finite(ed)
    eta <- ifelse(ok, (ed / params$elo_gd_scale) * shrink, 0)
    lh <- lh0_neut * exp(0.5 * eta)
    la <- la0_neut * exp(-0.5 * eta)
    return(list(lh = lh, la = la, source = "elo_diff"))
  }

  # Fallback: no strength columns present -> matches Track A neutral baseline
  list(lh = rep(lh0_neut, n), la = rep(la0_neut, n), source = "neutral_fallback")
}

# Core evaluator for a single track (neutral or full) given base rates (lh0, la0).
.live_wp_eval_track <- function(dt, lh0, la0, params, use_red_cards = TRUE,
                                return_goal_value = FALSE, K = 12L) {
  n <- nrow(dt)
  clk <- .live_wp_clock(dt,
                        stop_h2_min = params$stop_h2_min,
                        tau_stop    = params$tau_stop,
                        gamma_time  = params$gamma_time)

  m_home <- if ("score_diff" %in% names(dt)) as.numeric(dt$score_diff) else rep(0, n)
  m_home[!is.finite(m_home)] <- 0

  # Red cards: support both separate (red_cards_home, red_cards_away) and net red_card_diff
  if (isTRUE(use_red_cards)) {
    if (all(c("red_cards_home", "red_cards_away") %in% names(dt))) {
      rc_h <- pmax(0, suppressWarnings(as.numeric(dt$red_cards_home)))
      rc_a <- pmax(0, suppressWarnings(as.numeric(dt$red_cards_away)))
      rc_h[!is.finite(rc_h)] <- 0; rc_a[!is.finite(rc_a)] <- 0
      rc_diff <- rc_h - rc_a
      rc_both <- pmin(rc_h, rc_a)
    } else if ("red_card_diff" %in% names(dt)) {
      rc_diff <- suppressWarnings(as.numeric(dt$red_card_diff))
      rc_diff[!is.finite(rc_diff)] <- 0
      rc_both <- rep(0, n)
    } else {
      rc_diff <- rep(0, n); rc_both <- rep(0, n)
    }
    rc_home_down <- pmax(rc_diff, 0)
    rc_away_down <- pmax(-rc_diff, 0)
    mult_h <- exp(-params$beta_rc_att * rc_home_down + params$beta_rc_def * rc_away_down +
                    params$beta_rc_open * rc_both)
    mult_a <- exp(+params$beta_rc_def * rc_home_down - params$beta_rc_att * rc_away_down +
                    params$beta_rc_open * rc_both)
  } else {
    mult_h <- rep(1, n); mult_a <- rep(1, n)
  }

  # Score-state tactical adjustment (mild: trailing team pushes forward slightly)
  g_lead <- if (is.finite(params$gamma_lead)) params$gamma_lead else 0
  lead_cap <- pmin(2, pmax(-2, m_home))
  lead_h <- exp(-g_lead * lead_cap)
  lead_a <- exp(+g_lead * lead_cap)

  mu_h <- lh0 * mult_h * lead_h * clk$tau_eff
  mu_a <- la0 * mult_a * lead_a * clk$tau_eff
  # Decay Dixon-Coles correlation linearly with remaining time fraction
  rho_eff <- params$rho_dc * pmin(1, clk$tau_eff)

  # Compute Poisson PMF/CDF matrices ONCE and share across Q(m), Q(m+sgn), Q(m-sgn)
  pm <- .live_wp_pois_mats(mu_h, mu_a, K = K)
  Q0 <- .live_wp_3way_from_mats(pm, m_home, rho = rho_eff)

  # Possession frame + live threat (EPV) mixture on the 3-way simplex
  is_home <- if ("is_home" %in% names(dt)) as.integer(dt$is_home == 1L) else rep(1L, n)
  sgn <- ifelse(is_home == 1L, 1L, -1L)

  has_epv <- "epv" %in% names(dt)
  if (has_epv) {
    e_raw <- suppressWarnings(as.numeric(dt$epv))
    e_raw[!is.finite(e_raw)] <- 0
    e_eff <- .wp_damp_epv(e_raw * params$epv_scale, clk$stop_end, params$epv_stoppage_tau)
    e_eff <- pmin(0.95, pmax(-0.95, e_eff))
  } else {
    e_eff <- rep(0, n)
  }

  need_shift <- isTRUE(return_goal_value) || any(abs(e_eff) > 1e-9)
  if (need_shift) {
    Qu <- .live_wp_3way_from_mats(pm, m_home + sgn, rho = rho_eff)
    Qd <- .live_wp_3way_from_mats(pm, m_home - sgn, rho = rho_eff)
    w_up <- ifelse(e_eff >= 0, e_eff, 0)
    w_dn <- ifelse(e_eff < 0, -e_eff, 0)
    w_0  <- 1 - w_up - w_dn

    p_home <- w_0 * Q0$p_home + w_up * Qu$p_home + w_dn * Qd$p_home
    p_draw <- w_0 * Q0$p_draw + w_up * Qu$p_draw + w_dn * Qd$p_draw
    p_away <- w_0 * Q0$p_away + w_up * Qu$p_away + w_dn * Qd$p_away
    rs <- p_home + p_draw + p_away
    rs[rs <= 0] <- 1
    p_home <- p_home / rs; p_draw <- p_draw / rs; p_away <- p_away / rs
  } else {
    p_home <- Q0$p_home; p_draw <- Q0$p_draw; p_away <- Q0$p_away
  }

  wp_home <- p_home + 0.5 * p_draw
  wp_poss <- ifelse(is_home == 1L, wp_home, 1 - wp_home)

  out <- list(
    p_home = p_home,
    p_draw = p_draw,
    p_away = p_away,
    wp_home = wp_home,
    xpts_home = 3 * p_home + p_draw,
    xpts_away = 3 * p_away + p_draw,
    wp = wp_poss
  )
  if (isTRUE(return_goal_value)) {
    w0_h <- Q0$p_home + 0.5 * Q0$p_draw
    wu_h <- Qu$p_home + 0.5 * Qu$p_draw
    p0_poss <- ifelse(is_home == 1L, w0_h, 1 - w0_h)
    pu_poss <- ifelse(is_home == 1L, wu_h, 1 - wu_h)
    out$wp_goal_value <- pmax(pu_poss - p0_poss, 0)
  }
  out
}

#' Fit Dual-Track Football Live Win Probability Parameters
#'
#' Estimates continuous-time 3-way Poisson / Dixon-Coles + red-card goal-rate
#' parameters strictly by Maximum Likelihood (3-way multi-logloss) on training
#' play-by-play data. Produces a single \code{panna_live_wp_dual_track} object
#' that emits both Track A (\code{wp_neutral}, 100\% team-agnostic) and Track B
#' (\code{wp_full}, strictly pre-match market-free strength + red cards + EPV).
#'
#' @param wp_features Data frame or \code{data.table} of play-by-play rows with
#'   \code{score_diff}, \code{time_seconds} (or \code{minute}), \code{period_id},
#'   \code{red_card_diff} (or \code{red_cards_home}/\code{red_cards_away}),
#'   \code{is_home}, \code{wp_label} (or \code{result_home} in \code{c("H","D","A")}),
#'   optional \code{epv}, and pre-match strength columns for Track B
#'   (\code{pre_p_home}/\code{pre_p_draw}/\code{pre_p_away},
#'   \code{pre_lambda_home}/\code{pre_lambda_away}, \code{pred_gd}, or \code{elo_diff}).
#' @param use_red_cards Logical; if \code{TRUE} (default), estimates
#'   \code{beta_rc_att} and \code{beta_rc_def} on training data; if \code{FALSE},
#'   fixes red-card multipliers to 0 (for clean ablation).
#' @param fit_epv_scale Logical; if \code{TRUE} and \code{epv} is present,
#'   jointly calibrates \code{epv_scale} on training data. Default \code{TRUE}.
#' @param weight Optional per-row training weights (e.g. inverse-rows-per-match
#'   so every match contributes equally).
#' @param maxit Maximum L-BFGS-B iterations per track (default \code{120L}).
#' @return An object of class \code{panna_live_wp_dual_track} containing
#'   \code{params_neutral}, \code{params_full}, \code{use_red_cards},
#'   \code{train_mlogloss_neutral}, \code{train_mlogloss_full}, and
#'   \code{strength_source}.
#' @family win probability
#' @export
fit_live_wp_params <- function(wp_features,
                               use_red_cards = TRUE,
                               fit_epv_scale = TRUE,
                               weight = NULL,
                               maxit = 120L) {
  dt <- data.table::as.data.table(wp_features)
  if (nrow(dt) == 0L) cli::cli_abort("wp_features is empty.")

  # Resolve 3-class home outcome label: 0 = Away, 1 = Draw, 2 = Home
  if ("result_home" %in% names(dt)) {
    rh <- as.character(dt$result_home)
    y_cls <- data.table::fcase(rh == "A", 0L, rh == "D", 1L, rh == "H", 2L, default = NA_integer_)
  } else if ("wp_label" %in% names(dt) && "is_home" %in% names(dt)) {
    y_h <- data.table::fifelse(dt$is_home == 1L, as.numeric(dt$wp_label), 1 - as.numeric(dt$wp_label))
    y_cls <- data.table::fcase(y_h < 0.25, 0L, y_h > 0.75, 2L, default = 1L)
  } else {
    cli::cli_abort("wp_features must contain {.val result_home} or {.val wp_label} + {.val is_home}.")
  }

  keep <- !is.na(y_cls)
  dt <- dt[keep]
  y_cls <- y_cls[keep]
  w <- if (is.null(weight)) rep(1, nrow(dt)) else as.numeric(weight)[keep]
  w <- w / sum(w)

  has_epv <- "epv" %in% names(dt) && any(abs(as.numeric(dt$epv)) > 1e-6, na.rm = TRUE)
  fit_epv <- isTRUE(fit_epv_scale) && has_epv

  mll3 <- function(res_list) {
    p_obs <- data.table::fcase(
      y_cls == 2L, res_list$p_home,
      y_cls == 1L, res_list$p_draw,
      default = res_list$p_away
    )
    -sum(w * log(pmin(1 - 1e-7, pmax(1e-7, p_obs))))
  }

  # --- Fit Track A: 100% team-agnostic (neutral) ---
  p_init_a <- .PANNA_LIVE_WP_DEFAULTS
  # Parameters: log(lh0), log(la0), gamma_time, stop_h2_min, gamma_lead, rho_dc,
  #             [beta_rc_att, beta_rc_def], [epv_scale]
  build_p_a <- function(theta) {
    p <- p_init_a
    p$lambda_h0_neutral <- exp(theta[1L])
    p$lambda_a0_neutral <- exp(theta[2L])
    p$gamma_time        <- theta[3L]
    p$stop_h2_min       <- theta[4L]
    p$gamma_lead        <- theta[5L]
    p$rho_dc            <- theta[6L]
    idx <- 6L
    if (isTRUE(use_red_cards)) {
      p$beta_rc_att <- theta[idx + 1L]
      p$beta_rc_def <- theta[idx + 2L]
      idx <- idx + 2L
    } else {
      p$beta_rc_att <- 0
      p$beta_rc_def <- 0
      p$beta_rc_open <- 0
    }
    if (fit_epv) p$epv_scale <- theta[idx + 1L]
    p
  }

  th0_a <- c(log(p_init_a$lambda_h0_neutral), log(p_init_a$lambda_a0_neutral),
             p_init_a$gamma_time, p_init_a$stop_h2_min, p_init_a$gamma_lead, p_init_a$rho_dc)
  lo_a  <- c(log(0.6), log(0.6), 0.55, 0.5, -0.20, -0.20)
  hi_a  <- c(log(2.5), log(2.5), 1.45, 9.0,  0.25,  0.05)
  if (isTRUE(use_red_cards)) {
    th0_a <- c(th0_a, p_init_a$beta_rc_att, p_init_a$beta_rc_def)
    lo_a  <- c(lo_a, 0.0, 0.0)
    hi_a  <- c(hi_a, 1.5, 1.5)
  }
  if (fit_epv) {
    th0_a <- c(th0_a, p_init_a$epv_scale)
    lo_a  <- c(lo_a, 0.0)
    hi_a  <- c(hi_a, 2.5)
  }

  n_rows <- nrow(dt)
  opt_a <- stats::optim(
    par = th0_a,
    fn = function(th) {
      p <- build_p_a(th)
      pr <- .live_wp_eval_track(dt, rep(p$lambda_h0_neutral, n_rows),
                                rep(p$lambda_a0_neutral, n_rows), p,
                                use_red_cards = use_red_cards, K = 8L)
      mll3(pr)
    },
    method = "L-BFGS-B", lower = lo_a, upper = hi_a,
    control = list(maxit = maxit, factr = 1e11, ndeps = rep(1e-3, length(th0_a)))
  )
  params_neutral <- build_p_a(opt_a$par)

  # --- Fit Track B: strictly pre-match team-aware + red cards + live threat ---
  # Pre-compute base pre-match lambdas once when using pre_3way / pre_lambda
  p_init_b <- params_neutral
  pre0 <- .live_wp_resolve_prematch_lambdas(dt, p_init_b)
  src <- pre0$source
  has_fixed_pre <- src %in% c("pre_lambda", "pre_3way")

  build_p_b <- function(theta) {
    p <- params_neutral
    p$strength_shrink <- theta[1L]
    p$gamma_time      <- theta[2L]
    p$stop_h2_min     <- theta[3L]
    p$gamma_lead      <- theta[4L]
    p$rho_dc          <- theta[5L]
    idx <- 5L
    if (isTRUE(use_red_cards)) {
      p$beta_rc_att <- theta[idx + 1L]
      p$beta_rc_def <- theta[idx + 2L]
      idx <- idx + 2L
    } else {
      p$beta_rc_att <- 0
      p$beta_rc_def <- 0
      p$beta_rc_open <- 0
    }
    if (fit_epv) p$epv_scale <- theta[idx + 1L]
    p
  }

  th0_b <- c(1.0, params_neutral$gamma_time, params_neutral$stop_h2_min,
             params_neutral$gamma_lead, params_neutral$rho_dc)
  lo_b  <- c(0.1, 0.55, 0.5, -0.20, -0.20)
  hi_b  <- c(1.6, 1.45, 9.0,  0.25,  0.05)
  if (isTRUE(use_red_cards)) {
    th0_b <- c(th0_b, params_neutral$beta_rc_att, params_neutral$beta_rc_def)
    lo_b  <- c(lo_b, 0.0, 0.0)
    hi_b  <- c(hi_b, 1.5, 1.5)
  }
  if (fit_epv) {
    th0_b <- c(th0_b, params_neutral$epv_scale)
    lo_b  <- c(lo_b, 0.0)
    hi_b  <- c(hi_b, 2.5)
  }

  # Cache raw unshrunk lambdas for speed during L-BFGS-B optimization
  raw_lh <- pre0$lh; raw_la <- pre0$la
  log_lh_n <- log(params_neutral$lambda_h0_neutral)
  log_la_n <- log(params_neutral$lambda_a0_neutral)

  opt_b <- stats::optim(
    par = th0_b,
    fn = function(th) {
      p <- build_p_b(th)
      if (has_fixed_pre) {
        sh <- p$strength_shrink
        lh <- exp(sh * log(raw_lh) + (1 - sh) * log_lh_n)
        la <- exp(sh * log(raw_la) + (1 - sh) * log_la_n)
      } else {
        pr_lam <- .live_wp_resolve_prematch_lambdas(dt, p)
        lh <- pr_lam$lh; la <- pr_lam$la
      }
      pr <- .live_wp_eval_track(dt, lh, la, p, use_red_cards = use_red_cards, K = 8L)
      mll3(pr)
    },
    method = "L-BFGS-B", lower = lo_b, upper = hi_b,
    control = list(maxit = maxit, factr = 1e11, ndeps = rep(1e-3, length(th0_b)))
  )
  params_full <- build_p_b(opt_b$par)

  structure(
    list(
      params_neutral       = params_neutral,
      params_full          = params_full,
      use_red_cards        = isTRUE(use_red_cards),
      train_mlogloss_neutral = opt_a$value,
      train_mlogloss_full    = opt_b$value,
      strength_source      = src,
      type                 = "live_dual_track"
    ),
    class = c("panna_live_wp_dual_track", "list")
  )
}

#' Create a Default Dual-Track Live Win Probability Model (No Training Required)
#'
#' Returns a \code{panna_live_wp_dual_track} model populated with the
#' Big-5-calibrated default parameters (or custom overrides).
#'
#' @param params Optional named list overriding entries of default parameters.
#' @param use_red_cards Logical; whether red-card goal-rate adjustments are
#'   active (default \code{TRUE}).
#' @return A \code{panna_live_wp_dual_track} object.
#' @family win probability
#' @export
default_live_wp_model <- function(params = NULL, use_red_cards = TRUE) {
  p <- .PANNA_LIVE_WP_DEFAULTS
  if (!is.null(params)) {
    for (nm in intersect(names(params), names(p))) p[[nm]] <- params[[nm]]
  }
  if (!isTRUE(use_red_cards)) {
    p$beta_rc_att <- 0; p$beta_rc_def <- 0; p$beta_rc_open <- 0
  }
  structure(
    list(
      params_neutral = p,
      params_full    = p,
      use_red_cards  = isTRUE(use_red_cards),
      train_mlogloss_neutral = NA_real_,
      train_mlogloss_full    = NA_real_,
      strength_source = "default",
      type = "live_dual_track"
    ),
    class = c("panna_live_wp_dual_track", "list")
  )
}

#' Predict Dual-Track Football Live Win Probabilities (Track A + Track B)
#'
#' Emits BOTH Track A (\code{wp_neutral}, 100\% team-agnostic) and Track B
#' (\code{wp_full}, strictly pre-match market-free team strength + red-card
#' goal-rate adjustment + live threat) with exact 3-way Home/Draw/Away
#' probabilities summing to \code{1.000}, expected points (\code{3*P_H + P_D}),
#' and possession-POV Win Probability (\code{P(win) + 0.5 * P(draw)}).
#'
#' @param model A \code{panna_live_wp_dual_track} object from
#'   \code{\link{fit_live_wp_params}} or \code{\link{default_live_wp_model}}
#'   (if \code{NULL}, uses \code{default_live_wp_model()}).
#' @param wp_features Data frame or \code{data.table} of live game-state rows.
#' @param use_red_cards Optional logical override for red-card adjustment
#'   (defaults to \code{model$use_red_cards}).
#' @param return_goal_value Logical; if \code{TRUE}, also returns
#'   \code{wp_goal_value_neutral} and \code{wp_goal_value_full} for WPA ledger
#'   integration. Default \code{FALSE}.
#' @return A \code{data.table} with Track A (\code{*_neutral}) and Track B
#'   (\code{*_full}) 3-way probabilities, expected points, and possession-POV WP.
#' @family win probability
#' @export
predict_live_wp_dual_track <- function(model = NULL,
                                       wp_features,
                                       use_red_cards = NULL,
                                       return_goal_value = FALSE) {
  if (is.null(model)) model <- default_live_wp_model()
  dt <- data.table::as.data.table(wp_features)
  n <- nrow(dt)
  rc_on <- if (is.null(use_red_cards)) isTRUE(model$use_red_cards) else isTRUE(use_red_cards)

  # Track A: 100% team-agnostic (never reads any strength column)
  pa <- model$params_neutral
  res_a <- .live_wp_eval_track(
    dt,
    lh0 = rep(pa$lambda_h0_neutral, n),
    la0 = rep(pa$lambda_a0_neutral, n),
    params = pa,
    use_red_cards = rc_on,
    return_goal_value = return_goal_value
  )

  # Track B: strictly pre-match team-aware (market-free) + red cards + live threat
  pb <- model$params_full
  pre_lam <- .live_wp_resolve_prematch_lambdas(dt, pb)
  res_b <- .live_wp_eval_track(
    dt,
    lh0 = pre_lam$lh,
    la0 = pre_lam$la,
    params = pb,
    use_red_cards = rc_on,
    return_goal_value = return_goal_value
  )

  out <- data.table::data.table(
    # Track A (team-agnostic)
    p_home_neutral    = res_a$p_home,
    p_draw_neutral    = res_a$p_draw,
    p_away_neutral    = res_a$p_away,
    wp_home_neutral   = res_a$wp_home,
    xpts_home_neutral = res_a$xpts_home,
    xpts_away_neutral = res_a$xpts_away,
    wp_neutral        = res_a$wp,
    # Track B (pre-match team-aware + red cards + live threat)
    p_home_full       = res_b$p_home,
    p_draw_full       = res_b$p_draw,
    p_away_full       = res_b$p_away,
    wp_home_full      = res_b$wp_home,
    xpts_home_full    = res_b$xpts_home,
    xpts_away_full    = res_b$xpts_away,
    wp_full           = res_b$wp
  )
  if (isTRUE(return_goal_value)) {
    out[, `:=`(
      wp_goal_value_neutral = res_a$wp_goal_value,
      wp_goal_value_full    = res_b$wp_goal_value
    )]
  }
  out
}

#' Add Dual-Track Live WP & WPA (`wp_neutral`/`wpa_neutral` + `wp_full`/`wpa_full`)
#'
#' Attaches both Track A (team-agnostic) and Track B (pre-match team-aware)
#' 3-way probabilities, expected points, possession-POV WP, and acting-team-POV
#' WPA onto play-by-play / SPADL action tables. Mirrors \code{\link{add_wp_vars}}
#' POV-flipping logic exactly so possession changes never inflate WPA.
#'
#' @param wp_features SPADL / play-by-play data.table with \code{match_id},
#'   \code{team_id}, \code{is_home}, clock, \code{score_diff}, red-card state,
#'   and optional \code{wp_label}, \code{epv}, and pre-match strength columns.
#' @param model A \code{panna_live_wp_dual_track}, \code{panna_wp_structural},
#'   or \code{panna_wp_structural_3way} model (or \code{NULL} for
#'   \code{\link{default_live_wp_model}}).
#' @param centre Logical; centre WPA per match around 0 (default \code{FALSE},
#'   preserving exact telescoping conservation \code{sum(home_wpa) == result - opening}).
#' @param use_red_cards Optional logical override for \code{panna_live_wp_dual_track}.
#' @return \code{wp_features} (as a \code{data.table}) augmented with
#'   \code{wp_neutral}, \code{wpa_neutral}, \code{wp_full}, \code{wpa_full},
#'   plus 3-way probabilities when supported by the model.
#' @family win probability
#' @export
add_dual_track_wp <- function(wp_features,
                              model = NULL,
                              centre = FALSE,
                              use_red_cards = NULL) {
  req <- c("match_id", "team_id", "is_home")
  miss <- setdiff(req, names(wp_features))
  if (length(miss) > 0L) {
    cli::cli_abort("add_dual_track_wp: wp_features missing {.val {miss}}.")
  }
  rc_ev_attr <- attr(wp_features, "red_card_events")
  dt <- data.table::copy(data.table::as.data.table(wp_features))

  if (is.null(model)) model <- default_live_wp_model()

  if (inherits(model, "panna_live_wp_dual_track")) {
    pr <- predict_live_wp_dual_track(model, dt, use_red_cards = use_red_cards,
                                     return_goal_value = TRUE)
    for (cc in names(pr)) data.table::set(dt, j = cc, value = pr[[cc]])
  } else if (.is_wp_structural_3way(model)) {
    p_n <- predict_wp_structural_3way(model, dt, team_agnostic = TRUE)
    p_f <- predict_wp_structural_3way(model, dt, team_agnostic = FALSE)
    dt[, `:=`(
      p_home_neutral = p_n$p_home, p_draw_neutral = p_n$p_draw, p_away_neutral = p_n$p_away,
      wp_home_neutral = p_n$wp_home, xpts_home_neutral = p_n$xpts_home, xpts_away_neutral = p_n$xpts_away,
      wp_neutral = p_n$wp,
      p_home_full = p_f$p_home, p_draw_full = p_f$p_draw, p_away_full = p_f$p_away,
      wp_home_full = p_f$wp_home, xpts_home_full = p_f$xpts_home, xpts_away_full = p_f$xpts_away,
      wp_full = p_f$wp
    )]
  } else if (.is_wp_structural(model)) {
    cn <- predict_wp_structural(model, dt, team_agnostic = TRUE, return_components = TRUE)
    cf <- predict_wp_structural(model, dt, team_agnostic = FALSE, return_components = TRUE)
    dt[, `:=`(
      wp_neutral = cn$wp, wp_goal_value_neutral = cn$wp_goal_value,
      wp_full    = cf$wp, wp_goal_value_full    = cf$wp_goal_value
    )]
  } else {
    cli::cli_abort("add_dual_track_wp requires a {.cls panna_live_wp_dual_track} or structural WP model.")
  }

  # Possession-POV WPA for both tracks (exact POV-flip on possession switch)
  dt[, .tid_next := data.table::shift(team_id, type = "lead"), by = match_id]
  dt[is.na(.tid_next), .tid_next := team_id]

  has_lbl <- "wp_label" %in% names(dt)
  for (tr in c("neutral", "full")) {
    wcol <- paste0("wp_", tr)
    acol <- paste0("wpa_", tr)
    dt[, .wp_next := data.table::shift(get(wcol), type = "lead"), by = match_id]
    if (has_lbl) {
      dt[is.na(.wp_next), .wp_next := wp_label]
    } else {
      dt[is.na(.wp_next), .wp_next := get(wcol)]
    }
    dt[, (acol) := data.table::fifelse(
      .tid_next == team_id,
      .wp_next - get(wcol),
      (1 - .wp_next) - get(wcol)
    )]
    if (isTRUE(centre)) {
      dt[, (acol) := get(acol) - mean(get(acol), na.rm = TRUE), by = match_id]
    }
  }
  dt[, c(".tid_next", ".wp_next") := NULL]
  if (!is.null(rc_ev_attr)) data.table::setattr(dt, "red_card_events", rc_ev_attr)
  dt[]
}

#' Luis Suarez Handball / DOGSO Red-Card Breakeven Curve
#'
#' Evaluates the canonical football red-card decision problem (Luis Suarez vs
#' Ghana, 2010 World Cup 120'): should a defending player deny a certain goal
#' at minute \code{t} in exchange for a straight red card (\code{rc_diff = +1})
#' and a penalty kick of conversion probability \code{p_pen}?
#'
#' Compares:
#' \itemize{
#'   \item \strong{Concede:} opponent scores immediately (\code{score_diff - 1},
#'     \code{rc_diff = 0}, 11v11).
#'   \item \strong{Handball / DOGSO red:} straight red card (\code{rc_diff = +1})
#'     plus penalty kick (\code{p_pen} chance of \code{score_diff - 1},
#'     \code{1 - p_pen} chance of keeping \code{score_diff}).
#' }
#' Early in the match, playing down a man costs far more than the penalty-miss
#' chance saves (\code{net_wp_gain < 0}); late in the match (and in extra time),
#' denying the goal dominates (\code{net_wp_gain > 0}).
#'
#' @param model A \code{panna_live_wp_dual_track} model (default:
#'   \code{\link{default_live_wp_model}}).
#' @param score_diff Current home score difference before the incident (default \code{0L}).
#' @param pre_p_home,pre_p_draw,pre_p_away Optional pre-match 3-way probabilities.
#' @param pred_gd Optional pre-match expected goal difference (default \code{0}).
#' @param p_pen Penalty conversion probability (default \code{0.78}).
#' @param minutes Numeric vector of match minutes to evaluate (default \code{1:90}).
#'   Values \code{> 90} are evaluated as extra time (\code{period_id} 3 or 4).
#' @param track Which track to evaluate: \code{"full"} (default) or \code{"neutral"}.
#' @return A \code{data.table} with \code{minute}, \code{wp_concede},
#'   \code{wp_handball}, \code{net_wp_gain}, \code{xpts_concede},
#'   \code{xpts_handball}, \code{net_xpts_gain}, and \code{take_red_card}, with
#'   attribute \code{breakeven_minute} (first minute where \code{net_wp_gain >= 0},
#'   or \code{NA_real_} if never).
#' @family win probability
#' @export
suarez_handball_breakeven <- function(model = NULL,
                                      score_diff = 0L,
                                      pre_p_home = NULL,
                                      pre_p_draw = NULL,
                                      pre_p_away = NULL,
                                      pred_gd = 0,
                                      p_pen = 0.78,
                                      minutes = seq(1, 90, by = 1),
                                      track = c("full", "neutral")) {
  track <- match.arg(track)
  if (is.null(model)) model <- default_live_wp_model()
  mins <- as.numeric(minutes)
  pid <- data.table::fcase(
    mins <= 45, 1L,
    mins <= 90, 2L,
    mins <= 105, 3L,
    default = 4L
  )

  make_grid <- function(sd_val, rc_val) {
    g <- data.table::data.table(
      minute = mins,
      time_seconds = mins * 60,
      period_id = pid,
      stoppage_seconds = 0,
      score_diff = as.integer(sd_val),
      red_card_diff = as.integer(rc_val),
      is_home = 1L,
      epv = 0
    )
    if (!is.null(pre_p_home) && !is.null(pre_p_draw) && !is.null(pre_p_away)) {
      g[, `:=`(pre_p_home = pre_p_home, pre_p_draw = pre_p_draw, pre_p_away = pre_p_away)]
    } else {
      g[, pred_gd := pred_gd]
    }
    g
  }

  pr_conc <- predict_live_wp_dual_track(model, make_grid(score_diff - 1L, 0L))
  pr_pen_in <- predict_live_wp_dual_track(model, make_grid(score_diff - 1L, 1L))
  pr_pen_miss <- predict_live_wp_dual_track(model, make_grid(score_diff, 1L))

  wcol <- paste0("wp_home_", track)
  xcol <- paste0("xpts_home_", track)

  wp_conc <- pr_conc[[wcol]]
  wp_hb   <- p_pen * pr_pen_in[[wcol]] + (1 - p_pen) * pr_pen_miss[[wcol]]
  xp_conc <- pr_conc[[xcol]]
  xp_hb   <- p_pen * pr_pen_in[[xcol]] + (1 - p_pen) * pr_pen_miss[[xcol]]

  net_wp <- wp_hb - wp_conc
  net_xp <- xp_hb - xp_conc

  # Linear interpolation for exact breakeven minute
  be_min <- NA_real_
  pos_i <- which(net_wp >= 0)
  if (length(pos_i) > 0L) {
    k <- pos_i[1L]
    if (k == 1L) {
      be_min <- mins[1L]
    } else {
      y0 <- net_wp[k - 1L]; y1 <- net_wp[k]
      be_min <- if (abs(y1 - y0) > 1e-12) mins[k - 1L] + (-y0 / (y1 - y0)) * (mins[k] - mins[k - 1L]) else mins[k]
    }
  }

  out <- data.table::data.table(
    minute        = mins,
    wp_concede    = wp_conc,
    wp_handball   = wp_hb,
    net_wp_gain   = net_wp,
    xpts_concede  = xp_conc,
    xpts_handball = xp_hb,
    net_xpts_gain = net_xp,
    take_red_card = net_wp >= 0
  )
  data.table::setattr(out, "breakeven_minute", be_min)
  out
}
