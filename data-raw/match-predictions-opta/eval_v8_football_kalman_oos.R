# ==============================================================================
# eval_v8_football_kalman_oos.R
# Strict OOS Benchmark: Online Adaptive Kalman State-Space Attack/Defense
# (Goals + xG) on Football 1X2 & O/U 2.5 + Epistemic Uncertainty Diagnostics
#
# Zero Lookahead:
#   1. Strictly-causal Online Adaptive Kalman Filter over all 57,035 played
#      matches in 04_match_dataset.rds (29 competitions, chronological).
#      Tracks each team's attack & defense latent state on Goals, xG, and
#      precision-weighted Fused (xG + Goals) channels with:
#        - Layoff & season-break variance inflation:
#            P_t = P_{t-1} + (q_day * dt + q_match) * mult_adapt
#                  + q_season * new_season + q_promo * new_league
#        - Adaptive surprise-scaled process noise (causal CUSUM + NIS) so
#          newly promoted clubs & mid-season manager changes adapt faster.
#   2. Part (a) 1X2 Match Odds: Strict expanding season-by-season OOS
#      (2021-22..2026-27) comparing Panna v7 vs Panna v8 (+Kalman) against
#      Pinnacle Close/Open, Bet365 Open, and Betfair Exchange Big-5 Closing LTP
#      (both T-60m Confirmed-XI and T-24h Predicted-XI), split by Big-5 vs
#      ENG2/SCO and Promoted/Early-Season vs Established fixtures.
#   3. Part (b) O/U 2.5 Totals: Strict expanding OOS (2022..2027) comparing
#      Totals v7 Hybrid vs Totals v8 (+Kalman) against Pinnacle Close/Open,
#      Bet365 Open/Close, and Betfair Exchange O/U 2.5 Close/Open.
#   4. Part (c) Epistemic Uncertainty (`kal_uncert = sqrt(P_h + P_a)`):
#      Tests whether pre-match epistemic uncertainty predicts OOS 1X2/Totals
#      error magnitude, model-vs-market gap, and betting ROI by quartile
#      (validating Kelly haircuts on high-uncertainty fixtures).
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(arrow)
  library(xgboost)
  library(Matrix)
})

t_all <- proc.time()[[3]]
pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/pannaverse/panna"
devtools::load_all(pkg_root, quiet = TRUE)
cache_dir <- file.path(pkg_root, "data-raw", "cache-predictions-opta")
odds_root <- "C:/dev/local_odds_cache/football-data"
bf_main_path  <- "C:/dev/local_odds_cache/betfair/betfair_soccer_big5_closing.parquet"
bf_deriv_path <- "C:/dev/local_odds_cache/betfair/betfair_soccer_big5_derivs_closing.parquet"

message("=== Panna v8: Online Adaptive Kalman State-Space OOS Benchmark (1X2 + O/U 2.5 + Uncertainty) ===")

# ------------------------------------------------------------------------------
# 1. Load 04_match_dataset.rds & compute Online Adaptive Kalman State-Space ----
# ------------------------------------------------------------------------------
md <- as.data.table(readRDS(file.path(cache_dir, "04_match_dataset.rds")))
md[, match_date := as.Date(match_date)]
played <- md[match_status == "Played" & !is.na(home_goals) & !is.na(away_goals) & !is.na(outcome_label)]
played[, result := fifelse(home_goals > away_goals, "H", fifelse(home_goals < away_goals, "A", "D"))]
setorder(played, match_date, match_id)

message(sprintf("Loaded %d played matches across %d competitions (%s to %s | xG cov %.1f%%)",
                nrow(played), uniqueN(played$league),
                min(played$match_date), max(played$match_date),
                100 * mean(is.finite(played$home_xg) & is.finite(played$away_xg))))

# Dixon-Coles exact 1X2 & O/U 2.5 helper
dc_probs_full <- function(lh, la, rho = -0.10) {
  lh <- pmin(5.0, pmax(0.15, lh))
  la <- pmin(5.0, pmax(0.15, la))
  n <- length(lh)
  pH <- pD <- pA <- pO25 <- numeric(n)
  max_g <- 9L
  g_seq <- 0:max_g
  for (i in seq_len(n)) {
    ph <- stats::dpois(g_seq, lh[i])
    pa <- stats::dpois(g_seq, la[i])
    M <- outer(ph, pa)
    # Exact Dixon-Coles low-score adjustment
    M[1, 1] <- M[1, 1] * max(0, 1 - lh[i] * la[i] * rho)
    M[2, 1] <- M[2, 1] * max(0, 1 + la[i] * rho)
    M[1, 2] <- M[1, 2] * max(0, 1 + lh[i] * rho)
    M[2, 2] <- M[2, 2] * max(0, 1 - rho)
    s <- sum(M)
    if (s > 0) M <- M / s
    pH[i] <- sum(M[row(M) > col(M)])
    pD[i] <- sum(diag(M))
    pA[i] <- sum(M[row(M) < col(M)])
    # Over 2.5: (row_idx - 1) + (col_idx - 1) >= 3  <=>  row + col >= 5
    pO25[i] <- sum(M[(row(M) + col(M)) >= 5L])
  }
  list(pH = pmin(0.98, pmax(0.01, pH)),
       pD = pmin(0.98, pmax(0.01, pD)),
       pA = pmin(0.98, pmax(0.01, pA)),
       o25 = pmin(0.98, pmax(0.02, pO25)))
}

# Strictly-causal Online Adaptive Kalman Filter (calibrated strictly on <= 2021-06-30)
compute_kalman_team_states <- function(dt,
                                       R_g = 0.25, R_xg = 0.09,
                                       q_day = 0.000008, q_match = 0.00008,
                                       q_season = 0.0045, q_promo = 0.015,
                                       p0 = 0.08, szn_decay = 0.06,
                                       kappa_cusum = 2.5, kappa_nis = 0.6,
                                       alpha_cusum = 0.22, alpha_nis = 0.20) {
  n <- nrow(dt)
  tms <- unique(c(dt$home_team, dt$away_team))
  nt <- length(tms)
  hi <- match(dt$home_team, tms)
  ai <- match(dt$away_team, tms)
  lgs <- unique(dt$league)
  li <- match(dt$league, lgs)
  non_dom <- c("UCL", "UEL", "UECL", "WC", "EURO", "COPA", "AFCON", "ACUP",
               "GOLD", "GULF", "NL", "INTL_FR", "WCQ_UEFA", "WCQ_CAF",
               "WCQ_AFC", "WCQ_CONMEBOL", "EUROQ", "AFCONQ", "ACUPQ")
  is_dom <- !(dt$league %in% non_dom)

  days <- as.integer(dt$match_date)
  szn  <- as.integer(dt$season_end_year)
  neut <- as.integer(fifelse(is.na(dt$is_neutral_venue), 0L, as.integer(dt$is_neutral_venue)))

  yg_h <- log1p(as.numeric(dt$home_goals))
  yg_a <- log1p(as.numeric(dt$away_goals))
  yx_h <- ifelse(is.finite(dt$home_xg), log1p(pmax(0, as.numeric(dt$home_xg))), NA_real_)
  yx_a <- ifelse(is.finite(dt$away_xg), log1p(pmax(0, as.numeric(dt$away_xg))), NA_real_)
  has_xg <- is.finite(yx_h) & is.finite(yx_a)

  # Latent states: Fused (main), Goals-only, xG-only
  att_f <- numeric(nt); def_f <- numeric(nt); Pa_f <- rep(p0, nt); Pd_f <- rep(p0, nt)
  att_g <- numeric(nt); def_g <- numeric(nt); Pa_g <- rep(p0, nt); Pd_g <- rep(p0, nt)
  att_x <- numeric(nt); def_x <- numeric(nt); Pa_x <- rep(p0, nt); Pd_x <- rep(p0, nt)

  # Adaptive surprise trackers (strictly past standardized innovations)
  cusum_a <- numeric(nt); cusum_d <- numeric(nt)
  nis_a   <- numeric(nt); nis_d   <- numeric(nt)

  last_day <- rep(NA_integer_, nt)
  last_szn <- rep(NA_integer_, nt)
  last_dom_lg <- rep(NA_integer_, nt)

  mu_g <- 0.78; hfa_g <- 0.14
  mu_x <- 0.78; hfa_x <- 0.13
  mu_f <- 0.78; hfa_f <- 0.13

  # Pre-match output vectors
  o_ha_f <- numeric(n); o_aa_f <- numeric(n)
  o_hd_f <- numeric(n); o_ad_f <- numeric(n)
  o_hP_f <- numeric(n); o_aP_f <- numeric(n)
  o_ha_g <- numeric(n); o_aa_g <- numeric(n)
  o_hd_g <- numeric(n); o_ad_g <- numeric(n)
  o_ha_x <- numeric(n); o_aa_x <- numeric(n)
  o_hd_x <- numeric(n); o_ad_x <- numeric(n)
  o_pyh_f <- numeric(n); o_pya_f <- numeric(n)
  o_pyh_g <- numeric(n); o_pya_g <- numeric(n)
  o_pyh_x <- numeric(n); o_pya_x <- numeric(n)
  o_surp_h <- numeric(n); o_surp_a <- numeric(n)

  for (i in seq_len(n)) {
    h <- hi[i]; a <- ai[i]; l <- li[i]
    di <- days[i]; si <- szn[i]; dom_i <- is_dom[i]
    hf <- 1.0 - neut[i]

    # 1. PREDICT STEP (time/season/promotion + adaptive surprise process noise)
    for (tm in c(h, a)) {
      ld <- last_day[tm]
      if (!is.na(ld)) {
        dt_d <- max(0L, min(180L, di - ld))
        new_szn <- (!is.na(last_szn[tm]) && si != last_szn[tm]) || (dt_d >= 45L)
        new_lg  <- dom_i && !is.na(last_dom_lg[tm]) && (l != last_dom_lg[tm])

        mult_a <- min(6.0, 1.0 + kappa_cusum * (cusum_a[tm]^2) + kappa_nis * nis_a[tm])
        mult_d <- min(6.0, 1.0 + kappa_cusum * (cusum_d[tm]^2) + kappa_nis * nis_d[tm])

        inc_a <- (q_day * dt_d + q_match) * mult_a + (if (new_szn) q_season else 0.0) + (if (new_lg) q_promo else 0.0)
        inc_d <- (q_day * dt_d + q_match) * mult_d + (if (new_szn) q_season else 0.0) + (if (new_lg) q_promo else 0.0)

        if (new_szn) {
          keep <- 1.0 - szn_decay
          att_f[tm] <- att_f[tm] * keep; def_f[tm] <- def_f[tm] * keep
          att_g[tm] <- att_g[tm] * keep; def_g[tm] <- def_g[tm] * keep
          att_x[tm] <- att_x[tm] * keep; def_x[tm] <- def_x[tm] * keep
          cusum_a[tm] <- cusum_a[tm] * 0.5; cusum_d[tm] <- cusum_d[tm] * 0.5
        }
        Pa_f[tm] <- min(0.30, Pa_f[tm] + inc_a); Pd_f[tm] <- min(0.30, Pd_f[tm] + inc_d)
        Pa_g[tm] <- min(0.30, Pa_g[tm] + inc_a); Pd_g[tm] <- min(0.30, Pd_g[tm] + inc_d)
        Pa_x[tm] <- min(0.30, Pa_x[tm] + inc_a); Pd_x[tm] <- min(0.30, Pd_x[tm] + inc_d)
      }
    }

    # 2. EMIT STRICTLY PRE-MATCH FEATURES (ZERO LOOKAHEAD!)
    o_ha_f[i] <- att_f[h]; o_aa_f[i] <- att_f[a]
    o_hd_f[i] <- def_f[h]; o_ad_f[i] <- def_f[a]
    o_hP_f[i] <- Pa_f[h] + Pd_f[h]; o_aP_f[i] <- Pa_f[a] + Pd_f[a]

    o_ha_g[i] <- att_g[h]; o_aa_g[i] <- att_g[a]
    o_hd_g[i] <- def_g[h]; o_ad_g[i] <- def_g[a]
    o_ha_x[i] <- att_x[h]; o_aa_x[i] <- att_x[a]
    o_hd_x[i] <- def_x[h]; o_ad_x[i] <- def_x[a]

    o_pyh_f[i] <- mu_f + hfa_f * hf + att_f[h] - def_f[a]
    o_pya_f[i] <- mu_f              + att_f[a] - def_f[h]
    o_pyh_g[i] <- mu_g + hfa_g * hf + att_g[h] - def_g[a]
    o_pya_g[i] <- mu_g              + att_g[a] - def_g[h]
    o_pyh_x[i] <- mu_x + hfa_x * hf + att_x[h] - def_x[a]
    o_pya_x[i] <- mu_x              + att_x[a] - def_x[h]

    o_surp_h[i] <- abs(cusum_a[h]) + abs(cusum_d[h])
    o_surp_a[i] <- abs(cusum_a[a]) + abs(cusum_d[a])

    # 3. POST-MATCH MEASUREMENT UPDATES
    # 3a. Goals-only channel
    vh_g <- (yg_h[i] - mu_g - hfa_g * hf) - (att_g[h] - def_g[a])
    Sh_g <- Pa_g[h] + Pd_g[a] + R_g
    Kah <- Pa_g[h] / Sh_g; Kda <- Pd_g[a] / Sh_g
    att_g[h] <- att_g[h] + Kah * vh_g; def_g[a] <- def_g[a] - Kda * vh_g
    Pa_g[h]  <- (1.0 - Kah) * Pa_g[h]; Pd_g[a]  <- (1.0 - Kda) * Pd_g[a]

    va_g <- (yg_a[i] - mu_g) - (att_g[a] - def_g[h])
    Sa_g <- Pa_g[a] + Pd_g[h] + R_g
    Kaa <- Pa_g[a] / Sa_g; Kdh <- Pd_g[h] / Sa_g
    att_g[a] <- att_g[a] + Kaa * va_g; def_g[h] <- def_g[h] - Kdh * va_g
    Pa_g[a]  <- (1.0 - Kaa) * Pa_g[a]; Pd_g[h]  <- (1.0 - Kdh) * Pd_g[h]

    # 3b. xG-only channel
    if (has_xg[i]) {
      vh_x <- (yx_h[i] - mu_x - hfa_x * hf) - (att_x[h] - def_x[a])
      Sh_x <- Pa_x[h] + Pd_x[a] + R_xg
      Kah <- Pa_x[h] / Sh_x; Kda <- Pd_x[a] / Sh_x
      att_x[h] <- att_x[h] + Kah * vh_x; def_x[a] <- def_x[a] - Kda * vh_x
      Pa_x[h]  <- (1.0 - Kah) * Pa_x[h]; Pd_x[a]  <- (1.0 - Kda) * Pd_x[a]

      va_x <- (yx_a[i] - mu_x) - (att_x[a] - def_x[h])
      Sa_x <- Pa_x[a] + Pd_x[h] + R_xg
      Kaa <- Pa_x[a] / Sa_x; Kdh <- Pd_x[h] / Sa_x
      att_x[a] <- att_x[a] + Kaa * va_x; def_x[h] <- def_x[h] - Kdh * va_x
      Pa_x[a]  <- (1.0 - Kaa) * Pa_x[a]; Pd_x[h]  <- (1.0 - Kdh) * Pd_x[h]
    }

    # 3c. Fused sensor channel (xG + Goals precision-weighted)
    if (has_xg[i]) {
      yf_h <- 0.72 * yx_h[i] + 0.28 * yg_h[i]
      yf_a <- 0.72 * yx_a[i] + 0.28 * yg_a[i]
      Rf_use <- R_xg * 1.05
    } else {
      yf_h <- yg_h[i]; yf_a <- yg_a[i]
      Rf_use <- R_g
    }
    vh_f <- (yf_h - mu_f - hfa_f * hf) - (att_f[h] - def_f[a])
    Sh_f <- Pa_f[h] + Pd_f[a] + Rf_use
    Kah <- Pa_f[h] / Sh_f; Kda <- Pd_f[a] / Sh_f
    att_f[h] <- att_f[h] + Kah * vh_f; def_f[a] <- def_f[a] - Kda * vh_f
    Pa_f[h]  <- (1.0 - Kah) * Pa_f[h]; Pd_f[a]  <- (1.0 - Kda) * Pd_f[a]

    va_f <- (yf_a - mu_f) - (att_f[a] - def_f[h])
    Sa_f <- Pa_f[a] + Pd_f[h] + Rf_use
    Kaa <- Pa_f[a] / Sa_f; Kdh <- Pd_f[h] / Sa_f
    att_f[a] <- att_f[a] + Kaa * va_f; def_f[h] <- def_f[h] - Kdh * va_f
    Pa_f[a]  <- (1.0 - Kaa) * Pa_f[a]; Pd_f[h]  <- (1.0 - Kdh) * Pd_f[h]

    # Update adaptive surprise trackers
    zh_std <- max(-3.5, min(3.5, vh_f / sqrt(Sh_f)))
    za_std <- max(-3.5, min(3.5, va_f / sqrt(Sa_f)))
    cusum_a[h] <- (1.0 - alpha_cusum) * cusum_a[h] + alpha_cusum * zh_std
    cusum_d[a] <- (1.0 - alpha_cusum) * cusum_d[a] - alpha_cusum * zh_std
    cusum_a[a] <- (1.0 - alpha_cusum) * cusum_a[a] + alpha_cusum * za_std
    cusum_d[h] <- (1.0 - alpha_cusum) * cusum_d[h] - alpha_cusum * za_std
    nis_a[h] <- (1.0 - alpha_nis) * nis_a[h] + alpha_nis * max(0.0, zh_std^2 - 1.0)
    nis_d[a] <- (1.0 - alpha_nis) * nis_d[a] + alpha_nis * max(0.0, zh_std^2 - 1.0)
    nis_a[a] <- (1.0 - alpha_nis) * nis_a[a] + alpha_nis * max(0.0, za_std^2 - 1.0)
    nis_d[h] <- (1.0 - alpha_nis) * nis_d[h] + alpha_nis * max(0.0, za_std^2 - 1.0)

    # Update causal global means
    mu_g <- 0.9992 * mu_g + 0.0008 * yg_a[i]
    if (hf > 0.5) hfa_g <- 0.9992 * hfa_g + 0.0008 * (yg_h[i] - yg_a[i])
    mu_f <- 0.9992 * mu_f + 0.0008 * yf_a
    if (hf > 0.5) hfa_f <- 0.9992 * hfa_f + 0.0008 * (yf_h - yf_a)
    if (has_xg[i]) {
      mu_x <- 0.9992 * mu_x + 0.0008 * yx_a[i]
      if (hf > 0.5) hfa_x <- 0.9992 * hfa_x + 0.0008 * (yx_h[i] - yx_a[i])
    }

    last_day[h] <- di; last_day[a] <- di
    last_szn[h] <- si; last_szn[a] <- si
    if (dom_i) { last_dom_lg[h] <- l; last_dom_lg[a] <- l }
  }

  # Convert log1p predictions to rate scale (with mild empirical Jensen scaling for log1p -> count)
  lam_h_f <- pmax(0.15, expm1(pmax(0.10, o_pyh_f)) * 1.08)
  lam_a_f <- pmax(0.15, expm1(pmax(0.10, o_pya_f)) * 1.08)
  lam_h_x <- pmax(0.15, expm1(pmax(0.10, o_pyh_x)) * 1.06)
  lam_a_x <- pmax(0.15, expm1(pmax(0.10, o_pya_x)) * 1.06)
  lam_h_g <- pmax(0.15, expm1(pmax(0.10, o_pyh_g)) * 1.12)
  lam_a_g <- pmax(0.15, expm1(pmax(0.10, o_pya_g)) * 1.12)
  dc <- dc_probs_full(lam_h_f, lam_a_f, rho = -0.10)

  # All column names strictly follow mirror_match_rows() conventions!
  # - home_* / away_* pairs swap on mirror
  # - *_diff columns negate on mirror
  # - symmetric quantities (kal_tot_xg, kal_uncert, kal_dc_o25, etc.) remain unchanged
  data.table(
    match_id        = dt$match_id,
    home_kal_att    = o_ha_f,
    away_kal_att    = o_aa_f,
    home_kal_def    = o_hd_f,
    away_kal_def    = o_ad_f,
    home_kal_att_g  = o_ha_g,
    away_kal_att_g  = o_aa_g,
    home_kal_def_g  = o_hd_g,
    away_kal_def_g  = o_ad_g,
    home_kal_att_xg = o_ha_x,
    away_kal_att_xg = o_aa_x,
    home_kal_def_xg = o_hd_x,
    away_kal_def_xg = o_ad_x,
    home_kal_P      = o_hP_f,
    away_kal_P      = o_aP_f,
    home_kal_pred_xg = lam_h_x,
    away_kal_pred_xg = lam_a_x,
    home_kal_pred_f  = lam_h_f,
    away_kal_pred_f  = lam_a_f,
    home_kal_dc_p    = dc$pH,
    away_kal_dc_p    = dc$pA,
    kal_dc_pD        = dc$pD,
    kal_att_diff     = o_ha_f - o_aa_f,
    kal_def_diff     = o_hd_f - o_ad_f,
    kal_net_diff     = (o_ha_f + o_hd_f) - (o_aa_f + o_ad_f),
    kal_g_att_diff   = o_ha_g - o_aa_g,
    kal_g_def_diff   = o_hd_g - o_ad_g,
    kal_xg_att_diff  = o_ha_x - o_aa_x,
    kal_xg_def_diff  = o_hd_x - o_ad_x,
    kal_fin_gap_diff = (o_ha_g - o_ha_x) - (o_aa_g - o_aa_x),
    kal_gk_gap_diff  = (o_hd_g - o_hd_x) - (o_ad_g - o_ad_x),
    kal_P_diff       = o_hP_f - o_aP_f,
    kal_tot_xg       = lam_h_x + lam_a_x,
    kal_tot_f        = lam_h_f + lam_a_f,
    kal_tot_g        = lam_h_g + lam_a_g,
    kal_prod_f       = lam_h_f * lam_a_f,
    kal_absd_f       = abs(lam_h_f - lam_a_f),
    kal_dc_o25       = dc$o25,
    kal_uncert       = sqrt(o_hP_f + o_aP_f),
    kal_surp_sum     = o_surp_h + o_surp_a,
    kal_surp_diff    = o_surp_h - o_surp_a
  )
}

t_k <- proc.time()[[3]]
kal_dt <- compute_kalman_team_states(played)
message(sprintf("Computed Online Adaptive Kalman states across %d matches in %.2fs", nrow(kal_dt), proc.time()[[3]] - t_k))

# Also run a fixed-decay (non-adaptive, no season/promo jump) Kalman ablation to verify adaptive lift
kal_fixed <- compute_kalman_team_states(played, q_season = 0.0, q_promo = 0.0, kappa_cusum = 0.0, kappa_nis = 0.0)
oos_k_idx <- which(played$season_end_year >= 2022L & is.finite(played$home_xg) & is.finite(played$away_xg))
promo_k_idx <- intersect(oos_k_idx, which(played$home_promoted == 1 | played$away_promoted == 1 | played$is_early_season == 1))
ll3 <- function(res, h, d, a) {
  p <- fifelse(res == "H", h, fifelse(res == "D", d, a))
  -log(pmax(1e-6, pmin(1 - 1e-6, p)))
}
ll_bin <- function(y, p) {
  p <- pmin(1 - 1e-6, pmax(1e-6, p))
  -(y * log(p) + (1 - y) * log(1 - p))
}
lgt <- function(p) qlogis(pmin(1 - 1e-6, pmax(1e-6, p)))

cat("\n--- Standalone Kalman Ablation (Zero XGBoost, OOS 2021-22..2026-27) ---\n")
cat(sprintf("  All OOS (n=%d):        Fixed-KF DC 1X2 LL=%.5f | Adaptive-KF DC 1X2 LL=%.5f (dLL=%+.5f, p=%.4f)\n",
            length(oos_k_idx),
            mean(ll3(played$result[oos_k_idx], kal_fixed$home_kal_dc_p[oos_k_idx], kal_fixed$kal_dc_pD[oos_k_idx], kal_fixed$away_kal_dc_p[oos_k_idx])),
            mean(ll3(played$result[oos_k_idx], kal_dt$home_kal_dc_p[oos_k_idx], kal_dt$kal_dc_pD[oos_k_idx], kal_dt$away_kal_dc_p[oos_k_idx])),
            mean(ll3(played$result[oos_k_idx], kal_dt$home_kal_dc_p[oos_k_idx], kal_dt$kal_dc_pD[oos_k_idx], kal_dt$away_kal_dc_p[oos_k_idx]) -
                 ll3(played$result[oos_k_idx], kal_fixed$home_kal_dc_p[oos_k_idx], kal_fixed$kal_dc_pD[oos_k_idx], kal_fixed$away_kal_dc_p[oos_k_idx])),
            stats::t.test(ll3(played$result[oos_k_idx], kal_dt$home_kal_dc_p[oos_k_idx], kal_dt$kal_dc_pD[oos_k_idx], kal_dt$away_kal_dc_p[oos_k_idx]) -
                          ll3(played$result[oos_k_idx], kal_fixed$home_kal_dc_p[oos_k_idx], kal_fixed$kal_dc_pD[oos_k_idx], kal_fixed$away_kal_dc_p[oos_k_idx]))$p.value))
cat(sprintf("  Promo/Early (n=%d):    Fixed-KF DC 1X2 LL=%.5f | Adaptive-KF DC 1X2 LL=%.5f (dLL=%+.5f, p=%.4f)\n",
            length(promo_k_idx),
            mean(ll3(played$result[promo_k_idx], kal_fixed$home_kal_dc_p[promo_k_idx], kal_fixed$kal_dc_pD[promo_k_idx], kal_fixed$away_kal_dc_p[promo_k_idx])),
            mean(ll3(played$result[promo_k_idx], kal_dt$home_kal_dc_p[promo_k_idx], kal_dt$kal_dc_pD[promo_k_idx], kal_dt$away_kal_dc_p[promo_k_idx])),
            mean(ll3(played$result[promo_k_idx], kal_dt$home_kal_dc_p[promo_k_idx], kal_dt$kal_dc_pD[promo_k_idx], kal_dt$away_kal_dc_p[promo_k_idx]) -
                 ll3(played$result[promo_k_idx], kal_fixed$home_kal_dc_p[promo_k_idx], kal_fixed$kal_dc_pD[promo_k_idx], kal_fixed$away_kal_dc_p[promo_k_idx])),
            stats::t.test(ll3(played$result[promo_k_idx], kal_dt$home_kal_dc_p[promo_k_idx], kal_dt$kal_dc_pD[promo_k_idx], kal_dt$away_kal_dc_p[promo_k_idx]) -
                          ll3(played$result[promo_k_idx], kal_fixed$home_kal_dc_p[promo_k_idx], kal_fixed$kal_dc_pD[promo_k_idx], kal_fixed$away_kal_dc_p[promo_k_idx]))$p.value))
rm(kal_fixed)

# Attach Kalman features to played
kal_cols <- setdiff(names(kal_dt), "match_id")
played <- merge(played, kal_dt, by = "match_id", all.x = TRUE)
setorder(played, match_date, match_id)

# ------------------------------------------------------------------------------
# 2. Load Euro-10 football-data (Pinnacle Close/Open + Bet365 Open/Close + BFEC)
# ------------------------------------------------------------------------------
LG_MAP <- c(E0 = "ENG", E1 = "ENG2", SP1 = "ESP", D1 = "GER", I1 = "ITA",
            F1 = "FRA", N1 = "NED", P1 = "POR", T1 = "TUR", SC0 = "SCO")
devig_mult <- function(h, d, a) {
  ok <- is.finite(h) & is.finite(d) & is.finite(a) & h > 1 & d > 1 & a > 1
  s <- ifelse(ok, 1 / h + 1 / d + 1 / a, NA_real_)
  list(ifelse(ok, (1 / h) / s, NA_real_),
       ifelse(ok, (1 / d) / s, NA_real_),
       ifelse(ok, (1 / a) / s, NA_real_))
}

csvs <- list.files(odds_root, pattern = "\\.csv$", recursive = TRUE, full.names = TRUE)
fd_all <- rbindlist(lapply(csvs, function(f) {
  d <- tryCatch(fread(f, encoding = "UTF-8", showProgress = FALSE, fill = TRUE), error = function(e) NULL)
  if (is.null(d) || !all(c("Date", "HomeTeam", "AwayTeam", "FTHG", "FTAG", "FTR") %in% names(d))) return(NULL)
  code <- sub("_.*$", "", basename(f))
  if (!(code %in% names(LG_MAP))) return(NULL)
  d[, `:=`(fd_code = code, league = unname(LG_MAP[code]), season_tag = basename(dirname(f)))]
  dt1 <- suppressWarnings(as.Date(d$Date, format = "%d/%m/%Y"))
  bad <- is.na(dt1); if (any(bad)) dt1[bad] <- suppressWarnings(as.Date(d$Date[bad], format = "%d/%m/%y"))
  d[, match_date := dt1]
  want <- intersect(c("league", "fd_code", "season_tag", "match_date", "HomeTeam", "AwayTeam",
                      "FTHG", "FTAG", "FTR",
                      "PSCH", "PSCD", "PSCA", "PSH", "PSD", "PSA", "B365H", "B365D", "B365A",
                      "PC>2.5", "PC<2.5", "P>2.5", "P<2.5",
                      "B365>2.5", "B365<2.5", "B365C>2.5", "B365C<2.5",
                      "BFEC>2.5", "BFEC<2.5"), names(d))
  d[!is.na(FTHG) & !is.na(match_date), ..want]
}), fill = TRUE)

num_cols_fd <- intersect(c("FTHG", "FTAG", "PSCH", "PSCD", "PSCA", "PSH", "PSD", "PSA",
                           "B365H", "B365D", "B365A", "PC>2.5", "PC<2.5", "P>2.5", "P<2.5",
                           "B365>2.5", "B365<2.5", "B365C>2.5", "B365C<2.5", "BFEC>2.5", "BFEC<2.5"), names(fd_all))
for (cc in num_cols_fd) fd_all[, (cc) := suppressWarnings(as.numeric(get(cc)))]

# Exact per-league team crosswalk (100% scoreline + result verified!)
joined_parts <- list()
for (lg in unname(LG_MAP)) {
  od_l <- fd_all[league == lg]
  pl_l <- played[league == lg & match_date >= min(od_l$match_date) - 5L]
  if (nrow(od_l) == 0L || nrow(pl_l) == 0L) next
  cand <- rbindlist(lapply(-1:1, function(sh) {
    merge(od_l[, .(match_date, fd_home = HomeTeam, fd_away = AwayTeam, hg = FTHG, ag = FTAG)],
          pl_l[, .(match_date = match_date + sh, home_team, away_team, hg = home_goals, ag = away_goals)],
          by = c("match_date", "hg", "ag"), allow.cartesian = TRUE)
  }))
  pairs <- rbind(cand[, .(fd = fd_home, opta = home_team)], cand[, .(fd = fd_away, opta = away_team)])
  nm <- pairs[, .N, by = .(fd, opta)][order(fd, -N)][, .SD[1], by = fd]
  nm <- nm[order(opta, -N)][, .SD[1], by = opta]
  od_m <- merge(od_l, nm[, .(HomeTeam = fd, home_team = opta)], by = "HomeTeam", all.x = TRUE)
  od_m <- merge(od_m, nm[, .(AwayTeam = fd, away_team = opta)], by = "AwayTeam", all.x = TRUE)
  od_m <- od_m[!is.na(home_team) & !is.na(away_team)]
  j0 <- merge(pl_l[, .(match_id, pl_date = match_date, league, home_team, away_team, result, home_goals, away_goals)],
              od_m, by = c("league", "home_team", "away_team"), allow.cartesian = TRUE)
  j0[, dgap := abs(as.integer(pl_date - match_date))]
  j0 <- j0[dgap <= 2L & FTR == result & FTHG == home_goals & FTAG == away_goals]
  setorder(j0, dgap)
  joined_parts[[lg]] <- unique(j0, by = "match_id")
}
eval_keys <- rbindlist(joined_parts, fill = TRUE)
eval_keys[, c("psH", "psD", "psA") := devig_mult(PSCH, PSCD, PSCA)]
eval_keys[, c("psoH", "psoD", "psoA") := devig_mult(PSH, PSD, PSA)]
eval_keys[, c("b365H", "b365D", "b365A") := devig_mult(B365H, B365D, B365A)]
setorder(eval_keys, pl_date, match_id)
message(sprintf("Joined %d Euro-10 football-data matches (Pinnacle Close: %d | Pinnacle Open: %d | B365 Open: %d)",
                nrow(eval_keys), sum(!is.na(eval_keys$psH)), sum(!is.na(eval_keys$psoH)), sum(!is.na(eval_keys$b365H))))

# ------------------------------------------------------------------------------
# 3. PART (a): 1X2 MATCH ODDS STRICT OOS (Panna v7 vs Panna v8 +Kalman) ----
# ------------------------------------------------------------------------------
exclude_cols <- c("match_id", "match_date", "match_status", "league", "season",
                  "home_team", "away_team", "home_team_id", "away_team_id",
                  "home_goals", "away_goals", "home_xg", "away_xg",
                  "result", "split", "outcome_label", "competition", "home_npxg", "away_npxg")
all_num <- setdiff(names(played)[vapply(played, is.numeric, logical(1L))], exclude_cols)
v7_cols <- setdiff(all_num, kal_cols)
# Core concise Kalman feature block (high SNR, zero bloat)
kal_1x2_cols <- c("kal_att_diff", "kal_def_diff", "kal_net_diff",
                  "kal_g_att_diff", "kal_g_def_diff", "kal_xg_att_diff", "kal_xg_def_diff",
                  "kal_fin_gap_diff", "kal_gk_gap_diff",
                  "kal_tot_xg", "kal_tot_f", "kal_uncert", "kal_P_diff", "kal_surp_sum", "kal_surp_diff",
                  "home_kal_att", "away_kal_att", "home_kal_def", "away_kal_def",
                  "home_kal_P", "away_kal_P", "home_kal_dc_p", "away_kal_dc_p", "kal_dc_pD")
v8_cols <- c(v7_cols, kal_1x2_cols)

ev_saved <- as.data.table(readRDS(file.path(cache_dir, "eval_v7_euro10_oos.rds")))
eval_df <- merge(
  eval_keys[, .(match_id, season_tag, PSCH, PSCD, PSCA, PSH, PSD, PSA, B365H, B365D, B365A,
                psH, psD, psA, psoH, psoD, psoA, b365H, b365D, b365A)],
  played, by = "match_id"
)
eval_df <- merge(eval_df, ev_saved[, .(match_id, saved_e2_H = e2_H, saved_e2_D = e2_D, saved_e2_A = e2_A)],
                 by = "match_id", all.x = TRUE)
setorder(eval_df, match_date, match_id)
seasons_eval <- sort(unique(eval_df$season_tag))

run_1x2_arm <- function(fcols, label, seeds = c(42L, 101L, 777L)) {
  t0 <- proc.time()[[3]]
  preds_list <- list()
  for (st in seasons_eval) {
    te_s <- eval_df[season_tag == st]
    d_cut <- min(te_s$match_date) - 1L
    tr_s <- played[match_date <= d_cut]

    tr_m <- rbind(as.data.frame(tr_s), mirror_match_rows(as.data.frame(tr_s)))
    X_tr <- as.matrix(tr_m[, fcols, drop = FALSE])
    X_te <- as.matrix(as.data.frame(te_s)[, fcols, drop = FALSE])
    X_te_m <- as.matrix(mirror_match_rows(as.data.frame(te_s))[, fcols, drop = FALSE])
    age_y <- pmax(0, as.numeric(d_cut - tr_m$match_date) / 365.25)
    w_tr <- 0.5^(age_y / 4.0)

    dtr <- xgboost::xgb.DMatrix(X_tr, label = tr_m$outcome_label, weight = w_tr)
    dte1 <- xgboost::xgb.DMatrix(X_te)
    dte2 <- xgboost::xgb.DMatrix(X_te_m)

    pH_acc <- numeric(nrow(te_s)); pD_acc <- numeric(nrow(te_s)); pA_acc <- numeric(nrow(te_s))
    for (sd_i in seeds) {
      m <- xgboost::xgb.train(list(
        objective = "multi:softprob", num_class = 3L, eval_metric = "mlogloss",
        tree_method = "hist", max_depth = 4L, eta = 0.03, subsample = 0.8,
        colsample_bytree = 0.7, min_child_weight = 25, lambda = 4.0, alpha = 0.5,
        nthread = 8L, seed = sd_i
      ), dtr, nrounds = 260L, verbose = 0L)
      p1 <- softprob_matrix(stats::predict(m, dte1), nrow(te_s))
      p2 <- softprob_matrix(stats::predict(m, dte2), nrow(te_s))
      pH_acc <- pH_acc + 0.5 * (p1[, 1] + p2[, 3]) / length(seeds)
      pD_acc <- pD_acc + 0.5 * (p1[, 2] + p2[, 2]) / length(seeds)
      pA_acc <- pA_acc + 0.5 * (p1[, 3] + p2[, 1]) / length(seeds)
    }
    preds_list[[st]] <- data.table(match_id = te_s$match_id, pH = pH_acc, pD = pD_acc, pA = pA_acc)
  }
  out <- rbindlist(preds_list)
  message(sprintf("  [1X2 %s] n_feat=%d, seeds=%d done in %.1fs", label, length(fcols), length(seeds), proc.time()[[3]] - t0))
  out
}

p_v7 <- run_1x2_arm(v7_cols, "v7_Ctrl",   seeds = c(42L, 101L, 777L))
p_v8 <- run_1x2_arm(v8_cols, "v8_Kalman", seeds = c(42L, 101L, 777L))
setnames(p_v7, c("pH", "pD", "pA"), c("v7_H", "v7_D", "v7_A"))
setnames(p_v8, c("pH", "pD", "pA"), c("v8_H", "v8_D", "v8_A"))

ev1 <- merge(eval_df[, .(match_id, match_date, league, season_tag, season_end_year,
                         home_team, away_team, result, home_goals, away_goals,
                         home_promoted, away_promoted, is_early_season,
                         kal_att_diff, kal_def_diff, kal_tot_xg, kal_uncert,
                         home_kal_dc_p, kal_dc_pD, away_kal_dc_p,
                         PSCH, PSCD, PSCA, PSH, PSD, PSA, B365H, B365D, B365A,
                         psH, psD, psA, psoH, psoD, psoA, b365H, b365D, b365A,
                         saved_e2_H, saved_e2_D, saved_e2_A)],
             p_v7, by = "match_id")
ev1 <- merge(ev1, p_v8, by = "match_id")
setorder(ev1, match_date, match_id)

# Geometric probability blend (50/50 v7 + v8) check too
bh <- sqrt(pmax(1e-6, ev1$v7_H) * pmax(1e-6, ev1$v8_H))
bd <- sqrt(pmax(1e-6, ev1$v7_D) * pmax(1e-6, ev1$v8_D))
ba <- sqrt(pmax(1e-6, ev1$v7_A) * pmax(1e-6, ev1$v8_A))
bs <- bh + bd + ba
ev1[, `:=`(bl_H = bh / bs, bl_D = bd / bs, bl_A = ba / bs)]

BIG5 <- c("ENG", "ESP", "GER", "ITA", "FRA")
ev1[, is_big5 := league %in% BIG5]
ev1[, is_eng2_sco := league %in% c("ENG2", "SCO")]
ev1[, is_promo_early := (home_promoted == 1 | away_promoted == 1 | is_early_season == 1)]

report_1x2_slice <- function(dt, title, mkt_prefix = "ps", mkt_label = "Pinnacle Close") {
  pH_m <- dt[[paste0(mkt_prefix, "H")]]
  pD_m <- dt[[paste0(mkt_prefix, "D")]]
  pA_m <- dt[[paste0(mkt_prefix, "A")]]
  g <- dt[is.finite(pH_m) & is.finite(pD_m) & is.finite(pA_m)]
  if (nrow(g) < 30L) return(invisible(NULL))
  l_m  <- ll3(g$result, g[[paste0(mkt_prefix, "H")]], g[[paste0(mkt_prefix, "D")]], g[[paste0(mkt_prefix, "A")]])
  l_v7 <- ll3(g$result, g$v7_H, g$v7_D, g$v7_A)
  l_v8 <- ll3(g$result, g$v8_H, g$v8_D, g$v8_A)
  l_bl <- ll3(g$result, g$bl_H, g$bl_D, g$bl_A)
  d87  <- l_v8 - l_v7
  p87  <- stats::t.test(d87)$p.value
  t87  <- stats::t.test(d87)$statistic
  cat(sprintf("  %-26s (n=%5d) | v7=%.5f | v8_Kal=%.5f (d=%+.5f, t=%+.2f, p=%.4f) | %s=%.5f (v8-Mkt=%+.5f)\n",
              title, nrow(g), mean(l_v7), mean(l_v8), mean(d87), t87, p87, mkt_label, mean(l_m), mean(l_v8 - l_m)))
}

cat("\n================ PART (a1): 1X2 MATCH ODDS OOS vs PINNACLE & BET365 (EURO-10, 2021-22..2026-27) ================\n")
report_1x2_slice(ev1, "ALL Euro-10 (PS Close)",     "ps",   "PS Close")
report_1x2_slice(ev1, "ALL Euro-10 (PS Open)",      "pso",  "PS Open ")
report_1x2_slice(ev1, "ALL Euro-10 (B365 Open)",    "b365", "B365 Opn")
report_1x2_slice(ev1[is_big5 == TRUE],         "Big-5 (PS Close)",          "ps", "PS Close")
report_1x2_slice(ev1[is_eng2_sco == TRUE],     "ENG2 + SCO (PS Close)",     "ps", "PS Close")
report_1x2_slice(ev1[is_big5 == FALSE],        "All Tier-2 (PS Close)",     "ps", "PS Close")
report_1x2_slice(ev1[is_promo_early == TRUE],  "Promoted/Early-Szn (PS C)", "ps", "PS Close")
report_1x2_slice(ev1[is_promo_early == FALSE], "Established Mid-Szn (PS C)","ps", "PS Close")
report_1x2_slice(ev1[home_promoted == 1 | away_promoted == 1], "Promoted Teams Only (PS C)", "ps", "PS Close")

# Saved v7_euro10_oos reference check on overlapping rows
ov_saved <- ev1[is.finite(saved_e2_H) & is.finite(psH)]
cat(sprintf("  [Audit vs saved eval_v7_euro10_oos.rds, n=%d] saved_v7=%.5f | fresh_v7=%.5f | v8_Kal=%.5f (vs saved=%+.5f, p=%.4f)\n",
            nrow(ov_saved),
            mean(ll3(ov_saved$result, ov_saved$saved_e2_H, ov_saved$saved_e2_D, ov_saved$saved_e2_A)),
            mean(ll3(ov_saved$result, ov_saved$v7_H, ov_saved$v7_D, ov_saved$v7_A)),
            mean(ll3(ov_saved$result, ov_saved$v8_H, ov_saved$v8_D, ov_saved$v8_A)),
            mean(ll3(ov_saved$result, ov_saved$v8_H, ov_saved$v8_D, ov_saved$v8_A) -
                 ll3(ov_saved$result, ov_saved$saved_e2_H, ov_saved$saved_e2_D, ov_saved$saved_e2_A)),
            stats::t.test(ll3(ov_saved$result, ov_saved$v8_H, ov_saved$v8_D, ov_saved$v8_A) -
                          ll3(ov_saved$result, ov_saved$saved_e2_H, ov_saved$saved_e2_D, ov_saved$saved_e2_A))$p.value))

# Strictly OOS Pinnacle Close blend weight (train <= 2023-24, eval >= 2024-25)
ps1 <- ev1[is.finite(psH)]
tr_b <- ps1$season_tag <= "2023-24"; te_b <- ps1$season_tag >= "2024-25"
cat("\n--- Strictly OOS Blend with Pinnacle Close (fit w <= 2023-24, test >= 2024-25) ---\n")
for (pair in list(c("v7_Ctrl", "v7"), c("v8_Kalman", "v8"))) {
  lbl <- pair[1]; pre <- pair[2]
  lp_fn <- function(w, idx) {
    h <- pmax(1e-6, ps1[[paste0(pre, "_H")]][idx])^w * pmax(1e-6, ps1$psH[idx])^(1 - w)
    d <- pmax(1e-6, ps1[[paste0(pre, "_D")]][idx])^w * pmax(1e-6, ps1$psD[idx])^(1 - w)
    a <- pmax(1e-6, ps1[[paste0(pre, "_A")]][idx])^w * pmax(1e-6, ps1$psA[idx])^(1 - w)
    s <- h + d + a
    ll3(ps1$result[idx], h / s, d / s, a / s)
  }
  w_opt <- stats::optimize(function(w) mean(lp_fn(w, tr_b)), c(0, 1))$minimum
  lk_te <- ll3(ps1$result[te_b], ps1$psH[te_b], ps1$psD[te_b], ps1$psA[te_b])
  d_bl <- lp_fn(w_opt, te_b) - lk_te
  cat(sprintf("  %-12s | w_opt=%.3f | Test n=%d: Blend vs PS Close = %+.5f (t=%+.2f, p=%.4f)\n",
              lbl, w_opt, sum(te_b), mean(d_bl), stats::t.test(d_bl)$statistic, stats::t.test(d_bl)$p.value))
}

# Pinnacle Closing Edge Ladder (odds <= 8.0)
cat("\n--- Euro-10 Pinnacle Closing 1X2 Edge Ladder (odds <= 8.0) ---\n")
for (edge in c(0.02, 0.03, 0.05)) {
  for (pair in list(c("v7_Ctrl", "v7"), c("v8_Kalman", "v8"))) {
    lbl <- pair[1]; pre <- pair[2]
    pM <- cbind(ps1[[paste0(pre, "_H")]], ps1[[paste0(pre, "_D")]], ps1[[paste0(pre, "_A")]])
    pK <- cbind(ps1$psH, ps1$psD, ps1$psA)
    od <- cbind(ps1$PSCH, ps1$PSCD, ps1$PSCA)
    yy <- cbind(ps1$result == "H", ps1$result == "D", ps1$result == "A")
    bet <- (pM - pK >= edge) & (od <= 8.0) & is.finite(od)
    pnl <- ifelse(bet, ifelse(yy, od - 1.0, -1.0), 0.0)
    nb <- sum(bet)
    cat(sprintf("  edge>=%dpp | %-10s: n=%5d, PnL=%+7.1fu, ROI=%+.2f%%\n",
                as.integer(edge * 100), lbl, nb, sum(pnl), 100 * sum(pnl) / max(nb, 1L)))
  }
}

# ------------------------------------------------------------------------------
# 4. PART (a2): Betfair Exchange Big-5 Closing Benchmark (T-60m & True T-24h)
# ------------------------------------------------------------------------------
bf_raw <- as.data.table(arrow::read_parquet(bf_main_path))
bf_raw <- bf_raw[market_type == "MATCH_ODDS" & !is.na(closing_ltp) & closing_ltp > 1.0]
bf_raw[, bf_date := as.Date(substr(as.character(market_time), 1L, 10L))]
bf_raw <- bf_raw[!is.na(bf_date) & bf_date >= as.Date("2024-07-01") & bf_date <= as.Date("2026-12-31")]

mkt_ok <- bf_raw[, .(
  n_run = .N, n_win = sum(status == "WINNER", na.rm = TRUE),
  n_draw = sum(tolower(trimws(runner_name)) %in% c("the draw", "draw"))
), by = market_id][n_run == 3L & n_win == 1L & n_draw == 1L]
bf3 <- bf_raw[market_id %in% mkt_ok$market_id]
bf3[, is_draw := tolower(trimws(runner_name)) %in% c("the draw", "draw")]
ev_sp <- tstrsplit(as.character(bf3$event_name), " v ", fixed = TRUE)
bf3[, `:=`(ev_home = trimws(ev_sp[[1]]), ev_away = trimws(ev_sp[[2]]))]
bf3 <- bf3[!is.na(ev_home) & !is.na(ev_away)]
bf3[, side := fifelse(is_draw, "D",
                      fifelse(tolower(trimws(runner_name)) == tolower(ev_home), "H",
                              fifelse(tolower(trimws(runner_name)) == tolower(ev_away), "A", NA_character_)))]
side_ok <- bf3[!is.na(side), .(n_s = uniqueN(side)), by = market_id][n_s == 3L]
bf3 <- bf3[market_id %in% side_ok$market_id]
bf_w <- dcast(bf3, market_id + bf_date + country_code + event_name + ev_home + ev_away + overround ~ side,
              value.var = c("closing_ltp", "closing_fair_p", "n_updates"), fun.aggregate = function(x) x[1L])
bf_win <- bf3[status == "WINNER", .(market_id, bf_res = side)]
bf_w <- merge(bf_w, bf_win, by = "market_id")
setnames(bf_w,
         c("closing_ltp_H", "closing_ltp_D", "closing_ltp_A",
           "closing_fair_p_H", "closing_fair_p_D", "closing_fair_p_A"),
         c("bf_odds_H", "bf_odds_D", "bf_odds_A", "bfH", "bfD", "bfA"))
bf_w <- bf_w[is.finite(bfH) & is.finite(bfD) & is.finite(bfA) & overround >= 0.96 & overround <= 1.12]

norm_team <- function(x) {
  s <- tolower(trimws(as.character(x)))
  s <- iconv(s, from = "UTF-8", to = "ASCII//TRANSLIT")
  s[is.na(s)] <- tolower(trimws(as.character(x)[is.na(s)]))
  reps <- c(
    "\\butd\\b" = "united", "\\bsheff\\b" = "sheffield", "\\bnottm\\b" = "nottingham",
    "\\bman\\b" = "manchester", "\\bwolves\\b" = "wolverhampton", "\\bwest brom\\b" = "west bromwich",
    "\\bqpr\\b" = "queens park rangers", "\\bpsg\\b" = "paris saint germain",
    "\\bst\\b" = "saint", "\\batl\\b" = "atletico", "\\bgladbach\\b" = "monchengladbach",
    "\\bfrankfurt\\b" = "eintracht frankfurt", "\\binternazionale\\b" = "inter",
    "\\bhellas verona\\b" = "verona", "\\bac milan\\b" = "milan", "\\binter milan\\b" = "inter",
    "\\bathletic bilbao\\b" = "athletic club", "\\bcelta vigo\\b" = "celta",
    "\\bbetis\\b" = "real betis", "\\brayo vallecano\\b" = "vallecano",
    "\\bspurs\\b" = "tottenham", "\\bforest\\b" = "nottingham forest",
    "\\bpalace\\b" = "crystal palace", "\\bnewcastle\\b" = "newcastle united",
    "\\bwest ham\\b" = "west ham united", "\\bleeds\\b" = "leeds united",
    "\\bmainz 05\\b" = "mainz", "\\bkoln\\b" = "cologne", "\\b1 fc\\b" = "",
    "\\bfc\\b" = "", "\\bcf\\b" = "", "\\bsc\\b" = "", "\\bsv\\b" = "",
    "\\bac\\b" = "", "\\bas\\b" = "", "\\bus\\b" = "", "\\bud\\b" = "",
    "\\bcd\\b" = "", "\\brc\\b" = "", "\\bsd\\b" = "", "\\brcd\\b" = "",
    "\\bscf\\b" = "", "\\btsv\\b" = "", "\\bvfb\\b" = "", "\\bvfl\\b" = "",
    "\\bssc\\b" = "", "\\bogc\\b" = "", "\\baj\\b" = "", "\\bosc\\b" = "",
    "\\balbion\\b" = "", "\\bhotspur\\b" = "", "\\bwanderers\\b" = "",
    "\\brovers\\b" = "", "\\bathletic\\b" = "", "\\btown\\b" = "", "\\bcity\\b" = "",
    "\\bcalcio\\b" = "", "\\bde\\b" = "", "\\bd\\b" = "", "\\b04\\b" = "", "\\b1899\\b" = ""
  )
  s <- gsub("[^a-z0-9 ]", " ", s)
  for (pat in names(reps)) s <- gsub(pat, reps[[pat]], s, perl = TRUE)
  trimws(gsub("\\s+", " ", s))
}
sim_name <- function(a, b) {
  if (!nzchar(a) || !nzchar(b)) return(0.0)
  if (a == b || grepl(a, b, fixed = TRUE) || grepl(b, a, fixed = TRUE)) return(1.0)
  ta <- unique(strsplit(a, " ", fixed = TRUE)[[1]])
  tb <- unique(strsplit(b, " ", fixed = TRUE)[[1]])
  jac <- length(intersect(ta, tb)) / max(1L, length(union(ta, tb)))
  d <- as.numeric(utils::adist(a, b)) / max(nchar(a), nchar(b))
  max(jac, 1.0 - d)
}

LG_CC <- c(ENG = "GB", ENG2 = "GB", SCO = "GB", ESP = "ES", GER = "DE", ITA = "IT", FRA = "FR")
ev1[, country_code := unname(LG_CC[league])]
ev_bf_sub <- ev1[!is.na(country_code) & match_date >= min(bf_w$bf_date) - 2L & match_date <= max(bf_w$bf_date) + 2L]
ev_bf_sub[, `:=`(nh = norm_team(home_team), na = norm_team(away_team))]
bf_w[, `:=`(bh = norm_team(ev_home), ba = norm_team(ev_away))]

cands <- rbindlist(lapply(-1:1, function(sh) {
  b_s <- bf_w[, .(market_id, bf_date, match_date = bf_date + sh, country_code,
                  bh, ba, bf_res, overround, bf_odds_H, bf_odds_D, bf_odds_A, bfH, bfD, bfA)]
  merge(ev_bf_sub[, .(match_id, match_date, country_code, league, season_tag, nh, na, result)],
        b_s, by = c("country_code", "match_date"), allow.cartesian = TRUE)
}))
cands <- cands[result == bf_res]
cands[, `:=`(sh_sim = mapply(sim_name, nh, bh), sa_sim = mapply(sim_name, na, ba))]
cands[, `:=`(min_sim = pmin(sh_sim, sa_sim), mean_sim = 0.5 * (sh_sim + sa_sim), dgap = abs(as.integer(match_date - bf_date)))]
good_bf <- cands[min_sim >= 0.45 & mean_sim >= 0.60]
setorder(good_bf, -mean_sim, dgap)
good_bf <- unique(unique(good_bf, by = "match_id"), by = "market_id")

# True T-24h Predicted-XI (Lag-1 XI) v7 vs v8 (+Kalman) on Betfair window
xi_pat <- "panna|offense|defense|spm|epr|psr|osr|dsr|rated_players|_sk_|^sk_|_gk_|_def_|_mid_|_fwd_"
xi_cols <- grep(xi_pat, v7_cols, value = TRUE)
team_only_v7 <- setdiff(v7_cols, xi_cols)
h_xi <- grep("^home_", xi_cols, value = TRUE)
xi_stems <- sub("^home_", "", h_xi)
xi_stems <- xi_stems[paste0("away_", xi_stems) %in% names(played)]

h_part <- played[, c("match_id", "match_date", "home_team", paste0("home_", xi_stems)), with = FALSE]
setnames(h_part, c("home_team", paste0("home_", xi_stems)), c("team", xi_stems))
h_part[, is_home := 1L]
a_part <- played[, c("match_id", "match_date", "away_team", paste0("away_", xi_stems)), with = FALSE]
setnames(a_part, c("away_team", paste0("away_", xi_stems)), c("team", xi_stems))
a_part[, is_home := 0L]
tl <- rbind(h_part, a_part)
setorder(tl, team, match_date, match_id)
for (st in xi_stems) tl[, (st) := shift(get(st), n = 1L, type = "lag"), by = team]
pred_h <- tl[is_home == 1L, c("match_id", xi_stems), with = FALSE]; setnames(pred_h, xi_stems, paste0("home_", xi_stems))
pred_a <- tl[is_home == 0L, c("match_id", xi_stems), with = FALSE]; setnames(pred_a, xi_stems, paste0("away_", xi_stems))
pred_xi <- merge(pred_h, pred_a, by = "match_id")
for (st in xi_stems) pred_xi[, (paste0(st, "_diff")) := get(paste0("home_", st)) - get(paste0("away_", st))]
pxi_cols <- setdiff(names(pred_xi), c("match_id", team_only_v7, kal_1x2_cols))
pl_t24 <- merge(played[, c("match_id", "match_date", "league", "season", "home_team", "away_team",
                           "outcome_label", team_only_v7, kal_1x2_cols), with = FALSE],
                pred_xi[, c("match_id", pxi_cols), with = FALSE], by = "match_id")
setorder(pl_t24, match_date, match_id)
f_t24_v7 <- unique(intersect(c(team_only_v7, pxi_cols), names(pl_t24)))
f_t24_v8 <- unique(c(f_t24_v7, kal_1x2_cols))

bf_seasons <- sort(unique(good_bf$season_tag))
run_t24 <- function(fcols, seeds = c(42L, 101L)) {
  out_l <- list()
  for (st in bf_seasons) {
    te_ids <- good_bf[season_tag == st, match_id]
    te_s <- pl_t24[match_id %in% te_ids]
    if (nrow(te_s) == 0L) next
    d_cut <- min(te_s$match_date) - 1L
    tr_s <- pl_t24[match_date <= d_cut]
    tr_m <- rbind(as.data.frame(tr_s), mirror_match_rows(as.data.frame(tr_s)))
    X_tr <- as.matrix(tr_m[, fcols, drop = FALSE])
    X_te <- as.matrix(as.data.frame(te_s)[, fcols, drop = FALSE])
    X_te_m <- as.matrix(mirror_match_rows(as.data.frame(te_s))[, fcols, drop = FALSE])
    w_tr <- 0.5^(pmax(0, as.numeric(d_cut - tr_m$match_date) / 365.25) / 4.0)
    dtr <- xgboost::xgb.DMatrix(X_tr, label = tr_m$outcome_label, weight = w_tr)
    pH <- pD <- pA <- numeric(nrow(te_s))
    for (sd_i in seeds) {
      m <- xgboost::xgb.train(list(objective="multi:softprob", num_class=3L, eval_metric="mlogloss",
                                   tree_method="hist", max_depth=4L, eta=0.03, subsample=0.8,
                                   colsample_bytree=0.7, min_child_weight=25, lambda=4.0, alpha=0.5,
                                   nthread=8L, seed=sd_i), dtr, nrounds=260L, verbose=0L)
      p1 <- softprob_matrix(stats::predict(m, xgboost::xgb.DMatrix(X_te)), nrow(te_s))
      p2 <- softprob_matrix(stats::predict(m, xgboost::xgb.DMatrix(X_te_m)), nrow(te_s))
      pH <- pH + 0.5 * (p1[, 1] + p2[, 3]) / length(seeds)
      pD <- pD + 0.5 * (p1[, 2] + p2[, 2]) / length(seeds)
      pA <- pA + 0.5 * (p1[, 3] + p2[, 1]) / length(seeds)
    }
    out_l[[st]] <- data.table(match_id = te_s$match_id, pH = pH, pD = pD, pA = pA)
  }
  rbindlist(out_l)
}

px7 <- run_t24(f_t24_v7); setnames(px7, c("pH", "pD", "pA"), c("px7_H", "px7_D", "px7_A"))
px8 <- run_t24(f_t24_v8); setnames(px8, c("pH", "pD", "pA"), c("px8_H", "px8_D", "px8_A"))

bm <- merge(good_bf[, .(match_id, bf_date, overround, bf_odds_H, bf_odds_D, bf_odds_A, bfH, bfD, bfA)],
            ev1, by = "match_id")
bm <- merge(bm, px7, by = "match_id", all.x = TRUE)
bm <- merge(bm, px8, by = "match_id", all.x = TRUE)
setorder(bm, match_date, match_id)

cat(sprintf("\n================ PART (a2): 1X2 vs BETFAIR EXCHANGE CLOSING LTP (n=%d, %s to %s) ================\n",
            nrow(bm), min(bm$match_date), max(bm$match_date)))
l_bf <- ll3(bm$result, bm$bfH, bm$bfD, bm$bfA)
for (row_cfg in list(
  list(lbl = "T-24h Pred-XI v7 Ctrl",   h = bm$px7_H, d = bm$px7_D, a = bm$px7_A, ref = "px7"),
  list(lbl = "T-24h Pred-XI v8 Kalman", h = bm$px8_H, d = bm$px8_D, a = bm$px8_A, ref = "px8"),
  list(lbl = "T-60m Conf-XI v7 Ctrl",   h = bm$v7_H,  d = bm$v7_D,  a = bm$v7_A,  ref = "v7"),
  list(lbl = "T-60m Conf-XI v8 Kalman", h = bm$v8_H,  d = bm$v8_D,  a = bm$v8_A,  ref = "v8")
)) {
  lm <- ll3(bm$result, row_cfg$h, row_cfg$d, row_cfg$a)
  cat(sprintf("  %-26s | LL=%.5f | vs Betfair=%+.5f (p=%.4f)\n",
              row_cfg$lbl, mean(lm), mean(lm - l_bf), stats::t.test(lm - l_bf)$p.value))
}
cat(sprintf("  %-26s | LL=%.5f | (Reference)\n", "Betfair Exchange Closing", mean(l_bf)))
cat(sprintf("  [Paired v8-v7 on Betfair] T-24h dLL=%+.5f (t=%+.2f, p=%.4f) | T-60m dLL=%+.5f (t=%+.2f, p=%.4f)\n",
            mean(ll3(bm$result, bm$px8_H, bm$px8_D, bm$px8_A) - ll3(bm$result, bm$px7_H, bm$px7_D, bm$px7_A)),
            stats::t.test(ll3(bm$result, bm$px8_H, bm$px8_D, bm$px8_A) - ll3(bm$result, bm$px7_H, bm$px7_D, bm$px7_A))$statistic,
            stats::t.test(ll3(bm$result, bm$px8_H, bm$px8_D, bm$px8_A) - ll3(bm$result, bm$px7_H, bm$px7_D, bm$px7_A))$p.value,
            mean(ll3(bm$result, bm$v8_H, bm$v8_D, bm$v8_A) - ll3(bm$result, bm$v7_H, bm$v7_D, bm$v7_A)),
            stats::t.test(ll3(bm$result, bm$v8_H, bm$v8_D, bm$v8_A) - ll3(bm$result, bm$v7_H, bm$v7_D, bm$v7_A))$statistic,
            stats::t.test(ll3(bm$result, bm$v8_H, bm$v8_D, bm$v8_A) - ll3(bm$result, bm$v7_H, bm$v7_D, bm$v7_A))$p.value))

cat("\n--- Betfair Exchange 1X2 Split: Big-5 vs ENG2/SCO & Promo/Early ---\n")
for (sl_name in c("Big-5", "ENG2+SCO", "Promo/Early", "Established")) {
  sub_b <- if (sl_name == "Big-5") bm[is_big5 == TRUE]
           else if (sl_name == "ENG2+SCO") bm[is_eng2_sco == TRUE]
           else if (sl_name == "Promo/Early") bm[is_promo_early == TRUE]
           else bm[is_promo_early == FALSE]
  if (nrow(sub_b) < 20L) next
  l7 <- ll3(sub_b$result, sub_b$v7_H, sub_b$v7_D, sub_b$v7_A)
  l8 <- ll3(sub_b$result, sub_b$v8_H, sub_b$v8_D, sub_b$v8_A)
  lb <- ll3(sub_b$result, sub_b$bfH, sub_b$bfD, sub_b$bfA)
  cat(sprintf("  %-14s (n=%4d): T60m v7=%.5f | v8_Kal=%.5f (d=%+.5f, p=%.4f) | BF=%.5f (v8-BF=%+.5f)\n",
              sl_name, nrow(sub_b), mean(l7), mean(l8), mean(l8 - l7), stats::t.test(l8 - l7)$p.value,
              mean(lb), mean(l8 - lb)))
}

cat("\n--- Betfair Exchange 1X2 Edge Ladder (NET 2% comm, odds <= 8.0) ---\n")
for (edge in c(0.02, 0.03, 0.05)) {
  for (pair in list(c("T24h_v7", "px7"), c("T24h_v8K", "px8"), c("T60m_v7", "v7"), c("T60m_v8K", "v8"))) {
    lbl <- pair[1]; pre <- pair[2]
    pM <- cbind(bm[[paste0(pre, "_H")]], bm[[paste0(pre, "_D")]], bm[[paste0(pre, "_A")]])
    pK <- cbind(bm$bfH, bm$bfD, bm$bfA)
    od <- cbind(bm$bf_odds_H, bm$bf_odds_D, bm$bf_odds_A)
    yy <- cbind(bm$result == "H", bm$result == "D", bm$result == "A")
    bet <- (pM - pK >= edge) & (od <= 8.0) & is.finite(od)
    pnl <- ifelse(bet, ifelse(yy, (od - 1.0) * 0.98, -1.0), 0.0)
    nb <- sum(bet)
    cat(sprintf("  edge>=%dpp | %-10s: BF Net n=%4d, PnL=%+6.1fu (%+.2f%%)\n",
                as.integer(edge * 100), lbl, nb, sum(pnl), 100 * sum(pnl) / max(nb, 1L)))
  }
}

# ------------------------------------------------------------------------------
# 5. PART (b): O/U 2.5 TOTALS STRICT OOS (Totals v7 vs Totals v8 +Kalman) ----
# ------------------------------------------------------------------------------
message("\nRunning Part (b): Euro-10 O/U 2.5 Totals v7 vs v8 (+Kalman) strict OOS (2022..2027)...")
EURO10 <- c("ENG", "ENG2", "ESP", "GER", "ITA", "FRA", "NED", "POR", "SCO", "TUR")
de <- copy(played[league %in% EURO10 & season_end_year >= 2019L])
setorder(de, match_date, match_id)
de[, `:=`(
  tot_goals = as.numeric(home_goals) + as.numeric(away_goals),
  over25    = as.integer(as.numeric(home_goals) + as.numeric(away_goals) > 2.5),
  xg_h_u    = fifelse(is.finite(home_xg), as.numeric(home_xg), as.numeric(home_goals)),
  xg_a_u    = fifelse(is.finite(away_xg), as.numeric(away_xg), as.numeric(away_goals)),
  xg_tot    = fifelse(is.finite(home_xg) & is.finite(away_xg), as.numeric(home_xg) + as.numeric(away_xg),
                      as.numeric(home_goals) + as.numeric(away_goals)),
  ht_k      = paste(league, home_team, sep = "__"),
  at_k      = paste(league, away_team, sep = "__")
)]

# Symmetric features (matching eval_v7_totals_ou25.R)
h_cols_v7 <- setdiff(grep("^home_", names(de), value = TRUE), c("home_goals", "home_xg", "home_team_id", grep("^home_kal_", names(de), value = TRUE)))
sym_v7 <- character(0)
for (hc in h_cols_v7) {
  ac <- sub("^home_", "away_", hc)
  if (!(ac %in% names(de)) || !is.numeric(de[[hc]]) || !is.numeric(de[[ac]])) next
  stem <- sub("^home_", "", hc)
  sc <- paste0("sum_", stem); ad <- paste0("absd_", stem)
  de[, (sc) := get(hc) + get(ac)]
  de[, (ad) := abs(get(hc) - get(ac))]
  sym_v7 <- c(sym_v7, sc, ad)
}
for (w in c("5", "10", "20")) {
  gs_h <- paste0("home_goals_scored_last_", w); gc_h <- paste0("home_goals_conceded_last_", w)
  xf_h <- paste0("home_xg_for_last_", w);       xa_h <- paste0("home_xg_against_last_", w)
  gs_a <- paste0("away_goals_scored_last_", w); gc_a <- paste0("away_goals_conceded_last_", w)
  xf_a <- paste0("away_xg_for_last_", w);       xa_a <- paste0("away_xg_against_last_", w)
  if (all(c(gs_h, gc_h, xf_h, xa_h, gs_a, gc_a, xf_a, xa_a) %in% names(de))) {
    de[, (paste0("tot_fin_luck_", w))   := (get(gs_h) + get(gc_h) - get(xf_h) - get(xa_h)) + (get(gs_a) + get(gc_a) - get(xf_a) - get(xa_a))]
    de[, (paste0("tot_xg_matchup_", w)) := 0.5 * (get(xf_h) + get(xa_a)) + 0.5 * (get(xf_a) + get(xa_h))]
    de[, (paste0("tot_xg_prod_", w))    := (0.5 * (get(xf_h) + get(xa_a))) * (0.5 * (get(xf_a) + get(xa_h)))]
    de[, (paste0("tot_xg_absd_", w))    := abs(0.5 * (get(xf_h) + get(xa_a)) - 0.5 * (get(xf_a) + get(xa_h)))]
    sym_v7 <- c(sym_v7, paste0("tot_fin_luck_", w), paste0("tot_xg_matchup_", w), paste0("tot_xg_prod_", w), paste0("tot_xg_absd_", w))
  }
}

# Symmetric Kalman features for O/U 2.5
de[, `:=`(
  kal_att_sum   = home_kal_att + away_kal_att,
  kal_def_sum   = home_kal_def + away_kal_def,
  kal_att_absd  = abs(home_kal_att - away_kal_att),
  kal_def_absd  = abs(home_kal_def - away_kal_def),
  kal_dc_o25_lgt = lgt(kal_dc_o25)
)]
sym_kal <- c("kal_tot_xg", "kal_tot_f", "kal_tot_g", "kal_prod_f", "kal_absd_f",
             "kal_dc_o25", "kal_dc_o25_lgt", "kal_att_sum", "kal_def_sum",
             "kal_att_absd", "kal_def_absd", "kal_uncert", "kal_surp_sum")

# Causal league priors
de[, lg_idx := seq_len(.N), by = league]
de[, lg_prior_o25 := (cumsum(shift(over25, 1L, fill = 0)) + 20 * 0.52) / (lg_idx - 1L + 20)]
de[, lg_prior_tg  := (cumsum(shift(tot_goals, 1L, fill = 0)) + 20 * 2.70) / (lg_idx - 1L + 20)]
de[, lg_idx := NULL]
de[, `:=`(month_num = as.integer(format(match_date, "%m")),
          is_late_szn = as.numeric(as.integer(format(match_date, "%m")) %in% c(4L, 5L)))]

# Two-horizon causal Tempo Ridge (exact v7 totals engine)
solve_ridge_sparse <- function(X, y, w, lam) {
  W <- Diagonal(x = w)
  XtWX <- crossprod(X, W %*% X)
  diag(XtWX) <- diag(XtWX) + lam
  as.numeric(solve(XtWX, crossprod(X, w * y)))
}
dc_o25_fast <- function(lh, la, rho = -0.10) {
  lh <- pmin(5, pmax(0.15, lh)); la <- pmin(5, pmax(0.15, la))
  e <- exp(-(lh + la))
  p00 <- e * pmax(0, 1 - lh * la * rho)
  p10 <- e * lh * pmax(0, 1 + la * rho)
  p01 <- e * la * pmax(0, 1 + lh * rho)
  p11 <- e * lh * la * pmax(0, 1 - rho)
  p_u25 <- p00 + p10 + p01 + p11 + e * (0.5 * lh^2 + 0.5 * la^2)
  pmin(0.98, pmax(0.02, 1.0 - p_u25))
}

cutoffs <- seq(as.Date("2021-07-01"), max(de$match_date), by = "35 days")
r_parts <- vector("list", length(cutoffs))
for (ci in seq_along(cutoffs)) {
  d0 <- cutoffs[ci]
  d1 <- if (ci < length(cutoffs)) cutoffs[ci + 1L] else max(de$match_date) + 1L
  sub <- de[match_date >= d0 & match_date < d1]
  if (nrow(sub) == 0L) next
  hist <- de[match_date < d0 & match_date >= d0 - 900L]
  if (nrow(hist) < 300L) next
  tms <- sort(unique(c(hist$ht_k, hist$at_k))); lgs <- sort(unique(hist$league))
  nt <- length(tms); nl <- length(lgs); n <- nrow(hist)
  hi <- match(hist$ht_k, tms); ai <- match(hist$at_k, tms); li <- match(hist$league, lgs)
  age <- pmax(0, as.numeric(d0 - hist$match_date))
  wf <- 0.5^(age / 110.0); ws <- 0.5^(age / 365.0)
  r_ad <- seq_len(2L * n)
  X_ad <- sparseMatrix(i = c(r_ad, r_ad, r_ad, seq_len(n)),
                       j = c(c(hi, ai), nt + c(ai, hi), 2L * nt + c(li, li), rep(2L * nt + nl + 1L, n)),
                       x = 1.0, dims = c(2L * n, 2L * nt + nl + 1L))
  y_ad <- log1p(c(0.80 * hist$xg_h_u + 0.20 * hist$home_goals, 0.80 * hist$xg_a_u + 0.20 * hist$away_goals))
  bf_ad <- solve_ridge_sparse(X_ad, y_ad, c(wf, wf), lam = 10.0)
  bs_ad <- solve_ridge_sparse(X_ad, y_ad, c(ws, ws), lam = 16.0)
  r_t <- seq_len(n)
  X_t <- sparseMatrix(i = c(r_t, r_t, r_t), j = c(hi, ai, nt + li), x = 1.0, dims = c(n, nt + nl))
  y_t <- log1p(0.80 * hist$xg_tot + 0.20 * hist$tot_goals)
  bf_t <- solve_ridge_sparse(X_t, y_t, wf, lam = 12.0)
  bs_t <- solve_ridge_sparse(X_t, y_t, ws, lam = 18.0)

  m_h <- match(sub$ht_k, tms); m_a <- match(sub$at_k, tms); m_l <- match(sub$league, lgs)
  g0 <- function(v, idx) ifelse(is.na(idx), 0.0, v[idx])
  lg_mu_s <- g0(bs_ad[(2L * nt + 1L):(2L * nt + nl)], m_l); h_adv_s <- bs_ad[2L * nt + nl + 1L]
  lh_s <- expm1(pmax(0.1, lg_mu_s + h_adv_s + g0(bs_ad[1:nt], m_h) + g0(bs_ad[(nt + 1L):(2L * nt)], m_a)))
  la_s <- expm1(pmax(0.1, lg_mu_s           + g0(bs_ad[1:nt], m_a) + g0(bs_ad[(nt + 1L):(2L * nt)], m_h)))
  lg_mu_f <- g0(bf_ad[(2L * nt + 1L):(2L * nt + nl)], m_l); h_adv_f <- bf_ad[2L * nt + nl + 1L]
  lh_f <- expm1(pmax(0.1, lg_mu_f + h_adv_f + g0(bf_ad[1:nt], m_h) + g0(bf_ad[(nt + 1L):(2L * nt)], m_a)))
  la_f <- expm1(pmax(0.1, lg_mu_f           + g0(bf_ad[1:nt], m_a) + g0(bf_ad[(nt + 1L):(2L * nt)], m_h)))

  r_parts[[ci]] <- data.table(
    match_id = sub$match_id,
    r_sum_s = lh_s + la_s, r_prod_s = lh_s * la_s, r_absd_s = abs(lh_s - la_s),
    r_sum_f = lh_f + la_f,
    r_tempo_f = g0(bf_t[1:nt], m_h) + g0(bf_t[1:nt], m_a),
    r_tempo_s = g0(bs_t[1:nt], m_h) + g0(bs_t[1:nt], m_a),
    r_dc_o25_s = dc_o25_fast(lh_s, la_s), r_dc_o25_f = dc_o25_fast(lh_f, la_f)
  )
}
de <- merge(de, rbindlist(r_parts), by = "match_id", all.x = TRUE)
de[, r_dc_lgt := lgt(fifelse(is.finite(r_dc_o25_s), r_dc_o25_s, lg_prior_o25))]

sym_tot_v7 <- unique(intersect(c(
  sym_v7, "r_sum_s", "r_prod_s", "r_absd_s", "r_sum_f", "r_tempo_f", "r_tempo_s",
  "r_dc_o25_s", "r_dc_o25_f", "r_dc_lgt", "lg_prior_o25", "lg_prior_tg", "month_num", "is_late_szn"
), names(de)))
sym_tot_v8 <- unique(c(sym_tot_v7, sym_kal))

excl_tot <- c("match_id", "match_date", "season", "season_end_year", "match_status",
              "home_team", "away_team", "home_team_id", "away_team_id", "league", "ht_k", "at_k",
              "home_goals", "away_goals", "home_xg", "away_xg", "tot_goals", "over25",
              "xg_tot", "xg_h_u", "xg_a_u", "outcome_label", "result", "goal_diff", "split")
dir_num_all <- setdiff(names(de)[vapply(de, is.numeric, logical(1L))], excl_tot)
dir_tot_v7 <- setdiff(dir_num_all, c(kal_cols, sym_kal))
dir_tot_v8 <- unique(c(dir_tot_v7, kal_1x2_cols, sym_kal))

xi_sum_cols <- grep("^sum_.*(epv|xg|att|def|gk|rating|elo|squad|lineup|value)", names(de), value = TRUE, ignore.case = TRUE)
lin_v7 <- unique(intersect(c(
  "r_dc_lgt", "r_sum_s", "r_sum_f", "r_prod_s", "r_absd_s", "r_tempo_f", "r_tempo_s",
  "lg_prior_o25", "lg_prior_tg", "tot_xg_matchup_10", "tot_xg_matchup_20",
  "tot_fin_luck_10", "tot_fin_luck_20", "is_late_szn", xi_sum_cols[1:min(18L, length(xi_sum_cols))]
), names(de)))
lin_v8 <- unique(c(lin_v7, "kal_dc_o25_lgt", "kal_tot_xg", "kal_tot_f", "kal_prod_f", "kal_absd_f", "kal_uncert"))

fit_l2_logit <- function(Xtr_m, y_tr, w_tr, Xte_m, lam = 30.0) {
  for (j in seq_len(ncol(Xtr_m))) {
    mv <- mean(Xtr_m[, j], na.rm = TRUE); sv <- sd(Xtr_m[, j], na.rm = TRUE)
    if (!is.finite(mv)) mv <- 0.0
    if (!is.finite(sv) || sv < 1e-6) sv <- 1.0
    Xtr_m[, j] <- (ifelse(is.finite(Xtr_m[, j]), Xtr_m[, j], mv) - mv) / sv
    Xte_m[, j] <- (ifelse(is.finite(Xte_m[, j]), Xte_m[, j], mv) - mv) / sv
  }
  X1 <- cbind(1.0, Xtr_m); X2 <- cbind(1.0, Xte_m); ws <- sum(w_tr); nr <- nrow(Xtr_m)
  obj <- function(b) {
    p <- plogis(pmin(15, pmax(-15, as.numeric(X1 %*% b))))
    -sum(w_tr * (y_tr * log(pmax(1e-7, p)) + (1 - y_tr) * log(pmax(1e-7, 1 - p)))) / ws + 0.5 * (lam / nr) * sum(b[-1]^2)
  }
  gr <- function(b) {
    p <- plogis(pmin(15, pmax(-15, as.numeric(X1 %*% b))))
    g <- as.numeric(crossprod(X1, w_tr * (p - y_tr))) / ws; g[-1] <- g[-1] + (lam / nr) * b[-1]; g
  }
  opt <- optim(rep(0, ncol(X1)), obj, gr, method = "BFGS")
  plogis(as.numeric(X2 %*% opt$par))
}

run_totals_arm <- function(sym_c, dir_c, lin_c, label) {
  t0 <- proc.time()[[3]]
  oos_l <- list()
  for (yr in 2022:2027) {
    tr <- de[season_end_year < yr]; te <- de[season_end_year == yr]
    if (nrow(te) == 0L || nrow(tr) < 1000L) next
    w_tr <- 0.5^(pmax(0, as.numeric(max(tr$match_date) - tr$match_date) / 365.25) / 3.5)

    # A. Pruned Symmetric Binary XGB (3 seeds)
    dtr_o <- xgb.DMatrix(as.matrix(tr[, ..sym_c]), label = tr$over25, weight = w_tr)
    dte_s <- xgb.DMatrix(as.matrix(te[, ..sym_c]))
    p_bin <- numeric(nrow(te))
    for (sd_i in c(42L, 101L, 777L)) {
      p_bin <- p_bin + predict(xgb.train(list(
        objective = "binary:logistic", tree_method = "hist", max_depth = 3L, eta = 0.025,
        subsample = 0.75, colsample_bytree = 0.60, min_child_weight = 50, lambda = 10.0, alpha = 1.0,
        nthread = 8L, seed = sd_i
      ), dtr_o, nrounds = 240L, verbose = 0L), dte_s) / 3.0
    }

    # B. Opta xG-Smoothed Count-Poisson XGB (2 seeds)
    Xtr_a <- as.matrix(tr[, ..dir_c]); dte_a <- xgb.DMatrix(as.matrix(te[, ..dir_c]))
    y_h_sm <- 0.65 * tr$xg_h_u + 0.35 * as.numeric(tr$home_goals)
    y_a_sm <- 0.65 * tr$xg_a_u + 0.35 * as.numeric(tr$away_goals)
    lh_sm <- numeric(nrow(te)); la_sm <- numeric(nrow(te))
    for (sd_i in c(42L, 101L)) {
      mh <- xgb.train(list(objective="count:poisson", tree_method="hist", max_depth=3L, eta=0.025,
                           subsample=0.75, colsample_bytree=0.50, min_child_weight=50, lambda=10.0, alpha=1.0,
                           nthread=8L, seed=sd_i), xgb.DMatrix(Xtr_a, label=y_h_sm, weight=w_tr), nrounds=260L, verbose=0L)
      ma <- xgb.train(list(objective="count:poisson", tree_method="hist", max_depth=3L, eta=0.025,
                           subsample=0.75, colsample_bytree=0.50, min_child_weight=50, lambda=10.0, alpha=1.0,
                           nthread=8L, seed=sd_i), xgb.DMatrix(Xtr_a, label=y_a_sm, weight=w_tr), nrounds=260L, verbose=0L)
      lh_sm <- lh_sm + predict(mh, dte_a) / 2.0
      la_sm <- la_sm + predict(ma, dte_a) / 2.0
    }
    p_pois <- dc_o25_fast(lh_sm, la_sm, rho = -0.10)

    # C. Linear-Physics L2 Logit Head
    p_lin <- fit_l2_logit(as.matrix(tr[, ..lin_c]), tr$over25, w_tr, as.matrix(te[, ..lin_c]), lam = 30.0)
    p_hyb <- plogis(0.50 * lgt(p_pois) + 0.30 * lgt(p_bin) + 0.20 * lgt(p_lin))

    oos_l[[as.character(yr)]] <- data.table(
      match_id = te$match_id, p_pois = p_pois, p_bin = p_bin, p_lin = p_lin, p_hyb = p_hyb,
      pred_tot = lh_sm + la_sm
    )
  }
  out <- rbindlist(oos_l)
  message(sprintf("  [O/U 2.5 %s] done in %.1fs", label, proc.time()[[3]] - t0))
  out
}

tot7 <- run_totals_arm(sym_tot_v7, dir_tot_v7, lin_v7, "v7_Ctrl")
tot8 <- run_totals_arm(sym_tot_v8, dir_tot_v8, lin_v8, "v8_Kalman")
setnames(tot7, c("p_pois", "p_bin", "p_lin", "p_hyb", "pred_tot"), c("t7_pois", "t7_bin", "t7_lin", "t7_hyb", "t7_tot"))
setnames(tot8, c("p_pois", "p_bin", "p_lin", "p_hyb", "pred_tot"), c("t8_pois", "t8_bin", "t8_lin", "t8_hyb", "t8_tot"))

ou <- merge(de[season_end_year >= 2022L, .(match_id, match_date, league, season_end_year, home_team, away_team,
                                           home_goals, away_goals, tot_goals, over25,
                                           home_promoted, away_promoted, is_early_season,
                                           kal_tot_xg, kal_dc_o25, kal_uncert)],
            tot7, by = "match_id")
ou <- merge(ou, tot8, by = "match_id")
ou <- merge(ou, eval_keys[, .(match_id,
                              ps_c_ov = `PC>2.5`, ps_c_un = `PC<2.5`,
                              ps_o_ov = `P>2.5`,  ps_o_un = `P<2.5`,
                              b365_o_ov = `B365>2.5`, b365_o_un = `B365<2.5`,
                              b365_c_ov = `B365C>2.5`, b365_c_un = `B365C<2.5`,
                              bfe_c_ov = `BFEC>2.5`, bfe_c_un = `BFEC<2.5`)],
            by = "match_id", all.x = TRUE)
ou[, `:=`(is_big5 = league %in% BIG5, is_eng2_sco = league %in% c("ENG2", "SCO"),
          is_promo_early = (home_promoted == 1 | away_promoted == 1 | is_early_season == 1))]

cat(sprintf("\n================ PART (b1): O/U 2.5 EURO-10 STANDALONE & vs MARKETS (n=%d, 2022-2027) ================\n", nrow(ou)))
cat(sprintf("  ALL Euro-10 (n=%d): v7 Hyb=%.5f | v8_Kal Hyb=%.5f (d=%+.5f, t=%+.2f, p=%.4f) | [Pois: %.5f->%.5f | Bin: %.5f->%.5f | Lin: %.5f->%.5f]\n",
            nrow(ou),
            mean(ll_bin(ou$over25, ou$t7_hyb)), mean(ll_bin(ou$over25, ou$t8_hyb)),
            mean(ll_bin(ou$over25, ou$t8_hyb) - ll_bin(ou$over25, ou$t7_hyb)),
            stats::t.test(ll_bin(ou$over25, ou$t8_hyb) - ll_bin(ou$over25, ou$t7_hyb))$statistic,
            stats::t.test(ll_bin(ou$over25, ou$t8_hyb) - ll_bin(ou$over25, ou$t7_hyb))$p.value,
            mean(ll_bin(ou$over25, ou$t7_pois)), mean(ll_bin(ou$over25, ou$t8_pois)),
            mean(ll_bin(ou$over25, ou$t7_bin)),  mean(ll_bin(ou$over25, ou$t8_bin)),
            mean(ll_bin(ou$over25, ou$t7_lin)),  mean(ll_bin(ou$over25, ou$t8_lin))))

bench_ou_ab <- function(dt, label, ov_c, un_c, comm = 0.0) {
  ov <- dt[[ov_c]]; un <- dt[[un_c]]
  g <- dt[is.finite(ov) & is.finite(un) & ov > 1.01 & un > 1.01]
  if (nrow(g) < 50L) return(invisible(NULL))
  y <- g$over25
  pb <- (1 / g[[ov_c]]) / (1 / g[[ov_c]] + 1 / g[[un_c]])
  l7 <- ll_bin(y, g$t7_hyb); l8 <- ll_bin(y, g$t8_hyb); lb <- ll_bin(y, pb)
  roi_fn <- function(pm, thr = 0.03) {
    b1 <- (pm - pb >= thr) & (g[[ov_c]] <= 8); b2 <- ((1 - pm) - (1 - pb) >= thr) & (g[[un_c]] <= 8)
    pnl <- c(ifelse(y[b1] == 1, (1 - comm) * (g[[ov_c]][b1] - 1), -1),
             ifelse(y[b2] == 0, (1 - comm) * (g[[un_c]][b2] - 1), -1))
    list(n = length(pnl), roi = if (length(pnl) > 0) 100 * mean(pnl) else 0)
  }
  r7 <- roi_fn(g$t7_hyb, 0.03); r8 <- roi_fn(g$t8_hyb, 0.03)
  cat(sprintf("  %-26s n=%5d | v7=%.5f | v8K=%.5f (d=%+.5f, p=%.4f) | Mkt=%.5f (v8-Mkt=%+.5f) | >=3pp ROI: v7 %+5.2f%% (%d) -> v8K %+5.2f%% (%d)\n",
              label, nrow(g), mean(l7), mean(l8), mean(l8 - l7), stats::t.test(l8 - l7)$p.value,
              mean(lb), mean(l8 - lb), r7$roi, r7$n, r8$roi, r8$n))
}

bench_ou_ab(ou, "Pinnacle Close (PC>2.5)",   "ps_c_ov",   "ps_c_un",   0.0)
bench_ou_ab(ou, "Pinnacle Open  (P>2.5)",    "ps_o_ov",   "ps_o_un",   0.0)
bench_ou_ab(ou, "Bet365 Open (B365>2.5)",    "b365_o_ov", "b365_o_un", 0.0)
bench_ou_ab(ou, "Bet365 Close (B365C>2.5)",  "b365_c_ov", "b365_c_un", 0.0)
bench_ou_ab(ou, "Betfair Close (BFEC, 2%)",  "bfe_c_ov",  "bfe_c_un",  0.02)
bench_ou_ab(ou[is_big5 == TRUE],        "Big-5 (PS Close)",          "ps_c_ov", "ps_c_un", 0.0)
bench_ou_ab(ou[is_eng2_sco == TRUE],    "ENG2+SCO (PS Close)",       "ps_c_ov", "ps_c_un", 0.0)
bench_ou_ab(ou[is_promo_early == TRUE], "Promo/Early-Szn (PS Close)","ps_c_ov", "ps_c_un", 0.0)

# Betfair Big-5 O/U 2.5 Derivs (Close & Open)
bf_d <- as.data.table(arrow::read_parquet(bf_deriv_path))
sub_b <- bf_d[market_type == "OVER_UNDER_25" & is.finite(closing_fair_p) & closing_ltp > 1.0 & status %in% c("WINNER", "LOSER")]
ok_m <- sub_b[, .(n = .N, nw = sum(status == "WINNER")), by = market_id][n == 2L & nw == 1L, market_id]
sub_b <- sub_b[market_id %in% ok_m]
sub_b[, is_pos := grepl("over", tolower(runner_name))]
sub_b[, bf_date := as.Date(substr(as.character(market_time), 1L, 10L))]
ev_sp2 <- tstrsplit(as.character(sub_b$event_name), " v ", fixed = TRUE)
sub_b[, `:=`(bh = norm_team(ev_sp2[[1]]), ba = norm_team(ev_sp2[[2]]))]
bw <- sub_b[, {
  p_r <- .SD[is_pos == TRUE]; n_r <- .SD[is_pos == FALSE]
  if (nrow(p_r) != 1L || nrow(n_r) != 1L) NULL else list(
    bf_date = bf_date[1], cc = country_code[1], bh = bh[1], ba = ba[1],
    bf_ov = p_r$closing_ltp[1], bf_un = n_r$closing_ltp[1],
    op_ov = p_r$opening_ltp[1], op_un = n_r$opening_ltp[1],
    bf_y  = as.integer(p_r$status[1] == "WINNER")
  )
}, by = market_id]
ou[, `:=`(cc = unname(LG_CC[league]), nh = norm_team(home_team), na = norm_team(away_team))]
cb <- rbindlist(lapply(-1:1, function(sh) merge(ou[!is.na(cc)], copy(bw)[, match_date := bf_date + sh], by = c("cc", "match_date"), allow.cartesian = TRUE)))
cb <- cb[over25 == bf_y]
cb[, sim := 0.5 * (mapply(sim_name, nh, bh) + mapply(sim_name, na, ba))]
jb_ou <- unique(unique(cb[sim >= 0.55][order(-sim)], by = "match_id"), by = "market_id")
cat(sprintf("\n--- PART (b2): Betfair Big-5 O/U 2.5 Exchange Direct (n=%d) ---\n", nrow(jb_ou)))
bench_ou_ab(jb_ou, "BF Big-5 O/U 2.5 CLOSE 2%", "bf_ov", "bf_un", 0.02)
bench_ou_ab(jb_ou, "BF Big-5 O/U 2.5 OPEN  2%", "op_ov", "op_un", 0.02)

# ------------------------------------------------------------------------------
# 6. PART (c): EPISTEMIC UNCERTAINTY (`kal_uncert`) & KELLY HAIRCUT DIAGNOSTICS
# ------------------------------------------------------------------------------
cat("\n================ PART (c): EPISTEMIC UNCERTAINTY (kal_uncert = sqrt(P_h + P_a)) DIAGNOSTICS ================\n")
u_dt <- copy(ev1[is.finite(psH) & is.finite(kal_uncert)])
u_dt[, `:=`(
  ll_v8   = ll3(result, v8_H, v8_D, v8_A),
  ll_ps   = ll3(result, psH, psD, psA),
  brier_v8 = (as.numeric(result == "H") - v8_H)^2 + (as.numeric(result == "D") - v8_D)^2 + (as.numeric(result == "A") - v8_A)^2,
  brier_ps = (as.numeric(result == "H") - psH)^2 + (as.numeric(result == "D") - psD)^2 + (as.numeric(result == "A") - psA)^2,
  mkt_disagree = pmax(abs(v8_H - psH), abs(v8_D - psD), abs(v8_A - psA)),
  u_q = cut(kal_uncert, breaks = quantile(kal_uncert, probs = seq(0, 1, 0.25)), include.lowest = TRUE,
            labels = c("Q1_LowU", "Q2", "Q3", "Q4_HighU"))
)]
u_dt[, `:=`(ll_gap = ll_v8 - ll_ps, brier_gap = brier_v8 - brier_ps)]

# Continuous regressions (strictly OOS!)
fit_ll  <- summary(stats::lm(ll_v8 ~ kal_uncert, data = u_dt))$coefficients
fit_gap <- summary(stats::lm(ll_gap ~ kal_uncert, data = u_dt))$coefficients
fit_dis <- summary(stats::lm(mkt_disagree ~ kal_uncert, data = u_dt))$coefficients
cat(sprintf("  1X2 OOS Regression (n=%d):\n", nrow(u_dt)))
cat(sprintf("    ll_v8        ~ kal_uncert : slope=%+.4f (t=%+.2f, p=%.4g) | cor=%+.4f\n",
            fit_ll[2, 1], fit_ll[2, 3], fit_ll[2, 4], cor(u_dt$kal_uncert, u_dt$ll_v8)))
cat(sprintf("    (v8-PS) gap  ~ kal_uncert : slope=%+.4f (t=%+.2f, p=%.4g) | cor=%+.4f\n",
            fit_gap[2, 1], fit_gap[2, 3], fit_gap[2, 4], cor(u_dt$kal_uncert, u_dt$ll_gap)))
cat(sprintf("    |v8 - PS|    ~ kal_uncert : slope=%+.4f (t=%+.2f, p=%.4g) | cor=%+.4f\n",
            fit_dis[2, 1], fit_dis[2, 3], fit_dis[2, 4], cor(u_dt$kal_uncert, u_dt$mkt_disagree)))

cat("\n  1X2 Quartile Breakdown by kal_uncert (with >=3pp Pinnacle Close ROI & Promo/Early share):\n")
q_tbl <- u_dt[, {
  pM <- cbind(v8_H, v8_D, v8_A); pK <- cbind(psH, psD, psA); od <- cbind(PSCH, PSCD, PSCA)
  yy <- cbind(result == "H", result == "D", result == "A")
  bet <- (pM - pK >= 0.03) & (od <= 8.0) & is.finite(od)
  pnl <- ifelse(bet, ifelse(yy, od - 1.0, -1.0), 0.0)
  nb <- sum(bet)
  list(
    n = .N,
    mean_U = round(mean(kal_uncert), 4),
    promo_early_pct = round(100 * mean(is_promo_early), 1),
    v8_LL = round(mean(ll_v8), 5),
    ps_LL = round(mean(ll_ps), 5),
    gap_v8_ps = round(mean(ll_gap), 5),
    mean_disagree = round(mean(mkt_disagree), 4),
    n_bets_3pp = nb,
    roi_3pp_pct = round(100 * sum(pnl) / max(nb, 1L), 2)
  )
}, by = u_q]
print(q_tbl)

# Also check O/U 2.5 error magnitude vs kal_uncert
ou_u <- ou[is.finite(kal_uncert) & is.finite(ps_c_ov) & is.finite(ps_c_un)]
ou_u[, `:=`(
  ll_t8 = ll_bin(over25, t8_hyb),
  p_ps  = (1 / ps_c_ov) / (1 / ps_c_ov + 1 / ps_c_un),
  abs_err_tot = abs(tot_goals - t8_tot),
  u_q = cut(kal_uncert, breaks = quantile(kal_uncert, probs = seq(0, 1, 0.25)), include.lowest = TRUE,
            labels = c("Q1_LowU", "Q2", "Q3", "Q4_HighU"))
)]
ou_u[, ll_t_gap := ll_t8 - ll_bin(over25, p_ps)]
fit_ou1 <- summary(stats::lm(abs_err_tot ~ kal_uncert, data = ou_u))$coefficients
fit_ou2 <- summary(stats::lm(ll_t_gap ~ kal_uncert, data = ou_u))$coefficients
cat(sprintf("\n  O/U 2.5 OOS Regression (n=%d):\n", nrow(ou_u)))
cat(sprintf("    |tot_goals - pred| ~ kal_uncert : slope=%+.4f (t=%+.2f, p=%.4g)\n", fit_ou1[2, 1], fit_ou1[2, 3], fit_ou1[2, 4]))
cat(sprintf("    (v8_OU - PS_OU) LL ~ kal_uncert : slope=%+.4f (t=%+.2f, p=%.4g)\n", fit_ou2[2, 1], fit_ou2[2, 3], fit_ou2[2, 4]))

message(sprintf("\nCompleted eval_v8_football_kalman_oos.R in %.1fs", proc.time()[[3]] - t_all))
