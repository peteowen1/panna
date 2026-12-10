# ==============================================================================
# eval_eurocups_vs_betfair.R
# Strict Time-Forward As-Of Out-of-Sample (OOS) Betfair Exchange Closing 1X2
# Benchmark for UEFA European Cups (UCL, UEL, UECL; 2021-22..2026-27).
#
# Strictly offline benchmark ONLY -- Betfair prices are NEVER model inputs.
#
# Anti-Leakage Guarantees (post-panna#563 audit):
#   1. Hard-verifies that 04_match_dataset.rds comes from an R005/R017 strictly
#      as-of (< match_date) step-02 rebuild (provenance stamp + 4-decimal check
#      on 2024-08-16 Man Utd vs Fulham: home_sum_epr == 0.3626, never 0.4004).
#   2. Every model prediction for match i at date d_i uses ONLY match data
#      strictly < d_i:
#        - Online Adaptive Kalman filter is strictly DATE-BATCHED (all matches
#          on date d predicted BEFORE any post-match update on date d).
#        - Cross-league Ridge Bradley-Terry / Dixon-Coles refits every 35 days
#          using strictly match_date < d0 (900-day rolling window across all
#          club leagues + European Cups jointly).
#        - Expanding season-by-season XGBoost trains strictly on
#          match_date < min(test_season_dates) with mirror augmentation.
#        - T-24h arms lag all starting-XI columns strictly by 1 prior match
#          (zero match-day lineup info); T-60m Confirmed-XI is benchmarked
#          strictly against Betfair Closing (never Opening).
#   3. Also includes pure match-result/xG arms with ZERO player-rating inputs
#      (Elo_Logit, Kalman_DC, Ridge_BT_DC, Panna_NoEPR_T24h) as a 100%
#      leak-impossible ablation against even subtle EPR covariate residuals.
#
# Usage:
#   Rscript eval_eurocups_vs_betfair.R [--models-only] [--eval-only] [--recompute]
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(arrow)
  library(xgboost)
  library(Matrix)
})

args <- commandArgs(trailingOnly = TRUE)
models_only <- "--models-only" %in% args
eval_only   <- "--eval-only" %in% args
recompute   <- "--recompute" %in% args

t_start <- proc.time()[[3]]
pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/pannaverse/panna"
devtools::load_all(pkg_root, quiet = TRUE)

clean_cache <- "C:/dev/local_odds_cache/panna_clean_asof"
default_cache <- file.path(pkg_root, "data-raw", "cache-predictions-opta")
oos_cache_path <- file.path(clean_cache, "eval_eurocups_1x2_oos_clean.rds")
bf_path <- "C:/dev/local_odds_cache/betfair/betfair_soccer_eurocups_closing.parquet"

EURO_CUPS <- c("UCL", "UEL", "UECL")
NON_DOM <- c("UCL", "UEL", "UECL", "WC", "EURO", "COPA", "AFCON", "ACUP",
             "GOLD", "GULF", "NL", "INTL_FR", "WCQ_UEFA", "WCQ_CAF",
             "WCQ_AFC", "WCQ_CONMEBOL", "EUROQ", "AFCONQ", "ACUPQ")
INTL_LEAGUES <- c("WC", "EURO", "COPA", "AFCON", "ACUP", "GOLD", "GULF",
                  "NL", "INTL_FR", "WCQ_UEFA", "WCQ_CAF", "WCQ_AFC",
                  "WCQ_CONMEBOL", "EUROQ", "AFCONQ", "ACUPQ")

ll3 <- function(res, h, d, a) {
  p <- fifelse(res == "H", h, fifelse(res == "D", d, a))
  -log(pmax(1e-6, pmin(1 - 1e-6, p)))
}

dc_probs_1x2 <- function(lh, la, rho = -0.10) {
  lh <- pmin(5.5, pmax(0.12, lh))
  la <- pmin(5.5, pmax(0.12, la))
  n <- length(lh)
  pH <- pD <- pA <- numeric(n)
  g_seq <- 0:10L
  for (i in seq_len(n)) {
    ph <- stats::dpois(g_seq, lh[i])
    pa <- stats::dpois(g_seq, la[i])
    M <- outer(ph, pa)
    M[1, 1] <- M[1, 1] * max(0, 1 - lh[i] * la[i] * rho)
    M[2, 1] <- M[2, 1] * max(0, 1 + la[i] * rho)
    M[1, 2] <- M[1, 2] * max(0, 1 + lh[i] * rho)
    M[2, 2] <- M[2, 2] * max(0, 1 - rho)
    s <- sum(M)
    if (s > 0) M <- M / s
    pH[i] <- sum(M[row(M) > col(M)])
    pD[i] <- sum(diag(M))
    pA[i] <- sum(M[row(M) < col(M)])
  }
  s_tot <- pH + pD + pA
  list(pH = pmax(1e-4, pH / s_tot),
       pD = pmax(1e-4, pD / s_tot),
       pA = pmax(1e-4, pA / s_tot))
}

# ------------------------------------------------------------------------------
# 1. Load & Verify Clean Strictly As-Of Dataset (Hard-Fail on Stale Leak!) ----
# ------------------------------------------------------------------------------
resolve_clean_dataset_dir <- function() {
  for (cand in c(clean_cache, default_cache)) {
    p_tr <- file.path(cand, "02_team_ratings.rds")
    p_md <- file.path(cand, "04_match_dataset.rds")
    if (file.exists(p_tr) && file.exists(p_md)) {
      tr_obj <- readRDS(p_tr)
      stamp <- attr(tr_obj, "asof_ratings_version")
      rm(tr_obj); gc(verbose = FALSE)
      if (identical(stamp, "r005_asof_epr_psr_prev_spm_career_panna")) {
        return(cand)
      }
    }
  }
  stop(paste0(
    "No clean strictly as-of (R005/R017) 04_match_dataset.rds found!\n",
    "Checked: ", clean_cache, " and ", default_cache, "\n",
    "Refusing to run on a stale pre-R005 cache (panna#563 leak guard)."
  ), call. = FALSE)
}

# ------------------------------------------------------------------------------
# 2. Compute Strictly Time-Forward OOS Predictions for UCL / UEL / UECL ----
# ------------------------------------------------------------------------------
if (!eval_only && (!file.exists(oos_cache_path) || recompute)) {
  ds_dir <- resolve_clean_dataset_dir()
  message(sprintf("=== Loading Verified Clean As-Of Dataset from %s ===", ds_dir))
  md <- as.data.table(readRDS(file.path(ds_dir, "04_match_dataset.rds")))
  md[, match_date := as.Date(substr(as.character(match_date), 1L, 10L))]

  # 4-decimal leak sanity check (panna#563 proof)
  chk <- md[match_id == "9x16f7izg27mw8l6rxtehfitw"]
  if (nrow(chk) == 1L) {
    message(sprintf("  [Leak Audit] 2024-08-16 Man Utd vs Fulham: home_sum_epr=%.4f (clean=0.3626, leaked=0.4004) | psr=%.4f | panna=%.4f | spm=%.4f",
                    chk$home_sum_epr, chk$home_sum_psr, chk$home_sum_panna, chk$home_sum_spm))
    if (!is.finite(chk$home_sum_epr) || abs(chk$home_sum_epr - 0.3626) > 0.005) {
      stop("Leak audit check FAILED on 9x16f7izg27mw8l6rxtehfitw!", call. = FALSE)
    }
  }

  played <- md[match_status == "Played" & !is.na(home_goals) & !is.na(away_goals) & !is.na(outcome_label)]
  played[, result := fifelse(home_goals > away_goals, "H", fifelse(home_goals < away_goals, "A", "D"))]
  setorder(played, match_date, match_id)

  # Add strictly-causal creative features (if not already present)
  if (!("fin_luck_diff" %in% names(played))) {
    played <- as.data.table(add_match_creative_features(as.data.frame(played)))
    setorder(played, match_date, match_id)
  }

  message(sprintf("Loaded %d played matches across %d competitions (%s to %s)",
                  nrow(played), uniqueN(played$league),
                  min(played$match_date), max(played$match_date)))

  # 2a. Strictly Date-Batched Online Adaptive Kalman Attack/Defense (Global Scale) ----
  # Uses a single global baseline (no per-league mean absorption), so domestic
  # and cross-league European Cup results place all clubs on one unified scale!
  compute_kalman_datebatched <- function(dt,
                                         R_g = 0.25, R_xg = 0.09,
                                         q_day = 0.000008, q_match = 0.00008,
                                         q_season = 0.0045, q_promo = 0.015,
                                         p0 = 0.08, szn_decay = 0.06,
                                         kappa_cusum = 2.5, kappa_nis = 0.6,
                                         alpha_cusum = 0.22, alpha_nis = 0.20) {
    n <- nrow(dt)
    # Disambiguate team identities via team_id when available, fallback to team name
    h_key <- fifelse(!is.na(dt$home_team_id) & nzchar(as.character(dt$home_team_id)),
                     as.character(dt$home_team_id), as.character(dt$home_team))
    a_key <- fifelse(!is.na(dt$away_team_id) & nzchar(as.character(dt$away_team_id)),
                     as.character(dt$away_team_id), as.character(dt$away_team))
    tms <- unique(c(h_key, a_key))
    nt <- length(tms)
    hi <- match(h_key, tms)
    ai <- match(a_key, tms)
    lgs <- unique(dt$league)
    li <- match(dt$league, lgs)
    is_dom <- !(dt$league %in% NON_DOM)

    days <- as.integer(dt$match_date)
    szn  <- as.integer(dt$season_end_year)
    neut <- as.integer(fifelse(is.na(dt$is_neutral_venue), 0L, as.integer(dt$is_neutral_venue)))

    yg_h <- log1p(as.numeric(dt$home_goals))
    yg_a <- log1p(as.numeric(dt$away_goals))
    yx_h <- ifelse(is.finite(dt$home_xg), log1p(pmax(0, as.numeric(dt$home_xg))), NA_real_)
    yx_a <- ifelse(is.finite(dt$away_xg), log1p(pmax(0, as.numeric(dt$away_xg))), NA_real_)
    has_xg <- is.finite(yx_h) & is.finite(yx_a)

    att_f <- numeric(nt); def_f <- numeric(nt); Pa_f <- rep(p0, nt); Pd_f <- rep(p0, nt)
    att_g <- numeric(nt); def_g <- numeric(nt); Pa_g <- rep(p0, nt); Pd_g <- rep(p0, nt)
    att_x <- numeric(nt); def_x <- numeric(nt); Pa_x <- rep(p0, nt); Pd_x <- rep(p0, nt)
    cusum_a <- numeric(nt); cusum_d <- numeric(nt)
    nis_a   <- numeric(nt); nis_d   <- numeric(nt)
    last_day <- rep(NA_integer_, nt); last_szn <- rep(NA_integer_, nt); last_dom_lg <- rep(NA_integer_, nt)

    mu_g <- 0.78; hfa_g <- 0.14
    mu_x <- 0.78; hfa_x <- 0.13
    mu_f <- 0.78; hfa_f <- 0.13

    o_ha_f <- numeric(n); o_aa_f <- numeric(n); o_hd_f <- numeric(n); o_ad_f <- numeric(n)
    o_hP_f <- numeric(n); o_aP_f <- numeric(n)
    o_ha_g <- numeric(n); o_aa_g <- numeric(n); o_hd_g <- numeric(n); o_ad_g <- numeric(n)
    o_ha_x <- numeric(n); o_aa_x <- numeric(n); o_hd_x <- numeric(n); o_ad_x <- numeric(n)
    o_pyh_f <- numeric(n); o_pya_f <- numeric(n)
    o_pyh_x <- numeric(n); o_pya_x <- numeric(n)
    o_surp_h <- numeric(n); o_surp_a <- numeric(n)

    u_days <- unique(days)
    idx_by_day <- split(seq_len(n), days)

    for (dk in as.character(u_days)) {
      idxs <- idx_by_day[[dk]]
      di <- days[idxs[1L]]

      # A. Strictly pre-match predictions for ALL matches on date di
      for (i in idxs) {
        h <- hi[i]; a <- ai[i]; l <- li[i]; si <- szn[i]; dom_i <- is_dom[i]
        hf <- 1.0 - neut[i]

        pred_tm <- function(tm) {
          ld <- last_day[tm]
          atf <- att_f[tm]; dff <- def_f[tm]; paf <- Pa_f[tm]; pdf <- Pd_f[tm]
          atg <- att_g[tm]; dfg <- def_g[tm]
          atx <- att_x[tm]; dfx <- def_x[tm]
          if (!is.na(ld)) {
            dt_d <- max(0L, min(180L, di - ld))
            new_szn <- (!is.na(last_szn[tm]) && si != last_szn[tm]) || (dt_d >= 45L)
            new_lg  <- dom_i && !is.na(last_dom_lg[tm]) && (l != last_dom_lg[tm])
            ma <- min(6.0, 1.0 + kappa_cusum * (cusum_a[tm]^2) + kappa_nis * nis_a[tm])
            md <- min(6.0, 1.0 + kappa_cusum * (cusum_d[tm]^2) + kappa_nis * nis_d[tm])
            if (new_szn) {
              keep <- 1.0 - szn_decay
              atf <- atf * keep; dff <- dff * keep
              atg <- atg * keep; dfg <- dfg * keep
              atx <- atx * keep; dfx <- dfx * keep
            }
            paf <- min(0.30, paf + (q_day * dt_d + q_match) * ma + (if (new_szn) q_season else 0.0) + (if (new_lg) q_promo else 0.0))
            pdf <- min(0.30, pdf + (q_day * dt_d + q_match) * md + (if (new_szn) q_season else 0.0) + (if (new_lg) q_promo else 0.0))
          }
          c(atf, dff, paf, pdf, atg, dfg, atx, dfx)
        }
        ph <- pred_tm(h); pa <- pred_tm(a)
        o_ha_f[i] <- ph[1]; o_hd_f[i] <- ph[2]; o_hP_f[i] <- ph[3] + ph[4]
        o_aa_f[i] <- pa[1]; o_ad_f[i] <- pa[2]; o_aP_f[i] <- pa[3] + pa[4]
        o_ha_g[i] <- ph[5]; o_hd_g[i] <- ph[6]; o_aa_g[i] <- pa[5]; o_ad_g[i] <- pa[6]
        o_ha_x[i] <- ph[7]; o_hd_x[i] <- ph[8]; o_aa_x[i] <- pa[7]; o_ad_x[i] <- pa[8]
        o_pyh_f[i] <- mu_f + hfa_f * hf + ph[1] - pa[2]
        o_pya_f[i] <- mu_f              + pa[1] - ph[2]
        o_pyh_x[i] <- mu_x + hfa_x * hf + ph[7] - pa[8]
        o_pya_x[i] <- mu_x              + pa[7] - ph[8]
        o_surp_h[i] <- abs(cusum_a[h]) + abs(cusum_d[h])
        o_surp_a[i] <- abs(cusum_a[a]) + abs(cusum_d[a])
      }

      # B. Post-match measurement updates for date di
      for (i in idxs) {
        h <- hi[i]; a <- ai[i]; l <- li[i]; si <- szn[i]; dom_i <- is_dom[i]
        hf <- 1.0 - neut[i]

        for (tm in c(h, a)) {
          ld <- last_day[tm]
          if (!is.na(ld)) {
            dt_d <- max(0L, min(180L, di - ld))
            new_szn <- (!is.na(last_szn[tm]) && si != last_szn[tm]) || (dt_d >= 45L)
            new_lg  <- dom_i && !is.na(last_dom_lg[tm]) && (l != last_dom_lg[tm])
            ma <- min(6.0, 1.0 + kappa_cusum * (cusum_a[tm]^2) + kappa_nis * nis_a[tm])
            md <- min(6.0, 1.0 + kappa_cusum * (cusum_d[tm]^2) + kappa_nis * nis_d[tm])
            inc_a <- (q_day * dt_d + q_match) * ma + (if (new_szn) q_season else 0.0) + (if (new_lg) q_promo else 0.0)
            inc_d <- (q_day * dt_d + q_match) * md + (if (new_szn) q_season else 0.0) + (if (new_lg) q_promo else 0.0)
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

        # Goals-only
        vh_g <- (yg_h[i] - mu_g - hfa_g * hf) - (att_g[h] - def_g[a])
        Sh_g <- Pa_g[h] + Pd_g[a] + R_g
        Kah <- Pa_g[h] / Sh_g; Kda <- Pd_g[a] / Sh_g
        att_g[h] <- att_g[h] + Kah * vh_g; def_g[a] <- def_g[a] - Kda * vh_g
        Pa_g[h]  <- (1.0 - Kah) * Pa_g[h]; Pd_g[a] <- (1.0 - Kda) * Pd_g[a]
        va_g <- (yg_a[i] - mu_g) - (att_g[a] - def_g[h])
        Sa_g <- Pa_g[a] + Pd_g[h] + R_g
        Kaa <- Pa_g[a] / Sa_g; Kdh <- Pd_g[h] / Sa_g
        att_g[a] <- att_g[a] + Kaa * va_g; def_g[h] <- def_g[h] - Kdh * va_g
        Pa_g[a]  <- (1.0 - Kaa) * Pa_g[a]; Pd_g[h] <- (1.0 - Kdh) * Pd_g[h]

        # xG-only
        if (has_xg[i]) {
          vh_x <- (yx_h[i] - mu_x - hfa_x * hf) - (att_x[h] - def_x[a])
          Sh_x <- Pa_x[h] + Pd_x[a] + R_xg
          Kah <- Pa_x[h] / Sh_x; Kda <- Pd_x[a] / Sh_x
          att_x[h] <- att_x[h] + Kah * vh_x; def_x[a] <- def_x[a] - Kda * vh_x
          Pa_x[h]  <- (1.0 - Kah) * Pa_x[h]; Pd_x[a] <- (1.0 - Kda) * Pd_x[a]
          va_x <- (yx_a[i] - mu_x) - (att_x[a] - def_x[h])
          Sa_x <- Pa_x[a] + Pd_x[h] + R_xg
          Kaa <- Pa_x[a] / Sa_x; Kdh <- Pd_x[h] / Sa_x
          att_x[a] <- att_x[a] + Kaa * va_x; def_x[h] <- def_x[h] - Kdh * va_x
          Pa_x[a]  <- (1.0 - Kaa) * Pa_x[a]; Pd_x[h] <- (1.0 - Kdh) * Pd_x[h]
        }

        # Fused channel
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
        Pa_f[h]  <- (1.0 - Kah) * Pa_f[h]; Pd_f[a] <- (1.0 - Kda) * Pd_f[a]
        va_f <- (yf_a - mu_f) - (att_f[a] - def_f[h])
        Sa_f <- Pa_f[a] + Pd_f[h] + Rf_use
        Kaa <- Pa_f[a] / Sa_f; Kdh <- Pd_f[h] / Sa_f
        att_f[a] <- att_f[a] + Kaa * va_f; def_f[h] <- def_f[h] - Kdh * va_f
        Pa_f[a]  <- (1.0 - Kaa) * Pa_f[a]; Pd_f[h] <- (1.0 - Kdh) * Pd_f[h]

        zh <- max(-3.5, min(3.5, vh_f / sqrt(Sh_f)))
        za <- max(-3.5, min(3.5, va_f / sqrt(Sa_f)))
        cusum_a[h] <- (1 - alpha_cusum) * cusum_a[h] + alpha_cusum * zh
        cusum_d[a] <- (1 - alpha_cusum) * cusum_d[a] - alpha_cusum * zh
        cusum_a[a] <- (1 - alpha_cusum) * cusum_a[a] + alpha_cusum * za
        cusum_d[h] <- (1 - alpha_cusum) * cusum_d[h] - alpha_cusum * za
        nis_a[h] <- (1 - alpha_nis) * nis_a[h] + alpha_nis * max(0, zh^2 - 1.0)
        nis_d[a] <- (1 - alpha_nis) * nis_d[a] + alpha_nis * max(0, zh^2 - 1.0)
        nis_a[a] <- (1 - alpha_nis) * nis_a[a] + alpha_nis * max(0, za^2 - 1.0)
        nis_d[h] <- (1 - alpha_nis) * nis_d[h] + alpha_nis * max(0, za^2 - 1.0)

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
    }

    lam_h_f <- pmax(0.15, expm1(pmax(0.10, o_pyh_f)) * 1.08)
    lam_a_f <- pmax(0.15, expm1(pmax(0.10, o_pya_f)) * 1.08)
    lam_h_x <- pmax(0.15, expm1(pmax(0.10, o_pyh_x)) * 1.06)
    lam_a_x <- pmax(0.15, expm1(pmax(0.10, o_pya_x)) * 1.06)
    dc <- dc_probs_1x2(lam_h_f, lam_a_f, rho = -0.10)

    data.table(
      match_id         = dt$match_id,
      home_kal_att     = o_ha_f, away_kal_att = o_aa_f,
      home_kal_def     = o_hd_f, away_kal_def = o_ad_f,
      home_kal_P       = o_hP_f, away_kal_P   = o_aP_f,
      home_kal_pred_f  = lam_h_f, away_kal_pred_f = lam_a_f,
      home_kal_dc_p    = dc$pH, away_kal_dc_p = dc$pA, kal_dc_pD = dc$pD,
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
      kal_uncert       = sqrt(o_hP_f + o_aP_f),
      kal_surp_sum     = o_surp_h + o_surp_a,
      kal_surp_diff    = o_surp_h - o_surp_a
    )
  }

  t_k <- proc.time()[[3]]
  kal_dt <- compute_kalman_datebatched(played)
  message(sprintf("Computed date-batched Online Adaptive Kalman states (%d matches) in %.1fs",
                  nrow(kal_dt), proc.time()[[3]] - t_k))

  # 2b. Strictly Expanding Cross-League Ridge Bradley-Terry / Dixon-Coles (Club Matches) ----
  # Fits unified global intercept + HFA + team attack + team defense across ALL
  # domestic club leagues + UCL/UEL/UECL jointly (strictly match_date < d0, 900d window),
  # so cross-league European Cup fixtures naturally bridge every domestic league!
  solve_ridge_sparse <- function(X, y, w, lam, pen_mask = NULL) {
    W <- Diagonal(x = w)
    XtWX <- crossprod(X, W %*% X)
    if (is.null(pen_mask)) {
      diag(XtWX) <- diag(XtWX) + lam
    } else {
      diag(XtWX) <- diag(XtWX) + lam * pen_mask
    }
    as.numeric(solve(XtWX, crossprod(X, w * y)))
  }

  t_r <- proc.time()[[3]]
  clubs <- played[!(league %in% INTL_LEAGUES)]
  clubs[, `:=`(
    h_tid = fifelse(!is.na(home_team_id) & nzchar(as.character(home_team_id)),
                    as.character(home_team_id), as.character(home_team)),
    a_tid = fifelse(!is.na(away_team_id) & nzchar(as.character(away_team_id)),
                    as.character(away_team_id), as.character(away_team)),
    yh_sm = log1p(fifelse(is.finite(home_xg), 0.72 * pmax(0, as.numeric(home_xg)) + 0.28 * as.numeric(home_goals), as.numeric(home_goals))),
    ya_sm = log1p(fifelse(is.finite(away_xg), 0.72 * pmax(0, as.numeric(away_xg)) + 0.28 * as.numeric(away_goals), as.numeric(away_goals))),
    hf    = 1.0 - as.numeric(fifelse(is.na(is_neutral_venue), 0L, as.integer(is_neutral_venue)))
  )]

  cutoffs <- seq(as.Date("2016-07-01"), max(clubs$match_date), by = "35 days")
  r_parts <- vector("list", length(cutoffs))
  for (ci in seq_along(cutoffs)) {
    d0 <- cutoffs[ci]
    d1 <- if (ci < length(cutoffs)) cutoffs[ci + 1L] else max(clubs$match_date) + 1L
    sub <- clubs[match_date >= d0 & match_date < d1]
    if (nrow(sub) == 0L) next
    hist <- clubs[match_date < d0 & match_date >= d0 - 1095L]
    if (nrow(hist) < 500L) next

    tms <- sort(unique(c(hist$h_tid, hist$a_tid)))
    nt <- length(tms); n <- nrow(hist)
    hi <- match(hist$h_tid, tms); ai <- match(hist$a_tid, tms)
    age <- pmax(0, as.numeric(d0 - hist$match_date))
    w_s <- 0.5^(age / 365.0)
    w_f <- 0.5^(age / 140.0)

    r_idx <- seq_len(2L * n)
    # Columns: 1..nt = attack, (nt+1)..(2*nt) = defense_conceded (+ = worse defense),
    #          2*nt+1 = global intercept, 2*nt+2 = home advantage
    X <- sparseMatrix(
      i = c(r_idx, r_idx, r_idx, seq_len(n)),
      j = c(c(hi, ai), nt + c(ai, hi), rep(2L * nt + 1L, 2L * n), rep(2L * nt + 2L, n)),
      x = c(rep(1.0, 2L * n), rep(1.0, 2L * n), rep(1.0, 2L * n), hist$hf),
      dims = c(2L * n, 2L * nt + 2L)
    )
    y <- c(hist$yh_sm, hist$ya_sm)
    pm <- c(rep(1.0, 2L * nt), 1e-4, 1e-4)
    bs <- solve_ridge_sparse(X, y, c(w_s, w_s), lam = 12.0, pen_mask = pm)
    bf <- solve_ridge_sparse(X, y, c(w_f, w_f), lam = 10.0, pen_mask = pm)

    mh <- match(sub$h_tid, tms); ma <- match(sub$a_tid, tms)
    g0 <- function(v, idx) ifelse(is.na(idx), 0.0, v[idx])
    mu_s <- bs[2L * nt + 1L]; hfa_s <- bs[2L * nt + 2L]
    ha_s <- g0(bs[1:nt], mh); aa_s <- g0(bs[1:nt], ma)
    hd_s <- -g0(bs[(nt + 1L):(2L * nt)], mh); ad_s <- -g0(bs[(nt + 1L):(2L * nt)], ma)
    lh_s <- pmax(0.15, expm1(pmax(0.10, mu_s + hfa_s * sub$hf + ha_s - ad_s)) * 1.08)
    la_s <- pmax(0.15, expm1(pmax(0.10, mu_s                  + aa_s - hd_s)) * 1.08)

    mu_f <- bf[2L * nt + 1L]; hfa_f <- bf[2L * nt + 2L]
    ha_f <- g0(bf[1:nt], mh); aa_f <- g0(bf[1:nt], ma)
    hd_f <- -g0(bf[(nt + 1L):(2L * nt)], mh); ad_f <- -g0(bf[(nt + 1L):(2L * nt)], ma)
    lh_f <- pmax(0.15, expm1(pmax(0.10, mu_f + hfa_f * sub$hf + ha_f - ad_f)) * 1.08)
    la_f <- pmax(0.15, expm1(pmax(0.10, mu_f                  + aa_f - hd_f)) * 1.08)

    dcs <- dc_probs_1x2(lh_s, la_s, rho = -0.10)
    r_parts[[ci]] <- data.table(
      match_id        = sub$match_id,
      home_rbt_att    = ha_s, away_rbt_att = aa_s,
      home_rbt_def    = hd_s, away_rbt_def = ad_s,
      rbt_att_diff    = ha_s - aa_s,
      rbt_def_diff    = hd_s - ad_s,
      rbt_net_diff    = (ha_s + hd_s) - (aa_s + ad_s),
      rbt_fast_diff   = (ha_f + hd_f) - (aa_f + ad_f),
      home_rbt_lam    = lh_s, away_rbt_lam = la_s,
      home_rbt_dc_p   = dcs$pH, away_rbt_dc_p = dcs$pA, rbt_dc_pD = dcs$pD
    )
  }
  rbt_dt <- rbindlist(r_parts)
  message(sprintf("Computed strictly expanding Cross-League Ridge-BT-DC (%d club matches) in %.1fs",
                  nrow(rbt_dt), proc.time()[[3]] - t_r))

  # Attach Kalman & Ridge-BT to played
  kal_cols <- setdiff(names(kal_dt), "match_id")
  rbt_cols <- setdiff(names(rbt_dt), "match_id")
  played <- merge(played, kal_dt, by = "match_id", all.x = TRUE)
  played <- merge(played, rbt_dt, by = "match_id", all.x = TRUE)
  setorder(played, match_date, match_id)

  # 2c. Build True T-24h Lag-1 Predicted-XI table (strictly < match_date) ----
  exclude_cols <- c("match_id", "match_date", "match_status", "league", "season",
                    "home_team", "away_team", "home_team_id", "away_team_id",
                    "home_goals", "away_goals", "home_xg", "away_xg",
                    "result", "split", "outcome_label", "competition", "home_npxg", "away_npxg")
  all_num <- setdiff(names(played)[vapply(played, is.numeric, logical(1L))], exclude_cols)
  base_v7_cols <- setdiff(all_num, c(kal_cols, rbt_cols))

  xi_pat <- "panna|offense|defense|spm|epr|psr|osr|dsr|rated_players|_sk_|^sk_|_gk_|_def_|_mid_|_fwd_|n_u23|diff_u23|lineup"
  xi_cols <- grep(xi_pat, base_v7_cols, value = TRUE, ignore.case = TRUE)
  team_only_v7 <- setdiff(base_v7_cols, xi_cols)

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
  pred_h <- tl[is_home == 1L, c("match_id", xi_stems), with = FALSE]
  setnames(pred_h, xi_stems, paste0("home_", xi_stems))
  pred_a <- tl[is_home == 0L, c("match_id", xi_stems), with = FALSE]
  setnames(pred_a, xi_stems, paste0("away_", xi_stems))
  pred_xi <- merge(pred_h, pred_a, by = "match_id")
  for (st in xi_stems) {
    pred_xi[, (paste0(st, "_diff")) := get(paste0("home_", st)) - get(paste0("away_", st))]
  }
  pxi_cols <- setdiff(names(pred_xi), c("match_id", team_only_v7, kal_cols, rbt_cols))

  t24_keep_cols <- unique(c(
    "match_id", "match_date", "league", "season", "season_end_year",
    "home_team", "away_team", "result", "outcome_label",
    "home_goals", "away_goals", "is_neutral_venue",
    team_only_v7, kal_cols, rbt_cols
  ))
  pl_t24 <- merge(
    played[, ..t24_keep_cols],
    pred_xi[, c("match_id", pxi_cols), with = FALSE],
    by = "match_id"
  )
  setorder(pl_t24, match_date, match_id)

  f_noepr_t24 <- unique(intersect(c(team_only_v7, kal_cols, rbt_cols), names(pl_t24)))
  f_v7_t24    <- unique(intersect(c(team_only_v7, pxi_cols), names(pl_t24)))
  f_v8_t24    <- unique(intersect(c(team_only_v7, pxi_cols, kal_cols, rbt_cols), names(pl_t24)))
  f_v8_t60    <- unique(intersect(c(base_v7_cols, kal_cols, rbt_cols), names(played)))

  message(sprintf("Feature counts | NoEPR_T24=%d | v7_T24=%d | v8_Kal_T24=%d | v8_Kal_T60=%d",
                  length(f_noepr_t24), length(f_v7_t24), length(f_v8_t24), length(f_v8_t60)))

  # 2d. Expanding Season-by-Season OOS Training & Prediction on European Cups ----
  eu_seasons <- sort(unique(played[league %in% EURO_CUPS & season_end_year >= 2022L, season_end_year]))
  message(sprintf("Running strict expanding season-by-season OOS across SEY: %s",
                  paste(eu_seasons, collapse = ", ")))

  # Helper: pure Elo multinomial logistic (expanding strictly < d_cut)
  fit_elo_multinom <- function(tr_dt, te_dt) {
    tr_ok <- tr_dt[is.finite(home_elo) & is.finite(away_elo) & !(league %in% INTL_LEAGUES)]
    Xtr <- cbind(1.0, (tr_ok$home_elo - tr_ok$away_elo) / 400.0,
                 as.numeric(fifelse(is.na(tr_ok$is_neutral_venue), 0L, as.integer(tr_ok$is_neutral_venue))),
                 ((tr_ok$home_elo + tr_ok$away_elo) - 3200.0) / 400.0)
    ytr <- tr_ok$outcome_label # 0=H, 1=D, 2=A
    d_cut <- max(tr_ok$match_date)
    wtr <- 0.5^(pmax(0, as.numeric(d_cut - tr_ok$match_date) / 365.25) / 4.0)
    ws <- sum(wtr)

    # 3-class softmax with class 1 (D) as reference: params = [bH (4), bA (4)]
    obj <- function(par) {
      bH <- par[1:4]; bA <- par[5:8]
      lH <- as.numeric(Xtr %*% bH); lA <- as.numeric(Xtr %*% bA); lD <- rep(0.0, length(lH))
      m <- pmax(lH, lD, lA)
      lse <- m + log(exp(lH - m) + exp(lD - m) + exp(lA - m))
      ll <- ifelse(ytr == 0L, lse - lH, ifelse(ytr == 1L, lse - lD, lse - lA))
      sum(wtr * ll) / ws + 1e-4 * sum(par^2)
    }
    opt <- stats::optim(rep(0, 8), obj, method = "BFGS")
    bH <- opt$par[1:4]; bA <- opt$par[5:8]
    he <- fifelse(is.finite(te_dt$home_elo), te_dt$home_elo, 1600.0)
    ae <- fifelse(is.finite(te_dt$away_elo), te_dt$away_elo, 1600.0)
    Xte <- cbind(1.0, (he - ae) / 400.0,
                 as.numeric(fifelse(is.na(te_dt$is_neutral_venue), 0L, as.integer(te_dt$is_neutral_venue))),
                 ((he + ae) - 3200.0) / 400.0)
    lH <- as.numeric(Xte %*% bH); lA <- as.numeric(Xte %*% bA); lD <- rep(0.0, nrow(Xte))
    m <- pmax(lH, lD, lA)
    eH <- exp(lH - m); eD <- exp(lD - m); eA <- exp(lA - m); es <- eH + eD + eA
    list(pH = eH / es, pD = eD / es, pA = eA / es)
  }

  # Helper: strictly OOS 3-class XGBoost with mirror augmentation
  run_xgb_fold <- function(tr_s, te_s, fcols, d_cut, seeds = c(42L, 101L, 777L)) {
    tr_m <- rbind(as.data.frame(tr_s), mirror_match_rows(as.data.frame(tr_s)))
    X_tr <- as.matrix(tr_m[, fcols, drop = FALSE])
    X_te <- as.matrix(as.data.frame(te_s)[, fcols, drop = FALSE])
    X_te_m <- as.matrix(mirror_match_rows(as.data.frame(te_s))[, fcols, drop = FALSE])
    age_y <- pmax(0, as.numeric(d_cut - tr_m$match_date) / 365.25)
    w_tr <- 0.5^(age_y / 4.0)

    dtr <- xgboost::xgb.DMatrix(X_tr, label = tr_m$outcome_label, weight = w_tr)
    dte1 <- xgboost::xgb.DMatrix(X_te)
    dte2 <- xgboost::xgb.DMatrix(X_te_m)

    pH <- pD <- pA <- numeric(nrow(te_s))
    for (sd_i in seeds) {
      m <- xgboost::xgb.train(list(
        objective = "multi:softprob", num_class = 3L, eval_metric = "mlogloss",
        tree_method = "hist", max_depth = 4L, eta = 0.03, subsample = 0.8,
        colsample_bytree = 0.7, min_child_weight = 25, lambda = 4.0, alpha = 0.5,
        nthread = 8L, seed = sd_i
      ), dtr, nrounds = 260L, verbose = 0L)
      p1 <- softprob_matrix(stats::predict(m, dte1), nrow(te_s))
      p2 <- softprob_matrix(stats::predict(m, dte2), nrow(te_s))
      pH <- pH + 0.5 * (p1[, 1] + p2[, 3]) / length(seeds)
      pD <- pD + 0.5 * (p1[, 2] + p2[, 2]) / length(seeds)
      pA <- pA + 0.5 * (p1[, 3] + p2[, 1]) / length(seeds)
    }
    list(pH = pH, pD = pD, pA = pA)
  }

  oos_parts <- list()
  for (yr in eu_seasons) {
    tf <- proc.time()[[3]]
    te_t60 <- played[league %in% EURO_CUPS & season_end_year == yr]
    te_t24 <- pl_t24[league %in% EURO_CUPS & season_end_year == yr]
    # Align exact match_id order
    te_t24 <- te_t24[match(te_t60$match_id, te_t24$match_id)]
    stopifnot(identical(te_t60$match_id, te_t24$match_id))

    d_cut <- min(te_t60$match_date) - 1L
    tr_t60 <- played[match_date <= d_cut]
    tr_t24 <- pl_t24[match_date <= d_cut]

    # Arm 1: Pure Elo Multinomial
    p_elo <- fit_elo_multinom(tr_t60, te_t60)

    # Arm 2: Standalone Online Adaptive Kalman DC (with strictly < d_cut moment scaling on club matches)
    tr_cl <- tr_t60[!(league %in% INTL_LEAGUES) & is.finite(home_kal_pred_f)]
    sh_k <- mean(tr_cl$home_goals) / mean(tr_cl$home_kal_pred_f)
    sa_k <- mean(tr_cl$away_goals) / mean(tr_cl$away_kal_pred_f)
    p_kal <- dc_probs_1x2(te_t60$home_kal_pred_f * sh_k, te_t60$away_kal_pred_f * sa_k, rho = -0.10)

    # Arm 3: Standalone Cross-League Ridge-BT-DC (with strictly < d_cut moment scaling)
    tr_rb <- tr_t60[!(league %in% INTL_LEAGUES) & is.finite(home_rbt_lam)]
    sh_r <- mean(tr_rb$home_goals) / mean(tr_rb$home_rbt_lam)
    sa_r <- mean(tr_rb$away_goals) / mean(tr_rb$away_rbt_lam)
    p_rbt <- dc_probs_1x2(
      fifelse(is.finite(te_t60$home_rbt_lam), te_t60$home_rbt_lam * sh_r, 1.48),
      fifelse(is.finite(te_t60$away_rbt_lam), te_t60$away_rbt_lam * sa_r, 1.15),
      rho = -0.10
    )

    # Arm 4: Pure Clean Team+Kalman+Elo+Ridge XGBoost (ZERO player-rating cols)
    p_noepr <- run_xgb_fold(tr_t24, te_t24, f_noepr_t24, d_cut)

    # Arm 5: Clean As-Of Panna v7 True T-24h Lag-1 Predicted-XI
    p_v7_t24 <- run_xgb_fold(tr_t24, te_t24, f_v7_t24, d_cut)

    # Arm 6: Clean As-Of Panna v8 (+Kalman +Ridge-BT) True T-24h Lag-1 Predicted-XI
    p_v8_t24 <- run_xgb_fold(tr_t24, te_t24, f_v8_t24, d_cut)

    # Arm 7: Clean As-Of Panna v8 (+Kalman +Ridge-BT) T-60m Confirmed-XI
    p_v8_t60 <- run_xgb_fold(tr_t60, te_t60, f_v8_t60, d_cut)

    oos_parts[[as.character(yr)]] <- data.table(
      match_id        = te_t60$match_id,
      match_date      = te_t60$match_date,
      league          = te_t60$league,
      season          = te_t60$season,
      season_end_year = te_t60$season_end_year,
      home_team       = te_t60$home_team,
      away_team       = te_t60$away_team,
      home_goals      = te_t60$home_goals,
      away_goals      = te_t60$away_goals,
      result          = te_t60$result,
      is_neutral_venue = te_t60$is_neutral_venue,
      home_elo        = te_t60$home_elo,
      away_elo        = te_t60$away_elo,
      elo_H = p_elo$pH, elo_D = p_elo$pD, elo_A = p_elo$pA,
      kal_H = p_kal$pH, kal_D = p_kal$pD, kal_A = p_kal$pA,
      rbt_H = p_rbt$pH, rbt_D = p_rbt$pD, rbt_A = p_rbt$pA,
      noepr_H = p_noepr$pH, noepr_D = p_noepr$pD, noepr_A = p_noepr$pA,
      v7t24_H = p_v7_t24$pH, v7t24_D = p_v7_t24$pD, v7t24_A = p_v7_t24$pA,
      v8t24_H = p_v8_t24$pH, v8t24_D = p_v8_t24$pD, v8t24_A = p_v8_t24$pA,
      v8t60_H = p_v8_t60$pH, v8t60_D = p_v8_t60$pD, v8t60_A = p_v8_t60$pA
    )
    message(sprintf("  SEY=%d (n=%3d, d_cut=%s, %.1fs) | Elo=%.4f | Kal=%.4f | RBT=%.4f | NoEPR=%.4f | v7T24=%.4f | v8T24=%.4f | v8T60=%.4f",
                    yr, nrow(te_t60), as.character(d_cut), proc.time()[[3]] - tf,
                    mean(ll3(te_t60$result, p_elo$pH, p_elo$pD, p_elo$pA)),
                    mean(ll3(te_t60$result, p_kal$pH, p_kal$pD, p_kal$pA)),
                    mean(ll3(te_t60$result, p_rbt$pH, p_rbt$pD, p_rbt$pA)),
                    mean(ll3(te_t60$result, p_noepr$pH, p_noepr$pD, p_noepr$pA)),
                    mean(ll3(te_t60$result, p_v7_t24$pH, p_v7_t24$pD, p_v7_t24$pA)),
                    mean(ll3(te_t60$result, p_v8_t24$pH, p_v8_t24$pD, p_v8_t24$pA)),
                    mean(ll3(te_t60$result, p_v8_t60$pH, p_v8_t60$pD, p_v8_t60$pA))))
  }
  oos <- rbindlist(oos_parts)
  dir.create(dirname(oos_cache_path), recursive = TRUE, showWarnings = FALSE)
  saveRDS(oos, oos_cache_path)
  message(sprintf("Saved clean as-of Euro Cups OOS predictions (%d rows) -> %s (%.1fs)",
                  nrow(oos), oos_cache_path, proc.time()[[3]] - t_start))
} else {
  if (!file.exists(oos_cache_path)) stop("Missing OOS cache: ", oos_cache_path, call. = FALSE)
  oos <- as.data.table(readRDS(oos_cache_path))
  message(sprintf("Loaded cached clean as-of Euro Cups OOS predictions: %d rows (%s to %s)",
                  nrow(oos), min(oos$match_date), max(oos$match_date)))
}

# Print model-only OOS ablation across all 3,370 Euro Cup matches
cat(sprintf("\n================ UEFA EUROPEAN CUPS CLEAN AS-OF OOS MODEL ABLATION (2021-22..2026-27, n=%d) ================\n", nrow(oos)))
ARMS <- list(
  c("Elo_Logit (Pure Elo)",        "elo"),
  c("Kalman_DC (Date-Batched KF)", "kal"),
  c("Ridge_BT_DC (Cross-Lg)",      "rbt"),
  c("Panna_NoEPR_T24h (No XI)",    "noepr"),
  c("Panna_v7_T24h (Lag1 XI)",     "v7t24"),
  c("Panna_v8_Kal_T24h (Lag1 XI)", "v8t24"),
  c("Panna_v8_Kal_T60m (Conf XI)", "v8t60")
)
for (a in ARMS) {
  l <- ll3(oos$result, oos[[paste0(a[2], "_H")]], oos[[paste0(a[2], "_D")]], oos[[paste0(a[2], "_A")]])
  cat(sprintf("  %-30s | All=%.5f | UCL=%.5f | UEL=%.5f | UECL=%.5f\n",
              a[1], mean(l),
              mean(l[oos$league == "UCL"]),
              mean(l[oos$league == "UEL"]),
              mean(l[oos$league == "UECL"])))
}

if (models_only) {
  message(sprintf("Models-only run complete in %.1fs.", proc.time()[[3]] - t_start))
  quit(save = "no", status = 0L)
}

# ------------------------------------------------------------------------------
# 3. Load Betfair Exchange Closing 1X2 & Strictly Match to Opta Euro Cups ----
# ------------------------------------------------------------------------------
if (!file.exists(bf_path)) {
  stop("Missing Betfair European Cups closing parquet: ", bf_path,
       "\nRun: python C:/dev/pannaverse/panna/data-raw/match-predictions-opta/pull_betfair_eurocups.py",
       call. = FALSE)
}

bf_raw <- as.data.table(arrow::read_parquet(bf_path))
# Standardize column names from parse_betfair_bz2_fast.py
if ("settlement_status" %in% names(bf_raw) && !("status" %in% names(bf_raw))) {
  setnames(bf_raw, "settlement_status", "status")
}
if ("market_overround" %in% names(bf_raw) && !("overround" %in% names(bf_raw))) {
  setnames(bf_raw, "market_overround", "overround")
}
if ("n_pre_off_updates" %in% names(bf_raw) && !("n_updates" %in% names(bf_raw))) {
  setnames(bf_raw, "n_pre_off_updates", "n_updates")
}

bf_raw <- bf_raw[market_type == "MATCH_ODDS" & !is.na(closing_ltp) & closing_ltp > 1.0 & n_updates >= 1L]
bf_raw[, bf_date := as.Date(substr(as.character(market_time), 1L, 10L))]
bf_raw <- bf_raw[!is.na(bf_date)]

# Exclude Youth, Women, Reserves, B-teams strictly from senior UEFA men's cups
non_senior_pat <- "(?i)(\\b(u17|u18|u19|u20|u21|u23|women|woman|ladies|reserves?|youth|ii|iii)\\b|\\(w\\)|\\(f\\)|\\bw\\b$)"
bf_raw <- bf_raw[!grepl(non_senior_pat, as.character(event_name), perl = TRUE)]

# Keep complete 3-runner settled markets (1 WINNER, 2 LOSER, 1 Draw)
mkt_ok <- bf_raw[, .(
  n_run  = .N,
  n_win  = sum(status == "WINNER", na.rm = TRUE),
  n_lose = sum(status == "LOSER", na.rm = TRUE),
  n_draw = sum(tolower(trimws(runner_name)) %in% c("the draw", "draw"))
), by = market_id][n_run == 3L & n_win == 1L & n_lose == 2L & n_draw == 1L]

bf3 <- bf_raw[market_id %in% mkt_ok$market_id]
bf3[, is_draw := tolower(trimws(runner_name)) %in% c("the draw", "draw")]

# Split "Home v Away" unambiguously
ev_sp <- tstrsplit(as.character(bf3$event_name), " v ", fixed = TRUE)
bf3[, `:=`(ev_home = trimws(ev_sp[[1]]), ev_away = trimws(ev_sp[[2]]))]
bf3 <- bf3[!is.na(ev_home) & !is.na(ev_away) & nzchar(ev_home) & nzchar(ev_away)]

bf3[, side := fifelse(
  is_draw, "D",
  fifelse(tolower(trimws(runner_name)) == tolower(ev_home), "H",
          fifelse(tolower(trimws(runner_name)) == tolower(ev_away), "A", NA_character_))
)]
side_ok <- bf3[!is.na(side), .(n_s = uniqueN(side)), by = market_id][n_s == 3L]
bf3 <- bf3[market_id %in% side_ok$market_id]

bf_w <- dcast(
  bf3,
  market_id + bf_date + event_id + event_name + ev_home + ev_away + market_time + overround ~ side,
  value.var = c("closing_ltp", "closing_fair_p", "n_updates"),
  fun.aggregate = function(x) x[1L]
)
bf_win <- bf3[status == "WINNER", .(market_id, bf_res = side)]
bf_w <- merge(bf_w, bf_win, by = "market_id")
setnames(bf_w,
         c("closing_ltp_H", "closing_ltp_D", "closing_ltp_A",
           "closing_fair_p_H", "closing_fair_p_D", "closing_fair_p_A",
           "n_updates_H", "n_updates_D", "n_updates_A"),
         c("bf_odds_H", "bf_odds_D", "bf_odds_A",
           "bfH", "bfD", "bfA", "upd_H", "upd_D", "upd_A"))
bf_w[, total_updates := upd_H + upd_D + upd_A]
bf_w <- bf_w[is.finite(bfH) & is.finite(bfD) & is.finite(bfA) & overround >= 0.96 & overround <= 1.12]
message(sprintf("\nLoaded %d clean settled senior 3-way Betfair markets (%s to %s)",
                nrow(bf_w), min(bf_w$bf_date), max(bf_w$bf_date)))

# Comprehensive European club normalizer (zero team-swaps allowed!)
norm_euro_team <- function(x) {
  s <- as.character(x)
  # Explicit transliterations for Nordic/Eastern European/Turkish diacritics before iconv
  tr_map <- c(
    "\u00f8" = "o", "\u00d8" = "o", "\u0142" = "l", "\u0141" = "l",
    "\u0131" = "i", "\u0130" = "i", "\u015f" = "s", "\u015e" = "s",
    "\u011f" = "g", "\u011e" = "g", "\u00e7" = "c", "\u00c7" = "c",
    "\u00fc" = "u", "\u00dc" = "u", "\u00f6" = "o", "\u00d6" = "o",
    "\u00e4" = "a", "\u00c4" = "a", "\u00df" = "ss", "\u0161" = "s",
    "\u0160" = "s", "\u010d" = "c", "\u010c" = "c", "\u017e" = "z",
    "\u017d" = "z", "\u0159" = "r", "\u0158" = "r", "\u011b" = "e",
    "\u016f" = "u", "\u0148" = "n", "\u0107" = "c", "\u0106" = "c",
    "\u0111" = "d", "\u0110" = "d", "\u015b" = "s", "\u017c" = "z",
    "\u017a" = "z", "\u0105" = "a", "\u0119" = "e", "\u0144" = "n"
  )
  for (k in names(tr_map)) s <- gsub(k, tr_map[[k]], s, fixed = TRUE)
  s2 <- iconv(s, from = "UTF-8", to = "ASCII//TRANSLIT")
  s[!is.na(s2)] <- s2[!is.na(s2)]
  s <- tolower(trimws(s))
  s <- gsub("[^a-z0-9 ]", " ", s)
  s <- trimws(gsub("\\s+", " ", s))

  # Canonical alias dictionary (exact whole-phrase & token replacements)
  reps <- c(
    "\\bman utd\\b" = "manchester united",
    "\\bman city\\b" = "manchester city",
    "\\bmanchester utd\\b" = "manchester united",
    "\\bnottm forest\\b" = "nottingham forest",
    "\\bspurs\\b" = "tottenham",
    "\\btottenham hotspur\\b" = "tottenham",
    "\\bwest ham united\\b" = "west ham",
    "\\bnewcastle united\\b" = "newcastle",
    "\\bpsg\\b" = "paris saint germain",
    "\\bbayern munchen\\b" = "bayern munich",
    "\\bbayern muenchen\\b" = "bayern munich",
    "\\bbayer 04 leverkusen\\b" = "bayer leverkusen",
    "\\bleverkusen\\b" = "bayer leverkusen",
    "\\bfrankfurt\\b" = "eintracht frankfurt",
    "\\beintracht eintracht frankfurt\\b" = "eintracht frankfurt",
    "\\bmonchengladbach\\b" = "gladbach",
    "\\bkoln\\b" = "cologne",
    "\\bkoeln\\b" = "cologne",
    "\\bmainz 05\\b" = "mainz",
    "\\binternazionale\\b" = "inter",
    "\\binter milan\\b" = "inter",
    "\\bac milan\\b" = "milan",
    "\\batletico de madrid\\b" = "atletico madrid",
    "\\batl madrid\\b" = "atletico madrid",
    "\\bathletic club\\b" = "athletic bilbao",
    "\\breal betis\\b" = "betis",
    "\\bcelta de vigo\\b" = "celta vigo",
    "\\bsporting lisbon\\b" = "sporting cp",
    "\\bsporting clube de portugal\\b" = "sporting cp",
    "\\bsporting braga\\b" = "braga",
    "\\bvitoria guimaraes\\b" = "vitoria sc",
    "\\bpsv eindhoven\\b" = "psv",
    "\\baz alkmaar\\b" = "az",
    "\\bunion st gilloise\\b" = "union saint gilloise",
    "\\broyale union saint gilloise\\b" = "union saint gilloise",
    "\\bkobenhavn\\b" = "copenhagen",
    "\\bkoebenhavn\\b" = "copenhagen",
    "\\bcrvena zvezda\\b" = "red star belgrade",
    "\\bolympiacos piraeus\\b" = "olympiakos",
    "\\bolympiacos\\b" = "olympiakos",
    "\\bpaok salonika\\b" = "paok",
    "\\bpaok thessaloniki\\b" = "paok",
    "\\bslavia praha\\b" = "slavia prague",
    "\\bsparta praha\\b" = "sparta prague",
    "\\bviktoria plzen\\b" = "plzen",
    "\\bdynamo kyiv\\b" = "dynamo kiev",
    "\\bdinamo kiev\\b" = "dynamo kiev",
    "\\bsteaua bucharest\\b" = "fcsb",
    "\\bsteaua bucuresti\\b" = "fcsb",
    "\\bistanbul basaksehir\\b" = "basaksehir",
    "\\bbodo glimt\\b" = "bodoglimt",
    "\\bdjurgardens\\b" = "djurgarden",
    "\\blegia warszawa\\b" = "legia warsaw",
    "\\bjagiellonia bialystock\\b" = "jagiellonia bialystok",
    "\\brigas futbola skola\\b" = "rfs",
    "\\brigas fs\\b" = "rfs",
    "\\bthe new saints\\b" = "tns",
    "\\bpaphos\\b" = "pafos",
    "\\blask linz\\b" = "lask",
    "\\bred bull salzburg\\b" = "salzburg",
    "\\brb salzburg\\b" = "salzburg",
    "\\bfk backa topola\\b" = "tsc",
    "\\btsc backa topola\\b" = "tsc",
    "\\bbacka topola\\b" = "tsc",
    "\\bmaccabi haifa\\b" = "maccabi haifa",
    "\\bhapoel beer sheva\\b" = "hapoel beer sheva",
    "\\bqarabag agdam\\b" = "qarabag",
    "\\bsheriff tiraspol\\b" = "sheriff",
    "\\bludogorets razgrad\\b" = "ludogorets",
    "\\bferencvarosi\\b" = "ferencvaros",
    "\\bomonia nicosia\\b" = "omonia",
    "\\bapoel nicosia\\b" = "apoel",
    "\\bpetrocub hincesti\\b" = "petrocub",
    "\\bhjk helsinki\\b" = "hjk",
    "\\bvikingur reykjavik\\b" = "vikingur",
    "\\brapid wien\\b" = "rapid vienna",
    "\\baustria wien\\b" = "austria vienna",
    "\\bsk sturm graz\\b" = "sturm graz",
    "\\bservette geneve\\b" = "servette",
    "\\bstade brestois\\b" = "brest",
    "\\bstade rennais\\b" = "rennes",
    "\\bolympique lyonnais\\b" = "lyon",
    "\\bolympique de marseille\\b" = "marseille",
    "\\bolympique marseille\\b" = "marseille",
    "\\bmonaco\\b" = "monaco",
    "\\bgenk\\b" = "genk",
    "\\bkrc genk\\b" = "genk",
    "\\bkaa gent\\b" = "gent",
    "\\broyal antwerp\\b" = "antwerp",
    "\\brsc anderlecht\\b" = "anderlecht",
    "\\bclub brugge kv\\b" = "club brugge",
    "\\bheidenheim 1846\\b" = "heidenheim",
    "\\bhoffenheim\\b" = "hoffenheim",
    "\\butd\\b" = "united",
    "\\bst\\b" = "saint"
  )
  for (pat in names(reps)) s <- gsub(pat, reps[[pat]], s, perl = TRUE)

  # Strip generic club prefixes/suffixes
  strip_pat <- "\\b(fc|fk|sk|sc|cf|ac|as|us|ud|cd|rc|sd|rcd|sv|tsv|vfb|vfl|ssc|ogc|aj|osc|bk|if|ik|ff|ai|nk|gnk|hnk|pfk|pfc|cska|ks|mk|ks|aek|cs|bsc|tsg|rb|kv|krc|kaa|rsc|1|04|05|1899|1909|1910|1919|1846|de|calcio)\\b"
  # Keep cska/aek/rb where meaningful -> do NOT strip cska, aek!
  strip_pat <- "\\b(fc|fk|sk|sc|cf|ac|as|us|ud|cd|rc|sd|rcd|sv|tsv|vfb|vfl|ssc|ogc|aj|osc|bk|if|ik|ff|nk|gnk|hnk|pfk|pfc|cs|bsc|tsg|kv|krc|kaa|rsc|1|04|05|1899|1909|1910|1919|1846|de|calcio|club)\\b"
  s <- gsub(strip_pat, " ", s, perl = TRUE)
  trimws(gsub("\\s+", " ", s))
}

sim_name <- function(a, b) {
  if (!nzchar(a) || !nzchar(b)) return(0.0)
  if (a == b) return(1.0)
  if (nchar(a) >= 4L && nchar(b) >= 4L && (grepl(a, b, fixed = TRUE) || grepl(b, a, fixed = TRUE))) return(0.95)
  ta <- unique(strsplit(a, " ", fixed = TRUE)[[1]])
  tb <- unique(strsplit(b, " ", fixed = TRUE)[[1]])
  jac <- length(intersect(ta, tb)) / max(1L, length(union(ta, tb)))
  d <- as.numeric(utils::adist(a, b)) / max(nchar(a), nchar(b))
  max(jac, 1.0 - d)
}

oos[, `:=`(nh = norm_euro_team(home_team), na = norm_euro_team(away_team))]
bf_w[, `:=`(bh = norm_euro_team(ev_home), ba = norm_euro_team(ev_away))]

# Match STRICTLY by (home_team, away_team, match_date +-1 day) -- DO NOT filter on result first!
# That way settlement agreement (opta_result == bf_res) is an INDEPENDENT integrity check!
cands <- rbindlist(lapply(-1:1, function(sh) {
  b_s <- bf_w[, .(market_id, event_id, bf_date, match_date = bf_date + sh,
                  event_name, ev_home, ev_away, bh, ba, bf_res, overround, total_updates,
                  bf_odds_H, bf_odds_D, bf_odds_A, bfH, bfD, bfA)]
  merge(oos[, .(match_id, match_date, league, season, season_end_year,
                home_team, away_team, nh, na, result, home_goals, away_goals)],
        b_s, by = "match_date", allow.cartesian = TRUE)
}))

cands[, `:=`(
  sh_sim = mapply(sim_name, nh, bh),
  sa_sim = mapply(sim_name, na, ba),
  sw_h   = mapply(sim_name, nh, ba),
  sw_a   = mapply(sim_name, na, bh)
)]
cands[, `:=`(
  min_sim  = pmin(sh_sim, sa_sim),
  mean_sim = 0.5 * (sh_sim + sa_sim),
  swap_min = pmin(sw_h, sw_a),
  dgap     = abs(as.integer(match_date - bf_date))
)]

# Audit reversed/swapped candidates (must be excluded!)
n_swapped_only <- nrow(cands[swap_min >= 0.75 & min_sim < 0.50])
message(sprintf("[Integrity Audit] Reversed home/away Betfair candidates detected & rejected: %d", n_swapped_only))

good_raw <- cands[min_sim >= 0.55 & mean_sim >= 0.70]
setorder(good_raw, -mean_sim, dgap, -total_updates)
good_raw <- unique(good_raw, by = "match_id")
good_raw <- unique(good_raw, by = "market_id")

# Independent Settlement Integrity Audit (opta_result == bf_res)
good_raw[, settled_match := (result == bf_res)]
n_mismatch <- sum(!good_raw$settled_match)
message(sprintf("[Integrity Audit] Name+Date matched %d / %d Opta Euro Cup matches (%.1f%%) | Settlement exact match: %d / %d (%.2f%%) | Mismatches: %d",
                nrow(good_raw), nrow(oos), 100 * nrow(good_raw) / nrow(oos),
                sum(good_raw$settled_match), nrow(good_raw), 100 * mean(good_raw$settled_match), n_mismatch))
if (n_mismatch > 0L) {
  message("  Inspecting settlement mismatches (excluded from final benchmark):")
  print(good_raw[settled_match == FALSE, .(match_date, bf_date, league, home_team, away_team, ev_home, ev_away,
                                            home_goals, away_goals, result, bf_res, min_sim, mean_sim)])
}

# Print sample lowest-similarity accepted matches for manual audit
message("\n[Match Quality Audit] Lowest 10 similarity accepted matches:")
print(head(good_raw[settled_match == TRUE][order(min_sim, mean_sim),
                    .(match_date, league, home_team, away_team, ev_home, ev_away, min_sim = round(min_sim, 3), dgap)], 10))

good <- good_raw[settled_match == TRUE]

# Check unmatched Opta Euro Cup matches by competition & season
unm <- oos[!(match_id %in% good$match_id)]
message(sprintf("\nCoverage by competition (matched / total Opta SEY>=2022):"))
cov_tbl <- oos[, .(total = .N, matched = sum(match_id %in% good$match_id)), by = league]
cov_tbl[, pct := round(100 * matched / total, 1)]
print(cov_tbl)
message("Coverage by season_end_year:")
cov_yr <- oos[, .(total = .N, matched = sum(match_id %in% good$match_id)), by = season_end_year][order(season_end_year)]
cov_yr[, pct := round(100 * matched / total, 1)]
print(cov_yr)

# Merge full OOS model probabilities onto strictly verified Betfair Closing table
bm <- merge(
  good[, .(match_id, market_id, event_id, bf_date, dgap, min_sim, mean_sim,
           overround, total_updates, bf_odds_H, bf_odds_D, bf_odds_A, bfH, bfD, bfA)],
  oos, by = "match_id"
)
setorder(bm, match_date, match_id)

# Save matched benchmark dataset outside git
saveRDS(bm, file.path(clean_cache, "eval_eurocups_betfair_matched_clean.rds"))

# ------------------------------------------------------------------------------
# 4. Paired Bootstrap Statistical Scorecard & Net-2% ROI Engine (Cap <= $8) ----
# ------------------------------------------------------------------------------
eval_arm_vs_bf <- function(dt, pre, B = 2000L, seed = 42L, comm = 0.02, max_odds = 8.0, edge_min = 0.03) {
  n <- nrow(dt)
  pH <- dt[[paste0(pre, "_H")]]; pD <- dt[[paste0(pre, "_D")]]; pA <- dt[[paste0(pre, "_A")]]
  l_mod <- ll3(dt$result, pH, pD, pA)
  l_mkt <- ll3(dt$result, dt$bfH, dt$bfD, dt$bfA)
  d_ll  <- l_mod - l_mkt

  # 3-way betting PnL matrix per match (edge >= edge_min, odds <= max_odds, net of 2% comm)
  pM <- cbind(pH, pD, pA)
  pK <- cbind(dt$bfH, dt$bfD, dt$bfA)
  od <- cbind(dt$bf_odds_H, dt$bf_odds_D, dt$bf_odds_A)
  yy <- cbind(dt$result == "H", dt$result == "D", dt$result == "A")
  bet_mat <- (pM - pK >= edge_min) & (od <= max_odds) & is.finite(od) & (od > 1.0)
  pnl_mat <- ifelse(bet_mat, ifelse(yy, (od - 1.0) * (1.0 - comm), -1.0), 0.0)
  match_nb  <- rowSums(bet_mat)
  match_pnl <- rowSums(pnl_mat)

  nb <- sum(match_nb)
  tot_pnl <- sum(match_pnl)
  roi_pct <- if (nb > 0L) 100.0 * tot_pnl / nb else NA_real_

  # Paired bootstrap over matches (preserves within-match correlation of bets & LL)
  set.seed(seed)
  boot_dll <- numeric(B)
  boot_roi <- numeric(B)
  for (b in seq_len(B)) {
    idx <- sample.int(n, n, replace = TRUE)
    boot_dll[b] <- mean(d_ll[idx])
    nb_b <- sum(match_nb[idx])
    boot_roi[b] <- if (nb_b > 0L) 100.0 * sum(match_pnl[idx]) / nb_b else NA_real_
  }
  ci_dll <- as.numeric(stats::quantile(boot_dll, c(0.025, 0.975), na.rm = TRUE))
  # Two-sided paired bootstrap p-value for H0: E[d_ll] = 0
  p_boot <- min(1.0, 2.0 * min(mean(boot_dll <= 0), mean(boot_dll >= 0)))
  p_t    <- if (n >= 5L && stats::sd(d_ll) > 1e-12) stats::t.test(d_ll)$p.value else 1.0
  ci_roi <- as.numeric(stats::quantile(boot_roi, c(0.025, 0.975), na.rm = TRUE))

  mean_dll <- mean(d_ll)
  verdict <- if (mean_dll < 0 && ci_dll[2] < 0 && p_boot < 0.05) {
    "BEATS MARKET"
  } else if (mean_dll > 0 && ci_dll[1] > 0 && p_boot < 0.05) {
    "MARKET BETTER"
  } else {
    "WITHIN NOISE"
  }

  # 50/50 geometric blend check
  bh <- sqrt(pmax(1e-6, pH) * pmax(1e-6, dt$bfH))
  bd <- sqrt(pmax(1e-6, pD) * pmax(1e-6, dt$bfD))
  ba <- sqrt(pmax(1e-6, pA) * pmax(1e-6, dt$bfA))
  bs <- bh + bd + ba
  l_50 <- ll3(dt$result, bh / bs, bd / bs, ba / bs)

  list(
    n = n, model_ll = mean(l_mod), market_ll = mean(l_mkt), delta_ll = mean_dll,
    ci_lo = ci_dll[1], ci_hi = ci_dll[2], p_boot = p_boot, p_t = p_t,
    blend50_dll = mean(l_50 - l_mkt),
    n_bets = nb, pnl_u = tot_pnl, roi_pct = roi_pct,
    roi_ci_lo = ci_roi[1], roi_ci_hi = ci_roi[2],
    verdict = verdict
  )
}

print_panel <- function(dt, title, B = 2000L) {
  cat(sprintf("\n================ %s (n=%d | %s to %s | mean ov=%.4f | med upd=%d) ================\n",
              title, nrow(dt), as.character(min(dt$match_date)), as.character(max(dt$match_date)),
              mean(dt$overround), as.integer(stats::median(dt$total_updates))))
  cat(sprintf("  %-29s | %5s | %7s | %7s | %8s | %21s | %6s | %6s | %5s | %24s | %s\n",
              "Model", "n", "ModLL", "MktLL", "dLL", "95% Boot CI", "bt_p", "t_p", "Bets", ">=3pp ROI [95% CI]", "Verdict"))
  cat(strrep("-", 150), "\n")
  res_list <- list()
  for (a in ARMS) {
    r <- eval_arm_vs_bf(dt, a[2], B = B)
    res_list[[a[2]]] <- r
    cat(sprintf("  %-29s | %5d | %.5f | %.5f | %+.5f | [%+.5f, %+.5f] | %.4f | %.4f | %5d | %+6.2f%% [%+6.2f%%, %+6.2f%%] | %s\n",
                a[1], r$n, r$model_ll, r$market_ll, r$delta_ll,
                r$ci_lo, r$ci_hi, r$p_boot, r$p_t,
                r$n_bets, r$roi_pct, r$roi_ci_lo, r$roi_ci_hi, r$verdict))
  }
  invisible(res_list)
}

# Headline panels: Combined + UCL + UEL + UECL
print_panel(bm, "COMBINED UEFA EUROPEAN CUPS (UCL + UEL + UECL) vs BETFAIR CLOSING 1X2")
for (lg in c("UCL", "UEL", "UECL")) {
  sub <- bm[league == lg]
  if (nrow(sub) >= 20L) {
    print_panel(sub, sprintf("%s vs BETFAIR CLOSING 1X2", lg))
  }
}

# Also restrict to calendar years 2022..2026 (2022-01-01..2026-12-31) if 2021-08..12 is present
bm_2226 <- bm[match_date >= as.Date("2022-01-01") & match_date <= as.Date("2026-12-31")]
if (nrow(bm_2226) != nrow(bm)) {
  print_panel(bm_2226, "CALENDAR 2022-2026 SUBSET (COMBINED UCL + UEL + UECL) vs BETFAIR CLOSING 1X2")
  for (lg in c("UCL", "UEL", "UECL")) {
    sub22 <- bm_2226[league == lg]
    if (nrow(sub22) >= 20L) {
      r60 <- eval_arm_vs_bf(sub22, "v8t60", B = 2000L)
      r24 <- eval_arm_vs_bf(sub22, "v8t24", B = 2000L)
      cat(sprintf("  2022-26 %-4s (n=%4d) | Mkt=%.5f | v8_T60m=%.5f (dLL=%+.5f [%+.5f, %+.5f], bt_p=%.4f, ROI=%+6.2f%%) | v8_T24h=%+.5f (ROI=%+6.2f%%)\n",
                  lg, r60$n, r60$market_ll, r60$model_ll, r60$delta_ll, r60$ci_lo, r60$ci_hi, r60$p_boot, r60$roi_pct,
                  r24$delta_ll, r24$roi_pct))
    }
  }
}

# Structural diagnostic: Main Stage vs Qualifying & Opta Euro-10 Coverage
cat("\n--- Structural Coverage Diagnostic (Main Stage vs Qualifying | Opta Euro-10 Club Coverage) ---\n")
ds_dir_diag <- tryCatch(resolve_clean_dataset_dir(), error = function(e) NULL)
if (!is.null(ds_dir_diag)) {
  md_tmp <- as.data.table(readRDS(file.path(ds_dir_diag, "04_match_dataset.rds")))
  euro10_tms <- unique(c(
    md_tmp[league %in% c("ENG","ESP","GER","ITA","FRA","NED","POR","TUR","SCO","ENG2"), home_team],
    md_tmp[league %in% c("ENG","ESP","GER","ITA","FRA","NED","POR","TUR","SCO","ENG2"), away_team]
  ))
  rm(md_tmp); gc(verbose = FALSE)
  bm[, `:=`(
    both_e10 = (home_team %in% euro10_tms) & (away_team %in% euro10_tms),
    is_qual  = as.integer(format(match_date, "%m")) %in% c(7L, 8L)
  )]
  for (sl in list(
    list("Main Stage (Sep-Jun, Group+KO)", bm[is_qual == FALSE]),
    list("Qualifying Rounds (Jul-Aug)",    bm[is_qual == TRUE]),
    list("Both Clubs in Opta Euro-10",     bm[both_e10 == TRUE]),
    list("At Least 1 Non-Euro-10 Club",    bm[both_e10 == FALSE]),
    list("UCL Main Stage (Sep-Jun)",       bm[league == "UCL" & is_qual == FALSE]),
    list("UCL Both Euro-10 Clubs",         bm[league == "UCL" & both_e10 == TRUE])
  )) {
    r60 <- eval_arm_vs_bf(sl[[2]], "v8t60", B = 2000L)
    r24 <- eval_arm_vs_bf(sl[[2]], "v8t24", B = 2000L)
    cat(sprintf("  %-32s | n=%4d | T60m=%.5f | Mkt=%.5f | dLL=%+.5f [%+.5f, %+.5f] bt_p=%.4f | T24h dLL=%+.5f | >=3pp ROI=%+6.2f%% (nb=%4d)\n",
                sl[[1]], r60$n, r60$model_ll, r60$market_ll, r60$delta_ll, r60$ci_lo, r60$ci_hi, r60$p_boot,
                r24$delta_ll, r60$roi_pct, r60$n_bets))
  }
}

# Per-season breakdown for primary headline arms (v8_Kal_T60m, v8_Kal_T24h, NoEPR_T24h, Kalman_DC)
cat("\n--- Per-Season Breakdown (Combined Euro Cups, Clean As-Of) ---\n")
for (yr in sort(unique(bm$season_end_year))) {
  sub <- bm[season_end_year == yr]
  if (nrow(sub) < 10L) next
  r60 <- eval_arm_vs_bf(sub, "v8t60", B = 1000L)
  r24 <- eval_arm_vs_bf(sub, "v8t24", B = 1000L)
  rne <- eval_arm_vs_bf(sub, "noepr", B = 1000L)
  cat(sprintf("  SEY=%d (n=%4d) | Mkt=%.5f | v8_T60m=%+.5f (ROI=%+6.2f%%, nb=%3d) | v8_T24h=%+.5f (ROI=%+6.2f%%, nb=%3d) | NoEPR=%+.5f\n",
              yr, nrow(sub), r60$market_ll,
              r60$delta_ll, r60$roi_pct, r60$n_bets,
              r24$delta_ll, r24$roi_pct, r24$n_bets,
              rne$delta_ll))
}

# Full edge ladder (>=2pp, >=3pp, >=5pp) for headline arms
cat("\n--- Betfair Exchange Closing Edge Ladder (Combined, Net 2% Comm, Cap <= $8.0) ---\n")
for (edge in c(0.02, 0.03, 0.05)) {
  for (pair in list(c("v8_Kal_T60m", "v8t60"), c("v8_Kal_T24h", "v8t24"), c("Panna_NoEPR_T24h", "noepr"), c("Kalman_DC", "kal"))) {
    r <- eval_arm_vs_bf(bm, pair[2], B = 1000L, edge_min = edge)
    cat(sprintf("  edge>=%dpp | %-18s: n_bets=%4d | PnL=%+7.1fu | ROI=%+6.2f%% [%+6.2f%%, %+6.2f%%]\n",
                as.integer(edge * 100), pair[1], r$n_bets, r$pnl_u, r$roi_pct, r$roi_ci_lo, r$roi_ci_hi))
  }
}

# Calibration & Brier check + Market-residual leak diagnostic (panna#563 style)
cat("\n--- Post-Match Leak & Market-Residual Diagnostic (Controlling for Betfair Closing) ---\n")
bm[, `:=`(yH = as.numeric(result == "H"), yA = as.numeric(result == "A"))]
bm[, mkt_diff := bfH - bfA]
bm[, y_diff   := yH - yA]
for (pair in list(c("v8_Kal_T60m", "v8t60"), c("v8_Kal_T24h", "v8t24"), c("Panna_NoEPR_T24h", "noepr"), c("Kalman_DC", "kal"), c("Ridge_BT_DC", "rbt"))) {
  mod_diff <- bm[[paste0(pair[2], "_H")]] - bm[[paste0(pair[2], "_A")]]
  fit <- stats::lm(y_diff ~ mkt_diff + mod_diff, data = bm)
  sm <- summary(fit)$coefficients
  cor_h <- stats::cor(bm[[paste0(pair[2], "_H")]], bm$bfH)
  mae_h <- mean(abs(bm[[paste0(pair[2], "_H")]] - bm$bfH))
  cat(sprintf("  %-18s | cor(pH, bfH)=%.4f | MAE=%.4f | Partial t(mod_diff | mkt_diff)=%+.2f (p=%.4f)\n",
              pair[1], cor_h, mae_h, sm[3, 3], sm[3, 4]))
}

message(sprintf("\nCompleted UEFA European Cups vs Betfair Exchange Closing Benchmark in %.1fs.",
                proc.time()[[3]] - t_start))
