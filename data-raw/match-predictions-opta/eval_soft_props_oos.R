# ==============================================================================
# eval_soft_props_oos.R
# INTERNAL CALIBRATION CHECK (Rolling-10 Baseline, NOT a Market Benchmark) for
# Football Soft Prop Markets:
#   1. Match Total Corners (HC + AC)         -> lines O/U 8.5, 9.5, 10.5, 11.5
#   2. Match Total Cards (HY + AY + HR + AR) -> lines O/U 2.5, 3.5, 4.5, 5.5
#      (with strictly-causal Referee EB from R/referee_officiating.R!)
#   3. Team Shots (HS, AS)                   -> lines O/U 9.5, 11.5, 13.5, 15.5
#   4. Team Shots on Target (HST, AST)       -> lines O/U 2.5, 3.5, 4.5, 5.5
#
# IMPORTANT: NO bookmaker or exchange prop odds are archived locally or scored
# by this script. Every comparison is strictly an internal Rolling-10
# calibration/distributional check (NOT a market benchmark and NOT proof of
# betting edge).
#
# Data: C:/dev/local_odds_cache/football-data/2021-22..2026-27/*.csv
#       (10 European leagues: ENG, ENG2, ESP, GER, ITA, FRA, NED, POR, SCO, TUR)
# Zero Lookahead:
#   - All Kalman states, rolling baselines, league priors, and Referee EB
#     profiles use strictly earlier match dates (< match_date).
#   - Expanding season-by-season walk-forward GLM & Negative-Binomial
#     dispersion estimation across 2023-24..2026-27 (and 2023-24..2025-26).
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table)
})

t0 <- proc.time()[[3]]
pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/pannaverse/panna"
devtools::load_all(pkg_root, quiet = TRUE)
odds_root <- "C:/dev/local_odds_cache/football-data"

message("=== Football Soft Prop Markets Internal Calibration Check vs Rolling-10 (NOT a Market Benchmark) ===")

# ------------------------------------------------------------------------------
# 1. Load all 60 football-data CSVs (10 Euro leagues, 2021-22..2026-27) ----
# ------------------------------------------------------------------------------
LG_MAP <- c(E0 = "ENG", E1 = "ENG2", SP1 = "ESP", D1 = "GER", I1 = "ITA",
            F1 = "FRA", N1 = "NED", P1 = "POR", T1 = "TUR", SC0 = "SCO")

csvs <- list.files(odds_root, pattern = "\\.csv$", recursive = TRUE, full.names = TRUE)
fd <- rbindlist(lapply(csvs, function(fp) {
  x <- tryCatch(fread(fp, encoding = "UTF-8", showProgress = FALSE, fill = TRUE), error = function(e) NULL)
  if (is.null(x) || !all(c("Date", "HomeTeam", "AwayTeam", "FTHG", "FTAG") %in% names(x))) return(NULL)
  code <- sub("_.*$", "", basename(fp))
  if (!(code %in% names(LG_MAP))) return(NULL)
  dt1 <- suppressWarnings(as.Date(x$Date, format = "%d/%m/%Y"))
  bad <- is.na(dt1); if (any(bad)) dt1[bad] <- suppressWarnings(as.Date(x$Date[bad], format = "%d/%m/%y"))
  num <- function(c) if (c %in% names(x)) suppressWarnings(as.numeric(x[[c]])) else rep(NA_real_, nrow(x))
  ref <- if ("Referee" %in% names(x)) normalise_referee_name(x$Referee) else rep("", nrow(x))
  szn_tag <- basename(dirname(fp))
  szn_end <- as.integer(substr(szn_tag, 1L, 4L)) + 1L
  data.table(
    league = unname(LG_MAP[code]), season_tag = szn_tag, season_end_year = szn_end,
    match_date = dt1,
    home_team = paste(unname(LG_MAP[code]), trimws(as.character(x$HomeTeam)), sep = "__"),
    away_team = paste(unname(LG_MAP[code]), trimws(as.character(x$AwayTeam)), sep = "__"),
    referee   = ref,
    HG = num("FTHG"), AG = num("FTAG"),
    HS = num("HS"),   AS = num("AS"),
    HST = num("HST"), AST = num("AST"),
    HF = num("HF"),   AF = num("AF"),
    HC = num("HC"),   AC = num("AC"),
    HY = num("HY"),   AY = num("AY"),
    HR = num("HR"),   AR = num("AR")
  )
}), fill = TRUE)

fd <- fd[!is.na(match_date) & is.finite(HS) & is.finite(AS) & is.finite(HST) & is.finite(AST) &
           is.finite(HC) & is.finite(AC) & is.finite(HY) & is.finite(AY)]
fd[!is.finite(HR), HR := 0]; fd[!is.finite(AR), AR := 0]
fd[!is.finite(HF), HF := NA_real_]; fd[!is.finite(AF), AF := NA_real_]
fd[, `:=`(
  H_cards = HY + HR,
  A_cards = AY + AR,
  tot_corners = HC + AC,
  tot_cards   = HY + AY + HR + AR,
  tot_reds    = HR + AR,
  tot_fouls   = HF + AF,
  booking_pts = 10.0 * (HY + AY) + 25.0 * (HR + AR),
  tot_shots   = HS + AS,
  tot_sot     = HST + AST
)]
setorder(fd, match_date, league, home_team, away_team)
fd[, match_idx := seq_len(.N)]

message(sprintf("Loaded %d matches with complete Shots/SoT/Corners/Cards across %d Euro leagues (%s to %s)",
                nrow(fd), uniqueN(fd$league), min(fd$match_date), max(fd$match_date)))
message(sprintf("  OOS 2023-24..2025-26: n=%d | OOS 2023-24..2026-27: n=%d | UK Referee populated (OOS 23-27): n=%d",
                sum(fd$season_end_year %in% 2024:2026),
                sum(fd$season_end_year >= 2024L),
                sum(fd$season_end_year >= 2024L & nzchar(fd$referee))))

# ------------------------------------------------------------------------------
# 2. Strictly-Causal Rolling-Mean Baseline + Opponent-Adjusted Adaptive Kalman
#    Filter (Date-Batched so same-day matches NEVER leak into each other!)
# ------------------------------------------------------------------------------
compute_prop_features <- function(dt, col_h, col_a,
                                  R_obs = 0.20, q_day = 0.000012, q_match = 0.00015,
                                  q_season = 0.006, p0 = 0.06, szn_decay = 0.10,
                                  kappa_cusum = 1.5, roll_w = 10L) {
  n <- nrow(dt)
  tms <- unique(c(dt$home_team, dt$away_team))
  nt <- length(tms)
  lgs <- unique(dt$league)
  nl <- length(lgs)
  hi <- match(dt$home_team, tms)
  ai <- match(dt$away_team, tms)
  li <- match(dt$league, lgs)
  days <- as.integer(dt$match_date)
  szn  <- as.integer(dt$season_end_year)

  vh <- as.numeric(dt[[col_h]])
  va <- as.numeric(dt[[col_a]])
  yh <- log1p(pmax(0, vh))
  ya <- log1p(pmax(0, va))

  # Kalman latent states (for & against on log1p scale; higher `ag` = allows more!)
  att <- numeric(nt); ag <- numeric(nt)
  Pa  <- rep(p0, nt); Pd <- rep(p0, nt)
  cusum_a <- numeric(nt); cusum_d <- numeric(nt)
  last_day <- rep(NA_integer_, nt); last_szn <- rep(NA_integer_, nt)

  # Causal league baselines (raw count & log1p)
  lg_sum_h <- numeric(nl); lg_sum_a <- numeric(nl); lg_n <- numeric(nl)
  lg_y_h   <- numeric(nl); lg_y_a   <- numeric(nl)
  glob_h <- mean(vh[1:min(500L, n)], na.rm = TRUE) # only used as tiny fallback if lg_n==0 on day 1
  glob_a <- mean(va[1:min(500L, n)], na.rm = TRUE)
  # Actually use strictly prior-free constant prior on day 1 (zero lookahead!)
  prior_raw <- if (col_h == "HC") 5.0 else if (col_h == "H_cards") 2.0 else if (col_h == "HS") 12.0 else if (col_h == "HST") 4.2 else if (col_h == "HF") 11.5 else 1.35
  prior_y   <- log1p(prior_raw)

  # Rolling-window circular buffers per team (strictly prior matches)
  rb_for <- matrix(NA_real_, nrow = nt, ncol = roll_w)
  rb_ag  <- matrix(NA_real_, nrow = nt, ncol = roll_w)
  rb_cnt <- integer(nt)
  rb_pos <- integer(nt)

  # Pre-match outputs
  out_lg_h <- numeric(n); out_lg_a <- numeric(n)
  out_roll_h <- numeric(n); out_roll_a <- numeric(n)
  out_kal_yh <- numeric(n); out_kal_ya <- numeric(n)
  out_kal_h_for <- numeric(n); out_kal_a_for <- numeric(n)
  out_kal_h_ag  <- numeric(n); out_kal_a_ag  <- numeric(n)
  out_kal_uncert <- numeric(n)

  # Process strictly date-by-date to guarantee ZERO same-day leakage
  u_days <- unique(days)
  idx_by_day <- split(seq_len(n), days)

  for (dk in as.character(u_days)) {
    idxs <- idx_by_day[[dk]]
    di <- days[idxs[1L]]

    # A. Predict & emit pre-match features for ALL matches on date `di` BEFORE any updates on `di`
    for (i in idxs) {
      h <- hi[i]; a <- ai[i]; l <- li[i]; si <- szn[i]

      # Shrunk causal league means (strictly < di)
      w0 <- 15.0
      mu_raw_h <- (lg_sum_h[l] + w0 * prior_raw) / (lg_n[l] + w0)
      mu_raw_a <- (lg_sum_a[l] + w0 * prior_raw) / (lg_n[l] + w0)
      mu_y_h   <- (lg_y_h[l]   + w0 * prior_y)   / (lg_n[l] + w0)
      mu_y_a   <- (lg_y_a[l]   + w0 * prior_y)   / (lg_n[l] + w0)

      out_lg_h[i] <- mu_raw_h
      out_lg_a[i] <- mu_raw_a

      # Rolling mean baseline (10-match lagged mean, shrunk to league avg for early matches)
      ch <- min(rb_cnt[h], roll_w); ca <- min(rb_cnt[a], roll_w)
      h_for_r <- if (ch > 0L) (sum(rb_for[h, seq_len(ch)]) + 3.0 * mu_raw_h) / (ch + 3.0) else mu_raw_h
      h_ag_r  <- if (ch > 0L) (sum(rb_ag[h,  seq_len(ch)]) + 3.0 * mu_raw_a) / (ch + 3.0) else mu_raw_a
      a_for_r <- if (ca > 0L) (sum(rb_for[a, seq_len(ca)]) + 3.0 * mu_raw_a) / (ca + 3.0) else mu_raw_a
      a_ag_r  <- if (ca > 0L) (sum(rb_ag[a,  seq_len(ca)]) + 3.0 * mu_raw_h) / (ca + 3.0) else mu_raw_h
      # Matchup rolling expectation (with HFA adjustment via league home/away ratio)
      hfa_r <- mu_raw_h / max(0.2, 0.5 * (mu_raw_h + mu_raw_a))
      afa_r <- mu_raw_a / max(0.2, 0.5 * (mu_raw_h + mu_raw_a))
      out_roll_h[i] <- 0.5 * (h_for_r + a_ag_r) * hfa_r
      out_roll_a[i] <- 0.5 * (a_for_r + h_ag_r) * afa_r

      # Kalman predict-step (temporary prior state before update)
      get_prior <- function(tm) {
        ld <- last_day[tm]
        at_p <- att[tm]; ag_p <- ag[tm]; Pa_p <- Pa[tm]; Pd_p <- Pd[tm]
        if (!is.na(ld)) {
          dt_d <- max(0L, min(180L, di - ld))
          new_szn <- (!is.na(last_szn[tm]) && si != last_szn[tm]) || (dt_d >= 45L)
          ma <- min(5.0, 1.0 + kappa_cusum * (cusum_a[tm]^2))
          md <- min(5.0, 1.0 + kappa_cusum * (cusum_d[tm]^2))
          if (new_szn) {
            at_p <- at_p * (1.0 - szn_decay)
            ag_p <- ag_p * (1.0 - szn_decay)
          }
          Pa_p <- min(0.25, Pa_p + (q_day * dt_d + q_match) * ma + (if (new_szn) q_season else 0.0))
          Pd_p <- min(0.25, Pd_p + (q_day * dt_d + q_match) * md + (if (new_szn) q_season else 0.0))
        }
        c(at_p, ag_p, Pa_p, Pd_p)
      }
      ph <- get_prior(h); pa <- get_prior(a)
      out_kal_h_for[i] <- ph[1]; out_kal_h_ag[i] <- ph[2]
      out_kal_a_for[i] <- pa[1]; out_kal_a_ag[i] <- pa[2]
      out_kal_yh[i] <- mu_y_h + ph[1] + pa[2]
      out_kal_ya[i] <- mu_y_a + pa[1] + ph[2]
      out_kal_uncert[i] <- sqrt(ph[3] + ph[4] + pa[3] + pa[4])
    }

    # B. Post-match updates for date `di`
    for (i in idxs) {
      if (!is.finite(vh[i]) || !is.finite(va[i])) next
      h <- hi[i]; a <- ai[i]; l <- li[i]; si <- szn[i]

      # Apply predict step permanently to states
      for (tm in c(h, a)) {
        ld <- last_day[tm]
        if (!is.na(ld)) {
          dt_d <- max(0L, min(180L, di - ld))
          new_szn <- (!is.na(last_szn[tm]) && si != last_szn[tm]) || (dt_d >= 45L)
          ma <- min(5.0, 1.0 + kappa_cusum * (cusum_a[tm]^2))
          md <- min(5.0, 1.0 + kappa_cusum * (cusum_d[tm]^2))
          if (new_szn) {
            att[tm] <- att[tm] * (1.0 - szn_decay)
            ag[tm]  <- ag[tm]  * (1.0 - szn_decay)
            cusum_a[tm] <- cusum_a[tm] * 0.5
            cusum_d[tm] <- cusum_d[tm] * 0.5
          }
          Pa[tm] <- min(0.25, Pa[tm] + (q_day * dt_d + q_match) * ma + (if (new_szn) q_season else 0.0))
          Pd[tm] <- min(0.25, Pd[tm] + (q_day * dt_d + q_match) * md + (if (new_szn) q_season else 0.0))
        }
      }

      w0 <- 15.0
      mu_y_h <- (lg_y_h[l] + w0 * prior_y) / (lg_n[l] + w0)
      mu_y_a <- (lg_y_a[l] + w0 * prior_y) / (lg_n[l] + w0)

      # Home stat measurement update: yh = mu_y_h + att[h] + ag[a]
      v_h <- (yh[i] - mu_y_h) - (att[h] + ag[a])
      S_h <- Pa[h] + Pd[a] + R_obs
      Kah <- Pa[h] / S_h; Kda <- Pd[a] / S_h
      att[h] <- att[h] + Kah * v_h; ag[a] <- ag[a] + Kda * v_h
      Pa[h]  <- (1.0 - Kah) * Pa[h]; Pd[a] <- (1.0 - Kda) * Pd[a]

      # Away stat measurement update: ya = mu_y_a + att[a] + ag[h]
      v_a <- (ya[i] - mu_y_a) - (att[a] + ag[h])
      S_a <- Pa[a] + Pd[h] + R_obs
      Kaa <- Pa[a] / S_a; Kdh <- Pd[h] / S_a
      att[a] <- att[a] + Kaa * v_a; ag[h] <- ag[h] + Kdh * v_a
      Pa[a]  <- (1.0 - Kaa) * Pa[a]; Pd[h] <- (1.0 - Kdh) * Pd[h]

      # Update adaptive surprise trackers
      zh_s <- max(-3.5, min(3.5, v_h / sqrt(S_h)))
      za_s <- max(-3.5, min(3.5, v_a / sqrt(S_a)))
      cusum_a[h] <- 0.78 * cusum_a[h] + 0.22 * zh_s
      cusum_d[a] <- 0.78 * cusum_d[a] + 0.22 * zh_s
      cusum_a[a] <- 0.78 * cusum_a[a] + 0.22 * za_s
      cusum_d[h] <- 0.78 * cusum_d[h] + 0.22 * za_s

      # Update rolling buffers
      rb_cnt[h] <- rb_cnt[h] + 1L; rb_pos[h] <- (rb_pos[h] %% roll_w) + 1L
      rb_for[h, rb_pos[h]] <- vh[i]; rb_ag[h, rb_pos[h]] <- va[i]
      rb_cnt[a] <- rb_cnt[a] + 1L; rb_pos[a] <- (rb_pos[a] %% roll_w) + 1L
      rb_for[a, rb_pos[a]] <- va[i]; rb_ag[a, rb_pos[a]] <- vh[i]

      # Update league accumulators
      lg_sum_h[l] <- lg_sum_h[l] + vh[i]; lg_sum_a[l] <- lg_sum_a[l] + va[i]
      lg_y_h[l]   <- lg_y_h[l]   + yh[i]; lg_y_a[l]   <- lg_y_a[l]   + ya[i]
      lg_n[l]     <- lg_n[l] + 1.0

      last_day[h] <- di; last_day[a] <- di
      last_szn[h] <- si; last_szn[a] <- si
    }
  }

  list(
    lg_h = out_lg_h, lg_a = out_lg_a,
    roll_h = out_roll_h, roll_a = out_roll_a,
    kal_yh = out_kal_yh, kal_ya = out_kal_ya,
    kal_h_for = out_kal_h_for, kal_a_for = out_kal_a_for,
    kal_h_ag  = out_kal_h_ag,  kal_a_ag  = out_kal_a_ag,
    kal_u = out_kal_uncert
  )
}

message("Computing strictly-causal Online Adaptive Kalman + Rolling features for Corners, Cards, Fouls, Shots, SoT, Goals...")
f_cor <- compute_prop_features(fd, "HC",      "AC",      R_obs = 0.22, q_day = 0.000010, q_match = 0.00012, q_season = 0.005)
f_crd <- compute_prop_features(fd, "H_cards", "A_cards", R_obs = 0.30, q_day = 0.000008, q_match = 0.00010, q_season = 0.005)
f_fls <- compute_prop_features(fd, "HF",      "AF",      R_obs = 0.12, q_day = 0.000008, q_match = 0.00010, q_season = 0.004)
f_sht <- compute_prop_features(fd, "HS",      "AS",      R_obs = 0.14, q_day = 0.000010, q_match = 0.00012, q_season = 0.006)
f_sot <- compute_prop_features(fd, "HST",     "AST",     R_obs = 0.22, q_day = 0.000010, q_match = 0.00012, q_season = 0.006)
f_gls <- compute_prop_features(fd, "HG",      "AG",      R_obs = 0.28, q_day = 0.000008, q_match = 0.00010, q_season = 0.005)

# Causal Referee Empirical-Bayes profiles (exact R/referee_officiating.R formula, strictly < match_date!)
compute_causal_ref_eb <- function(dt, n0_cards = 15.0) {
  n <- nrow(dt)
  lgs <- unique(dt$league); nl <- length(lgs); li <- match(dt$league, lgs)
  refs <- unique(dt$referee[nzchar(dt$referee)]); nr <- length(refs)
  ri <- match(dt$referee, refs) # NA when empty
  days <- as.integer(dt$match_date)

  lg_c_sum <- numeric(nl); lg_f_sum <- numeric(nl); lg_n <- numeric(nl); lg_fn <- numeric(nl)
  ref_c_dev <- numeric(nr); ref_f_dev <- numeric(nr); ref_n <- integer(nr)

  out_rc <- numeric(n); out_rf <- numeric(n); out_rn <- integer(n); out_lg_c <- numeric(n)
  idx_by_day <- split(seq_len(n), days)
  for (dk in names(idx_by_day)) {
    idxs <- idx_by_day[[dk]]
    # Emit strictly prior to date dk
    for (i in idxs) {
      l <- li[i]; r <- ri[i]
      out_lg_c[i] <- (lg_c_sum[l] + 15.0 * 4.0) / (lg_n[l] + 15.0)
      if (!is.na(r) && ref_n[r] > 0L) {
        out_rc[i] <- ref_c_dev[r] / (ref_n[r] + n0_cards)
        out_rf[i] <- ref_f_dev[r] / (ref_n[r] + n0_cards)
        out_rn[i] <- ref_n[r]
      }
    }
    # Update after date dk
    for (i in idxs) {
      l <- li[i]; r <- ri[i]
      lg_c_cur <- if (lg_n[l] > 0) lg_c_sum[l] / lg_n[l] else 4.0
      lg_f_cur <- if (lg_fn[l] > 0) lg_f_sum[l] / lg_fn[l] else 23.0
      if (!is.na(r)) {
        ref_n[r] <- ref_n[r] + 1L
        ref_c_dev[r] <- ref_c_dev[r] + (dt$tot_cards[i] - lg_c_cur)
        if (is.finite(dt$tot_fouls[i])) ref_f_dev[r] <- ref_f_dev[r] + (dt$tot_fouls[i] - lg_f_cur)
      }
      lg_c_sum[l] <- lg_c_sum[l] + dt$tot_cards[i]; lg_n[l] <- lg_n[l] + 1.0
      if (is.finite(dt$tot_fouls[i])) { lg_f_sum[l] <- lg_f_sum[l] + dt$tot_fouls[i]; lg_fn[l] <- lg_fn[l] + 1.0 }
    }
  }
  list(ref_cards_delta = out_rc, ref_fouls_delta = out_rf, ref_n = out_rn, lg_cards = out_lg_c)
}

ref_eb <- compute_causal_ref_eb(fd, n0_cards = 15.0)

# Attach all strictly-causal predictors onto fd
fd[, `:=`(
  # Corners
  cor_lg_tot   = f_cor$lg_h + f_cor$lg_a,
  cor_roll_tot = f_cor$roll_h + f_cor$roll_a,
  cor_kal_h    = expm1(pmax(0.1, f_cor$kal_yh)),
  cor_kal_a    = expm1(pmax(0.1, f_cor$kal_ya)),
  cor_kal_tot  = expm1(pmax(0.1, f_cor$kal_yh)) + expm1(pmax(0.1, f_cor$kal_ya)),
  cor_kal_u    = f_cor$kal_u,
  # Cards + Fouls + Ref EB
  crd_lg_tot   = ref_eb$lg_cards,
  crd_roll_tot = f_crd$roll_h + f_crd$roll_a,
  crd_roll_h   = f_crd$roll_h,
  crd_roll_a   = f_crd$roll_a,
  fls_roll_h   = f_fls$roll_h,
  fls_roll_a   = f_fls$roll_a,
  crd_kal_tot  = expm1(pmax(0.1, f_crd$kal_yh)) + expm1(pmax(0.1, f_crd$kal_ya)),
  fls_kal_tot  = expm1(pmax(0.1, f_fls$kal_yh)) + expm1(pmax(0.1, f_fls$kal_ya)),
  ref_cards_delta = ref_eb$ref_cards_delta,
  ref_fouls_delta = ref_eb$ref_fouls_delta,
  ref_n        = ref_eb$ref_n,
  has_ref      = nzchar(referee),
  # Shots & SoT
  sht_lg_h = f_sht$lg_h, sht_lg_a = f_sht$lg_a,
  sht_roll_h = f_sht$roll_h, sht_roll_a = f_sht$roll_a,
  sht_kal_h  = expm1(pmax(0.1, f_sht$kal_yh)), sht_kal_a = expm1(pmax(0.1, f_sht$kal_ya)),
  sot_lg_h = f_sot$lg_h, sot_lg_a = f_sot$lg_a,
  sot_roll_h = f_sot$roll_h, sot_roll_a = f_sot$roll_a,
  sot_kal_h  = expm1(pmax(0.1, f_sot$kal_yh)), sot_kal_a = expm1(pmax(0.1, f_sot$kal_ya)),
  # Purely causal Goals/Shots dominance gap (no bookmaker odds!)
  gls_dom_h = (f_gls$kal_h_for - f_gls$kal_h_ag) - (f_gls$kal_a_for - f_gls$kal_a_ag),
  sht_dom_h = (f_sht$kal_h_for - f_sht$kal_h_ag) - (f_sht$kal_a_for - f_sht$kal_a_ag)
)]
fd[, `:=`(
  gls_dom_abs = abs(gls_dom_h),
  sht_kal_tot = sht_kal_h + sht_kal_a,
  sot_kal_tot = sot_kal_h + sot_kal_a
)]

# ------------------------------------------------------------------------------
# 3. Helper: Expanding-Season Negative Binomial MLE Dispersion & Evaluation ----
# ------------------------------------------------------------------------------
fit_nb_size <- function(y, mu) {
  mu <- pmax(0.2, mu)
  # Profile MLE for Negative Binomial size parameter k (Var = mu + mu^2 / k)
  opt <- stats::optimize(function(log_k) {
    k <- exp(log_k)
    -mean(stats::dnbinom(y, size = k, mu = mu, log = TRUE))
  }, interval = c(log(1.5), log(500.0)))
  exp(opt$minimum)
}

ll_bin <- function(y, p) {
  p <- pmin(1 - 1e-6, pmax(1e-6, p))
  -(y * log(p) + (1 - y) * log(1 - p))
}

eval_prop_market <- function(y, mu_roll, mu_kal, size_roll, size_kal, lines, title,
                             mu_extra = NULL, size_extra = NULL, extra_lbl = NULL) {
  mu_roll <- pmax(0.25, mu_roll)
  mu_kal  <- pmax(0.25, mu_kal)

  nll_rp <- -stats::dpois(y, lambda = mu_roll, log = TRUE)
  nll_rn <- -stats::dnbinom(y, size = size_roll, mu = mu_roll, log = TRUE)
  nll_kp <- -stats::dpois(y, lambda = mu_kal, log = TRUE)
  nll_kn <- -stats::dnbinom(y, size = size_kal, mu = mu_kal, log = TRUE)

  rmse_r <- sqrt(mean((y - mu_roll)^2))
  rmse_k <- sqrt(mean((y - mu_kal)^2))
  bias_r <- mean(mu_roll - y)
  bias_k <- mean(mu_kal - y)
  var_ratio <- stats::var(y) / mean(y)

  cat(sprintf("\n================ %s (OOS n=%d | Mean=%.2f, Var/Mean=%.2f) ================\n",
              title, length(y), mean(y), var_ratio))
  cat(sprintf("  %-26s | RMSE=%.4f (Bias=%+.3f) | Pois NLL=%.5f | NB NLL=%.5f (size=%.1f)\n",
              "Rolling-10 Baseline", rmse_r, bias_r, mean(nll_rp), mean(nll_rn), median(size_roll)))
  cat(sprintf("  %-26s | RMSE=%.4f (Bias=%+.3f) | Pois NLL=%.5f | NB NLL=%.5f (size=%.1f)\n",
              "Kalman-Smoothed GLM", rmse_k, bias_k, mean(nll_kp), mean(nll_kn), median(size_kal)))
  d_nb <- nll_kn - nll_rn
  d_p_vs_nb <- nll_kn - nll_kp
  cat(sprintf("  [Paired Lift] Kal-NB vs Roll-Pois=%+.5f (t=%+.2f, p=%.4g) | Kal-NB vs Roll-NB=%+.5f (t=%+.2f, p=%.4g) | NB vs Pois=%+.5f (t=%+.2f)\n",
              mean(nll_kn - nll_rp), stats::t.test(nll_kn - nll_rp)$statistic, stats::t.test(nll_kn - nll_rp)$p.value,
              mean(d_nb), stats::t.test(d_nb)$statistic, stats::t.test(d_nb)$p.value,
              mean(d_p_vs_nb), stats::t.test(d_p_vs_nb)$statistic))

  if (!is.null(mu_extra)) {
    mu_extra <- pmax(0.25, mu_extra)
    nll_ep <- -stats::dpois(y, lambda = mu_extra, log = TRUE)
    nll_en <- -stats::dnbinom(y, size = size_extra, mu = mu_extra, log = TRUE)
    cat(sprintf("  %-26s | RMSE=%.4f (Bias=%+.3f) | Pois NLL=%.5f | NB NLL=%.5f (size=%.1f) | vs Kal-NB=%+.5f (t=%+.2f, p=%.4g)\n",
                extra_lbl, sqrt(mean((y - mu_extra)^2)), mean(mu_extra - y),
                mean(nll_ep), mean(nll_en), median(size_extra),
                mean(nll_en - nll_kn), stats::t.test(nll_en - nll_kn)$statistic, stats::t.test(nll_en - nll_kn)$p.value))
  }

  # Sportsbet / PointsBet binary O/U line calibration table
  cat("  Sportsbet/PointsBet Line Calibration (OOS):\n")
  cat("    Line  | Actual% | Roll-Pois LL (CalErr) | Kal-Pois LL (CalErr) | Kal-NB LL (CalErr)  | dLL(KalNB-RollPois) | ECE-10\n")
  mu_use <- if (!is.null(mu_extra)) mu_extra else mu_kal
  sz_use <- if (!is.null(size_extra)) size_extra else size_kal
  for (ln in lines) {
    yb <- as.integer(y > ln)
    p_rp <- 1.0 - stats::ppois(floor(ln), lambda = mu_roll)
    p_kp <- 1.0 - stats::ppois(floor(ln), lambda = mu_use)
    p_kn <- 1.0 - stats::pnbinom(floor(ln), size = sz_use, mu = mu_use)

    ll_rp <- ll_bin(yb, p_rp); ll_kp <- ll_bin(yb, p_kp); ll_kn <- ll_bin(yb, p_kn)
    # 10-bin Expected Calibration Error (ECE)
    brks <- unique(quantile(p_kn, probs = seq(0, 1, 0.1)))
    if (length(brks) >= 3L) {
      bins <- cut(p_kn, breaks = brks, include.lowest = TRUE)
      ece <- sum(tapply(seq_along(yb), bins, function(ii) (length(ii) / length(yb)) * abs(mean(yb[ii]) - mean(p_kn[ii]))))
    } else {
      ece <- abs(mean(yb) - mean(p_kn))
    }
    cat(sprintf("    >%4.1f |  %5.2f%% | %.5f (%+5.2fpp)      | %.5f (%+5.2fpp)     | %.5f (%+5.2fpp)   | %+.5f (p=%.4f)    | %.2fpp\n",
                ln, 100 * mean(yb),
                mean(ll_rp), 100 * (mean(p_rp) - mean(yb)),
                mean(ll_kp), 100 * (mean(p_kp) - mean(yb)),
                mean(ll_kn), 100 * (mean(p_kn) - mean(yb)),
                mean(ll_kn - ll_rp), stats::t.test(ll_kn - ll_rp)$p.value,
                100 * ece))
  }
}

# ------------------------------------------------------------------------------
# 4. Walk-Forward Expanding OOS Fitting (2023-24..2026-27) for all 4 Prop Markets
# ------------------------------------------------------------------------------
oos_years <- sort(unique(fd$season_end_year[fd$season_end_year >= 2024L]))

# --- 4A. Match Total Corners ---
cor_oos <- rbindlist(lapply(oos_years, function(yr) {
  tr <- fd[season_end_year < yr]; te <- fd[season_end_year == yr]
  # Calibrate Rolling-10 linear map & Kalman log-link GLM strictly on training seasons
  m_roll <- stats::glm(tot_corners ~ cor_roll_tot, data = tr, family = poisson())
  m_kal  <- stats::glm(tot_corners ~ log(pmax(1, cor_kal_tot)) + log(pmax(1, cor_lg_tot)) +
                         log(pmax(1, sht_kal_tot)) + gls_dom_abs + cor_roll_tot,
                       data = tr, family = poisson())
  mu_r_tr <- predict(m_roll, newdata = tr, type = "response")
  mu_k_tr <- predict(m_kal,  newdata = tr, type = "response")
  sz_r <- fit_nb_size(tr$tot_corners, mu_r_tr)
  sz_k <- fit_nb_size(tr$tot_corners, mu_k_tr)

  data.table(
    season_end_year = te$season_end_year, league = te$league, y = te$tot_corners,
    mu_raw_roll = te$cor_roll_tot,
    mu_roll = predict(m_roll, newdata = te, type = "response"),
    mu_kal  = predict(m_kal,  newdata = te, type = "response"),
    sz_roll = sz_r, sz_kal = sz_k
  )
}))

eval_prop_market(cor_oos$y, cor_oos$mu_raw_roll, cor_oos$mu_kal,
                 cor_oos$sz_roll, cor_oos$sz_kal,
                 lines = c(8.5, 9.5, 10.5, 11.5),
                 title = "PROP 1: MATCH TOTAL CORNERS (Euro-10, 2023-24..2026-27)")
cor_2426 <- cor_oos[season_end_year %in% 2024:2026]
cat(sprintf("  [Strict 2023-26 3-Season Slice, n=%d]: Roll-Pois NLL=%.5f (RMSE=%.4f) -> Kal-NB NLL=%.5f (RMSE=%.4f, dNLL=%+.5f)\n",
            nrow(cor_2426),
            mean(-dpois(cor_2426$y, pmax(0.25, cor_2426$mu_raw_roll), log = TRUE)),
            sqrt(mean((cor_2426$y - cor_2426$mu_raw_roll)^2)),
            mean(-dnbinom(cor_2426$y, size = cor_2426$sz_kal, mu = pmax(0.25, cor_2426$mu_kal), log = TRUE)),
            sqrt(mean((cor_2426$y - cor_2426$mu_kal)^2)),
            mean(-dnbinom(cor_2426$y, size = cor_2426$sz_kal, mu = pmax(0.25, cor_2426$mu_kal), log = TRUE) -
                 (-dpois(cor_2426$y, pmax(0.25, cor_2426$mu_raw_roll), log = TRUE)))))

# --- 4B. Match Total Cards (All Euro-10 + UK Referee EB slice!) ---
crd_oos <- rbindlist(lapply(oos_years, function(yr) {
  tr <- fd[season_end_year < yr]; te <- fd[season_end_year == yr]
  # Without Referee EB
  m_kal <- stats::glm(tot_cards ~ log(pmax(0.5, crd_kal_tot)) + log(pmax(0.5, crd_lg_tot)) +
                        log(pmax(5, fls_kal_tot)) + gls_dom_abs,
                      data = tr, family = poisson())
  # With strictly-causal Referee EB (from R/referee_officiating.R formula)
  m_ref <- stats::glm(tot_cards ~ log(pmax(0.5, crd_kal_tot)) + log(pmax(0.5, crd_lg_tot)) +
                        log(pmax(5, fls_kal_tot)) + gls_dom_abs + ref_cards_delta + ref_fouls_delta,
                      data = tr, family = poisson())
  sz_r <- fit_nb_size(tr$tot_cards, pmax(0.5, tr$crd_roll_tot))
  sz_k <- fit_nb_size(tr$tot_cards, predict(m_kal, newdata = tr, type = "response"))
  sz_e <- fit_nb_size(tr$tot_cards, predict(m_ref, newdata = tr, type = "response"))

  # Direct check of exported production helper price_football_cards_and_penalties() from R/referee_officiating.R
  pr_pkg <- price_football_cards_and_penalties(
    league_cards    = te$crd_lg_tot,
    home_team_cards = te$crd_roll_h,
    away_team_cards = te$crd_roll_a,
    home_team_fouls = te$fls_roll_h,
    away_team_fouls = te$fls_roll_a,
    ref_cards_delta = te$ref_cards_delta,
    ref_fouls_delta = te$ref_fouls_delta,
    cards_line      = 3.5
  )

  data.table(
    season_end_year = te$season_end_year, league = te$league, has_ref = te$has_ref, ref_n = te$ref_n,
    y = te$tot_cards,
    mu_raw_roll = te$crd_roll_tot,
    mu_kal = predict(m_kal, newdata = te, type = "response"),
    mu_ref = predict(m_ref, newdata = te, type = "response"),
    mu_pkg = pr_pkg$exp_total_cards,
    sz_roll = sz_r, sz_kal = sz_k, sz_ref = sz_e
  )
}))

eval_prop_market(crd_oos$y, crd_oos$mu_raw_roll, crd_oos$mu_kal,
                 crd_oos$sz_roll, crd_oos$sz_kal,
                 lines = c(2.5, 3.5, 4.5, 5.5),
                 title = "PROP 2A: MATCH TOTAL CARDS — ALL EURO-10 (2023-24..2026-27)",
                 mu_extra = crd_oos$mu_ref, size_extra = crd_oos$sz_ref, extra_lbl = "Kalman GLM + Ref EB")

crd_uk <- crd_oos[has_ref == TRUE]
eval_prop_market(crd_uk$y, crd_uk$mu_raw_roll, crd_uk$mu_kal,
                 crd_uk$sz_roll, crd_uk$sz_kal,
                 lines = c(2.5, 3.5, 4.5, 5.5),
                 title = "PROP 2B: MATCH TOTAL CARDS — UK REFEREE SLICE (ENG/ENG2/SCO, Ref EB Active)",
                 mu_extra = crd_uk$mu_ref, size_extra = crd_uk$sz_ref, extra_lbl = "Kalman GLM + Ref EB")

# Production R/referee_officiating.R direct audit on UK slice
cat(sprintf("  [R/referee_officiating.R Direct Audit, UK n=%d] exp_total_cards RMSE=%.4f (Bias=%+.3f) | NB(size=33.1) NLL=%.5f | O/U 3.5 LL=%.5f\n",
            nrow(crd_uk),
            sqrt(mean((crd_uk$y - crd_uk$mu_pkg)^2)), mean(crd_uk$mu_pkg - crd_uk$y),
            mean(-dnbinom(crd_uk$y, size = 33.1, mu = pmax(0.5, crd_uk$mu_pkg), log = TRUE)),
            mean(ll_bin(as.integer(crd_uk$y > 3.5), 1 - pnbinom(3, size = 33.1, mu = pmax(0.5, crd_uk$mu_pkg))))))

# --- 4C. Team Shots (Home & Away stacked: 2x matches!) ---
sht_long <- rbind(
  fd[, .(season_end_year, league, is_home = 1L, y = HS, roll_mu = sht_roll_h, lg_mu = sht_lg_h,
         kal_mu = sht_kal_h, cor_mu = cor_kal_h, dom = gls_dom_h, sdom = sht_dom_h)],
  fd[, .(season_end_year, league, is_home = 0L, y = AS, roll_mu = sht_roll_a, lg_mu = sht_lg_a,
         kal_mu = sht_kal_a, cor_mu = cor_kal_a, dom = -gls_dom_h, sdom = -sht_dom_h)]
)
sht_oos <- rbindlist(lapply(oos_years, function(yr) {
  tr <- sht_long[season_end_year < yr]; te <- sht_long[season_end_year == yr]
  m_kal <- stats::glm(y ~ log(pmax(1, kal_mu)) + log(pmax(1, lg_mu)) + log(pmax(0.5, cor_mu)) +
                        dom + sdom + is_home + roll_mu,
                      data = tr, family = poisson())
  sz_r <- fit_nb_size(tr$y, pmax(1, tr$roll_mu))
  sz_k <- fit_nb_size(tr$y, predict(m_kal, newdata = tr, type = "response"))
  data.table(
    season_end_year = te$season_end_year, league = te$league, is_home = te$is_home, y = te$y,
    mu_roll = te$roll_mu,
    mu_kal  = predict(m_kal, newdata = te, type = "response"),
    sz_roll = sz_r, sz_kal = sz_k
  )
}))
eval_prop_market(sht_oos$y, sht_oos$mu_roll, sht_oos$mu_kal,
                 sht_oos$sz_roll, sht_oos$sz_kal,
                 lines = c(9.5, 11.5, 13.5, 15.5),
                 title = "PROP 3: TEAM SHOTS (Home+Away Stacked, Euro-10, 2023-24..2026-27)")

# --- 4D. Team Shots on Target (Home & Away stacked: 2x matches!) ---
sot_long <- rbind(
  fd[, .(season_end_year, league, is_home = 1L, y = HST, roll_mu = sot_roll_h, lg_mu = sot_lg_h,
         kal_mu = sot_kal_h, sht_mu = sht_kal_h, dom = gls_dom_h, sdom = sht_dom_h)],
  fd[, .(season_end_year, league, is_home = 0L, y = AST, roll_mu = sot_roll_a, lg_mu = sot_lg_a,
         kal_mu = sot_kal_a, sht_mu = sht_kal_a, dom = -gls_dom_h, sdom = -sht_dom_h)]
)
sot_oos <- rbindlist(lapply(oos_years, function(yr) {
  tr <- sot_long[season_end_year < yr]; te <- sot_long[season_end_year == yr]
  m_kal <- stats::glm(y ~ log(pmax(0.3, kal_mu)) + log(pmax(0.3, lg_mu)) + log(pmax(1, sht_mu)) +
                        dom + sdom + is_home + roll_mu,
                      data = tr, family = poisson())
  sz_r <- fit_nb_size(tr$y, pmax(0.3, tr$roll_mu))
  sz_k <- fit_nb_size(tr$y, predict(m_kal, newdata = tr, type = "response"))
  data.table(
    season_end_year = te$season_end_year, league = te$league, is_home = te$is_home, y = te$y,
    mu_roll = te$roll_mu,
    mu_kal  = predict(m_kal, newdata = te, type = "response"),
    sz_roll = sz_r, sz_kal = sz_k
  )
}))
eval_prop_market(sot_oos$y, sot_oos$mu_roll, sot_oos$mu_kal,
                 sot_oos$sz_roll, sot_oos$sz_kal,
                 lines = c(2.5, 3.5, 4.5, 5.5),
                 title = "PROP 4: TEAM SHOTS ON TARGET (Home+Away Stacked, Euro-10, 2023-24..2026-27)")

# ------------------------------------------------------------------------------
# 5. Per-League Calibration Audit Summary (Max Line Calibration Error & NB Size)
# ------------------------------------------------------------------------------
cat("\n================ PER-LEAGUE SOFT PROP CALIBRATION SUMMARY (2023-24..2026-27) ================\n")
lg_sum <- merge(
  cor_oos[, .(n_matches = .N, cor_mean = round(mean(y), 2), cor_pred = round(mean(mu_kal), 2),
              cor_o95_err_pp = round(100 * (mean(1 - pnbinom(9, size = sz_kal, mu = mu_kal)) - mean(y > 9.5)), 2)), by = league],
  crd_oos[, .(crd_mean = round(mean(y), 2), crd_pred = round(mean(mu_ref), 2),
              crd_o35_err_pp = round(100 * (mean(1 - pnbinom(3, size = sz_ref, mu = mu_ref)) - mean(y > 3.5)), 2)), by = league],
  by = "league"
)
lg_sum <- merge(lg_sum,
  sht_oos[, .(sht_mean = round(mean(y), 2), sht_pred = round(mean(mu_kal), 2),
              sht_o115_err_pp = round(100 * (mean(1 - pnbinom(11, size = sz_kal, mu = mu_kal)) - mean(y > 11.5)), 2)), by = league],
  by = "league"
)
lg_sum <- merge(lg_sum,
  sot_oos[, .(sot_mean = round(mean(y), 2), sot_pred = round(mean(mu_kal), 2),
              sot_o35_err_pp = round(100 * (mean(1 - pnbinom(3, size = sz_kal, mu = mu_kal)) - mean(y > 3.5)), 2)), by = league],
  by = "league"
)
print(lg_sum[order(-n_matches)])

cat("\n[Internal Calibration Check Only - NOT a Market Benchmark]\n")
cat("  Corner / Card / Shot / SoT bookmaker or Betfair odds are NOT archived in\n")
cat("  C:/dev/local_odds_cache/betfair/ (only MATCH_ODDS, ASIAN_HANDICAP, OVER_UNDER_25, BTTS).\n")
cat("  All comparisons above are strictly vs an internal Rolling-10 baseline to check\n")
cat("  distributional calibration; market competitiveness is NOT established.\n")
message(sprintf("\nCompleted eval_soft_props_oos.R in %.1fs", proc.time()[[3]] - t0))
