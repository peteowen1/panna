# eval_v6_football_vs_market.R
# Fast strictly-causal expanding-window OOS benchmark & Market-Residual Diagnostics
# for Pannaverse Football Match Predictions (Model v6 vs current XGBoost vs Closing Odds).
#
# Benchmark ONLY (never a model input): joins 6 seasons of EPL closing & pre-closing
# odds (2021-22..2026-27) from football-data.co.uk (Pinnacle PSCH/D/A + AvgCH/D/A).

suppressPackageStartupMessages({
  library(data.table)
  library(Matrix)
  library(xgboost)
})

pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/pannaverse/panna"
devtools::load_all(pkg_root, quiet = TRUE)
odds_dir <- "C:/dev/fplverse/data/raw/odds/football-data"
cache_dir <- file.path(pkg_root, "data-raw", "cache-predictions-opta")

# 1. Load full Opta match dataset (58,963 matches across all leagues) ----
message("1. Loading 04_match_dataset.rds...")
md <- as.data.table(readRDS(file.path(cache_dir, "04_match_dataset.rds")))
md[, match_date := as.Date(match_date)]
played <- md[match_status == "Played" & !is.na(home_goals) & !is.na(away_goals) & !is.na(outcome_label)]
played[, result := fifelse(home_goals > away_goals, "H", fifelse(home_goals < away_goals, "A", "D"))]
message(sprintf("   Played matches: %d (%s to %s) across %d leagues",
                nrow(played), min(played$match_date), max(played$match_date), uniqueN(played$league)))

# 2. Load 6 seasons of EPL closing odds (Pinnacle + Avg) ----
message("2. Loading football-data.co.uk EPL closing odds (2021-22..2026-27)...")
files <- list.files(odds_dir, pattern = "^E0.*[.]csv$", recursive = TRUE, full.names = TRUE)
odds <- rbindlist(lapply(files, function(f) {
  d <- fread(f, encoding = "UTF-8")
  d[, season_tag := basename(dirname(f))]
  d
}), fill = TRUE)
odds <- odds[!is.na(FTHG)]
odds[, match_date := as.Date(Date, format = "%d/%m/%Y")]

epl <- played[league == "ENG" & match_date >= min(odds$match_date) - 5L]
cand <- merge(
  odds[, .(match_date, fd_home = HomeTeam, fd_away = AwayTeam, hg = FTHG, ag = FTAG)],
  epl[, .(match_date, home_team, away_team, hg = home_goals, ag = away_goals)],
  by = c("match_date", "hg", "ag"), allow.cartesian = TRUE
)
pairs <- rbind(cand[, .(fd = fd_home, opta = home_team)], cand[, .(fd = fd_away, opta = away_team)])
name_map <- pairs[, .N, by = .(fd, opta)][order(fd, -N)][, .SD[1], by = fd]
stopifnot(!anyDuplicated(name_map$opta))

odds <- merge(odds, name_map[, .(HomeTeam = fd, home_team = opta)], by = "HomeTeam", all.x = TRUE)
odds <- merge(odds, name_map[, .(AwayTeam = fd, away_team = opta)], by = "AwayTeam", all.x = TRUE)

devig_mult <- function(h, d, a) {
  s <- 1 / h + 1 / d + 1 / a
  list(1 / h / s, 1 / d / s, 1 / a / s)
}
odds[, c("psH", "psD", "psA") := devig_mult(PSCH, PSCD, PSCA)]
odds[, c("avgH", "avgD", "avgA") := devig_mult(AvgCH, AvgCD, AvgCA)]
odds[, c("preH", "preD", "preA") := devig_mult(AvgH, AvgD, AvgA)]

eval_epl <- merge(
  epl,
  odds[, .(match_date, home_team, away_team, season_tag, FTR,
           PSCH, PSCD, PSCA, AvgCH, AvgCD, AvgCA,
           psH, psD, psA, avgH, avgD, avgA, preH, preD, preA)],
  by = c("match_date", "home_team", "away_team")
)
eval_epl <- eval_epl[FTR == result]
setorder(eval_epl, match_date, match_id)
message(sprintf("   Joined %d EPL matches (%s to %s) | Pinnacle closing: %d | Avg closing: %d",
                nrow(eval_epl), min(eval_epl$match_date), max(eval_epl$match_date),
                sum(!is.na(eval_epl$psH)), sum(!is.na(eval_epl$avgH))))

# Helpers ----
ll3 <- function(res, pH, pD, pA) {
  p <- fifelse(res == "H", pH, fifelse(res == "D", pD, pA))
  -log(pmax(1e-6, pmin(1 - 1e-6, p)))
}
brier3 <- function(res, pH, pD, pA) {
  yH <- as.numeric(res == "H"); yD <- as.numeric(res == "D"); yA <- as.numeric(res == "A")
  (yH - pH)^2 + (yD - pD)^2 + (yA - pA)^2
}

score_table <- function(dt, pH_col, pD_col, pA_col, label, mkt_prefix = "ps") {
  mH <- dt[[paste0(mkt_prefix, "H")]]
  mD <- dt[[paste0(mkt_prefix, "D")]]
  mA <- dt[[paste0(mkt_prefix, "A")]]
  ok <- !is.na(mH) & !is.na(dt[[pH_col]])
  sub <- dt[ok]
  pH <- sub[[pH_col]]; pD <- sub[[pD_col]]; pA <- sub[[pA_col]]
  kH <- mH[ok]; kD <- mD[ok]; kA <- mA[ok]

  ll_m <- ll3(sub$result, pH, pD, pA)
  ll_k <- ll3(sub$result, kH, kD, kA)
  diff <- ll_m - ll_k
  dm <- stats::t.test(diff)
  br_m <- mean(brier3(sub$result, pH, pD, pA))
  br_k <- mean(brier3(sub$result, kH, kD, kA))

  # Optimal 3-way log-pool blend w: log p_b ~ w*log(p_mod) + (1-w)*log(p_mkt)
  # Fit w strictly OOS on seasons <= 2023-24, evaluate on >= 2024-25
  tr <- sub$season_tag <= "2023-24"
  te <- sub$season_tag >= "2024-25"
  blend_str <- ""
  if (sum(tr) > 100 && sum(te) > 100) {
    lp_blend <- function(w, idx) {
      aH <- pmax(1e-6, pH[idx])^w * pmax(1e-6, kH[idx])^(1 - w)
      aD <- pmax(1e-6, pD[idx])^w * pmax(1e-6, kD[idx])^(1 - w)
      aA <- pmax(1e-6, pA[idx])^w * pmax(1e-6, kA[idx])^(1 - w)
      s <- aH + aD + aA
      ll3(sub$result[idx], aH / s, aD / s, aA / s)
    }
    w_opt <- stats::optimize(function(w) mean(lp_blend(w, tr)), c(0, 1))$minimum
    ll_bl <- lp_blend(w_opt, te)
    d_bl <- ll_bl - ll_k[te]
    p_bl <- stats::t.test(d_bl)$p.value
    blend_str <- sprintf(" | OOS Blend(w=%.2f, n=%d): dLL=%+.4f (p=%.3f)", w_opt, sum(te), mean(d_bl), p_bl)
  }

  cat(sprintf(
    "%-28s n=%4d | Mod=%.4f Mkt=%.4f dLL=%+.4f (SE=%.4f, p=%.4f) | Brier %.4f vs %.4f%s\n",
    label, nrow(sub), mean(ll_m), mean(ll_k), mean(diff),
    stats::sd(diff) / sqrt(nrow(sub)), dm$p.value, br_m, br_k, blend_str
  ))
  invisible(list(n = nrow(sub), ll_mod = mean(ll_m), ll_mkt = mean(ll_k), dll = mean(diff), p = dm$p.value))
}

# 3. ARM 1: Strictly-Causal Two-Horizon Ridge xG-Poisson + Dixon-Coles + 2D GH ----
message("\n3. Running Two-Horizon Matrix-Free Ridge xG-Poisson + Dixon-Coles (21-day expanding cutoffs)...")
t0 <- proc.time()[[3]]
d_min <- min(eval_epl$match_date)
d_max <- max(eval_epl$match_date)
win_dates <- seq(d_min, d_max, by = "21 days")

# Pre-allocate Ridge feature columns on eval_epl AND all played matches from 2019+ for hybrid stacking
ridge_epl <- vector("list", length(win_dates))
for (i in seq_along(win_dates)) {
  d0 <- win_dates[i]
  d1 <- if (i < length(win_dates)) win_dates[i + 1L] else d_max + 1L
  sub <- eval_epl[match_date >= d0 & match_date < d1]
  if (nrow(sub) == 0L) next

  fit <- fit_ridge_poisson_strength(
    played, as_of_date = d0 - 1L,
    hl_fast = 90, hl_slow = 450, w_fast = 0.50,
    xg_weight = 0.65, lambda_team = 6.0, window_days = 1460
  )
  tm <- fit$teams
  t2i <- stats::setNames(seq_len(nrow(tm)), tm$team)
  ih <- t2i[sub$home_team]; ia <- t2i[sub$away_team]

  # Conservative prior for newly-promoted / unseen teams (-0.18 att, -0.18 def)
  att_h <- ifelse(is.na(ih), -0.18, tm$att[ih])
  def_h <- ifelse(is.na(ih), -0.18, tm$def[ih])
  att_a <- ifelse(is.na(ia), -0.18, tm$att[ia])
  def_a <- ifelse(is.na(ia), -0.18, tm$def[ia])

  v_unseen <- 1 / fit$lambda_team
  va_h <- ifelse(is.na(ih), v_unseen, tm$att_var[ih])
  vd_h <- ifelse(is.na(ih), v_unseen, tm$def_var[ih])
  va_a <- ifelse(is.na(ia), v_unseen, tm$att_var[ia])
  vd_a <- ifelse(is.na(ia), v_unseen, tm$def_var[ia])

  eff_h <- ifelse(is.na(ih), 0, tm$eff_matches[ih])
  eff_a <- ifelse(is.na(ia), 0, tm$eff_matches[ia])

  lg_int <- unname(fit$leagues[sub$league])
  lg_int[is.na(lg_int)] <- fit$default_league_intercept
  hf <- ifelse(is.finite(sub$home_field), sub$home_field, 1.0)

  log_lh <- lg_int + 0.5 * fit$home_adv * hf + att_h - def_a
  log_la <- lg_int - 0.5 * fit$home_adv * hf + att_a - def_h
  vh <- va_h + vd_a
  va <- va_a + vd_h

  dc <- dixon_coles_probs_gh(log_lh, log_la, var_h = vh, var_a = va,
                             rho_dc = -0.10, sigma_form = 0.14, rho_form = -0.45)

  ridge_epl[[i]] <- data.table(
    match_id = sub$match_id,
    rdc_log_lh = log_lh, rdc_log_la = log_la,
    rdc_vh = vh, rdc_va = va,
    rdc_min_eff = pmin(eff_h, eff_a),
    rdc_pH = dc$prob_H, rdc_pD = dc$prob_D, rdc_pA = dc$prob_A,
    rdc_hg = dc$exp_hg, rdc_ag = dc$exp_ag
  )
}
ridge_dt <- rbindlist(ridge_epl)
eval_epl <- merge(eval_epl, ridge_dt, by = "match_id", all.x = TRUE)
message(sprintf("   Ridge-DC expanding OOS done in %.1fs!", proc.time()[[3]] - t0))

# 4. ARM 2 & 3: Expanding Season-by-Season XGBoost (Current NA->0 vs Native NA + Recency) ----
message("\n4. Running Season-by-Season Expanding OOS XGBoost (Baseline NA->0 vs Parity-Fixed Native NA + Recency)...")
exclude_cols <- c("match_id", "match_date", "match_status", "league", "season",
                  "home_team", "away_team", "home_team_id", "away_team_id",
                  "home_goals", "away_goals", "home_xg", "away_xg",
                  "result", "split", "outcome_label", "competition",
                  "home_npxg", "away_npxg")
all_cols <- names(played)
feature_cols <- setdiff(all_cols[vapply(played, is.numeric, logical(1L))], exclude_cols)

seasons_eval <- sort(unique(eval_epl$season_tag))
xgb_base_list <- list()
xgb_fix_list <- list()

run_xgb_season <- function(tr_df, te_df, zero_fill = TRUE, use_recency = FALSE) {
  tr_m <- rbind(as.data.frame(tr_df), mirror_match_rows(as.data.frame(tr_df)))
  X_tr <- as.matrix(tr_m[, feature_cols, drop = FALSE])
  X_te <- as.matrix(as.data.frame(te_df)[, feature_cols, drop = FALSE])
  te_mir <- mirror_match_rows(as.data.frame(te_df))
  X_te_m <- as.matrix(te_mir[, feature_cols, drop = FALSE])
  if (zero_fill) {
    X_tr[is.na(X_tr)] <- 0
    X_te[is.na(X_te)] <- 0
    X_te_m[is.na(X_te_m)] <- 0
  }
  w_tr <- if (use_recency) {
    d_cut <- max(tr_df$match_date)
    age_y <- pmax(0, as.numeric(d_cut - tr_m$match_date) / 365.25)
    0.5^(age_y / 4.0)
  } else {
    rep(1.0, nrow(tr_m))
  }
  params <- list(
    objective = "multi:softprob", num_class = 3L, eval_metric = "mlogloss",
    max_depth = 4L, eta = 0.03, subsample = 0.8, colsample_bytree = 0.7,
    min_child_weight = 20, lambda = 3.0, alpha = 0.5, nthread = 8L
  )
  dtr <- xgboost::xgb.DMatrix(X_tr, label = tr_m$outcome_label, weight = w_tr)
  m <- xgboost::xgb.train(params, dtr, nrounds = 260L, verbose = 0L)
  p1 <- softprob_matrix(stats::predict(m, xgboost::xgb.DMatrix(X_te)), nrow(X_te))
  p2 <- softprob_matrix(stats::predict(m, xgboost::xgb.DMatrix(X_te_m)), nrow(X_te_m))
  # Symmetrize H <-> A
  cbind(0.5 * (p1[, 1] + p2[, 3]), 0.5 * (p1[, 2] + p2[, 2]), 0.5 * (p1[, 3] + p2[, 1]))
}

t1 <- proc.time()[[3]]
for (st in seasons_eval) {
  te_s <- eval_epl[season_tag == st]
  d_cut <- min(te_s$match_date) - 1L
  tr_s <- played[match_date <= d_cut]
  pb <- run_xgb_season(tr_s, te_s, zero_fill = TRUE, use_recency = FALSE)
  pf <- run_xgb_season(tr_s, te_s, zero_fill = FALSE, use_recency = TRUE)
  xgb_base_list[[st]] <- data.table(match_id = te_s$match_id, xb_pH = pb[, 1], xb_pD = pb[, 2], xb_pA = pb[, 3])
  xgb_fix_list[[st]]  <- data.table(match_id = te_s$match_id, xf_pH = pf[, 1], xf_pD = pf[, 2], xf_pA = pf[, 3])
  message(sprintf("   Season %s (n=%d, train=%d) done", st, nrow(te_s), nrow(tr_s)))
}
message(sprintf("   Expanding XGBoost done in %.1fs!", proc.time()[[3]] - t1))

eval_epl <- merge(eval_epl, rbindlist(xgb_base_list), by = "match_id", all.x = TRUE)
eval_epl <- merge(eval_epl, rbindlist(xgb_fix_list),  by = "match_id", all.x = TRUE)

# 5. ARM 4 & 5: Strictly OOS Dixon-Coles Lineup Fusion (Ridge-xG + EPR/PSR/Elo) + Hybrid ----
# Directly combines Ridge-xG-DC expected goal rates with Panna lineup ratings
# (epr_diff, psr_diff, panna_diff, elo_diff) INSIDE Dixon-Coles physics, fit strictly OOS!
fit_dc_fusion_oos <- function(dt_all) {
  out <- vector("list", length(seasons_eval))
  # Use 2021-22 as initial calibration fold (or fit on prior EPL seasons strictly < st)
  # Even better: fit on ALL prior EPL matches < min(date of season st) via L2-regularized optim
  # Fast 1-point Dixon-Coles for BFGS parameter search (~25x faster than 25-pt GH inside optim!)
  dc_fast <- function(lh_log, la_log, rho_dc = -0.10) {
    lh <- pmin(7.0, pmax(0.05, exp(lh_log))); la <- pmin(7.0, pmax(0.05, exp(la_log)))
    n <- length(lh); g <- 0:7; lf <- lfactorial(g)
    ph <- exp(outer(log(lh), g) - lh - rep(lf, each = n)); ph <- ph / rowSums(ph)
    pa <- exp(outer(log(la), g) - la - rep(lf, each = n)); pa <- pa / rowSums(pa)
    pH <- numeric(n); pD <- numeric(n); pA <- numeric(n)
    for (i in 1:8) {
      pD <- pD + ph[, i] * pa[, i]
      if (i < 8) {
        pH <- pH + ph[, (i + 1):8, drop = FALSE] %*% rep(1, 8 - i) * pa[, i]
        pA <- pA + pa[, (i + 1):8, drop = FALSE] %*% rep(1, 8 - i) * ph[, i]
      }
    }
    # Apply Dixon-Coles delta on (0,0), (1,0), (0,1), (1,1)
    rho_eff <- pmax(-0.9 / pmax(lh * la, 1e-4), pmin(0.9 / pmax(pmax(lh, la), 1e-4), rho_dc))
    d00 <- ph[, 1] * pa[, 1] * (-lh * la * rho_eff)
    d10 <- ph[, 2] * pa[, 1] * (la * rho_eff)
    d01 <- ph[, 1] * pa[, 2] * (lh * rho_eff)
    d11 <- ph[, 2] * pa[, 2] * (-rho_eff)
    pH <- pmax(1e-6, pH + d10); pD <- pmax(1e-6, pD + d00 + d11); pA <- pmax(1e-6, pA + d01)
    s <- pH + pD + pA
    list(prob_H = pH / s, prob_D = pD / s, prob_A = pA / s)
  }

  for (si in seq_along(seasons_eval)) {
    st <- seasons_eval[si]
    te_idx <- which(dt_all$season_tag == st)
    tr_idx <- which(dt_all$season_tag < st)
    if (length(tr_idx) < 200L) {
      pars <- c(0.65, 0.0, 0.15, 0.12, 0.35, -0.10)
    } else {
      tr <- dt_all[tr_idx]
      z_epr  <- ifelse(is.finite(tr$epr_diff), tr$epr_diff, 0)
      z_psr  <- ifelse(is.finite(tr$psr_diff), tr$psr_diff, 0)
      z_elo  <- ifelse(is.finite(tr$elo_diff), tr$elo_diff / 400, 0)
      y_res  <- tr$result
      obj <- function(par) {
        s_rdc <- par[1]; b_ha <- par[2]; b_epr <- par[3]; b_psr <- par[4]; b_elo <- par[5]
        rho_dc <- max(-0.22, min(0.05, par[6]))
        d_lin <- b_epr * z_epr + b_psr * z_psr + b_elo * z_elo
        lh <- s_rdc * tr$rdc_log_lh + (1 - s_rdc) * 0.35 + 0.5 * b_ha + 0.5 * d_lin
        la <- s_rdc * tr$rdc_log_la + (1 - s_rdc) * 0.15 - 0.5 * b_ha - 0.5 * d_lin
        dc <- dc_fast(lh, la, rho_dc = rho_dc)
        mean(ll3(y_res, dc$prob_H, dc$prob_D, dc$prob_A)) +
          0.002 * ((s_rdc - 0.7)^2 + b_ha^2 + b_epr^2 + b_psr^2 + b_elo^2)
      }
      opt <- stats::optim(c(0.65, 0.0, 0.15, 0.12, 0.35, -0.10), obj, method = "BFGS",
                          control = list(maxit = 40))
      pars <- opt$par
    }
    te <- dt_all[te_idx]
    z_epr <- ifelse(is.finite(te$epr_diff), te$epr_diff, 0)
    z_psr <- ifelse(is.finite(te$psr_diff), te$psr_diff, 0)
    z_elo <- ifelse(is.finite(te$elo_diff), te$elo_diff / 400, 0)
    d_lin <- pars[3] * z_epr + pars[4] * z_psr + pars[5] * z_elo
    lh <- pars[1] * te$rdc_log_lh + (1 - pars[1]) * 0.35 + 0.5 * pars[2] + 0.5 * d_lin
    la <- pars[1] * te$rdc_log_la + (1 - pars[1]) * 0.15 - 0.5 * pars[2] - 0.5 * d_lin
    dc <- dixon_coles_probs_gh(lh, la, var_h = te$rdc_vh, var_a = te$rdc_va,
                               rho_dc = max(-0.22, min(0.05, pars[6])),
                               sigma_form = 0.14, rho_form = -0.45)
    out[[si]] <- data.table(match_id = te$match_id, fus_pH = dc$prob_H, fus_pD = dc$prob_D, fus_pA = dc$prob_A)
  }
  rbindlist(out)
}
eval_epl <- merge(eval_epl, fit_dc_fusion_oos(eval_epl), by = "match_id", all.x = TRUE)

lp_mix <- function(w, aH, aD, aA, bH, bD, bA) {
  h <- pmax(1e-6, aH)^w * pmax(1e-6, bH)^(1 - w)
  d <- pmax(1e-6, aD)^w * pmax(1e-6, bD)^(1 - w)
  a <- pmax(1e-6, aA)^w * pmax(1e-6, bA)^(1 - w)
  s <- h + d + a
  list(h / s, d / s, a / s)
}
eval_epl[, c("hyb_pH", "hyb_pD", "hyb_pA") := lp_mix(0.55, fus_pH, fus_pD, fus_pA, xf_pH, xf_pD, xf_pA)]

# 6. Full Diagnostic Report ----
cat("\n==================== EPL 2021-22..2026-27 VS PINNACLE CLOSING ====================\n")
score_table(eval_epl, "xb_pH",  "xb_pD",  "xb_pA",  "1. Baseline XGB (NA->0)", "ps")
score_table(eval_epl, "xf_pH",  "xf_pD",  "xf_pA",  "2. Fixed XGB (Native NA+Rec)", "ps")
score_table(eval_epl, "rdc_pH", "rdc_pD", "rdc_pA", "3. Ridge-xG-DC + 2D GH", "ps")
score_table(eval_epl, "fus_pH", "fus_pD", "fus_pA", "4. Ridge-xG+Lineup DC Fusion", "ps")
score_table(eval_epl, "hyb_pH", "hyb_pD", "hyb_pA", "5. Hybrid 55% Fusion+45%FixXGB", "ps")

cat("\n==================== EPL 2021-22..2026-27 VS AVG CLOSING ====================\n")
score_table(eval_epl, "xb_pH",  "xb_pD",  "xb_pA",  "1. Baseline XGB (NA->0)", "avg")
score_table(eval_epl, "xf_pH",  "xf_pD",  "xf_pA",  "2. Fixed XGB (Native NA+Rec)", "avg")
score_table(eval_epl, "rdc_pH", "rdc_pD", "rdc_pA", "3. Ridge-xG-DC + 2D GH", "avg")
score_table(eval_epl, "fus_pH", "fus_pD", "fus_pA", "4. Ridge-xG+Lineup DC Fusion", "avg")
score_table(eval_epl, "hyb_pH", "hyb_pD", "hyb_pA", "5. Hybrid 55% Fusion+45%FixXGB", "avg")

cat("\n--- Per-Season Breakdown (vs Avg Closing) ---\n")
for (st in seasons_eval) {
  sub <- eval_epl[season_tag == st & !is.na(avgH)]
  cat(sprintf("  %s (n=%3d): BaseXGB=%.4f | FixXGB=%.4f | RidgeDC=%.4f | Fusion=%.4f | Hybrid=%.4f | MktAvg=%.4f\n",
              st, nrow(sub),
              mean(ll3(sub$result, sub$xb_pH, sub$xb_pD, sub$xb_pA)),
              mean(ll3(sub$result, sub$xf_pH, sub$xf_pD, sub$xf_pA)),
              mean(ll3(sub$result, sub$rdc_pH, sub$rdc_pD, sub$rdc_pA)),
              mean(ll3(sub$result, sub$fus_pH, sub$fus_pD, sub$fus_pA)),
              mean(ll3(sub$result, sub$hyb_pH, sub$hyb_pD, sub$hyb_pA)),
              mean(ll3(sub$result, sub$avgH, sub$avgD, sub$avgA))))
}

cat("\n--- Early Season (Aug-Oct) vs Rest of Season (vs Avg Closing) ---\n")
eval_epl[, phase := fifelse(as.integer(format(match_date, "%m")) %in% 8:10, "Early (Aug-Oct)", "Mid/Late (Nov-May)")]
for (ph in c("Early (Aug-Oct)", "Mid/Late (Nov-May)")) {
  sub <- eval_epl[phase == ph & !is.na(avgH)]
  cat(sprintf("  %-18s (n=%4d): BaseXGB=%.4f | RidgeDC=%.4f | Hybrid=%.4f | MktAvg=%.4f\n",
              ph, nrow(sub),
              mean(ll3(sub$result, sub$xb_pH, sub$xb_pD, sub$xb_pA)),
              mean(ll3(sub$result, sub$rdc_pH, sub$rdc_pD, sub$rdc_pA)),
              mean(ll3(sub$result, sub$hyb_pH, sub$hyb_pD, sub$hyb_pA)),
              mean(ll3(sub$result, sub$avgH, sub$avgD, sub$avgA))))
}

cat("\n--- Market-Residual Regression on Home-vs-Away Log-Odds Ratio: log(mH/mA) - log(modH/modA) ---\n")
cand_f <- intersect(c("rdc_log_lh", "rdc_log_la", "elo_diff", "panna_diff", "epr_diff",
                      "psr_diff", "rest_diff", "rdc_min_eff"), names(eval_epl))
reg_dt <- eval_epl[!is.na(avgH), c(cand_f, "avgH", "avgA", "hyb_pH", "hyb_pA"), with = FALSE]
reg_dt[, resid := log(pmax(1e-5, avgH) / pmax(1e-5, avgA)) - log(pmax(1e-5, hyb_pH) / pmax(1e-5, hyb_pA))]
reg_dt <- reg_dt[stats::complete.cases(reg_dt)]
if (nrow(reg_dt) > 100 && length(cand_f) > 0) {
  fit_r <- stats::lm(stats::reformulate(cand_f, response = "resid"), data = reg_dt)
  sm <- summary(fit_r)
  cat(sprintf("  Residual R^2 = %.4f (n=%d)\n", sm$r.squared, nrow(reg_dt)))
  print(round(sm$coefficients, 4))
}

saveRDS(eval_epl, file.path(cache_dir, "eval_v6_epl_oos.rds"))
message("\nSaved eval_v6_epl_oos.rds cleanly!")
