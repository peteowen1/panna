# eval_v7_football_creative.R
# Round 2 Pannaverse Football v7:
#   1. Warm-started expanding Ridge-xG-DC computed across ALL 58,963 played matches
#      so XGBoost learns jointly from Lineup EPR/PSR + Opponent-Adjusted Ridge-xG-DC.
#   2. Creative strictly-causal football features:
#      - Finishing-luck mean-reversion: lagged EWMA(goals_for - xg_for)
#      - GK/defensive-luck mean-reversion: lagged EWMA(xg_against - goals_against)
#      - Cross-competition fixture congestion: exact rest_days, short_rest <= 3d, m14
#      - Newly-promoted / league-transition shock indicator (< 10 matches in league past 400d)
#   3. Pipeline speedup: warm-started PCG Ridge + tree_method="hist" single-stage XGBoost.
#   4. Strict OOS benchmark against 6 seasons of EPL Pinnacle closing odds (n=1,720).

suppressPackageStartupMessages({
  library(data.table)
  library(Matrix)
  library(xgboost)
})

pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/pannaverse/panna"
devtools::load_all(pkg_root, quiet = TRUE)
odds_dir <- "C:/dev/fplverse/data/raw/odds/football-data"
cache_dir <- file.path(pkg_root, "data-raw", "cache-predictions-opta")
ridge_cache <- file.path(cache_dir, "ridge_dc_all_played_v7.rds")

t_all <- proc.time()[[3]]
message("=== Round 2 Pannaverse Football v7 Evaluation ===")

# 1. Load played matches & join 6 seasons of EPL Pinnacle/Avg closing odds ----
md <- as.data.table(readRDS(file.path(cache_dir, "04_match_dataset.rds")))
md[, match_date := as.Date(match_date)]
played <- md[match_status == "Played" & !is.na(home_goals) & !is.na(away_goals) & !is.na(outcome_label)]
played[, result := fifelse(home_goals > away_goals, "H", fifelse(home_goals < away_goals, "A", "D"))]
setorder(played, match_date, match_id)

files <- list.files(odds_dir, pattern = "^E0.*[.]csv$", recursive = TRUE, full.names = TRUE)
odds <- rbindlist(lapply(files, function(f) {
  d <- fread(f, encoding = "UTF-8")
  d[, season_tag := basename(dirname(f))]
  d
}), fill = TRUE)
odds <- odds[!is.na(FTHG)]
odds[, match_date := as.Date(Date, format = "%d/%m/%Y")]

epl_all <- played[league == "ENG" & match_date >= min(odds$match_date) - 5L]
cand <- merge(
  odds[, .(match_date, fd_home = HomeTeam, fd_away = AwayTeam, hg = FTHG, ag = FTAG)],
  epl_all[, .(match_date, home_team, away_team, hg = home_goals, ag = away_goals)],
  by = c("match_date", "hg", "ag"), allow.cartesian = TRUE
)
pairs <- rbind(cand[, .(fd = fd_home, opta = home_team)], cand[, .(fd = fd_away, opta = away_team)])
name_map <- pairs[, .N, by = .(fd, opta)][order(fd, -N)][, .SD[1], by = fd]
odds <- merge(odds, name_map[, .(HomeTeam = fd, home_team = opta)], by = "HomeTeam", all.x = TRUE)
odds <- merge(odds, name_map[, .(AwayTeam = fd, away_team = opta)], by = "AwayTeam", all.x = TRUE)

devig_mult <- function(h, d, a) {
  s <- 1 / h + 1 / d + 1 / a
  list(1 / h / s, 1 / d / s, 1 / a / s)
}
odds[, c("psH", "psD", "psA") := devig_mult(PSCH, PSCD, PSCA)]
odds[, c("avgH", "avgD", "avgA") := devig_mult(AvgCH, AvgCD, AvgCA)]

eval_keys <- merge(
  epl_all[, .(match_id, match_date, home_team, away_team, result)],
  odds[, .(match_date, home_team, away_team, season_tag, FTR,
           PSCH, PSCD, PSCA, AvgCH, AvgCD, AvgCA, psH, psD, psA, avgH, avgD, avgA)],
  by = c("match_date", "home_team", "away_team")
)[FTR == result]
eval_keys[, FTR := NULL]
setorder(eval_keys, match_date, match_id)
message(sprintf("Loaded %d played matches | Eval EPL=%d (Pinnacle=%d)",
                nrow(played), nrow(eval_keys), sum(!is.na(eval_keys$psH))))

# 2. Warm-Started Expanding Ridge-xG-DC across ALL played matches (2015-2027) ----
if (file.exists(ridge_cache)) {
  message("Loading cached Ridge-xG-DC features across all matches...")
  rdc_all <- readRDS(ridge_cache)
} else {
  message("Computing warm-started 21-day expanding Ridge-xG-DC across ALL played matches (2015+)...")
  t0 <- proc.time()[[3]]
  target_m <- played[match_date >= as.Date("2015-08-01")]
  d_min <- min(target_m$match_date)
  d_max <- max(target_m$match_date)
  cutoffs <- seq(d_min, d_max, by = "21 days")

  out_list <- vector("list", length(cutoffs))
  prev_fit <- NULL
  for (i in seq_along(cutoffs)) {
    d0 <- cutoffs[i]
    d1 <- if (i < length(cutoffs)) cutoffs[i + 1L] else d_max + 1L
    sub <- target_m[match_date >= d0 & match_date < d1]
    if (nrow(sub) == 0L) next

    fit <- fit_ridge_poisson_strength(
      played, as_of_date = d0 - 1L,
      hl_fast = 90, hl_slow = 450, w_fast = 0.50,
      xg_weight = 0.65, lambda_team = 6.0, window_days = 1460,
      prev_fit = prev_fit
    )
    if (nrow(fit$teams) == 0L) next
    prev_fit <- fit

    tm <- fit$teams
    t2i <- stats::setNames(seq_len(nrow(tm)), tm$team)
    ih <- t2i[sub$home_team]; ia <- t2i[sub$away_team]

    att_h <- ifelse(is.na(ih), -0.18, tm$att[ih])
    def_h <- ifelse(is.na(ih), -0.18, tm$def[ih])
    att_a <- ifelse(is.na(ia), -0.18, tm$att[ia])
    def_a <- ifelse(is.na(ia), -0.18, tm$def[ia])
    fa_h  <- ifelse(is.na(ih), 0.0, tm$att_fast_delta[ih])
    fd_h  <- ifelse(is.na(ih), 0.0, tm$def_fast_delta[ih])
    fa_a  <- ifelse(is.na(ia), 0.0, tm$att_fast_delta[ia])
    fd_a  <- ifelse(is.na(ia), 0.0, tm$def_fast_delta[ia])

    v_unseen <- 1 / fit$lambda_team
    va_h <- ifelse(is.na(ih), v_unseen, tm$att_var[ih])
    vd_h <- ifelse(is.na(ih), v_unseen, tm$def_var[ih])
    va_a <- ifelse(is.na(ia), v_unseen, tm$att_var[ia])
    vd_a <- ifelse(is.na(ia), v_unseen, tm$def_var[ia])
    eff_h <- ifelse(is.na(ih), 0.0, tm$eff_matches[ih])
    eff_a <- ifelse(is.na(ia), 0.0, tm$eff_matches[ia])

    lg_int <- unname(fit$leagues[sub$league])
    lg_int[is.na(lg_int)] <- fit$default_league_intercept
    hf <- ifelse(is.finite(sub$home_field), sub$home_field, 1.0)

    log_lh <- lg_int + 0.5 * fit$home_adv * hf + att_h - def_a
    log_la <- lg_int - 0.5 * fit$home_adv * hf + att_a - def_h
    vh <- va_h + vd_a
    va <- va_a + vd_h

    dc <- dixon_coles_probs_gh(log_lh, log_la, var_h = vh, var_a = va,
                               rho_dc = -0.10, sigma_form = 0.14, rho_form = -0.45)

    out_list[[i]] <- data.table(
      match_id = sub$match_id,
      home_rdc_log_lam = log_lh,
      away_rdc_log_lam = log_la,
      rdc_log_lam_diff = log_lh - log_la,
      rdc_log_lam_sum  = log_lh + log_la,
      home_rdc_var = vh,
      away_rdc_var = va,
      rdc_var_sum  = vh + va,
      home_rdc_fast_att = fa_h,
      away_rdc_fast_att = fa_a,
      home_rdc_fast_def = fd_h,
      away_rdc_fast_def = fd_a,
      rdc_fast_diff = (fa_h + fd_h) - (fa_a + fd_a),
      home_rdc_prob = dc$prob_H,
      away_rdc_prob = dc$prob_A,
      rdc_draw_prob = dc$prob_D,
      rdc_prob_diff = dc$prob_H - dc$prob_A,
      rdc_min_eff   = pmin(eff_h, eff_a)
    )
  }
  rdc_all <- rbindlist(out_list)
  saveRDS(rdc_all, ridge_cache)
  message(sprintf("   Warm-started Ridge-xG-DC computed for %d matches across %d cutoffs in %.1fs!",
                  nrow(rdc_all), length(cutoffs), proc.time()[[3]] - t0))
}

# 3. Creative Strictly-Causal Football Features (vectorized data.table, ~1s) ----
message("Building creative strictly-causal football features (finishing luck, congestion, promotion)...")
t_cf <- proc.time()[[3]]

# Long team-match table ordered strictly by (team, match_date, match_id)
tm_long <- rbind(
  played[, .(match_id, match_date, league, team = home_team, is_home = 1L,
             gf = as.numeric(home_goals), ga = as.numeric(away_goals),
             xgf = as.numeric(home_xg), xga = as.numeric(away_xg))],
  played[, .(match_id, match_date, league, team = away_team, is_home = 0L,
             gf = as.numeric(away_goals), ga = as.numeric(home_goals),
             xgf = as.numeric(away_xg), xga = as.numeric(home_xg))]
)
setorder(tm_long, team, match_date, match_id)

# Compute strictly LAGGED per-team state via fast C-level / vectorized pass
tm_long[, `:=`(
  fin_res = fifelse(is.finite(xgf) & is.finite(gf), gf - xgf, NA_real_),
  gk_res  = fifelse(is.finite(xga) & is.finite(ga), xga - ga, NA_real_)
)]

# Fast strictly-causal rolling state per team
ewma_lag <- function(x, alpha = 0.16) {
  n <- length(x)
  out <- rep(NA_real_, n)
  acc <- 0.0
  cnt <- 0L
  for (k in seq_len(n)) {
    if (cnt >= 3L) out[k] <- acc
    v <- x[k]
    if (!is.na(v)) {
      cnt <- cnt + 1L
      a <- if (cnt < 6L) 1 / cnt else alpha
      acc <- if (cnt == 1L) v else (1 - a) * acc + a * v
    }
  }
  out
}

count_recent_days <- function(dates, window) {
  d <- as.integer(dates)
  n <- length(d)
  out <- integer(n)
  j <- 1L
  for (i in seq_len(n)) {
    di <- d[i]
    while (j < i && (di - d[j]) > window) j <- j + 1L
    # strictly earlier dates (same-day matches impossible for a team, but safeguard < di)
    k <- i - 1L
    while (k >= j && d[k] >= di) k <- k - 1L
    out[i] <- max(0L, k - j + 1L)
  }
  out
}

tm_long[, `:=`(
  rest_days = pmin(21, pmax(1, as.numeric(match_date - shift(match_date, 1L)))),
  m14       = count_recent_days(match_date, 14L),
  fin_luck  = ewma_lag(fin_res, 0.16),
  gk_luck   = ewma_lag(gk_res, 0.16)
), by = team]

# Same-league matches in previous 400 days -> newly-promoted / league-transition shock
tm_long[, lg_m400 := count_recent_days(match_date, 400L), by = .(team, league)]
tm_long[, short_rest := as.numeric(!is.na(rest_days) & rest_days <= 3.5)]
tm_long[, promoted := as.numeric(lg_m400 < 10L)]

h_cf <- tm_long[is_home == 1L, .(
  match_id,
  home_rest_days = rest_days, home_short_rest = short_rest, home_m14 = as.numeric(m14),
  home_fin_luck = fin_luck, home_gk_luck = gk_luck, home_promoted = promoted
)]
a_cf <- tm_long[is_home == 0L, .(
  match_id,
  away_rest_days = rest_days, away_short_rest = short_rest, away_m14 = as.numeric(m14),
  away_fin_luck = fin_luck, away_gk_luck = gk_luck, away_promoted = promoted
)]

played <- merge(played, rdc_all, by = "match_id", all.x = TRUE)
played <- merge(played, h_cf, by = "match_id", all.x = TRUE)
played <- merge(played, a_cf, by = "match_id", all.x = TRUE)
played[, `:=`(
  rest_days_diff  = home_rest_days - away_rest_days,
  short_rest_diff = home_short_rest - away_short_rest,
  m14_diff        = home_m14 - away_m14,
  fin_luck_diff   = home_fin_luck - away_fin_luck,
  gk_luck_diff    = home_gk_luck - away_gk_luck,
  promoted_diff   = home_promoted - away_promoted,
  # Also interaction: Ridge-DC vs Elo disagreement
  rdc_vs_elo_diff = rdc_log_lam_diff - (home_elo - away_elo) / 400.0
)]
message(sprintf("Creative features built in %.2fs!", proc.time()[[3]] - t_cf))

# Define feature sets (exact match to mirror_match_rows naming!)
exclude_cols <- c("match_id", "match_date", "match_status", "league", "season",
                  "home_team", "away_team", "home_team_id", "away_team_id",
                  "home_goals", "away_goals", "home_xg", "away_xg",
                  "result", "split", "outcome_label", "competition",
                  "home_npxg", "away_npxg")
rdc_cols <- c("home_rdc_log_lam", "away_rdc_log_lam", "rdc_log_lam_diff", "rdc_log_lam_sum",
              "home_rdc_var", "away_rdc_var", "rdc_var_sum",
              "home_rdc_fast_att", "away_rdc_fast_att", "home_rdc_fast_def", "away_rdc_fast_def",
              "rdc_fast_diff", "home_rdc_prob", "away_rdc_prob", "rdc_draw_prob",
              "rdc_prob_diff", "rdc_min_eff", "rdc_vs_elo_diff")
creative_cols <- c("home_rest_days", "away_rest_days", "rest_days_diff",
                   "home_short_rest", "away_short_rest", "short_rest_diff",
                   "home_m14", "away_m14", "m14_diff",
                   "home_fin_luck", "away_fin_luck", "fin_luck_diff",
                   "home_gk_luck", "away_gk_luck", "gk_luck_diff",
                   "home_promoted", "away_promoted", "promoted_diff")

all_num <- names(played)[vapply(played, is.numeric, logical(1L))]
base_cols <- setdiff(all_num, c(exclude_cols, rdc_cols, creative_cols))

# Evaluation dataset (EPL 6 seasons joined with Pinnacle/Avg)
eval_epl <- merge(eval_keys, played[, !c("match_date", "home_team", "away_team", "result")],
                  by = "match_id", all.x = TRUE)
setorder(eval_epl, match_date, match_id)
seasons_eval <- sort(unique(eval_epl$season_tag))

# 4. Expanding Season-by-Season XGBoost Runner (tree_method="hist" + native NA + recency) ----
run_xgb_arm <- function(fcols, label, nrounds = 260L, hl_years = 4.0) {
  t0 <- proc.time()[[3]]
  preds_list <- list()
  for (st in seasons_eval) {
    te_s <- eval_epl[season_tag == st]
    d_cut <- min(te_s$match_date) - 1L
    tr_s <- played[match_date <= d_cut]

    tr_m <- rbind(as.data.frame(tr_s), mirror_match_rows(as.data.frame(tr_s)))
    X_tr <- as.matrix(tr_m[, fcols, drop = FALSE])
    X_te <- as.matrix(as.data.frame(te_s)[, fcols, drop = FALSE])
    te_mir <- mirror_match_rows(as.data.frame(te_s))
    X_te_m <- as.matrix(te_mir[, fcols, drop = FALSE])

    age_y <- pmax(0, as.numeric(d_cut - tr_m$match_date) / 365.25)
    w_tr <- 0.5^(age_y / hl_years)

    params <- list(
      objective = "multi:softprob", num_class = 3L, eval_metric = "mlogloss",
      tree_method = "hist",
      max_depth = 4L, eta = 0.03, subsample = 0.8, colsample_bytree = 0.7,
      min_child_weight = 25, lambda = 4.0, alpha = 0.5, nthread = 8L
    )
    dtr <- xgboost::xgb.DMatrix(X_tr, label = tr_m$outcome_label, weight = w_tr)
    m <- xgboost::xgb.train(params, dtr, nrounds = nrounds, verbose = 0L)
    p1 <- softprob_matrix(stats::predict(m, xgboost::xgb.DMatrix(X_te)), nrow(X_te))
    p2 <- softprob_matrix(stats::predict(m, xgboost::xgb.DMatrix(X_te_m)), nrow(X_te_m))
    # Exact symmetry: H <-> A
    pH <- 0.5 * (p1[, 1] + p2[, 3])
    pD <- 0.5 * (p1[, 2] + p2[, 2])
    pA <- 0.5 * (p1[, 3] + p2[, 1])
    preds_list[[st]] <- data.table(match_id = te_s$match_id, pH = pH, pD = pD, pA = pA)
  }
  dt_p <- rbindlist(preds_list)
  message(sprintf("   [%s] 6-season expanding XGBoost (n_feat=%d) done in %.1fs!",
                  label, length(fcols), proc.time()[[3]] - t0))
  dt_p
}

message("\nRunning ablation ladder (all strictly expanding season-by-season, tree_method='hist'):")
p_a0 <- run_xgb_arm(base_cols, "A0_Base_v6_RegXGB")
p_a1 <- run_xgb_arm(c(base_cols, rdc_cols), "A1_Plus_RidgeDC")
p_a2 <- run_xgb_arm(c(base_cols, creative_cols), "A2_Plus_Creative")
p_a3 <- run_xgb_arm(c(base_cols, rdc_cols, creative_cols), "A3_Full_v7_XGB")

setnames(p_a0, c("pH", "pD", "pA"), c("a0_H", "a0_D", "a0_A"))
setnames(p_a1, c("pH", "pD", "pA"), c("a1_H", "a1_D", "a1_A"))
setnames(p_a2, c("pH", "pD", "pA"), c("a2_H", "a2_D", "a2_A"))
setnames(p_a3, c("pH", "pD", "pA"), c("a3_H", "a3_D", "a3_A"))

eval_epl <- merge(eval_epl, p_a0, by = "match_id")
eval_epl <- merge(eval_epl, p_a1, by = "match_id")
eval_epl <- merge(eval_epl, p_a2, by = "match_id")
eval_epl <- merge(eval_epl, p_a3, by = "match_id")

# Strictly OOS log-pool blend: A3_Full_v7_XGB + Standalone Ridge-xG-DC
ll3 <- function(res, pH, pD, pA) {
  p <- fifelse(res == "H", pH, fifelse(res == "D", pD, pA))
  -log(pmax(1e-6, pmin(1 - 1e-6, p)))
}

blend_list <- list()
for (i in seq_along(seasons_eval)) {
  st <- seasons_eval[i]
  te <- eval_epl[season_tag == st]
  tr <- eval_epl[season_tag < st]
  if (nrow(tr) < 250L) {
    w_rdc <- 0.25
  } else {
    obj <- function(w) {
      h <- pmax(1e-6, tr$a3_H)^(1 - w) * pmax(1e-6, tr$home_rdc_prob)^w
      d <- pmax(1e-6, tr$a3_D)^(1 - w) * pmax(1e-6, tr$rdc_draw_prob)^w
      a <- pmax(1e-6, tr$a3_A)^(1 - w) * pmax(1e-6, tr$away_rdc_prob)^w
      s <- h + d + a
      mean(ll3(tr$result, h / s, d / s, a / s))
    }
    w_rdc <- stats::optimize(obj, c(0, 0.6))$minimum
  }
  h <- pmax(1e-6, te$a3_H)^(1 - w_rdc) * pmax(1e-6, te$home_rdc_prob)^w_rdc
  d <- pmax(1e-6, te$a3_D)^(1 - w_rdc) * pmax(1e-6, te$rdc_draw_prob)^w_rdc
  a <- pmax(1e-6, te$a3_A)^(1 - w_rdc) * pmax(1e-6, te$away_rdc_prob)^w_rdc
  s <- h + d + a
  blend_list[[st]] <- data.table(match_id = te$match_id, a4_H = h / s, a4_D = d / s, a4_A = a / s, w_rdc = w_rdc)
}
eval_epl <- merge(eval_epl, rbindlist(blend_list), by = "match_id")

# 5. Scoring & Model-Validation Diagnostics ----
score_arm <- function(dt, pre, label) {
  ps <- dt[!is.na(psH)]
  ll_m <- ll3(ps$result, ps[[paste0(pre, "_H")]], ps[[paste0(pre, "_D")]], ps[[paste0(pre, "_A")]])
  ll_0 <- ll3(ps$result, ps$a0_H, ps$a0_D, ps$a0_A)
  ll_k <- ll3(ps$result, ps$psH, ps$psD, ps$psA)
  d0 <- ll_m - ll_0
  dk <- ll_m - ll_k
  p_vs0 <- if (sd(d0) > 1e-12) stats::t.test(d0)$p.value else 1.0
  p_vsk <- stats::t.test(dk)$p.value

  # Strictly OOS blend with Pinnacle (fit w on <= 2023-24, eval on >= 2024-25)
  tr <- ps$season_tag <= "2023-24"
  te <- ps$season_tag >= "2024-25"
  lp <- function(w, idx) {
    h <- pmax(1e-6, ps[[paste0(pre, "_H")]][idx])^w * pmax(1e-6, ps$psH[idx])^(1 - w)
    d <- pmax(1e-6, ps[[paste0(pre, "_D")]][idx])^w * pmax(1e-6, ps$psD[idx])^(1 - w)
    a <- pmax(1e-6, ps[[paste0(pre, "_A")]][idx])^w * pmax(1e-6, ps$psA[idx])^(1 - w)
    s <- h + d + a
    ll3(ps$result[idx], h / s, d / s, a / s)
  }
  w_opt <- stats::optimize(function(w) mean(lp(w, tr)), c(0, 1))$minimum
  d_bl <- lp(w_opt, te) - ll_k[te]
  p_bl <- stats::t.test(d_bl)$p.value

  cat(sprintf(
    "%-24s | PS LL=%.5f (dBase=%+.5f p=%.4f | vs PS=%+.5f p=%.4f) | OOS Blend(w=%.2f, n=%d): %+.5f (p=%.4f)\n",
    label, mean(ll_m), mean(d0), p_vs0, mean(dk), p_vsk, w_opt, sum(te), mean(d_bl), p_bl
  ))
}

cat("\n================ EPL 2021-22..2026-27 vs Pinnacle Closing (n=", sum(!is.na(eval_epl$psH)), ") ================\n", sep = "")
# Add standalone rdc columns with _H/_D/_A naming for score_arm
eval_epl[, `:=`(rdc_H = home_rdc_prob, rdc_D = rdc_draw_prob, rdc_A = away_rdc_prob)]
score_arm(eval_epl, "rdc", "Standalone Ridge-xG-DC")
score_arm(eval_epl, "a0",  "A0_Base_v6_RegXGB")
score_arm(eval_epl, "a1",  "A1_Plus_RidgeDC_in_XGB")
score_arm(eval_epl, "a2",  "A2_Plus_Creative_Only")
score_arm(eval_epl, "a3",  "A3_Full_v7_XGB")
score_arm(eval_epl, "a4",  "A4_v7_Hybrid_OOS")

# Per-season check (model-validation!)
cat("\n--- Per-Season Check (Pinnacle Slice) ---\n")
ps <- eval_epl[!is.na(psH)]
for (st in seasons_eval) {
  g <- ps[season_tag == st]
  if (nrow(g) == 0L) next
  l0 <- mean(ll3(g$result, g$a0_H, g$a0_D, g$a0_A))
  l1 <- mean(ll3(g$result, g$a1_H, g$a1_D, g$a1_A))
  l3 <- mean(ll3(g$result, g$a3_H, g$a3_D, g$a3_A))
  l4 <- mean(ll3(g$result, g$a4_H, g$a4_D, g$a4_A))
  lk <- mean(ll3(g$result, g$psH, g$psD, g$psA))
  cat(sprintf("  %s (n=%3d): Base=%.4f | +RDC=%.4f | Full_v7=%.4f | Hyb_v7=%.4f (dBase=%+.4f) | PS=%.4f\n",
              st, nrow(g), l0, l1, l3, l4, l4 - l0, lk))
}

# Cuts: Early vs Mid/Late, Promoted vs Established, Avg Closing slice (includes 2026-27!)
cat("\n--- Diagnostic Cuts (All EPL Avg Closing, n=", sum(!is.na(eval_epl$avgH)), ") ---\n", sep = "")
av <- eval_epl[!is.na(avgH)]
av[, month_num := as.integer(format(match_date, "%m"))]
cuts <- list(
  "Early Season (Aug-Oct)" = av[month_num %in% 8:10],
  "Mid/Late (Nov-May)"     = av[!(month_num %in% 8:10)],
  "Involves Promoted Team" = av[home_promoted == 1 | away_promoted == 1],
  "Established Clubs Only" = av[home_promoted == 0 & away_promoted == 0],
  "2026-27 Cold Start"     = av[season_tag == "2026-27"]
)
for (nm in names(cuts)) {
  g <- cuts[[nm]]
  if (nrow(g) < 30L) next
  l0 <- mean(ll3(g$result, g$a0_H, g$a0_D, g$a0_A))
  l3 <- mean(ll3(g$result, g$a3_H, g$a3_D, g$a3_A))
  l4 <- mean(ll3(g$result, g$a4_H, g$a4_D, g$a4_A))
  lk <- mean(ll3(g$result, g$avgH, g$avgD, g$avgA))
  cat(sprintf("  %-24s (n=%4d): Base=%.4f | Full_v7=%.4f | Hyb_v7=%.4f (dBase=%+.4f) | AvgMkt=%.4f\n",
              nm, nrow(g), l0, l3, l4, l4 - l0, lk))
}

# Market-Residual Regression against Pinnacle closing (home-win log-odds residual)
cat("\n--- Market-Residual Regression: logit(psH) - logit(a4_H) ---\n")
lgt <- function(p) qlogis(pmax(1e-5, pmin(1 - 1e-5, p)))
resid <- lgt(ps$psH) - lgt(ps$a4_H)
for (col in c("rdc_log_lam_diff", "rdc_fast_diff", "fin_luck_diff", "gk_luck_diff",
              "rest_days_diff", "short_rest_diff", "m14_diff", "promoted_diff",
              "rdc_vs_elo_diff", "home_elo")) {
  if (!(col %in% names(ps))) next
  x <- ps[[col]]
  ok <- is.finite(x) & is.finite(resid)
  if (sum(ok) < 100L || sd(x[ok]) < 1e-9) next
  ct <- stats::cor.test(x[ok], resid[ok])
  cat(sprintf("  %-18s: r=%+.4f, t=%+6.2f (p=%.4f)\n", col, ct$estimate, ct$statistic, ct$p.value))
}

# Capped <= 8.0 Pinnacle ROI across all 3 outcomes (H, D, A)
cat("\n--- Pinnacle Closing Edge Ladder (3-way, max_odds <= 8.0) ---\n")
for (edge in c(0.02, 0.03, 0.05)) {
  for (pair in list(c("Base_v6", "a0"), c("Full_v7", "a3"), c("Hyb_v7", "a4"))) {
    lbl <- pair[1]; pre <- pair[2]
    pM <- cbind(ps[[paste0(pre, "_H")]], ps[[paste0(pre, "_D")]], ps[[paste0(pre, "_A")]])
    pK <- cbind(ps$psH, ps$psD, ps$psA)
    od <- cbind(ps$PSCH, ps$PSCD, ps$PSCA)
    yy <- cbind(ps$result == "H", ps$result == "D", ps$result == "A")
    bet <- (pM - pK >= edge) & (od <= 8.0)
    pnl <- ifelse(bet, ifelse(yy, od - 1.0, -1.0), 0.0)
    nb <- sum(bet)
    cat(sprintf("  edge>=%dpp | %-8s: n=%4d, PnL=%+6.1fu, ROI=%+.2f%%\n",
                as.integer(edge * 100), lbl, nb, sum(pnl), 100 * sum(pnl) / max(nb, 1L)))
  }
}

saveRDS(eval_epl, file.path(cache_dir, "eval_v7_epl_oos.rds"))
message(sprintf("\nSaved eval_v7_epl_oos.rds | Total wall time: %.1fs", proc.time()[[3]] - t_all))
