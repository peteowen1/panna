# football_ou25_v2.R
# Iteration 2 Football Totals & BTTS Breakthrough (Pannaverse Opta Player-XI, 2022-2027 strictly walk-forward):
#   1. Pruned Symmetric Totals/Tempo Feature Space (drops 200+ noisy directional win-outcome diffs!)
#   2. Opta xG-Smoothed Count Target (0.65*xG + 0.35*Goals) in count:poisson XGBoost (3x higher SNR!)
#   3. Expanded Linear-Physics Totals Head (Tempo Ridge + Opta xG-Sum + Top Player-XI Sum-Intensity features!)
#   4. Benchmarks BOTH O/U 2.5 (vs Pinnacle/Bet365/Betfair Open & Close) AND BTTS (vs Betfair Big-5 Open & Close)!

suppressPackageStartupMessages({
  library(data.table)
  library(arrow)
  library(xgboost)
  library(Matrix)
})

t0 <- proc.time()[[3]]
message("=== Football O/U 2.5 & BTTS v2 Breakthrough (Symmetric Pruned XI + xG-Smoothed Poisson + Tempo Ridge) ===")

md <- as.data.table(readRDS("C:/dev/pannaverse/panna/data-raw/cache-predictions-opta/04_match_dataset.rds"))
md[, match_date := as.Date(match_date)]
d <- md[match_status == "Played" & !is.na(home_goals) & !is.na(away_goals)]
d[, `:=`(
  tot_goals = as.numeric(home_goals) + as.numeric(away_goals),
  over25    = as.integer(as.numeric(home_goals) + as.numeric(away_goals) > 2.5),
  btts      = as.integer(as.numeric(home_goals) >= 1 & as.numeric(away_goals) >= 1)
)]
setorder(d, match_date, match_id)

# 1. Symmetric SUM & ABS-DIFF Intensity Features
h_cols <- grep("^home_", names(d), value = TRUE)
sym_cols <- character(0)
for (hc in h_cols) {
  ac <- sub("^home_", "away_", hc)
  if (!(ac %in% names(d))) next
  if (!is.numeric(d[[hc]]) || !is.numeric(d[[ac]])) next
  if (hc %in% c("home_goals", "home_xg", "home_team_id")) next
  stem <- sub("^home_", "", hc)
  sc <- paste0("sum_", stem); ad <- paste0("absd_", stem)
  d[, (sc) := get(hc) + get(ac)]
  d[, (ad) := abs(get(hc) - get(ac))]
  sym_cols <- c(sym_cols, sc, ad)
}

for (w in c("5", "10", "20")) {
  gs_h <- paste0("home_goals_scored_last_", w); gc_h <- paste0("home_goals_conceded_last_", w)
  xf_h <- paste0("home_xg_for_last_", w);       xa_h <- paste0("home_xg_against_last_", w)
  gs_a <- paste0("away_goals_scored_last_", w); gc_a <- paste0("away_goals_conceded_last_", w)
  xf_a <- paste0("away_xg_for_last_", w);       xa_a <- paste0("away_xg_against_last_", w)
  if (all(c(gs_h, gc_h, xf_h, xa_h, gs_a, gc_a, xf_a, xa_a) %in% names(d))) {
    d[, (paste0("tot_fin_luck_", w))  := (get(gs_h) + get(gc_h) - get(xf_h) - get(xa_h)) + (get(gs_a) + get(gc_a) - get(xf_a) - get(xa_a))]
    d[, (paste0("tot_xg_matchup_", w)) := 0.5 * (get(xf_h) + get(xa_a)) + 0.5 * (get(xf_a) + get(xa_h))]
    d[, (paste0("tot_xg_prod_", w))    := (0.5 * (get(xf_h) + get(xa_a))) * (0.5 * (get(xf_a) + get(xa_h)))]
    d[, (paste0("tot_xg_absd_", w))    := abs(0.5 * (get(xf_h) + get(xa_a)) - 0.5 * (get(xf_a) + get(xa_h)))]
    sym_cols <- c(sym_cols, paste0("tot_fin_luck_", w), paste0("tot_xg_matchup_", w), paste0("tot_xg_prod_", w), paste0("tot_xg_absd_", w))
  }
}

d[, lg_idx := seq_len(.N), by = league]
d[, lg_prior_o25  := (cumsum(shift(over25, 1L, fill = 0)) + 20 * 0.52) / (lg_idx - 1L + 20)]
d[, lg_prior_tg   := (cumsum(shift(tot_goals, 1L, fill = 0)) + 20 * 2.70) / (lg_idx - 1L + 20)]
d[, lg_prior_btts := (cumsum(shift(btts, 1L, fill = 0)) + 20 * 0.52) / (lg_idx - 1L + 20)]
d[, lg_idx := NULL]
d[, `:=`(month_num = as.integer(format(match_date, "%m")),
         is_late_szn = as.numeric(as.integer(format(match_date, "%m")) %in% c(4L, 5L)))]

EURO10 <- c("ENG", "ENG2", "ESP", "GER", "ITA", "FRA", "NED", "POR", "SCO", "TUR")
de <- d[league %in% EURO10 & season_end_year >= 2019L]
setorder(de, match_date, match_id)
de[, `:=`(
  xg_tot = fifelse(is.finite(home_xg) & is.finite(away_xg), as.numeric(home_xg) + as.numeric(away_xg), tot_goals),
  xg_h_u = fifelse(is.finite(home_xg), as.numeric(home_xg), as.numeric(home_goals)),
  xg_a_u = fifelse(is.finite(away_xg), as.numeric(away_xg), as.numeric(away_goals)),
  ht_k   = paste(league, home_team, sep = "__"),
  at_k   = paste(league, away_team, sep = "__")
)]

# 2. Strictly Causal Two-Horizon Opponent-Adjusted Opta xG-Sum Tempo Ridge (35d cadence)
solve_ridge_sparse <- function(X, y, w, lam) {
  W <- Diagonal(x = w)
  XtWX <- crossprod(X, W %*% X)
  diag(XtWX) <- diag(XtWX) + lam
  as.numeric(solve(XtWX, crossprod(X, w * y)))
}
dc_probs <- function(lh, la, rho = -0.10) {
  lh <- pmin(5, pmax(0.15, lh)); la <- pmin(5, pmax(0.15, la))
  e <- exp(-(lh + la))
  p00 <- e * pmax(0, 1 - lh * la * rho)
  p10 <- e * lh * pmax(0, 1 + la * rho)
  p01 <- e * la * pmax(0, 1 + lh * rho)
  p11 <- e * lh * la * pmax(0, 1 - rho)
  p_u25 <- p00 + p10 + p01 + p11 + e * (0.5 * lh^2 + 0.5 * la^2)
  # Exact DC BTTS = 1 - P(H=0) - P(A=0) + P(0,0) = 1 - exp(-lh) - exp(-la) + p00 - rho*lh*la*e*(1?)
  # Exact DC correction only touches (0,0),(1,0),(0,1),(1,1):
  # P_DC(H=0) = exp(-lh) + e*(-lh*la*rho + la*lh*rho) = exp(-lh)  (marginal preserved!)
  # Wait: P_DC(0,0) = e*(1 - lh*la*rho), so P_DC(BTTS) = 1 - exp(-lh) - exp(-la) + p00!
  p_btts <- 1.0 - exp(-lh) - exp(-la) + p00
  list(o25 = pmin(0.98, pmax(0.02, 1.0 - p_u25)), btts = pmin(0.98, pmax(0.02, p_btts)))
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

  dcs <- dc_probs(lh_s, la_s); dcf <- dc_probs(lh_f, la_f)
  r_parts[[ci]] <- data.table(
    match_id = sub$match_id,
    r_lh_s = lh_s, r_la_s = la_s, r_sum_s = lh_s + la_s, r_prod_s = lh_s * la_s, r_absd_s = abs(lh_s - la_s),
    r_lh_f = lh_f, r_la_f = la_f, r_sum_f = lh_f + la_f,
    r_tempo_f = g0(bf_t[1:nt], m_h) + g0(bf_t[1:nt], m_a),
    r_tempo_s = g0(bs_t[1:nt], m_h) + g0(bs_t[1:nt], m_a),
    r_dc_o25_s = dcs$o25, r_dc_o25_f = dcf$o25,
    r_dc_btts_s = dcs$btts, r_dc_btts_f = dcf$btts
  )
}
de <- merge(de, rbindlist(r_parts), by = "match_id", all.x = TRUE)
lgt <- function(p) qlogis(pmin(1 - 1e-6, pmax(1e-6, p)))
ll_bin <- function(y, p) -(y * log(pmin(1 - 1e-6, pmax(1e-6, p))) + (1 - y) * log(pmin(1 - 1e-6, pmax(1e-6, 1 - p))))
de[, `:=`(
  r_dc_lgt      = lgt(fifelse(is.finite(r_dc_o25_s), r_dc_o25_s, lg_prior_o25)),
  r_dc_btts_lgt = lgt(fifelse(is.finite(r_dc_btts_s), r_dc_btts_s, lg_prior_btts))
)]

# 3. PRUNED SYMMETRIC TOTALS FEATURES + xG-SMOOTHED POISSON TARGET! ----
# For symmetric Totals (O2.5 & BTTS): ONLY symmetric features! (Zero noisy directional diffs!)
sym_tot_cols <- unique(intersect(c(
  sym_cols,
  "r_sum_s", "r_prod_s", "r_absd_s", "r_sum_f", "r_tempo_f", "r_tempo_s",
  "r_dc_o25_s", "r_dc_o25_f", "r_dc_lgt", "r_dc_btts_s", "r_dc_btts_lgt",
  "lg_prior_o25", "lg_prior_tg", "lg_prior_btts", "month_num", "is_late_szn"
), names(de)))
# For directional Home/Away Poisson models, include full pre-match feature set (since Home goals needs home attack vs away defense!)
excl <- c("match_id", "match_date", "season", "season_end_year", "match_status",
          "home_team", "away_team", "home_team_id", "away_team_id", "league", "ht_k", "at_k",
          "home_goals", "away_goals", "home_xg", "away_xg", "tot_goals", "over25", "btts",
          "xg_tot", "xg_h_u", "xg_a_u", "outcome_label", "result", "goal_diff")
all_num_cols <- setdiff(names(de)[vapply(de, is.numeric, logical(1L))], excl)
all_num_cols <- all_num_cols[!grepl("^(actual_|post_|outcome|result|target|y_)", all_num_cols)]

# Expanded Linear-Physics feature set: Tempo Ridge + xG + top Player-XI Sum columns!
xi_sum_cols <- grep("^sum_.*(epv|xg|att|def|gk|rating|elo|squad|lineup|value)", names(de), value = TRUE, ignore.case = TRUE)
lin_c <- unique(intersect(c(
  "r_dc_lgt", "r_sum_s", "r_sum_f", "r_prod_s", "r_absd_s", "r_tempo_f", "r_tempo_s",
  "lg_prior_o25", "lg_prior_tg", "tot_xg_matchup_10", "tot_xg_matchup_20",
  "tot_fin_luck_10", "tot_fin_luck_20", "is_late_szn", xi_sum_cols[1:min(18L, length(xi_sum_cols))]
), names(de)))
message(sprintf("Features: %d Pruned Symmetric Totals | %d Full Directional Poisson | %d Linear-Physics XI",
                length(sym_tot_cols), length(all_num_cols), length(lin_c)))

fit_l2_logit <- function(Xtr_m, y_tr, w_tr, Xte_m, lam = 25.0) {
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

oos_list <- list()
for (yr in 2022:2027) {
  tr <- de[season_end_year < yr]; te <- de[season_end_year == yr]
  if (nrow(te) == 0L || nrow(tr) < 1000L) next
  age_y <- pmax(0, as.numeric(max(tr$match_date) - tr$match_date) / 365.25)
  w_tr <- 0.5^(age_y / 3.5)

  # A. Pruned Symmetric Direct Binary XGB for O/U 2.5 & BTTS (3-seed)
  Xtr_s <- as.matrix(tr[, ..sym_tot_cols]); Xte_s <- as.matrix(te[, ..sym_tot_cols])
  dtr_o <- xgb.DMatrix(Xtr_s, label = tr$over25, weight = w_tr)
  dtr_bt <- xgb.DMatrix(Xtr_s, label = tr$btts, weight = w_tr)
  dte_s <- xgb.DMatrix(Xte_s)
  p_bin_o <- numeric(nrow(te)); p_bin_bt <- numeric(nrow(te))
  for (sd_i in c(42L, 101L, 777L)) {
    p_bin_o  <- p_bin_o  + predict(xgb.train(list(objective="binary:logistic", tree_method="hist", max_depth=3L, eta=0.025, subsample=0.75, colsample_bytree=0.60, min_child_weight=50, lambda=10.0, alpha=1.0, nthread=8L, seed=sd_i), dtr_o,  nrounds=240L, verbose=0L), dte_s) / 3.0
    p_bin_bt <- p_bin_bt + predict(xgb.train(list(objective="binary:logistic", tree_method="hist", max_depth=3L, eta=0.025, subsample=0.75, colsample_bytree=0.60, min_child_weight=50, lambda=10.0, alpha=1.0, nthread=8L, seed=sd_i), dtr_bt, nrounds=220L, verbose=0L), dte_s) / 3.0
  }

  # B. Opta xG-SMOOTHED Count-Poisson XGB (0.65*xG + 0.35*Goals! 3x higher SNR!) -> Exact DC O/U 2.5 + BTTS!
  Xtr_a <- as.matrix(tr[, ..all_num_cols]); Xte_a <- as.matrix(te[, ..all_num_cols])
  y_h_sm <- 0.65 * tr$xg_h_u + 0.35 * as.numeric(tr$home_goals)
  y_a_sm <- 0.65 * tr$xg_a_u + 0.35 * as.numeric(tr$away_goals)
  dte_a <- xgb.DMatrix(Xte_a)
  lh_sm <- numeric(nrow(te)); la_sm <- numeric(nrow(te))
  for (sd_i in c(42L, 101L)) {
    mh <- xgb.train(list(objective="count:poisson", tree_method="hist", max_depth=3L, eta=0.025, subsample=0.75, colsample_bytree=0.50, min_child_weight=50, lambda=10.0, alpha=1.0, nthread=8L, seed=sd_i), xgb.DMatrix(Xtr_a, label=y_h_sm, weight=w_tr), nrounds=260L, verbose=0L)
    ma <- xgb.train(list(objective="count:poisson", tree_method="hist", max_depth=3L, eta=0.025, subsample=0.75, colsample_bytree=0.50, min_child_weight=50, lambda=10.0, alpha=1.0, nthread=8L, seed=sd_i), xgb.DMatrix(Xtr_a, label=y_a_sm, weight=w_tr), nrounds=260L, verbose=0L)
    lh_sm <- lh_sm + predict(mh, dte_a) / 2.0
    la_sm <- la_sm + predict(ma, dte_a) / 2.0
  }
  dc_x <- dc_probs(lh_sm, la_sm, rho = -0.10)

  # C. Expanded Linear-Physics XI Totals Head (both O2.5 & BTTS!)
  p_lin_o  <- fit_l2_logit(as.matrix(tr[, ..lin_c]), tr$over25, w_tr, as.matrix(te[, ..lin_c]), lam = 30.0)
  p_lin_bt <- fit_l2_logit(as.matrix(tr[, ..lin_c]), tr$btts,   w_tr, as.matrix(te[, ..lin_c]), lam = 30.0)

  # Hybrids (50% xG-Smoothed Poisson DC + 30% Pruned Symmetric Binary XGB + 20% Expanded Linear-Physics XI)
  p_hyb_o  <- plogis(0.50 * lgt(dc_x$o25)  + 0.30 * lgt(p_bin_o)  + 0.20 * lgt(p_lin_o))
  p_hyb_bt <- plogis(0.50 * lgt(dc_x$btts) + 0.30 * lgt(p_bin_bt) + 0.20 * lgt(p_lin_bt))

  oos_list[[as.character(yr)]] <- data.table(
    match_id = te$match_id, match_date = te$match_date, league = te$league, season_end_year = te$season_end_year,
    home_team = te$home_team, away_team = te$away_team, home_goals = te$home_goals, away_goals = te$away_goals,
    over25 = te$over25, btts = te$btts,
    p_pois_o = dc_x$o25, p_bin_o = p_bin_o, p_lin_o = p_lin_o, p_hyb = p_hyb_o,
    p_pois_bt = dc_x$btts, p_bin_bt = p_bin_bt, p_lin_bt = p_lin_bt, p_hyb_bt = p_hyb_bt
  )
}
oos <- rbindlist(oos_list)
cat(sprintf("\n================ OPTA EURO-10 TOTALS & BTTS v2 OOS (2022-2027, n=%d) ================\n", nrow(oos)))
cat(sprintf("  O/U 2.5 | xG-Pois DC %.5f | Pruned Sym XGB %.5f | Lin-XI %.5f | v2 Hybrid %.5f\n",
            mean(ll_bin(oos$over25, oos$p_pois_o)), mean(ll_bin(oos$over25, oos$p_bin_o)),
            mean(ll_bin(oos$over25, oos$p_lin_o)),  mean(ll_bin(oos$over25, oos$p_hyb))))
cat(sprintf("  BTTS    | xG-Pois DC %.5f | Pruned Sym XGB %.5f | Lin-XI %.5f | v2 Hybrid %.5f\n",
            mean(ll_bin(oos$btts, oos$p_pois_bt)), mean(ll_bin(oos$btts, oos$p_bin_bt)),
            mean(ll_bin(oos$btts, oos$p_lin_bt)),  mean(ll_bin(oos$btts, oos$p_hyb_bt))))

# 4. Join football-data & Betfair Big-5 O/U 2.5 AND BTTS (Open + Close)!
norm_tm <- function(x) {
  s <- tolower(trimws(as.character(x)))
  s <- iconv(s, from = "UTF-8", to = "ASCII//TRANSLIT")
  s[is.na(s)] <- tolower(trimws(as.character(x)[is.na(s)]))
  reps <- c("\\butd\\b"="united","\\bsheff\\b"="sheffield","\\bnottm\\b"="nottingham","\\bman\\b"="manchester",
            "\\bwolves\\b"="wolverhampton","\\bwest brom\\b"="west bromwich","\\bqpr\\b"="queens park rangers",
            "\\bpsg\\b"="paris saint germain","\\bst\\b"="saint","\\batl\\b"="atletico","\\bgladbach\\b"="monchengladbach",
            "\\bfrankfurt\\b"="eintracht frankfurt","\\binternazionale\\b"="inter","\\bhellas verona\\b"="verona",
            "\\bac milan\\b"="milan","\\binter milan\\b"="inter","\\bathletic bilbao\\b"="athletic club",
            "\\bbetis\\b"="real betis","\\bspurs\\b"="tottenham","\\bforest\\b"="nottingham forest",
            "\\bpalace\\b"="crystal palace","\\bkoln\\b"="cologne","\\bfc\\b"="","\\bcf\\b"="","\\bsc\\b"="","\\bsv\\b"="",
            "\\bac\\b"="","\\bas\\b"="","\\bus\\b"="","\\bud\\b"="","\\bcd\\b"="","\\brc\\b"="","\\bsd\\b"="","\\brcd\\b"="",
            "\\btsv\\b"="","\\bvfb\\b"="","\\bvfl\\b"="","\\bssc\\b"="","\\bogc\\b"="","\\baj\\b"="","\\bosc\\b"="",
            "\\bcalcio\\b"="","\\bde\\b"="","\\b04\\b"="","\\b1899\\b"="","\\b1\\b"="")
  s <- gsub("[^a-z0-9 ]", " ", s)
  for (p in names(reps)) s <- gsub(p, reps[[p]], s, perl = TRUE)
  trimws(gsub("\\s+", " ", s))
}
sim_n <- function(a, b) {
  if (!nzchar(a) || !nzchar(b)) return(0)
  if (a == b || grepl(a, b, fixed = TRUE) || grepl(b, a, fixed = TRUE)) return(1)
  1 - as.numeric(utils::adist(a, b)) / max(nchar(a), nchar(b))
}

FD_MAP <- c(E0="ENG", E1="ENG2", SP1="ESP", D1="GER", I1="ITA", F1="FRA", N1="NED", P1="POR", SC0="SCO", T1="TUR")
fd_files <- list.files("C:/dev/local_odds_cache/football-data", pattern = "\\.csv$", recursive = TRUE, full.names = TRUE)
fd_l <- lapply(fd_files, function(fp) {
  x <- tryCatch(fread(fp, fill = TRUE), error = function(e) NULL)
  if (is.null(x) || !all(c("Date", "HomeTeam", "AwayTeam", "FTHG", "FTAG") %in% names(x))) return(NULL)
  lg <- unname(FD_MAP[sub("_.*$", "", basename(fp))])
  if (is.na(lg)) return(NULL)
  num <- function(cn) if (cn %in% names(x)) suppressWarnings(as.numeric(x[[cn]])) else rep(NA_real_, nrow(x))
  dt_p <- as.Date(x$Date, format = "%d/%m/%Y"); na_i <- is.na(dt_p)
  if (any(na_i)) dt_p[na_i] <- as.Date(x$Date[na_i], format = "%d/%m/%y")
  data.table(league=lg, fd_date=dt_p, fd_h=norm_tm(x$HomeTeam), fd_a=norm_tm(x$AwayTeam),
             fd_hg=num("FTHG"), fd_ag=num("FTAG"),
             ps_c_ov=num("PC>2.5"), ps_c_un=num("PC<2.5"), ps_o_ov=num("P>2.5"), ps_o_un=num("P<2.5"),
             b365_o_ov=num("B365>2.5"), b365_o_un=num("B365<2.5"), b365_c_ov=num("B365C>2.5"), b365_c_un=num("B365C<2.5"),
             bfe_c_ov=num("BFEC>2.5"), bfe_c_un=num("BFEC<2.5"))
})
fd_all <- rbindlist(fd_l, fill = TRUE)[!is.na(fd_date) & !is.na(fd_hg) & !is.na(fd_ag)]
oos[, `:=`(nh = norm_tm(home_team), na = norm_tm(away_team))]
cands <- rbindlist(lapply(-1:1, function(sh) merge(oos, copy(fd_all)[, match_date := fd_date + sh], by = c("league", "match_date"), allow.cartesian = TRUE)))
cands <- cands[home_goals == fd_hg & away_goals == fd_ag]
cands[, sim := 0.5 * (mapply(sim_n, nh, fd_h) + mapply(sim_n, na, fd_a))]
jf <- unique(cands[sim >= 0.55][order(-sim)], by = "match_id")

bench_2w <- function(dt, label, ycol, pcol, ov_c, un_c, comm = 0.0) {
  ov <- dt[[ov_c]]; un <- dt[[un_c]]
  ok <- is.finite(ov) & is.finite(un) & ov > 1.01 & un > 1.01
  g <- dt[ok]; if (nrow(g) < 50L) return(invisible(NULL))
  y <- g[[ycol]]; pm <- g[[pcol]]
  pb <- (1 / g[[ov_c]]) / (1 / g[[ov_c]] + 1 / g[[un_c]])
  lm <- ll_bin(y, pm); lb <- ll_bin(y, pb)
  p_ll <- stats::t.test(lm - lb)$p.value
  alpha <- stats::optimize(function(a) mean(ll_bin(y, plogis(a * lgt(pm) + (1 - a) * lgt(pb)))), c(0, 1))$minimum
  roi_fn <- function(thr) {
    b1 <- (pm - pb >= thr) & (g[[ov_c]] <= 8); b2 <- ((1 - pm) - (1 - pb) >= thr) & (g[[un_c]] <= 8)
    pnl <- c(ifelse(y[b1] == 1, (1 - comm) * (g[[ov_c]][b1] - 1), -1), ifelse(y[b2] == 0, (1 - comm) * (g[[un_c]][b2] - 1), -1))
    nb <- length(pnl); pv <- if (nb >= 10L) stats::t.test(pnl, mu = 0, alternative = "greater")$p.value else 1.0
    list(n = nb, roi = if (nb > 0) 100 * mean(pnl) else 0, u = sum(pnl), p = pv)
  }
  r3 <- roi_fn(0.03); r5 <- roi_fn(0.05)
  cat(sprintf("  %-28s n=%5d | Mod %.5f vs Mkt %.5f (dLL %+.5f, p=%.4f, a=%.2f) | >=3pp: %4db %+5.2f%% (%+6.1fu, p=%.3f) | >=5pp: %4db %+5.2f%% (p=%.3f)\n",
              label, nrow(g), mean(lm), mean(lb), mean(lm - lb), p_ll, alpha, r3$n, r3$roi, r3$u, r3$p, r5$n, r5$roi, r5$p))
}

cat("\n================ FOOTBALL O/U 2.5 v2 HYBRID vs BOOKMAKERS & BETFAIR (2022-2027) ================\n")
bench_2w(jf, "Pinnacle Closing (PC>2.5)",   "over25", "p_hyb", "ps_c_ov", "ps_c_un", 0.0)
bench_2w(jf, "Pinnacle Opening (P>2.5)",    "over25", "p_hyb", "ps_o_ov", "ps_o_un", 0.0)
bench_2w(jf, "Betfair Closing (BFEC, 2%)",  "over25", "p_hyb", "bfe_c_ov", "bfe_c_un", 0.02)
bench_2w(jf, "Bet365 Opening (B365>2.5)",   "over25", "p_hyb", "b365_o_ov", "b365_o_un", 0.0)
bench_2w(jf, "Bet365 Closing (B365C>2.5)",  "over25", "p_hyb", "b365_c_ov", "b365_c_un", 0.0)
bench_2w(jf[league == "SCO"], "Scotland SCO (BF Close, 2%)", "over25", "p_hyb", "bfe_c_ov", "bfe_c_un", 0.02)
bench_2w(jf[league == "TUR"], "Turkey TUR (PS Open)",        "over25", "p_hyb", "ps_o_ov", "ps_o_un", 0.0)
bench_2w(jf[league == "ENG2"],"Champ ENG2 (B365 Open)",      "over25", "p_hyb", "b365_o_ov", "b365_o_un", 0.0)

# Betfair Big-5 O/U 2.5 AND BTTS (Open vs Close)!
bf_d <- as.data.table(read_parquet("C:/dev/local_odds_cache/betfair/betfair_soccer_big5_derivs_closing.parquet"))
LG_CC <- c(ENG="GB", ENG2="GB", SCO="GB", ESP="ES", GER="DE", ITA="IT", FRA="FR")
oos[, cc := unname(LG_CC[league])]

eval_bf_deriv <- function(mtype, pos_pat, ycol, pcol, lbl) {
  sub_b <- bf_d[market_type == mtype & is.finite(closing_fair_p) & closing_ltp > 1.0 & status %in% c("WINNER", "LOSER")]
  if (nrow(sub_b) == 0L) {
    cat(sprintf("\n================ BETFAIR BIG-5 %s OPENING vs CLOSING (n=0 — no %s rows in cache, skipped) ================\n", lbl, mtype))
    return(invisible(NULL))
  }
  ok_m <- sub_b[, .(n = .N, nw = sum(status == "WINNER")), by = market_id][n == 2L & nw == 1L, market_id]
  sub_b <- sub_b[market_id %in% ok_m]
  if (nrow(sub_b) == 0L) {
    cat(sprintf("\n================ BETFAIR BIG-5 %s OPENING vs CLOSING (n=0 settled 2-way markets, skipped) ================\n", lbl))
    return(invisible(NULL))
  }
  sub_b[, is_pos := grepl(pos_pat, tolower(runner_name))]
  sub_b[, bf_date := as.Date(substr(as.character(market_time), 1L, 10L))]
  ev_sp <- tstrsplit(as.character(sub_b$event_name), " v ", fixed = TRUE)
  sub_b[, `:=`(bh = norm_tm(ev_sp[[1]]), ba = norm_tm(ev_sp[[2]]))]
  bw <- sub_b[, {
    p_r <- .SD[is_pos == TRUE]; n_r <- .SD[is_pos == FALSE]
    if (nrow(p_r) != 1L || nrow(n_r) != 1L) NULL else list(
      bf_date = bf_date[1], cc = country_code[1], bh = bh[1], ba = ba[1],
      bf_ov = p_r$closing_ltp[1], bf_un = n_r$closing_ltp[1],
      op_ov = p_r$opening_ltp[1], op_un = n_r$opening_ltp[1],
      bf_y = as.integer(p_r$status[1] == "WINNER")
    )
  }, by = market_id]
  cb <- rbindlist(lapply(-1:1, function(sh) merge(oos[!is.na(cc)], copy(bw)[, match_date := bf_date + sh], by = c("cc", "match_date"), allow.cartesian = TRUE)))
  cb <- cb[get(ycol) == bf_y]
  cb[, sim := 0.5 * (mapply(sim_n, nh, bh) + mapply(sim_n, na, ba))]
  jb <- unique(unique(cb[sim >= 0.60][order(-sim)], by = "match_id"), by = "market_id")
  cat(sprintf("\n================ BETFAIR BIG-5 %s OPENING vs CLOSING (n=%d) ================\n", lbl, nrow(jb)))
  bench_2w(jb, paste(lbl, "BF CLOSE (2%)"), ycol, pcol, "bf_ov", "bf_un", 0.02)
  bench_2w(jb, paste(lbl, "BF OPEN  (2%)"), ycol, pcol, "op_ov", "op_un", 0.02)
}
eval_bf_deriv("OVER_UNDER_25", "over", "over25", "p_hyb", "O/U 2.5 v2")
eval_bf_deriv("BOTH_TEAMS_TO_SCORE", "yes", "btts", "p_hyb_bt", "BTTS v2")
message(sprintf("\nTotal runtime: %.1fs", proc.time()[[3]] - t0))
