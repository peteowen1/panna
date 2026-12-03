# eval_v7_football_euro10.R
# 10-League European Pinnacle Closing-Line Benchmark (~18,000+ matches, 2021-22..2026-27)
# Evaluates strictly expanding season-by-season OOS across:
#   Big-5: ENG (E0), ESP (SP1), GER (D1), ITA (I1), FRA (F1)
#   Tier-2: ENG2 (E1), NED (N1), POR (P1), TUR (T1), SCO (SC0)
# Benchmark ONLY (never a model input): football-data.co.uk Pinnacle closing (PSCH/D/A)
# and Bookmaker Avg closing (AvgCH/D/A) from C:/dev/local_odds_cache/football-data/.

suppressPackageStartupMessages({
  library(data.table)
  library(xgboost)
})

pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/pannaverse/panna"
devtools::load_all(pkg_root, quiet = TRUE)
odds_root <- "C:/dev/local_odds_cache/football-data"
cache_dir <- file.path(pkg_root, "data-raw", "cache-predictions-opta")

t_all <- proc.time()[[3]]
message("=== Pannaverse 10-League European Pinnacle Closing Benchmark ===")

# 1. Load Opta match dataset & compute strictly-causal v7 creative features ----
md <- as.data.table(readRDS(file.path(cache_dir, "04_match_dataset.rds")))
md[, match_date := as.Date(match_date)]
played <- md[match_status == "Played" & !is.na(home_goals) & !is.na(away_goals) & !is.na(outcome_label)]
played[, result := fifelse(home_goals > away_goals, "H", fifelse(home_goals < away_goals, "A", "D"))]
setorder(played, match_date, match_id)

t_cf <- proc.time()[[3]]
played <- add_match_creative_features(played)
message(sprintf("Added v7 creative features across %d matches in %.2fs", nrow(played), proc.time()[[3]] - t_cf))

# 2. Load & auto-map all 60 football-data.co.uk CSVs (10 leagues x 6 seasons) ----
LG_MAP <- c(
  E0 = "ENG", E1 = "ENG2", SP1 = "ESP", D1 = "GER", I1 = "ITA",
  F1 = "FRA", N1 = "NED", P1 = "POR", T1 = "TUR", SC0 = "SCO"
)

devig_mult <- function(h, d, a) {
  ok <- is.finite(h) & is.finite(d) & is.finite(a) & h > 1 & d > 1 & a > 1
  s <- ifelse(ok, 1 / h + 1 / d + 1 / a, NA_real_)
  list(ifelse(ok, (1 / h) / s, NA_real_),
       ifelse(ok, (1 / d) / s, NA_real_),
       ifelse(ok, (1 / a) / s, NA_real_))
}

csvs <- list.files(odds_root, pattern = "\\.csv$", recursive = TRUE, full.names = TRUE)
odds_all <- rbindlist(lapply(csvs, function(f) {
  d <- tryCatch(fread(f, encoding = "UTF-8", showProgress = FALSE), error = function(e) NULL)
  if (is.null(d) || !all(c("Date", "HomeTeam", "AwayTeam", "FTHG", "FTAG", "FTR") %in% names(d))) return(NULL)
  code <- sub("_.*$", "", basename(f))
  if (!(code %in% names(LG_MAP))) return(NULL)
  d[, `:=`(fd_code = code, league = unname(LG_MAP[code]), season_tag = basename(dirname(f)))]
  # Parse DD/MM/YYYY or DD/MM/YY
  dt1 <- suppressWarnings(as.Date(d$Date, format = "%d/%m/%Y"))
  bad <- is.na(dt1)
  if (any(bad)) dt1[bad] <- suppressWarnings(as.Date(d$Date[bad], format = "%d/%m/%y"))
  d[, match_date := dt1]
  cols_want <- intersect(c("league", "fd_code", "season_tag", "match_date", "HomeTeam", "AwayTeam",
                           "FTHG", "FTAG", "FTR", "PSCH", "PSCD", "PSCA", "AvgCH", "AvgCD", "AvgCA"), names(d))
  d[!is.na(FTHG) & !is.na(match_date), ..cols_want]
}), fill = TRUE)

for (cc in c("PSCH", "PSCD", "PSCA", "AvgCH", "AvgCD", "AvgCA")) {
  if (cc %in% names(odds_all)) odds_all[, (cc) := suppressWarnings(as.numeric(get(cc)))]
}

# Exact per-league team-name crosswalk via (league, match_date, home_goals, away_goals) voting!
joined_parts <- list()
for (lg in unname(LG_MAP)) {
  od_l <- odds_all[league == lg]
  pl_l <- played[league == lg & match_date >= min(od_l$match_date) - 5L]
  if (nrow(od_l) == 0L || nrow(pl_l) == 0L) next

  # Allow +-1 day tolerance for UTC timezone date shifts!
  cand_list <- lapply(-1:1, function(shift_d) {
    pl_s <- pl_l[, .(match_date = match_date + shift_d, home_team, away_team, hg = home_goals, ag = away_goals)]
    merge(od_l[, .(match_date, fd_home = HomeTeam, fd_away = AwayTeam, hg = FTHG, ag = FTAG)],
          pl_s, by = c("match_date", "hg", "ag"), allow.cartesian = TRUE)
  })
  cand <- rbindlist(cand_list)
  pairs <- rbind(cand[, .(fd = fd_home, opta = home_team)], cand[, .(fd = fd_away, opta = away_team)])
  nm <- pairs[, .N, by = .(fd, opta)][order(fd, -N)][, .SD[1], by = fd]
  # Ensure 1-to-1 within league (keep strongest vote if collision)
  nm <- nm[order(opta, -N)][, .SD[1], by = opta]

  od_m <- merge(od_l, nm[, .(HomeTeam = fd, home_team = opta)], by = "HomeTeam", all.x = TRUE)
  od_m <- merge(od_m, nm[, .(AwayTeam = fd, away_team = opta)], by = "AwayTeam", all.x = TRUE)
  od_m <- od_m[!is.na(home_team) & !is.na(away_team)]

  # Join to played allowing +-1 day date shift, exact team pair + exact FTR match
  j0 <- merge(pl_l[, .(match_id, pl_date = match_date, league, home_team, away_team, result, home_goals, away_goals)],
              od_m, by = c("league", "home_team", "away_team"), allow.cartesian = TRUE)
  j0[, dgap := abs(as.integer(pl_date - match_date))]
  j0 <- j0[dgap <= 2L & FTR == result & FTHG == home_goals & FTAG == away_goals]
  setorder(j0, dgap)
  j0 <- unique(j0, by = "match_id")
  joined_parts[[lg]] <- j0
}

eval_keys <- rbindlist(joined_parts, fill = TRUE)
eval_keys[, c("psH", "psD", "psA") := devig_mult(PSCH, PSCD, PSCA)]
eval_keys[, c("avgH", "avgD", "avgA") := devig_mult(AvgCH, AvgCD, AvgCA)]
setorder(eval_keys, pl_date, match_id)

message(sprintf("Joined %d European matches across %d leagues (%s to %s) | Pinnacle closing: %d | Avg closing: %d",
                nrow(eval_keys), uniqueN(eval_keys$league),
                min(eval_keys$pl_date), max(eval_keys$pl_date),
                sum(!is.na(eval_keys$psH)), sum(!is.na(eval_keys$avgH))))
print(eval_keys[, .(n_tot = .N, n_ps = sum(!is.na(psH))), by = league][order(-n_ps)])

# 3. Strictly Expanding Season-by-Season OOS Training (2021-22..2026-27) ----
exclude_cols <- c("match_id", "match_date", "match_status", "league", "season",
                  "home_team", "away_team", "home_team_id", "away_team_id",
                  "home_goals", "away_goals", "home_xg", "away_xg",
                  "result", "split", "outcome_label", "competition",
                  "home_npxg", "away_npxg")
creative_cols <- c("home_rest_days", "away_rest_days", "rest_days_diff",
                   "home_short_rest", "away_short_rest", "short_rest_diff",
                   "home_m14", "away_m14", "m14_diff",
                   "home_fin_luck", "away_fin_luck", "fin_luck_diff",
                   "home_gk_luck", "away_gk_luck", "gk_luck_diff",
                   "home_promoted", "away_promoted", "promoted_diff")
all_num <- names(played)[vapply(played, is.numeric, logical(1L))]
base_cols <- setdiff(all_num, c(exclude_cols, creative_cols))

eval_df <- merge(
  eval_keys[, .(match_id, season_tag, PSCH, PSCD, PSCA, AvgCH, AvgCD, AvgCA, psH, psD, psA, avgH, avgD, avgA)],
  played, by = "match_id"
)
setorder(eval_df, match_date, match_id)
seasons_eval <- sort(unique(eval_df$season_tag))

run_arm <- function(fcols, label, zero_fill = FALSE, hl_years = 4.0, seeds = 42L) {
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
    if (zero_fill) {
      X_tr[is.na(X_tr)] <- 0; X_te[is.na(X_te)] <- 0; X_te_m[is.na(X_te_m)] <- 0
    }
    w_tr <- if (is.finite(hl_years)) {
      age_y <- pmax(0, as.numeric(d_cut - tr_m$match_date) / 365.25)
      0.5^(age_y / hl_years)
    } else rep(1.0, nrow(tr_m))

    dtr <- xgboost::xgb.DMatrix(X_tr, label = tr_m$outcome_label, weight = w_tr)
    dte1 <- xgboost::xgb.DMatrix(X_te)
    dte2 <- xgboost::xgb.DMatrix(X_te_m)

    pH_acc <- numeric(nrow(te_s)); pD_acc <- numeric(nrow(te_s)); pA_acc <- numeric(nrow(te_s))
    for (sd_i in seeds) {
      params <- list(
        objective = "multi:softprob", num_class = 3L, eval_metric = "mlogloss",
        tree_method = "hist", max_depth = 4L, eta = 0.03, subsample = 0.8,
        colsample_bytree = 0.7, min_child_weight = 25, lambda = 4.0, alpha = 0.5,
        nthread = 8L, seed = sd_i
      )
      m <- xgboost::xgb.train(params, dtr, nrounds = 260L, verbose = 0L)
      p1 <- softprob_matrix(stats::predict(m, dte1), nrow(te_s))
      p2 <- softprob_matrix(stats::predict(m, dte2), nrow(te_s))
      pH_acc <- pH_acc + 0.5 * (p1[, 1] + p2[, 3]) / length(seeds)
      pD_acc <- pD_acc + 0.5 * (p1[, 2] + p2[, 2]) / length(seeds)
      pA_acc <- pA_acc + 0.5 * (p1[, 3] + p2[, 1]) / length(seeds)
    }
    preds_list[[st]] <- data.table(match_id = te_s$match_id, pH = pH_acc, pD = pD_acc, pA = pA_acc)
  }
  out <- rbindlist(preds_list)
  message(sprintf("  [%s] 10-league 6-season OOS (n_feat=%d, seeds=%d) done in %.1fs",
                  label, length(fcols), length(seeds), proc.time()[[3]] - t0))
  out
}

p_e0 <- run_arm(base_cols, "E0_Base_NA0", zero_fill = TRUE, hl_years = Inf)
p_e1 <- run_arm(base_cols, "E1_NativeNA_Recency", zero_fill = FALSE, hl_years = 4.0)
p_e2 <- run_arm(c(base_cols, creative_cols), "E2_v7_Creative_3seed", zero_fill = FALSE, hl_years = 4.0, seeds = c(42L, 101L, 777L))

setnames(p_e0, c("pH", "pD", "pA"), c("e0_H", "e0_D", "e0_A"))
setnames(p_e1, c("pH", "pD", "pA"), c("e1_H", "e1_D", "e1_A"))
setnames(p_e2, c("pH", "pD", "pA"), c("e2_H", "e2_D", "e2_A"))

ev <- merge(eval_df[, .(match_id, match_date, league, season_tag, result,
                        PSCH, PSCD, PSCA, AvgCH, AvgCD, AvgCA, psH, psD, psA, avgH, avgD, avgA,
                        fin_luck_diff, gk_luck_diff, rest_days_diff, short_rest_diff, promoted_diff)],
            p_e0, by = "match_id")
ev <- merge(ev, p_e1, by = "match_id")
ev <- merge(ev, p_e2, by = "match_id")

ll3 <- function(res, h, d, a) {
  p <- fifelse(res == "H", h, fifelse(res == "D", d, a))
  -log(pmax(1e-6, pmin(1 - 1e-6, p)))
}

# 4. Overall + Per-League + OOS Pinnacle Blend + Capped ROI Report ----
ps <- ev[!is.na(psH)]
cat(sprintf("\n================ 10-LEAGUE EUROPEAN PINNACLE CLOSING BENCHMARK (n=%d) ================\n", nrow(ps)))
l0 <- ll3(ps$result, ps$e0_H, ps$e0_D, ps$e0_A)
lk <- ll3(ps$result, ps$psH, ps$psD, ps$psA)

for (pair in list(c("E0_Base_NA0", "e0"), c("E1_NativeNA_Recency", "e1"), c("E2_v7_Creative_3seed", "e2"))) {
  lbl <- pair[1]; pre <- pair[2]
  lm <- ll3(ps$result, ps[[paste0(pre, "_H")]], ps[[paste0(pre, "_D")]], ps[[paste0(pre, "_A")]])
  d0 <- lm - l0; dk <- lm - lk
  p0 <- if (sd(d0) > 1e-12) stats::t.test(d0)$p.value else 1.0
  pk <- stats::t.test(dk)$p.value
  # Strictly OOS blend with Pinnacle (fit w on <= 2023-24, eval on >= 2024-25)
  tr <- ps$season_tag <= "2023-24"; te <- ps$season_tag >= "2024-25"
  lp <- function(w, idx) {
    h <- pmax(1e-6, ps[[paste0(pre, "_H")]][idx])^w * pmax(1e-6, ps$psH[idx])^(1 - w)
    d <- pmax(1e-6, ps[[paste0(pre, "_D")]][idx])^w * pmax(1e-6, ps$psD[idx])^(1 - w)
    a <- pmax(1e-6, ps[[paste0(pre, "_A")]][idx])^w * pmax(1e-6, ps$psA[idx])^(1 - w)
    s <- h + d + a
    ll3(ps$result[idx], h / s, d / s, a / s)
  }
  w_opt <- stats::optimize(function(w) mean(lp(w, tr)), c(0, 1))$minimum
  d_bl <- lp(w_opt, te) - lk[te]
  p_bl <- stats::t.test(d_bl)$p.value
  cat(sprintf("%-22s | PS LL=%.5f (dBase=%+.5f p=%.4f | vs PS=%+.5f p=%.4f) | OOS Blend(w=%.2f, n=%d): %+.5f (p=%.4f)\n",
              lbl, mean(lm), mean(d0), p0, mean(dk), pk, w_opt, sum(te), mean(d_bl), p_bl))
}

cat("\n--- Per-League Breakdown (Pinnacle Closing Slice) ---\n")
for (lg in sort(unique(ps$league))) {
  g <- ps[league == lg]
  le0 <- mean(ll3(g$result, g$e0_H, g$e0_D, g$e0_A))
  le2 <- mean(ll3(g$result, g$e2_H, g$e2_D, g$e2_A))
  lps <- mean(ll3(g$result, g$psH, g$psD, g$psA))
  cat(sprintf("  %-5s (n=%4d): Base=%.4f | v7_3seed=%.4f (dBase=%+.4f) | Pinnacle=%.4f (vs PS=%+.4f)\n",
              lg, nrow(g), le0, le2, le2 - le0, lps, le2 - lps))
}

cat("\n--- 10-League Pinnacle Closing Edge Ladder (3-way, max_odds <= 8.0) ---\n")
for (edge in c(0.02, 0.03, 0.05)) {
  for (pair in list(c("E0_Base", "e0"), c("E2_v7_3s", "e2"))) {
    lbl <- pair[1]; pre <- pair[2]
    pM <- cbind(ps[[paste0(pre, "_H")]], ps[[paste0(pre, "_D")]], ps[[paste0(pre, "_A")]])
    pK <- cbind(ps$psH, ps$psD, ps$psA)
    od <- cbind(ps$PSCH, ps$PSCD, ps$PSCA)
    yy <- cbind(ps$result == "H", ps$result == "D", ps$result == "A")
    bet <- (pM - pK >= edge) & (od <= 8.0)
    pnl <- ifelse(bet, ifelse(yy, od - 1.0, -1.0), 0.0)
    nb <- sum(bet)
    cat(sprintf("  edge>=%dpp | %-8s: n=%5d, PnL=%+7.1fu, ROI=%+.2f%%\n",
                as.integer(edge * 100), lbl, nb, sum(pnl), 100 * sum(pnl) / max(nb, 1L)))
  }
}

saveRDS(ev, file.path(cache_dir, "eval_v7_euro10_oos.rds"))
message(sprintf("\nSaved eval_v7_euro10_oos.rds | Total wall time: %.1fs", proc.time()[[3]] - t_all))
