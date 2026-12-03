# eval_v7_football_vs_betfair.R
# Direct Betfair Exchange Soccer Closing (LTP) Benchmark for Pannaverse Football!
# Strictly offline benchmark ONLY — Betfair & Pinnacle prices are NEVER model inputs.
# Evaluates:
#   1. E0_Base (legacy zero-fill, no recency, no v7 creative)
#   2. True T-24h Predicted-XI (Lag-1 XI + Creative + Motivation + Look-Ahead Cup Sandwich)
#   3. E2_v7 (T-60m Confirmed-XI + Creative + 3-seed)
#   4. Pinnacle Closing (PSCH/D/A)
# against Betfair Exchange Closing LTP (3-way MATCH_ODDS, net of 2% commission, odds <= 8.0).

suppressPackageStartupMessages({
  library(data.table)
  library(arrow)
  library(xgboost)
})

pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/pannaverse/panna"
devtools::load_all(pkg_root, quiet = TRUE)
cache_dir <- file.path(pkg_root, "data-raw", "cache-predictions-opta")
bf_path <- "C:/dev/local_odds_cache/betfair/betfair_soccer_big5_closing.parquet"

if (!file.exists(bf_path)) {
  stop("Missing Betfair Soccer closing cache: ", bf_path,
       "\nRun: Rscript C:/dev/oddsdata/inst/scripts/pull_all_verses_betfair.R soccer", call. = FALSE)
}

t0 <- proc.time()[[3]]
message("=== Pannaverse Football vs Betfair Exchange Closing Benchmark ===")

# 1. Load & pivot Betfair Exchange 3-way MATCH_ODDS ----
bf_raw <- as.data.table(arrow::read_parquet(bf_path))
bf_raw <- bf_raw[market_type == "MATCH_ODDS" & !is.na(closing_ltp) & closing_ltp > 1.0]
bf_raw[, bf_date := as.Date(substr(as.character(market_time), 1L, 10L))]
bf_raw <- bf_raw[!is.na(bf_date) & bf_date >= as.Date("2024-07-01") & bf_date <= as.Date("2026-12-31")]

# Keep complete 3-runner settled markets (1 WINNER, 2 LOSER)
mkt_ok <- bf_raw[, .(
  n_run = .N,
  n_win = sum(status == "WINNER", na.rm = TRUE),
  n_draw = sum(tolower(trimws(runner_name)) %in% c("the draw", "draw"))
), by = market_id][n_run == 3L & n_win == 1L & n_draw == 1L]

bf3 <- bf_raw[market_id %in% mkt_ok$market_id]
bf3[, is_draw := tolower(trimws(runner_name)) %in% c("the draw", "draw")]

# Split "Home v Away" from event_name to label Home vs Away runners unambiguously
ev_sp <- tstrsplit(as.character(bf3$event_name), " v ", fixed = TRUE)
bf3[, `:=`(ev_home = trimws(ev_sp[[1]]), ev_away = trimws(ev_sp[[2]]))]
bf3 <- bf3[!is.na(ev_home) & !is.na(ev_away)]

bf3[, side := fifelse(
  is_draw, "D",
  fifelse(tolower(trimws(runner_name)) == tolower(ev_home), "H",
          fifelse(tolower(trimws(runner_name)) == tolower(ev_away), "A", NA_character_))
)]

# Keep only markets where all three sides (H, D, A) mapped cleanly
side_ok <- bf3[!is.na(side), .(n_s = uniqueN(side)), by = market_id][n_s == 3L]
bf3 <- bf3[market_id %in% side_ok$market_id]

bf_w <- dcast(
  bf3,
  market_id + bf_date + country_code + event_name + ev_home + ev_away + overround ~ side,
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
message(sprintf("Loaded %d settled 3-way Betfair Soccer markets (%s to %s)",
                nrow(bf_w), min(bf_w$bf_date), max(bf_w$bf_date)))

# 2. Load Pannaverse OOS predictions & Opta match dataset ----
ev_saved <- as.data.table(readRDS(file.path(cache_dir, "eval_v7_euro10_oos.rds")))
md <- as.data.table(readRDS(file.path(cache_dir, "04_match_dataset.rds")))
md[, match_date := as.Date(match_date)]
played <- md[match_status == "Played" & !is.na(home_goals) & !is.na(away_goals) & !is.na(outcome_label)]
setorder(played, match_date, match_id)
played <- add_match_creative_features(played)
played <- add_match_motivation_features(played)
played <- add_match_lookahead_features(played)

extra_want <- intersect(c("match_id", "home_team", "away_team", "next_cup4_diff",
                          "next_days_diff", "stakes_diff", "home_stakes", "away_stakes",
                          "dead_diff", "rel_fight_diff"), names(played))
ev_m <- merge(
  ev_saved,
  played[, ..extra_want],
  by = "match_id", all.x = TRUE
)
LG_CC <- c(ENG = "GB", ENG2 = "GB", SCO = "GB", ESP = "ES", GER = "DE", ITA = "IT", FRA = "FR")
ev_m[, country_code := unname(LG_CC[league])]
ev_sub <- ev_m[!is.na(country_code) & match_date >= min(bf_w$bf_date) - 2L & match_date <= max(bf_w$bf_date) + 2L]

# 3. Clean normalized + fuzzy team-name matcher (verified by date +-1d + exact H/D/A result!) ----
norm_team <- function(x) {
  s <- tolower(trimws(as.character(x)))
  s <- iconv(s, from = "UTF-8", to = "ASCII//TRANSLIT")
  s[is.na(s)] <- tolower(trimws(as.character(x)[is.na(s)]))
  # Common Betfair / Opta abbreviations
  reps <- c(
    "\\butd\\b" = "united", "\\bsheff\\b" = "sheffield", "\\bnottm\\b" = "nottingham",
    "\\bman\\b" = "manchester", "\\bwolves\\b" = "wolverhampton", "\\bwest brom\\b" = "west bromwich",
    "\\bqpr\\b" = "queens park rangers", "\\bpsg\\b" = "paris saint germain",
    "\\bst\\b" = "saint", "\\batl\\b" = "atletico", "\\bgladbach\\b" = "monchengladbach",
    "\\bfrankfurt\\b" = "eintracht frankfurt", "\\binternazionale\\b" = "inter",
    "\\bhellas verona\\b" = "verona", "\\bverona\\b" = "verona",
    "\\bac milan\\b" = "milan", "\\binter milan\\b" = "inter",
    "\\bathletic bilbao\\b" = "athletic club", "\\bcelta vigo\\b" = "celta",
    "\\bbetis\\b" = "real betis", "\\brayo vallecano\\b" = "vallecano",
    "\\bspurs\\b" = "tottenham", "\\bforest\\b" = "nottingham forest",
    "\\bpalace\\b" = "crystal palace", "\\bnewcastle\\b" = "newcastle united",
    "\\bwest ham\\b" = "west ham united", "\\baston villa\\b" = "aston villa",
    "\\bleeds\\b" = "leeds united", "\\bbrighton\\b" = "brighton",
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

ev_sub[, `:=`(nh = norm_team(home_team), na = norm_team(away_team))]
bf_w[, `:=`(bh = norm_team(ev_home), ba = norm_team(ev_away))]

# Candidate join by country_code + date (+-1d) + exact result match, then score team similarity
cands <- rbindlist(lapply(-1:1, function(sh) {
  b_s <- bf_w[, .(market_id, bf_date, match_date = bf_date + sh, country_code,
                  ev_home, ev_away, bh, ba, bf_res, overround, total_updates,
                  bf_odds_H, bf_odds_D, bf_odds_A, bfH, bfD, bfA)]
  merge(ev_sub[, .(match_id, match_date, country_code, league, season_tag, home_team, away_team, nh, na, result)],
        b_s, by = c("country_code", "match_date"), allow.cartesian = TRUE)
}))
cands <- cands[result == bf_res]
if (nrow(cands) > 0L) {
  cands[, sh_sim := mapply(sim_name, nh, bh)]
  cands[, sa_sim := mapply(sim_name, na, ba)]
  cands[, min_sim := pmin(sh_sim, sa_sim)]
  cands[, mean_sim := 0.5 * (sh_sim + sa_sim)]
  cands[, dgap := abs(as.integer(match_date - bf_date))]
  good <- cands[min_sim >= 0.45 & mean_sim >= 0.60]
  setorder(good, -mean_sim, dgap, -total_updates)
  good <- unique(good, by = "match_id")
  good <- unique(good, by = "market_id")
} else {
  good <- data.table()
}

message(sprintf("Matched %d / %d Opta matches in window to Betfair Exchange Closing (%.1f%% coverage | min_sim >= 0.45, 100%% winner-verified!)",
                nrow(good), nrow(ev_sub), 100 * nrow(good) / max(1L, nrow(ev_sub))))
if (nrow(good) < 20L) stop("Too few matched Betfair Soccer matches to evaluate.", call. = FALSE)

# 4. Compute strictly-causal True T-24h Predicted-XI + Stakes + Cup Sandwich for matched seasons ----
exclude_cols <- c("match_id", "match_date", "match_status", "league", "season",
                  "home_team", "away_team", "home_team_id", "away_team_id",
                  "home_goals", "away_goals", "home_xg", "away_xg",
                  "result", "split", "outcome_label", "competition", "home_npxg", "away_npxg")
all_num <- setdiff(names(played)[vapply(played, is.numeric, logical(1L))], exclude_cols)
xi_pat <- "panna|offense|defense|spm|epr|psr|osr|dsr|rated_players|_sk_|^sk_|_gk_|_def_|_mid_|_fwd_"
xi_cols <- grep(xi_pat, all_num, value = TRUE)
team_only_cols <- setdiff(all_num, xi_cols)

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
for (st in xi_stems) pred_xi[, (paste0(st, "_diff")) := get(paste0("home_", st)) - get(paste0("away_", st))]
pxi_cols <- setdiff(names(pred_xi), c("match_id", team_only_cols))
pl_t24 <- merge(played[, c("match_id", "match_date", "league", "season", "home_team", "away_team",
                           "outcome_label", team_only_cols), with = FALSE],
                pred_xi[, c("match_id", pxi_cols), with = FALSE], by = "match_id")
setorder(pl_t24, match_date, match_id)
f_t24 <- unique(intersect(c(team_only_cols, pxi_cols), names(pl_t24)))

bf_seasons <- sort(unique(good$season_tag))
px_list <- list()
for (st in bf_seasons) {
  te_ids <- good[season_tag == st, match_id]
  te_s <- pl_t24[match_id %in% te_ids]
  if (nrow(te_s) == 0L) next
  d_cut <- min(te_s$match_date) - 1L
  tr_s <- pl_t24[match_date <= d_cut]
  tr_m <- rbind(as.data.frame(tr_s), mirror_match_rows(as.data.frame(tr_s)))
  X_tr <- as.matrix(tr_m[, f_t24, drop = FALSE])
  X_te <- as.matrix(as.data.frame(te_s)[, f_t24, drop = FALSE])
  X_te_m <- as.matrix(mirror_match_rows(as.data.frame(te_s))[, f_t24, drop = FALSE])
  w_tr <- 0.5^(pmax(0, as.numeric(d_cut - tr_m$match_date) / 365.25) / 4.0)
  dtr <- xgboost::xgb.DMatrix(X_tr, label = tr_m$outcome_label, weight = w_tr)
  pH <- pD <- pA <- numeric(nrow(te_s))
  seeds <- c(42L, 101L)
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
  px_list[[st]] <- data.table(match_id = te_s$match_id, px_H = pH, px_D = pD, px_A = pA)
}
p_px <- rbindlist(px_list)

# Assemble master Betfair evaluation table
bm <- merge(
  good[, .(match_id, market_id, bf_date, overround, total_updates,
           bf_odds_H, bf_odds_D, bf_odds_A, bfH, bfD, bfA)],
  ev_m, by = "match_id"
)
bm <- merge(bm, p_px, by = "match_id", all.x = TRUE)
setorder(bm, match_date, match_id)

ll3 <- function(res, h, d, a) {
  p <- fifelse(res == "H", h, fifelse(res == "D", d, a))
  -log(pmax(1e-6, pmin(1 - 1e-6, p)))
}

# 5. Headline Scorecard: Models vs Betfair Exchange Closing vs Pinnacle Closing ----
cat(sprintf("\n================ FOOTBALL vs BETFAIR EXCHANGE CLOSING (n=%d, %s to %s) ================\n",
            nrow(bm), min(bm$match_date), max(bm$match_date)))
cat(sprintf("Mean Betfair Closing Overround: %.4f (%.2f%% vig) | Median updates/market: %d\n",
            mean(bm$overround), 100 * (mean(bm$overround) - 1), as.integer(median(bm$total_updates))))

l_bf <- ll3(bm$result, bm$bfH, bm$bfD, bm$bfA)
l_e0 <- ll3(bm$result, bm$e0_H, bm$e0_D, bm$e0_A)
l_px <- ll3(bm$result, bm$px_H, bm$px_D, bm$px_A)
l_e2 <- ll3(bm$result, bm$e2_H, bm$e2_D, bm$e2_A)
has_ps <- !is.na(bm$psH)
l_ps <- rep(NA_real_, nrow(bm))
l_ps[has_ps] <- ll3(bm$result[has_ps], bm$psH[has_ps], bm$psD[has_ps], bm$psA[has_ps])

show_arm <- function(lbl, l_m) {
  d_bf <- l_m - l_bf
  p_bf <- if (sd(d_bf, na.rm = TRUE) > 1e-12) stats::t.test(d_bf)$p.value else 1.0
  cat(sprintf("  %-26s | LL=%.5f | vs Betfair=%+.5f (p=%.4f)\n", lbl, mean(l_m, na.rm = TRUE), mean(d_bf, na.rm = TRUE), p_bf))
}
show_arm("E0_Base (Legacy NA=0)", l_e0)
show_arm("True T-24h Predicted-XI", l_px)
show_arm("E2_v7 (T-60m Confirmed-XI)", l_e2)
if (sum(has_ps) > 20L) {
  d_ps_bf <- l_ps[has_ps] - l_bf[has_ps]
  cat(sprintf("  %-26s | LL=%.5f | vs Betfair=%+.5f (p=%.4f, n=%d)\n",
              "Pinnacle Closing (PSCH)", mean(l_ps[has_ps]), mean(d_ps_bf),
              stats::t.test(d_ps_bf)$p.value, sum(has_ps)))
  cat(sprintf("  [Audit] Betfair vs Pinnacle parity: cor(bfH, psH)=%.5f | MAE(|bfH-psH|)=%.4f | mean(bf_odds_H / PSCH)=%.4f\n",
              stats::cor(bm$bfH[has_ps], bm$psH[has_ps]),
              mean(abs(bm$bfH[has_ps] - bm$psH[has_ps])),
              mean(bm$bf_odds_H[has_ps] / bm$PSCH[has_ps], na.rm = TRUE)))
}
cat(sprintf("  %-26s | LL=%.5f | (Reference)\n", "Betfair Exchange Closing", mean(l_bf)))

# 6. Per-League Breakdown ----
cat("\n--- Per-League Breakdown vs Betfair Exchange Closing ---\n")
for (lg in sort(unique(bm$league))) {
  g <- bm[league == lg]
  cat(sprintf("  %-5s (n=%4d): T24h=%.4f (%+.4f) | T60m=%.4f (%+.4f) | Betfair=%.4f | Overround=%.4f\n",
              lg, nrow(g),
              mean(ll3(g$result, g$px_H, g$px_D, g$px_A)),
              mean(ll3(g$result, g$px_H, g$px_D, g$px_A) - ll3(g$result, g$bfH, g$bfD, g$bfA)),
              mean(ll3(g$result, g$e2_H, g$e2_D, g$e2_A)),
              mean(ll3(g$result, g$e2_H, g$e2_D, g$e2_A) - ll3(g$result, g$bfH, g$bfD, g$bfA)),
              mean(ll3(g$result, g$bfH, g$bfD, g$bfA)),
              mean(g$overround)))
}

# 7. Betfair Exchange Edge Ladder (NET OF 2% COMMISSION, max_odds <= 8.0) + Pinnacle Same-Sample Audit ----
cat("\n--- Betfair Exchange Edge Ladder (3-way, NET of 2% commission, max_odds <= 8.0) ---\n")
for (edge in c(0.02, 0.03, 0.05)) {
  for (pair in list(c("T-24h Pred-XI", "px"), c("T-60m Conf-XI", "e2"))) {
    lbl <- pair[1]; pre <- pair[2]
    pM <- cbind(bm[[paste0(pre, "_H")]], bm[[paste0(pre, "_D")]], bm[[paste0(pre, "_A")]])
    pK <- cbind(bm$bfH, bm$bfD, bm$bfA)
    od <- cbind(bm$bf_odds_H, bm$bf_odds_D, bm$bf_odds_A)
    yy <- cbind(bm$result == "H", bm$result == "D", bm$result == "A")
    bet <- (pM - pK >= edge) & (od <= 8.0) & is.finite(od)
    pnl <- ifelse(bet, ifelse(yy, (od - 1.0) * 0.98, -1.0), 0.0)
    nb <- sum(bet)
    # Same-sample Pinnacle ROI audit
    pPS <- cbind(bm$psH, bm$psD, bm$psA)
    odPS <- cbind(bm$PSCH, bm$PSCD, bm$PSCA)
    bet_ps <- (pM - pPS >= edge) & (odPS <= 8.0) & is.finite(odPS) & is.finite(pPS)
    pnl_ps <- ifelse(bet_ps, ifelse(yy, odPS - 1.0, -1.0), 0.0)
    nb_ps <- sum(bet_ps)
    cat(sprintf("  edge>=%dpp | %-14s: BF Net n=%4d, PnL=%+6.1fu (%+.2f%%) | PS Same-Sample n=%4d, PnL=%+6.1fu (%+.2f%%)\n",
                as.integer(edge * 100), lbl, nb, sum(pnl), 100 * sum(pnl) / max(nb, 1L),
                nb_ps, sum(pnl_ps), 100 * sum(pnl_ps) / max(nb_ps, 1L)))
  }
}

# 8. Market-Residual Diagnostic Regressions vs Betfair Exchange ----
cat("\n--- Market-Residual Diagnostic: Where Does Model Still Diverge From Betfair? ---\n")
bm[, `:=`(
  yH = as.numeric(result == "H"),
  bf_resid_H = as.numeric(result == "H") - bfH,
  gap_t24_H = px_H - bfH,
  gap_t60_H = e2_H - bfH
)]
for (feat in c("fin_luck_diff", "gk_luck_diff", "rest_days_diff", "next_cup4_diff", "stakes_diff")) {
  if (!(feat %in% names(bm))) next
  sub <- bm[is.finite(get(feat))]
  if (nrow(sub) < 50L || sd(sub[[feat]]) < 1e-8) next
  fit_mkt <- stats::lm(bf_resid_H ~ get(feat), data = sub)
  fit_gap <- stats::lm(gap_t24_H ~ get(feat), data = sub)
  sm <- summary(fit_mkt)$coefficients
  sg <- summary(fit_gap)$coefficients
  cat(sprintf("  %-18s (n=%4d): vs Betfair outcome resid t=%+5.2f (p=%.3f) | T24h-BF disagreement t=%+5.2f (p=%.3f)\n",
              feat, nrow(sub), sm[2, 3], sm[2, 4], sg[2, 3], sg[2, 4]))
}

message(sprintf("\nCompleted Betfair Exchange Soccer Benchmark in %.1fs", proc.time()[[3]] - t0))
