# Per-stat model v1: baseline 2 (weekly skill x last-5 minutes) as an offset, plus four pre-match terms, fitted by
# Poisson regression on earlier seasons, negative binomial spread by moments. Scored against baseline 2 on the
# charter's EPL folds (pannaverse docs/plans/PLAYER-STAT-MODEL.md sections 3, 7, 9).
#
#   league_level  log(league's actual / baseline-2-expected count) over the league's earlier matches, decayed by
#                 days (half-life 60). Targets the clearances drift (section 7: bias -0.21 a match 2024-26).
#   opp_allowed   log(what the opponent's opponents recorded per match, decayed over the opponent's earlier
#                 league matches, half-life 10 matches / the league's decayed team-match mean). Section 2b.
#   team_for      log(the player's own team per match, same decay / league mean): team changes the skill lags.
#   home          1 at home.
# Every term uses only matches before the match date. Training: the 8 leagues below, every season from 2022-23
# (the first with weekly skills) up to the one before the test fold; minutes forecast is the last-5 average in
# training and test alike, so the fit learns under forecast conditions. Decays are placeholders, not tuned.
#
# Hand-run, reads only. From PowerShell:
#   $env:PLAYER_STATS_PARQUET = "<opta_player_stats.parquet>"; $env:SKILLS_WEEKLY_PARQUET = "<opta_skills_weekly.parquet>"
#   Rscript data-raw/player-stat-preds/03_score_stat_glm_v1.R
# Optional: $env:STATGLM_OUT = "<dir>". Nothing after 23 Nov 2026 is read (the holdout).

suppressMessages({library(arrow); library(dplyr); library(data.table)})
st <- c(shots = "totalScoringAtt", shots_on_target = "ontargetScoringAtt", tackles = "totalTackle",
        fouls = "fouls", clearances = "totalClearance", yellow = "yellowCard")
sk <- c(shots = "shots_p90", shots_on_target = "shots_on_target_p90", tackles = "tackles_p90",
        fouls = "fouls_p90", clearances = "clearances_p90", yellow = "yellow_cards_p90")
folds <- c("2023-2024", "2024-2025", "2025-2026"); explore <- "2026-2027"
all_seasons <- c("2022-2023", folds, explore)
HOLDOUT <- as.Date("2026-11-23"); GRID_EPOCH <- as.Date("2000-01-03")
TRAIN_LEAGUES <- c("EPL", "La_Liga", "Serie_A", "Bundesliga", "Ligue_1", "Championship", "Eredivisie", "Primeira_Liga")
VARIANT <- Sys.getenv("STATGLM_VARIANT", "v1")   # v2: drop team_for, league level against current skills (section 9a)
# v1b: v1 without team_for (the candidate, section 9b). v2 and v3 are the rejected fixes for the clearances overshoot.
# v3: drop team_for and the intercept (v1 league level): the intercept learned the drift years and kept it (9b)
INTERCEPT <- VARIANT != "v3"
TERMS <- if (VARIANT %in% c("v1b", "v2", "v3")) c("league_level", "opp_allowed", "home") else c("league_level", "opp_allowed", "team_for", "home")
HL_DAYS <- 60; HL_TEAM <- 10; PSEUDO_TEAM <- 3; PSEUDO_LVL <- 20
K <- 0:15

stats_path  <- Sys.getenv("PLAYER_STATS_PARQUET", "../pannadata/data/opta/opta_player_stats.parquet")
skills_path <- Sys.getenv("SKILLS_WEEKLY_PARQUET", "../pannadata/data/opta/opta_skills_weekly.parquet")
stopifnot(file.exists(stats_path), file.exists(skills_path))

ds <- open_dataset(stats_path)
cols <- intersect(c("match_id", "match_date", "player_id", "team_id", "team_position", "competition", "season",
                    "position", "minsPlayed", unname(st)), names(ds$schema))
a <- ds |> filter(match_date >= "2021-07-01") |> select(all_of(cols)) |> collect() |> as.data.table()
for (w in c("minsPlayed", st)) { set(a, j = w, value = suppressWarnings(as.numeric(a[[w]]))); set(a, which(is.na(a[[w]])), w, 0) }
a[, md := as.Date(substr(as.character(match_date), 1, 10))]
a <- a[md < HOLDOUT]
cat(sprintf("rows %s, %s to %s; team_position values:\n", format(nrow(a), big.mark = ","), min(a$md), max(a$md)))
print(a[competition == "EPL", .N, by = team_position])
a[, home := as.integer(tolower(team_position) == "home")]

# ---- player rows: section 7's construction (01_score_baseline2.R) plus 2021-22 and 2026-27 labels ----
seasons_in <- c("2021-2022", "2022-2023", "2023-2024", "2024-2025", "2025-2026", "2026-2027",
                "2021", "2022", "2023", "2024", "2025", "2026")
d <- a[season %in% seasons_in & minsPlayed > 0]
pos <- d[position != "Substitute", .N, by = .(player_id, position)][order(-N)][, .SD[1], by = player_id][, .(player_id, pos = position)]
d <- merge(d, pos, by = "player_id", all.x = TRUE); d[is.na(pos), pos := "Unknown"]
setorder(d, player_id, md)
d[, m5 := shift(frollmean(minsPlayed, 5, partial = TRUE)), by = player_id]
d[, prior_apps_season := seq_len(.N) - 1L, by = .(player_id, season)]
d <- d[competition %in% TRAIN_LEAGUES & season %in% c("2021-2022", all_seasons)]
skw <- as.data.table(read_parquet(skills_path, col_select = c("snapshot_date", "player_id", unname(sk))))
skw[, snapshot_date := as.Date(snapshot_date)]
for (s in names(sk)) set(skw, j = sk[[s]], value = as.numeric(skw[[sk[[s]]]]))
d[, snapshot_date := GRID_EPOCH + (as.integer(md - GRID_EPOCH) %/% 7L) * 7L]
d <- merge(d, skw, by = c("player_id", "snapshot_date"), all.x = TRUE)
prev_season <- function(s) sprintf("%d-%d", as.integer(substr(s, 1, 4)) - 1L, as.integer(substr(s, 1, 4)))
# position average per league: the league's previous season per-90 for his slot (the fallback where no skill row)
pmt <- d[, c(list(n_pm = .N), lapply(.SD, function(x) sum(x) / sum(minsPlayed) * 90)), by = .(competition, season, pos), .SDcols = unname(st)]
setnames(pmt, unname(st), paste0("pm_", unname(st)))
pmt[, season_next := vapply(season, function(s) sprintf("%d-%d", as.integer(substr(s, 1, 4)) + 1L, as.integer(substr(s, 1, 4)) + 2L), "")]
d <- merge(d, pmt[, !"season"], by.x = c("competition", "season", "pos"), by.y = c("competition", "season_next", "pos"), all.x = TRUE)
for (nm in names(st)) {
  s <- st[[nm]]; k <- sk[[nm]]; r <- d[[k]]; miss <- is.na(r); r[miss] <- d[[paste0("pm_", s)]][miss]
  set(d, j = paste0("r2_", nm), value = r)
}
d[, no_skill := is.na(shots_p90)]
cat(sprintf("player rows in %d leagues: %s; no skill row %.1f%%\n", length(TRAIN_LEAGUES), format(nrow(d), big.mark = ","), 100 * mean(d$no_skill)))

# ---- decayed helpers (strictly earlier) ----
ew_by_days <- function(dates, x, hl) { n <- length(dates); out <- numeric(n); acc <- 0
  if (n > 1) for (i in 2:n) { acc <- 0.5^(as.numeric(dates[i] - dates[i - 1]) / hl) * (acc + x[i - 1]); out[i] <- acc }; out }
ew_by_index <- function(x, hl) { n <- length(x); out <- numeric(n); acc <- 0; dk <- 0.5^(1 / hl)
  for (i in seq_len(n)) { out[i] <- acc; acc <- dk * acc + x[i] }; out }

# ---- team-match totals, the league norm, team_for and opp_allowed ----
tt <- a[competition %in% TRAIN_LEAGUES & season %in% c("2021-2022", all_seasons),
        c(list(md = md[1], home = home[1]), lapply(.SD, sum)), by = .(match_id, team_id, competition), .SDcols = unname(st)]
op <- tt[, c("match_id", "team_id", unname(st)), with = FALSE]; setnames(op, c("match_id", "opp_id", paste0("ag_", unname(st))))
tt <- merge(tt, op, by = "match_id", allow.cartesian = TRUE)[team_id != opp_id]
stopifnot(tt[, .N, by = .(match_id, team_id)][, all(N == 1)])
setorder(tt, competition, md)
for (s in st) {
  daily <- tt[, .(S = sum(get(s)), N = .N), by = .(competition, md)][order(competition, md)]
  daily[, `:=`(A = ew_by_days(md, S, HL_DAYS), W = ew_by_days(md, N, HL_DAYS)), by = competition]
  daily[, norm := fifelse(W > 0, A / W, NA_real_)]
  tt[daily, on = .(competition, md), paste0("norm_", s) := i.norm]
}
setorder(tt, team_id, competition, md)
tt[, w_ew := ew_by_index(rep(1, .N), HL_TEAM), by = .(team_id, competition)]
for (s in st) {
  nrm <- tt[[paste0("norm_", s)]]; sa <- paste0("ag_", s)
  tt[, paste0("for_ew_", s) := ew_by_index(.SD[[1]], HL_TEAM), by = .(team_id, competition), .SDcols = s]
  tt[, paste0("ag_ew_", s) := ew_by_index(.SD[[1]], HL_TEAM), by = .(team_id, competition), .SDcols = sa]
  set(tt, j = paste0("team_for_", s), value = log((tt[[paste0("for_ew_", s)]] + PSEUDO_TEAM * nrm + 0.05) / ((tt$w_ew + PSEUDO_TEAM) * nrm + 0.05)))
  set(tt, j = paste0("allow_", s), value = log((tt[[paste0("ag_ew_", s)]] + PSEUDO_TEAM * nrm + 0.05) / ((tt$w_ew + PSEUDO_TEAM) * nrm + 0.05)))
}
cat(sprintf("team-match rows %s; league norm missing %d\n", format(nrow(tt), big.mark = ","), sum(is.na(tt$norm_totalScoringAtt))))
oa <- tt[, c("match_id", "team_id", paste0("allow_", unname(st))), with = FALSE]; setnames(oa, "team_id", "opp_id")
tt <- merge(tt, oa, by = c("match_id", "opp_id"), suffixes = c("", "_opp"))
# pre-match team strength for the calibration slices: decayed share of the shots in his team's matches
tt[, shot_share := for_ew_totalScoringAtt / (for_ew_totalScoringAtt + ag_ew_totalScoringAtt)]
feat <- tt[, c("match_id", "team_id", "shot_share", paste0("team_for_", unname(st)), paste0("allow_", unname(st), "_opp")), with = FALSE]
d <- merge(d, feat, by = c("match_id", "team_id"), all.x = TRUE)
cat(sprintf("player rows without team features: %d\n", sum(is.na(d$team_for_totalScoringAtt))))

# ---- league level: actual vs baseline-2 expected (true minutes; history only) ----
for (nm in names(st)) {
  s <- st[[nm]]
  daily <- d[!is.na(get(paste0("r2_", nm))), .(Y = sum(get(s)), E = sum(get(paste0("r2_", nm)) * minsPlayed / 90)), by = .(competition, md)][order(competition, md)]
  daily[, `:=`(Ya = ew_by_days(md, Y, HL_DAYS), Ea = ew_by_days(md, E, HL_DAYS)), by = competition]
  daily[, lvl := log((Ya + PSEUDO_LVL) / (Ea + PSEUDO_LVL))]
  d[daily, on = .(competition, md), paste0("lvl_", nm) := i.lvl]
}
# v2: measure the league's recent matches against the CURRENT skills (the snapshot of the match's week), not the
# skills as they stood at each past match. v1's version keeps reporting a gap after the skills have caught up, so
# it double-counts a drift (clearances over-forecast +0.18 a match in early 2026, section 9a).
if (VARIANT == "v2") {
  WINDOW <- 180
  L <- d[!is.na(r2_shots) & md >= min(skw$snapshot_date) - WINDOW]
  skl <- split(skw, by = "snapshot_date", keep.by = FALSE)
  snaps <- unique(d[, .(competition, snapshot_date)])
  lv <- rbindlist(lapply(seq_len(nrow(snaps)), function(i) {
    cc <- snaps$competition[i]; S <- snaps$snapshot_date[i]; sS <- skl[[as.character(S)]]
    x <- L[competition == cc & md < S & md >= S - WINDOW]
    o <- list(competition = cc, snapshot_date = S, n_rows = nrow(x))
    for (nm in names(st)) {
      if (is.null(sS) || nrow(x) == 0L) { o[[paste0("lvl_", nm)]] <- NA_real_; next }
      w <- 0.5^(as.numeric(S - x$md) / HL_DAYS)
      cur <- sS[[sk[[nm]]]][match(x$player_id, sS$player_id)]
      miss <- is.na(cur); cur[miss] <- x[[paste0("r2_", nm)]][miss]
      o[[paste0("lvl_", nm)]] <- log((sum(w * x[[st[[nm]]]]) + PSEUDO_LVL) / (sum(w * cur * x$minsPlayed / 90) + PSEUDO_LVL))
    }
    o
  }))
  for (nm in names(st)) d[, paste0("lvl_", nm) := NULL]
  d <- merge(d, lv[, !"n_rows"], by = c("competition", "snapshot_date"), all.x = TRUE)
  n0 <- sum(is.na(d$lvl_shots)); for (nm in names(st)) set(d, which(is.na(d[[paste0("lvl_", nm)]])), paste0("lvl_", nm), 0)
  cat(sprintf("v2 league level: %d league-weeks; %d player rows had no current-skill level and get 0 (no adjustment)\n", nrow(lv), n0))
}

# ---- fit and score ----
cdf_nb <- function(mu, size) { M <- matrix(rep(K, each = length(mu)), ncol = length(K)); if (is.finite(size)) pnbinom(M, size = size, mu = mu) else ppois(M, mu) }
rps_cdf <- function(Fm, y) rowSums((Fm - outer(y, K, "<="))^2)
nb_size <- function(y, mu) { ex <- sum((y - mu)^2 - mu); if (ex <= 0) Inf else sum(mu^2) / ex }
base <- d[prior_apps_season >= 1 & !is.na(m5) & !is.na(n_pm) & !is.na(team_for_totalScoringAtt) & !is.na(lvl_shots)]
cat(sprintf("EPL test rows by season (section 7 had 10,938 / 11,139 / 11,086):\n"))
print(base[competition == "EPL" & season %in% c(folds, explore), .N, by = season])
res <- list(); se_rows <- list(); coefs <- list(); abl <- list(); rows <- list()
for (f in c(folds, explore)) {
  train_seasons <- all_seasons[seq_len(match(f, all_seasons) - 1L)]
  tr <- base[season %in% train_seasons]; ev <- base[competition == "EPL" & season == f]
  prevE <- base[competition == "EPL" & season == prev_season(f)]
  for (nm in names(st)) {
    s <- st[[nm]]
    mk <- function(x) data.table(y = x[[s]], off = log(pmax(x[[paste0("r2_", nm)]] * x$m5 / 90, 0.01)),
                                 league_level = x[[paste0("lvl_", nm)]], opp_allowed = x[[paste0("allow_", s, "_opp")]],
                                 team_for = x[[paste0("team_for_", s)]], home = x$home)
    X <- mk(tr); E <- mk(ev)
    fit <- glm(reformulate(c(TERMS, "offset(off)"), "y", intercept = INTERCEPT), family = poisson(), data = X)
    mu_tr <- fitted(fit); size_m <- nb_size(X$y, mu_tr)
    mu_m <- predict(fit, newdata = E, type = "response")
    P <- mk(prevE); size_b2 <- nb_size(P$y, exp(P$off))
    a2 <- rps_cdf(cdf_nb(exp(E$off), size_b2), E$y); am <- rps_cdf(cdf_nb(pmax(mu_m, 0.01), size_m), E$y)
    dd <- am - a2; mt <- tapply(dd, ev$match_id, sum)
    res[[length(res) + 1L]] <- data.table(fold = f, stat = nm, n_train = nrow(X), n = nrow(E), rps_b2 = round(mean(a2), 4),
      rps_model = round(mean(am), 4), model_minus_b2 = round(mean(dd), 4), se = round(sd(mt) * sqrt(length(mt)) / length(dd), 4),
      bias_b2 = round(mean(exp(E$off) - E$y), 3), bias_model = round(mean(mu_m - E$y), 3), size_b2 = round(size_b2, 2), size_model = round(size_m, 2))
    coefs[[length(coefs) + 1L]] <- data.table(fold = f, stat = nm, term = names(coef(fit)), est = round(coef(fit), 3),
                                              se = round(sqrt(diag(vcov(fit))), 3))
    if (f %in% folds) se_rows[[length(se_rows) + 1L]] <- data.table(fold = f, stat = nm, match_id = names(mt), d = as.numeric(mt), n = length(dd))
    # ablation: refit without each term; positive rps_cost = the term helps
    for (term in TERMS) {
      fa <- glm(reformulate(c(setdiff(TERMS, term), "offset(off)"), "y", intercept = INTERCEPT), family = poisson(), data = X)
      ra <- rps_cdf(cdf_nb(pmax(predict(fa, newdata = E, type = "response"), 0.01), nb_size(X$y, fitted(fa))), E$y)
      abl[[length(abl) + 1L]] <- data.table(fold = f, stat = nm, dropped = term, rps_cost = mean(ra) - mean(am), d_match = list(tapply(ra - am, ev$match_id, sum)))
    }
    rows[[length(rows) + 1L]] <- data.table(fold = f, stat = nm, match_id = ev$match_id, pos = ev$pos, m5 = ev$m5, shot_share = ev$shot_share,
                                            y = E$y, mu_b2 = exp(E$off), size_b2 = size_b2, mu_m = mu_m, size_m = size_m)
  }
}
out <- rbindlist(res)
cat("\n=== Ranked probability score per EPL player-match, lower is better; bias = mean(forecast - actual) ===\n")
print(out, nrows = 100)
pool <- rbindlist(se_rows)[, .(gain = round(-sum(d) / sum(n[!duplicated(fold)]), 4), se = round(sd(d) * sqrt(.N) / sum(n[!duplicated(fold)]), 4)), by = stat]
pool <- merge(pool, out[fold %in% folds, .(folds_better = sum(model_minus_b2 < 0)), by = stat], by = "stat")
pool[, beats_bar := folds_better >= 2 & gain > 2 * se]
cat("\nPooled over the 3 folds: model's gain over baseline 2 (RPS, positive = better); bar = 2 of 3 folds AND gain > 2 SE\n"); print(pool)
cf <- rbindlist(coefs)
cat("\nCoefficients (log scale; 1.0 on a log-ratio term = fully proportional)\n"); print(dcast(cf, stat + term ~ fold, value.var = "est"), nrows = 100)

# ---- ablation: what each term is worth (charter folds pooled) ----
ab <- rbindlist(abl)
abp <- ab[fold %in% folds, .(rps_cost = round(mean(rps_cost), 4), folds_helps = sum(rps_cost > 0),
                             se = round({ dm <- unlist(d_match); sd(dm) * sqrt(length(dm)) / sum(out[fold %in% folds & stat == .BY$stat, n]) }, 4)), by = .(stat, dropped)]
cat("\nAblation: RPS lost when the term is dropped and the model refitted (positive = the term helps), pooled over 3 folds\n")
print(dcast(abp, stat ~ dropped, value.var = "rps_cost")); print(abp[order(stat, dropped)], nrows = 30)

# ---- calibration and the charter's secondary metrics, charter folds ----
R <- rbindlist(rows)[fold %in% folds]
R[, pos_group := fcase(pos == "Goalkeeper", "GK", pos %in% c("Defender", "Wing Back"), "DEF",
                       pos %in% c("Defensive Midfielder", "Midfielder", "Attacking Midfielder"), "MID", pos == "Striker", "FWD", default = "other")]
R[, m5_band := cut(m5, c(-Inf, 30, 60, 89, Inf), labels = c("1-30", "31-60", "61-89", "90"))]
R[, strength := cut(shot_share, quantile(shot_share, c(0, 1/3, 2/3, 1), na.rm = TRUE), labels = c("weak third", "middle third", "strong third"), include.lowest = TRUE)]
pge <- function(t, mu, size) 1 - ifelse(is.finite(size), pnbinom(t - 1, size = pmin(size, 1e8), mu = mu), ppois(t - 1, mu))
ll <- function(p, o) { p <- pmin(pmax(p, 1e-6), 1 - 1e-6); -mean(o * log(p) + (1 - o) * log(1 - p)) }
sec <- R[, {
  o <- list()
  for (t in 1:3) { o[[paste0("ll", t, "_b2")]] <- ll(pge(t, mu_b2, size_b2), y >= t); o[[paste0("ll", t, "_model")]] <- ll(pge(t, mu_m, size_m), y >= t) }
  lapply(o, round, 4)
}, by = stat]
cat("\nLog loss of P(1+), P(2+), P(3+), lower is better, 3 folds pooled\n"); print(sec)
slice_bias <- function(v) R[!is.na(get(v)), .(n = .N, actual = round(mean(y), 3), bias_b2 = round(mean(mu_b2 - y), 3), bias_model = round(mean(mu_m - y), 3)),
                            by = c("stat", v)][order(stat, get(v))]
cat("\nBias by slice (mean forecast - actual per player-match; closer to 0 is better)\n")
for (v in c("pos_group", "m5_band", "strength")) { cat("--", v, "\n"); print(slice_bias(v), nrows = 100) }
R[, p1_m := pge(1, mu_m, size_m)]
cal <- R[, .(n = .N, pred = round(mean(p1_m), 3), actual = round(mean(y >= 1), 3)), by = .(stat, tenth = pmin(floor(p1_m * 10), 9))][order(stat, tenth)]
cat("\nCalibration of the model's P(1+) in tenths (predicted vs actual share; closer is better)\n"); print(cal, nrows = 100)
cm <- rbindlist(rows)[stat == "clearances" & fold %in% c("2024-2025", "2025-2026")]
cm[, month := format(as.Date(base$md[match(match_id, base$match_id)]), "%Y-%m")]
cat("\nClearances by month: actual, bias of baseline 2 and the model\n")
print(cm[, .(n = .N, actual = round(mean(y), 3), bias_b2 = round(mean(mu_b2 - y), 3), bias_model = round(mean(mu_m - y), 3)), by = month][order(month)], nrows = 30)

op_dir <- Sys.getenv("STATGLM_OUT", "")
if (nzchar(op_dir)) { dir.create(op_dir, showWarnings = FALSE, recursive = TRUE)
  fwrite(out, file.path(op_dir, "folds.csv")); fwrite(pool, file.path(op_dir, "pooled.csv")); fwrite(cf, file.path(op_dir, "coefs.csv")); cat("wrote", op_dir, "\n") }
