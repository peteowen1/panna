# Score the version-0 minutes rule (pannaverse docs/plans/PLAYER-STAT-MODEL.md section 2) on the charter's
# three EPL test folds (2023-24, 2024-25, 2025-26; 2026-27 to 22 Nov shown as exploratory), two ways:
#
#   A. The charter's minutes target: a distribution over bands 0, 1-30, 31-60, 61-89, 90+ for every player
#      in the team's recent squads (listed in any of the team's last 10 matches, any competition), so
#      "did not play" is in it. Baseline: his band frequencies over the team's last 5 matches.
#   B. The input the stat forecasts need: minutes GIVEN he plays (stat rows are 1+ minute by definition),
#      as a two-part mixture, start (P(start | plays), his minutes when he starts) or came on. Baseline 2
#      from 01_score_baseline2.R is rescored with that mixture in place of the last-5 average, on the same
#      rows, and section 7's numbers are reproduced first (shots 2025-26 must read 0.4732).
#
# Variants, one change each (all use half-life 5 team matches and cup/European weight 0.3, Pete's
# placeholders, not fitted; a team match he was not listed for, or sat on the bench, counts as not starting):
#   v0  the rule as written: shares over this season's team matches only; minutes 80 / 20 where he has none.
#   v1  v0 + split "not in the squad" from "on the bench": P(start) = P(in squad) x P(start | in squad),
#       with P(in squad) on a short memory (half-life 2 team matches), so a settled starter who was out
#       early in the season is back to a starter's share once he is back in the squad.
#   v2  v1 + history carried across seasons (the last 40 team matches, decayed), instead of resetting at July.
#
# Hand-run, reads only. From PowerShell (arrow segfaults under Git Bash R):
#   $env:PLAYER_STATS_PARQUET = "<opta_player_stats.parquet>"
#   $env:SKILLS_WEEKLY_PARQUET = "<opta_skills_weekly.parquet>"
#   Rscript data-raw/player-stat-preds/02_score_minutes_v0.R
# Optional: $env:MINUTES_OUT = "<dir>" writes the result tables as CSV.
# Nothing after 23 Nov 2026 is read (the holdout).

suppressMessages({library(arrow); library(dplyr); library(data.table)})
st <- c(shots = "totalScoringAtt", shots_on_target = "ontargetScoringAtt", tackles = "totalTackle",
        fouls = "fouls", clearances = "totalClearance", yellow = "yellowCard")
sk <- c(shots = "shots_p90", shots_on_target = "shots_on_target_p90", tackles = "tackles_p90",
        fouls = "fouls_p90", clearances = "clearances_p90", yellow = "yellow_cards_p90")
folds <- c("2023-2024", "2024-2025", "2025-2026")
explore <- "2026-2027"
prev_of <- c("2023-2024" = "2022-2023", "2024-2025" = "2023-2024", "2025-2026" = "2024-2025", "2026-2027" = "2025-2026")
HOLDOUT <- as.Date("2026-11-23")
GRID_EPOCH <- as.Date("2000-01-03")
HL <- 5; CUPW <- 0.3; HL_SQ <- 2          # placeholders (section 2), not fitted
WIN <- 40L; POP_WIN <- 10L                # history window and squad-population window, in team matches
M_START0 <- 80; M_SUB0 <- 20              # section 2 defaults where he has no starts / sub appearances
LEAGUES <- c("EPL", "Championship", "League_One", "League_Two")   # weight 1; every other competition CUPW
band_of <- function(m) findInterval(m, c(1, 31, 61, 90))          # 0, 1-30, 31-60, 61-89, 90+ -> 0..4

stats_path  <- Sys.getenv("PLAYER_STATS_PARQUET", "../pannadata/data/opta/opta_player_stats.parquet")
skills_path <- Sys.getenv("SKILLS_WEEKLY_PARQUET", "../pannadata/data/opta/opta_skills_weekly.parquet")
stopifnot(file.exists(stats_path), file.exists(skills_path))

# ---- every squad row (starters, subs who came on, unused subs) since July 2021 ----
ds <- open_dataset(stats_path)
cols <- intersect(c("match_id", "match_date", "player_id", "player_name", "team_id", "competition", "season",
                    "position", "gameStarted", "minsPlayed", unname(st)), names(ds$schema))
a <- ds |> filter(match_date >= "2021-07-01") |> select(all_of(cols)) |> collect() |> as.data.table()
for (w in c("gameStarted", "minsPlayed", st)) { set(a, j = w, value = suppressWarnings(as.numeric(a[[w]]))); set(a, which(is.na(a[[w]])), w, 0) }
a[, md := as.Date(substr(as.character(match_date), 1, 10))]
a <- a[md < HOLDOUT & !is.na(team_id) & nzchar(team_id) & !is.na(player_id) & nzchar(player_id)]
a <- unique(a, by = c("match_id", "team_id", "player_id"))
a[, status := fifelse(gameStarted == 1, "start", fifelse(minsPlayed > 0, "sub", "bench"))]
cat(sprintf("squad rows %s, %s to %s; status counts:\n", format(nrow(a), big.mark = ","), min(a$md), max(a$md)))
print(a[, .N, by = status])

# ---- section 7 rows, rebuilt exactly as 01_score_baseline2.R does ----
seasons_in <- c("2022-2023", "2023-2024", "2024-2025", "2025-2026", "2022", "2023", "2024", "2025", "2026")
d <- a[season %in% seasons_in & minsPlayed > 0]
cat(sprintf("played rows (01's input) %s\n", format(nrow(d), big.mark = ",")))
pos <- d[position != "Substitute", .N, by = .(player_id, position)][order(-N)][, .SD[1], by = player_id][, .(player_id, pos = position)]
d <- merge(d, pos, by = "player_id", all.x = TRUE); d[is.na(pos), pos := "Unknown"]
setorder(d, player_id, md)
d[, m5 := shift(frollmean(minsPlayed, 5, partial = TRUE)), by = player_id]
d[, prior_apps_season := seq_len(.N) - 1L, by = .(player_id, season)]
# 2026-27 (exploratory) rows: 01 did not load that season, so add it the same way for display only
d27 <- a[season == explore & minsPlayed > 0]
d27 <- merge(d27, pos, by = "player_id", all.x = TRUE); d27[is.na(pos), pos := "Unknown"]
d27 <- rbind(d[, names(d27), with = FALSE], d27)[order(player_id, md)]
d27[, m5 := shift(frollmean(minsPlayed, 5, partial = TRUE)), by = player_id]
d27[, prior_apps_season := seq_len(.N) - 1L, by = .(player_id, season)]
d27 <- d27[season == explore]

skw <- as.data.table(read_parquet(skills_path, col_select = c("snapshot_date", "player_id", unname(sk))))
skw[, snapshot_date := as.Date(snapshot_date)]
for (s in names(sk)) set(skw, j = sk[[s]], value = as.numeric(skw[[sk[[s]]]]))
attach_skill <- function(x) { x[, snapshot_date := GRID_EPOCH + (as.integer(md - GRID_EPOCH) %/% 7L) * 7L]; merge(x, skw, by = c("player_id", "snapshot_date"), all.x = TRUE) }
d <- attach_skill(d); d27 <- attach_skill(d27)
dd_all <- rbind(d, d27, fill = TRUE)

# ---- team-match index and the history behind every EPL team match ----
tm <- unique(a[, .(team_id, match_id, md, competition, season)], by = c("team_id", "match_id"))
setorder(tm, team_id, md, match_id); tm[, j := seq_len(.N), by = team_id]
tg <- tm[competition == "EPL" & season %in% c("2022-2023", folds, explore)]
tg[, season_start := as.Date(paste0(substr(season, 1, 4), "-07-01"))]
pairs <- tg[, .(i = if (j > 1L) seq.int(max(1L, j - WIN), j - 1L) else integer(0)), by = .(team_id, j)]
pairs[, k := j - i]
pairs[tm, on = .(team_id, i = j), `:=`(match_id_i = i.match_id, md_i = i.md, comp_i = i.competition)]
pairs[tg, on = .(team_id, j), `:=`(match_id_j = i.match_id, md_j = i.md, season_j = i.season, season_start = i.season_start)]
stopifnot(all(pairs$md_i < pairs$md_j))
ros <- a[, .(team_id, match_id, player_id, status, mins = minsPlayed)]
cand <- unique(ros[pairs[k <= POP_WIN, .(team_id, j, match_id = match_id_i)], on = .(team_id, match_id), nomatch = 0L][, .(team_id, j, player_id)])
h <- cand[pairs, on = .(team_id, j), allow.cartesian = TRUE, nomatch = 0L]
h[ros, on = .(team_id, match_id_i = match_id, player_id), `:=`(status = i.status, mins = i.mins)]
h[is.na(status), status := "absent"]
h[, `:=`(st1 = as.numeric(status == "start"), sb1 = as.numeric(status == "sub"), sq1 = as.numeric(status != "absent"),
         cw = fifelse(comp_i %in% LEAGUES, 1, CUPW), this_season = md_i >= season_start)]
h[, `:=`(w = 0.5^((k - 1) / HL) * cw, wsq = 0.5^((k - 1) / HL_SQ) * cw)]
cat(sprintf("EPL team matches %d; candidate player x team-match rows %s; history rows %s\n",
            nrow(tg), format(nrow(cand), big.mark = ","), format(nrow(h), big.mark = ",")))

# Band distributions given a start / given came on: his own, shrunk to EPL 2022-23 (before every test fold)
# with a weight of 2 matches. 2022-23 is fold 1's training season, so no test-season data enters.
pop <- a[competition == "EPL" & season == "2022-2023" & status != "bench"]
pop_start <- tabulate(band_of(pop[status == "start", minsPlayed]), 4L) / pop[status == "start", .N]
pop_sub   <- tabulate(band_of(pop[status == "sub", minsPlayed]), 4L) / pop[status == "sub", .N]
cat("EPL 2022-23 band shares given a start (1-30, 31-60, 61-89, 90+):", round(pop_start, 3), "\n")
cat("EPL 2022-23 band shares given came on:                           ", round(pop_sub, 3), "\n")

agg <- function(x, split) {
  x[, {
    sw <- sum(w)
    if (split) {
      psq <- sum(wsq * sq1) / sum(wsq); den <- sum(w * sq1)
      ps <- if (den > 0) psq * sum(w * st1) / den else 0; psub <- if (den > 0) psq * sum(w * sb1) / den else 0
    } else { ps <- sum(w * st1) / sw; psub <- sum(w * sb1) / sw }
    ms <- if (any(st1 == 1)) mean(mins[st1 == 1]) else M_START0
    msb <- if (any(sb1 == 1)) mean(mins[sb1 == 1]) else M_SUB0
    bs <- (tabulate(band_of(mins[st1 == 1]), 4L) + 2 * pop_start) / (sum(st1) + 2)
    bb <- (tabulate(band_of(mins[sb1 == 1]), 4L) + 2 * pop_sub) / (sum(sb1) + 2)
    pb <- ps * bs + psub * bb
    list(ps = ps, psub = psub, ms = ms, msb = msb, m_default = !any(st1 == 1) || !any(sb1 == 1),
         p0 = 1 - ps - psub, p1 = pb[1], p2 = pb[2], p3 = pb[3], p4 = pb[4])
  }, by = .(team_id, j, player_id)]
}
v0 <- agg(h[this_season == TRUE], split = FALSE)
v1 <- agg(h[this_season == TRUE], split = TRUE)
v2 <- agg(h, split = TRUE)
# Players listed in the last 10 team matches but with no this-season team match: v0/v1 have no history for
# them, which the rule counts as zero shares (every this-season team match "missed").
fill_zero <- function(v) {
  v <- merge(cand, v, by = c("team_id", "j", "player_id"), all.x = TRUE)
  v[is.na(ps), `:=`(ps = 0, psub = 0, ms = M_START0, msb = M_SUB0, m_default = TRUE, p0 = 1, p1 = 0, p2 = 0, p3 = 0, p4 = 0)]
  v
}
v0 <- fill_zero(v0); v1 <- fill_zero(v1); v2 <- fill_zero(v2)

# ---- A. minutes target, bands, on the squad population ----
ev <- cand[tg[, .(team_id, j, match_id = match_id, md, season)], on = .(team_id, j), nomatch = 0L]
n_this <- pairs[md_i >= season_start, .(n_this = .N), by = .(team_id, j)]
ev <- merge(ev, n_this, by = c("team_id", "j"), all.x = TRUE)[!is.na(n_this) & n_this >= 1]
ev[ros, on = .(team_id, match_id, player_id), `:=`(status = i.status, mins = i.mins)]
ev[is.na(status), `:=`(status = "absent", mins = 0)]
ev[, band := band_of(mins)]
l5 <- h[k <= 5, .(q0 = mean(band_of(fifelse(status %in% c("start", "sub"), mins, 0)) == 0),
                  q1 = mean(fifelse(status %in% c("start", "sub"), band_of(mins), 0L) == 1),
                  q2 = mean(fifelse(status %in% c("start", "sub"), band_of(mins), 0L) == 2),
                  q3 = mean(fifelse(status %in% c("start", "sub"), band_of(mins), 0L) == 3),
                  q4 = mean(fifelse(status %in% c("start", "sub"), band_of(mins), 0L) == 4)), by = .(team_id, j, player_id)]
rps_band <- function(P, y) { C <- t(apply(P[, 1:4, drop = FALSE], 1, cumsum)); Y <- outer(y, 0:3, "<="); rowSums((C - Y)^2) }
ev <- merge(ev, l5, by = c("team_id", "j", "player_id"), all.x = TRUE)
r_l5 <- rps_band(as.matrix(ev[, .(q0, q1, q2, q3, q4)]), ev$band)
outside <- a[competition == "EPL" & minsPlayed > 0 & season %in% c(folds, explore)][!ev, on = .(match_id, team_id, player_id)]
minutes_res <- list(); se_min <- list()
for (vn in c("v0", "v1", "v2")) {
  v <- get(vn); e <- merge(ev[, .(team_id, j, player_id, match_id, season, band, status)], v, by = c("team_id", "j", "player_id"))
  setkey(e, team_id, j, player_id); stopifnot(nrow(e) == nrow(ev))
  r <- rps_band(as.matrix(e[, .(p0, p1, p2, p3, p4)]), e$band)
  o <- order(ev$team_id, ev$j, ev$player_id); rl <- r_l5[o]; eo <- ev[o]
  for (f in c(folds, explore)) {
    ix <- eo$season == f; dd <- r[ix] - rl[ix]; mt <- tapply(dd, eo$match_id[ix], sum)
    minutes_res[[length(minutes_res) + 1L]] <- data.table(variant = vn, fold = f, n = sum(ix), played = sum(eo$band[ix] > 0),
      rps_last5_bands = round(mean(rl[ix]), 4), rps_rule = round(mean(r[ix]), 4), rule_minus_last5 = round(mean(dd), 4),
      se = round(sd(mt) * sqrt(length(mt)) / sum(ix), 4), mean_p_start = round(mean(e$ps[ix]), 3), actual_start = round(mean(e$status[ix] == "start"), 3))
    if (f %in% folds) se_min[[length(se_min) + 1L]] <- data.table(variant = vn, fold = f, match_id = names(mt), d = as.numeric(mt), n = sum(ix))
  }
}
cat("\n=== A. Minutes bands (0, 1-30, 31-60, 61-89, 90+): ranked probability score per squad player-match, lower is better ===\n")
cat(sprintf("population: listed in the team's last 10 matches, team has 1+ match this season. EPL 1+ minute rows outside it: %d of %d\n",
            nrow(outside), a[competition == "EPL" & minsPlayed > 0 & season %in% c(folds, explore), .N]))
print(rbindlist(minutes_res), nrows = 100)
pm_min <- rbindlist(se_min)[, .(gain_vs_last5 = round(-sum(d) / sum(n[!duplicated(fold)]), 4),
                                se = round(sd(d) * sqrt(.N) / sum(n[!duplicated(fold)]), 4)), by = variant]
cat("Pooled over the 3 folds: gain over last-5 band frequencies (positive = better), match-resampled SE\n"); print(pm_min)

# ---- B. stat forecasts: baseline 2 with the minutes mixture ----
K <- 0:15
cdf_nb <- function(mu, size) { M <- matrix(rep(K, each = length(mu)), ncol = length(K)); if (is.finite(size)) pnbinom(M, size = size, mu = mu) else ppois(M, mu) }
rps_cdf <- function(Fm, y) rowSums((Fm - outer(y, K, "<="))^2)
nb_size <- function(y, mu) { ex <- sum((y - mu)^2 - mu); if (ex <= 0) Inf else sum(mu^2) / ex }
mix_of <- function(x, v) {
  x <- merge(x, v[, .(match_id, player_id, ps, psub, ms, msb)], by = c("match_id", "player_id"), all.x = TRUE)
  x[, fallback := is.na(ps) | (ps + psub) <= 0]
  x[, pp := fifelse(fallback, NA_real_, ps / (ps + psub))]
  x
}
vmap <- lapply(list(v0 = v0, v1 = v1, v2 = v2), function(v) merge(v, tg[, .(team_id, j, match_id)], by = c("team_id", "j")))
stat_res <- list(); se_stat <- list()
for (f in c(folds, explore)) {
  prev <- prev_of[[f]]
  tr <- dd_all[competition == "EPL" & season == prev]
  pm <- tr[, c(list(n_pm = .N), lapply(.SD, function(x) sum(x) / sum(minsPlayed) * 90)), by = pos, .SDcols = unname(st)]
  setnames(pm, unname(st), paste0("pm_", unname(st)))
  ev2 <- merge(dd_all[competition == "EPL" & season == f & prior_apps_season >= 1], pm, by = "pos", all.x = TRUE)[!is.na(n_pm)]
  trn <- merge(tr[prior_apps_season >= 1], pm, by = "pos", all.x = TRUE)[!is.na(n_pm)]
  for (vn in c("v0", "v1", "v2")) {
    e <- mix_of(copy(ev2), vmap[[vn]]); t2 <- mix_of(copy(trn), vmap[[vn]])
    for (nm in names(st)) {
      s <- st[[nm]]; kk <- sk[[nm]]
      fill <- function(x) { m <- x[[kk]]; m[is.na(m)] <- x[[paste0("pm_", s)]][is.na(m)]; m }
      size_b2 <- nb_size(trn[[s]], pmax(fill(trn) * trn$m5 / 90, 0.01))
      r2 <- fill(e); y <- e[[s]]
      F2 <- cdf_nb(pmax(r2 * e$m5 / 90, 0.01), size_b2); a2 <- rps_cdf(F2, y)
      # mixture: start with prob pp (his start minutes), came on otherwise; last-5 average where no history
      mean_mix <- function(x, r) fifelse(x$fallback, r * x$m5 / 90, r * (x$pp * x$ms + (1 - x$pp) * x$msb) / 90)
      rt <- fill(t2); size_mx <- nb_size(t2[[s]], pmax(mean_mix(t2, rt), 0.01))
      Fs <- cdf_nb(pmax(r2 * fifelse(e$fallback, e$m5, e$ms) / 90, 0.01), size_mx)
      Fb <- cdf_nb(pmax(r2 * fifelse(e$fallback, e$m5, e$msb) / 90, 0.01), size_mx)
      w1 <- fifelse(e$fallback, 1, e$pp); Fm <- w1 * Fs + (1 - w1) * Fb
      am <- rps_cdf(Fm, y)
      at <- rps_cdf(cdf_nb(pmax(r2 * e$minsPlayed / 90, 0.01), size_b2), y)
      dd <- am - a2; mt <- tapply(dd, e$match_id, sum)
      stat_res[[length(stat_res) + 1L]] <- data.table(variant = vn, fold = f, stat = nm, n = length(y), fallback = sum(e$fallback),
        rps_b2_last5_mins = round(mean(a2), 4), rps_b2_minutes_rule = round(mean(am), 4), rule_minus_last5 = round(mean(dd), 4),
        se = round(sd(mt) * sqrt(length(mt)) / length(dd), 4), rps_b2_true_mins = round(mean(at), 4),
        share_of_gap_closed = round((mean(a2) - mean(am)) / (mean(a2) - mean(at)), 3))
      if (f %in% folds) se_stat[[length(se_stat) + 1L]] <- data.table(variant = vn, fold = f, stat = nm, match_id = names(mt), d = as.numeric(mt), n = length(dd))
    }
  }
}
sr <- rbindlist(stat_res)
chk <- sr[variant == "v0" & fold == "2025-2026" & stat == "shots", rps_b2_last5_mins]
cat(sprintf("\nReproduction check: baseline 2 shots 2025-26 = %.4f (section 7: 0.4732)\n", chk))
stopifnot(abs(chk - 0.4732) < 5e-5)
cat("\n=== B. Stat forecasts: baseline 2 with last-5 minutes vs with the minutes rule. RPS per player-match, lower is better ===\n")
cat("share_of_gap_closed = how much of the gap between last-5 minutes and TRUE minutes the rule closes (1 = all of it)\n")
print(sr, nrows = 200)
ps_ <- rbindlist(se_stat)[, .(gain = round(-sum(d) / sum(n[!duplicated(fold)]), 4), se = round(sd(d) * sqrt(.N) / sum(n[!duplicated(fold)]), 4)), by = .(variant, stat)]
fb <- sr[fold %in% folds, .(folds_better = sum(rule_minus_last5 < 0)), by = .(variant, stat)]
ps_ <- merge(ps_, fb, by = c("variant", "stat"))
cat("Pooled over the 3 folds: gain of the minutes rule over last-5 minutes inside baseline 2 (RPS, positive = better)\n"); print(ps_)

# ---- P(start) calibration in tenths, v1 and v2, on the squad population (charter folds) ----
cal <- rbindlist(lapply(c("v1", "v2"), function(vn) {
  e <- merge(ev[season %in% folds], get(vn), by = c("team_id", "j", "player_id"))
  last <- h[k == 1, .(team_id, j, player_id, last_status = status)]
  e <- merge(e, last, by = c("team_id", "j", "player_id"), all.x = TRUE)
  listings <- h[status != "absent", .(n_listed = .N), by = .(team_id, j, player_id)]
  e <- merge(e, listings, by = c("team_id", "j", "player_id"), all.x = TRUE); e[is.na(n_listed), n_listed := 0L]
  e[, slice := fcase(n_this <= 4, "early season (team's 1st-4th match)", n_listed <= 5, "new at club (<=5 listings in 40)",
                     !last_status %in% c("start", "sub"), "missed last team match", default = "other")]
  rbind(e[, .(variant = vn, slice = "all", n = .N, pred = round(mean(ps), 3), actual = round(mean(status == "start"), 3)), by = .(tenth = pmin(floor(ps * 10), 9))],
        e[, .(variant = vn, tenth = NA_real_, n = .N, pred = round(mean(ps), 3), actual = round(mean(status == "start"), 3)), by = slice])
}), use.names = TRUE)
cat("\n=== P(start) calibration: predicted vs actual start rate, by tenth of prediction and by slice (closer = better) ===\n")
print(cal[order(variant, slice, tenth)], nrows = 100)

# ---- the eight walked rows (section 2a), 2026-27 exploratory ----
if ("player_name" %in% names(a)) {
  pats <- c("Barry", "Evanilson", "Guessand", "Furlong", "de Ligt", "Walton", "Branthwaite", "Mu.{1,2}oz")
  anc <- a[competition == "EPL" & md >= as.Date("2026-11-21") & grepl(paste(pats, collapse = "|"), player_name)]
  anc <- anc[, .(team_id, match_id, player_id, player_name, md, status, mins = minsPlayed)]
  anc <- merge(anc, tg[, .(team_id, match_id, j)], by = c("team_id", "match_id"))
  for (vn in c("v0", "v1", "v2")) {
    v <- get(vn)[, .(team_id, j, player_id, ps = round(ps, 2), e_min = round(ps * ms + psub * msb), e_min_if_plays = round((ps * ms + psub * msb) / pmax(ps + psub, 1e-9)))]
    setnames(v, c("ps", "e_min", "e_min_if_plays"), paste0(vn, c("_p_start", "_exp_min", "_min_if_plays")))
    anc <- merge(anc, v, by = c("team_id", "j", "player_id"), all.x = TRUE)
  }
  cat("\n=== The walked rows: P(start), expected minutes, expected minutes if he plays; actual in `mins` ===\n")
  print(anc[, !c("team_id", "match_id", "player_id", "j")])
}

op <- Sys.getenv("MINUTES_OUT", "")
if (nzchar(op)) {
  dir.create(op, showWarnings = FALSE, recursive = TRUE)
  fwrite(rbindlist(minutes_res), file.path(op, "minutes_bands.csv")); fwrite(sr, file.path(op, "stats_with_minutes.csv"))
  fwrite(ps_, file.path(op, "stats_pooled.csv")); fwrite(cal, file.path(op, "p_start_calibration.csv"))
  cat("wrote", op, "\n")
}
