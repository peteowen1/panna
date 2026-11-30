# Score baseline 2 (weekly skill x minutes, negative binomial) against baseline 1 (last 5 appearances,
# Poisson) and the position average, on the charter's three EPL test folds: 2023-24, 2024-25, 2025-26.
#
# Charter v1: pannaverse docs/plans/PLAYER-STAT-MODEL.md section 3. Results go in section 7.
# - Rate sources: baseline 1 = his per-90 over his last 5 appearances (any competition); baseline 2 =
#   his per-90 skill from opta_skills_weekly.parquet (P1) at the Monday snapshot of the match's week,
#   built only from matches before that Monday; position average = the previous season's EPL per-90
#   for his usual starting slot.
# - Minutes forecast: the SAME for all three (his last-5 average), so only the rate differs. Each is
#   also scored with the true minutes, to show how much is left in minutes.
# - Ladder: Poisson for baseline 1 and the position average; baseline 2 negative binomial with one
#   dispersion per stat, fitted by moments on the previous EPL season (no test-season data).
# - Rows: EPL player-matches with 1+ minute and at least one earlier appearance that season (as in
#   00_score_simple_baselines.R). A player with no skill row gets the position average (counted).
# - Metric: ranked probability score per player-match, lower is better; paired difference with a
#   standard error that resamples whole matches.
# Nothing after 23 Nov 2026 is read (the holdout).
#
# Hand-run, reads only. From PowerShell (arrow segfaults under Git Bash R):
#   $env:PLAYER_STATS_PARQUET = "<opta_player_stats.parquet>"
#   $env:SKILLS_WEEKLY_PARQUET = "<opta_skills_weekly.parquet>"
#   Rscript data-raw/player-stat-preds/01_score_baseline2.R
# Optional: $env:BASELINE2_OUT = "<csv path>" writes the results table.

suppressMessages({library(arrow); library(dplyr); library(data.table)})
st <- c(shots = "totalScoringAtt", shots_on_target = "ontargetScoringAtt", tackles = "totalTackle",
        fouls = "fouls", clearances = "totalClearance", yellow = "yellowCard")
sk <- c(shots = "shots_p90", shots_on_target = "shots_on_target_p90", tackles = "tackles_p90",
        fouls = "fouls_p90", clearances = "clearances_p90", yellow = "yellow_cards_p90")
folds <- c("2023-2024", "2024-2025", "2025-2026")
HOLDOUT <- as.Date("2026-11-23")
GRID_EPOCH <- as.Date("2000-01-03")   # 08b's Monday grid

stats_path  <- Sys.getenv("PLAYER_STATS_PARQUET", "../pannadata/data/opta/opta_player_stats.parquet")
skills_path <- Sys.getenv("SKILLS_WEEKLY_PARQUET", "../pannadata/data/opta/opta_skills_weekly.parquet")
stopifnot(file.exists(stats_path), file.exists(skills_path))

# ---- box scores: every competition, seasons 2022-23 to 2025-26 (+ calendar-year labels) ----
ds <- open_dataset(stats_path)
seasons_in <- c("2022-2023", "2023-2024", "2024-2025", "2025-2026", "2022", "2023", "2024", "2025", "2026")
d <- ds |> filter(season %in% seasons_in) |>
  select(all_of(c("match_id", "match_date", "player_id", "competition", "season", "position", "minsPlayed", unname(st)))) |>
  collect() |> as.data.table()
for (w in c("minsPlayed", st)) { set(d, j = w, value = suppressWarnings(as.numeric(d[[w]]))); set(d, which(is.na(d[[w]])), w, 0) }
d[, md := as.Date(substr(as.character(match_date), 1, 10))]
d <- d[minsPlayed > 0 & md < HOLDOUT]
cat(sprintf("box-score rows %s, %s to %s; EPL rows by season:\n", format(nrow(d), big.mark = ","), min(d$md), max(d$md)))
print(d[competition == "EPL", .N, by = season][order(season)])

pos <- d[position != "Substitute", .N, by = .(player_id, position)][order(-N)][, .SD[1], by = player_id][, .(player_id, pos = position)]
d <- merge(d, pos, by = "player_id", all.x = TRUE); d[is.na(pos), pos := "Unknown"]
setorder(d, player_id, md)
for (s in st) d[, paste0("r5_", s) := { cs <- shift(frollsum(get(s), 5, partial = TRUE)); cm <- shift(frollsum(minsPlayed, 5, partial = TRUE)); cs / cm * 90 }, by = player_id]
d[, m5 := shift(frollmean(minsPlayed, 5, partial = TRUE)), by = player_id]
d[, prior_apps_season := seq_len(.N) - 1L, by = .(player_id, season)]

# ---- weekly skills: the snapshot of the match's week ----
skw <- as.data.table(read_parquet(skills_path, col_select = c("snapshot_date", "player_id", unname(sk))))
skw[, snapshot_date := as.Date(snapshot_date)]
stopifnot(all(as.integer(skw$snapshot_date - GRID_EPOCH) %% 7L == 0L | skw$snapshot_date == max(skw$snapshot_date)))
cat(sprintf("weekly skills: %s rows, %d dates, %s to %s\n", format(nrow(skw), big.mark = ","),
            uniqueN(skw$snapshot_date), min(skw$snapshot_date), max(skw$snapshot_date)))
d[, snapshot_date := GRID_EPOCH + (as.integer(md - GRID_EPOCH) %/% 7L) * 7L]
for (s in names(sk)) set(skw, j = sk[[s]], value = as.numeric(skw[[sk[[s]]]]))
d <- merge(d, skw, by = c("player_id", "snapshot_date"), all.x = TRUE)

rps_pois <- function(y, mu) { K <- 0:15; vapply(seq_along(y), function(i) sum((ppois(K, mu[i]) - (y[i] <= K))^2), numeric(1)) }
rps_nb <- function(y, mu, size) {
  if (!is.finite(size)) return(rps_pois(y, mu))
  K <- 0:15; vapply(seq_along(y), function(i) sum((pnbinom(K, size = size, mu = mu[i]) - (y[i] <= K))^2), numeric(1))
}
nb_size <- function(y, mu) { ex <- sum((y - mu)^2 - mu); if (ex <= 0) Inf else sum(mu^2) / ex }

res <- list(); se_rows <- list()
for (f in folds) {
  prev <- folds_prev <- c("2023-2024" = "2022-2023", "2024-2025" = "2023-2024", "2025-2026" = "2024-2025")[[f]]
  tr <- d[competition == "EPL" & season == prev]
  pm <- tr[, c(list(n_pm = .N), lapply(.SD, function(x) sum(x) / sum(minsPlayed) * 90)), by = pos, .SDcols = unname(st)]
  setnames(pm, unname(st), paste0("pm_", unname(st)))
  ev <- merge(d[competition == "EPL" & season == f & prior_apps_season >= 1], pm, by = "pos", all.x = TRUE)
  ev <- ev[!is.na(n_pm)]
  trn <- merge(tr[prior_apps_season >= 1], pm, by = "pos", all.x = TRUE)[!is.na(n_pm)]
  for (nm in names(st)) {
    s <- st[[nm]]; k <- sk[[nm]]
    fill <- function(x) { m <- x[[k]]; m[is.na(m)] <- x[[paste0("pm_", s)]][is.na(m)]; m }
    # dispersion from the previous season, baseline-2 means there
    size <- nb_size(trn[[s]], pmax(fill(trn) * trn$m5 / 90, 0.01))
    r2 <- fill(ev)
    mu1 <- pmax(ev[[paste0("r5_", s)]] * ev$m5 / 90, 0.01)
    mu2 <- pmax(r2 * ev$m5 / 90, 0.01)
    mu3 <- pmax(ev[[paste0("pm_", s)]] * ev$m5 / 90, 0.01)
    y <- ev[[s]]
    a1 <- rps_pois(y, mu1); a2 <- rps_nb(y, mu2, size); a2p <- rps_pois(y, mu2); a3 <- rps_pois(y, mu3)
    a2t <- rps_nb(y, pmax(r2 * ev$minsPlayed / 90, 0.01), size)
    dd <- a2 - a1; mt <- tapply(dd, ev$match_id, sum); se <- sd(mt) * sqrt(length(mt)) / length(dd)
    dd3 <- a2 - a3; mt3 <- tapply(dd3, ev$match_id, sum); se3 <- sd(mt3) * sqrt(length(mt3)) / length(dd3)
    res[[length(res) + 1L]] <- data.table(fold = f, stat = nm, n = length(y), no_skill_row = sum(is.na(ev[[k]])),
      mean_actual = round(mean(y), 3), nb_size = round(size, 2),
      rps_b1_last5 = round(mean(a1), 4), rps_b2_skill_nb = round(mean(a2), 4), rps_b2_skill_pois = round(mean(a2p), 4),
      rps_pos_mean = round(mean(a3), 4), b2_minus_b1 = round(mean(dd), 4), se_b1 = round(se, 4),
      b2_minus_pos = round(mean(dd3), 4), se_pos = round(se3, 4), rps_b2_true_mins = round(mean(a2t), 4),
      bias_b2 = round(mean(mu2 - y), 3))
    se_rows[[length(se_rows) + 1L]] <- data.table(fold = f, stat = nm, match_id = names(mt), d_b1 = as.numeric(mt), n = length(dd))
  }
}
out <- rbindlist(res)
print(out, nrows = 100)
# Pooled over the three folds: paired gain vs baseline 1 and its match-resampled standard error.
pool <- rbindlist(se_rows)[, .(gain = -sum(d_b1) / sum(n[!duplicated(fold)]), se = sd(d_b1) * sqrt(.N) / sum(n[!duplicated(fold)]),
                              folds_better = NA_integer_), by = stat]
pool[, folds_better := out[, .(fb = sum(b2_minus_b1 < 0)), by = stat][pool, fb, on = "stat"]]
pool[, `:=`(gain = round(gain, 4), se = round(se, 4), beats_bar = folds_better >= 2 & gain > 2 * se)]
cat("\nPooled: baseline 2 better than baseline 1 by `gain` RPS (positive = better); bar = 2 of 3 folds AND gain > 2 SE\n")
print(pool)
op <- Sys.getenv("BASELINE2_OUT", "")
if (nzchar(op)) { fwrite(out, op); cat("wrote", op, "\n") }
