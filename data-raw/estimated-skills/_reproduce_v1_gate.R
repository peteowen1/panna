# _reproduce_v1_gate.R
# Faithfully reproduce the review's OWN "v1" construction (pannaverse
# docs/reviews/DEFENSIVE-RATING-INVESTIGATION-2026-09-15.md), which is NOT the
# same thing as production DSR with territory features added/swapped in.
#
# Their v1: role8-normalised + territory-normalised defensive VOLUME features,
# aggregated to TEAM-MATCH grain (minutes-weighted sum, matching
# .add_territory_features()'s own convention), regressed against the team's
# ACTUAL xG conceded that match (a separate, narrow, purpose-built model --
# NOT production DSR's 500+-candidate elastic net with team-strength RAPM
# controls already in it). Per-player credit is then the player's own
# role8+territory-adjusted contribution, weighted by the fitted coefficient.
#
# Four arms, matching their table exactly:
#   raw                      -- no role8, no territory
#   role8 alone              -- role8-normalised, raw territory (i.e. no adjustment)
#   territory alone          -- territory-adjusted, no role8 centering
#   both (v1)                -- role8-normalised AND territory-adjusted
#
# Reference: career_panna.parquet's panna_defense, Spearman among CBs.
# Target reproduction: raw ~ -0.229, both (v1) ~ +0.346.
#
# Usage (from panna/): Rscript data-raw/estimated-skills/_reproduce_v1_gate.R

suppressPackageStartupMessages({
  devtools::load_all(".", quiet = TRUE)
  library(data.table)
  library(arrow)
})

DEF_COLS <- c("clearances_p90", "blocks_p90", "interceptions_p90",
              "interceptions_won_p90", "tackles_won_p90", "tackles_p90",
              "aerial_won_p90", "aerial_lost_p90", "duel_won_p90",
              "duel_lost_p90", "ball_recovery_p90", "poss_won_def3rd_p90",
              "blocked_passes_p90", "clearances_effective_p90",
              "last_man_tackle_p90", "six_yard_block_p90")

cat("=== 1. Load & enrich match stats (adds _terr cols) ===\n")
enriched_cache <- "data-raw/cache-skills/_ms_enriched_terr_cache.rds"
if (file.exists(enriched_cache)) {
  ms <- readRDS(enriched_cache)
  cat("Loaded from cache:", enriched_cache, "\n")
} else {
  ms <- as.data.table(readRDS("data-raw/cache-skills/01_match_stats.rds"))
  ms <- enrich_match_stats_with_xmetrics(ms, verbose = FALSE, fail_if_missing_frac = 0.6)
  saveRDS(ms, enriched_cache)
}
cat(sprintf("Rows: %s, _terr cols present: %d\n", format(nrow(ms), big.mark = ","),
            length(grep("_terr$", names(ms)))))

cat("\n=== 2. Restrict to a recent, complete window (last 3 years by match_date) ===\n")
# The review measured on a single season+scratch cache; use a 3-year window for
# a large enough sample without pulling in the sparse pre-2015 era. Filtering
# on match_date (not a derived season_end_year, which isn't on this cache) is
# an approximation but avoids the season-from-label derivation entirely.
if (!inherits(ms$match_date, "Date")) ms[, match_date := as.Date(match_date)]
cutoff <- max(ms$match_date, na.rm = TRUE) - 365 * 3
d <- ms[match_date >= cutoff & !is.na(match_id) & !is.na(team_id)]
cat(sprintf("Rows in window: %s, matches: %s\n", format(nrow(d), big.mark = ","),
            format(uniqueN(d$match_id), big.mark = ",")))

cat("\n=== 3. Role8-classify every row, compute role8 means for DEF_COLS ===\n")
is_gk <- .detect_gk_rows(d)
d[, role8 := .player_role8(d, is_gk = is_gk)]
role_means <- d[!is_gk, lapply(.SD, function(x) mean(x, na.rm = TRUE)), by = role8, .SDcols = DEF_COLS]
cat("Role8 means computed for:", nrow(role_means), "roles\n")

cat("\n=== 4. Build the four feature variants, player-match grain ===\n")
d_of <- d[!is_gk]
terr_role_means <- d_of[, lapply(.SD, function(x) mean(x, na.rm = TRUE)), by = role8,
                         .SDcols = intersect(paste0(DEF_COLS, "_terr"), names(d_of))]
for (cc in DEF_COLS) {
  rm_vec <- role_means[[cc]][match(d_of$role8, role_means$role8)]
  data.table::set(d_of, j = paste0(cc, "_role8"), value = d_of[[cc]] - rm_vec)
  terr_col <- paste0(cc, "_terr")
  if (terr_col %in% names(d_of)) {
    terr_rm_vec <- terr_role_means[[terr_col]][match(d_of$role8, terr_role_means$role8)]
    data.table::set(d_of, j = paste0(cc, "_role8_terr"), value = d_of[[terr_col]] - terr_rm_vec)
  }
}

cat("\n=== 5. Aggregate to TEAM-MATCH grain (minutes-weighted sum, matching .add_territory_features()'s convention) ===\n")
mins <- as.numeric(d_of$total_minutes); mins[is.na(mins)] <- 0
w <- mins / 90
agg_cols <- c(DEF_COLS, paste0(DEF_COLS, "_terr"), paste0(DEF_COLS, "_role8"), paste0(DEF_COLS, "_role8_terr"))
agg_cols <- intersect(agg_cols, names(d_of))
team_match <- d_of[, c(list(match_id = match_id, team_id = team_id, w = w), .SD), .SDcols = agg_cols]
for (cc in agg_cols) {
  data.table::set(team_match, j = cc, value = team_match[[cc]] * team_match$w)
}
team_agg <- team_match[, lapply(.SD, sum, na.rm = TRUE), by = .(match_id, team_id), .SDcols = agg_cols]
cat(sprintf("Team-match rows: %s\n", format(nrow(team_agg), big.mark = ",")))

cat("\n=== 6. Join actual xG conceded (opponent's xG that match, from splints) ===\n")
# xG lives on the splint side (03_splints.rds), not on match_stats -- same
# source 07_train_psr_model.R Section 5 uses.
splint_path <- file.path("data-raw", "cache-opta", "03_splints.rds")
stopifnot(file.exists(splint_path))
splint_data <- readRDS(splint_path)
splints <- data.table::as.data.table(splint_data$splints)
xg_home_col <- intersect(c("home_xg", "npxg_home"), names(splints))[1]
xg_away_col <- intersect(c("away_xg", "npxg_away"), names(splints))[1]
stopifnot(!is.na(xg_home_col), !is.na(xg_away_col))
match_xg <- splints[, .(xg_home = sum(.SD[[xg_home_col]], na.rm = TRUE),
                         xg_away = sum(.SD[[xg_away_col]], na.rm = TRUE)),
                     .SDcols = c(xg_home_col, xg_away_col), by = match_id]
rm(splint_data, splints); gc(FALSE)

home_away <- d_of[, .(is_home = is_home[1]), by = .(match_id, team_id)]
team_agg <- merge(team_agg, home_away, by = c("match_id", "team_id"))
team_agg <- merge(team_agg, match_xg, by = "match_id")
team_agg[, xg_conceded := data.table::fifelse(is_home == 1, xg_away, xg_home)]
team_agg <- team_agg[is.finite(xg_conceded)]
cat(sprintf("Team-match rows with xG conceded: %s\n", format(nrow(team_agg), big.mark = ",")))

cat("\n=== 7. Fit 4 arms: xg_conceded ~ team-aggregated defensive volume ===\n")
fit_arm <- function(cols) {
  cols <- intersect(cols, names(team_agg))
  X <- as.matrix(team_agg[, cols, with = FALSE])
  X[!is.finite(X)] <- 0
  y <- team_agg$xg_conceded
  fit <- lm(y ~ X)
  list(fit = fit, cols = cols)
}
arm_raw   <- fit_arm(DEF_COLS)
arm_role8 <- fit_arm(paste0(DEF_COLS, "_role8"))
arm_terr  <- fit_arm(paste0(DEF_COLS, "_terr"))
arm_both  <- fit_arm(paste0(DEF_COLS, "_role8_terr"))

cat("\n=== 8. Per-player season DEF score = sum(coef * player's own adjusted value) ===\n")
score_player <- function(arm, suffix) {
  betas <- coef(arm$fit)[-1]  # drop intercept
  names(betas) <- arm$cols
  d_of[, .(player_id, player_name, role8, total_minutes, season_end_year,
           score = rowSums(mapply(function(cc, b) get(cc, envir = as.environment(d_of)) * b,
                                   arm$cols, betas, SIMPLIFY = FALSE)))
  ]
}
# Simpler, avoids env lookups: build the score directly with a matrix multiply.
score_player2 <- function(arm) {
  cols <- arm$cols
  betas <- coef(arm$fit)[-1]
  n_na_beta <- sum(is.na(betas))
  if (n_na_beta > 0) {
    cat(sprintf("  NOTE: %d/%d coefficients NA (rank-deficient/collinear) -- zeroed, not dropped from X\n",
                n_na_beta, length(betas)))
    betas[is.na(betas)] <- 0
  }
  X <- as.matrix(d_of[, cols, with = FALSE])
  X[!is.finite(X)] <- 0
  sc <- as.numeric(X %*% betas)
  data.table::data.table(player_id = d_of$player_id, player_name = d_of$player_name,
                          role8 = d_of$role8, total_minutes = d_of$total_minutes,
                          match_score = sc)
}
season_score <- function(arm) {
  ps <- score_player2(arm)
  ps[, .(score = weighted.mean(match_score, w = pmax(total_minutes, 1), na.rm = TRUE),
         total_minutes = sum(total_minutes, na.rm = TRUE),
         player_name = player_name[1], role8 = role8[1]), by = player_id]
}

s_raw   <- season_score(arm_raw)
s_role8 <- season_score(arm_role8)
s_terr  <- season_score(arm_terr)
s_both  <- season_score(arm_both)

cat("\n=== 9. Correlate against career_panna reference among CBs ===\n")
cp <- as.data.table(arrow::read_parquet("../pannadata/data/opta/career_panna.parquet"))
stopifnot("panna_defense" %in% names(cp))
min_mins <- 900

gate <- function(s, label) {
  dt <- merge(s, cp[, .(player_id, panna_defense)], by = "player_id")
  cat(sprintf("  [%s] s rows=%d, merged rows=%d, role8==CB=%d, minutes>=%d=%d, non-NA score=%d, non-NA ref=%d\n",
              label, nrow(s), nrow(dt), sum(dt$role8 == "CB"),
              min_mins, sum(dt$total_minutes >= min_mins),
              sum(!is.na(dt$score)), sum(!is.na(dt$panna_defense))))
  cb <- dt[role8 == "CB" & total_minutes >= min_mins & !is.na(score) & !is.na(panna_defense)]
  if (nrow(cb) < 5) {
    cat("  Too few rows to correlate. Sample of dt:\n"); print(head(dt, 5))
    return(invisible(list(rho = NA_real_, cb = cb)))
  }
  rho <- cor(cb$score, cb$panna_defense, method = "spearman", use = "complete.obs")
  cat(sprintf("%-20s n_CB=%4d  Spearman=%.3f\n", label, nrow(cb), rho))
  invisible(list(rho = rho, cb = cb))
}

cat(sprintf("\n%-20s %8s  %s\n", "arm", "n_CB", "Spearman"))
r_raw   <- gate(s_raw,   "raw")
r_role8 <- gate(s_role8, "role8 alone")
r_terr  <- gate(s_terr,  "territory alone")
r_both  <- gate(s_both,  "both (v1)")

cat("\n=== Target reproduction: raw ~ -0.229, both (v1) ~ +0.346 ===\n")
cat(sprintf("Got:  raw = %.3f, both = %.3f\n", r_raw$rho, r_both$rho))

cat("\n=== 10. Named-player check on the 'both' arm ===\n")
for (nm in c("Saliba", "Marquinhos", "Gabriel")) {
  hit <- r_both$cb[grepl(nm, player_name, ignore.case = TRUE)]
  if (nrow(hit)) print(hit[, .(player_name, score, panna_defense)])
}
