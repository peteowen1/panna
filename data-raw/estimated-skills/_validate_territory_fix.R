# _validate_territory_fix.R
# Quick gate for the territory+role8 defensive-half fix (pannaverse
# docs/reviews/DEFENSIVE-RATING-INVESTIGATION-2026-09-15.md), BEFORE committing
# to a full 06->08b rebuild + publish. Not a pipeline step; run by hand after
# step 07's retrain (with the new `_terr` candidate columns) has finished.
#
# What it does:
#   1. Score current CB DSR two ways -- shipped (pre-territory) coefficients +
#      shipped (role4-pooled-into-role8-already) position means, vs the FRESH
#      retrained coefficients + a FRESH role8 position-means table that now
#      covers the `_terr` columns -- on the SAME underlying skill estimate, so
#      the only thing that differs is the fix itself.
#   2. Correlates each against the career reference (career_panna.parquet's
#      panna_defense) for centre-backs, matching the review's own methodology.
#   3. Prints the three named-player checks from the review (Saliba, Marquinhos,
#      Gabriel Magalhaes) and the aggregate before/after Spearman.
#
# Usage (from panna/): Rscript data-raw/estimated-skills/_validate_territory_fix.R

suppressPackageStartupMessages({
  devtools::load_all(".", quiet = TRUE)
  library(data.table)
  library(arrow)
})

cat("=== 1. Load & enrich match stats (adds _terr columns) ===\n")
ms <- as.data.table(readRDS("data-raw/cache-skills/01_match_stats.rds"))
cat(sprintf("Loaded %s player-match rows\n", format(nrow(ms), big.mark = ",")))
ms <- enrich_match_stats_with_xmetrics(ms, verbose = FALSE, fail_if_missing_frac = 0.6)
n_terr <- length(grep("_terr$", names(ms)))
cat(sprintf("Territory columns present: %d (expect 16)\n", n_terr))
if (n_terr == 0) cli::cli_abort("No _terr columns -- did the psr.R change actually load?")

cat("\n=== 2. Estimate current (as-at today) decayed skills, one date ===\n")
ref_date <- Sys.Date()
skills_list <- .estimate_prematch_skills_batch(ms, ref_dates = ref_date, verbose = TRUE)
cat("skills_list class:", class(skills_list), "length:", length(skills_list), "\n")
skills <- data.table::as.data.table(skills_list[[1]])
cat(sprintf("Skill rows: %s\n", format(nrow(skills), big.mark = ",")))
cat("Skill cols sample:", paste(head(names(skills), 15), collapse = ", "), "\n")
cat("Has _terr cols:", sum(grepl("_terr$", names(skills))), "\n")

cat("\n=== 3. Resolve each player's current role8 from their most recent match ===\n")
setorder(ms, player_id, -match_date)
latest <- ms[, .SD[1], by = player_id]
is_gk_latest <- .detect_gk_rows(latest)
latest[, role8 := .player_role8(latest, is_gk = is_gk_latest)]
role_map <- latest[, .(player_id, role8, player_name)]

cat("\n=== 4. Fresh role8 position means (covers the new _terr columns) ===\n")
sets <- c("blend_psr","blend_osr","blend_dsr","gk_psr","gk_osr","gk_dsr",
          "psr","osr","dsr","gd_psr","gd_osr","gd_dsr")
skill_cols_fresh <- unique(unlist(lapply(sets, function(p) {
  f <- system.file("extdata", paste0(p, "_coefficients.csv"), package = "panna")
  if (file.exists(f)) utils::read.csv(f, stringsAsFactors = FALSE)$stat_name else character(0)
})))
skill_cols_fresh <- intersect(skill_cols_fresh, names(ms))
cat(sprintf("Fresh skill_cols: %d (territory cols among them: %d)\n",
            length(skill_cols_fresh), sum(grepl("_terr$", skill_cols_fresh))))
pm_fresh <- compute_position_role_means(ms, skill_cols_fresh, role_grain = "role8")

cat("\n=== 5. Load OLD (pre-territory) position means, as shipped ===\n")
pm_old <- as.data.table(utils::read.csv(system.file("extdata", "position_role_means.csv", package = "panna"),
                                          stringsAsFactors = FALSE))
# NB: this is only "old" if the file on disk hasn't been overwritten by a 07b
# re-run yet. Check its territory-column coverage to confirm which state it's in.
cat(sprintf("On-disk position_role_means.csv territory coverage: %d rows\n",
            sum(grepl("_terr$", pm_old$stat_name))))

cat("\n=== 6. Resolve role8 override, aligned to skills' row order ===\n")
# skills carries only broad primary_position (a decayed aggregate, not raw
# match rows), so .position_normalize_skills()/compute_player_psr() cannot
# resolve role8 from it directly -- per the documented hazard, that silently
# collapses everyone to "OTHER" instead of failing. Pass the role8 computed
# from raw match rows (step 3) explicitly, matched by player_id.
role_ov <- role_map$role8[match(skills$player_id, role_map$player_id)]
cat(sprintf("role_override resolved: %d/%d (%.1f%%), unresolved -> NA\n",
            sum(!is.na(role_ov)), length(role_ov), 100 * mean(!is.na(role_ov))))
role_ov[is.na(role_ov)] <- "OTHER"

cat("\n=== 7. Score DSR: NEW coefficients + NEW (fresh) position means ===\n")
is_gk_skills <- .detect_gk_rows(skills)
scored_new <- compute_player_psr(skills, target = "xg", position_means = pm_fresh,
                                  is_gk = is_gk_skills, role_override = role_ov)

cat("\n=== 8. Score DSR: OLD (backed-up) coefficients + OLD position means ===\n")
bak_dir <- "data-raw/cache-skills/pre-territory-backup"
old_dsr <- read.csv(file.path(bak_dir, "dsr_coefficients.csv"), stringsAsFactors = FALSE)
old_osr <- read.csv(file.path(bak_dir, "osr_coefficients.csv"), stringsAsFactors = FALSE)
old_margin <- read.csv(file.path(bak_dir, "psr_coefficients.csv"), stringsAsFactors = FALSE)
of_idx <- !is_gk_skills
skills_of <- data.table::copy(skills)[of_idx]
role_ov_of <- role_ov[of_idx]
skills_of_norm <- .position_normalize_skills(skills_of, pm_old, is_gk = rep(FALSE, sum(of_idx)),
                                              role_override = role_ov_of)
scored_old_outfield <- calculate_psr_components(
  data.table::as.data.table(skills_of_norm), old_margin, old_osr, old_dsr, center = TRUE
)

cat("\n=== 9. Join role8 + career_panna reference, filter to CBs ===\n")
cp <- as.data.table(arrow::read_parquet("../pannadata/data/opta/career_panna.parquet"))
stopifnot("panna_defense" %in% names(cp))

# role_map's player_name would collide with scored_*'s own copy (both carry
# it from `skills`/`ms`) -- join role8 only, keep the scored table's own name.
new_dt <- merge(scored_new, role_map[, .(player_id, role8)], by = "player_id")
new_dt <- merge(new_dt, cp[, .(player_id, panna_defense)], by = "player_id")
old_dt <- merge(scored_old_outfield, role_map[, .(player_id, role8)], by = "player_id")
old_dt <- merge(old_dt, cp[, .(player_id, panna_defense)], by = "player_id")
if (!"player_name" %in% names(new_dt)) new_dt <- merge(new_dt, role_map[, .(player_id, player_name)], by = "player_id")
if (!"player_name" %in% names(old_dt)) old_dt <- merge(old_dt, role_map[, .(player_id, player_name)], by = "player_id")

min_w90 <- 10  # ~900 minutes' worth of decayed weighted-90s, matching the review's own floor
cb_new <- new_dt[role8 == "CB" & weighted_90s >= min_w90 & !is.na(dsr) & !is.na(panna_defense)]
cb_old <- old_dt[role8 == "CB" & weighted_90s >= min_w90 & !is.na(dsr) & !is.na(panna_defense)]
cat(sprintf("CBs >= %g weighted-90s, new scoring: %d | old scoring: %d\n", min_w90, nrow(cb_new), nrow(cb_old)))

cat("\n=== 9. Spearman(DSR, panna_defense) among CBs ===\n")
rho_new <- cor(cb_new$dsr, cb_new$panna_defense, method = "spearman", use = "complete.obs")
rho_old <- cor(cb_old$dsr, cb_old$panna_defense, method = "spearman", use = "complete.obs")
cat(sprintf("BEFORE (shipped):        %.3f  (review's own baseline for reference: -0.229 raw / +0.241 after role8-only)\n", rho_old))
cat(sprintf("AFTER  (territory+role8): %.3f  (review's validated target: +0.346)\n", rho_new))
cat(sprintf("Delta: %+.3f\n", rho_new - rho_old))

cat("\n=== 10. Named-player check (should move UP / more positive) ===\n")
named <- c("Saliba", "Marquinhos", "Gabriel")
for (nm in named) {
  o <- cb_old[grepl(nm, player_name, ignore.case = TRUE)]
  n <- cb_new[grepl(nm, player_name, ignore.case = TRUE)]
  cat(sprintf("\n%s:\n", nm))
  if (nrow(o)) print(o[, .(player_name, dsr_old = dsr, panna_defense)])
  if (nrow(n)) print(n[, .(player_name, dsr_new = dsr, panna_defense)])
}

cat("\n=== DONE. If rho_new is meaningfully above rho_old and near +0.346, ===\n")
cat("=== the fix reproduces in production code. Next: decide on the full  ===\n")
cat("=== 06->08b rebuild + 99_sense_check_ratings.R before any publish.   ===\n")
