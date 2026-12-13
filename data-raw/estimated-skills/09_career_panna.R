# 09_career_panna.R
# Career-trait Panna = decay-weighted multi-season xRAPM (halflife 365d) shrunk to
# the career-trait skill-SPM prior. See CLAUDE_TODO_CAREER_PANNA.md.
#
# DISTINCT from per-season `xrapm` (player-ratings-opta seasonal export). One rating
# per player, as-of-now: "how good is this player / next-game impact".
#
# Inputs (both present after the skills pipeline): cache-opta/03_splints.rds (RAPM
# splints), cache-skills/03_skill_spm.rds (career-trait SPM prior), and
# opta_fixtures.parquet (exact match dates for the recency decay).
# Output: career_panna.parquet (player_id, player_name, panna, panna_offense,
# panna_defense, total_minutes, sign_convention), optionally uploaded to the
# ratings-data release. sign_convention lets every consumer abort on a stale
# or unmarked file instead of silently reading an inverted panna_defense
# (see .assert_career_panna_sign_convention(), panna#F1 2026-09-07/11).

library(arrow)
library(data.table)
devtools::load_all()

cache_opta   <- file.path("data-raw", "cache-opta")
cache_skills <- file.path("data-raw", "cache-skills")
opta_dir     <- file.path("..", "pannadata", "data", "opta")

halflife       <- if (exists("panna_halflife_days")) panna_halflife_days else 365L
prior_halflife <- if (exists("panna_prior_halflife_days")) panna_prior_halflife_days else halflife
prior_grace    <- if (exists("panna_prior_grace_days")) panna_prior_grace_days else 180L
# Plain exists() (walks up to the driver's globalenv), NOT inherits = FALSE:
# when this script runs via run_pipeline_step(source(..., local = TRUE)) the
# flag lives in globalenv but the script's frame is local, so inherits = FALSE
# could never see it — the pipeline path silently skipped every upload
# (found 2026-07-17; the inherits=FALSE guard is only for FUNCTION-name
# collisions like the dplyr sample_n case, not config flags).
upload   <- if (exists("upload_career_panna")) upload_career_panna else FALSE

splints_path <- file.path(cache_opta, "03_splints.rds")
spm_path     <- file.path(cache_skills, "03_skill_spm.rds")
fx_path      <- file.path(opta_dir, "opta_fixtures.parquet")
for (p in c(splints_path, spm_path, fx_path)) {
  if (!file.exists(p)) stop("Missing required input: ", p)
}

cat("\n=== Loading inputs ===\n")
sd <- readRDS(splints_path)
sd <- filter_bad_xg_data(sd, zero_xg_threshold = ZERO_XG_THRESHOLD_OPTA, verbose = FALSE)$splint_data
skill_spm <- readRDS(spm_path)
fixtures  <- as.data.table(read_parquet(fx_path))[, .(match_id, match_date)]
cat(sprintf("  splint matches: %d | fixtures: %d | skill-SPM players: %d\n",
            data.table::uniqueN(sd$splints$match_id), nrow(fixtures),
            nrow(skill_spm$offense_spm_ratings)))

cat(sprintf("\n=== Fitting career Panna (halflife %dd, prior decay %dd after %dd grace, apply_age_curve=TRUE) ===\n",
            halflife, prior_halflife, prior_grace))
players_path <- file.path(opta_dir, "opta_players.parquet")
dob_tbl <- if (file.exists(players_path)) {
  as.data.table(read_parquet(players_path, col_select = c("player_id", "dob")))
} else NULL
lineups_path <- file.path(opta_dir, "opta_lineups.parquet")
all_lu <- if (file.exists(lineups_path)) {
  as.data.table(read_parquet(lineups_path, col_select = c("player_id", "match_date", "minutes_played")))
} else NULL
res <- fit_career_rapm(sd, fixtures, skill_spm = skill_spm, halflife_days = halflife,
                       min_minutes = MIN_MINUTES_RAPM_FIT, nfolds = 10,
                       prior_halflife_days = prior_halflife,
                       prior_grace_days = prior_grace,
                       dob = dob_tbl,
                       apply_age_curve = TRUE,
                       all_lineups = all_lu)
panna <- res$ratings[, .(player_id, player_name, panna, panna_offense, panna_defense, total_minutes)]
panna[, sign_convention := CAREER_PANNA_SIGN_CONVENTION]

cat(sprintf("\nCareer Panna: %d players | as-of %s\n", nrow(panna), as.character(res$reference_date)))
cat("Top 15:\n")
print(panna[order(-panna)][1:15, .(player_name, panna = round(panna, 3),
            off = round(panna_offense, 3), def = round(panna_defense, 3),
            mins = round(total_minutes))], row.names = FALSE)

out <- file.path(opta_dir, "career_panna.parquet")
arrow::write_parquet(as.data.frame(panna), out)
cat(sprintf("\nWrote %s (%.1f MB)\n", out, file.info(out)$size / 1048576))

if (tolower(Sys.getenv("PANNA_PUBLISH_DISABLED", "")) %in% c("true", "1")) {
  cat("PANNA_PUBLISH_DISABLED is set -- forcing upload = FALSE\n")
  upload <- FALSE
}
if (isTRUE(upload)) {
  # vb_publish() (R/versebus.R), not a bare pb_upload(overwrite = TRUE): it hashes
  # first, retries a bounded number of times, verifies the live asset list and
  # records the asset in ratings-data's bus_manifest.json -- the same path 08b uses.
  manifest <- vb_publish(out, repo = "peteowen1/pannadata", tag = "ratings-data",
                         rows = c(career_panna.parquet = nrow(panna)),
                         min_row_frac = 0.9)  # refuse a build that lost >10% of players
  cat(sprintf("Uploaded career_panna.parquet to ratings-data, generation %s.\n", manifest$generation))
} else {
  cat("(upload skipped — set upload_career_panna <- TRUE before sourcing to publish)\n")
}
cat("=== COMPLETE ===\n")
