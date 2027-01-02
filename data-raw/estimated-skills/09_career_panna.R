# 09_career_panna.R
# Career-trait Panna = decay-weighted multi-season xRAPM (halflife 365d) shrunk to
# the career-trait skill-SPM prior. See CLAUDE_TODO_CAREER_PANNA.md.
#
# DISTINCT from per-season `xrapm` (player-ratings-opta seasonal export). One rating
# per player, as-of-now: "how good is this player / next-game impact".
#
# Inputs (both present after the skills pipeline): cache-opta/03_splints.rds (RAPM
# splints), cache-skills/03_skill_spm.rds (career-trait SPM prior),
# opta_fixtures.parquet (exact match dates for the recency decay), and
# opta_xmetrics_bymatch.parquet (strictly causal era-calibrated Gamma-Poisson EB
# finishing + GK GSAA post-shot conversion components).
# Output: career_panna.parquet (player_id, player_name, panna, panna_offense,
# panna_defense, panna_xg, panna_xg_offense, panna_xg_defense, panna_finishing,
# panna_gsaa, total_minutes, sign_convention), optionally uploaded to the
# ratings-data release. `panna = panna_xg + panna_finishing + panna_gsaa` is the
# exact telescoping Total Goal Impact rating (`panna_offense = panna_xg_offense +
# panna_finishing`, `panna_defense = panna_xg_defense + panna_gsaa`).
# sign_convention lets every consumer abort on a stale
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
# Residual-variance lambda coupling + Kish n_eff + per-block prior scaling
# (panna#619, 3-season strict chronological OOS: 33/33 metric-season wins).
use_coupled <- if (exists("use_coupled_xrapm")) use_coupled_xrapm else TRUE
# Exact telescoping post-shot layer: EB Finishing (k=50) + GK Shot-Stopping GSAA
# (k=200) with causal era calibration (3-season strict OOS: p_win=0.995 on npGD,
# p_win=1.000 on total GD, 3/3 seasons positive, slopes a=0.98/b=1.00/c=1.02).
use_finishing_gsaa <- if (exists("use_finishing_gsaa")) use_finishing_gsaa else TRUE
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
cat(sprintf("  splint matches: %d | fixtures: %d | skill-SPM players: %d (unified=%s, epr=%s)\n",
            data.table::uniqueN(sd$splints$match_id), nrow(fixtures),
            nrow(skill_spm$offense_spm_ratings),
            isTRUE(skill_spm$unified_features), isTRUE(skill_spm$used_epr)))

cat(sprintf("\n=== Fitting career Panna (halflife %dd, prior decay %dd after %dd grace, apply_age_curve=TRUE, coupled=%s, fin_gsaa=%s) ===\n",
            halflife, prior_halflife, prior_grace, isTRUE(use_coupled), isTRUE(use_finishing_gsaa)))
players_path <- file.path(opta_dir, "opta_players.parquet")
dob_tbl <- if (file.exists(players_path)) {
  as.data.table(read_parquet(players_path, col_select = c("player_id", "dob")))
} else NULL
lineups_path <- file.path(opta_dir, "opta_lineups.parquet")
all_lu <- if (file.exists(lineups_path)) {
  lu_tmp <- as.data.table(read_parquet(lineups_path, col_select = c("player_id", "position", "match_date", "minutes_played")))
  lu_tmp[, match_date := as.Date(substr(as.character(match_date), 1L, 10L))]
  lu_tmp
} else NULL
xmetrics_path <- file.path(opta_dir, "opta_xmetrics_bymatch.parquet")
xm_narrow <- if (isTRUE(use_finishing_gsaa) && file.exists(xmetrics_path)) {
  as.data.table(read_parquet(xmetrics_path, col_select = c(
    "player_id", "match_id", "minutes", "shots", "npgoals", "npxg",
    "xgot_faced", "goals_conceded"
  )))
} else NULL
if (isTRUE(use_finishing_gsaa) && is.null(xm_narrow)) {
  msg <- paste0(
    "use_finishing_gsaa = TRUE but opta_xmetrics_bymatch.parquet is missing at ", xmetrics_path,
    " -- career Panna would omit shooter finishing and GK shot-stopping (GSAA)."
  )
  if (isTRUE(upload) && !tolower(Sys.getenv("PANNA_PUBLISH_DISABLED", "")) %in% c("true", "1")) {
    stop(msg, call. = FALSE)
  }
  warning(msg, call. = FALSE)
}

if (isTRUE(use_coupled)) {
  cfg <- xrapm_coupled_config()
  if (is.null(all_lu)) {
    msg <- paste0(
      "use_coupled_xrapm = TRUE but opta_lineups.parquet is missing at ", lineups_path,
      " -- GK penalty coupling (5.0x/2.0x) and GK prior scaling (0.75/1.0) would match 0 GKs."
    )
    if (isTRUE(upload) && !tolower(Sys.getenv("PANNA_PUBLISH_DISABLED", "")) %in% c("true", "1")) {
      stop(msg, call. = FALSE)
    }
    warning(msg, call. = FALSE)
  }
  res <- fit_career_rapm(sd, fixtures, skill_spm = skill_spm, halflife_days = halflife,
                         min_minutes = MIN_MINUTES_RAPM_FIT,
                         lambda_formula = rapm_lambda_from_n,
                         use_neff_lambda = TRUE,
                         lambda_neff_mult = cfg$lambda_neff_mult,
                         prior_halflife_days = prior_halflife,
                         prior_grace_days = prior_grace,
                         dob = dob_tbl,
                         apply_age_curve = TRUE,
                         all_lineups = all_lu,
                         def_penalty_mult = cfg$def_penalty_mult,
                         gk_off_penalty_mult = cfg$gk_off_penalty_mult,
                         gk_def_penalty_mult = cfg$gk_def_penalty_mult,
                         prior_scale_off = cfg$prior_scale_off,
                         prior_scale_def = cfg$prior_scale_def,
                         prior_scale_gk_off = cfg$prior_scale_gk_off,
                         prior_scale_gk_def = cfg$prior_scale_gk_def,
                         match_xmetrics = xm_narrow,
                         include_finishing_gsaa = isTRUE(use_finishing_gsaa) && !is.null(xm_narrow))
  meta <- res$model$panna_metadata
  cat(sprintf("  coupled fit: n_gk_players=%d | lambda_off_eff=%.5f | lambda_def_eff=%.5f | prior_scale=%.2f/%.2f (GK %.2f/%.2f)\n",
              meta$n_gk_players %||% 0L, meta$lambda_off_eff %||% NA_real_, meta$lambda_def_eff %||% NA_real_,
              cfg$prior_scale_off, cfg$prior_scale_def, cfg$prior_scale_gk_off, cfg$prior_scale_gk_def))
  if (!is.null(all_lu) && identical(meta$n_gk_players %||% 0L, 0L)) {
    stop("Coupled career Panna matched 0 goalkeepers despite opta_lineups.parquet being present; check `position` column.",
         call. = FALSE)
  }
} else {
  res <- fit_career_rapm(sd, fixtures, skill_spm = skill_spm, halflife_days = halflife,
                         min_minutes = MIN_MINUTES_RAPM_FIT, nfolds = 10,
                         prior_halflife_days = prior_halflife,
                         prior_grace_days = prior_grace,
                         dob = dob_tbl,
                         apply_age_curve = TRUE,
                         all_lineups = all_lu,
                         match_xmetrics = xm_narrow,
                         include_finishing_gsaa = isTRUE(use_finishing_gsaa) && !is.null(xm_narrow))
}
if (!is.null(res$finishing_gsaa_metadata)) {
  fgm <- res$finishing_gsaa_metadata
  cat(sprintf("  finishing/GSAA layer: k_fin=%g | k_gk=%g | n_gk=%d | avg_gc_p90=%.3f | r_sh=%.4f | r_gk=%.4f\n",
              fgm$k_fin, fgm$k_gk, fgm$n_gk, fgm$avg_gc_p90, fgm$r_sh, fgm$r_gk))
}
panna <- res$ratings[, .(
  player_id, player_name, panna, panna_offense, panna_defense,
  panna_xg, panna_xg_offense, panna_xg_defense, panna_finishing, panna_gsaa,
  total_minutes
)]
panna[, sign_convention := CAREER_PANNA_SIGN_CONVENTION]

cat(sprintf("\nCareer Panna: %d players | as-of %s\n", nrow(panna), as.character(res$reference_date)))
cat("Top 15:\n")
print(panna[order(-panna)][1:15, .(player_name, panna = round(panna, 3),
            xg = round(panna_xg, 3), fin = round(panna_finishing, 3), gsaa = round(panna_gsaa, 3),
            off = round(panna_offense, 3), def = round(panna_defense, 3),
            mins = round(total_minutes))], row.names = FALSE)
if (any(panna$panna_gsaa != 0)) {
  cat("\nTop 10 Goalkeepers:\n")
  p_ranked <- panna[player_id != "replacement"][order(-panna)][, all_rk := .I]
  print(p_ranked[panna_gsaa != 0][1:min(10L, .N), .(
    all_rk, player_name, panna = round(panna, 3), xg = round(panna_xg, 3),
    gsaa = round(panna_gsaa, 3), mins = round(total_minutes)
  )], row.names = FALSE)
}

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
