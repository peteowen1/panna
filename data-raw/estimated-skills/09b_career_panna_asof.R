# 09b_career_panna_asof.R
# As-of-date career-trait Panna snapshots: one career-Panna fit per reference date,
# so the match-prediction model (and the blog) can look up "how good was this player
# AS OF date D" — the point-in-time trait, never the in-season (leaky) season xRAPM.
#
# Each snapshot is LEAK-FREE: splints are filtered to match_date <= D before the fit
# (fit_career_rapm only DECAYS by date, it does NOT filter — a future match would get
# a >1 decay weight, i.e. up-weighted; see fit_career_rapm() docs). Splints older than
# PRUNE_YEARS are dropped (decay weight 0.5^8 ~= 0.004 at 8yr — negligible + much
# faster, since it shrinks the largest recent design matrices).
#
# Lambda is set from the sample-size formula (lambda = 16.67 * n_obs^-0.58, validated
# on pruned snapshots in data-raw/debug/_validate_lambda_pruned.R) instead of re-running
# cv.glmnet for every date.
#
# Inputs: cache-opta/03_splints.rds, cache-skills/03_skill_spm.rds (fallback/burn-in),
# cache-skills/03_skill_spm_asof.rds (expanding-window, preferred), opta_fixtures.parquet,
# opta_lineups.parquet, opta_xmetrics_bymatch.parquet (for causal EB Finishing + GK GSAA).
# Output: career_panna_asof.parquet (player_id, ref_date, panna, panna_offense,
# panna_defense, panna_xg, panna_xg_offense, panna_xg_defense, panna_finishing,
# panna_gsaa, total_minutes, sign_convention), optionally uploaded to the
# ratings-data release. sign_convention lets every consumer abort on a stale
# or unmarked file (see .assert_career_panna_sign_convention(), panna#F1
# 2026-09-07/11); a `prev` file tagged with a mismatched/missing convention is
# discarded rather than resumed-from, to avoid mixing conventions in one file.
#
# PRIOR caveat (RESOLVED 2026-07 — FABLE-ASOF-EXPERIMENTS.md sec 4, the promotion of this
# file's own header caveat that H3 called for): skill_spm used to be the as-of-NOW
# career-trait prior for every snapshot — a second-order leak via the shrinkage target
# (the first-order result-leak, the match being in the training splints, was already
# removed by the date filter above). Each snapshot now picks the expanding-window
# skill-SPM for its own reference year (03_skill_spm.R section 12 / R/spm_asof.R:
# fit_expanding_skill_spm(), trained ONLY on seasons before that year) when
# 03_skill_spm_asof.rds is present, closing that second-order leak too. Falls back to
# the all-history skill_spm (hindsight) with a loud warning if the as-of file is
# missing, so an older/partial cache degrades visibly rather than silently.

library(arrow)
library(data.table)
devtools::load_all()

cache_opta   <- file.path("data-raw", "cache-opta")
cache_skills <- file.path("data-raw", "cache-skills")
opta_dir     <- file.path("..", "pannadata", "data", "opta")

# ---- Config (override by assigning before sourcing) -------------------------
granularity <- if (exists("asof_granularity", inherits = FALSE)) asof_granularity else "monthly"  # "monthly"|"weekly"|"yearly"
halflife    <- if (exists("panna_halflife_days", inherits = FALSE)) panna_halflife_days else 365L
prune_years <- if (exists("asof_prune_years", inherits = FALSE)) asof_prune_years else 8L
# Plain exists() — see 09_career_panna.R: inherits = FALSE can't see a
# driver-set global through source(local = TRUE), silently skipping the upload.
upload      <- if (exists("upload_career_panna_asof")) upload_career_panna_asof else FALSE
resume      <- if (exists("asof_resume", inherits = FALSE)) asof_resume else TRUE
use_coupled <- if (exists("use_coupled_xrapm")) use_coupled_xrapm else TRUE
coupled_cfg <- if (isTRUE(use_coupled)) xrapm_coupled_config() else NULL
use_finishing_gsaa <- if (exists("use_finishing_gsaa")) use_finishing_gsaa else TRUE

# Sample-size lambda formula (validated on pruned data; see _validate_lambda_pruned.R).
lambda_formula <- if (exists("asof_lambda_formula", inherits = FALSE)) asof_lambda_formula else
  rapm_lambda_from_n

prune_days <- as.integer(prune_years) * 365L
out_path   <- if (exists("asof_out_path", inherits = FALSE)) asof_out_path else
  file.path(opta_dir, "career_panna_asof.parquet")

# ---- Inputs -----------------------------------------------------------------
splints_path <- file.path(cache_opta, "03_splints.rds")
spm_path     <- file.path(cache_skills, "03_skill_spm.rds")
fx_path      <- file.path(opta_dir, "opta_fixtures.parquet")
for (p in c(splints_path, spm_path, fx_path))
  if (!file.exists(p)) stop("Missing required input: ", p)

cat("\n=== Loading inputs ===\n")
sd <- readRDS(splints_path)
sd <- filter_bad_xg_data(sd, zero_xg_threshold = ZERO_XG_THRESHOLD_OPTA, verbose = FALSE)$splint_data
skill_spm <- readRDS(spm_path)

# Expanding-window skill-SPM (FABLE-ASOF-EXPERIMENTS.md sec 4): a list keyed
# by cutoff year, each trained ONLY on seasons before that year. Optional —
# older/partial caches (or a fresh clone that hasn't run 03_skill_spm.R's
# asof section) fall back to the all-history `skill_spm` above, loudly.
skill_spm_asof_path <- if (exists("skill_spm_asof_path", inherits = FALSE)) skill_spm_asof_path else
  file.path(cache_skills, "03_skill_spm_asof.rds")
skill_spm_asof <- if (file.exists(skill_spm_asof_path)) readRDS(skill_spm_asof_path) else NULL
if (is.null(skill_spm_asof) || length(skill_spm_asof) == 0) {
  warning(paste(
    "No expanding-window skill-SPM found at", skill_spm_asof_path, "-- every",
    "snapshot will use the ALL-HISTORY (hindsight-contaminated) skill_spm prior.",
    "Run 03_skill_spm.R's asof section first for point-in-time weights",
    "(FABLE-ASOF-EXPERIMENTS.md sec 4)."), call. = FALSE)
  asof_years <- integer(0)
} else {
  for (.y in names(skill_spm_asof))
    .assert_skill_spm_sign_convention(skill_spm_asof[[.y]],
                                      sprintf("%s, cutoff year %s", basename(skill_spm_asof_path), .y))
  asof_years <- sort(as.integer(names(skill_spm_asof)))
  cat(sprintf("  expanding-window skill-SPM: %d cutoff years available (%d-%d)\n",
              length(asof_years), min(asof_years), max(asof_years)))
}

# Pick the as-of skill-SPM for reference date D: the model trained on seasons
# strictly before season_end_year(D) -- an honest, point-in-time prior. Dates
# before the earliest available cutoff year use that earliest model
# (first-K burn-in, sec 4) rather than the all-history fit; only falls back
# to the hindsight `skill_spm` if the asof list is entirely missing.
.pick_skill_spm_asof <- function(D) {
  if (length(asof_years) == 0) return(skill_spm)
  ref_year <- .season_end_year_for_date(D)
  candidates <- asof_years[asof_years <= ref_year]
  chosen <- if (length(candidates) > 0) max(candidates) else min(asof_years)
  skill_spm_asof[[as.character(chosen)]]
}

fx <- as.data.table(read_parquet(fx_path))[, .(match_id = as.character(match_id), match_date = as.Date(match_date))][!is.na(match_date)]
fx <- unique(fx, by = "match_id")
lineups_path <- file.path(opta_dir, "opta_lineups.parquet")
all_lu <- if (file.exists(lineups_path)) {
  lu_tmp <- as.data.table(read_parquet(lineups_path, col_select = c("player_id", "position", "match_date", "minutes_played")))
  lu_tmp[, match_date := as.Date(substr(as.character(match_date), 1L, 10L))]
  lu_tmp
} else NULL
if (isTRUE(use_coupled) && is.null(all_lu)) {
  warning("use_coupled_xrapm = TRUE but opta_lineups.parquet is missing -- GK coupling will match 0 GKs.",
          call. = FALSE)
}
xmetrics_path <- file.path(opta_dir, "opta_xmetrics_bymatch.parquet")
xm_narrow <- if (isTRUE(use_finishing_gsaa) && file.exists(xmetrics_path)) {
  xm_tmp <- as.data.table(read_parquet(xmetrics_path, col_select = c(
    "player_id", "match_id", "minutes", "shots", "npgoals", "npxg",
    "xgot_faced", "goals_conceded"
  )))
  xm_tmp[, match_id := as.character(match_id)]
  xm_tmp[fx, match_date := i.match_date, on = "match_id"]
  xm_tmp[!is.na(match_date)]
} else NULL
if (isTRUE(use_finishing_gsaa) && is.null(xm_narrow)) {
  msg <- paste0(
    "use_finishing_gsaa = TRUE but opta_xmetrics_bymatch.parquet is missing at ", xmetrics_path,
    " -- career_panna_asof snapshots would omit shooter finishing and GK GSAA."
  )
  if (isTRUE(upload) && !tolower(Sys.getenv("PANNA_PUBLISH_DISABLED", "")) %in% c("true", "1")) {
    stop(msg, call. = FALSE)
  }
  warning(msg, call. = FALSE)
}
# Bound the grid by SPLINT coverage (the RAPM era ~2015+), NOT the full fixtures
# history — opta_fixtures contains historical matches back to ~2000 that have no
# splints, so fitting before splint coverage is empty/meaningless.
splint_dates <- fx[match_id %in% unique(sd$splints$match_id), match_date]
rng <- range(splint_dates)
cat(sprintf("  splint matches: %d | fixtures: %d | splint date range: %s to %s\n",
            data.table::uniqueN(sd$splints$match_id), nrow(fx),
            as.character(rng[1]), as.character(rng[2])))

# ---- Reference-date grid ----------------------------------------------------
# First sensible date needs ~200d of data; cap at one month past the last match.
seq_by <- switch(granularity, monthly = "month", weekly = "week", yearly = "year",
                 stop("granularity must be monthly/weekly/yearly"))
start  <- as.Date(cut(rng[1] + 200, "month"))
ref_dates <- seq(start, as.Date(cut(rng[2] + 31, "month")), by = seq_by)
ref_dates <- ref_dates[ref_dates >= rng[1] + 200 & ref_dates <= rng[2] + 31]
# Smoke-test hook: cap to the most recent N dates (set asof_date_limit before sourcing).
if (exists("asof_date_limit", inherits = FALSE) && is.finite(asof_date_limit))
  ref_dates <- tail(ref_dates, asof_date_limit)
cat(sprintf("  granularity: %s | reference dates: %d (%s .. %s) | prune: >%dyr\n",
            granularity, length(ref_dates), as.character(min(ref_dates)),
            as.character(max(ref_dates)), prune_years))

# ---- Resume: skip dates already present in a partial output -----------------
# A `prev` file missing the sign_convention tag, or tagged with the OLD
# convention, must NOT be merged in as-is: rbinding it with freshly-computed
# post-flip snapshots would silently mix conventions WITHIN one file (early
# ref_dates wrong-signed, later ones correct). Discard it and do a full
# regen instead (panna#F1, 2026-09-11).
done <- character(0)
prev <- NULL
if (isTRUE(resume) && file.exists(out_path)) {
  cand <- as.data.table(read_parquet(out_path))
  cand_tag <- if ("sign_convention" %in% names(cand)) unique(cand$sign_convention) else NA_character_
  cand_tag_desc <- if (length(cand_tag) != 1L || is.na(cand_tag)) "<untagged>" else sQuote(cand_tag)
  has_fg_cols <- !isTRUE(use_finishing_gsaa) || is.null(xm_narrow) ||
    all(c("panna_xg", "panna_finishing", "panna_gsaa") %in% names(cand))
  if (length(cand_tag) == 1L && identical(cand_tag, CAREER_PANNA_SIGN_CONVENTION) && isTRUE(has_fg_cols)) {
    prev <- cand
    done <- as.character(unique(prev$ref_date))
    cat(sprintf("  resume: %d snapshots already in %s — skipping those dates\n",
                length(done), basename(out_path)))
  } else {
    cat(sprintf(paste0("  resume SKIPPED: %s is tagged %s (expected %s; fin_gsaa_cols=%s) — ",
                       "discarding it and doing a full regen so old- and ",
                       "new-schema snapshots don't mix in one file.\n"),
                basename(out_path), cand_tag_desc, sQuote(CAREER_PANNA_SIGN_CONVENTION), isTRUE(has_fg_cols)))
  }
}

# ---- Build snapshots --------------------------------------------------------
n_attempted <- sum(!as.character(ref_dates) %in% done)
cat(sprintf("\n=== Fitting %d as-of snapshots (fixed-lambda, no CV) ===\n", n_attempted))
out <- list()
for (i in seq_along(ref_dates)) {
  D <- ref_dates[i]
  if (as.character(D) %in% done) next
  lo <- D - prune_days
  keep <- fx[match_date <= D & match_date > lo, match_id]   # leak-free + prune
  sd2 <- sd
  sd2$splints <- sd$splints[sd$splints$match_id %in% keep, , drop = FALSE]
  if (!is.null(sd$match_info) && "match_id" %in% names(sd$match_info))
    sd2$match_info <- sd$match_info[sd$match_info$match_id %in% keep, , drop = FALSE]

  snapshot_skill_spm <- .pick_skill_spm_asof(D)
  t0 <- Sys.time()
  res <- tryCatch(
    if (isTRUE(use_coupled)) {
      fit_career_rapm(sd2, fx, skill_spm = snapshot_skill_spm, halflife_days = halflife,
                      reference_date = D, min_minutes = MIN_MINUTES_RAPM_FIT,
                      lambda_formula = lambda_formula,
                      use_neff_lambda = TRUE,
                      lambda_neff_mult = coupled_cfg$lambda_neff_mult,
                      all_lineups = all_lu,
                      def_penalty_mult = coupled_cfg$def_penalty_mult,
                      gk_off_penalty_mult = coupled_cfg$gk_off_penalty_mult,
                      gk_def_penalty_mult = coupled_cfg$gk_def_penalty_mult,
                      prior_scale_off = coupled_cfg$prior_scale_off,
                      prior_scale_def = coupled_cfg$prior_scale_def,
                      prior_scale_gk_off = coupled_cfg$prior_scale_gk_off,
                      prior_scale_gk_def = coupled_cfg$prior_scale_gk_def,
                      match_xmetrics = xm_narrow,
                      include_finishing_gsaa = isTRUE(use_finishing_gsaa) && !is.null(xm_narrow))
    } else {
      fit_career_rapm(sd2, fx, skill_spm = snapshot_skill_spm, halflife_days = halflife,
                      reference_date = D, min_minutes = MIN_MINUTES_RAPM_FIT,
                      lambda_formula = lambda_formula,
                      all_lineups = all_lu,
                      match_xmetrics = xm_narrow,
                      include_finishing_gsaa = isTRUE(use_finishing_gsaa) && !is.null(xm_narrow))
    },
    error = function(e) { message("  FIT FAILED ", D, ": ", conditionMessage(e)); NULL })
  if (is.null(res)) next

  r <- as.data.table(res$ratings)[, .(
    player_id, ref_date = D, panna, panna_offense, panna_defense,
    panna_xg, panna_xg_offense, panna_xg_defense, panna_finishing, panna_gsaa,
    total_minutes
  )]
  out[[as.character(D)]] <- r
  cat(sprintf("[%d/%d] %s: %d players (%d matches), skill_spm cutoff_year=%s, %.1f min\n",
              i, length(ref_dates), as.character(D), nrow(r), length(keep),
              if (length(asof_years) > 0) snapshot_skill_spm$cutoff_year %||% "?" else "all-history",
              as.numeric(difftime(Sys.time(), t0, units = "mins"))))
}

if (!length(out)) {
  # n_attempted > 0 means every attempted date's fit_career_rapm() call failed
  # (see the tryCatch above) -- NOT the benign "everything was already resumed"
  # case. Collapsing these to the same message would let a systemic fit
  # failure (missing input, corrupted skill_spm, ...) exit 0 while the
  # on-disk file keeps whatever sign_convention tag it had before this run --
  # including a mismatched one that the discard branch above was trying to
  # replace (panna#F1: the very bug this script exists to fix would then
  # remain live while the pipeline step reports success).
  if (n_attempted > 0L) {
    stop(sprintf(paste0("Every attempted snapshot (%d date%s) failed to fit -- see ",
                        "the FIT FAILED messages above. %s was NOT written; ",
                        "its previous contents (if any) are unchanged."),
                 n_attempted, if (n_attempted == 1L) "" else "s", out_path))
  }
  cat("\nNothing new to write (all dates already done).\n")
  quit(save = "no")
}

# A date whose fit failed is skipped above. The shrink check below catches that only
# for dates already published, so a failed NEW month would ship as a silent gap.
n_failed <- n_attempted - length(out)
if (n_failed > 0L) {
  message(sprintf("WARNING: %d of %d attempted snapshots failed to fit (see FIT FAILED above).",
                  n_failed, n_attempted))
  if (isTRUE(upload) && !tolower(Sys.getenv("PANNA_PUBLISH_DISABLED", "")) %in% c("true", "1"))
    stop("Refusing to publish career_panna_asof.parquet with failed snapshots.", call. = FALSE)
}

allr <- rbindlist(out)
allr[, sign_convention := CAREER_PANNA_SIGN_CONVENTION]
if (!is.null(prev)) allr <- rbindlist(list(prev, allr), use.names = TRUE, fill = TRUE)
setorder(allr, ref_date, -panna)
write_parquet(as.data.frame(allr), out_path)
cat(sprintf("\nSAVED %s: %d rows across %d snapshots (%.1f MB)\n",
            out_path, nrow(allr), data.table::uniqueN(allr$ref_date),
            file.info(out_path)$size / 1048576))

if (tolower(Sys.getenv("PANNA_PUBLISH_DISABLED", "")) %in% c("true", "1")) {
  cat("PANNA_PUBLISH_DISABLED is set -- forcing upload = FALSE\n")
  upload <- FALSE
}
if (isTRUE(upload)) {
  # Resume reads only the LOCAL out_path, so a run on a machine without it
  # rebuilds from scratch and would overwrite the published history with a
  # cut-down file (clobber audit 2026-10-08, row 7). Refuse to publish unless
  # every snapshot date already on the release is in the new file with at
  # least 90% of its published rows.
  # An absent asset (first publish) leaves no file and skips the check; a
  # download ERROR stops, since then the check cannot be done.
  pub_dir <- tempfile("career_asof_pub_")
  dir.create(pub_dir)
  tryCatch(
    piggyback::pb_download("career_panna_asof.parquet", repo = "peteowen1/pannadata",
                           tag = "ratings-data", dest = pub_dir, overwrite = TRUE),
    error = function(e) {
      stop("Could not read the published career_panna_asof.parquet to check it ",
           "would not be shrunk (", conditionMessage(e), "). Not uploading.", call. = FALSE)
    })
  pub_file <- file.path(pub_dir, "career_panna_asof.parquet")
  if (file.exists(pub_file)) {
    pub_dates <- arrow::read_parquet(pub_file, col_select = "ref_date")$ref_date
    unlink(pub_file)
    problems <- .snapshot_shrink_problems(pub_dates, allr$ref_date)
    if (length(problems) > 0L) {
      stop(sprintf(paste0("Refusing to upload %s: %s. Restore the published file locally and re-run ",
                          "with resume, or delete the release asset by hand if the shrink is intended."),
                   out_path, paste(problems, collapse = "; ")), call. = FALSE)
    }
    cat(sprintf("Publish check: all %d published snapshot dates kept, none below 90%% of their rows.\n",
                data.table::uniqueN(pub_dates)))
  }
  # vb_publish() (R/versebus.R), as 09_career_panna.R does (#355). It still replaces the
  # asset by delete-then-upload, but adds bounded retries, a hash and live size check,
  # and records the asset in bus_manifest.json last. It names the asset after the file,
  # so a custom asof_out_path is staged under the real name.
  pub_path <- out_path
  if (basename(out_path) != "career_panna_asof.parquet") {
    pub_path <- file.path(tempfile("career_asof_up_"), "career_panna_asof.parquet")
    dir.create(dirname(pub_path))
    stopifnot(file.copy(out_path, pub_path))
  }
  manifest <- vb_publish(pub_path, repo = "peteowen1/pannadata", tag = "ratings-data",
                         rows = c(career_panna_asof.parquet = nrow(allr)),
                         min_row_frac = 0.9)
  cat(sprintf("Uploaded career_panna_asof.parquet to ratings-data, generation %s.\n", manifest$generation))
} else {
  cat("(upload skipped — set upload_career_panna_asof <- TRUE before sourcing to publish)\n")
}
cat("=== COMPLETE ===\n")
