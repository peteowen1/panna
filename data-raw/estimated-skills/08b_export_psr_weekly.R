# 08b_export_psr_weekly.R
# Compute and export weekly PSR snapshots for date-based player_psr() queries
#
# Generates skill estimates at weekly/monthly snapshot dates and applies PSR
# coefficients to produce opta_psr_weekly.parquet:
#   - Weekly snapshots for the last 2 years
#   - Monthly snapshots before that (back to 2015)
#
# Prerequisite: step 07 must have run (PSR coefficients in inst/extdata/)
#
# Outputs:
#   - pannadata/data/opta/opta_psr_weekly.parquet (uploaded to GitHub)

# 1. Setup ----

library(arrow)
devtools::load_all()

cache_dir <- file.path("data-raw", "cache-skills")
opta_dir  <- opta_data_dir()
dir.create(opta_dir, showWarnings = FALSE, recursive = TRUE)

cat("\n")
cat(paste(rep("#", 70), collapse = ""), "\n")
cat("#  PSR WEEKLY SNAPSHOT EXPORT\n")
cat(paste(rep("#", 70), collapse = ""), "\n\n")

# 2. Check Prerequisites ----

coef_xg <- system.file("extdata", "psr_coefficients.csv", package = "panna")
coef_gd <- system.file("extdata", "gd_psr_coefficients.csv", package = "panna")
if (coef_xg == "" && coef_gd == "") {
  stop("PSR coefficients not found. Run step 07 (07_train_psr_model.R) first.")
}
psr_target <- if (coef_xg != "") "xg" else "goals"
# Within-position normalization (panna#449): compute as-of weighted_90s-weighted
# role8 means directly from each snapshot's decayed/shrunk skills ("self"),
# avoiding raw-vs-shrunk scale bias (e.g. 4x last_man_tackle_p90 shift) and
# stale/zero external CSV cells. Set position_normalize <- FALSE to disable.
.psr_position_means <- if (exists("position_normalize") && !isTRUE(position_normalize)) {
  NULL
} else "self"
if (psr_target == "goals") {
  cat("Note: xG coefficients not found, using goal-diff PSR instead.\n")
  cat("Re-run step 07 after fixing splint xG columns for xG-based PSR.\n\n")
}

# No "_slim" variant: nothing produces it, and a stale one would beat the fresh file.
full_path  <- file.path(cache_dir, "01_match_stats.rds")
ms_path    <- full_path
if (!file.exists(ms_path)) {
  stop("Missing match stats cache. Run step 01 first.")
}

# 3. Load Data ----

cat("=== Loading Data ===\n")
cat(sprintf("  Match stats: %s\n", basename(ms_path)))
# panna#128 TRUE ROOT CAUSE: data.table::as.data.table() on an ALREADY-valid
# data.table performs a FULL DEEP COPY regardless — confirmed empirically
# (different object address after the call, ~4-11s locally on this table).
# It is NOT the identity/no-op shortcut it looks like. 01_match_stats.rds is
# already a data.table, so wrapping readRDS()'s result in as.data.table()
# here was a wasted ~6GB copy on every run — landing right when memory is
# cheapest, but an IDENTICAL wasted copy inside compute_position_multipliers()
# later (same anti-pattern, same table) is what actually tipped the 16GB GHA
# runner over (see the guard added there). setDT() (unlike as.data.table())
# genuinely is a cheap in-place fix for the stale .internal.selfref readRDS()
# leaves behind — confirmed empirically at ~0.00s, not a copy.
match_stats <- readRDS(ms_path)
data.table::setDT(match_stats)
if (!inherits(match_stats$match_date, "Date")) {
  match_stats[, match_date := as.Date(match_date)]
}
# Freshness guard (review R001): the GHA job once read a hand-uploaded cache
# that stopped at 2026-07-03 for three months, and every snapshot stamped with
# a later date was pure decay with no new minutes. Refuse to publish from a
# table whose newest match is more than PSR_MAX_STATS_AGE_DAYS (default 21)
# old. International breaks and the European summer are covered by the
# calendar-year leagues, so a real gap this long means the input is stale.
.max_age <- suppressWarnings(as.numeric(Sys.getenv("PSR_MAX_STATS_AGE_DAYS", "21")))
if (is.na(.max_age)) .max_age <- 21
.newest <- max(match_stats$match_date, na.rm = TRUE)
.age <- as.numeric(Sys.Date() - .newest)
cat(sprintf("  Match stats: %s rows, %s to %s (%d days old)\n",
            format(nrow(match_stats), big.mark = ","),
            min(match_stats$match_date, na.rm = TRUE), .newest, as.integer(.age)))
if (!is.finite(.age) || .age > .max_age) {
  stop(sprintf(paste0(
    "Match stats are stale: newest match %s is %s days old (limit %s). ",
    "Rebuild step 01 before 8b, or set PSR_MAX_STATS_AGE_DAYS to override."),
    .newest, round(.age), .max_age), call. = FALSE)
}
# Enrich with per-match xMetrics so the weekly PSR snapshots see the xG
# over-performance / gsaa skill features (same as steps 2/7). Without this the
# snapshot loop estimates skills from box-score-only stats and PSR is xG-blind
# (panna#126). ENV VAR not an R flag — same source(local=TRUE) scoping gotcha
# as PSR_REQUIRE_OFFSETS/PSR_FORCE_FULL_REBUILD. GHA sets XMETRICS_SOURCE=remote
# (no local xmetrics_bymatch/ tree); local pipeline runs default to "local".
# fail_if_missing_frac deliberately left at the library default (Inf, warn-only):
# a transient piggyback/network hiccup on the remote path would otherwise abort
# the ENTIRE weekly snapshot rather than just degrading this run to box-score-only
# (code review finding on panna#126's first draft — fixing the source is the
# actual bug; fail-fast hardening needs retry logic first, tracked separately).
xm_source <- if (identical(Sys.getenv("XMETRICS_SOURCE"), "remote")) "remote" else "local"
match_stats <- enrich_match_stats_with_xmetrics(match_stats, verbose = FALSE,
                                                source = xm_source)
gc(verbose = FALSE)
.log_rss("08b: loaded + xmetrics-enriched match_stats")

# Stable per-player GK lookup, computed ONCE on the full match history here
# (before match_stats gets column-narrowed for the snapshot loop below) and
# joined onto each date's `skills` by player_id -- estimate_player_skills()
# returns a DIFFERENT table shape (one row per player, decay-weighted), not a
# row-filter of match_stats, so this can't just ride along as a column the
# way it does in scripts that slice match_stats directly. .detect_gk_rows()'s
# majority vote is NOT scope-invariant across per-date slices -- see
# compute_player_psv()'s is_gk roxygen (R/psr.R) and panna PR #250.
.is_gk_lookup <- unique(
  data.table::data.table(player_id = match_stats$player_id,
                          is_gk = .detect_gk_rows(match_stats)),
  by = "player_id"
)

# Finer (role8) normalization role, resolved ONCE on the full match history for
# exactly the same reasons as .is_gk_lookup above: `skills` is a different table
# shape (one decay-weighted row per player) carrying only the BROAD
# `primary_position`, from which the finer bucket is not recoverable. Resolved
# by minutes-weighted mode so a centre-back who covered at right-back for three
# games doesn't change bucket. Only consumed when the means artifact is keyed on
# role8 -- `.position_normalize_skills()` detects the grain and ignores an
# override it doesn't need.
#
# Resolved PER SNAPSHOT DATE inside the loop, NOT once career-wide. A career
# mode is both era-inappropriate (a player who converted from full-back to
# centre-back would be scored as a centre-back in the seasons he spent at
# full-back) and a LOOK-AHEAD -- a 2016 snapshot's bucket informed by 2024
# minutes -- which cuts against the whole as-at design of these snapshots.
#
# Measured on this table rather than assumed: a career bucket disagrees with the
# season-appropriate one on 19.16% of player-seasons and 16.36% of minutes,
# affecting 31.42% of players, with a median PSR error of 0.0173 on the rows it
# touches. The entire role8 normalization fix is worth 0.0055-0.0184, so the
# career shortcut would have cost about what the fix gained. Named cases:
# Declan Rice (career CM, seasons at CB and DM), Son Heung-Min (career ST,
# seasons at AM and W), Koke, Xhaka, Brandt, Sabitzer.
#
# Cost is trivial -- the trailing-window filter cuts each pass to ~5% of rows,
# so this is seconds across the whole run, not the hours an earlier estimate
# claimed.
#
# These columns are snapshotted BEFORE match_stats is narrowed for the loop: the
# narrowing drops `position_side`, and classify_role() silently returns "UNK"
# for every outfielder without it -- the exact collapse review found on
# 2026-09-14 in 02_player_ratings_to_team.R.
# classify_role() is date-independent, so it runs ONCE here rather than per
# snapshot -- measured at ~8.6s/date on this table, i.e. ~34 min across 237
# dates if left inside the loop.
.role8_src <- .role8_prepare(match_stats)
cat(sprintf("  role8 source prepared: %s rows, %.1f%% resolvable (pre-narrowing)\n",
            format(nrow(.role8_src), big.mark = ","),
            100 * mean(.role8_src$role8 != "OTHER")))
data.table::setkey(.is_gk_lookup, player_id)
cat(sprintf("  Rows: %s | Date range: %s to %s\n",
            format(nrow(match_stats), big.mark = ","),
            min(match_stats$match_date),
            max(match_stats$match_date)))

decay_params_path <- file.path(cache_dir, "02b_decay_params.rds")
decay_params <- if (file.exists(decay_params_path)) {
  cat("  Using optimized decay params\n")
  readRDS(decay_params_path)
} else {
  cat("  Using default decay params\n")
  get_default_decay_params()
}

# 4. Define Snapshot Dates ----

cat("\n=== Defining Snapshot Dates ===\n")

today       <- Sys.Date()
min_history <- min(match_stats$match_date) + 365L  # Need 1yr history minimum

# FIXED-EPOCH grid (run-date-invariant). The old grid was anchored to `today`
# (seq(today - 730, today, by = 7)), so runs on different weekdays generated
# DIFFERENT date grids: the incremental's `snapshot_dates %in% keep_existing`
# never matched ("Dates to recompute: 235 (down from 235)" in the 2026-07-01
# GHA log), every run recomputed the full grid, and the released parquet
# accumulated interleaved near-duplicate dates from each anchor (4.06M -> 5.15M
# kept rows in one week). Anchoring weekly dates to a constant Monday and
# monthly dates to the same epoch makes the grid identical across runs, so the
# incremental actually skips covered dates.
GRID_EPOCH <- as.Date("2000-01-03")                       # a Monday, pre-data
grid_today <- GRID_EPOCH + (as.integer(today - GRID_EPOCH) %/% 7L) * 7L
cutoff_weekly <- grid_today - 728L                        # 104 weeks, grid-aligned

# Weekly for last 2 years, monthly (every 4 weeks) before that. `today` itself
# is appended as the ONE deliberate off-grid date so the newest snapshot is
# never stale (a Wednesday cron would otherwise publish Monday's state): it is
# recomputed every run and dropped from keep_existing by the grid filter below,
# so exactly one off-grid date (the current run's) ever exists in the parquet.
recent_weekly  <- seq(cutoff_weekly, grid_today, by = "7 days")
older_monthly  <- seq(GRID_EPOCH, cutoff_weekly - 1L, by = "28 days")
snapshot_dates <- sort(unique(c(older_monthly, recent_weekly, today)))
snapshot_dates <- snapshot_dates[snapshot_dates >= min_history]
on_grid <- function(d) (as.integer(d - GRID_EPOCH) %% 7L == 0L) |
                       (as.integer(d - GRID_EPOCH) %% 28L == 0L)

cat(sprintf("  Total snapshot dates: %d (%s to %s)\n",
            length(snapshot_dates),
            min(snapshot_dates),
            max(snapshot_dates)))
cat(sprintf("  Weekly (last 2yr): %d | Monthly (older): %d\n",
            length(recent_weekly),
            length(older_monthly[older_monthly >= min_history])))

# --- Incremental update: reuse prior weekly parquet if available ----
#
# Most dates are stable week-to-week — re-computing every date on every weekly
# run is wasted work. Download the existing release parquet, keep rows for
# dates older than a "recompute buffer" (handles retroactive match updates),
# and compute only the missing dates.
#
# Failure policy: fall back to full rebuild ONLY when the asset doesn't exist
# yet (first run) or when PSR_FORCE_FULL_REBUILD=1 is set. Auth, network, or
# corruption errors halt the job — silently full-rebuilding on every failure
# mode would mask a persistent regression behind a 60-min elapsed-time delta.
message("\n=== Incremental Update Check ===")

recompute_buffer_days <- 28L   # Recompute the last 4 weeks (covers late results)
force_full_rebuild <- nzchar(Sys.getenv("PSR_FORCE_FULL_REBUILD"))

# RAW MODE (panna#216, 2026-11-01): PSR_RAW_UNCALIBRATED=1 writes the weekly
# snapshots WITHOUT the position calibration, to a separate file, for refitting
# that calibration on the as-at ratings (Pete's call: calibrate the number the
# site shows). Three switches, all forced: a full rebuild (reused release rows are
# calibrated, so mixing them in would corrupt the fit), no calibration, and no
# upload -- set again just before the upload check, so no caller can turn it back on.
psr_raw_mode <- nzchar(Sys.getenv("PSR_RAW_UNCALIBRATED"))
if (psr_raw_mode) {
  force_full_rebuild <- TRUE
  message("  PSR_RAW_UNCALIBRATED set - full rebuild, NO position calibration, ",
          "local file only (never uploaded)")
}

# SKILLS SIDECAR (player-stat model P1; pannaverse docs/plans/PLAYER-STAT-MODEL.md
# section 6). PSR_SKILLS_SIDECAR=<path> also writes the chosen per-90 skill
# estimates of every snapshot to <path>, on a WEEKLY grid from
# PSR_SKILLS_SIDECAR_FROM (default 2022-07-04) -- the PSR grid is monthly before
# its last 104 weeks, too stale for a "day before the match" input. Like raw
# mode: a full rebuild (reused release rows carry no skills), the PSR file goes
# to its own name, and nothing is uploaded -- forced again at the upload check.
# yellow_cards_p90 is not a PSR skill; it is estimated in this mode only.
skills_sidecar_path <- Sys.getenv("PSR_SKILLS_SIDECAR")
skills_sidecar_on <- nzchar(skills_sidecar_path)
if (skills_sidecar_on) {
  force_full_rebuild <- TRUE
  skills_sidecar_from <- as.Date(Sys.getenv("PSR_SKILLS_SIDECAR_FROM", "2022-07-04"))
  if (is.na(skills_sidecar_from)) stop("PSR_SKILLS_SIDECAR_FROM is not a date")
  skills_sidecar_stats <- trimws(strsplit(Sys.getenv("PSR_SKILLS_SIDECAR_COLS",
    paste("goals_p90,shots_p90,shots_on_target_p90,assists_p90,key_passes_p90,tackles_p90",
          "interceptions_p90,clearances_p90,fouls_p90,was_fouled_p90,saves_p90",
          "goals_conceded_p90,yellow_cards_p90", sep = ",")), ",")[[1]])
  message(sprintf("  PSR_SKILLS_SIDECAR set - full rebuild, weekly grid from %s, %d skill columns -> %s (PSR never uploaded)",
                  skills_sidecar_from, length(skills_sidecar_stats), skills_sidecar_path))
}

# Model fingerprint (review R016): everything that turns skills into a PSR
# value. Reused rows must have been scored by the SAME model, or the published
# history is mixed-vintage (old weeks on old coefficients, new weeks on new).
# Stamped on every row as `model_fingerprint`; a mismatch, or a file from
# before the stamp existed, forces a full rebuild below. Inputs are hashed as
# FILE BYTES (not R objects) so the hash cannot move with an R/data.table
# version. Package CODE changes (compute_player_psr(), the normalisation, a
# constant) are not covered: after one, run with PSR_FORCE_FULL_REBUILD=1.
.fp_file <- function(p) if (nzchar(p) && file.exists(p)) digest::digest(p, algo = "sha256", file = TRUE) else "absent"
.extdata <- system.file("extdata", package = "panna")
# Every PSR/OSR/DSR coefficient set the scorer can read: outfield xg / gd /
# blend and the separate goalkeeper model (gk_*), which step 07 can retrain
# on its own. spm_* are SPM coefficients, not PSR.
.coef_files <- sort(setdiff(
  list.files(.extdata, pattern = "(psr|osr|dsr)_coefficients\\.csv$"),
  list.files(.extdata, pattern = "^spm_")))
psr_model_fingerprint <- digest::digest(list(
  coefficients   = vapply(file.path(.extdata, .coef_files), .fp_file, character(1), USE.NAMES = FALSE),
  coef_names     = .coef_files,
  target         = psr_target,
  position_means = if (is.null(.psr_position_means)) "off" else if (identical(.psr_position_means, "self")) "self_w90" else
    .fp_file(file.path(.extdata, "position_role_means.csv")),
  decay_params   = .fp_file(decay_params_path),
  offsets        = .fp_file(file.path(cache_dir, "psr_league_offsets.parquet")),
  calibration    = .fp_file(file.path(.extdata, "psr_calibration.csv"))
), algo = "sha256")
message(sprintf("  PSR model fingerprint: %s", substr(psr_model_fingerprint, 1, 12)))

# Narrow BEFORE the incremental check (2026-11-16): the 11 Nov run peaked at
# 13.0 GB holding the full-width table (8.4 GB R heap at 2.15M rows) while the
# check below read the existing parquet; at 2.49M rows (panna#469 lineup
# minutes) that reaches ~14.3 GB on the 16 GB runner. Nothing between here
# and the snapshot loop reads the dropped columns.

# Auto-detect stat columns the same way estimate_player_skills() does
# Detect skill columns the SAME way the package estimator does. MUST catch
# `_per90` (the xG / finishing over-performance xMetrics + the 5 duel WOE), not
# just `_p90`, and union the registered PSR/GK skill lists. The old `_p90$`-only
# grep silently dropped every `_per90` feature from the weekly PSR — they were in
# the coefficient set but never estimated here. See psr.R
# .estimate_prematch_skills_batch (same `_p90$|_per90$` + skill-col union).
# Sidecar only: the card rate, from the raw count, before narrowing drops it.
# Reattached after narrowing (that keeps every row, in order). Not in
# stat_cols_all, so the PSR skill set is unchanged.
.sidecar_cards <- NULL
if (skills_sidecar_on && "yellow_cards_p90" %in% skills_sidecar_stats) {
  if (!all(c("yellow_cards", "total_minutes") %in% names(match_stats)))
    stop("PSR_SKILLS_SIDECAR asks for yellow_cards_p90 but match_stats has no yellow_cards / total_minutes")
  .yc <- as.numeric(match_stats[["yellow_cards"]]); .yc[is.na(.yc)] <- 0   # Opta leaves a zero blank
  .sidecar_cards <- .yc / (as.numeric(match_stats[["total_minutes"]]) / 90)
  .n_bad <- sum(!is.finite(.sidecar_cards))
  if (.n_bad > 0) message(sprintf("  Sidecar: %d row(s) with no usable minutes get yellow_cards_p90 = NA (not Inf)", .n_bad))
  .sidecar_cards[!is.finite(.sidecar_cards)] <- NA_real_
  rm(.yc, .n_bad)
}
p90_cols   <- grep("_p90$|_per90$", names(match_stats), value = TRUE)
eff_cols   <- intersect(names(.classify_skill_stats()), names(match_stats))
reg_cols   <- tryCatch(union(.get_psr_skill_cols(), .get_gk_skill_cols()),
                       error = function(e) character(0))
stat_cols_all <- intersect(unique(c(p90_cols, eff_cols, reg_cols)), names(match_stats))
cat(sprintf("  Stat columns detected: %d\n", length(stat_cols_all)))

# panna#128: narrow match_stats ONCE to only the columns anything downstream
# actually reads. 01_match_stats.rds carries 400+ box-score/metadata columns;
# estimate_player_skills() only ever touches player_id/player_name/match_date/
# position/total_minutes/stat_cols, but ALSO looks up denominator columns for
# efficiency-ratio stats (e.g. shots for shot_accuracy) via .compute_denominator()
# — those are real box-score columns, not derived, so they must be kept too.
# Every downstream operation (setorder, the offsets pl_src extraction, the
# per-date loop's own `dt[md < target_date]` filter inside
# estimate_player_skills) was paying to touch/copy/reorder all 400+ columns
# when it only ever needed ~165 — the compounding cost behind the OOM.
# Verified locally: narrowed vs full-width match_stats produce IDENTICAL
# skill estimates (data-raw/debug/_run_verify_narrow_equivalence.R). Built via
# `[[` (not bracket-select) — same safe pattern as the pl_src fix below.
.log_rss("08b: before narrowing match_stats")
.psr_lg_col_early <- if ("competition" %in% names(match_stats)) "competition" else
                     if ("league" %in% names(match_stats)) "league" else NULL
needed_cols_loop <- .compute_snapshot_loop_columns(
  available_cols = names(match_stats),
  stat_cols = stat_cols_all,
  extra_cols = c("player_id", "player_name", "match_date", "position",
                "total_minutes", .psr_lg_col_early)
)
match_stats <- data.table::setDT(stats::setNames(
  lapply(needed_cols_loop, function(cc) match_stats[[cc]]),
  needed_cols_loop
))
cat(sprintf("  Narrowed match_stats to %d columns for the snapshot loop\n", ncol(match_stats)))
if (!is.null(.sidecar_cards)) {
  stopifnot(length(.sidecar_cards) == nrow(match_stats))
  match_stats[, yellow_cards_p90 := .sidecar_cards]
  rm(.sidecar_cards)
}
# The full-width table (~420 cols) is unreferenced now but not yet collected;
# free it before the next allocations. 2026-10-14 the runner died right here
# twice once the table grew past ~2.1M rows (runs 38506136847, 38507208923).
gc(verbose = FALSE, full = TRUE)
.log_rss("08b: after narrowing match_stats")

# Read as an Arrow Table, NOT a data frame (2026-10-14 OOM, run 38584211411):
# the 8.2M-row file is ~0.6 GB in R, and as.data.table() plus the subset
# copies below took ~2.5 GB on top of match_stats' 9.2 GB, killing the
# runner during this check on the first run that took the incremental path.
# Dates and fingerprints are checked on the Arrow side; only the reused rows
# become a data.table, and the Table is dropped right after on every path.
existing_parquet <- NULL
if (force_full_rebuild) {
  message("  PSR_FORCE_FULL_REBUILD set - skipping incremental check")
} else {
  # piggyback writes under the asset's original name, so download into a
  # dedicated subdir and read from <dir>/<asset>. Earlier versions of this
  # block referenced a non-existent suffix and silently skipped the fast path.
  dl_dir <- file.path(tempdir(), "psr_weekly_existing")
  dir.create(dl_dir, showWarnings = FALSE, recursive = TRUE)
  existing_path <- file.path(dl_dir, "opta_psr_weekly.parquet")
  if (file.exists(existing_path)) file.remove(existing_path)

  .log_rss("08b: incr check: before download")
  existing_parquet <- tryCatch({
    piggyback::pb_download(
      file = "opta_psr_weekly.parquet",
      repo = "peteowen1/pannadata",
      tag  = "opta-latest",
      dest = dl_dir,
      overwrite = TRUE
    )
    if (file.exists(existing_path)) {
      .log_rss("08b: incr check: existing file downloaded")
      tbl <- arrow::read_parquet(existing_path, as_data_frame = FALSE)
      .log_rss("08b: incr check: existing file read as Arrow Table")
      tbl
    } else {
      message("  Release exists but asset 'opta_psr_weekly.parquet' not in it - full rebuild")
      NULL
    }
  }, error = function(e) {
    msg <- conditionMessage(e)
    # piggyback surfaces missing assets with varied phrasings — accept any of
    # these as a legitimate "first run" signal and fall back silently.
    is_missing <- grepl("not found|404|no asset|unable to find",
                        msg, ignore.case = TRUE)
    if (is_missing) {
      message("  No existing parquet on release (first run) - full rebuild")
      return(NULL)
    }
    # Auth / network / corruption: fail loudly. Silent fallback here would
    # mask a 60-minute elapsed-time regression for days.
    stop(sprintf(
      "Failed to fetch existing opta_psr_weekly.parquet: %s\n  ",
      msg),
      "Refusing to silently fall back to full rebuild. ",
      "Set PSR_FORCE_FULL_REBUILD=1 to override if this is intentional.",
      call. = FALSE)
  })
}

keep_existing <- NULL
recompute_cutoff <- today - recompute_buffer_days
n_before <- length(snapshot_dates)
incremental_active <- FALSE
existing_n_dates <- 0L

if (!is.null(existing_parquet) && "snapshot_date" %in% names(existing_parquet) &&
    existing_parquet$num_rows > 0) {
  existing_cols <- names(existing_parquet)
  existing_nrow <- existing_parquet$num_rows
  # One Date per row (8 bytes x 8.2M = ~66 MB); the string columns stay in Arrow.
  existing_row_dates <- as.Date(as.vector(existing_parquet$snapshot_date))
  .log_rss("08b: incr check: row dates read")
  existing_dates <- sort(unique(existing_row_dates))
  existing_n_dates <- length(existing_dates)

  # Schema compatibility: all expected output columns must be present in the
  # existing parquet. Missing columns = schema drift, fall back with a loud
  # warning so the daily health check (which greps for Warning:) flags it.
  expected_cols <- c("snapshot_date", "player_id", "player_name",
                     "primary_position", "psr", "osr", "dsr", "weighted_90s")
  missing_cols <- setdiff(expected_cols, existing_cols)
  has_fp <- "model_fingerprint" %in% existing_cols
  # Distinct fingerprints computed in Arrow: a handful of values, not 8.2M strings.
  existing_fps <- if (has_fp) as.vector(unique(existing_parquet$model_fingerprint)) else character(0)
  .log_rss("08b: incr check: fingerprints read")
  if (length(missing_cols) > 0) {
    warning(sprintf(
      "opta_psr_weekly.parquet schema mismatch: existing release missing [%s]. ",
      paste(missing_cols, collapse = ", ")),
      "Falling back to full rebuild. Investigate whether the schema changed ",
      "intentionally.", call. = FALSE)
  } else if (!has_fp ||
             any(existing_fps != psr_model_fingerprint, na.rm = TRUE) ||
             anyNA(existing_fps)) {
    # Expected after a retrain (new coefficients/calibration/offsets/means)
    # and once for every file published before the stamp: not a warning.
    message(sprintf(
      "  Existing parquet was scored by a different PSR model (%s) - full rebuild so every snapshot uses the current one",
      if (!has_fp) "no fingerprint" else
        paste(unique(substr(stats::na.omit(existing_fps), 1, 12)), collapse = ", ")))
    if (nzchar(Sys.getenv("GITHUB_ACTIONS")))
      message("::notice::PSR model changed since the last publish - weekly history fully rebuilt")
  } else {
    # Keep rows strictly older than the recompute buffer, AND only rows ON the
    # fixed grid: the bug-era parquet accumulated interleaved off-grid dates
    # (today-anchored grids from different run weekdays, offset-free GHA
    # recomputes, per-run `today` singletons). Off-grid rows are purged here so
    # legacy pollution drains instead of being carried forward verbatim.
    # !is.na(): the old data.table filter dropped NA-date rows; keep that.
    before_cutoff <- !is.na(existing_row_dates) & existing_row_dates < recompute_cutoff
    keep_mask <- before_cutoff & on_grid(existing_row_dates)
    # Filter in Arrow, then convert only the kept rows (one copy, ~0.6 GB).
    keep_existing <- data.table::setDT(as.data.frame(existing_parquet[keep_mask, ]))
    .log_rss("08b: incr check: keep_existing converted")
    keep_existing[, snapshot_date := as.Date(snapshot_date)]
    stopifnot(nrow(keep_existing) == sum(keep_mask))
    n_purged <- sum(before_cutoff) - nrow(keep_existing)
    rm(before_cutoff, keep_mask)
    if (n_purged > 0)
      message(sprintf("  Purged %s off-grid legacy rows from keep_existing",
                      format(n_purged, big.mark = ",")))
    # Skip target snapshot_dates already covered by keep_existing
    already_covered <- snapshot_dates %in% keep_existing$snapshot_date
    snapshot_dates <- snapshot_dates[!already_covered]
    incremental_active <- TRUE

    message(sprintf("  Existing parquet: %s rows covering %d dates (%s to %s)",
                    format(existing_nrow, big.mark = ","),
                    length(existing_dates),
                    min(existing_dates), max(existing_dates)))
    message(sprintf("  Recompute buffer: last %d days (dates >= %s)",
                    recompute_buffer_days, recompute_cutoff))
    message(sprintf("  Reused rows: %s (snapshot_date < %s)",
                    format(nrow(keep_existing), big.mark = ","),
                    recompute_cutoff))
    message(sprintf("  Dates to recompute: %d (down from %d)",
                    length(snapshot_dates), n_before))
  }
} else {
  message("  No valid existing data - computing all dates fresh")
}
# Free the Arrow Table on EVERY path. Before 2026-10-15 the full-rebuild path
# never freed the existing file, carrying ~1.2 GB into the 14.7 GB peak.
existing_parquet <- NULL
if (exists("existing_row_dates", inherits = FALSE)) rm(existing_row_dates)
invisible(gc(verbose = FALSE, full = TRUE))
.log_rss("08b: after incremental check (existing file freed)")

# Safety net: the incremental filter may legitimately leave zero dates when
# everything is already covered outside the buffer. In that case, refresh
# today's snapshot so the release always has a current row. BUT if we had
# zero dates *before* incremental filtering that points to an upstream bug
# in snapshot date generation — refuse to publish rather than masking it.
if (length(snapshot_dates) == 0) {
  if (n_before == 0) {
    stop("snapshot_dates empty before incremental filtering - ",
         "check recent_weekly / older_monthly generation. ",
         "Refusing to publish a single-date parquet over the existing release.",
         call. = FALSE)
  }
  message("  All target dates already covered; refreshing today's snapshot only")
  snapshot_dates <- today
}

# SMOKE TEST: recompute only the most recent N snapshot date(s) for a fast top-20
# sanity check before the full multi-hour rebuild. Set psr_smoke_n before sourcing.
# Overrides the incremental result deliberately — which BREAKS the incremental
# invariant (dates >= recompute_cutoff are neither kept nor recomputed), so the
# resulting parquet is missing snapshots and must NEVER upload: force upload_psr
# off rather than trusting the caller to remember (a forgotten flag would clobber
# the released opta_psr_weekly.parquet with weeks of missing history).
if (exists("psr_smoke_n") && psr_smoke_n > 0) {
  full_dates <- sort(unique(c(older_monthly, recent_weekly)))
  full_dates <- full_dates[full_dates >= min_history]
  snapshot_dates <- utils::tail(full_dates, psr_smoke_n)
  upload_psr <- FALSE
  cat(sprintf("  SMOKE: limiting to %d most-recent snapshot date(s): %s (upload_psr forced FALSE)\n",
              length(snapshot_dates), paste(snapshot_dates, collapse = ", ")))
}

if (skills_sidecar_on) {
  .sc_start <- GRID_EPOCH + ((as.integer(skills_sidecar_from - GRID_EPOCH) + 6L) %/% 7L) * 7L
  snapshot_dates <- sort(unique(c(seq(.sc_start, grid_today, by = "7 days"), today)))
  .sc_smoke <- suppressWarnings(as.integer(Sys.getenv("PSR_SKILLS_SIDECAR_SMOKE_N", "")))
  if (!is.na(.sc_smoke) && .sc_smoke > 0) snapshot_dates <- utils::tail(snapshot_dates, .sc_smoke)
  keep_existing <- NULL
  message(sprintf("  Sidecar grid: %d weekly dates, %s to %s", length(snapshot_dates),
                  min(snapshot_dates), max(snapshot_dates)))
}
sidecar_list <- list()

# 4b. Stream existing rows to disk to free RAM before the snapshot loop ----
#
# keep_existing is a 7-8M row data.table (~500MB). It's only consumed at the
# very end during the merge step, but holding it in memory for the entire
# snapshot loop steals headroom from per-iteration intermediates and trips
# the OOM ceiling on standard GHA runners. Stream it to a tempfile, free the
# in-memory reference, and read it back at merge time.
#
# Also capture metadata (column names, date count) needed for the schema-drift
# check and date-coverage assertion at the end so we can fully drop
# existing_parquet / existing_dt too.

existing_schema_cols <- NULL
# existing_n_dates (dates in the whole existing file) is set by the
# incremental check above; it only gates the coverage assertion when rows
# are reused, so zero it otherwise to keep the old semantics.
if (is.null(keep_existing) || nrow(keep_existing) == 0) existing_n_dates <- 0L

if (!is.null(keep_existing) && nrow(keep_existing) > 0) {
  existing_schema_cols <- names(keep_existing)

  # Keep keep_existing in memory through the loop. Earlier versions streamed
  # it to a parquet file under cache_dir to free ~500 MB of RAM during the
  # snapshot loop, but the streamed file kept vanishing on GHA (v6 hit the
  # guard: file genuinely absent at merge time despite successful write —
  # leading-dot filename appears to be the trigger; visible-named chunks in
  # the same dir survived fine in v6). Now that the loop has gc(full=TRUE)
  # every iteration (added in v5), peak memory is bounded by ONE iter's
  # transients rather than 10 iters' worth — keep_existing's 500 MB fits
  # comfortably below the 7 GB ceiling without needing the disk round-trip.
  message(sprintf("  Holding keep_existing in memory: %s rows (~%s)",
                  format(nrow(keep_existing), big.mark = ","),
                  format(utils::object.size(keep_existing), units = "auto")))
}

# 5. Pre-Compute Shared Data (position multipliers + prior centers) ----
#
# Position multipliers and global prior centers change negligibly across dates
# when computed from the full dataset. Computing them once and passing via
# decay_params$position_multipliers / $prior_centers avoids re-running
# compute_position_multipliers() on every snapshot date (saves ~N_stats × 4
# which() calls × 231 dates = tens of thousands of vector scans).

cat("\n=== Pre-Computing Shared Priors ===\n")


# Pre-sort by date so each date filter is a fast prefix scan
data.table::setorder(match_stats, match_date)
match_date_vec <- match_stats$match_date  # cached for binary search
cat(sprintf("  match_stats sorted by date\n"))
.log_rss("08b: after sort")

# --- Cross-league PSR offsets (transfer-graph calibration) ----
# PSR is built from box-score rates that barely vary by league, so strong
# players in weakly-connected leagues post inflated PSR. Step 06 estimates a
# per-league additive offset from player transfers (Big-5 anchored) and saves
# it; we load that table and add it so the weekly snapshots use the IDENTICAL
# calibration the seasonal/WC PSR uses. To look up each player's offset we
# attach their "current" league as of the snapshot date (max-minutes competition
# in the trailing window, falling back to all-time-before-d).
psr_offsets_path <- file.path(cache_dir, "psr_league_offsets.parquet")
psr_offsets <- if (file.exists(psr_offsets_path)) {
  arrow::read_parquet(psr_offsets_path)
} else NULL
psr_lg_col <- if ("competition" %in% names(match_stats)) "competition" else
              if ("league" %in% names(match_stats)) "league" else NULL
psr_apply_offsets <- !is.null(psr_offsets) && !is.null(psr_lg_col) &&
                     "total_minutes" %in% names(match_stats)
if (psr_apply_offsets) {
  # DECAY-WEIGHTED BLEND of league offsets (not a single primary league): each
  # game contributes its league's offset, weighted by PSR's OWN skill recency
  # (decay_params$rate, ~231-day half-life) so the blend matches how the smoothed
  # skills weight games. End-added per player below. This handles mid-season
  # movers correctly (a 60/40 split gets a blended discount, converging as the
  # window fills) instead of snapping to the single max-minutes league. Mirrors
  # the EPR decay-blend; PSR uses its shorter decay, not EPR's 900d.
  # panna#128: get(psr_lg_col) evaluated INSIDE the data.table [i, j] call
  # (as this used to read) breaks data.table's fast column-reference path —
  # confirmed empirically on GHA: this single line left ~5.4GB of RSS the OS
  # never reclaimed even though R's own gc() showed the resulting pl_src was
  # genuinely tiny (~60MB, exactly right for a 4-col x 1.9M-row table).
  # Extracting the column ONCE via `[[` first avoids whatever fallback path
  # get()-in-`[` was triggering.
  .lg_vec <- match_stats[[psr_lg_col]]
  .lg_keep <- !is.na(.lg_vec)
  pl_src <- match_stats[.lg_keep, .(player_id, match_date, total_minutes)]
  pl_src[, .lg := .lg_vec[.lg_keep]]
  rm(.lg_vec, .lg_keep)
  PSR_BLEND_LAMBDA <- decay_params$rate          # per-day; ~231d half-life
  blend_src <- merge(pl_src,
                     data.table::as.data.table(psr_offsets)[, .(.lg = league, .off = offset)],
                     by = ".lg", all.x = TRUE)
  # leagues without an offset contribute 0 -- but say so (review R094)
  panna:::.warn_leagues_without_offset(
    blend_src$.lg, data.table::data.table(league = psr_offsets$league, .off = psr_offsets$offset),
    "08b weekly PSR blend", minutes = blend_src$total_minutes)
  blend_src[is.na(.off), .off := 0]
  .maxmd_psr <- as.numeric(max(blend_src$match_date))
  # gfac = exp(-lambda*(d - md))*mins; the exp(-lambda*d) common factor cancels in
  # the blend ratio, so precompute the max-date-shifted per-game weight once.
  blend_src[, gfac := exp(-PSR_BLEND_LAMBDA * (.maxmd_psr - as.numeric(match_date))) * total_minutes]
  blend_src[, woff := gfac * .off]
  data.table::setkey(blend_src, match_date)
  .blend_offset_asof <- function(d) {
    hist <- blend_src[match_date < d]
    if (!nrow(hist)) return(NULL)
    hist[, .(.boff = sum(woff) / sum(gfac)), by = player_id]
  }
  cat(sprintf("  PSR league offsets loaded (%d leagues); decay-weighted blend built (%s, lambda=%.4f ~ %d-day half-life)\n",
              nrow(psr_offsets), psr_lg_col, PSR_BLEND_LAMBDA, round(log(2) / PSR_BLEND_LAMBDA)))
  .log_rss("08b: after offset blend")
} else {
  cat(sprintf("  NOTE: PSR league offsets %s -> not applied\n",
              if (is.null(psr_offsets)) "not found (run step 06 first)" else "disabled (no competition/minutes)"))
  # Building offset-free snapshots and uploading them MIXES conventions in the
  # released parquet (this silently happened on every GHA weekly run until
  # 2026-07-04 — psr_league_offsets.parquet was never downloaded to the runner).
  # Publishing callers must set PSR_REQUIRE_OFFSETS=1 (the workflow does) so a
  # missing/inapplicable offsets table fails the run instead of degrading it.
  # ENV VAR, not an R flag: 08b is sourced via source(local = TRUE) inside
  # run_skills_pipeline's step closure, so a globalenv flag with
  # exists(inherits = FALSE) is invisible here — same pattern as
  # PSR_FORCE_FULL_REBUILD. The R flag is still honoured for direct sourcing.
  if (nzchar(Sys.getenv("PSR_REQUIRE_OFFSETS")) ||
      (exists("psr_require_offsets") && isTRUE(psr_require_offsets))) {
    stop("PSR league offsets required (PSR_REQUIRE_OFFSETS/psr_require_offsets) but not ",
         "available - refusing to build an offset-free weekly parquet over the released one.",
         call. = FALSE)
  }
}

# Position multipliers from full dataset
# Normal runs: exactly stat_cols_all. Sidecar: plus the card rate, so it gets the
# same position multipliers and prior centre as every other skill.
.est_stat_cols <- if (skills_sidecar_on) c(stat_cols_all, intersect("yellow_cards_p90", names(match_stats))) else stat_cols_all
if (skills_sidecar_on) {
  .unknown <- setdiff(skills_sidecar_stats, .est_stat_cols)
  if (length(.unknown)) stop("PSR_SKILLS_SIDECAR_COLS names columns 08b does not estimate: ", paste(.unknown, collapse = ", "))
}
pos_mults_precomp <- compute_position_multipliers(match_stats, .est_stat_cols)
cat(sprintf("  Position multipliers computed\n"))

# Prior centers (minutes-weighted global mean per stat) from full dataset
wts_all   <- as.numeric(match_stats$total_minutes)
wts_all[is.na(wts_all)] <- 0
total_wt  <- sum(wts_all)
prior_centers_precomp <- vapply(.est_stat_cols, function(sc) {
  v <- as.numeric(match_stats[[sc]])
  v[is.na(v)] <- 0
  if (total_wt > 0) sum(v * wts_all) / total_wt else 0
}, numeric(1))
cat(sprintf("  Prior centers computed\n\n"))

# Augment decay_params with pre-computed values so estimate_player_skills()
# skips recomputing these inside each loop iteration
decay_params_fast <- decay_params
decay_params_fast$position_multipliers <- pos_mults_precomp
decay_params_fast$prior_centers        <- prior_centers_precomp

# Pre-compute match_date exponentials: the decay weight
#   exp(-lam * (target_date - match_date))
# factors as
#   exp(lam * match_date) * exp(-lam * target_date)
# The first factor depends only on match_date (time-invariant across snapshot
# dates), so we compute it once per unique lambda and cache as columns on
# match_stats. Each snapshot iteration then replaces ~530K exp() calls per
# lambda with a single scalar multiply inside estimate_player_skills(). For
# full rebuilds (~200+ dates) this saves several minutes of exp() calls, but
# adds N_lambdas * N_rows * 8 bytes of columns to match_stats — on current
# data that's ~540MB, which OOM-kills the step on standard GHA runners when
# combined with the filtered copy `estimate_player_skills()` creates.
#
# For weekly incremental runs (~5 dates), the exp() savings are negligible
# (~5 seconds total) and not worth the memory. Threshold chosen so a normal
# weekly cron skips the precompute but a force-rebuild still gets the speed.
MEXP_PRECOMPUTE_MIN_DATES <- 50L

# Gate the precompute behind PSR_PRECOMPUTE_MEXP=1. The size-based threshold
# alone wasn't enough — a 100+ date catch-up run from a multi-day scrape outage
# triggers the precompute on a runner that can't fit it, OOMing at iteration 1.
# Default-off keeps GHA runs on the slow path (a few extra minutes of exp() calls,
# safely fits in 7GB). Local runs on bigger machines opt in for the speedup.
mexp_enabled <- nzchar(Sys.getenv("PSR_PRECOMPUTE_MEXP")) &&
                length(snapshot_dates) >= MEXP_PRECOMPUTE_MIN_DATES

if (mexp_enabled) {
  cat("\n=== Pre-Computing Decay Exponentials ===\n")
  mexp_start <- Sys.time()

  match_date_num <- as.numeric(match_stats$match_date)

  stat_lambdas_all <- vapply(stat_cols_all,
                             function(s) panna:::.resolve_lambda(s, decay_params_fast,
                                                                 panna:::.classify_skill_stats()),
                             numeric(1))
  all_lambdas <- unique(c(decay_params_fast$rate, stat_lambdas_all))
  all_lambdas <- all_lambdas[!is.na(all_lambdas)]

  precomputed_mexp <- list()
  for (j in seq_along(all_lambdas)) {
    lam <- all_lambdas[j]
    col_name <- sprintf(".mexp_%d", j)
    data.table::set(match_stats, j = col_name, value = exp(lam * match_date_num))
    precomputed_mexp[[as.character(lam)]] <- col_name
  }
  decay_params_fast$precomputed_match_exp <- precomputed_mexp

  cat(sprintf("  Cached exp() for %d unique lambdas in %.1fs\n",
              length(all_lambdas),
              as.numeric(difftime(Sys.time(), mexp_start, units = "secs"))))
} else {
  if (length(snapshot_dates) >= MEXP_PRECOMPUTE_MIN_DATES) {
    cat(sprintf("\n  Skipping mexp precompute (%d dates >= threshold %d, but PSR_PRECOMPUTE_MEXP not set). Set env var to enable; needs ~540MB extra RAM.\n",
                length(snapshot_dates), MEXP_PRECOMPUTE_MIN_DATES))
  } else {
    cat(sprintf("\n  Skipping mexp precompute (%d dates < threshold %d) — slow path is cheap at this size\n",
                length(snapshot_dates), MEXP_PRECOMPUTE_MIN_DATES))
  }
}

# 6. Compute PSR at Each Snapshot Date ----

cat("=== Computing PSR Snapshots ===\n\n")

# Stream each iteration's result to a per-date parquet file, then rbind at the
# end via arrow. Replaces an in-memory `psr_list` that retained every iteration
# until the end; combined with `rm()` of transients every iteration and a
# periodic `gc(full = TRUE)` every 10th iteration, this bounds *loop-retained
# growth* to ~1 iteration's worth (the fixed ~1.7GB baseline of `match_stats`
# + `precomputed_mexp` still persists across the loop by design). Fixes the
# persistent OOM documented in panna#63, which hit at ~date 1/105 when the
# recompute set grew well past the originally-assumed handful of dates.
# Streaming chunks. Three prior fix attempts failed:
#   v1: tempfile() under /tmp — disappeared mid-loop.
#   v2: dotfile dir under cache_dir — ALSO disappeared.
#   v3: non-dotfile dir under cache_dir, with diagnostic guards — confirmed
#       cwd is correct AND cache_dir parent exists, but the chunks SUBDIR
#       still gets wiped between dir.create and iter 1 of the loop.
#       Mechanism: still unconfirmed, but specifically targets subdirs.
# This version: don't create a subdirectory at all. Stream chunks as
# flat-named files directly under cache_dir — same level as
# psr_existing_chunk.parquet, which has proven to survive across the loop.
# Cleanup uses a name pattern instead of recursive unlink.
# Chunks named without leading dot. v4/v5 used ".psr_chunk_NNNNNN.parquet"
# but list.files() defaults to all.files=FALSE which silently skips hidden
# files — chunks were written successfully but the merge step's list.files
# returned 0 entries. The "vanishing files" we'd been chasing for 3 iterations
# was actually just our own filter omitting them. Drop the leading dot.
psr_chunk_prefix <- file.path(cache_dir, "psr_chunk_")
.cleanup_psr_chunks <- function() {
  files <- list.files(cache_dir,
                       pattern = "^psr_chunk_\\d+\\.parquet$",
                       full.names = TRUE)
  if (length(files) > 0) unlink(files, force = TRUE)
}
.cleanup_psr_chunks()  # remove residue from a prior crashed run, if any
on.exit(.cleanup_psr_chunks(), add = TRUE)
message(sprintf("  Streaming per-iteration chunks as flat files: %s*.parquet",
                psr_chunk_prefix))

n_success <- 0L
.role8_other_rate <- numeric(0)   # per-date share falling through to "OTHER"
start_time <- Sys.time()

for (i in seq_along(snapshot_dates)) {
  d <- snapshot_dates[i]

  if (i %% 50 == 0 || i == 1L) {
    elapsed <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))
    rate    <- if (i > 1) elapsed / (i - 1) else 0
    eta_min <- round(rate * (length(snapshot_dates) - i) / 60, 1)
    cat(sprintf("  [%d/%d] %s  (%.0fs elapsed, ~%.1f min remaining)\n",
                i, length(snapshot_dates), d, elapsed, eta_min))
  }

  # Early-out if no history exists for this date. We used to pre-slice
  # match_stats with seq_len(cutoff) as a "fast prefix filter", but that copy
  # runs alongside `estimate_player_skills()`'s own internal
  # `dt[md < target_date]` filter — two near-full-size data.table copies live
  # simultaneously at ~1.7GB each. The internal filter alone is fast enough;
  # skipping the pre-slice drops peak memory by ~1.7GB.
  cutoff <- findInterval(as.numeric(d) - 1L, as.numeric(match_date_vec))
  if (cutoff < 1L) next

  skills <- tryCatch(
    estimate_player_skills(
      match_stats  = match_stats,
      decay_params = decay_params_fast,
      target_date  = d,
      min_weighted_90s = 3,
      # NULL = auto-detect (normal runs). Sidecar: the same set plus the card rate.
      stat_cols = if (skills_sidecar_on) .est_stat_cols else NULL
    ),
    error = function(e) {
      cat(sprintf("  WARN: skills failed for %s: %s\n", d, e$message))
      NULL
    }
  )
  if (is.null(skills) || nrow(skills) == 0) { rm(skills); next }
  if (skills_sidecar_on) {
    .scc <- intersect(c("player_id", "player_name", "primary_position", "weighted_90s",
                        "n_matches", "total_minutes", skills_sidecar_stats), names(skills))
    .sk <- data.table::as.data.table(skills)[, .scc, with = FALSE]
    # Rows = players with a 10+ minute match in the 8 weeks before this snapshot
    # or in the 7 days it serves, [d-56, d+7). Every value is still as of d; the
    # dates only pick which rows exist (keeping all ~50k players, most long gone,
    # made a 230-date file ~1.2 GB). The 8 weeks back matter: match_stats has
    # only 10+ minute rows, so a next-week-only filter dropped regular subs who
    # came on late that week (2,501 of 2,577 missing EPL rows 2023-26, run
    # 46338503526). The newest week, whose matches are not played yet, keeps
    # everyone for live use.
    .md <- as.numeric(match_date_vec)
    if (as.numeric(d) + 7 <= max(.md, na.rm = TRUE)) {
      .lo <- findInterval(as.numeric(d) - 56 - 1e-9, .md) + 1L
      .hi <- findInterval(as.numeric(d) + 6, .md)
      .pl <- if (.hi >= .lo) unique(match_stats$player_id[.lo:.hi]) else character(0)
      .sk <- .sk[player_id %in% .pl]
    }
    sidecar_list[[length(sidecar_list) + 1L]] <- data.table::data.table(snapshot_date = d, .sk)
    rm(.sk, .md)
  }

  # Join the stable, full-history GK classification computed once above --
  # NOT .detect_gk_rows(skills), which would recompute the majority vote on
  # just this date's estimated-skills population (scope-unstable, see the
  # .is_gk_lookup comment above). Unmatched players (shouldn't happen --
  # skills is derived from the same match_stats -- but degrade safely)
  # default to outfield, matching .psv_pin_gk()'s NA convention elsewhere.
  skills_is_gk <- .is_gk_lookup$is_gk[match(skills$player_id, .is_gk_lookup$player_id)]
  skills_is_gk[is.na(skills_is_gk)] <- FALSE

  # As-at bucket: only matches STRICTLY BEFORE this snapshot contribute, so the
  # normalization carries no look-ahead and tracks a position conversion.
  .r8_d <- .role8_asof(.role8_src, as_of = d)
  skills_role8 <- .r8_d$role8[match(skills$player_id, .r8_d$player_id)]
  skills_role8[is.na(skills_role8)] <- "OTHER"
  .role8_other_rate <- c(.role8_other_rate, mean(skills_role8 == "OTHER"))

  psr <- tryCatch(
    compute_player_psr(skills, center = TRUE, target = psr_target,
                       position_means = .psr_position_means,
                       is_gk = skills_is_gk,
                       role_override = skills_role8),
    error = function(e) {
      cat(sprintf("  WARN: PSR failed for %s: %s\n", d, e$message))
      NULL
    }
  )
  if (is.null(psr) || nrow(psr) == 0) { rm(skills, psr); next }

  # Cross-league calibration: end-add the decay-weighted blend of league offsets
  # (full strength, split osr/dsr to preserve osr+dsr=psr) so weak-league players
  # aren't ranked globally and mid-season movers blend across leagues.
  if (psr_apply_offsets) {
    psr <- data.table::as.data.table(psr)
    bl <- .blend_offset_asof(d)
    if (!is.null(bl)) {
      psr <- merge(psr, bl, by = "player_id", all.x = TRUE)
      psr[is.na(.boff), .boff := 0]
      psr[, psr := psr + .boff]
      if (all(c("osr", "dsr") %in% names(psr))) {
        psr[, osr := osr + .boff / 2]
        psr[, dsr := dsr + .boff / 2]
      }
      # Keep the snapshot centered at 0 before multiplicative position
      # calibration (panna#449): preserves every league-to-league difference
      # while stopping the Big-5-anchored offset mean (~-0.037) from turning
      # position factors into unintended level shifts.
      if (identical(.psr_position_means, "self")) {
        psr <- .center_psr_offset(psr, offset_col = ".boff", weight_col = "weighted_90s")
      }
      psr[, .boff := NULL]
    }
  }

  # Position calibration (panna#202/#214) -- AFTER the league offsets, same
  # ordering rule as the seasonal path in 06: the published rating is
  # `psr * factor + offset`, so scaling before the additive offset would leave
  # the offset uncalibrated. Without this the weekly snapshots and the seasonal
  # table would disagree about the same player by up to the GK factor (~2x).
  # The SEASON axis is deliberately skipped here: these rows are keyed on
  # snapshot_date, not season_end_year, and a snapshot's own season is the
  # current one, whose factor cannot be estimated until the following season's
  # matches exist. apply_psr_calibration() no-ops that axis when the column is
  # absent.
  psr <- data.table::as.data.table(psr)
  if (!psr_raw_mode) psr <- apply_psr_calibration(psr)

  psr[, snapshot_date := d]
  psr_slim <- psr[, .(snapshot_date, player_id, player_name,
                       primary_position, psr, osr, dsr, weighted_90s)]
  arrow::write_parquet(
    as.data.frame(psr_slim),
    paste0(psr_chunk_prefix, sprintf("%06d.parquet", i))
  )

  rm(skills, psr, psr_slim)
  # GC every iteration. The previous "every 10" cadence let ~10 iters of
  # transient allocations accumulate as unreachable-but-uncollected heap
  # — over 80+ iters this cumulatively pushed past 7GB on standard
  # GHA runners (v4 cancelled at iter 84/106). Per-iter cost is ~200ms
  # on a 2GB heap; ~20s total across 100 dates is a fair trade for
  # bounded memory.
  gc(verbose = FALSE, full = TRUE)
  n_success <- n_success + 1L
}

total_secs <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))
if (length(.role8_other_rate)) {
  # Report the rate explicitly: "OTHER" is a REAL role in the means artifact, so
  # a collapse to it reads as a matched role and the in-function guard in
  # .position_normalize_skills() cannot see it. This is the outer net.
  cat(sprintf("\nrole8 fallback to OTHER: mean %.1f%% of rows per date (max %.1f%%)\n",
              100 * mean(.role8_other_rate), 100 * max(.role8_other_rate)))
  if (mean(.role8_other_rate) > 0.5) {
    stop("role8 resolution collapsed: >50% of rows fell through to OTHER, so ",
         "they were normalized against a pooled substitute mean rather than ",
         "their own position. Check that position_side survived to .role8_src.",
         call. = FALSE)
  }
}
cat(sprintf("\nCompleted: %d / %d dates (%.0fs, %.1f sec/date)\n",
            n_success, length(snapshot_dates),
            total_secs, total_secs / max(n_success, 1)))

# Guard: always abort if ALL new dates failed. Having reusable existing rows
# is NOT a reason to continue — an incremental run that computes nothing new
# but re-publishes stale reused rows would silently stagnate the release.
if (n_success == 0) {
  stop("All snapshot dates failed - refusing to publish. ",
       "Reused rows alone would stagnate the release.", call. = FALSE)
}
# Warn on ANY failure (not just >50%). On incremental runs with 1-3 new
# dates, a single failure is a 33-100% failure rate and the old threshold
# logic would miss it entirely.
n_failed <- length(snapshot_dates) - n_success
if (n_failed > 0) {
  warning(sprintf("%d / %d snapshot dates failed. Investigate before next run.",
                  n_failed, length(snapshot_dates)), call. = FALSE)
}

# 7. Combine and Export ----

cat("\n=== Exporting ===\n")

# Read back all streamed per-date chunks. v4 used lapply() then rbindlist
# which holds 2x the total chunk bytes briefly (the list and the bound
# result both alive). With 106 chunks × ~5-10 MB plus existing residual
# memory from the loop, that pushed us over the 7GB ceiling — manifested
# as "operation cancelled" 15 sec after the loop's last iteration.
#
# Use arrow::open_dataset() instead, which lazy-reads the chunk files
# and materializes them in a single pass without holding all individual
# data.frames in memory simultaneously.
chunk_files <- list.files(cache_dir,
                          pattern = "^psr_chunk_\\d+\\.parquet$",
                          full.names = TRUE)
if (length(chunk_files) == 0) {
  stop("No PSR snapshot chunks were written - refusing to publish.",
       call. = FALSE)
}

# Force a full GC at the loop boundary so the merge starts clean.
gc(verbose = FALSE, full = TRUE)

new_psr <- data.table::as.data.table(
  arrow::open_dataset(chunk_files, format = "parquet") |>
    dplyr::collect()
)
# Raw rows carry |RAW so an uncalibrated file can never pass for a calibrated one.
new_psr[, model_fingerprint := if (psr_raw_mode) paste0(psr_model_fingerprint, "|RAW") else psr_model_fingerprint]
message(sprintf("  Newly computed: %s rows across %d dates",
                format(nrow(new_psr), big.mark = ","),
                data.table::uniqueN(new_psr$snapshot_date)))

# Merge with reused rows from existing parquet (if any). keep_existing has
# been held in memory throughout the loop — was previously streamed to a
# parquet file to save RAM, but that file kept vanishing on GHA (mechanism
# unclear — see comments at the streaming-removed block above).
if (!is.null(keep_existing) && nrow(keep_existing) > 0) {
  # Drift check uses captured schema from start of script.
  added_cols   <- setdiff(names(new_psr), existing_schema_cols)
  dropped_cols <- setdiff(existing_schema_cols, names(new_psr))
  if (length(added_cols) > 0 || length(dropped_cols) > 0) {
    warning(sprintf(
      "Column drift between new and existing parquet (added: [%s], removed: [%s]). ",
      paste(added_cols,   collapse = ", "),
      paste(dropped_cols, collapse = ", ")),
      "Publishing new_psr only - rerun with PSR_FORCE_FULL_REBUILD=1 to ",
      "rebuild full history under the new schema.",
      call. = FALSE)
    weekly_psr <- new_psr
  } else {
    common_cols <- names(new_psr)
    weekly_psr <- data.table::rbindlist(
      list(keep_existing[, ..common_cols], new_psr[, ..common_cols]),
      use.names = TRUE, fill = TRUE
    )
    message(sprintf("  Reused rows:    %s rows from existing parquet",
                    format(nrow(keep_existing), big.mark = ",")))
    rm(keep_existing)
    gc(verbose = FALSE, full = TRUE)
  }
} else {
  weekly_psr <- new_psr
}

# Deduplicate on snapshot_date + player_id, keeping the newly computed rows.
# Since new rows are appended after keep_existing, fromLast=TRUE keeps the new
# version on any collision. The incremental filter already prevents overlap,
# so this is a safety net.
weekly_psr <- unique(weekly_psr, by = c("snapshot_date", "player_id"), fromLast = TRUE)
data.table::setorder(weekly_psr, snapshot_date, player_id)

# Hard assertions before we overwrite the release asset. A 0-row publish or
# a coverage regression is never acceptable — better to fail loudly than to
# silently break downstream consumers.
if (nrow(weekly_psr) == 0) {
  stop("Refusing to publish a 0-row opta_psr_weekly.parquet. ",
       "Both new computation and reused rows came back empty.",
       call. = FALSE)
}
if (incremental_active && existing_n_dates > 0L) {
  n_new_dates <- data.table::uniqueN(weekly_psr$snapshot_date)
  if (n_new_dates < existing_n_dates) {
    warning(sprintf(
      "Published snapshot date count decreased (%d -> %d). ",
      existing_n_dates, n_new_dates),
      "This should not happen on a normal incremental run - investigate ",
      "before trusting the release.", call. = FALSE)
  }
}

cat(sprintf("  Total rows:    %s\n", format(nrow(weekly_psr), big.mark = ",")))
cat(sprintf("  Unique players: %s\n", format(data.table::uniqueN(weekly_psr$player_id), big.mark = ",")))
cat(sprintf("  Unique dates:   %d\n", data.table::uniqueN(weekly_psr$snapshot_date)))

# A smoke run keeps only the newest psr_smoke_n dates, so it gets its own file:
# writing it to opta_psr_weekly.parquet replaced the local full history with
# 2 dates on 2026-11-07 (panna#441).
.psr_smoke <- exists("psr_smoke_n") && psr_smoke_n > 0
out_path <- file.path(opta_dir, if (.psr_smoke) "opta_psr_weekly_SMOKE.parquet"
                                else if (psr_raw_mode) "opta_psr_weekly_RAW_uncalibrated.parquet"
                                else if (skills_sidecar_on) "opta_psr_weekly_SIDECAR_RUN.parquet"
                                else "opta_psr_weekly.parquet")
arrow::write_parquet(as.data.frame(weekly_psr), out_path)
mb <- round(file.info(out_path)$size / 1024^2, 1)
cat(sprintf("  Written: %s (%s MB)\n", out_path, mb))

if (skills_sidecar_on) {
  sc <- data.table::rbindlist(sidecar_list, use.names = TRUE, fill = TRUE)
  rm(sidecar_list)
  if (!nrow(sc)) stop("skills sidecar: no rows (every snapshot failed?)")
  miss <- setdiff(skills_sidecar_stats, names(sc))
  if (length(miss)) stop("skills sidecar: requested skill column(s) never estimated: ", paste(miss, collapse = ", "))
  cov <- vapply(skills_sidecar_stats, function(cc) mean(!is.na(sc[[cc]])), numeric(1))
  if (any(cov == 0)) stop("skills sidecar: column(s) entirely NA: ", paste(names(cov)[cov == 0], collapse = ", "))
  .log_rss("08b: sidecar rows bound")
  tbl <- arrow::arrow_table(sc)
  f32 <- intersect(c(skills_sidecar_stats, "weighted_90s", "total_minutes"), names(sc))
  tbl <- tbl$cast(arrow::schema(lapply(names(sc), function(n)
    if (n %in% f32) arrow::field(n, arrow::float32()) else tbl$schema[[n]])))
  dir.create(dirname(skills_sidecar_path), recursive = TRUE, showWarnings = FALSE)
  arrow::write_parquet(tbl, skills_sidecar_path)
  cat(sprintf("  Skills sidecar: %s rows, %d dates, %s players, %d skill columns (lowest non-NA share %.1f%%) -> %s (%.1f MB)\n",
              format(nrow(sc), big.mark = ","), data.table::uniqueN(sc$snapshot_date),
              format(data.table::uniqueN(sc$player_id), big.mark = ","), length(skills_sidecar_stats),
              100 * min(cov), skills_sidecar_path, file.info(skills_sidecar_path)$size / 1024^2))
  rm(sc, tbl)
  invisible(gc(verbose = FALSE))
  .log_rss("08b: sidecar written")
}

if (exists("psr_smoke_n") && psr_smoke_n > 0) {
  wp <- data.table::as.data.table(weekly_psr)
  dl <- max(wp$snapshot_date)
  wl <- wp[snapshot_date == dl]
  tt <- wl[psr_leaderboard_eligible(wl)][order(-psr)]
  cat(sprintf("\n=== SMOKE: TOP 20 PSR @ %s  (min %s nineties, %d qualifying) ===\n",
              as.character(dl), MIN_90S_PSR_LEADERBOARD, nrow(tt)))
  print(utils::head(tt[, .(player_name, primary_position,
                           psr = round(psr, 3), osr = round(osr, 3),
                           dsr = round(dsr, 3), n90 = round(weighted_90s, 1))], 20))
}

# 8. Upload to GitHub Release ----

cat("\n=== Uploading to GitHub Release ===\n")

repo <- "peteowen1/pannadata"
tag  <- "opta-latest"

# Upload toggle — set upload_psr <- FALSE before sourcing to generate the parquet
# locally for validation WITHOUT publishing to the live release (mirrors 10b's
# upload_game_logs). Default TRUE preserves the scheduled-workflow behaviour.
if (!exists("upload_psr")) upload_psr <- TRUE
# R026: CI sets PANNA_PUBLISH_DISABLED on any ref other than main/dev.
if (tolower(Sys.getenv("PANNA_PUBLISH_DISABLED", "")) %in% c("true", "1")) {
  cat("PANNA_PUBLISH_DISABLED is set -- forcing upload_psr = FALSE\n")
  upload_psr <- FALSE
}

if (psr_raw_mode) upload_psr <- FALSE   # never publish an uncalibrated file
if (skills_sidecar_on) upload_psr <- FALSE   # its PSR grid is not the published grid
if (!isTRUE(upload_psr)) {
  cat(sprintf("\n  upload_psr = FALSE — wrote %s locally, NOT publishing.\n", out_path))
} else {
  # vb_publish() (R/versebus.R) replaces the old direct piggyback::pb_upload():
  # hashes first, uploads with bounded retries, verifies the live asset list,
  # then writes bus_manifest.json last -- same manifest-gated publish path as
  # 13_publish_release_data.R / 09_export_ratings.R, unified onto opta-latest
  # (Pete's decision 2026-07-14).
  manifest <- vb_publish(out_path, repo = repo, tag = tag,
                         rows = c(opta_psr_weekly.parquet = nrow(weekly_psr)))
  cat(sprintf("  Uploaded opta_psr_weekly.parquet to %s (%s), generation %s\n",
              repo, tag, manifest$generation))
}

cat("\n=== COMPLETE ===\n")
cat(sprintf("  %s %s (%s MB, %d dates)\n", basename(out_path),
            if (isTRUE(upload_psr)) "uploaded" else "written locally, not uploaded",
            mb, data.table::uniqueN(weekly_psr$snapshot_date)))
