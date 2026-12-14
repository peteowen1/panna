# 01_compute_match_stats.R
# Load all Opta data and compute match-level stats with per-90 rates
#
# This is the first step of the estimated skills pipeline. It loads raw
# Opta player_stats for all leagues/seasons and computes per-90 rates
# and derived features at the match level (one row per player-match).

# 1. Setup ----

library(dplyr)
devtools::load_all()

# 2. Configuration ----

cache_dir <- file.path("data-raw", "cache-skills")
if (!dir.exists(cache_dir)) dir.create(cache_dir, recursive = TRUE)

# The final save uses save_cache_with_meta() (growth tripwire); when this step
# is sourced standalone (outside run_skills_pipeline.R) pipeline_utils.R isn't
# loaded yet — source it here or the save dies AFTER the expensive multi-league
# compute, losing the whole result.
if (!exists("save_cache_with_meta", mode = "function")) {
  source(file.path("data-raw", "pipeline_utils.R"))
}

# Canonical rating/display set, shared with step 03 / RAPM / 10b (constants.R),
# plus the bridge competitions -- see the note in run_skills_pipeline.R. The
# standalone fallback must match the driver, or a step run on its own silently
# rebuilds the cache without the cross-league links.
leagues <- if (exists("leagues")) leagues else
             c(PANNA_RATING_LEAGUES, PANNA_BRIDGE_LEAGUES)

seasons <- if (exists("seasons")) seasons else NULL
min_season <- if (exists("min_season")) min_season else "2013-2014"
min_match_minutes <- if (exists("min_match_minutes")) min_match_minutes else 10
apply_context_adjustments <- if (exists("apply_context_adjustments")) apply_context_adjustments else FALSE

cache_path <- file.path(cache_dir, "01_match_stats.rds")
# Process memory as the OS sees it (Linux /proc; NA elsewhere). R's gc() misses
# arrow's parquet buffers and memory not returned to the OS, so the runner can be
# killed while the R heap reads well under 16 GB (panna#475). VmHWM = peak so far.
.os_mem <- function(tag) {
  f <- "/proc/self/status"
  if (!file.exists(f)) return(invisible())
  x <- readLines(f); g <- function(k) as.numeric(gsub("[^0-9]", "", grep(paste0("^", k, ":"), x, value = TRUE))) / 1024^2
  message(sprintf("  [os mem] %s: RSS %.1f GB, peak (VmHWM) %.1f GB", tag, g("VmRSS"), g("VmHWM")))
}
config_path <- file.path(cache_dir, "01_config.rds")

# 3. Check Cache ----

current_config <- list(leagues = leagues, seasons = seasons,
                       min_season = min_season,
                       min_match_minutes = min_match_minutes)

# NOTE (review R060/R068/R076): there is deliberately NO cache-hit early exit here.
# A top-level return() inside a source()d script does not stop the script, so the
# old branch only logged and then rebuilt anyway. Making it work would serve a stale
# 01_match_stats.rds: current_config is only (leagues, seasons, min_season, min_match_minutes), with no
# data vintage, so new matches would never reach the cache. The weekly PSR snapshot
# relies on this step rebuilding (review R001). Add a data fingerprint before ever
# reinstating a skip.

# 4. Load and Process by League-Season ----

# Try to load from RAPM pipeline cache first (much faster — avoids re-reading
# all parquet files). Falls back to per-league loading if cache is unavailable.
rapm_cache_path <- file.path("data-raw", "cache-opta", "02_processed_data.rds")
use_rapm_cache <- file.exists(rapm_cache_path)

all_stats <- list()   # one .spill_piece() record per league-season; the tables are on disk
spill_dir <- file.path(tempdir(), "step01_pieces")
n_attempted <- 0L
n_failed <- 0L

if (use_rapm_cache) {
  message("\n=== Loading from RAPM pipeline cache ===\n")
  message(sprintf("  Reading: %s", rapm_cache_path))

  rapm_processed <- load_cache_with_meta(rapm_cache_path, max_age_hours = 336,
                                         expected_pipeline = "opta-rapm")
  opta_stats_cached <- rapm_processed$opta_stats

  # Validate cache has expected columns before using
  required_cache_cols <- c("match_id", "player_name", "minsPlayed")
  missing_cols <- setdiff(required_cache_cols, names(opta_stats_cached))
  if (length(missing_cols) > 0) {
    message(sprintf("  RAPM cache missing columns: %s -- falling back to per-league loading",
                    paste(missing_cols, collapse = ", ")))
    use_rapm_cache <- FALSE
    rm(rapm_processed, opta_stats_cached); gc(verbose = FALSE)
  }

  if (use_rapm_cache && !is.null(opta_stats_cached) && nrow(opta_stats_cached) > 0) {
    message(sprintf("  Cached Opta stats: %d rows", nrow(opta_stats_cached)))

    # Apply league/season filters if needed
    if (!is.null(leagues) && "league" %in% names(opta_stats_cached)) {
      opta_stats_cached <- opta_stats_cached[opta_stats_cached$league %in% leagues, ]
    }
    if (!is.null(min_season) && "season" %in% names(opta_stats_cached)) {
      opta_stats_cached <- opta_stats_cached[opta_stats_cached$season >= min_season, ]
    }
    if (!is.null(seasons) && "season" %in% names(opta_stats_cached)) {
      opta_stats_cached <- opta_stats_cached[opta_stats_cached$season %in% seasons, ]
    }

    message(sprintf("  After filtering: %d rows", nrow(opta_stats_cached)))

    if (nrow(opta_stats_cached) == 0) {
      message("  RAPM cache empty after filtering — falling back to per-league loading")
      use_rapm_cache <- FALSE
    } else {
      # Process in one batch
      match_level <- compute_match_level_opta_stats(opta_stats_cached, min_minutes = min_match_minutes)
      if (!is.null(match_level) && nrow(match_level) > 0) {
        all_stats[["rapm_cache"]] <- .spill_piece(match_level, spill_dir)
        message(sprintf("  Computed match-level stats: %d player-matches", nrow(match_level)))
        rm(match_level)
      }
    }

    rm(rapm_processed, opta_stats_cached); gc(verbose = FALSE)
  } else {
    message("  RAPM cache has no opta_stats — falling back to per-league loading")
    use_rapm_cache <- FALSE
    rm(rapm_processed); gc(verbose = FALSE)
  }
}

if (!use_rapm_cache) {
  message("\n=== Loading Opta Data and Computing Match-Level Stats ===\n")

  # Consolidated-parquet fast-path: reuse ONE DuckDB connection per run and read
  # one league at a time (36 queries instead of 718 separate DuckDB connections),
  # projecting only the 3 lineup columns needed for minsPlayed gap-filling.
  # Keeps peak RAM flat (one league at a time, spilled per league-season) and
  # falls back to load_opta_stats()/load_opta_lineups() for any season absent
  # from the consolidated files (e.g. local per-season parquets).
  .base_opta_dir <- tryCatch(opta_data_dir(), error = function(e) NULL)
  .pq_ps <- if (!is.null(.base_opta_dir)) file.path(.base_opta_dir, "opta_player_stats.parquet") else ""
  .pq_lu <- if (!is.null(.base_opta_dir)) file.path(.base_opta_dir, "opta_lineups.parquet") else ""
  .use_cons_step01 <- !is.null(.base_opta_dir) && file.exists(.pq_ps) &&
    identical(load_opta_stats, panna::load_opta_stats) &&
    identical(load_opta_lineups, panna::load_opta_lineups)
  .cons_conn <- if (.use_cons_step01) DBI::dbConnect(duckdb::duckdb()) else NULL
  if (!is.null(.cons_conn)) {
    on.exit(tryCatch(DBI::dbDisconnect(.cons_conn, shutdown = TRUE), error = function(e) NULL),
            add = TRUE)
    .pq_ps_norm <- normalizePath(.pq_ps, winslash = "/", mustWork = TRUE)
    .pq_lu_norm <- if (file.exists(.pq_lu)) normalizePath(.pq_lu, winslash = "/", mustWork = TRUE) else NULL
  }

  for (league in leagues) {
    available_seasons <- tryCatch(list_opta_seasons(league), error = function(e) character(0))

    if (length(available_seasons) == 0) {
      message(sprintf("  No seasons found for %s, skipping", league))
      next
    }

    if (!is.null(seasons)) available_seasons <- intersect(available_seasons, seasons)
    if (!is.null(min_season)) available_seasons <- available_seasons[available_seasons >= min_season]

    message(sprintf("\n--- %s: %d seasons ---", league, length(available_seasons)))

    # Fetch all requested seasons for this league in one query against consolidated parquet
    lg_stats_by_s <- NULL
    lg_lu_by_s <- NULL
    if (!is.null(.cons_conn) && length(available_seasons) > 0L) {
      opta_lg <- to_opta_league(league)
      s_in_sql <- paste(sprintf("'%s'", gsub("'", "''", available_seasons, fixed = TRUE)), collapse = ", ")
      lg_where <- sprintf("competition = '%s' AND season IN (%s)",
                          gsub("'", "''", opta_lg, fixed = TRUE), s_in_sql)
      lg_df <- tryCatch(
        DBI::dbGetQuery(.cons_conn, sprintf("SELECT * FROM '%s' WHERE %s", .pq_ps_norm, lg_where)),
        error = function(e) NULL
      )
      if (!is.null(lg_df) && nrow(lg_df) > 0L) {
        lg_stats_by_s <- split(lg_df, lg_df$season)
        # Only query lineups (3 columns!) if any season in this league lacks minsPlayed
        needs_lu_s <- names(lg_stats_by_s)[vapply(lg_stats_by_s, function(d) {
          !"minsPlayed" %in% names(d) || anyNA(d$minsPlayed)
        }, logical(1))]
        if (length(needs_lu_s) > 0L && !is.null(.pq_lu_norm)) {
          lu_s_in <- paste(sprintf("'%s'", gsub("'", "''", needs_lu_s, fixed = TRUE)), collapse = ", ")
          lu_df <- tryCatch(
            DBI::dbGetQuery(.cons_conn, sprintf(
              paste0("SELECT season, match_id, player_id, minutes_played FROM '%s' ",
                     "WHERE competition = '%s' AND season IN (%s) ",
                     "AND minutes_played IS NOT NULL AND player_id IS NOT NULL AND match_id IS NOT NULL"),
              .pq_lu_norm, gsub("'", "''", opta_lg, fixed = TRUE), lu_s_in
            )),
            error = function(e) NULL
          )
          if (!is.null(lu_df) && nrow(lu_df) > 0L) {
            lg_lu_by_s <- split(lu_df, lu_df$season)
          }
        }
      }
      rm(lg_df)
    }

    for (season in available_seasons) {
      label <- paste(league, season)

      n_attempted <- n_attempted + 1L
      piece <- NULL
      if (n_attempted %% 20L == 0L) .os_mem(sprintf("after %d league-seasons", n_attempted))

      tryCatch({
        stats <- if (!is.null(lg_stats_by_s) && !is.null(lg_stats_by_s[[season]])) {
          lg_stats_by_s[[season]]
        } else {
          load_opta_stats(league, season = season, source = "local")
        }

        if (is.null(stats) || nrow(stats) == 0) {
          message(sprintf("  Skipping %s: no data", label))
          next
        }

        stats$league <- league
        stats$season <- season

        # Older Opta player_stats mostly lack minsPlayed (EPL 2014-15: 83.9% of rows,
        # minutes on only 80 of 380 matches), and compute_match_level_opta_stats() drops
        # rows without minutes. The lineups carry minutes_played on every row, so fill
        # the gaps from there (panna#469). Rows that have minsPlayed keep it.
        if (!"minsPlayed" %in% names(stats)) stats$minsPlayed <- NA_real_
        if (anyNA(stats$minsPlayed)) {
          lu_err <- NULL
          lu <- if (!is.null(lg_lu_by_s) && !is.null(lg_lu_by_s[[season]])) {
            lg_lu_by_s[[season]]
          } else {
            tryCatch(
              load_opta_lineups(league, season = season,
                                columns = c("match_id", "player_id", "minutes_played"),
                                source = "local"),
              error = function(e) { lu_err <<- conditionMessage(e); NULL }
            )
          }
          if (!is.null(lu) && nrow(lu) > 0 && "minutes_played" %in% names(lu)) {
            lu <- unique(data.table::as.data.table(lu)[!is.na(minutes_played) & !is.na(player_id) & !is.na(match_id),
                           .(match_id, player_id, lu_minutes = as.numeric(minutes_played))],
                         by = c("match_id", "player_id"))
            stats <- data.table::as.data.table(stats)
            n_na <- sum(is.na(stats$minsPlayed))
            stats[lu, on = c("match_id", "player_id"),
                  minsPlayed := data.table::fifelse(is.na(minsPlayed), i.lu_minutes, as.numeric(minsPlayed))]
            n_filled <- n_na - sum(is.na(stats$minsPlayed))
            if (n_filled > 0) message(sprintf("  %s: filled minsPlayed for %d of %d rows from lineups",
                                              label, n_filled, n_na))
          } else {
            message(sprintf("  %s: %d rows lack minsPlayed and no lineup minutes to fill them%s",
                            label, sum(is.na(stats$minsPlayed)),
                            if (is.null(lu_err)) "" else paste0(" (lineups failed to load: ", lu_err, ")")))
          }
        }

        # Compute match-level features
        match_level <- compute_match_level_opta_stats(stats, min_minutes = min_match_minutes)

        if (!is.null(match_level) && nrow(match_level) > 0) piece <- match_level

      }, error = function(e) {
        n_failed <<- n_failed + 1L
        message(sprintf("  ERROR in %s: %s", label, e$message))
      })
      # Spill OUTSIDE the tryCatch: a failed write (disk full) must stop the step,
      # not be counted as one more league-season with bad data and quietly dropped.
      if (!is.null(piece)) {
        all_stats[[label]] <- .spill_piece(piece, spill_dir)
        message(sprintf("  %s: %d player-matches", label, nrow(piece)))
      }
      piece <- NULL
    }
    rm(lg_stats_by_s, lg_lu_by_s)
  }
  if (!is.null(.cons_conn)) {
    tryCatch(DBI::dbDisconnect(.cons_conn, shutdown = TRUE), error = function(e) NULL)
    .cons_conn <- NULL
  }
}

# 5. Combine ----

message("\n=== Combining All Match Stats ===\n")

if (length(all_stats) == 0) {
  stop("No match stats were loaded. All league-seasons failed. Check error messages above.")
}

if (n_failed > 0 && n_attempted > 0) {
  pct_failed <- round(100 * n_failed / n_attempted, 1)
  message(sprintf("  %d/%d league-seasons failed (%.1f%%)", n_failed, n_attempted, pct_failed))
  if (pct_failed > 50) {
    stop(sprintf(
      "%d/%d (%.1f%%) league-seasons failed. This suggests a systematic issue. Aborting.",
      n_failed, n_attempted, pct_failed
    ))
  }
}

# Not rbindlist() over tables held in memory: that held every league-season AND
# the result. At 2.49M rows x 421 columns (8.4 GB a copy) it peaked at ~16.9 GB and
# killed 16 GB GitHub runners here (panna#475: 13 lost in the panna#465 rebuilds);
# a column-wise freeing bind still left RSS at 13.6-13.8 GB (run 43659137586).
# Each league-season is now spilled to disk as it is built (.spill_piece above),
# and .bind_spilled() pre-allocates the result and fills it one piece at a time:
# same table as rbindlist(use.names = TRUE, fill = TRUE), peak = result + one piece.
.mem_gb <- function() sum(gc(verbose = FALSE)[, 2]) / 1024
message(sprintf("  R heap before combining: %.1f GB", .mem_gb()))
.os_mem("before combining")
.spill_gb <- sum(file.size(vapply(all_stats, `[[`, "", "path"))) / 1024^3
message(sprintf("  Spilled %d league-season file(s), %.2f GB on disk (%s)", length(all_stats), .spill_gb, spill_dir))
match_stats <- .bind_spilled(all_stats)
rm(all_stats); invisible(gc(verbose = FALSE))
message(sprintf("  R heap after combining: %.1f GB (gc max used this session: %.1f GB)",
                .mem_gb(), sum(gc(verbose = FALSE)[, 6]) / 1024))

if (nrow(match_stats) < 100) {
  stop(sprintf("Only %d match stats loaded (expected 300k+). Too few to proceed.", nrow(match_stats)))
} else if (nrow(match_stats) < 1000) {
  warning(sprintf("Only %d match stats loaded (expected 300k+). Data may be incomplete.",
                  nrow(match_stats)), call. = FALSE)
}

message(sprintf("Total player-match rows: %d", nrow(match_stats)))
message(sprintf("Unique players: %d", data.table::uniqueN(match_stats$player_id)))
message(sprintf("Unique matches: %d", data.table::uniqueN(match_stats$match_id)))
message(sprintf("Features: %d columns", ncol(match_stats)))

# Date range
if ("match_date" %in% names(match_stats)) {
  dates <- as.Date(match_stats$match_date)
  message(sprintf("Date range: %s to %s", min(dates, na.rm = TRUE), max(dates, na.rm = TRUE)))
}

# League breakdown
league_counts <- match_stats[, .N, by = competition]
message("\nLeague breakdown:")
for (i in seq_len(nrow(league_counts))) {
  message(sprintf("  %s: %d rows", league_counts$competition[i], league_counts$N[i]))
}

# 6. Apply Context Adjustments (optional) ----

if (isTRUE(apply_context_adjustments)) {
  message("\n=== Applying Context Adjustments ===\n")

  # Try to load Elo ratings for opponent adjustment
  elo_ratings <- NULL
  prediction_cache <- file.path("data-raw", "cache-predictions-opta")
  rolling_path <- file.path(prediction_cache, "03_rolling_features.rds")
  if (file.exists(rolling_path)) {
    tryCatch({
      rolling <- readRDS(rolling_path)
      # Extract latest Elo per team from rolling features if available
      if ("home_elo" %in% names(rolling)) {
        home_elos <- stats::setNames(rolling$home_elo, rolling$home_team)
        away_elos <- stats::setNames(rolling$away_elo, rolling$away_team)
        elo_ratings <- c(home_elos, away_elos)
        elo_ratings <- tapply(elo_ratings, names(elo_ratings), mean)
        message(sprintf("  Loaded Elo ratings for %d teams", length(elo_ratings)))
      }
    }, error = function(e) {
      message(sprintf("  Could not load Elo ratings: %s", e$message))
    })
  }

  match_stats <- adjust_match_stats_for_context(
    match_stats,
    elo_ratings = elo_ratings,
    adjust_opponent = !is.null(elo_ratings),
    adjust_venue = TRUE,
    adjust_league = TRUE
  )
}

# 7. Save ----

# save_cache_with_meta's sidecar powers the growth tripwire: this exact file
# growing 1.2M -> 1.9M rows (panna#127 full-sync) OOMed two downstream
# pipelines days later (panna#128, #133) with no warning at generation time.
.os_mem("after combining, before save")
save_cache_with_meta(match_stats, cache_path, pipeline = "estimated-skills")
.os_mem("after save")
# The predictions run reads two smaller copies (R/estimated_skills.R): one full load
# of this table no longer fits next to the rest of that run on a 16 GB runner.
# Written AFTER the full table, so their mtimes mark them as current.
if (exists("write_predictions_sidecars") && isTRUE(write_predictions_sidecars)) {
  .write_predictions_match_stats_sidecars(match_stats, cache_path)
  .os_mem("after side files")
}
saveRDS(current_config, config_path)
message(sprintf("\nSaved to: %s", cache_path))
