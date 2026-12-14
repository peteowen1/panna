# 01_build_fixture_results.R
# Build historical results and future fixtures from Opta data
#
# Loads lineups and events to construct match results with goals and xG.
# Also loads fixture data for upcoming matches. Reuses cached RAPM pipeline
# data when available.
#
# Section index (panna#75 stale-status / dup reconciliation chain):
#   §5     played-load via RAPM cache + direct-load (events fallback)
#   §5b    fixture-source score override for played rows
#   §5c    reconcile match_status: past-date + scores + (Fixture | NA) → Played
#   §7     fixture-load via opta_fixtures (status IN Fixture/Postponed/Suspended/Awarded)
#          PLUS promote: past + scores + Fixture → Played (catches Opta lag)
#   §7b    drop stuck rows: past + non-Played + no scores
#          (panna#75 — these are matches Opta never resolved either way)
#   §8a    final combined-set status reconcile: past + scores + non-Played → Played
#          (safety net for direct-loaded rows with NA match_status)
#   §8b    dedup by match_id, prefer Played > Awarded/Postponed > Fixture
#          (panna#75 — §5 and §7 both load the same match if it's
#          stale-Fixture; this collapses the redundancy)
# Layers are non-overlapping and each catches a distinct survivor.

# 1. Setup ----

library(dplyr)
devtools::load_all()

# 2. Configuration ----

if (!exists("cache_dir")) cache_dir <- file.path("data-raw", "cache-predictions-opta")
if (!dir.exists(cache_dir)) dir.create(cache_dir, recursive = TRUE)

leagues <- if (exists("leagues")) leagues else c(
  "ENG", "ESP", "GER", "ITA", "FRA",
  "NED", "POR", "TUR", "ENG2", "SCO",
  "UCL", "UEL", "UECL",
  "WC", "EURO"
)
seasons <- if (exists("seasons")) seasons else NULL
min_season <- if (exists("min_season")) min_season else "2013-2014"

# Tournament leagues (neutral venue flag)
TOURNAMENT_LEAGUES <- c("WC", "EURO")

# extract_season_end_year() is defined in R/utils.R

output_path <- file.path(cache_dir, "01_fixture_results.rds")

# 3. Check Cache ----

# NOTE (review R060/R068/R076): there is deliberately NO cache-hit early exit here.
# A top-level return() inside a source()d script does not stop the script, so the
# old "Cache exists - loading" branch only logged and then rebuilt anyway. Making it
# work would serve a stale fixture/results table: the key is file existence only, so new results and fixture status changes would never be picked up.
# Always rebuild; clear_cache_files()/force_rebuild_from only governs downstream files.

# 4. Try Loading from RAPM Cache ----

rapm_cache <- file.path("data-raw", "cache-opta", "01_raw_data.rds")
use_rapm_cache <- file.exists(rapm_cache)

if (use_rapm_cache) {
  message("Loading results from RAPM pipeline cache...")
  raw_data <- readRDS(rapm_cache)
  results <- raw_data$results
  # Filter to requested leagues
  results <- results[results$league %in% leagues, ]
  message(sprintf("  %d matches from RAPM cache (covers %d / %d requested leagues)",
                  nrow(results),
                  length(unique(results$league)), length(leagues)))
  results$score_source <- "rapm_cache"  # will be overridden below where fixtures has scores
  cached_leagues <- unique(results$league)
} else {
  message("No RAPM cache found - loading from Opta data directly...")
  results <- NULL
  cached_leagues <- character(0)
}

# 5. Load Results from Opta for any leagues not in the cache ----
#
# Previously this block was only entered when the RAPM cache was absent
# entirely (`if (is.null(results))`). When the cache existed but didn't
# cover all requested leagues (e.g., 14 newly-added intl competitions
# whose RAPM hasn't been run), the missing leagues silently produced
# zero played matches — fixtures iterated them but historical results
# were stuck on the cache's pre-existing scope. Result: Norway's entire
# UEFA WC qualifying campaign was invisible to the Elo iteration despite
# the data being on disk.
#
# Fix: compute `missing_leagues` and direct-load just those. The cache
# fast-path still applies to leagues it already covers.

missing_leagues <- setdiff(leagues, cached_leagues)

# Bulk consolidated-parquet fast-path: when opta_lineups.parquet + opta_fixtures.parquet
# exist and the Opta loader functions have not been stubbed by a test harness, read all
# requested competitions in ONE DuckDB connection instead of 1,000+ per-(league, season)
# connections across sections 5, 5b, and 7. Any (league, season) absent from the
# consolidated files still falls back to load_opta_*() for full parity with local
# per-season parquets and accent-variant season labels.
.base_opta_dir <- tryCatch(opta_data_dir(), error = function(e) NULL)
.pq_lu <- if (!is.null(.base_opta_dir)) file.path(.base_opta_dir, "opta_lineups.parquet") else ""
.pq_ev <- if (!is.null(.base_opta_dir)) file.path(.base_opta_dir, "opta_events.parquet") else ""
.pq_fx <- if (!is.null(.base_opta_dir)) file.path(.base_opta_dir, "opta_fixtures.parquet") else ""
.use_bulk_consolidated <- !is.null(.base_opta_dir) &&
  file.exists(.pq_lu) && file.exists(.pq_fx) &&
  identical(load_opta_lineups, panna::load_opta_lineups) &&
  identical(load_opta_events, panna::load_opta_events) &&
  identical(load_opta_fixtures, panna::load_opta_fixtures) &&
  identical(list_opta_seasons, panna::list_opta_seasons)

.bulk_fx_all <- NULL
.bulk_fx_by_cs <- NULL
if (.use_bulk_consolidated && length(leagues) > 0L) {
  .all_opta_lgs <- unique(vapply(leagues, to_opta_league, character(1)))
  .in_sql <- paste(sprintf("'%s'", gsub("'", "''", .all_opta_lgs, fixed = TRUE)), collapse = ", ")
  .pq_fx_norm <- normalizePath(.pq_fx, winslash = "/", mustWork = TRUE)
  .bulk_fx_all <- tryCatch(
    panna:::.with_duckdb(function(conn) {
      DBI::dbGetQuery(conn, sprintf(
        "SELECT * FROM '%s' WHERE competition IN (%s)", .pq_fx_norm, .in_sql
      ))
    }),
    error = function(e) NULL
  )
  if (!is.null(.bulk_fx_all) && nrow(.bulk_fx_all) > 0L) {
    .bulk_fx_by_cs <- split(.bulk_fx_all, paste(.bulk_fx_all$competition, .bulk_fx_all$season, sep = "\r"))
  }
}

if (length(missing_leagues) > 0) {
  message(sprintf("\n=== Loading %d league%s directly from Opta (not in RAPM cache): %s ===\n",
                  length(missing_leagues),
                  if (length(missing_leagues) == 1L) "" else "s",
                  paste(missing_leagues, collapse = ", ")))

  all_results <- list()

  # Pre-load bulk lineups + events + local season map in one DuckDB connection
  .bulk_lu_by_cs <- NULL
  .bulk_ev_by_cs <- NULL
  .bulk_local_seasons <- NULL
  if (.use_bulk_consolidated) {
    .miss_opta_lgs <- unique(vapply(missing_leagues, to_opta_league, character(1)))
    .miss_in_sql <- paste(sprintf("'%s'", gsub("'", "''", .miss_opta_lgs, fixed = TRUE)), collapse = ", ")
    .season_cond <- ""
    if (!is.null(seasons) && length(seasons) > 0L) {
      .s_in <- paste(sprintf("'%s'", gsub("'", "''", seasons, fixed = TRUE)), collapse = ", ")
      .season_cond <- paste0(.season_cond, sprintf(" AND season IN (%s)", .s_in))
    }
    if (!is.null(min_season) && nzchar(min_season)) {
      .season_cond <- paste0(.season_cond, sprintf(" AND season >= '%s'", gsub("'", "''", min_season, fixed = TRUE)))
    }
    .pq_lu_norm <- normalizePath(.pq_lu, winslash = "/", mustWork = TRUE)
    .pq_ev_norm <- if (file.exists(.pq_ev)) normalizePath(.pq_ev, winslash = "/", mustWork = TRUE) else NULL
    .pq_ps <- file.path(.base_opta_dir, "opta_player_stats.parquet")
    .pq_ps_norm <- if (file.exists(.pq_ps)) normalizePath(.pq_ps, winslash = "/", mustWork = TRUE) else NULL

    .bulk_loaded <- tryCatch(
      panna:::.with_duckdb(function(conn) {
        # Match list_opta_seasons(source="local") union across all 4 consolidated tables
        .s_parts <- list()
        for (.p_tbl in c(.pq_lu_norm, normalizePath(.pq_fx, winslash = "/", mustWork = TRUE),
                         .pq_ps_norm, .pq_ev_norm)) {
          if (!is.null(.p_tbl)) {
            .s_parts[[length(.s_parts) + 1L]] <- tryCatch(
              DBI::dbGetQuery(conn, sprintf(
                "SELECT DISTINCT competition, season FROM '%s' WHERE competition IN (%s) AND season IS NOT NULL",
                .p_tbl, .miss_in_sql
              )),
              error = function(e) NULL
            )
          }
        }
        .s_df <- data.table::rbindlist(Filter(Negate(is.null), .s_parts), use.names = TRUE)
        .lu_df <- DBI::dbGetQuery(conn, sprintf(
          paste0("SELECT competition, season, match_id, team_id, team_name, team_position, match_date ",
                 "FROM '%s' WHERE is_starter = TRUE AND competition IN (%s)%s"),
          .pq_lu_norm, .miss_in_sql, .season_cond
        ))
        .ev_df <- if (!is.null(.pq_ev_norm)) {
          DBI::dbGetQuery(conn, sprintf(
            paste0("SELECT competition, season, match_id, event_type, team_id ",
                   "FROM '%s' WHERE competition IN (%s)%s"),
            .pq_ev_norm, .miss_in_sql, .season_cond
          ))
        } else {
          data.frame(competition = character(0), season = character(0),
                     match_id = character(0), event_type = character(0),
                     team_id = character(0), stringsAsFactors = FALSE)
        }
        list(seasons = .s_df, lu = .lu_df, ev = .ev_df)
      }),
      error = function(e) NULL
    )
    if (!is.null(.bulk_loaded)) {
      if (nrow(.bulk_loaded$lu) > 0L) {
        .lu_dt <- data.table::as.data.table(.bulk_loaded$lu)
        .bulk_lu_by_cs <- split(.lu_dt, paste(.lu_dt$competition, .lu_dt$season, sep = "\r"))
      } else {
        .bulk_lu_by_cs <- list()
      }
      if (nrow(.bulk_loaded$ev) > 0L) {
        .ev_dt <- data.table::as.data.table(.bulk_loaded$ev)
        .bulk_ev_by_cs <- split(.ev_dt, paste(.ev_dt$competition, .ev_dt$season, sep = "\r"))
      } else {
        .bulk_ev_by_cs <- list()
      }
      .bulk_local_seasons <- .bulk_loaded$seasons
      rm(.bulk_loaded)
    }
  }

  for (league in missing_leagues) {
    opta_league <- to_opta_league(league)
    if (!is.null(.bulk_local_seasons)) {
      .s_vec <- unique(as.character(.bulk_local_seasons$season[.bulk_local_seasons$competition == opta_league]))
      for (.sub in c("player_stats", "lineups", "fixtures", "events")) {
        .ldir <- file.path(.base_opta_dir, .sub, opta_league)
        if (dir.exists(.ldir)) {
          .fls <- list.files(.ldir, pattern = "\\.parquet$", full.names = FALSE)
          if (length(.fls) > 0L) .s_vec <- union(.s_vec, tools::file_path_sans_ext(.fls))
        }
      }
      available_seasons <- if (length(.s_vec) > 0L) {
        sort(panna:::.drop_accent_duplicate_seasons(.s_vec), decreasing = TRUE)
      } else {
        tryCatch(list_opta_seasons(league, source = "local"), error = function(e) character(0))
      }
    } else {
      available_seasons <- tryCatch(list_opta_seasons(league, source = "local"), error = function(e) character(0))
    }
    if (length(available_seasons) == 0) next

    if (!is.null(seasons)) available_seasons <- intersect(available_seasons, seasons)
    if (!is.null(min_season)) available_seasons <- available_seasons[available_seasons >= min_season]

    for (season in available_seasons) {
      label <- paste(league, season)
      tryCatch({
        cs_key <- paste(opta_league, season, sep = "\r")
        if (!is.null(.bulk_lu_by_cs) && !is.null(.bulk_lu_by_cs[[cs_key]])) {
          lu_dt <- .bulk_lu_by_cs[[cs_key]]
          ev_dt <- .bulk_ev_by_cs[[cs_key]]
          if (is.null(ev_dt)) {
            # Check if a per-season events file exists; otherwise empty fallback (panna#166)
            .ev_ps_file <- file.path(.base_opta_dir, "events", opta_league, paste0(season, ".parquet"))
            if (file.exists(.ev_ps_file)) {
              ev_dt <- data.table::as.data.table(load_opta_events(league, season = season, source = "local"))
            } else {
              ev_dt <- data.table::data.table(match_id = character(0), event_type = character(0),
                                              team_id = character(0))
            }
          }
          fx_slice <- if (!is.null(.bulk_fx_by_cs)) .bulk_fx_by_cs[[cs_key]] else NULL
          if (is.null(fx_slice)) {
            fx_slice <- tryCatch(load_opta_fixtures(league, season = season, source = "local"),
                                 error = function(e) {
                                   if (inherits(e, "vb_error_absent")) NULL else stop(e)
                                 })
          }

          # Fast data.table equivalent of the dplyr match_info + score join below
          lu_dt <- data.table::copy(lu_dt)
          lu_dt[, .tp_low := tolower(team_position)]
          match_info <- lu_dt[, {
            hi <- match("home", .tp_low)
            ai <- match("away", .tp_low)
            .(
              home_team    = team_name[hi],
              away_team    = team_name[ai],
              match_date   = match_date[1L],
              home_team_id = team_id[hi],
              away_team_id = team_id[ai]
            )
          }, by = match_id]

          if (!is.null(fx_slice) && nrow(fx_slice) > 0L) {
            fx_sc <- data.table::data.table(
              match_id = fx_slice$match_id,
              home_goals_fx = suppressWarnings(as.integer(fx_slice$home_score)),
              away_goals_fx = suppressWarnings(as.integer(fx_slice$away_score))
            )
            match_info <- merge(match_info, fx_sc, by = "match_id", all.x = TRUE, sort = FALSE)
          } else {
            match_info[, `:=`(home_goals_fx = NA_integer_, away_goals_fx = NA_integer_)]
          }

          events_scraped_mids <- unique(ev_dt$match_id)
          gc_dt <- ev_dt[event_type == "goal", .(goals = .N), by = .(match_id, team_id)]
          match_info[gc_dt, home_goals_ev := i.goals, on = .(match_id, home_team_id = team_id)]
          match_info[gc_dt, away_goals_ev := i.goals, on = .(match_id, away_team_id = team_id)]
          in_ev <- match_info$match_id %chin% events_scraped_mids
          match_info[in_ev & is.na(home_goals_ev), home_goals_ev := 0L]
          match_info[in_ev & is.na(away_goals_ev), away_goals_ev := 0L]

          match_info[, `:=`(
            home_goals = data.table::fcoalesce(home_goals_fx, home_goals_ev),
            away_goals = data.table::fcoalesce(away_goals_fx, away_goals_ev),
            score_source = data.table::fcase(
              !is.na(home_goals_fx) & !is.na(away_goals_fx), "fixtures",
              !is.na(home_goals_ev) & !is.na(away_goals_ev), "events",
              default = NA_character_
            ),
            league = league,
            season = season
          )]

          both_m <- !is.na(match_info$home_goals_fx) & !is.na(match_info$home_goals_ev) &
            !is.na(match_info$away_goals_fx) & !is.na(match_info$away_goals_ev)
          n_mis <- sum(both_m & (match_info$home_goals_fx != match_info$home_goals_ev |
                                 match_info$away_goals_fx != match_info$away_goals_ev))
          if (n_mis > 0L) {
            message(sprintf("  %s %s: %d/%d matches where events-derived scores disagree with fixtures (using fixtures; own goals the likely cause)",
                            league, season, n_mis, sum(both_m)))
          }
          n_no <- sum(is.na(match_info$score_source))
          if (n_no > 0L) {
            message(sprintf("  WARNING: %s %s: dropping %d matches with no fixture score AND no events (scraper gap)",
                            league, season, n_no))
            match_info <- match_info[!is.na(score_source)]
          }
          match_info[, c("home_goals_fx", "away_goals_fx", "home_goals_ev", "away_goals_ev") := NULL]
          all_results[[label]] <- as.data.frame(match_info)
        } else {

        lineups <- load_opta_lineups(league, season = season, source = "local")
        # events is a FALLBACK (see "PRIMARY SOURCE" comment below) -- a
        # missing events table (vb_error_absent) must not discard a season
        # whose fixtures + lineups are present. panna#166: AFCON "2021
        # Cameroon" has 52 fixtures and 2,320 lineup rows but 0 rows in the
        # derived opta_events.parquet (raw events exist in bulk; they were
        # never derived into the smaller table -- a pannadata-side gap, not
        # a scrape failure). Pre-fix, this call threw before
        # load_opta_fixtures() was reached, and the outer tryCatch (below)
        # silently dropped the whole season on every run. A real load
        # failure (any other error class) still aborts this season, as
        # before.
        events <- tryCatch(
          load_opta_events(league, season = season, source = "local"),
          error = function(e) {
            if (inherits(e, "vb_error_absent")) {
              message(sprintf(
                "  NOTE %s: events table missing (%s) -- proceeding with fixtures-only scores",
                label, conditionMessage(e)))
              return(tibble::tibble(match_id = character(0), event_type = character(0),
                                    team_id = character(0)))
            }
            stop(e)
          }
        )
        fixtures_all <- load_opta_fixtures(league, season = season, source = "local")

        if (is.null(lineups) || nrow(lineups) == 0) next

        # Build match info from lineups (team_name here is the lineup-feed variant,
        # which is canonical downstream).
        match_info <- lineups %>%
          filter(is_starter) %>%
          group_by(match_id) %>%
          summarise(
            home_team = first(team_name[tolower(team_position) == "home"]),
            away_team = first(team_name[tolower(team_position) == "away"]),
            match_date = first(match_date),
            home_team_id = first(team_id[tolower(team_position) == "home"]),
            away_team_id = first(team_id[tolower(team_position) == "away"]),
            .groups = "drop"
          )

        # PRIMARY SOURCE for scores: opta_fixtures.parquet (matchstats endpoint).
        # These are the authoritative match scores and crucially attribute own
        # goals to the correct side. Deriving from goal events silently miscodes
        # own goals because `events.parquet` tags `team_id` with the scoring
        # player's team (= opponent of the credited side). See panna#59.
        fixtures_scores <- if (!is.null(fixtures_all) && nrow(fixtures_all) > 0) {
          fixtures_all %>%
            mutate(home_goals_fx = suppressWarnings(as.integer(home_score)),
                   away_goals_fx = suppressWarnings(as.integer(away_score))) %>%
            select(match_id, home_goals_fx, away_goals_fx)
        } else {
          tibble::tibble(match_id = character(0),
                         home_goals_fx = integer(0),
                         away_goals_fx = integer(0))
        }

        # FALLBACK: events-derived goal counts, used only when fixtures has no
        # score for a match (rare — usually only very recent matches that
        # matchstats hasn't landed yet). Correct for non-own-goal matches;
        # own goals get miscoded, so we warn on any fallback use.
        goal_counts <- events %>%
          filter(event_type == "goal") %>%
          count(match_id, team_id, name = "goals")

        # "Match had events scraped" = match_id appears in `events` at all
        # (any event_type). For these match_ids, NA goal_counts after the
        # left_join below means "team scored 0", not "team's goals unknown".
        # WITHOUT this, a 1-0 win produces home_goals_ev=1 and away_goals_ev=NA
        # (the losing team has no goal events), score_source stays NA, the
        # whole match drops at the no_score filter. pannadata#49 root cause:
        # Arsenal had 5 EPL wins-to-nil with NA away_goals_ev → dropped from
        # results → Arsenal stuck at 33 GP instead of 38.
        events_scraped_mids <- unique(events$match_id)

        home_goals_ev <- match_info %>%
          select(match_id, home_team_id) %>%
          left_join(goal_counts, by = c("match_id", "home_team_id" = "team_id")) %>%
          mutate(goals = ifelse(match_id %in% events_scraped_mids & is.na(goals),
                                 0L, goals)) %>%
          select(match_id, home_goals_ev = goals)

        away_goals_ev <- match_info %>%
          select(match_id, away_team_id) %>%
          left_join(goal_counts, by = c("match_id", "away_team_id" = "team_id")) %>%
          mutate(goals = ifelse(match_id %in% events_scraped_mids & is.na(goals),
                                 0L, goals)) %>%
          select(match_id, away_goals_ev = goals)

        match_results <- match_info %>%
          left_join(fixtures_scores, by = "match_id") %>%
          left_join(home_goals_ev, by = "match_id") %>%
          left_join(away_goals_ev, by = "match_id") %>%
          mutate(
            # NA preserved when neither source has a score, so section 5b's
            # drop-filter can see missing data rather than fabricating 0-0.
            home_goals = coalesce(home_goals_fx, home_goals_ev),
            away_goals = coalesce(away_goals_fx, away_goals_ev),
            score_source = case_when(
              !is.na(home_goals_fx) & !is.na(away_goals_fx) ~ "fixtures",
              !is.na(home_goals_ev) & !is.na(away_goals_ev) ~ "events",
              TRUE ~ NA_character_
            ),
            league = !!league, season = !!season
          )

        # Cross-check: where BOTH sources produced a score, they should agree.
        # A disagreement is the own-goal attribution signature — useful
        # regression signal if the events-derivation logic ever changes.
        both_scored <- match_results %>%
          filter(!is.na(home_goals_fx) & !is.na(home_goals_ev) &
                 !is.na(away_goals_fx) & !is.na(away_goals_ev))
        mismatches <- both_scored %>%
          filter(home_goals_fx != home_goals_ev | away_goals_fx != away_goals_ev)
        if (nrow(mismatches) > 0) {
          message(sprintf("  %s %s: %d/%d matches where events-derived scores disagree with fixtures (using fixtures; own goals the likely cause)",
                          league, season, nrow(mismatches), nrow(both_scored)))
        }

        # Drop matches with no score from either source. This is the only
        # legitimate drop reason — the previous "matches without events" filter
        # conflated "no events" (common, fine if fixtures has score) with
        # "no score anywhere" (the actual bad state).
        no_score <- match_results %>% filter(is.na(score_source))
        if (nrow(no_score) > 0) {
          message(sprintf("  WARNING: %s %s: dropping %d matches with no fixture score AND no events (scraper gap)",
                          league, season, nrow(no_score)))
          match_results <- match_results %>% filter(!is.na(score_source))
        }

        # Drop the _fx/_ev intermediates but keep score_source so the
        # aggregate summary below can surface fixtures-vs-events provenance
        # across all leagues. Section 8 filters to keep_cols before saving, so
        # score_source is excluded from the output schema.
        match_results <- match_results %>%
          select(-any_of(c("home_goals_fx", "away_goals_fx",
                           "home_goals_ev", "away_goals_ev")))

        all_results[[label]] <- match_results
        }
      }, error = function(e) {
        message(sprintf("  ERROR %s: %s", label, e$message))
      })
    }
  }

  rm(.bulk_lu_by_cs, .bulk_ev_by_cs, .bulk_local_seasons)
  direct_results <- bind_rows(all_results)
  message(sprintf("  Loaded %d matches from Opta direct (across %d leagues)",
                  nrow(direct_results), length(unique(direct_results$league))))

  # Combine cache results (if any) with direct-load results.
  # Use bind_rows with fill semantics — direct-load may have columns the
  # cache lacks (e.g., score_source = "fixtures" vs "rapm_cache").
  if (!is.null(results) && nrow(results) > 0) {
    results <- bind_rows(results, direct_results)
  } else {
    results <- direct_results
  }
  message(sprintf("  TOTAL matches available (cache + direct): %d across %d leagues",
                  nrow(results), length(unique(results$league))))

  # Provenance summary. Any non-zero "events" count points at Opta's matchstats
  # endpoint lagging for recent matches — we're falling back to goal events
  # which silently miscredits own goals (panna#59). Persistent high counts
  # here mean fixtures scrape needs attention upstream.
  if ("score_source" %in% names(results)) {
    src_summary <- table(results$score_source, useNA = "always")
    message("  Score provenance: ",
            paste(names(src_summary), src_summary, sep = "=", collapse = ", "))
    n_events_fallback <- sum(results$score_source == "events", na.rm = TRUE)
    if (n_events_fallback > 0) {
      # Isolate the recent-matches case (the healthy case) from systemic gaps.
      # A handful of "today's matches" using the events fallback is normal.
      recent <- results %>%
        filter(score_source == "events") %>%
        arrange(desc(match_date))
      n_stale <- sum(as.Date(substr(recent$match_date, 1, 10)) <
                     Sys.Date() - 7, na.rm = TRUE)
      if (n_stale > 0) {
        message(sprintf("  WARNING: %d matches older than 7 days still using events fallback — opta_fixtures.parquet may be stale", n_stale))
      }
    }
  }
}

# 5b. Override Scores from opta_fixtures (Source of Truth) ----
#
# RAPM-cache path: `results` carries goals from prior pipeline runs, which may
# pre-date the own-goal fix and therefore disagree with fixtures.
# Direct-load path: belt-and-braces for the overlap case; the in-loop logic
# already prefers fixtures, so this is a no-op for matches we scored there.
#
# The fixtures endpoint provides authoritative match scores that correctly
# attribute own goals — events-derived goal counts do not (see section 5
# comment for the mechanism).

message("\n=== Overriding scores from opta_fixtures (authoritative) ===\n")

lg_seasons <- unique(results[, c("league", "season")])
n_overridden <- 0L
n_corrected <- 0L  # disagreements between prior value and fixtures

for (i in seq_len(nrow(lg_seasons))) {
  lg <- lg_seasons$league[i]
  sn <- lg_seasons$season[i]
  cs_key <- paste(to_opta_league(lg), sn, sep = "\r")
  fx <- if (!is.null(.bulk_fx_by_cs) && !is.null(.bulk_fx_by_cs[[cs_key]])) {
    .bulk_fx_by_cs[[cs_key]]
  } else {
    tryCatch(
      load_opta_fixtures(lg, season = sn, source = "local"),
      error = function(e) {
        message(sprintf("  ERROR loading fixtures for %s %s: %s (skipping override; matches will keep prior-path goals)",
                        lg, sn, conditionMessage(e)))
        NULL
      }
    )
  }
  if (is.null(fx) || nrow(fx) == 0) next

  fx_clean <- fx %>%
    mutate(home_goals_fx = suppressWarnings(as.integer(home_score)),
           away_goals_fx = suppressWarnings(as.integer(away_score))) %>%
    filter(!is.na(home_goals_fx), !is.na(away_goals_fx)) %>%
    select(match_id, home_goals_fx, away_goals_fx)

  idx <- results$league == lg & results$season == sn
  slice <- results[idx, , drop = FALSE]
  merged <- slice %>%
    left_join(fx_clean, by = "match_id")

  has_fx <- !is.na(merged$home_goals_fx) & !is.na(merged$away_goals_fx)
  had_prior <- !is.na(merged$home_goals) & !is.na(merged$away_goals)
  differs <- has_fx & had_prior &
             (merged$home_goals_fx != merged$home_goals |
              merged$away_goals_fx != merged$away_goals)

  if (any(differs)) {
    n_corrected <- n_corrected + sum(differs)
    message(sprintf("  %s %s: %d matches had prior scores disagreeing with fixtures (corrected — likely own-goal miscount)",
                    lg, sn, sum(differs)))
  }
  if (any(has_fx)) {
    merged$home_goals[has_fx] <- merged$home_goals_fx[has_fx]
    merged$away_goals[has_fx] <- merged$away_goals_fx[has_fx]
    if ("score_source" %in% names(merged)) merged$score_source[has_fx] <- "fixtures"
    n_overridden <- n_overridden + sum(has_fx)
  }

  results[idx, ] <- merged[, names(results), drop = FALSE]
}

message(sprintf("  Scores overridden from fixtures: %d matches", n_overridden))
if (n_corrected > 0) {
  message(sprintf("  Of those, %d had prior scores corrected (see panna#59 for the original symptom report)",
                  n_corrected))
}

missing_scores <- sum(is.na(results$home_goals) | is.na(results$away_goals))
if (missing_scores > 0) {
  message(sprintf("  WARNING: %d matches still have NA scores after fixtures override — scraper gap, will drop below",
                  missing_scores))
  results <- results[!is.na(results$home_goals) & !is.na(results$away_goals), ]
}

# 5c. Drop matches with missing team identification ----
#
# These are matches where ONE side has both team_name AND team_id missing
# from the Opta feed (typically minnow international friendlies where the
# scraper lost the opponent). They literally can't be processed downstream:
#   - compute_match_elos can't update Elo without knowing both teams
#   - the prior step 03 re-iteration was POISONING every other team's Elo
#     through NA-name lookups in the elos named vector, cascading to
#     France/Germany/Brazil all getting NA Elo and then 0 via step 04's
#     NA-fill
# Dropping at source surfaces the upstream scraper gap loudly (so it can
# be reported to pannadata), and prevents the cascade. We don't impute
# the missing team — there's nothing meaningful to impute.
missing_team <- is.na(results$home_team) | is.na(results$away_team)
if (any(missing_team)) {
  bad <- results[missing_team, , drop = FALSE]
  by_league <- table(bad$league)
  message(sprintf("  WARNING: %d matches have NA home_team or away_team — DROPPING (Opta scraper gap, file a pannadata issue):",
                  nrow(bad)))
  for (lg in names(by_league)) {
    message(sprintf("    %s: %d matches", lg, by_league[lg]))
  }
  # Show up to 5 examples so the user can see what's broken
  example_n <- min(5, nrow(bad))
  for (i in seq_len(example_n)) {
    r <- bad[i, ]
    message(sprintf("    e.g., %s [%s] '%s' vs '%s'",
                    r$match_date, r$league,
                    if (is.na(r$home_team)) "<NA>" else r$home_team,
                    if (is.na(r$away_team)) "<NA>" else r$away_team))
  }
  results <- results[!missing_team, , drop = FALSE]
}

# 5c. Reconcile stale match_status from match_date + scores -----------------
#
# Upstream `opta_fixtures.parquet` carries stale `match_status` = "Fixture"
# for many past-dated matches even after the actual scores have landed
# (2026-05-29 audit: 1,750 such rows across all comps, 272 in EPL alone).
# Confirmed root cause of panna#75: Arsenal showing 34 GP after EPL force-
# rescrape because past-dated PL matches stayed status='Fixture' → step 07's
# `status` column propagates that → simulator counts only status='played'
# → understates per-team GP.
#
# Re-derive: a match is "Played" if match_date < today AND we have both
# home and away scores. Everything else stays as upstream said.
# This catches the stale-status case without changing the meaning of
# legitimately-future fixtures or genuinely-missing-score matches.
today_utc <- Sys.Date()
md_parsed <- suppressWarnings(as.Date(substr(results$match_date, 1, 10)))
has_scores <- !is.na(results$home_goals) & !is.na(results$away_goals)
stale_fixture <- !is.na(md_parsed) & md_parsed < today_utc &
                  has_scores &
                  (is.na(results$match_status) | results$match_status != "Played")
n_stale <- sum(stale_fixture, na.rm = TRUE)
if (n_stale > 0L) {
  message(sprintf(
    "  Reconciled match_status: %d Fixture rows had past dates with scores -> Played (panna#75 stale-status fix)",
    n_stale))
  by_league <- table(results$league[stale_fixture])
  for (lg in names(by_league)) {
    message(sprintf("    %s: %d", lg, by_league[lg]))
  }
  results$match_status[stale_fixture] <- "Played"
}

# 6. Ensure Required Columns ----
#
# season_end_year MUST be populated for every row — the ratings join
# in step 02 is keyed by (player_id, season_end_year), so any row with
# NA/0 silently produces a row with all-NA ratings that the model then
# trains on. Previously we only ran extraction when the column was
# ABSENT (`if (!... %in% names(results))`), but after the cache+direct
# combine the column EXISTS (from cache) with NAs for direct-load rows
# — so extraction was skipped and step 04's NA-fill turned NAs into 0.
# Result: 6.3% of training rows (every direct-loaded intl match) had
# season_end_year = 0 and silently joined zero ratings.
if (!"season_end_year" %in% names(results)) {
  results$season_end_year <- NA_real_
}
needs_extract <- is.na(results$season_end_year) | results$season_end_year == 0
if (any(needs_extract)) {
  results$season_end_year[needs_extract] <- vapply(
    results$season[needs_extract], extract_season_end_year, numeric(1))
  n_filled <- sum(needs_extract & !is.na(results$season_end_year))
  message(sprintf("  season_end_year: extracted %d / %d previously missing values",
                  n_filled, sum(needs_extract)))
}

# Hard-fail if any rows STILL have unparseable season_end_year — silently
# leaving them would propagate to all-NA ratings.
still_bad <- is.na(results$season_end_year) | results$season_end_year == 0
if (any(still_bad)) {
  bad_seasons <- unique(results$season[still_bad])
  stop(sprintf(
    "%d rows have unparseable season_end_year. Unique season strings: %s. Fix extract_season_end_year() in R/utils.R or filter these rows at the source.",
    sum(still_bad),
    paste(head(bad_seasons, 20), collapse = ", ")
  ), call. = FALSE)
}

# 6b. Backfill missing home/away team_ids from opta_lineups.parquet ----
#
# RAPM cache (cache-opta/01_raw_data.rds) explicitly drops home_team_id +
# away_team_id columns at save time — the upstream `01_load_opta_data.R`
# in the player-ratings-opta pipeline uses `select(-home_team_id, -away_team_id)`
# before writing the cache. When step 01 here reads it, the columns are
# ABSENT (not NA). Two latent bugs flow from that:
#   1. `is.na(NULL)` returns `logical(0)`, sum=0 → the backfill block below
#      gets silently skipped, leaving team_ids missing entirely.
#   2. The xG join further down keys by paste(match_id, team_id); with the
#      team_ids missing, `paste(match_id, NULL)` drops the NULL and produces
#      bare match_ids that don't match the compound keys in opta_match_xg.parquet
#      → 0% join rate session-wide → step 03 rolling xG features all-NA →
#      step 04 NA-fill propagates NaN → the model trains on NaN xG history.
# Fix: init columns to NA if absent so the backfill loop sees them. Backfill
# from opta_lineups.parquet (which always has team_ids) recovers ~99% coverage
# and restores the xG join to ~86% (the remaining 14% are matches in comps
# the xG model hasn't run on yet — legitimate NA, not a join failure).
lineups_path <- file.path(opta_data_dir(), "opta_lineups.parquet")
if (!"home_team_id" %in% names(results)) results$home_team_id <- NA_character_
if (!"away_team_id" %in% names(results)) results$away_team_id <- NA_character_
n_before_backfill <- sum(is.na(results$home_team_id) | is.na(results$away_team_id))
# Hard-fail if backfill is needed but the file is missing — silent skip
# previously hid the GHA path bug and produced NaN xG features downstream.
if (n_before_backfill > 0L && !file.exists(lineups_path)) {
  stop(sprintf(
    "%d rows need team_id backfill but %s is missing. Without backfill, ",
    n_before_backfill, lineups_path),
    "compound match_id keys won't match opta_match_xg.parquet and the xG ",
    "rolling features in step 03 collapse to NaN. ",
    "On GHA: confirm opta_lineups.parquet is in predictions-pipeline.yml.",
    call. = FALSE)
}
if (n_before_backfill > 0L && requireNamespace("arrow", quietly = TRUE)) {
  lu_all <- as.data.frame(arrow::read_parquet(
    lineups_path, col_select = c("match_id", "team_id", "team_position")))
  lu_dt <- data.table::as.data.table(lu_all)
  # One team_id per (match_id, side). first() is safe because all lineup
  # rows for a side of a match share the same team_id.
  lu_dt <- lu_dt[, .(team_id = team_id[1L]),
                  by = .(match_id, side = tolower(team_position))]
  lu_home <- lu_dt[side == "home", .(match_id, home_tid = team_id)]
  lu_away <- lu_dt[side == "away", .(match_id, away_tid = team_id)]
  rm(lu_all, lu_dt)
  tryCatch(arrow::default_memory_pool()$ReleaseUnused(), error = function(e) NULL)
  invisible(gc(verbose = FALSE))

  rdt <- data.table::as.data.table(results)
  rdt <- merge(rdt, lu_home, by = "match_id", all.x = TRUE)
  rdt <- merge(rdt, lu_away, by = "match_id", all.x = TRUE)
  rdt[is.na(home_team_id) & !is.na(home_tid), home_team_id := home_tid]
  rdt[is.na(away_team_id) & !is.na(away_tid), away_team_id := away_tid]
  rdt[, c("home_tid", "away_tid") := NULL]
  results <- as.data.frame(rdt)

  n_after_backfill <- sum(is.na(results$home_team_id) | is.na(results$away_team_id))
  n_recovered <- n_before_backfill - n_after_backfill
  message(sprintf("  Backfilled team_ids from opta_lineups: %d / %d previously-NA matches resolved (%.0f%%), %d still NA",
                  n_recovered, n_before_backfill,
                  100 * n_recovered / n_before_backfill, n_after_backfill))
}

# Match-level team xG from panna's own xG model (per-player xG summed by team).
# Opta's feed carries no usable match xG, so without this the xG-rolling
# features in step 03 collapse to a constant.
#
# Source, in order:
#   1. opta_xmetrics_bymatch.parquet -- panna's live shot model, per player-match,
#      written by epv-pipeline.yml after every daily scrape. Its `xg` already
#      leaves out penalty-shootout kicks and own goals.
#   2. opta_match_xg.parquet -- the old hand-built file
#      (debug/keep/build_match_team_xg.R). Fallback only: it was last uploaded
#      2026-05-29 and holds no match after 2026-05-17, so as the primary source
#      every 2026-27 match fed step 03 NA xG (found 2026-11-04). On the 96,591
#      team-matches both cover, correlation 0.958, mean 1.375 vs 1.319 (the old
#      file was scored by an older model version).
# NOT opta_shot_events.parquet: its `xg` is Opta's, not ours (R/opta_loaders.R,
# load_opta_shot_events docs).
results$home_xg <- NA_real_
results$away_xg <- NA_real_
xmb_path <- file.path(opta_data_dir(), "opta_xmetrics_bymatch.parquet")
mxg_path <- file.path(opta_data_dir(), "opta_match_xg.parquet")
mxg <- NULL
if (file.exists(xmb_path) && requireNamespace("arrow", quietly = TRUE)) {
  xmb <- data.table::as.data.table(arrow::read_parquet(
    xmb_path, col_select = c("match_id", "team_id", "xg")))
  mxg <- xmb[!is.na(team_id), .(xg = sum(xg, na.rm = TRUE)), by = .(match_id, team_id)]
  message(sprintf("  Match xG source: opta_xmetrics_bymatch.parquet (%s player-matches, %s team-matches)",
                  format(nrow(xmb), big.mark = ","), format(nrow(mxg), big.mark = ",")))
  rm(xmb)
  tryCatch(arrow::default_memory_pool()$ReleaseUnused(), error = function(e) NULL)
} else if (file.exists(mxg_path) && requireNamespace("arrow", quietly = TRUE)) {
  warning("opta_xmetrics_bymatch.parquet missing; falling back to the stale hand-built ",
          "opta_match_xg.parquet (no matches after 2026-05-17).", call. = FALSE, immediate. = TRUE)
  mxg <- data.table::as.data.table(arrow::read_parquet(mxg_path))
} else {
  warning(sprintf(
    "No match xG source (neither %s nor %s) — xG-rolling features in step 03 will be all-NA.",
    xmb_path, mxg_path), call. = FALSE, immediate. = TRUE)
}
if (!is.null(mxg)) {
  xg_lookup <- stats::setNames(mxg$xg, paste(mxg$match_id, mxg$team_id))
  results$home_xg <- unname(xg_lookup[paste(results$match_id, results$home_team_id)])
  results$away_xg <- unname(xg_lookup[paste(results$match_id, results$away_team_id)])
  n_xg <- sum(!is.na(results$home_xg) & !is.na(results$away_xg))
  # Freshness: the 2026-05 file went stale for 5 months while the join rate
  # (computed over ALL history) still read 80%. Compare the newest result that
  # has xG with the newest result overall.
  rd <- suppressWarnings(as.Date(substr(results$match_date, 1, 10)))
  has <- !is.na(results$home_xg) & !is.na(results$away_xg)
  if (any(has) && any(!is.na(rd))) {
    lag_days <- as.integer(max(rd, na.rm = TRUE) - max(rd[has], na.rm = TRUE))
    message(sprintf("  Match xG newest covered result: %s (newest result %s, lag %d days)",
                    format(max(rd[has], na.rm = TRUE)), format(max(rd, na.rm = TRUE)), lag_days))
    if (lag_days > 21) warning(sprintf(
      "Match xG stops %d days before the newest result: the xG source is stale, so recent rolling xG features are NA.",
      lag_days), call. = FALSE, immediate. = TRUE)
  }
  message(sprintf("  Match xG (panna model) joined: %d/%d matches (%.0f%%)",
                  n_xg, nrow(results), 100 * n_xg / nrow(results)))
  # Sanity gate: if the join rate is implausibly low (signalling a key-mismatch
  # bug rather than just missing-coverage), surface it loudly. Healthy state
  # after the team_id backfill above is ~86% (club matches covered; intl
  # qualifiers not, which is fine). Anything <50% is structurally wrong.
  pct <- 100 * n_xg / nrow(results)
  if (pct < 50) {
    warning(sprintf(
      "Match xG join rate is %.0f%% — implausibly low. Either the xG parquet is empty, the team_id backfill failed, or the encoding has drifted between sources. Rolling xG features will be mostly NA, hollowing out a major predictor.",
      pct), call. = FALSE, immediate. = TRUE)
  }
}

# Compute result label
results$result <- ifelse(results$home_goals > results$away_goals, "H",
                  ifelse(results$home_goals == results$away_goals, "D", "A"))
results$match_status <- "Played"

# Tournament/neutral venue flag
results$is_neutral_venue <- as.integer(results$league %in% TOURNAMENT_LEAGUES)

# 7. Load Fixtures (Upcoming Matches) ----

message("\n=== Loading Fixtures ===\n")

all_fixtures <- list()
for (league in leagues) {
  available_seasons <- tryCatch(list_opta_seasons(league), error = function(e) character(0))
  if (length(available_seasons) == 0) next

  # Only load current/recent season for fixtures
  current_season <- available_seasons[1]

  tryCatch({
    # "Playing" + "Played" included so in-play and finished-but-not-yet-
    # event-scraped matches don't VANISH from the dataset: §5 only sees
    # matches with local events, so a match whose opta_fixtures status
    # flipped past "Fixture" before the next event scrape used to fall
    # between the two sources entirely (2026-06-12: Korea Republic-Czechia
    # disappeared from every blog export for the FT→scrape window). Played
    # rows with scores promote below; event-backed §5 copies still win the
    # §8b dedup via the xG-aware priority.
    # "Suspended" (issue #489): Opta's status for a match pulled from its slot
    # but already re-dated (La Liga Rayo Vallecano v Athletic Club, 2026-12-09).
    # Left out, it never got a prediction row and the blog filled it from team
    # strength. Past-dated + unscored ones are dropped by §7b like any other
    # stuck status.
    cs_key <- paste(to_opta_league(league), current_season, sep = "\r")
    want_status <- c("Fixture", "Postponed", "Suspended", "Awarded", "Playing", "Played")
    if (!is.null(.bulk_fx_by_cs) && !is.null(.bulk_fx_by_cs[[cs_key]])) {
      fixtures <- .bulk_fx_by_cs[[cs_key]]
      fixtures <- fixtures[fixtures$match_status %in% want_status, , drop = FALSE]
    } else {
      fixtures <- load_opta_fixtures(league, season = current_season,
                                     status = want_status,
                                     source = "local")
    }
    if (!is.null(fixtures) && nrow(fixtures) > 0) {
      fixtures$league <- league
      fixtures$season_end_year <- extract_season_end_year(current_season)
      fixtures$home_goals <- NA_integer_
      fixtures$away_goals <- NA_integer_
      fixtures$home_xg <- NA_real_
      fixtures$away_xg <- NA_real_
      fixtures$result <- NA_character_

      # Awarded = walkover/forfeit with final scores. Promote to Played so the
      # standings absorb the outcome instead of re-simulating a decided match.
      # Gate on non-NA scores; any unresolved Awarded row stays as-is and flows
      # through as an upcoming fixture.
      is_awarded <- fixtures$match_status == "Awarded" &
        !is.na(fixtures$home_score) & !is.na(fixtures$away_score)

      # Same promotion path for "Fixture" status with scores AND past date.
      # Opta sometimes lands the score after the match but never flips
      # match_status from Fixture → Played (panna#75 last straggler: a single
      # ENG row that survived §5c + §7b + §8a because home_score was populated
      # on opta_fixtures even though match_status stayed Fixture). Treat such
      # rows as Played at load time so home_goals/away_goals get populated and
      # downstream stays consistent.
      fx_dates <- suppressWarnings(as.Date(substr(fixtures$match_date, 1, 10)))
      is_stale_fixture <- fixtures$match_status == "Fixture" &
        !is.na(fixtures$home_score) & !is.na(fixtures$away_score) &
        !is.na(fx_dates) & fx_dates < Sys.Date()

      # Played-from-fixtures (no local events yet — the FT→scrape window):
      # scores are final, populate goals/result like the other promotions.
      # "Playing" rows stay un-promoted and flow through as upcoming fixtures
      # (the live feed carries their running score; the model still predicts).
      is_played_fx <- fixtures$match_status == "Played" &
        !is.na(fixtures$home_score) & !is.na(fixtures$away_score)

      promote <- is_awarded | is_stale_fixture | is_played_fx
      n_awarded <- sum(is_awarded, na.rm = TRUE)
      n_stale_promoted <- sum(is_stale_fixture, na.rm = TRUE)
      if (any(promote)) {
        fixtures$home_goals[promote] <- as.integer(fixtures$home_score[promote])
        fixtures$away_goals[promote] <- as.integer(fixtures$away_score[promote])
        hg <- fixtures$home_goals[promote]
        ag <- fixtures$away_goals[promote]
        fixtures$result[promote] <- ifelse(hg > ag, "H",
                                    ifelse(hg == ag, "D", "A"))
        fixtures$match_status[promote] <- "Played"
      }

      fixtures$is_neutral_venue <- as.integer(league %in% TOURNAMENT_LEAGUES)
      all_fixtures[[league]] <- fixtures
      n_fix <- sum(fixtures$match_status == "Fixture")
      n_ppd <- sum(fixtures$match_status == "Postponed")
      message(sprintf("  %s %s: %d Fixture + %d Postponed + %d Awarded(->Played) + %d stale-Fixture-with-scores(->Played)",
                      league, current_season, n_fix, n_ppd, n_awarded, n_stale_promoted))
    }
  }, error = function(e) {
    message(sprintf("  No fixtures for %s: %s", league, e$message))
  })
}

fixtures_df <- if (length(all_fixtures) > 0) bind_rows(all_fixtures) else NULL

# 7b. Drop past-dated stale-status fixtures ----------------------------------
#
# opta_fixtures.parquet's match_status='Fixture' lags reality: many matches
# whose actual date has passed (and have no scores in the fixtures endpoint)
# still carry status=Fixture. §7 above loads ALL Fixture-status rows; this
# block drops the ones whose match_date is already in the past AND that have
# no scores. They're stuck-status records — neither played nor upcoming.
# Without this drop, they propagate as `status='fixture'` rows in
# match_predictions.parquet and the simulator counts the underlying matches
# as "remaining to play" (Arsenal/Fulham 34 GP symptom). Audited 2026-05-29:
# this dropped 181 rows after §5c reconciled the playable ones to "Played".
if (!is.null(fixtures_df) && nrow(fixtures_df) > 0L) {
  fx_dates <- suppressWarnings(as.Date(substr(fixtures_df$match_date, 1, 10)))
  fx_has_score <- if ("home_score" %in% names(fixtures_df) &&
                       "away_score" %in% names(fixtures_df)) {
    !is.na(fixtures_df$home_score) & !is.na(fixtures_df$away_score)
  } else {
    FALSE
  }
  # Any non-Played status with past date + no scores is "stuck":
  #   "Fixture"   — Opta forgot to update status
  #   "Postponed" — match was postponed but never rescheduled in our data
  #                 (e.g., panna#75 last straggler: Man City vs Crystal Palace
  #                 EPL 2026-05-22 marked Postponed indefinitely with no
  #                 reschedule date, scores never landed)
  #   "Awarded"   — handled above by promotion path with scores; the no-score
  #                 case here is some odd edge state
  # Either way, including these in the fixtures pool poisons the simulator:
  # the match won't actually be played, but the projector treats it as
  # remaining-games-to-simulate.
  # Also drop past-dated "Playing", "Suspended", or any other non-Played row
  # carrying a partial/running score: §7 already promoted every legitimate
  # past-dated final result (Awarded/Fixture/Played with scores) to "Played",
  # so anything remaining with match_date < today and match_status != "Played"
  # cannot ship as an upcoming fixture (which trips step 10's panna#75 gate).
  stuck <- !is.na(fx_dates) & fx_dates < Sys.Date() &
           fixtures_df$match_status != "Played"
  n_stuck <- sum(stuck, na.rm = TRUE)
  if (n_stuck > 0L) {
    by_lg <- table(fixtures_df$league[stuck])
    message(sprintf("  Dropped %d stuck-Fixture rows (past date + no scores; panna#75 step 01 §7b):",
                    n_stuck))
    for (lg in names(by_lg)) {
      message(sprintf("    %s: %d", lg, by_lg[lg]))
    }
    fixtures_df <- fixtures_df[!stuck, , drop = FALSE]
  }
}

# 8. Combine ----

# Ensure consistent columns
keep_cols <- c("match_id", "match_date", "match_status", "league", "season",
               "season_end_year", "home_team", "away_team", "home_team_id",
               "away_team_id", "home_goals", "away_goals", "home_xg", "away_xg",
               "result", "is_neutral_venue")

# Add missing columns
for (col in keep_cols) {
  if (!col %in% names(results)) results[[col]] <- NA
}
results_clean <- results[, intersect(keep_cols, names(results))]

# Normalize team names to one canonical spelling per team_id, across BOTH
# played results and upcoming fixtures. Opta's fixtures endpoint sometimes
# serves full legal names ("AFC Ajax", "BV Borussia 09 Dortmund", "Çaykur
# Rize Spor Kulübü") while lineups use a different spelling ("Ajax",
# "Borussia Dortmund", "Rizespor") — that split caused sim scripts to treat
# them as different teams and inflate team counts. Separately, and more
# seriously: the SAME played-match lineup feed itself emits multiple name
# spellings for one team_id across seasons/competitions (e.g. "Angers" vs
# "Angers SCO", "Gaziantep" vs "Gaziantep FK", "Bournemouth" vs "AFC
# Bournemouth") — left uncanonicalized in `results_clean`, this silently
# fragments that team's match history into two name-keyed identities for
# every downstream consumer, including `compute_match_elos()` in both
# 03_team_rolling_features.R (the PRODUCTION Elo feeding live predictions)
# and 12d_export_domestic_team_strength.R — each identity gets its own,
# wrong, Elo rating instead of one continuous one. Use team_id (stable
# across both feeds) to rewrite every name occurrence to the same spelling.
team_variants <- results_clean %>%
  filter(!is.na(home_team_id), !is.na(home_team)) %>%
  select(team_id = home_team_id, team_name = home_team) %>%
  bind_rows(
    results_clean %>%
      filter(!is.na(away_team_id), !is.na(away_team)) %>%
      select(team_id = away_team_id, team_name = away_team)
  ) %>%
  count(team_id, team_name, name = "n")

# Deterministic tie-break: prefer the most-frequent name; on ties, prefer the
# shortest (lineup variants tend to be shorter than fixture-feed legal names)
# then alphabetically. Without this, the canonical name for a mid-season
# renamed team could flip between pipeline runs based on row ordering, and
# downstream name-keyed consumers (blog standings, PSR rollups) would see
# phantom "team renamed" events.
team_name_map <- team_variants %>%
  group_by(team_id) %>%
  arrange(desc(n), nchar(team_name), team_name, .by_group = TRUE) %>%
  slice(1) %>%
  ungroup() %>%
  select(team_id, team_name)

# Report team_ids with multiple name variants — these are the genuine
# split-identity cases and the debug info someone will want next time
# the standings view (or an Elo table) shows a split team.
collisions <- team_variants %>% count(team_id, name = "variants") %>% filter(variants > 1)
if (nrow(collisions) > 0) {
  message(sprintf("  %d team_ids have multiple name variants in lineups (canonical = most frequent, tie-break = shortest)",
                  nrow(collisions)))
}

# Apply the canonical name to results_clean's OWN home_team/away_team —
# this is the part earlier versions of this block skipped, leaving played
# matches split by name variant even though the map was built from them.
if (nrow(team_name_map) > 0) {
  canon_lookup <- setNames(team_name_map$team_name, team_name_map$team_id)
  new_rc_home <- canon_lookup[as.character(results_clean$home_team_id)]
  results_clean$home_team <- ifelse(is.na(new_rc_home), results_clean$home_team, unname(new_rc_home))
  new_rc_away <- canon_lookup[as.character(results_clean$away_team_id)]
  results_clean$away_team <- ifelse(is.na(new_rc_away), results_clean$away_team, unname(new_rc_away))
}

if (!is.null(fixtures_df)) {
  for (col in keep_cols) {
    if (!col %in% names(fixtures_df)) fixtures_df[[col]] <- NA
  }
  fixtures_clean <- fixtures_df[, intersect(keep_cols, names(fixtures_df))]

  n_home_renamed <- 0L
  n_away_renamed <- 0L
  unresolved_home <- 0L
  unresolved_away <- 0L
  if (nrow(team_name_map) > 0) {
    home_lookup <- setNames(team_name_map$team_name, team_name_map$team_id)
    # Empty-string team_ids are TBD placeholders (e.g. the 32 WC2026 knockout
    # fixtures, cup finals before semis resolve) — not split-identity risks,
    # so keep them out of the unresolved counts below.
    has_home_id <- !is.na(fixtures_clean$home_team_id) & nzchar(fixtures_clean$home_team_id)
    has_away_id <- !is.na(fixtures_clean$away_team_id) & nzchar(fixtures_clean$away_team_id)
    new_home <- home_lookup[as.character(fixtures_clean$home_team_id)]
    n_home_renamed <- sum(!is.na(new_home) & (is.na(fixtures_clean$home_team) | new_home != fixtures_clean$home_team))
    unresolved_home <- sum(has_home_id & is.na(new_home))
    fixtures_clean$home_team <- ifelse(is.na(new_home), fixtures_clean$home_team, unname(new_home))

    new_away <- home_lookup[as.character(fixtures_clean$away_team_id)]
    n_away_renamed <- sum(!is.na(new_away) & (is.na(fixtures_clean$away_team) | new_away != fixtures_clean$away_team))
    unresolved_away <- sum(has_away_id & is.na(new_away))
    fixtures_clean$away_team <- ifelse(is.na(new_away), fixtures_clean$away_team, unname(new_away))

    # Info trend line for the excluded population: expected baseline is the
    # TBD placeholders (64 = 32 WC2026 knockout fixtures x 2 sides while the
    # tournament is upcoming). A jump here means the scraper started emitting
    # blank ids for real fixtures — catch it at step 01, not as quietly
    # degraded predictions at step 07.
    n_blank_ids <- sum(!has_home_id) + sum(!has_away_id)
    if (n_blank_ids > 0) {
      message(sprintf("  %d fixture team-id slots blank (TBD placeholders: WC2026 knockouts, unresolved cup ties)",
                      n_blank_ids))
    }
  }

  # Always-on diagnostic: distinguishes "rename block ran correctly" from
  # "rename block silently skipped due to upstream issue" (empty lineup map,
  # zero fixture rows, etc.). Even the zero cases should be visible in logs.
  message(sprintf("  Fixture team-name normalization: %d lineup variants, %d fixtures, %d renamed",
                  nrow(team_name_map), nrow(fixtures_clean),
                  n_home_renamed + n_away_renamed))

  # Unresolved team_ids (fixture has a team_id absent from the lineup map) are
  # the silent split-identity risk: a newly-promoted team with zero played
  # matches yet keeps its Opta-fixtures name, and the moment they play their
  # first match the same team_id will start producing the lineup variant —
  # reintroducing the exact bug this block is meant to prevent. Warn loudly.
  if (unresolved_home + unresolved_away > 0) {
    message(sprintf("  WARNING: %d fixture team_ids have no lineup match (home: %d, away: %d) — names kept as-is, may cause split-identity after first played match",
                    unresolved_home + unresolved_away, unresolved_home, unresolved_away))
  }

  fixture_results <- bind_rows(results_clean, fixtures_clean)
} else {
  fixture_results <- results_clean
}

fixture_results <- fixture_results[order(fixture_results$match_date), ]

# 8a. Final status reconciliation across COMBINED set ----
#
# §5c reconciles match_status on the played-load `results` only. Some past-
# dated matches with scores arrive via §7's fixture-load (opta_fixtures has
# stale match_status='Fixture' on them) and never pass through §5c. Catch
# them here on the merged fixture_results: same rule (past date + scores ⇒
# "Played"), applies to every row regardless of which path loaded it.
# Audited 2026-05-29: 1 EPL row was slipping through with just §5c after
# §7b dropped the no-scores ones.
md_combined <- suppressWarnings(as.Date(substr(fixture_results$match_date, 1, 10)))
has_scores_combined <- !is.na(fixture_results$home_goals) &
                       !is.na(fixture_results$away_goals)
stale_combined <- !is.na(md_combined) & md_combined < Sys.Date() &
                  has_scores_combined &
                  fixture_results$match_status != "Played"
n_stale_combined <- sum(stale_combined, na.rm = TRUE)
if (n_stale_combined > 0L) {
  message(sprintf("  Final status reconcile: %d combined-set rows had past dates with scores -> Played",
                  n_stale_combined))
  fixture_results$match_status[stale_combined] <- "Played"
}

# 8b. Dedup match_id ----
#
# §5 + §7 are independent loads (played-side from RAPM-cache+direct, fixture-
# side from opta_fixtures.parquet `status IN (Fixture, Postponed, Awarded)`).
# A past-dated match can land in BOTH paths when opta_fixtures.parquet
# carries stale `match_status='Fixture'` (1,750 such rows audited 2026-05-29
# in current opta_fixtures.parquet, 272 in EPL alone): the played-load picks
# it up via lineups, §5c reconciles its status to "Played"; meanwhile §7's
# load_opta_fixtures(status="Fixture") ALSO returns it (the underlying file
# still says Fixture). The §8 bind_rows then gives one row per source.
# Downstream step 04's left_join multiplies the 2x → 16x copies in
# match_predictions.parquet (panna#75 in published output).
#
# Resolve by keeping the PLAYED copy of any dup — it has real scores and
# the model needs actual results, not the stale-Fixture placeholder. Among
# Played copies, the EVENT-BACKED one (§5, carries xG) beats the §7
# fixtures-file copy (scores only, no events yet) — without the xG tiebreak
# the .SD[1L] pick between two Played rows was arbitrary.
dt <- data.table::as.data.table(fixture_results)
dt[, .panna_dup_priority := data.table::fcase(
  match_status == "Played" & !is.na(home_xg), 1L,
  match_status == "Played",                   2L,
  match_status %in% c("Awarded","Postponed","Suspended"), 3L,
  default                                   = 4L)]
data.table::setorder(dt, match_id, .panna_dup_priority, match_date)
n_before_dedup <- nrow(dt)
dt <- dt[, .SD[1L], by = match_id]
n_dropped <- n_before_dedup - nrow(dt)
dt[, .panna_dup_priority := NULL]
if (n_dropped > 0L) {
  message(sprintf("  Deduped fixture_results: dropped %d duplicate-match_id rows (kept Played/Awarded copies). panna#75 root cause: stale match_status='Fixture' in opta_fixtures.parquet caused §5 + §7 to both pick up the same past-dated match.",
                  n_dropped))
}
fixture_results <- as.data.frame(dt)
fixture_results <- fixture_results[order(fixture_results$match_date), ]

# 9. Save ----

saveRDS(fixture_results, output_path)

# 10. Summary ----

message("\n========================================")
message("Fixture results complete!")
message("========================================")
message(sprintf("Historical: %d matches", sum(fixture_results$match_status == "Played")))
message(sprintf("Upcoming: %d fixtures", sum(fixture_results$match_status != "Played", na.rm = TRUE)))
message(sprintf("Leagues: %d", length(unique(fixture_results$league))))
message(sprintf("Date range: %s to %s", min(fixture_results$match_date, na.rm = TRUE),
                max(fixture_results$match_date, na.rm = TRUE)))
message(sprintf("\nSaved to: %s", output_path))
