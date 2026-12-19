# 03_calculate_player_xmetrics.R
# Calculate player-level xG, xA, and xPass metrics from Opta event data
#
# Applies pre-trained xG and xPass models to all Opta match events,
# derives xA from shot-pass linkage, and saves player-level aggregates.
#
# Run from panna directory: Rscript data-raw/epv/03_calculate_player_xmetrics.R
#
# Requires:
#   - pannadata/opta/models/xg_model.rds
#   - pannadata/opta/models/xpass_model.rds
#   - Opta match_events and lineups parquet files
#
# Outputs:
#   - pannadata/data/opta/xmetrics/{league}/{season}.parquet (player aggregates)

library(cli)
library(arrow)
devtools::load_all()

# 1. Configuration ----

# Config override pattern: debug/test scripts can set LEAGUES before sourcing
# (e.g. to score only newly-added leagues against existing SPADL caches).
# Canonical rating/display set (PANNA_RATING_LEAGUES) + bridge comps for
# cross-league offset connectivity. Shared with skills/PSR, RAPM and 10b.
if (!exists("LEAGUES")) {
  LEAGUES <- c(PANNA_RATING_LEAGUES, PANNA_BRIDGE_LEAGUES)
}

# Only process seasons from 2013-2014 onwards (2014+ data).
# Plain exists() matches 04/04b so driver scripts can run targeted season refreshes.
if (!exists("START_SEASON")) START_SEASON <- "2013-2014"
if (!exists("WRITE_SCORED_SHOTS")) WRITE_SCORED_SHOTS <- TRUE
if (!exists("USE_POSS_SEQ")) {
  USE_POSS_SEQ <- identical(tolower(Sys.getenv("PANNA_USE_POSS_SEQ", "true")), "true")
}

# PENALTY_XG is exported from panna::constants.R (loaded via devtools::load_all())

# Minimum minutes for output (0 = keep all)
MIN_MINUTES <- 0

# SPADL_CACHE_DIR is from panna::constants.R (loaded via devtools::load_all())
CACHE_DIR <- SPADL_CACHE_DIR
dir.create(CACHE_DIR, recursive = TRUE, showWarnings = FALSE)

cli_h1("Calculate Player xG/xA/xPass Metrics")

# 2. Load Models ----

cli_h2("Step 1: Load Trained Models")

# Leak-free xG v7_nobc (`xg_model_v7_nobc`, md5 25cba9f4) + xGOT v5_nobc
# (`xgot_model_v5_nobc`, md5 27080691), matching ci_fetch_models.R and 10b/10c
# so xmetrics, placement_added (xGOT - xG), gsaa, and per-shot game logs all
# price shots identically without Opta is_big_chance / q89 hindsight leakage.
# Both are md5-pinned against pannamodels@epv; a debug/test driver can set
# xg_model_override / xgot_model_override first (config override pattern).
.load_pinned_epv_asset <- function(asset, md5, loader) {
  url <- sprintf("https://github.com/peteowen1/pannamodels/releases/download/epv/%s.rds", asset)
  dest <- file.path(tempdir(), paste0(asset, ".rds"))
  ok <- FALSE
  for (i in 1:3) {
    ok <- tryCatch({
      utils::download.file(url, dest, mode = "wb", quiet = TRUE)
      file.exists(dest)
    }, error = function(e) FALSE, warning = function(w) FALSE)
    if (ok) break
    Sys.sleep(10 * i)
  }
  if (!ok) cli::cli_abort("{asset}.rds download failed from {url}")
  got <- substr(unname(tools::md5sum(dest)), 1, 8)
  if (!identical(got, md5)) {
    cli::cli_abort(c(
      "{asset}.rds md5 {got} but 03_calculate_player_xmetrics.R pins {md5}.",
      "i" = "If {asset} was deliberately republished, update its pin here, ci_fetch_models.R, and MODELS.md."))
  }
  loader(dest)
}
.XG_V7_MD5   <- "25cba9f4"
.XGOT_V5_MD5 <- "27080691"
xg_model    <- if (exists("xg_model_override")) xg_model_override else .load_pinned_epv_asset("xg_model_v7_nobc", .XG_V7_MD5, load_xg_model)
xpass_model <- load_xpass_model()
xgot_model  <- if (exists("xgot_model_override")) xgot_model_override else .load_pinned_epv_asset("xgot_model_v5_nobc", .XGOT_V5_MD5, load_xgot_model)
# Optional 8-step PossSeqEncoder ONNX fusion (panna#598): resolve/cache once
# before the league-season loop so GHA never re-fetches per season. Gracefully
# NULL (no-op, falls back to base v7_nobc / v5_nobc) if ONNX or Python absent.
poss_seq_xg_dir <- if (isTRUE(USE_POSS_SEQ)) .resolve_poss_seq_dir(task = "xg", download = TRUE) else NULL
poss_seq_xgot_dir <- if (isTRUE(USE_POSS_SEQ) && !is.null(xgot_model)) .resolve_poss_seq_dir(task = "xgot", download = TRUE) else NULL
if (isTRUE(USE_POSS_SEQ)) {
  if (!is.null(poss_seq_xg_dir) && !is.null(.find_onnx_python())) {
    cli_alert_success("PossSeqEncoder ONNX fusion ENABLED (xg={poss_seq_xg_dir})")
  } else {
    cli_alert_info("PossSeqEncoder ONNX fusion unavailable in this environment; using base v7_nobc / v5_nobc")
    poss_seq_xg_dir <- NULL
    poss_seq_xgot_dir <- NULL
  }
}
# Context xG/xGOT models read pre-shot events + each shooter's earlier foot
# shots across all leagues; loaded once and shared by both models, as in 10b.
shot_foot_history <- if (.needs_shot_context(xg_model) || (!is.null(xgot_model) && .needs_shot_context(xgot_model))) {
  .load_shot_foot_history()
} else {
  NULL
}
# xDuel: expected duel/aerial/tackle win prob → "duels won above expected" features
# (replace the *_success ratios in PSR/PSV). NULL until 01b_train_duel_model.R run.
duel_model <- tryCatch(load_duel_model(), error = function(e) {
  msg <- conditionMessage(e)
  # The xDuel WOE features REPLACED the *_success ratios in PSR/PSV, so a missing
  # model silently retrains the displayed ratings without them. Distinguish two
  # cases: a fresh bootstrap (01b not yet run) is legitimate; a production run
  # losing the model (pannamodels publish lag) is not.
  if (nzchar(Sys.getenv("PANNA_DUEL_REQUIRED"))) {
    cli::cli_abort(c(
      "xDuel model required (PANNA_DUEL_REQUIRED set) but not loadable: {msg}",
      "i" = "Publish duel_model.rds to pannamodels, or unset PANNA_DUEL_REQUIRED to bootstrap without duel features."
    ))
  }
  # Bootstrap/dev: loud, never silent — surface as a CI warning too.
  cli::cli_alert_danger("xDuel model UNAVAILABLE — PSR/PSV will train WITHOUT duel-above-expected features: {msg}")
  cat("::warning::xDuel model unavailable — the 5 duel WOE features will be ABSENT from this xMetrics run\n")
  NULL
})

cli_alert_success("Models loaded{if (is.null(xgot_model)) ' (xGOT unavailable — skipping post-shot xG)' else ''}{if (is.null(duel_model)) ' (xDuel unavailable)' else ''}")

# 3. Discover Available Seasons ----

cli_h2("Step 2: Discover Available Seasons")

league_seasons <- list()
for (league in LEAGUES) {
  opta_league <- to_opta_league(league)
  seasons <- tryCatch(list_opta_seasons(league), error = function(e) character(0))
  if (length(seasons) > 0) {
    # Filter to START_SEASON onwards by END YEAR — never a lexical string
    # compare: calendar/tournament labels ("2026", "2018 Russia") sort wrong
    # against "2013-2014" and silently drop valid seasons (panna/CLAUDE.md
    # "Season subsetting"; 01_train uses the same extract_season_end_year path).
    if (exists("START_SEASON") && !is.null(START_SEASON)) {
      floor_yr <- extract_season_end_year(START_SEASON)
      ey <- vapply(seasons, extract_season_end_year, numeric(1))
      seasons <- seasons[!is.na(ey) & ey >= floor_yr]
    }
    if (length(seasons) > 0) {
      league_seasons[[league]] <- seasons
      cli_alert_info("{league} ({opta_league}): {length(seasons)} seasons ({min(seasons)} to {max(seasons)})")
    }
  }
}

# 4. Process Each League-Season ----

cli_h2("Step 3: Process League-Seasons")

all_results <- list()
scored_shot_rows <- list()  # per league-season scored shots, shared with RAPM step 1 (#505)
errors <- list()
duel_woe_failures <- character(0)  # labels where compute_duel_woe() errored (R055)
# Real failures (not "no data") are written here; epv-pipeline.yml's last step
# fails the run when it is non-empty, after the xMetrics were published
# around them (review R057, Pete 2026-10-12).
.partial_marker <- file.path("data-raw", "cache", "epv", ".partial_publish_failures")
dir.create(dirname(.partial_marker), recursive = TRUE, showWarnings = FALSE)
unlink(.partial_marker)

for (league in names(league_seasons)) {
  opta_league <- to_opta_league(league)

  for (season in league_seasons[[league]]) {
    label <- paste(league, season)
    cli_alert_info("Processing {label}...")

    tryCatch({
      # 4a. Load match events
      events <- load_opta_match_events(league, season = season, source = "local")
      lineups <- load_opta_lineups(league, season = season, source = "local")

      if (nrow(events) < 100) {
        cli_alert_warning("  Skipping {label}: too few events ({nrow(events)})")
        next
      }

      # 4b. Convert to SPADL (cache to avoid re-conversion)
      spadl_cache <- file.path(CACHE_DIR, sprintf("spadl_%s_%s.rds", league, season))
      spadl <- NULL
      if (file.exists(spadl_cache)) {
        spadl <- readRDS(spadl_cache)
        # R056: a cache built before new matches were scraped silently drops
        # them. Rebuild when the events carry matches the cache has never seen.
        # Only matches with a named player event count: convert_opta_to_spadl()
        # drops blank-player_name events, so a marker-only match (types 32/34)
        # never reaches SPADL and would otherwise force a rebuild every run
        # (5 of 87 local league-seasons, 2026-10-13).
        has_player <- !is.na(events$player_name) & nzchar(events$player_name)
        missing_matches <- setdiff(unique(events$match_id[has_player]), unique(spadl$match_id))
        if (length(missing_matches) > 0) {
          message(sprintf("  Cached SPADL for %s is STALE: %d match(es) in events are absent from it - rebuilding",
                          label, length(missing_matches)))
          spadl <- NULL
        } else {
          cli_alert_info("  Loaded cached SPADL ({format(nrow(spadl), big.mark=',')} actions)")
        }
      }
      if (is.null(spadl)) {
        spadl <- convert_opta_to_spadl(events)
        saveRDS(spadl, spadl_cache)
        cli_alert_info("  Converted to SPADL ({format(nrow(spadl), big.mark=',')} actions)")
      }

      # 4c-bis. Shot events, loaded ONCE and used by both xG and xGOT. This load
      # used to sit inside the xGOT block below; xG needs it too, because SPADL
      # cannot supply body part or situation (see add_xg_to_spadl()).
      shot_ev <- tryCatch(
        load_opta_shot_events(league, season = season, source = "local"),
        error = function(e) {
          cli_alert_warning("  shot_events failed to load for {label}: {e$message}")
          NULL
        }
      )

      # 4c/4d. Flag penalties and score xG through score_spadl_shots(), the one
      # path shared with Opta RAPM step 1 (issue #505). shot_lookup carries
      # body_part + situation: without it every header scores as a foot shot
      # (+6.3% on total xG) and every set piece as open play (-4.7%). `events`
      # carries qualifier 263 (Opta's direct-corner tag) for the panna#277
      # override; xGOT below gets it too, so the two overrides flag the same
      # shots.
      xg_lk_cols <- intersect(c("match_id", "event_id", "body_part", "situation"),
                              names(shot_ev))
      xg_lookup <- if (!is.null(shot_ev) &&
                       all(c("match_id", "event_id") %in% xg_lk_cols)) {
        as.data.frame(shot_ev)[, xg_lk_cols]
      } else {
        NULL
      }
      spadl <- score_spadl_shots(spadl, events, xg_model, season = season,
                                 shot_lookup = xg_lookup,
                                 foot_history = shot_foot_history)
      if (!is.null(poss_seq_xg_dir)) {
        spadl <- add_poss_seq_fusion_to_spadl(
          spadl, events, shot_lookup = xg_lookup, task = "xg",
          model_dir = poss_seq_xg_dir, foot_history = shot_foot_history,
          replace = TRUE
        )
      }

      # Publish this league-season's scored shots for RAPM step 1, keyed on the
      # events, shot lookup and xG model they were scored from.
      scored_shot_rows[[label]] <- scored_shots_rows(
        spadl, league, season, scored_shots_key(events, xg_model, xg_lookup))

      # 4d-bis. Add xGOT (post-shot xG) to on-target shots. Goal-mouth coords
      # come from shot_events (backfilled, locale-safe); joined onto SPADL by
      # original_event_id inside add_xgot_to_spadl. Skips cleanly if the model
      # or the goalmouth columns aren't available yet.
      if (!is.null(xgot_model)) {
        req_cols <- c("match_id", "event_id", "type_id", "goalmouth_y", "goalmouth_z")
        if (!is.null(shot_ev) && all(req_cols %in% names(shot_ev))) {
          # Pass `situation` AND `body_part` (when present) — add_xgot_to_spadl
          # needs both to match training features. SPADL's own bodypart says
          # "foot" for every shot, so without body_part here xGOT scores every
          # header as a foot shot, the same skew that cost xG +6.30%.
          lk_cols <- c(req_cols, intersect(c("situation", "is_blocked", "body_part"),
                                           names(shot_ev)))
          xgot_lk <- as.data.frame(shot_ev)[, lk_cols]
          spadl <- add_xgot_to_spadl(spadl, xgot_model,
                                     xgot_lk,
                                     season = season, events = events,
                                     foot_history = shot_foot_history)
          if (!is.null(poss_seq_xgot_dir)) {
            spadl <- add_poss_seq_fusion_to_spadl(
              spadl, events, shot_lookup = xgot_lk, task = "xgot",
              model_dir = poss_seq_xgot_dir, foot_history = shot_foot_history,
              replace = TRUE
            )
          }
        } else if (!is.null(shot_ev)) {
          cli_alert_warning("  Skipping xGOT for {label}: shot_events lack goalmouth coords (run backfill + re-upload)")
        }
      }

      # 4e. Add xPass to passes
      spadl <- add_xpass_to_spadl(spadl, xpass_model)

      # 4f. Derive xA
      spadl <- derive_xa(spadl)

      # 4g. Add possession chain data
      spadl <- create_possession_chains(spadl)
      chain_outcomes <- classify_chain_outcomes(spadl)
      spadl <- label_actions_with_outcomes(spadl, chain_outcomes)

      # 4i. Aggregate to player level
      player_metrics <- aggregate_player_xmetrics(spadl, lineups, min_minutes = MIN_MINUTES)
      player_metrics$league <- league
      player_metrics$season <- season

      # 4j. Save season-level as parquet (existing consumers: ratings/blog/compare)
      output_dir <- file.path(opta_data_dir(), "xmetrics", opta_league)
      dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
      output_file <- file.path(output_dir, paste0(season, ".parquet"))
      arrow::write_parquet(player_metrics, output_file)

      # 4j-ii. Per-match xmetrics (by_match) — one row per player-match — for the
      # skills-model xG join (puts xg/npxg + finishing over-performance into
      # match_stats). Separate artifact; leaves the season-level product above
      # untouched.
      player_metrics_bymatch <- aggregate_player_xmetrics(
        spadl, lineups, min_minutes = MIN_MINUTES, by_match = TRUE)
      player_metrics_bymatch$league <- league
      player_metrics_bymatch$season <- season

      # 4j-iii. Duels/aerials/tackles won above expected (xDuel). Computed from
      # RAW events (both contest participants survive, unlike post-merge SPADL),
      # joined per (player_id, match_id), divided by that row's minutes. These
      # per-90 above-expected counts replace the *_success ratios in PSR/PSV.
      if (!is.null(duel_model)) {
        # Five contests (R/duel_model.R): aerial_win, aerial_poss, takeon (attacker),
        # tackle_poss, containment (defender). Each -> a per-90 above-expected count.
        .duel_woe_cols <- c("aerial_woe", "aerial_poss_woe", "takeon_woe",
                            "tackle_poss_woe", "containment_woe")
        .attach_duel_woe <- function(pm, by_match) {
          woe <- tryCatch(compute_duel_woe(events, duel_model, by_match = by_match),
                          error = function(e) {
                            # A real compute error (the model loaded, this league threw) is
                            # concerning — loud + CI-visible. A benign empty league (no error,
                            # nrow 0) falls through silently below, which is correct.
                            cli_alert_danger("  duel WOE FAILED for {label} — duel columns left NA: {e$message}")
                            cat(sprintf("::warning::duel WOE compute failed for %s\n", label))
                            duel_woe_failures <<- c(duel_woe_failures, label)
                            NULL
                          })
          if (is.null(woe)) {
            # R055: a compute error must not look like "no duel edge" (0). Leave NA.
            for (p90 in paste0(.duel_woe_cols, "_per90")) pm[[p90]] <- NA_real_
            return(pm)
          }
          if (nrow(woe) == 0) {
            for (p90 in paste0(.duel_woe_cols, "_per90")) pm[[p90]] <- 0
            return(pm)
          }
          key <- intersect(c("player_id", "team_id", "match_id"), names(woe))
          have <- intersect(.duel_woe_cols, names(woe))
          dt <- data.table::as.data.table(pm)
          dt <- woe[, c(key, have), with = FALSE][dt, on = key]
          for (wc in .duel_woe_cols) {
            p90 <- paste0(wc, "_per90")
            base <- if (wc %in% names(dt)) dt[[wc]] else rep(NA_real_, nrow(dt))
            val <- data.table::fifelse(!is.na(base) & dt$minutes > 0,
                                       round(base / dt$minutes * 90, 3), 0)
            val[is.na(val)] <- 0
            data.table::set(dt, j = p90, value = val)
            if (wc %in% names(dt)) data.table::set(dt, which(is.na(dt[[wc]])), wc, 0)
          }
          as.data.frame(dt)
        }
        player_metrics_bymatch <- .attach_duel_woe(player_metrics_bymatch, by_match = TRUE)
        player_metrics      <- .attach_duel_woe(player_metrics,      by_match = FALSE)
        arrow::write_parquet(player_metrics, output_file)  # rewrite season-level with WOE
      }

      bymatch_dir <- file.path(opta_data_dir(), "xmetrics_bymatch", opta_league)
      dir.create(bymatch_dir, recursive = TRUE, showWarnings = FALSE)
      arrow::write_parquet(player_metrics_bymatch,
                           file.path(bymatch_dir, paste0(season, ".parquet")))

      all_results[[label]] <- player_metrics
      cli_alert_success("  {label}: {nrow(player_metrics)} players ({nrow(player_metrics_bymatch)} player-matches) saved")

    }, error = function(e) {
      errors[[label]] <<- e$message
      cli_alert_warning("  Skipping {label}: {e$message}")
      # A league-season that was never scraped is a skip, not a failure.
      # vb_error_absent: "Opta data not found for {league}" (no local directory).
      no_data <- inherits(e, c("panna_data_not_found", "vb_error_absent")) ||
        grepl("^No data found for|^No .+ data available|^Opta data not found for",
              conditionMessage(e))
      if (!no_data) {
        cat(sprintf("03 xmetrics %s: %s\n", label,
                    gsub("[\r\n]+", " ", conditionMessage(e))),
            file = .partial_marker, append = TRUE)
      }
    })
  }
}

# 4b. Scored-shots table for Opta RAPM step 1 (issue #505) ----
# RAPM step 1 reuses an entry only when its key still matches the events it has
# loaded; see R/scored_shots_cache.R. epv-pipeline.yml publishes this file to
# the predictions-cache release; opta-pipeline.yml downloads it for step 1.
if (isTRUE(WRITE_SCORED_SHOTS) && length(scored_shot_rows) > 0) {
  scored_shots_path <- file.path("data-raw", "cache", "epv", "opta_scored_shots.parquet")
  write_scored_shots(scored_shot_rows, scored_shots_path)
  cli_alert_success("Wrote scored shots for {length(scored_shot_rows)} league-seasons to {scored_shots_path}")
}

# 5. Summary ----

cli_h2("Step 4: Summary")

if (length(all_results) > 0) {
  # rbindlist(fill=TRUE): leagues differ in columns now (gsaa / placement_added
  # are only present where keepers/xGOT exist), so do.call(rbind) errors on
  # mismatched ncol. fill=TRUE unions columns; as.data.frame keeps the
  # downstream data.frame-style indexing below working.
  combined <- as.data.frame(data.table::rbindlist(all_results, fill = TRUE))

  cli_alert_success("Processed {length(all_results)} league-seasons, {nrow(combined)} total player-seasons")

  # Show top xG for current season
  current <- combined[combined$season == max(combined$season) & combined$minutes >= 450, ]
  if (nrow(current) > 0) {
    cat("\nTop 15 Players by xG (latest season, 450+ mins):\n")
    top_xg <- head(current[order(-current$xg), ], 15)
    print(top_xg[, c("player_name", "team_name", "league", "minutes",
                      "goals", "xg", "goals_minus_xg", "xa")])

    cat("\nTop 15 Players by xA (latest season, 450+ mins):\n")
    top_xa <- head(current[order(-current$xa), ], 15)
    print(top_xa[, c("player_name", "team_name", "league", "minutes",
                      "assists", "xa", "key_passes")])

    cat("\nTop 15 xPass Overperformers (latest season, 450+ mins):\n")
    top_xpass <- head(current[order(-current$xpass_overperformance), ], 15)
    print(top_xpass[, c("player_name", "team_name", "league", "minutes",
                         "passes_completed", "sum_xpass", "xpass_overperformance")])
  }
}

if (length(duel_woe_failures) > 0) {
  message(sprintf("xDuel WOE FAILED for %d league-season(s), duel columns left NA: %s",
                  length(duel_woe_failures), paste(duel_woe_failures, collapse = ", ")))
}

if (length(errors) > 0) {
  cat("\nErrors:\n")
  for (nm in names(errors)) {
    cat(sprintf("  %s: %s\n", nm, errors[[nm]]))
  }
}

cli_h1("Complete!")
