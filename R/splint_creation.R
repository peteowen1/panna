# Splint creation functions for panna package
#
# A "splint" is a time segment between substitutions or goals in a match.
# This is the unit of analysis for RAPM models, as the lineup remains
# constant within each splint.


#' Parse shot minute strings
#'
#' Converts shot minute strings like "90+4" into minute and added_time components.
#'
#' @param minute_str Character vector of minute strings (e.g., "45", "90+4", "45+1")
#'
#' @return Data frame with columns: minute (numeric), added_time (numeric)
#' @keywords internal
parse_shot_minute <- function(minute_str) {
  if (is.null(minute_str) || length(minute_str) == 0) {
    return(data.frame(minute = numeric(0), added_time = numeric(0)))
  }

  # Handle already numeric input
  if (is.numeric(minute_str)) {
    return(data.frame(minute = minute_str, added_time = rep(0, length(minute_str))))
  }

  # Vectorized parsing of strings like "90+4" into minute=90, added_time=4
  has_plus <- grepl("\\+", minute_str) & !is.na(minute_str)

  # Extract base minute (everything before +)
  base_minute <- sub("\\+.*", "", minute_str)
  minute <- as.numeric(base_minute)

 # Extract added time (everything after +), default to 0
  added_str <- ifelse(has_plus, sub(".*\\+", "", minute_str), "0")
  added_time <- as.numeric(added_str)
  added_time[is.na(added_time)] <- 0

  data.frame(minute = minute, added_time = added_time)
}


#' Get first-half stoppage from shots data
#'
#' Parses shot minute strings to find max added_time at minute 45.
#'
#' @param shots Data frame with minute column (character, e.g., "45+3")
#'
#' @return Integer, first-half stoppage in minutes (0 if none)
#' @keywords internal
get_first_half_stoppage_from_shots <- function(shots) {
  if (is.null(shots) || nrow(shots) == 0 || !"minute" %in% names(shots)) {
    return(0L)
  }

  parsed <- parse_shot_minute(shots$minute)

  # Find first-half stoppage (minute = 45 with added_time > 0)
  is_first_half_stoppage <- !is.na(parsed$minute) & parsed$minute == 45 &
    !is.na(parsed$added_time) & parsed$added_time > 0

  if (any(is_first_half_stoppage)) {
    return(as.integer(max(parsed$added_time[is_first_half_stoppage], na.rm = TRUE)))
  }

  0L
}


#' Get match end from shots data
#'
#' Uses the last shot to determine match end time.
#'
#' @param shots Data frame with minute column (character, e.g., "90+4")
#' @param first_half_stoppage First half stoppage to offset second half
#'
#' @return Numeric match end minute (effective time)
#' @keywords internal
get_match_end_from_shots <- function(shots, first_half_stoppage = 0L) {
  if (is.null(shots) || nrow(shots) == 0 || !"minute" %in% names(shots)) {
    return(NA_real_)
  }

  parsed <- parse_shot_minute(shots$minute)

  # Calculate effective minutes
  effective <- calculate_effective_minute(parsed$minute, parsed$added_time, first_half_stoppage)

  if (all(is.na(effective))) {
    return(NA_real_)
  }

  max(effective, na.rm = TRUE) + 0.5
}


#' Calculate effective minute including stoppage time
#'
#' Converts minute + added_time into a single continuous time value.
#' Second-half events are offset by first-half stoppage to create continuous time.
#'
#' Examples with 3 mins first-half stoppage:
#' - First half minute 30 -> 30
#' - First half 45+3 -> 48
#' - Second half minute 46 -> 49 (offset by 3)
#' - Second half 90+11 -> 104 (90 + 11 + 3)
#'
#' @param minute Integer vector of base minutes
#' @param added_time Integer vector of added time (can be NA)
#' @param first_half_stoppage Integer, minutes of first-half stoppage (default 0)
#'
#' @return Numeric vector of effective minutes
#' @keywords internal
calculate_effective_minute <- function(minute, added_time, first_half_stoppage = 0L) {
  # Handle NULL/empty inputs
  if (is.null(minute) || length(minute) == 0) {
    return(numeric(0))
  }

  # Coerce added_time NA to 0
  added <- ifelse(is.na(added_time), 0L, as.integer(added_time))

  # Calculate base effective minute
  effective <- minute + added

  # Offset second-half events (minute >= 46) by first-half stoppage
  is_second_half <- minute >= 46
  effective[is_second_half] <- effective[is_second_half] + first_half_stoppage

 effective
}


#' Get first-half stoppage time from events
#'
#' Finds the maximum added_time for events at minute 45.
#'
#' @param events Data frame with minute and optionally added_time columns
#'
#' @return Integer, first-half stoppage in minutes (0 if none)
#' @keywords internal
get_first_half_stoppage <- function(events) {
  if (is.null(events) || nrow(events) == 0) {
    return(0L)
  }

  added_time <- if ("added_time" %in% names(events)) events$added_time else rep(0L, nrow(events))

  # Find first-half stoppage events (minute = 45 with added_time > 0)
  first_half_stoppage <- events$minute == 45 & !is.na(added_time) & added_time > 0

  if (any(first_half_stoppage)) {
    return(as.integer(max(added_time[first_half_stoppage], na.rm = TRUE)))
  }

  0L
}


#' Calculate match end minute from events and/or shots
#'
#' Determines the actual match end time based on the latest event or shot observed.
#' Uses continuous time (second half offset by first-half stoppage).
#' When both events and shots are provided, uses the maximum of both.
#'
#' @param events Data frame with minute and optionally added_time columns
#' @param shots Data frame with minute column (character, e.g., "90+4")
#' @param default_end Default match end if no data (default 91)
#'
#' @return Numeric match end minute
#' @keywords internal
calculate_match_end <- function(events, shots = NULL, default_end = 91,
                                period_end_time = NULL) {
  # If we have a precomputed period-2 end time (from Opta type_id == 30
  # marker), use it directly -- no fudge factor needed.
  if (!is.null(period_end_time) && length(period_end_time) == 1 &&
      !is.na(period_end_time) && period_end_time > 0) {
    return(period_end_time)
  }

  # Get first-half stoppage from both sources, use max
  events_stoppage <- get_first_half_stoppage(events)
  shots_stoppage <- get_first_half_stoppage_from_shots(shots)
  first_half_stoppage <- max(events_stoppage, shots_stoppage)

  # Calculate match end from events. Use last event's effective minute (which
  # already encodes seconds via added_time = second/60 in Opta data); no
  # +0.5 buffer because that creates spurious 0.5-min stoppage-time splints.
  events_end <- NA_real_
  if (!is.null(events) && nrow(events) > 0) {
    added_time <- if ("added_time" %in% names(events)) events$added_time else rep(0L, nrow(events))
    effective_mins <- calculate_effective_minute(events$minute, added_time, first_half_stoppage)
    if (!all(is.na(effective_mins))) {
      events_end <- max(effective_mins, na.rm = TRUE)
    }
  }

  # Calculate match end from shots
  shots_end <- get_match_end_from_shots(shots, first_half_stoppage)

  # Use max of events and shots, or default
  min_end <- 91 + first_half_stoppage
  candidates <- c(events_end, shots_end)
  candidates <- candidates[!is.na(candidates)]

  if (length(candidates) == 0) {
    return(max(default_end, min_end))
  }

  max(min_end, max(candidates))
}


#' Calculate first-half end minute from events and/or shots
#'
#' Determines when first half actually ended based on stoppage time events or shots.
#' Uses full minutes: 45+3 -> first half ends at 48.5
#' Falls back to events only if shots is NULL.
#'
#' @param events Data frame with minute and optionally added_time columns
#' @param shots Data frame with minute column (character, e.g., "45+3")
#' @param default_end Default first-half end if no stoppage data (default 46)
#'
#' @return Numeric first-half end minute
#' @keywords internal
calculate_first_half_end <- function(events, shots = NULL, default_end = 46,
                                     period_end_time = NULL) {
  # If we have a precomputed period-1 end time (Opta type_id == 30 marker
  # for period 1), use it directly -- exact second-level precision, no buffer.
  if (!is.null(period_end_time) && length(period_end_time) == 1 &&
      !is.na(period_end_time) && period_end_time > 0) {
    return(period_end_time)
  }

  # Get first-half stoppage from both sources
  events_stoppage <- get_first_half_stoppage(events)
  shots_stoppage <- get_first_half_stoppage_from_shots(shots)

  # Use max of both (handles NULL/0 gracefully)
  max_stoppage <- max(events_stoppage, shots_stoppage, na.rm = TRUE)

  if (max_stoppage > 0) {
    # Return 45 + stoppage. No +0.5 buffer (it created spurious half-time
    # boundaries that produced 0.5-min splints; second-level precision in
    # period_end_time is the proper fix when available).
    return(45 + max_stoppage)
  }

  default_end
}


#' Extract match events with timing
#'
#' Parses goals, substitutions, and red cards from event data with their minutes.
#'
#' @param events Processed events data frame for a single match
#' @param match_id Match identifier to filter for
#'
#' @return Data frame of events sorted by minute
#' @keywords internal
extract_match_events <- function(events, match_id) {
  # Handle NULL or empty events
 if (is.null(events) || nrow(events) == 0) {
    return(data.frame(
      match_id = character(0),
      minute = numeric(0),
      event_type = character(0),
      is_goal = logical(0),
      is_sub = logical(0),
      is_red_card = logical(0),
      is_home = logical(0)
    ))
  }

  match_events <- events[events$match_id == match_id, , drop = FALSE]
  match_events <- match_events[order(match_events$minute), , drop = FALSE]

  has_red_card_col <- "is_red_card" %in% names(match_events)
  # Handle multiple event type formats (FBref scraper uses lowercase with underscores)
  match_events$is_goal <- match_events$event_type %in% c("goal", "Goal", "penalty_goal", "own_goal")
  match_events$is_sub <- match_events$event_type %in% c("sub_on", "substitution", "Substitution")
  match_events$is_red_card <- if (has_red_card_col) match_events$is_red_card else
    match_events$event_type %in% c("red_card", "Red Card", "yellow_red_card")

  match_events
}


#' Extract substitution times from lineups
#'
#' Uses pre-calculated on_minute from leading space detection in player names.
#' FBref encodes substitutes with leading spaces - subs come on for the player
#' directly above them in the same team.
#'
#' @param lineups Lineups data with on_minute column
#'
#' @return Numeric vector of substitution minutes
#' @keywords internal
extract_sub_events <- function(lineups) {
  if (is.null(lineups) || nrow(lineups) == 0) return(NULL)

  # Check if we have the pre-calculated on_minute column
  if ("on_minute" %in% names(lineups)) {
    # Use pre-calculated times from leading space detection
    # Subs are players with is_starter == FALSE (if available) or on_minute > 0
    if ("is_starter" %in% names(lineups)) {
      subs <- lineups[lineups$is_starter == FALSE, , drop = FALSE]
    } else {
      subs <- lineups[lineups$on_minute > 0, , drop = FALSE]
    }

    if (nrow(subs) == 0) return(NULL)

    sub_times <- unique(subs$on_minute[!is.na(subs$on_minute) & subs$on_minute > 0])
    return(sub_times)
  }


  # Fallback: estimate sub time from minutes played (90 - minutes)

  # This assumes regulation time only - may be inaccurate for extra time
  if ("is_starter" %in% names(lineups) && "minutes" %in% names(lineups)) {
    subs <- lineups[lineups$is_starter == FALSE & lineups$minutes > 0, , drop = FALSE]
    if (nrow(subs) > 0) {
      minutes_played <- as.numeric(subs$minutes)
      # Validate: minutes played should be <= 90 for regulation time
      if (any(minutes_played > 90, na.rm = TRUE)) {
        cli::cli_warn("Sub minutes > 90 detected; sub times may be inaccurate for extra time matches")
      }
      # Estimate on-time as (90 - minutes played), clamped to [0, 90]
      sub_times <- pmax(0, pmin(90, 90 - minutes_played))
      sub_times <- unique(sub_times[!is.na(sub_times) & sub_times > 0])
      if (length(sub_times) > 0) {
        return(sub_times)
      }
    }
  }

  NULL
}


#' Create splints for all matches
#'
#' Generates splint data for an entire dataset.
#' Uses data.table for fast pre-splitting by match_id.
#'
#' @param processed_data List of processed data from create_opta_processed_data
#' @param include_goals Whether to create splints at goal times
#' @param verbose Print progress messages
#' @param chunk_by Chunking strategy for memory efficiency. `"league"` (default)
#'   processes matches grouped by league to reduce peak memory usage.
#'   `"none"` processes all matches at once (original behaviour).
#' @param min_splint_duration Minimum splint duration in minutes (default 5).
#'   Soft boundaries (subs/goals/red cards) within this window of the most
#'   recently kept boundary are merged. Hard boundaries (kickoff, halftime,
#'   full-time) are always kept. Set to 0 to disable merging entirely.
#'
#' @return List with combined splint data
#' @family rapm
#' @export
create_all_splints <- function(processed_data, include_goals = TRUE, verbose = TRUE,
                                chunk_by = c("league", "none"),
                                min_splint_duration = 5) {
  chunk_by <- match.arg(chunk_by)

  # --- Chunked processing by league ---
  if (chunk_by == "league" && "league" %in% names(processed_data$results)) {
    # A match with NA league can never match `league == lg`, so it would be
    # silently dropped from every chunk. Fail loudly instead.
    n_na_league <- sum(is.na(processed_data$results$league))
    if (n_na_league > 0) {
      cli::cli_abort(c(
        "{n_na_league} match{?es} with NA league cannot be chunked by league.",
        "i" = "Fix the league column or use {.code chunk_by = \"none\"}."
      ))
    }
    leagues <- unique(processed_data$results$league)
    n_matches_total <- length(unique(processed_data$results$match_id))

    if (verbose) {
      message(sprintf("Creating splints for %d matches across %d leagues (chunked by league)",
                      n_matches_total, length(leagues)))
    }

    all_chunks <- vector("list", length(leagues))

    for (li in seq_along(leagues)) {
      lg <- leagues[li]
      if (verbose) message(sprintf("  League %d/%d: %s", li, length(leagues), lg))

      # Filter to this league's matches
      league_match_ids <- processed_data$results$match_id[processed_data$results$league == lg]
      chunk_data <- list(
        lineups = processed_data$lineups[processed_data$lineups$match_id %in% league_match_ids, , drop = FALSE],
        shooting = processed_data$shooting[processed_data$shooting$match_id %in% league_match_ids, , drop = FALSE],
        results = processed_data$results[processed_data$results$match_id %in% league_match_ids, , drop = FALSE],
        events = if (!is.null(processed_data$events))
          processed_data$events[processed_data$events$match_id %in% league_match_ids, , drop = FALSE] else NULL,
        stats_summary = if (!is.null(processed_data$stats_summary))
          processed_data$stats_summary[processed_data$stats_summary$match_id %in% league_match_ids, , drop = FALSE] else NULL
      )

      # Process this chunk using the non-chunked path
      all_chunks[[li]] <- create_all_splints(chunk_data, include_goals = include_goals,
                                              min_splint_duration = min_splint_duration,
                                              verbose = FALSE, chunk_by = "none")
      gc(verbose = FALSE)
    }

    # Combine all league chunks
    if (verbose) message("  Combining league results...")
    combined <- list(
      splints = data.table::rbindlist(lapply(all_chunks, `[[`, "splints"), fill = TRUE, use.names = TRUE),
      players = data.table::rbindlist(lapply(all_chunks, `[[`, "players"), fill = TRUE, use.names = TRUE),
      match_info = data.table::rbindlist(lapply(all_chunks, `[[`, "match_info"), fill = TRUE, use.names = TRUE)
    )
    rm(all_chunks); gc(verbose = FALSE)

    # Convert to data.frame for consistency
    combined$splints <- as.data.frame(combined$splints)
    combined$players <- as.data.frame(combined$players)
    combined$match_info <- as.data.frame(combined$match_info)

    if (verbose) {
      message(sprintf("Created %d splints from %d matches",
                      nrow(combined$splints), n_matches_total))
    }

    return(combined)
  }

  # --- Non-chunked path (chunk_by = "none" or no league column) ---
  match_ids <- unique(processed_data$results$match_id)
  n_matches <- length(match_ids)

  if (verbose) {
    message(sprintf("Creating splints for %d matches", n_matches))
    message("  Pre-splitting data by match_id...")
  }

  # Pre-split data by match_id for O(1) lookup (HUGE speedup)
  # Convert to data.table and split
  dt_lineups <- data.table::as.data.table(processed_data$lineups)
  dt_shooting <- data.table::as.data.table(processed_data$shooting)
  dt_results <- data.table::as.data.table(processed_data$results)

  # Create named lists for O(1) lookup by match_id
  # Use base R split with the match_id column as factor
  lineups_by_match <- split(dt_lineups, dt_lineups$match_id)
  shooting_by_match <- split(dt_shooting, dt_shooting$match_id)
  results_by_match <- split(dt_results, dt_results$match_id)

  # Free the original dt objects now that we have the split lists

  rm(dt_lineups, dt_shooting, dt_results)
  gc(verbose = FALSE)

  # Events may be NULL
  events_by_match <- NULL
  if (!is.null(processed_data$events) && nrow(processed_data$events) > 0) {
    dt_events <- data.table::as.data.table(processed_data$events)
    events_by_match <- split(dt_events, dt_events$match_id)
    rm(dt_events)
    gc(verbose = FALSE)
  }

  # Stats summary for red cards (crd_r column)
  stats_by_match <- NULL
  if (!is.null(processed_data$stats_summary) && nrow(processed_data$stats_summary) > 0) {
    dt_stats <- data.table::as.data.table(processed_data$stats_summary)

    # Add match_id if not present (join via match_url)
    if (!"match_id" %in% names(dt_stats) && "match_url" %in% names(dt_stats)) {
      # Need dt_results for the join -- reconstruct from results_by_match
      dt_results_tmp <- data.table::rbindlist(results_by_match, use.names = TRUE)
      match_id_lookup <- unique(dt_results_tmp[, c("match_url", "match_id"), with = FALSE])
      dt_stats <- match_id_lookup[dt_stats, on = "match_url"]
      rm(dt_results_tmp, match_id_lookup)
    }

    # Only keep rows with red cards to save memory
    if ("crd_r" %in% names(dt_stats) && "match_id" %in% names(dt_stats)) {
      # Use explicit column reference and convert to numeric (may be character from FBref)
      crd_r_vals <- as.numeric(dt_stats[["crd_r"]])
      red_card_rows <- which(!is.na(crd_r_vals) & crd_r_vals > 0)
      if (length(red_card_rows) > 0) {
        # Use [i, ] with comma to ensure row selection (not column selection)
        dt_stats <- dt_stats[red_card_rows, ]
        stats_by_match <- split(dt_stats, dt_stats$match_id)
      }
    }
    rm(dt_stats)
  }

  if (verbose) {
    message("  Processing matches...")
  }

  # Pre-allocate lists for results
  all_splints <- vector("list", n_matches)
  all_players <- vector("list", n_matches)
  all_match_info <- vector("list", n_matches)

  # Progress tracking
  last_pct <- 0
  failed_match_ids <- character(0)

  for (i in seq_along(match_ids)) {
    mid <- match_ids[i]

    # Progress update every 10%
    if (verbose) {
      pct <- floor(i / n_matches * 10) * 10
      if (pct > last_pct) {
        message(sprintf("  %d%% (%d/%d matches)", pct, i, n_matches))
        last_pct <- pct
      }
    }

    tryCatch({
      # O(1) lookup instead of filtering full tables
      # Convert to data.frame -- create_match_splints_fast uses [, , drop = FALSE]
      # which has different semantics in data.table
      match_lineups <- as.data.frame(lineups_by_match[[mid]])
      match_shooting <- as.data.frame(shooting_by_match[[mid]])
      match_results <- as.data.frame(results_by_match[[mid]])
      match_events <- if (!is.null(events_by_match)) as.data.frame(events_by_match[[mid]]) else NULL
      match_stats <- if (!is.null(stats_by_match)) as.data.frame(stats_by_match[[mid]]) else NULL

      result <- create_match_splints_fast(
        match_id = mid,
        events = match_events,
        lineups = match_lineups,
        shooting = match_shooting,
        results = match_results,
        stats = match_stats,
        include_goals = include_goals,
        min_splint_duration = min_splint_duration
      )

      all_splints[[i]] <- result$splints
      all_players[[i]] <- result$players
      all_match_info[[i]] <- result$match_info

    }, error = function(e) {
      message(sprintf("Failed to create splints for match %s: %s", mid, conditionMessage(e)))
      failed_match_ids <<- c(failed_match_ids, as.character(mid))
    })

    # Periodic GC to keep memory in check on large runs
    if (i %% 5000 == 0) gc(verbose = FALSE)
  }

  # A few bad matches are tolerated (and listed above); a systematic failure is
  # not. 03_splint_creation.R calls this once per league, so the 0.5% share
  # alone would abort a <200-match cup on a single bad match: also require
  # more than max_fail_n failures.
  max_fail_frac <- 0.005
  max_fail_n <- 2L
  if (length(failed_match_ids) > 0) {
    message(sprintf("Splint creation failed for %d of %d matches: %s",
                    length(failed_match_ids), n_matches,
                    paste(utils::head(failed_match_ids, 20), collapse = ", ")))
    if (length(failed_match_ids) > max_fail_n &&
        length(failed_match_ids) / n_matches > max_fail_frac) {
      cli::cli_abort(
        "Splint creation failed for {length(failed_match_ids)} of {n_matches} matches (> {max_fail_frac * 100}%)."
      )
    }
  }

  if (verbose) {
    message("  Combining results...")
  }

  # Free the split lists before rbindlist to reduce peak memory
  rm(lineups_by_match, shooting_by_match, results_by_match, events_by_match, stats_by_match)
  gc(verbose = FALSE)

  # Fast row-binding with data.table::rbindlist
  combined <- list(
    splints = data.table::rbindlist(all_splints[!sapply(all_splints, is.null)], fill = TRUE),
    players = data.table::rbindlist(all_players[!sapply(all_players, is.null)], fill = TRUE),
    match_info = data.table::rbindlist(all_match_info[!sapply(all_match_info, is.null)], fill = TRUE)
  )

  # Convert to data.frame and add splint_id
  combined$splints <- as.data.frame(combined$splints)
  combined$players <- as.data.frame(combined$players)
  combined$match_info <- as.data.frame(combined$match_info)

  # Validate splint durations are positive
  if (nrow(combined$splints) > 0 && "duration" %in% names(combined$splints)) {
    bad_splints <- which(combined$splints$duration <= 0)
    if (length(bad_splints) > 0) {
      cli::cli_warn(c(
        "Found {length(bad_splints)} splint{?s} with non-positive duration.",
        "i" = "Removing invalid splints. Check event data for negative minutes."
      ))
      combined$splints <- combined$splints[-bad_splints, , drop = FALSE]
    }
  }

  # Add splint_id (vectorized)
  if (nrow(combined$splints) > 0) {
    combined$splints$splint_id <- paste(combined$splints$match_id,
                                         combined$splints$splint_num, sep = "_")
  }
  if (nrow(combined$players) > 0) {
    combined$players$splint_id <- paste(combined$players$match_id,
                                         combined$players$splint_num, sep = "_")
  }

  if (verbose) {
    message(sprintf("Created %d splints from %d matches",
                    nrow(combined$splints), n_matches))
  }

  combined
}


#' Create splints for a single match (fast version)
#'
#' Optimized version that takes pre-filtered data for a single match.
#' Derives goal times from shooting data if events are not available.
#' Derives red card times from stats_summary if available.
#'
#' @param match_id Match identifier
#' @param events Pre-filtered events for this match
#' @param lineups Pre-filtered lineups for this match
#' @param shooting Pre-filtered shooting for this match
#' @param results Pre-filtered results for this match
#' @param stats Pre-filtered stats_summary for this match (for red cards)
#' @param include_goals Whether to create splints at goal times
#'
#' @return List with splint data for the match
#' @keywords internal
create_match_splints_fast <- function(match_id, events, lineups, shooting, results,
                                       stats = NULL, include_goals = TRUE,
                                       min_splint_duration = 5) {
  current_match_id <- match_id

  # Get match info
  info_cols <- c("match_id", "season", "home_team", "away_team")
  if (!is.null(results) && "league" %in% names(results)) info_cols <- c(info_cols, "league")
  if (!is.null(results) && "season_end_year" %in% names(results)) info_cols <- c(info_cols, "season_end_year")
  if (!is.null(results) && "country" %in% names(results)) info_cols <- c(info_cols, "country")
  # Period ends travel with match_info so value-stream cuts can use the same
  # continuous clock as the splints (R009).
  info_cols <- c(info_cols, intersect(c("first_half_end_time", "match_end_time"), names(results)))

  match_info <- if (!is.null(results) && nrow(results) > 0) {
    results[1, intersect(info_cols, names(results)), drop = FALSE]
  } else {
    data.frame(match_id = current_match_id)
  }

  home_team <- if (!is.null(results) && nrow(results) > 0) results$home_team[1] else NULL
  away_team <- if (!is.null(results) && nrow(results) > 0) results$away_team[1] else NULL

  # Pull precomputed period-end times from results if present
  # (set by 01_load_opta_data.R from Opta's type_id == 30 markers).
  # These give exact second-level period boundaries; without them
  # we fall back to last-event time with no buffer.
  fh_end_override <- if (!is.null(results) && nrow(results) > 0 &&
                          "first_half_end_time" %in% names(results)) {
    val <- results$first_half_end_time[1]
    if (!is.na(val) && val > 0) val else NULL
  } else NULL
  match_end_override <- if (!is.null(results) && nrow(results) > 0 &&
                            "match_end_time" %in% names(results)) {
    val <- results$match_end_time[1]
    if (!is.na(val) && val > 0) val else NULL
  } else NULL

  # One continuous match clock (review R009): Opta restarts the second half at
  # 45 even after ten minutes of first-half stoppage. Shift period-2 (and
  # extra-time) shots and events by the real first-half length so they cannot
  # share splints with first-half stoppage. Player on/off times arrive already
  # converted (extract_player_timing_from_events), as does match_end_time.
  if (!is.null(fh_end_override)) {
    sh_end_raw <- if (!is.null(match_end_override)) match_end_override - fh_end_override + 45 else NA_real_
    if (!is.null(shooting) && nrow(shooting) > 0 &&
        all(c("time_min", "period_id") %in% names(shooting))) {
      shooting$minute <- .continuous_minute(shooting$time_min, shooting$period_id,
                                            fh_end_override, sh_end_raw)
    }
    if (!is.null(events) && nrow(events) > 0 && "period_id" %in% names(events)) {
      added <- if ("added_time" %in% names(events)) ifelse(is.na(events$added_time), 0, events$added_time) else 0
      events$minute <- .continuous_minute(events$minute + added, events$period_id,
                                          fh_end_override, sh_end_raw)
      events$added_time <- 0
    }
  }


  # Derive goal times from shooting data if events are NULL/empty
  goal_times <- NULL
  goal_is_home <- NULL
  if (include_goals && !is.null(shooting) && nrow(shooting) > 0) {
    goals <- shooting[shooting$is_goal == TRUE & !is.na(shooting$is_goal), , drop = FALSE]
    if (nrow(goals) > 0) {
      goal_times <- goals$minute[!is.na(goals$minute)]
      # Determine if home team scored
      if (!is.null(home_team) && "team" %in% names(goals)) {
        goal_is_home <- goals$team[!is.na(goals$minute)] == home_team
      }
    }
  }

  # Get sub times from lineups using pre-calculated on_minute
  # (from leading space detection in 01_load_pannadata.R)
  sub_times <- extract_sub_events(lineups)

  # Derive red card times - use off_minute from lineups if available (more accurate for subs)
  # For a sub who came on at 45 and got red card after 25 mins, off_minute = 70 (correct)
  # Using raw minutes would incorrectly give 25
  red_card_times <- NULL
  red_card_is_home <- NULL

  # Prefer lineups with pre-calculated off_minute (handles subs correctly)
  if (!is.null(lineups) && nrow(lineups) > 0 && "crd_r" %in% names(lineups)) {
    # Convert crd_r to numeric (may be character from FBref)
    crd_r_num <- as.numeric(lineups$crd_r)
    red_card_idx <- which(!is.na(crd_r_num) & crd_r_num > 0)
    if (length(red_card_idx) > 0) {
      red_cards <- lineups[red_card_idx, , drop = FALSE]
      # Use off_minute if available (accurate for subs), else fall back to minutes
      if ("off_minute" %in% names(red_cards)) {
        red_card_times <- red_cards$off_minute
      } else if ("minutes" %in% names(red_cards)) {
        red_card_times <- as.numeric(red_cards$minutes)
      }
      red_card_times <- red_card_times[!is.na(red_card_times) & red_card_times > 0]
      # Determine if home team got red card
      if (!is.null(home_team) && "team" %in% names(red_cards) && length(red_card_times) > 0) {
        red_card_is_home <- red_cards$team == home_team
        if ("off_minute" %in% names(red_cards)) {
          red_card_is_home <- red_card_is_home[!is.na(red_cards$off_minute) & red_cards$off_minute > 0]
        }
      }
    }
  } else if (!is.null(stats) && nrow(stats) > 0 && "crd_r" %in% names(stats)) {
    # Fallback to stats if lineups doesn't have crd_r
    crd_r_num <- as.numeric(stats$crd_r)
    red_card_idx <- which(!is.na(crd_r_num) & crd_r_num > 0)
    if (length(red_card_idx) > 0 && "min" %in% names(stats)) {
      red_cards <- stats[red_card_idx, , drop = FALSE]
      red_card_times <- as.numeric(red_cards$min)
      red_card_times <- red_card_times[!is.na(red_card_times) & red_card_times > 0]
      if (!is.null(home_team) && "team" %in% names(red_cards) && length(red_card_times) > 0) {
        red_card_is_home <- red_cards$team == home_team
      }
    }
  }

  # Create splint boundaries with derived goal/sub/red card times
  # Pass shooting data for more accurate match end timing
  boundaries <- create_splint_boundaries_fast(
    events = events,
    shots = shooting,
    include_goals = include_goals,
    goal_times = goal_times,
    goal_is_home = goal_is_home,
    sub_times = sub_times,
    red_card_times = red_card_times,
    red_card_is_home = red_card_is_home,
    match_end_override = match_end_override,
    first_half_end_override = fh_end_override,
    min_splint_duration = min_splint_duration
  )
  boundaries$match_id <- current_match_id

  # Add league/season to boundaries
  if (!is.null(results) && nrow(results) > 0) {
    if ("league" %in% names(results)) boundaries$league <- results$league[1]
    if ("season_end_year" %in% names(results)) boundaries$season_end_year <- results$season_end_year[1]
    if ("country" %in% names(results)) boundaries$country <- results$country[1]
  }

  # Assign players (lineups already filtered)
  players <- assign_players_to_splints_fast(boundaries, lineups, current_match_id)

  # Calculate xG (shooting already filtered)
  xg_data <- calculate_splint_npxgd_fast(boundaries, shooting, home_team, away_team)

  # Combine
  splints <- data.table::as.data.table(xg_data[, c("splint_num", "npxg_home", "npxg_away", "npxgd", "npxgd_per_90")])[boundaries, on = "splint_num"]
  data.table::setDF(splints)

  list(
    match_id = current_match_id,
    match_info = match_info,
    splints = splints,
    players = players
  )
}


#' Create splint boundaries (fast version)
#'
#' @param events Event data (may be NULL)
#' @param shots Shots data with minute column (may be NULL)
#' @param include_goals Whether to include goal boundaries
#' @param include_halftime Whether to include halftime boundary
#' @param goal_times Numeric vector of goal minutes (derived from shooting)
#' @param goal_is_home Logical vector indicating if each goal was by home team
#' @param sub_times Numeric vector of substitution minutes (derived from lineups)
#' @param red_card_times Numeric vector of red card minutes (derived from stats)
#' @param red_card_is_home Logical vector indicating if each red card was for home team
#' @keywords internal
create_splint_boundaries_fast <- function(events, shots = NULL, include_goals = TRUE, include_halftime = TRUE,
                                           goal_times = NULL, goal_is_home = NULL, sub_times = NULL,
                                           red_card_times = NULL, red_card_is_home = NULL,
                                           match_end_override = NULL,
                                           first_half_end_override = NULL,
                                           min_splint_duration = 5) {
  # Calculate match end using both events and shots (falls back gracefully).
  # When period_end_time overrides are provided (from Opta type_id==30 markers),
  # use them directly with no +0.5 buffer.
  match_end <- calculate_match_end(events, shots = shots, default_end = 91,
                                   period_end_time = match_end_override)
  first_half_end <- calculate_first_half_end(events, shots = shots, default_end = 46,
                                             period_end_time = first_half_end_override)

  # Hard boundaries (always kept regardless of merge logic): kickoff, halftime,
  # full-time. Soft boundaries (subs, goals, reds) may be merged into a nearby
  # hard or soft boundary if within min_splint_duration.
  hard_boundaries <- c(0, match_end)
  if (include_halftime) hard_boundaries <- c(hard_boundaries, first_half_end)

  boundaries <- hard_boundaries

  goal_events <- NULL
  red_card_events <- NULL
  # Track whether the events stream contributed sub boundaries; if so we
  # skip the lineups-derived sub_times fallback below to avoid creating
  # duplicate near-boundaries (events have second precision via added_time;
  # lineups have only minute precision, so identical subs would otherwise
  # appear at e.g. both 67.42 and 67.00 -> spurious 25-second splints).
  event_subs_present <- FALSE

  # First try to get events from the events data frame
  if (!is.null(events) && nrow(events) > 0) {
    # Build per-row sub-minute precision time. For Opta data
    # `prepare_opta_events_for_splints` packs second/60 into added_time,
    # so minute + added_time recovers the exact event time.
    added_safe <- if ("added_time" %in% names(events)) {
      ifelse(is.na(events$added_time), 0, events$added_time)
    } else {
      rep(0, nrow(events))
    }
    event_time <- events$minute + added_safe

    # Substitutions from events (handle multiple event type formats)
    if ("is_sub" %in% names(events) || "event_type" %in% names(events)) {
      is_sub <- if ("is_sub" %in% names(events)) events$is_sub else
        events$event_type %in% c("sub_on", "substitution", "Substitution")
      event_sub_times <- event_time[is_sub & !is.na(is_sub)]
      if (length(event_sub_times) > 0) {
        boundaries <- c(boundaries, event_sub_times)
        event_subs_present <- TRUE
      }
    }

    # Goals from events (handle multiple event type formats)
    if (include_goals) {
      is_goal <- if ("is_goal" %in% names(events)) events$is_goal else
        events$event_type %in% c("goal", "Goal", "penalty_goal", "own_goal")
      goal_mask <- is_goal & !is.na(is_goal)
      if (any(goal_mask)) {
        goal_events <- data.frame(
          minute  = event_time[goal_mask],
          is_home = events$is_home[goal_mask]
        )
        boundaries <- c(boundaries, goal_events$minute)
      }
    }

    # Red cards from events (handle multiple event type formats)
    is_red <- if ("is_red_card" %in% names(events)) events$is_red_card else
      if ("event_type" %in% names(events))
        events$event_type %in% c("red_card", "Red Card", "yellow_red_card") else
        rep(FALSE, nrow(events))
    red_mask <- is_red & !is.na(is_red)
    if (any(red_mask)) {
      red_card_events <- data.frame(
        minute  = event_time[red_mask],
        is_home = events$is_home[red_mask]
      )
      boundaries <- c(boundaries, red_card_events$minute)
    }
  }

  # Use derived goal times if events didn't provide them
  if (include_goals && is.null(goal_events) && !is.null(goal_times) && length(goal_times) > 0) {
    boundaries <- c(boundaries, goal_times)
    # Create goal_events structure for counting
    goal_events <- data.frame(
      minute = goal_times,
      is_home = if (!is.null(goal_is_home)) goal_is_home else rep(NA, length(goal_times))
    )
  }

  # Use derived sub times only if events didn't already provide them.
  # Lineups have minute-precision; events have second-precision, so when
  # both sources fire the lineup version creates duplicate near-boundaries.
  if (!event_subs_present && !is.null(sub_times) && length(sub_times) > 0) {
    boundaries <- c(boundaries, sub_times)
  }

  # Use derived red card times if events didn't provide them
  if (is.null(red_card_events) && !is.null(red_card_times) && length(red_card_times) > 0) {
    boundaries <- c(boundaries, red_card_times)
    # Create red_card_events structure for counting
    red_card_events <- data.frame(
      minute = red_card_times,
      is_home = if (!is.null(red_card_is_home)) red_card_is_home else rep(NA, length(red_card_times))
    )
  }

  boundaries <- sort(unique(boundaries[!is.na(boundaries)]))

  # Merge soft boundaries within min_splint_duration of the most recently kept
  # boundary. Hard boundaries (kickoff, halftime, full-time) are always kept
  # -- even if a sub happened seconds after kickoff, halftime stays as a clean
  # period break. Players whose on/off time falls inside a removed boundary
  # are still credited via fractional shares in assign_players_to_splints_fast.
  if (length(boundaries) > 1 && !is.null(min_splint_duration) && min_splint_duration > 0) {
    hard_tol <- 1e-6  # floating-point tolerance for hard-boundary identity
    is_hard <- vapply(boundaries, function(b) {
      any(abs(b - hard_boundaries) < hard_tol)
    }, logical(1))
    keep <- logical(length(boundaries))
    last_kept <- -Inf
    for (i in seq_along(boundaries)) {
      if (is_hard[i] || (boundaries[i] - last_kept) >= min_splint_duration) {
        keep[i] <- TRUE
        last_kept <- boundaries[i]
      }
    }
    boundaries <- boundaries[keep]
  }

  n_splints <- length(boundaries) - 1

  if (n_splints < 1) {
    return(data.frame(
      splint_num = 1, start_minute = 0, end_minute = 90, duration = 90, avg_min = 45,
      gf_home = 0, ga_home = 0, goals_home = 0, goals_away = 0,
      red_home = 0, red_away = 0, n_players_home = 11, n_players_away = 11
    ))
  }

  goal_counts <- count_events_before(goal_events, boundaries)
  red_counts <- count_events_before(red_card_events, boundaries)

  # Calculate per-splint goals (goals scored IN each splint)
  goals_in_splint <- count_events_in_splint(goal_events, boundaries)

  data.frame(
    splint_num = seq_len(n_splints),
    start_minute = boundaries[-length(boundaries)],
    end_minute = boundaries[-1],
    duration = diff(boundaries),
    avg_min = (boundaries[-length(boundaries)] + boundaries[-1]) / 2,
    gf_home = goal_counts$home,
    ga_home = goal_counts$away,
    goals_home = goals_in_splint$home,
    goals_away = goals_in_splint$away,
    red_home = red_counts$home,
    red_away = red_counts$away,
    n_players_home = pmax(7L, 11L - red_counts$home),
    n_players_away = pmax(7L, 11L - red_counts$away)
  )
}


#' Assign players to splints (fast version)
#' @keywords internal
assign_players_to_splints_fast <- function(boundaries, lineups, match_id) {
  if (is.null(lineups) || nrow(lineups) == 0) {
    return(data.frame(
      match_id = character(0), team = character(0), is_home = logical(0),
      player_name = character(0), player_id = character(0),
      splint_num = integer(0), start_minute = numeric(0), end_minute = numeric(0)
    ))
  }

  # Filter to players who played
  lineups <- lineups[lineups$minutes > 0, , drop = FALSE]
  if (nrow(lineups) == 0) {
    return(data.frame(
      match_id = character(0), team = character(0), is_home = logical(0),
      player_name = character(0), player_id = character(0),
      splint_num = integer(0), start_minute = numeric(0), end_minute = numeric(0)
    ))
  }

  # Use pre-calculated on/off times from leading space detection if available;
  # otherwise fall back to approximation from is_starter + minutes.
  #
  # Requires EVERY row to have non-NA on/off -- a partially populated table
  # would feed NAs into the non-equi join below, silently dropping those
  # players from splint assignment. An upstream parser change that blanked
  # the column for a subset of matches (or all matches) must fall back to
  # the approximation path, not fail silently.
  cols_present <- "on_minute" %in% names(lineups) && "off_minute" %in% names(lineups)
  n_valid_on_off <- if (cols_present) {
    sum(!is.na(lineups$on_minute) & !is.na(lineups$off_minute))
  } else 0L
  has_on_off <- cols_present && n_valid_on_off == nrow(lineups)

  if (has_on_off) {
    on_minute <- lineups$on_minute
    off_minute <- lineups$off_minute
  } else {
    # Fallback: approximate from is_starter and minutes
    is_starter <- if ("is_starter" %in% names(lineups)) lineups$is_starter else TRUE
    match_end <- max(boundaries$end_minute)
    on_minute <- ifelse(is_starter, 0, pmax(0, match_end - lineups$minutes))
    off_minute <- pmin(match_end, on_minute + lineups$minutes)
  }

  # Vectorized assignment using data.table non-equi join.
  # A player is included in a splint if their on/off interval OVERLAPS with
  # the splint window (any overlap, even partial). We then compute `share`
  # = overlap_minutes / splint_duration so the RAPM design matrix can use
  # fractional participation values instead of binary 0/1. This lets us
  # merge short splints together (boundary merge in create_splint_boundaries_fast)
  # without losing any player-minute information -- a player who came on at
  # minute 67:42 inside a merged 65-72 splint gets share = (72-67.7)/(72-65) ~= 0.61.

  # Create data.tables for efficient join
  dt_players <- data.table::data.table(
    player_idx = seq_len(nrow(lineups)),
    team = lineups$team,
    is_home = lineups$is_home,
    player_name = lineups$player_name,
    player_id = lineups$player_id,
    on_minute = on_minute,
    off_minute = off_minute
  )


  dt_splints <- data.table::data.table(
    splint_num = seq_len(nrow(boundaries)),
    splint_start = boundaries$start_minute,
    splint_end   = boundaries$end_minute
  )

  # Overlap condition: on_minute < splint_end AND off_minute > splint_start
  result <- dt_players[dt_splints,
    on = .(on_minute < splint_end, off_minute > splint_start),
    nomatch = NULL,
    allow.cartesian = TRUE,
    .(match_id = match_id,
      team = x.team,
      is_home = x.is_home,
      player_name = x.player_name,
      player_id = x.player_id,
      splint_num = i.splint_num,
      start_minute = i.splint_start,
      end_minute   = i.splint_end,
      player_on    = x.on_minute,
      player_off   = x.off_minute)
  ]

  if (nrow(result) == 0) return(NULL)

  # Fractional share of splint that this player was on the field
  result[, overlap_minutes := pmax(pmin(player_off, end_minute) - pmax(player_on, start_minute), 0)]
  result[, splint_duration := end_minute - start_minute]
  result[, share := ifelse(splint_duration > 0, overlap_minutes / splint_duration, 0)]
  # Drop columns we only needed transiently
  result[, c("player_on", "player_off", "splint_duration") := NULL]

  as.data.frame(result)
}


#' Calculate splint xG (fast version)
#' @keywords internal
calculate_splint_npxgd_fast <- function(boundaries, shooting, home_team, away_team) {
  n_splints <- nrow(boundaries)

  if (is.null(shooting) || nrow(shooting) == 0) {
    return(data.frame(
      splint_num = seq_len(n_splints),
      npxg_home = rep(0, n_splints),
      npxg_away = rep(0, n_splints),
      npxgd = rep(0, n_splints),
      npxgd_per_90 = rep(0, n_splints)
    ))
  }

  # Filter non-penalty shots once
  np_shots <- shooting[!shooting$is_penalty, , drop = FALSE]

  if (nrow(np_shots) == 0) {
    return(data.frame(
      splint_num = seq_len(n_splints),
      npxg_home = rep(0, n_splints),
      npxg_away = rep(0, n_splints),
      npxgd = rep(0, n_splints),
      npxgd_per_90 = rep(0, n_splints)
    ))
  }

  # Vectorized splint assignment using findInterval
  shot_minutes <- np_shots$minute
  # findInterval returns which interval (splint) each shot falls into
  # Returns 0 for shots before first boundary, n_splints+1 for shots after last
  # left.open: a shot exactly on a boundary belongs to the splint it ENDS
  # (start, end], the same convention as goals and the value streams (R051).
  shot_splint <- findInterval(shot_minutes, boundaries$start_minute, left.open = TRUE)
  # Clamp to valid range [1, n_splints] to handle edge cases
  shot_splint <- pmax(1L, pmin(n_splints, shot_splint))

  # Identify home/away shots
  is_home_shot <- np_shots$team == home_team

  # Aggregate xG by splint using data.table (vectorized, no loop)
  dt_shots <- data.table::data.table(
    splint_num = shot_splint,
    xg = np_shots$xg,
    is_home = is_home_shot
  )

  xg_agg <- dt_shots[, .(
    npxg_home = sum(xg[is_home], na.rm = TRUE),
    npxg_away = sum(xg[!is_home], na.rm = TRUE)
  ), by = splint_num]

  # Initialize result vectors (all zeros)
  npxg_home <- numeric(n_splints)
  npxg_away <- numeric(n_splints)

  # Fill in aggregated values
  if (nrow(xg_agg) > 0) {
    npxg_home[xg_agg$splint_num] <- xg_agg$npxg_home
    npxg_away[xg_agg$splint_num] <- xg_agg$npxg_away
  }

  npxgd <- npxg_home - npxg_away
  duration <- boundaries$duration
  npxgd_per_90 <- ifelse(duration > 0, npxgd * 90 / duration, 0)

  data.frame(
    splint_num = seq_len(n_splints),
    npxg_home = npxg_home,
    npxg_away = npxg_away,
    npxgd = npxgd,
    npxgd_per_90 = npxgd_per_90
  )
}


#' Get players on pitch for a splint
#'
#' Returns the player IDs for home and away teams in a splint.
#'
#' @param splint_data Combined splint data from create_all_splints
#' @param splint_id Splint identifier
#'
#' @return List with home_players and away_players character vectors
#' @keywords internal
get_splint_players <- function(splint_data, splint_id) {
  players <- splint_data$players[splint_data$players$splint_id == splint_id, , drop = FALSE]

  list(
    home_players = players$player_id[players$is_home],
    away_players = players$player_id[!players$is_home]
  )
}


# Opta Data Adapters for Splint Creation ----
# These functions convert Opta data formats to the format expected by
# the existing splint creation functions.

#' Prepare Opta Events for Splint Creation
#'
#' Converts Opta event data to the format expected by splint creation functions.
#' Opta events have: event_type (goal, substitution, red_card, yellow_card),
#' minute, second, team_id, player_id, etc.
#'
#' @param opta_events Data frame from load_opta_events()
#' @param match_results Data frame with home_team, away_team, team_id mapping
#' @param lineups Optional prepared lineups data frame (with \code{match_id},
#'   \code{player_id}, \code{minutes}, and optional \code{off_minute}) used to
#'   restrict red cards strictly to on-pitch players (excluding unused bench
#'   subs and already-subbed-off players).
#'
#' @return Data frame with columns: match_id, minute, added_time, event_type,
#'   is_goal, is_sub, is_red_card, is_home, player_id, player_name
#'
#' @keywords internal
prepare_opta_events_for_splints <- function(opta_events, match_results = NULL, lineups = NULL) {
  if (is.null(opta_events) || nrow(opta_events) == 0) {
    return(data.frame(
      match_id = character(0),
      minute = numeric(0),
      added_time = numeric(0),
      event_type = character(0),
      is_goal = logical(0),
      is_sub = logical(0),
      is_red_card = logical(0),
      is_home = logical(0),
      player_id = character(0),
      player_name = character(0)
    ))
  }

  # Convert event_type to boolean flags
  has_second <- "second" %in% names(opta_events)
  events <- opta_events
  events$minute <- as.numeric(events$minute)
  events$added_time <- if (has_second) as.numeric(events$second) / 60 else 0
  events$is_goal <- events$event_type %in% c("goal", "own_goal")
  events$is_sub <- events$event_type %in% c("substitution")
  events$is_red_card <- events$event_type %in% c("red_card", "second_yellow")

  # Determine is_home based on team_position if available, else use match_results
  if ("team_position" %in% names(events)) {
    events$is_home <- tolower(events$team_position) == "home"
  } else if (!is.null(match_results) && "home_team_id" %in% names(match_results)) {
    # Join with match_results to get home/away
    mr_cols <- data.table::as.data.table(match_results[, c("match_id", "home_team_id"), drop = FALSE])
    events <- mr_cols[data.table::as.data.table(events), on = "match_id"]
    data.table::setDF(events)
    events$is_home <- events$team_id == events$home_team_id
    events$home_team_id <- NULL
  } else {
    # Fallback: set is_home to NA (will be inferred later)
    events$is_home <- NA
  }

  # Own goals in Opta are recorded under the conceding player's team_id /
  # team_position, so flip is_home to credit the scoring opponent.
  own_goal_flag <- events$event_type == "own_goal"
  if ("is_own_goal" %in% names(events)) {
    own_goal_flag <- own_goal_flag | (events$is_own_goal %in% TRUE)
  }
  flip_og <- own_goal_flag & !is.na(events$is_home)
  if (any(flip_og)) {
    events$is_home[flip_og] <- !events$is_home[flip_og]
  }

  # Red-card hygiene:
  # 1) Drop coach/manager/staff red cards (missing/blank player_id).
  # 2) Drop bench/unused-sub and already-subbed-off red cards when lineups
  #    are available.
  # 3) Deduplicate second_yellow + red_card emitted as two rows for the same
  #    (match_id, player_id) so a single dismissal never turns 10v11 into 9v11.
  rc_idx <- which(events$is_red_card %in% TRUE)
  if (length(rc_idx) > 0L) {
    pid_chr <- if ("player_id" %in% names(events)) {
      trimws(as.character(events$player_id[rc_idx]))
    } else {
      rep(NA_character_, length(rc_idx))
    }
    has_pid_col <- "player_id" %in% names(events)
    if (has_pid_col) {
      # Drop blank/NA player_id (touchline / coach red cards)
      blank_rc <- is.na(pid_chr) | !nzchar(pid_chr)
      if (any(blank_rc)) {
        events$is_red_card[rc_idx[blank_rc]] <- FALSE
      }
    }

    # Filter against lineups if provided (require minutes > 0; drop already subbed off)
    rc_idx <- which(events$is_red_card %in% TRUE)
    if (length(rc_idx) > 0L && has_pid_col && !is.null(lineups) && nrow(lineups) > 0L &&
        all(c("match_id", "player_id") %in% names(lineups))) {
      lu_dt <- data.table::as.data.table(lineups)
      min_col <- intersect(c("minutes", "minutes_played"), names(lu_dt))[1L]
      if (!is.na(min_col)) {
        lu_played <- lu_dt[!is.na(get(min_col)) & as.numeric(get(min_col)) > 0,
                           .(match_id = as.character(match_id),
                             player_id = trimws(as.character(player_id)),
                             .lu_off = if ("off_minute" %in% names(lu_dt)) as.numeric(off_minute) else NA_real_,
                             .lu_on  = if ("on_minute" %in% names(lu_dt)) as.numeric(on_minute) else NA_real_)]
        lu_played <- lu_played[, .(
          .lu_on = if (all(is.na(.lu_on))) NA_real_ else min(.lu_on, na.rm = TRUE),
          .lu_off = if (all(is.na(.lu_off))) NA_real_ else max(.lu_off, na.rm = TRUE)
        ), by = .(match_id, player_id)]
        lu_matches <- unique(as.character(lu_dt$match_id))

        rc_dt <- data.table::data.table(
          .row = rc_idx,
          match_id = as.character(events$match_id[rc_idx]),
          player_id = trimws(as.character(events$player_id[rc_idx])),
          .rc_min = events$minute[rc_idx] + ifelse(is.na(events$added_time[rc_idx]), 0, events$added_time[rc_idx])
        )
        rc_dt <- lu_played[rc_dt, on = .(match_id, player_id)]
        # Only drop rows in matches where lineups exist
        in_lu_match <- rc_dt$match_id %chin% lu_matches
        not_played <- in_lu_match & is.na(rc_dt$.lu_on) & is.na(rc_dt$.lu_off) &
          !(paste0(rc_dt$match_id, "\r", rc_dt$player_id) %chin%
              paste0(lu_played$match_id, "\r", lu_played$player_id))
        already_off <- in_lu_match & !is.na(rc_dt$.lu_off) & is.finite(rc_dt$.rc_min) &
          (rc_dt$.lu_off < rc_dt$.rc_min - 1.0)
        drop_rc <- rc_dt$.row[not_played | already_off]
        if (length(drop_rc) > 0L) {
          events$is_red_card[drop_rc] <- FALSE
        }
      }
    }

    # Deduplicate multiple red-card rows per (match_id, player_id) — keeps
    # earliest event time (fixes Opta emitting both second_yellow and red_card).
    rc_idx <- which(events$is_red_card %in% TRUE)
    if (length(rc_idx) > 1L && has_pid_col) {
      rc_t <- events$minute[rc_idx] + ifelse(is.na(events$added_time[rc_idx]), 0, events$added_time[rc_idx])
      ord <- order(as.character(events$match_id[rc_idx]),
                   trimws(as.character(events$player_id[rc_idx])),
                   rc_t)
      rc_ord <- rc_idx[ord]
      keys <- paste0(as.character(events$match_id[rc_ord]), "\r",
                     trimws(as.character(events$player_id[rc_ord])))
      dup_rc <- rc_ord[duplicated(keys)]
      if (length(dup_rc) > 0L) {
        events$is_red_card[dup_rc] <- FALSE
      }
    }
  }

  # Select columns for compatibility
  out_cols <- c("match_id", "minute", "added_time", "event_type",
                "is_goal", "is_sub", "is_red_card", "is_home",
                "player_id", "player_name")
  # period_id travels on so splint creation can build the continuous clock (R009)
  if ("period_id" %in% names(events)) out_cols <- c(out_cols, "period_id")
  events[, out_cols, drop = FALSE]
}


#' Prepare Opta Lineups for Splint Creation
#'
#' Converts Opta lineup data to the format expected by splint creation functions.
#' Opta lineups have: is_starter, minutes_played, sub_on_minute, sub_off_minute.
#'
#' When `player_timing` is supplied (chain-derived from
#' \code{extract_player_timing_from_events()}), it OVERRIDES the lineup-derived
#' on/off times for any (match_id, player_id) pair present in the timing table.
#' Chain timing is preferred because Opta lineups record `minutes_played = 90`
#' for unsubstituted finishers regardless of stoppage time, and round sub
#' minutes to integers -- chains carry second-level precision and the real
#' final-whistle time.
#'
#' @param opta_lineups Data frame from load_opta_lineups()
#' @param player_timing Optional data frame from
#'   \code{extract_player_timing_from_events()} with columns `match_id`,
#'   `player_id`, `on_minute`, `off_minute`, `is_starter`. When supplied,
#'   chain-derived on/off times override the lineup-derived ones.
#'
#' @return Data frame with columns: match_id, player_id, player_name, team,
#'   is_home, is_starter, minutes, on_minute, off_minute, on_off_source.
#'   The `on_off_source` column is "chain" when chain-derived times were used,
#'   "lineup" otherwise.
#'
#' @keywords internal
prepare_opta_lineups_for_splints <- function(opta_lineups, player_timing = NULL) {
  if (is.null(opta_lineups) || nrow(opta_lineups) == 0) {
    return(data.frame(
      match_id = character(0),
      player_id = character(0),
      player_name = character(0),
      team = character(0),
      is_home = logical(0),
      is_starter = logical(0),
      minutes = numeric(0),
      on_minute = numeric(0),
      off_minute = numeric(0),
      on_off_source = character(0)
    ))
  }

  col_names <- names(opta_lineups)
  has_team_name <- "team_name" %in% col_names
  has_minutes_played <- "minutes_played" %in% col_names
  has_sub_on <- "sub_on_minute" %in% col_names
  has_sub_off <- "sub_off_minute" %in% col_names
  has_team_pos <- "team_position" %in% col_names

  lineups <- opta_lineups
  lineups$team <- if (has_team_name) lineups$team_name else lineups$team_id
  lineups$minutes <- as.numeric(if (has_minutes_played) lineups$minutes_played else 0)
  lineups$on_minute <- if (has_sub_on) {
    ifelse(lineups$is_starter, 0, as.numeric(lineups$sub_on_minute))
  } else {
    ifelse(lineups$is_starter, 0, NA_real_)
  }
  if (has_sub_off) {
    sub_off <- as.numeric(lineups$sub_off_minute)
    lineups$off_minute <- ifelse(is.na(sub_off) | sub_off == 0, 90, sub_off)
  } else {
    lineups$off_minute <- 90
  }
  lineups$is_home <- if (has_team_pos) {
    tolower(lineups$team_position) == "home"
  } else {
    NA
  }

  # Ensure off_minute is at least on_minute + minutes
  lineups$off_minute <- pmax(lineups$off_minute, lineups$on_minute + lineups$minutes)
  lineups$on_off_source <- "lineup"

  # Override with chain-derived on/off times where available.
  # Match by (match_id, player_id). Chain timing comes from Opta type_id == 34
  # (starting XI), 18/19 (subs), 17 + qual 33/14 (red cards), 30 (period end).
  if (!is.null(player_timing) && nrow(player_timing) > 0) {
    pt <- as.data.frame(player_timing)[, c("match_id", "player_id",
                                           "on_minute", "off_minute"), drop = FALSE]
    names(pt)[names(pt) == "on_minute"]  <- ".chain_on"
    names(pt)[names(pt) == "off_minute"] <- ".chain_off"
    lineups <- merge(lineups, pt, by = c("match_id", "player_id"), all.x = TRUE)
    has_chain <- !is.na(lineups$.chain_on) & !is.na(lineups$.chain_off)
    lineups$on_minute[has_chain]    <- lineups$.chain_on[has_chain]
    lineups$off_minute[has_chain]   <- lineups$.chain_off[has_chain]
    lineups$on_off_source[has_chain] <- "chain"
    lineups$.chain_on  <- NULL
    lineups$.chain_off <- NULL
  }

  out_cols <- c("match_id", "player_id", "player_name", "team", "is_home",
                "is_starter", "minutes", "on_minute", "off_minute", "on_off_source")
  lineups[, out_cols, drop = FALSE]
}


#' Prepare Opta Shot Events for Splint xG Calculation
#'
#' Converts Opta shot event data to the format expected by splint xG calculation.
#' Note: Opta API does not provide xG values directly - they must be calculated
#' from x/y coordinates using an xG model, or goals can be used as a proxy.
#'
#' @param opta_shot_events Data frame from load_opta_shot_events()
#' @param use_goals_as_xg Logical. If TRUE, use is_goal as xG (1 for goal, 0 otherwise).
#'   This is a fallback when no xG model is available. Default FALSE.
#' @param match_results Optional data frame with home_team, team_id mapping
#'
#' @return Data frame with columns: match_id, minute, team, player_id, player_name,
#'   xg, is_goal, is_penalty
#'
#' @keywords internal
prepare_opta_shots_for_splints <- function(opta_shot_events, use_goals_as_xg = FALSE,
                                            match_results = NULL) {
  if (is.null(opta_shot_events) || nrow(opta_shot_events) == 0) {
    return(data.frame(
      match_id = character(0),
      minute = numeric(0),
      team = character(0),
      player_id = character(0),
      player_name = character(0),
      xg = numeric(0),
      is_goal = logical(0),
      is_penalty = logical(0)
    ))
  }

  shot_cols <- names(opta_shot_events)
  has_team_name <- "team_name" %in% shot_cols
  has_xg <- "xg" %in% shot_cols
  has_situation <- "situation" %in% shot_cols

  shots <- opta_shot_events
  shots$minute <- as.numeric(shots$minute)
  shots$team <- if (has_team_name) shots$team_name else shots$team_id

  # STOP: the `xg` column on opta_shot_events is OPTA's xG, not ours.
  #
  # Standing rule (2026-09-03): production always uses panna's own xG model;
  # Opta's is a benchmark only, for checking ours is better on the shots they
  # scored. Tell them apart instantly -- Opta's is quantised to 3dp (956 distinct
  # values across 3.3M shots, penalties exactly 0.800); ours is float-continuous.
  #
  # The production Opta pipeline does NOT reach here: `02_data_processing.R:42`
  # passes `opta_shot_events = NULL` and then overrides shooting with
  # SPADL-derived shots, which carry model xG via `add_xg_to_spadl()`. That is
  # what feeds splints -> npxg_home/npxg_away -> RAPM's target. This branch is a
  # fallback for callers who supply Opta shot events directly, and it is warned
  # about rather than silent because a splint built on Opta's xG would retarget
  # RAPM onto a third party's model without anything failing.
  if (has_xg) {
    cli::cli_warn(c(
      "Using OPTA's xG column, not panna's model.",
      "i" = "Production passes {.code opta_shot_events = NULL} and uses SPADL-derived shots instead.",
      "i" = "If this is a RAPM/splint build, that is almost certainly not what you want."
    ))
  }
  shots$xg <- if (has_xg) {
    as.numeric(shots$xg)
  } else if (use_goals_as_xg) {
    ifelse(shots$is_goal, 1, 0)
  } else {
    NA_real_
  }
  shots$is_penalty <- if (has_situation) {
    tolower(shots$situation) == "penalty"
  } else {
    FALSE
  }

  out_cols <- c("match_id", "minute", "team", "player_id", "player_name",
                "xg", "is_goal", "is_penalty")
  shots[, out_cols, drop = FALSE]
}


#' Create Processed Data Structure from Opta Data
#'
#' Creates the processed_data list structure expected by create_all_splints()
#' from Opta data sources. This is the main entry point for using Opta data
#' with the splint creation pipeline.
#'
#' @param opta_lineups Data frame from load_opta_lineups()
#' @param opta_events Data frame from load_opta_events()
#' @param opta_shot_events Data frame from load_opta_shot_events()
#' @param opta_stats Optional data frame from load_opta_stats() (for match metadata)
#' @param use_goals_as_xg Logical. Use goals as xG proxy if TRUE. Default FALSE.
#'
#' @return List with components: lineups, events, shooting, results, stats_summary
#'
#' @keywords internal
#' @examples
#' \dontrun{
#' # Load Opta data
#' lineups <- load_opta_lineups("ENG", "2024-2025")
#' events <- load_opta_events("ENG", "2024-2025")
#' shots <- load_opta_shot_events("ENG", "2024-2025")
#'
#' # Create processed data structure
#' processed <- create_opta_processed_data(lineups, events, shots)
#'
#' # Create splints
#' splints <- create_all_splints(processed)
#' }
create_opta_processed_data <- function(opta_lineups, opta_events = NULL,
                                        opta_shot_events = NULL, opta_stats = NULL,
                                        use_goals_as_xg = FALSE,
                                        player_timing = NULL) {
  # Create match results from lineups (get unique matches with home/away teams)
  results <- NULL
  if (!is.null(opta_lineups) && nrow(opta_lineups) > 0) {
    starters <- opta_lineups[opta_lineups$is_starter, , drop = FALSE]
    dt_starters <- data.table::as.data.table(starters)
    results <- as.data.frame(dt_starters[, .(
      home_team = team_name[tolower(team_position) == "home"][1],
      away_team = team_name[tolower(team_position) == "away"][1],
      home_team_id = team_id[tolower(team_position) == "home"][1],
      away_team_id = team_id[tolower(team_position) == "away"][1],
      match_date = match_date[1]
    ), by = match_id])
    results$season <- extract_season_from_date(results$match_date)
  }

  # Prepare lineups (chain-derived player_timing overrides on/off when supplied)
  lineups <- prepare_opta_lineups_for_splints(opta_lineups, player_timing = player_timing)

  # Prepare events (if provided) — pass prepared lineups so bench/subbed-off
  # red cards are excluded from splint man-counts.
  events <- if (!is.null(opta_events)) {
    prepare_opta_events_for_splints(opta_events, results, lineups = lineups)
  } else {
    NULL
  }

  # Prepare shooting (if provided)
  shooting <- if (!is.null(opta_shot_events)) {
    prepare_opta_shots_for_splints(opta_shot_events, use_goals_as_xg, results)
  } else {
    NULL
  }

  # Return in expected format
  list(
    lineups = lineups,
    events = events,
    shooting = shooting,
    results = results,
    stats_summary = opta_stats
  )
}


#' Give goal/sub/card events their match period
#'
#' The scraped events table (goals, substitutions, cards) has no period_id,
#' and Opta's clock restarts the second half at 45, so an event at 45-57
#' minutes can be first-half stoppage or second half. Matches each row to the
#' raw event stream on (match_id, minute, second, team_id) among goal / sub /
#' card types and takes that period; unmatched rows are period 1 before 45 and
#' period 2 after the first half's end, else NA (left unshifted). Review R009.
#' @param events Events table (match_id, minute, second, team_id, ...).
#' @param match_events Raw Opta match events with period_id.
#' @return `events` with a `period_id` column.
#' @keywords internal
.attach_event_periods <- function(events, match_events) {
  if (is.null(events) || !nrow(events)) return(events)
  if ("period_id" %in% names(events)) return(events)
  ev <- data.table::as.data.table(events)
  ev[, .row := .I]
  if (is.null(match_events) || !nrow(match_events) || !"period_id" %in% names(match_events)) {
    ev[, period_id := data.table::fifelse(as.numeric(minute) < 45, 1L, NA_integer_)]
  } else {
    me <- data.table::as.data.table(match_events)[
      type_id %in% c(16L, 17L, 18L, 19L),
      .(match_id, minute = as.numeric(minute),
        second = if ("second" %in% names(match_events)) as.numeric(second) else 0,
        team_id, .p = as.integer(period_id))]
    me <- unique(me, by = c("match_id", "minute", "second", "team_id"))
    ev[, `:=`(.m = as.numeric(minute), .s = if ("second" %in% names(ev)) as.numeric(second) else 0)]
    ev[me, .p := i..p, on = c("match_id", .m = "minute", .s = "second", "team_id")]
    fh <- data.table::as.data.table(match_events)[period_id == 1L,
            .(.fh = max(as.numeric(minute) + if ("second" %in% names(match_events)) as.numeric(second) / 60 else 0)),
            by = match_id]
    ev[fh, .fh := i..fh, on = "match_id"]
    if (!".fh" %in% names(ev)) ev[, .fh := NA_real_]
    ev[, period_id := data.table::fcase(
      !is.na(.p), .p,
      .m + .s / 60 < 45, 1L,
      !is.na(.fh) & .m + .s / 60 > .fh, 2L,
      default = NA_integer_)]
    ev[, intersect(c(".m", ".s", ".p", ".fh"), names(ev)) := NULL]
  }
  data.table::setorder(ev, .row)
  ev[, .row := NULL]
  out <- as.data.frame(ev)
  out
}


#' Convert Opta (period, clock) times to one continuous match clock
#'
#' Opta's clock runs ON through first-half stoppage (period 1 can reach minute
#' 56) and the second half RESTARTS at 45, so first-half stoppage and the start
#' of the second half share clock values (review R009). This shifts period-2
#' times by the real first-half length and extra-time periods by the real end
#' of the second half, so every splint time (boundaries, shots, player on/off,
#' value streams) sits on one timeline.
#'
#' @param t Numeric clock minutes (minute + second/60).
#' @param period_id Integer period (1, 2; 3/4 extra time).
#' @param first_half_end First-half end on the raw clock (period-1 type 30
#'   marker), recycled. NA leaves period-2+ times unshifted.
#' @param second_half_end_raw Second-half end on the raw clock (period-2
#'   marker). NA shifts extra time like period 2.
#' @return Numeric continuous minutes.
#' @keywords internal
.continuous_minute <- function(t, period_id, first_half_end, second_half_end_raw = NA_real_) {
  t <- as.numeric(t); p <- as.integer(period_id)
  fh <- rep_len(as.numeric(first_half_end), length(t))
  sh <- rep_len(as.numeric(second_half_end_raw), length(t))
  out <- t
  p2 <- !is.na(p) & p == 2L & !is.na(fh)
  out[p2] <- t[p2] - 45 + fh[p2]
  et <- !is.na(p) & p %in% c(3L, 4L) & !is.na(fh)
  sh_cont <- sh - 45 + fh
  et_known <- et & !is.na(sh)
  out[et_known] <- t[et_known] - 90 + sh_cont[et_known]
  out[et & is.na(sh)] <- t[et & is.na(sh)] - 45 + fh[et & is.na(sh)]
  out
}


#' Per-match period ends on the raw Opta clock
#'
#' First-half end from the period-1 type 30 marker (else the last period-1
#' event), second-half end from the period-2 marker (else the last period-2
#' event).
#' @param dt data.table with match_id, type_id, period_id, eff_minute.
#' @return data.table match_id, fh_end, sh_end_raw.
#' @keywords internal
.raw_period_ends <- function(dt) {
  mk <- dt[type_id == 30L & period_id %in% c(1L, 2L),
           .(end = max(eff_minute, na.rm = TRUE)), by = .(match_id, period_id)]
  last <- dt[period_id %in% c(1L, 2L), .(end = max(eff_minute, na.rm = TRUE)), by = .(match_id, period_id)]
  both <- merge(last, mk, by = c("match_id", "period_id"), all.x = TRUE, suffixes = c("_last", "_mk"))
  both[, end := data.table::fifelse(is.na(end_mk), end_last, end_mk)]
  merge(both[period_id == 1L, .(match_id, fh_end = end)],
        both[period_id == 2L, .(match_id, sh_end_raw = end)],
        by = "match_id", all = TRUE)
}


#' Extract Season from Match Date
#'
#' Extract Per-Player On/Off Times from Raw Opta Match Events
#'
#' Derives `on_minute` and `off_minute` for every player in every match
#' directly from Opta event data -- no reliance on lineup minute counts.
#' Uses second-level precision throughout.
#'
#' Sources:
#' - Starting XI: `type_id == 34` (formation/squad set), qualifier 30 = player IDs,
#'   qualifier 131 = position number (1-11 = starter, 0 = bench).
#' - Sub on: `type_id == 19` (Player On).
#' - Sub off: `type_id == 18` (Player Off).
#' - Red card off: `type_id == 17` (Card) with qualifier 33 (straight red) or 32 (second yellow).
#' - Match end: `type_id == 30` with `period_id == 2` (used as default off_minute
#'   for finishers who never came off).
#'
#' Why this beats lineups: Opta records `minutes_played = 90` for unsubstituted
#' finishers regardless of stoppage time, and rounds sub timing to whole minutes.
#' Chains carry the real second-precision times.
#'
#' @param match_events Raw Opta match-events data frame with columns
#'   `match_id`, `type_id`, `period_id`, `team_id`, `player_id`, `minute`,
#'   `second`, `qualifier_json`.
#' @return Data frame with columns `match_id`, `player_id`, `team_id`,
#'   `is_starter`, `on_minute`, `off_minute`. Bench players who never came on
#'   are omitted. Returns empty data frame if input is empty or missing
#'   required columns.
#' @family rapm
#' @export
extract_player_timing_from_events <- function(match_events) {
  empty <- data.frame(
    match_id = character(0), player_id = character(0), team_id = character(0),
    is_starter = logical(0), on_minute = numeric(0), off_minute = numeric(0)
  )
  if (is.null(match_events) || nrow(match_events) == 0) return(empty)
  needed <- c("match_id", "type_id", "period_id", "team_id", "player_id", "minute", "qualifier_json")
  missing <- setdiff(needed, names(match_events))
  if (length(missing) > 0) {
    cli::cli_warn("extract_player_timing_from_events: missing column{?s} {.field {missing}} - returning empty result.")
    return(empty)
  }
  dt <- data.table::as.data.table(match_events)
  dt[, `:=`(
    minute_num = as.numeric(minute),
    second_num = if ("second" %in% names(dt)) as.numeric(second) else 0
  )]
  dt[, eff_minute := minute_num + second_num / 60]
  # One continuous clock (review R009): Opta restarts the second half at 45
  # even after ten minutes of first-half stoppage, so a half-time sub's
  # on-minute (45:00, period 2) used to sit INSIDE the first half.
  .pe <- .raw_period_ends(dt)
  dt[.pe, `:=`(.fh = i.fh_end, .sh = i.sh_end_raw), on = "match_id"]
  if (!".fh" %in% names(dt)) dt[, `:=`(.fh = NA_real_, .sh = NA_real_)]
  dt[, eff_minute := .continuous_minute(eff_minute, period_id, .fh, .sh)]

  # 1) Match end per match (period 2 type_id == 30), now on the continuous clock
  match_end_dt <- dt[type_id == 30 & period_id == 2,
                     .(match_end = max(eff_minute, na.rm = TRUE)), by = match_id]

  # 2) Starting squads from type_id == 34 (formation events)
  formations <- dt[type_id == 34, .(match_id, team_id, qualifier_json)]
  parse_one_formation <- function(qj, mid, tid) {
    parsed <- tryCatch(jsonlite::fromJSON(qj), error = function(e) NULL)
    if (is.null(parsed) || !"30" %in% names(parsed) || !"131" %in% names(parsed)) return(NULL)
    # Some older-season formation events (e.g. EPL 2014-2015, Serie A 2013-2014)
    # carry qualifier "30"/"131" as a JSON null, which fromJSON returns as a
    # named NULL element -- the `%in% names()` check above passes but the value
    # is not a character scalar, so strsplit() errors with "non-character
    # argument". Treat these as having no usable squad list (starters then fall
    # back to lineup-derived timing) rather than aborting the whole season.
    if (!is.character(parsed[["30"]]) || !is.character(parsed[["131"]])) return(NULL)
    ids <- trimws(strsplit(parsed[["30"]], ",")[[1]])
    pos <- suppressWarnings(as.integer(trimws(strsplit(parsed[["131"]], ",")[[1]])))
    n <- min(length(ids), length(pos))
    if (n == 0) return(NULL)
    data.table::data.table(
      match_id = mid, team_id = tid,
      player_id = ids[seq_len(n)],
      position_num = pos[seq_len(n)]
    )
  }
  squad <- if (nrow(formations) == 0) {
    data.table::data.table(match_id = character(), team_id = character(),
                           player_id = character(), position_num = integer())
  } else {
    # rbindlist, not do.call(rbind, .) -- this runs once per (match, team)
    # across 20+ seasons, and rbind() dispatches data.frame method-by-method
    # while rbindlist concatenates in one pass. It also drops the NULLs
    # parse_one_formation() returns for unusable formation events natively.
    data.table::rbindlist(
      lapply(seq_len(nrow(formations)), function(i) {
        parse_one_formation(formations$qualifier_json[i],
                            formations$match_id[i],
                            formations$team_id[i])
      }),
      use.names = TRUE, fill = FALSE
    )
  }
  if (is.null(squad) || nrow(squad) == 0) return(empty)
  squad[, is_starter := position_num >= 1 & position_num <= 11]

  # 3) Substitution events
  subs <- dt[type_id %in% c(18L, 19L),
             .(match_id, team_id, player_id, type_id, sub_time = eff_minute)]
  sub_ons  <- subs[type_id == 19L, .(match_id, player_id, on_event_time = sub_time)]
  sub_offs <- subs[type_id == 18L, .(match_id, player_id, off_event_time = sub_time)]

  # 4) Red cards (type_id 17 + qualifier 33 straight red or 32 second yellow)
  cards <- dt[type_id == 17L, .(match_id, team_id, player_id, qualifier_json,
                                  card_time = eff_minute)]
  if (nrow(cards) > 0) {
    cards[, is_red := vapply(qualifier_json, opta_qualifier_is_red, logical(1))]
    reds <- cards[is_red == TRUE, .(match_id, player_id, red_time = card_time)]
    # Take earliest red per (match, player) in case of duplicates
    reds <- reds[, .(red_time = min(red_time, na.rm = TRUE)), by = .(match_id, player_id)]
  } else {
    reds <- data.table::data.table(match_id = character(), player_id = character(), red_time = numeric())
  }

  # 5) Combine into per-player timing
  timing <- squad[, .(match_id, team_id, player_id, is_starter)]
  timing <- merge(timing, sub_ons,    by = c("match_id", "player_id"), all.x = TRUE)
  timing <- merge(timing, sub_offs,   by = c("match_id", "player_id"), all.x = TRUE)
  timing <- merge(timing, reds,       by = c("match_id", "player_id"), all.x = TRUE)
  timing <- merge(timing, match_end_dt, by = "match_id", all.x = TRUE)

  # on_minute: starters = 0, others = sub-on time (NA if never came on -> bench-warmer, drop)
  timing[, on_minute := data.table::fifelse(is_starter, 0, on_event_time)]
  # off_minute: priority sub-off > red-card > match-end
  timing[, off_minute := data.table::fcoalesce(off_event_time, red_time, match_end)]

  # Drop bench players who never appeared on the field
  timing <- timing[!is.na(on_minute) & !is.na(off_minute) & off_minute > on_minute]

  # Final clean output
  as.data.frame(timing[, .(match_id, player_id, team_id, is_starter, on_minute, off_minute)])
}


#' Extract Period End Times from Raw Opta Match Events
#'
#' Opta marks the actual final whistle of each period with `type_id == 30`
#' events that carry second-level timing. This function extracts the maximum
#' (minute + second/60) for each (match_id, period_id) so splint creation
#' can use the real period boundaries instead of guessing with a +0.5 buffer
#' off the last gameplay event.
#'
#' @param match_events Raw Opta match-events data frame with columns
#'   `match_id`, `type_id`, `period_id`, `minute`, and (optionally) `second`.
#' @return Data frame with columns `match_id`, `first_half_end_time`,
#'   `match_end_time`. Matches without markers are omitted.
#' @family rapm
#' @export
extract_period_end_times <- function(match_events) {
  if (is.null(match_events) || nrow(match_events) == 0) {
    return(data.frame(
      match_id = character(0),
      first_half_end_time = numeric(0),
      match_end_time = numeric(0)
    ))
  }
  needed <- c("match_id", "type_id", "period_id", "minute")
  missing <- setdiff(needed, names(match_events))
  if (length(missing) > 0) {
    cli::cli_warn("extract_period_end_times: missing column{?s} {.field {missing}} - returning empty result.")
    return(data.frame(
      match_id = character(0),
      first_half_end_time = numeric(0),
      match_end_time = numeric(0)
    ))
  }
  # Same period ends as extract_player_timing_from_events (.raw_period_ends:
  # the type 30 marker, else the last event of the period), so a match missing
  # a marker gets ONE clock for players, events and shots (R009 review: 25 of
  # 103,417 local matches lack the period-1 marker).
  dt <- data.table::as.data.table(match_events)
  dt <- dt[period_id %in% c(1L, 2L),
           .(match_id, type_id, period_id,
             eff_minute = as.numeric(minute) +
               (if ("second" %in% names(dt)) as.numeric(second) else 0) / 60)]
  if (nrow(dt) == 0) {
    return(data.frame(
      match_id = character(0),
      first_half_end_time = numeric(0),
      match_end_time = numeric(0)
    ))
  }
  pe <- .raw_period_ends(dt)
  data.frame(
    match_id = pe$match_id,
    first_half_end_time = pe$fh_end,
    # Continuous clock (review R009): the second half restarts at 45 on
    # Opta's clock, so its end is shifted by the real first-half length.
    match_end_time      = .continuous_minute(pe$sh_end_raw, 2L, pe$fh_end),
    stringsAsFactors = FALSE
  )
}


#' Determines the season string (e.g., "2024-2025") from a match date.
#' Assumes seasons run August to May: Aug-Dec = first year, Jan-May = second year.
#'
#' @param date Date or character date string (YYYY-MM-DD format)
#'
#' @return Character season string (e.g., "2024-2025")
#' @keywords internal
extract_season_from_date <- function(date) {
  if (is.null(date) || length(date) == 0) return(NA_character_)

  date <- as.Date(date)
  year <- as.integer(format(date, "%Y"))
  month <- as.integer(format(date, "%m"))

  # If month is Jan-July, season started previous year
  start_year <- ifelse(month <= 7, year - 1, year)
  paste0(start_year, "-", start_year + 1)
}


# Note: count_events_before and count_events_in_splint are defined in utils.R
