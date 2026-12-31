# Utility functions for panna package


#' Does an Opta card event's qualifier JSON denote a dismissal?
#'
#' Opta marks a straight red with qualifier 33 and a second yellow with 32,
#' both on a type_id 17 card event. This lived as a byte-identical private
#' copy in \code{splint_creation.R} and \code{wp_model.R}; the second copy
#' even carried a comment pointing at the first. Two copies means a new
#' dismissal qualifier gets added to one and not the other, and minutes-played
#' would then disagree with the win-probability model's man-count about who was
#' on the pitch -- with nothing failing.
#'
#' @param qualifier_json A single qualifier-JSON string (or \code{NA}).
#'
#' @return \code{TRUE} if the event is a dismissal. Unparseable or missing
#'   JSON returns \code{FALSE}: a card we cannot read is not evidence of a
#'   dismissal, and the alternative (erroring) would drop whole seasons over
#'   one malformed event.
#' @keywords internal
opta_qualifier_is_red <- function(qualifier_json) {
  if (is.na(qualifier_json)) return(FALSE)
  parsed <- tryCatch(jsonlite::fromJSON(qualifier_json), error = function(e) NULL)
  if (is.null(parsed)) return(FALSE)
  qnames <- names(parsed)
  # Exclude rescinded red cards (q244) and non-playing bench/touchline cards (q242)
  if (any(c("244", "242") %in% qnames)) return(FALSE)
  any(c("33", "32") %in% qnames)
}


#' Check that a suggested package is installed
#'
#' Throws an informative error if a package listed in Suggests is missing.
#'
#' @param pkg Package name (character)
#' @param reason Brief reason why the package is needed
#'
#' @return TRUE invisibly if package is available
#' @keywords internal
.check_suggests <- function(pkg, reason = NULL) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    msg <- sprintf("Package '%s' is required but not installed.", pkg)
    if (!is.null(reason)) {
      msg <- paste(msg, reason)
    }
    cli::cli_abort(c(
      msg,
      "i" = 'Install it with: install.packages("{pkg}")'
    ))
  }
  invisible(TRUE)
}


#' Safe division handling division by zero
#'
#' @param x Numerator
#' @param y Denominator
#' @param default Value to return when denominator is zero (default: 0)
#'
#' @return x / y, with Inf/NaN from division-by-zero replaced by default. Input NAs are preserved.
#' @family utilities
#' @export
#'
#' @examples
#' safe_divide(10, 2)
#' safe_divide(10, 0)          # 0
#' safe_divide(10, 0, default = NA_real_)
safe_divide <- function(x, y, default = 0) {
  # Preserve genuine NAs from inputs; only replace Inf/NaN from division-by-zero
  input_na <- is.na(x) | is.na(y)
  result <- x / y
  bad <- (is.infinite(result) | is.nan(result)) & !input_na
  result[bad] <- default
  result
}


#' Validate min_minutes parameter
#'
#' Checks that min_minutes is a single non-negative number.
#'
#' @param min_minutes Value to validate
#' @keywords internal
validate_min_minutes <- function(min_minutes) {
  if (!is.numeric(min_minutes) || length(min_minutes) != 1 ||
      is.na(min_minutes) || min_minutes < 0) {
    cli::cli_abort(c(
      "{.arg min_minutes} must be a single non-negative number.",
      "x" = "Got {.val {min_minutes}}."
    ))
  }
  invisible(TRUE)
}


#' Clean player name for matching
#'
#' Creates a minimal normalized version of player name for fuzzy matching:
#' lowercase with all whitespace removed (a matching key, not a display form).
#' Uses memoization to cache unique names for O(1) lookup on repeated values.
#'
#' @param names Character vector of player names
#'
#' @return Character vector of cleaned names (lowercase, no whitespace)
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' clean_player_name(c("Kylian Mbapp\u00e9", "kylian mbapp\u00e9", "KYLIAN MBAPP\u00c9"))
#' # All return "kylianmbapp\u00e9"
#' }
clean_player_name <- function(names) {
  # Memoization: process unique names once, then lookup
  unique_names <- unique(names)

  # First replace non-breaking spaces (U+00A0) with regular spaces
  # These come from HTML scraping and trimws() doesn't handle them
  cleaned <- gsub("\u00A0", " ", unique_names)
  # Trim leading/trailing whitespace
  cleaned <- trimws(cleaned)
  # Convert to lowercase
  cleaned <- tolower(cleaned)
  # Remove all internal whitespace (spaces, tabs, etc.)
  cleaned <- gsub("\\s+", "", cleaned)

  # Build lookup and return via O(1) match
  lookup <- setNames(cleaned, unique_names)
  unname(lookup[names])
}


#' Validate data frame input
#'
#' Validates that input is a non-empty data frame with required columns.
#' Throws informative errors using cli package when validation fails.
#'
#' @param data Data frame to validate
#' @param required_cols Character vector of required column names
#' @param arg_name Name of the argument (for error messages)
#' @param min_rows Minimum number of rows required (default 1)
#'
#' @return TRUE invisibly if valid, otherwise throws an error
#' @family utilities
#' @export
#'
#' @examples
#' df <- data.frame(player_name = "Messi", minutes = 90)
#' validate_dataframe(df, c("player_name", "minutes"))
#' # Returns TRUE
#'
#' \dontrun{
#' # These will throw errors:
#' validate_dataframe(NULL, c("player_name"))
#' validate_dataframe(data.frame(), c("player_name"))
#' validate_dataframe(df, c("nonexistent_col"))
#' }
validate_dataframe <- function(data, required_cols = NULL, arg_name = "data", min_rows = 1) {
  # Check NULL
	if (is.null(data)) {
    cli::cli_abort(c(
      "{.arg {arg_name}} cannot be NULL.",
      "i" = "Please provide a valid data frame."
    ))
  }

  # Check is data frame
  if (!is.data.frame(data)) {
    cli::cli_abort(c(
      "{.arg {arg_name}} must be a data frame.",
      "x" = "Got {.cls {class(data)}} instead."
    ))
  }

  # Check minimum rows
  if (nrow(data) < min_rows) {
    cli::cli_abort(c(
      "{.arg {arg_name}} must have at least {min_rows} row{?s}.",
      "x" = "Got {nrow(data)} row{?s}."
    ))
  }

  # Check required columns
  if (!is.null(required_cols) && length(required_cols) > 0) {
    missing <- setdiff(required_cols, names(data))
    if (length(missing) > 0) {
      cli::cli_abort(c(
        "{.arg {arg_name}} is missing required column{?s}.",
        "x" = "Missing: {.field {missing}}",
        "i" = "Available: {.field {head(names(data), 10)}}{if(ncol(data) > 10) '...' else ''}"
      ))
    }
  }

  invisible(TRUE)
}


#' Calculate minutes per 90
#'
#' @param stat Statistic value (counting stat)
#' @param minutes Minutes played
#'
#' @return Statistic per 90 minutes
#' @family utilities
#' @export
per_90 <- function(stat, minutes) {
  safe_divide(stat * 90, minutes, default = 0)
}


#' Print progress message
#'
#' @param msg Message to print
#' @param verbose Whether to print
#'
#' @return NULL (invisibly)
#' @keywords internal
progress_msg <- function(msg, verbose = TRUE) {
  if (verbose) {
    message(paste0("[", format(Sys.time(), "%H:%M:%S"), "] ", msg))
  }
  invisible(NULL)
}


#' View a data.table as a plain data.frame without copying its columns
#'
#' \code{as.data.frame()} on a data.table deep-copies every column. On the
#' 422-column skills match_stats (6.6 GB) that doubled step 08's peak to
#' 13.7 GB of the 16 GB GHA runner just to call \code{write_parquet()}.
#' This builds a data.frame whose columns are the same vectors, so it costs
#' nothing; the parquet written from it is byte-identical. Do not modify the
#' result in place: it shares memory with \code{x}.
#'
#' @param x A data.frame or data.table.
#' @return A plain data.frame sharing \code{x}'s column vectors.
#' @keywords internal
.as_df_no_copy <- function(x) {
  # By position, not name, so a duplicated column name keeps both columns.
  df <- stats::setNames(lapply(seq_along(x), function(i) x[[i]]), names(x))
  attr(df, "row.names") <- .set_row_names(nrow(x))
  class(df) <- "data.frame"
  df
}


#' Log OS-level memory (RSS) alongside R's own heap at a checkpoint
#'
#' The panna#128 and #133 OOM hunts both hinged on the same observation:
#' \code{gc()} only tracks the R-managed heap, while the failures showed up
#' only in OS-level resident set size (VmRSS) — and both hunts reinvented this
#' checkpoint inline. Drop \code{.log_rss("after step 3")} at suspected
#' boundaries in a pipeline script, deploy, and read the log; the RSS-vs-heap
#' gap localizes hidden-copy growth that heap numbers cannot see.
#'
#' RSS sources, in order: \code{/proc/self/status} (Linux — the GHA runner,
#' the platform that matters), \code{ps -o rss=} (macOS/other unix), else
#' \code{NA} (Windows has no cheap equivalent without adding a dependency;
#' the R-heap number still prints).
#'
#' @param label Checkpoint label included in the log line.
#' @param verbose Whether to print (same contract as \code{progress_msg}).
#' @return The RSS in MB (invisibly), \code{NA} if unavailable.
#' @keywords internal
.log_rss <- function(label = "", verbose = TRUE) {
  # Collect BEFORE sampling RSS so both numbers describe the same
  # post-collection state — sampling RSS first would inflate it with
  # not-yet-collected garbage and fabricate a phantom "hidden copy" gap,
  # the exact wrong-trail failure mode this helper exists to prevent.
  heap_mb <- sum(gc(verbose = FALSE)[, 2])
  rss_mb <- NA_real_
  if (file.exists("/proc/self/status")) {
    line <- grep("^VmRSS:", readLines("/proc/self/status"), value = TRUE)
    if (length(line) == 1L) {
      rss_mb <- suppressWarnings(as.numeric(gsub("[^0-9]", "", line))) / 1024
    }
  } else if (.Platform$OS.type == "unix") {
    out <- suppressWarnings(tryCatch(
      system2("ps", c("-o", "rss=", "-p", Sys.getpid()), stdout = TRUE, stderr = FALSE),
      error = function(e) character(0)
    ))
    if (length(out) >= 1L) {
      rss_mb <- suppressWarnings(as.numeric(trimws(out[1]))) / 1024
    }
  }
  progress_msg(sprintf(
    "[rss] %s: RSS=%s MB | R heap=%.0f MB",
    label,
    if (is.na(rss_mb)) "NA" else sprintf("%.0f", rss_mb),
    heap_mb
  ), verbose = verbose)
  invisible(rss_mb)
}


#' Count events by splint boundary
#'
#' Core logic for counting home/away events relative to splint boundaries.
#'
#' @param events Data frame with 'minute' (or 'effective_minute') and 'is_home' columns
#' @param boundaries Numeric vector of splint boundary minutes
#' @param type Either "before" (cumulative before each boundary start) or
#'   "within" (events within each splint interval)
#'
#' @return List with 'home' and 'away' counts (vectors of length n_splints)
#' @keywords internal
.count_events <- function(events, boundaries, type = c("before", "within")) {
  type <- match.arg(type)
  n_splints <- length(boundaries) - 1
  home_count <- rep(0L, n_splints)
  away_count <- rep(0L, n_splints)

  if (!is.null(events) && nrow(events) > 0) {
    event_mins <- if ("effective_minute" %in% names(events)) {
      events$effective_minute
    } else {
      events$minute
    }
    is_home <- events$is_home

    # Convention (review R051): a splint is (start, end]. An event exactly on a
    # boundary -- and goals CREATE boundaries -- belongs to the splint it ENDS,
    # and is already part of the next splint's starting score ("before" counts
    # minute <= start). Left-closed binning put such a goal in the NEXT splint
    # as well, i.e. it was counted twice and credited to the lineup after it.
    if (type == "within") {
      # left.open + rightmost.closed: intervals (b1,b2], ..., with the FIRST one
      # closed at b1 so a minute-0 event still lands in splint 1.
      bins <- findInterval(event_mins, boundaries, rightmost.closed = TRUE, left.open = TRUE)
      # Clamp to valid range (events outside boundaries get 0 or n_splints+1)
      valid <- bins >= 1 & bins <= n_splints
      if (any(valid)) {
        home_count <- tabulate(bins[valid & is_home], nbins = n_splints)
        away_count <- tabulate(bins[valid & !is_home], nbins = n_splints)
      }
    } else {
      # "before": the score at each splint's START, i.e. events with
      # minute <= boundaries[i] (a goal on the boundary has happened). The old
      # `- .Machine$double.eps` meant "<" but is below double precision at any
      # minute >= 2, so it already counted "<="; this states it.
      home_mins <- sort(event_mins[is_home])
      away_mins <- sort(event_mins[!is_home])
      home_count <- findInterval(boundaries[seq_len(n_splints)], home_mins)
      away_count <- findInterval(boundaries[seq_len(n_splints)], away_mins)
      # Splint 1 is closed at its start (see "within"), so its starting score
      # counts only events strictly BEFORE it.
      home_count[1] <- sum(home_mins < boundaries[1])
      away_count[1] <- sum(away_mins < boundaries[1])
    }
  }

  list(home = as.integer(home_count), away = as.integer(away_count))
}

#' Count events before each boundary
#'
#' Counts home/away events occurring before each splint boundary.
#' Used for tracking cumulative goals, red cards, etc.
#'
#' @param events Data frame with 'minute' (or 'effective_minute') and 'is_home' columns
#' @param boundaries Numeric vector of splint boundary minutes
#'
#' @return List with 'home' and 'away' counts (vectors same length as boundaries minus 1)
#' @keywords internal
count_events_before <- function(events, boundaries) {
  .count_events(events, boundaries, type = "before")
}

#' Count events within each splint
#'
#' Counts events that occur IN each splint (between start and end boundaries).
#' Unlike count_events_before which gives cumulative counts, this gives per-splint counts.
#'
#' @param events Data frame with 'minute' (or 'effective_minute') and 'is_home' columns
#' @param boundaries Numeric vector of splint boundary minutes
#'
#' @return List with 'home' and 'away' counts (vectors of length n_splints)
#' @keywords internal
count_events_in_splint <- function(events, boundaries) {
  .count_events(events, boundaries, type = "within")
}


#' Extract season end year from a season string
#'
#' Handles both "YYYY-YYYY" format (returns second year) and
#' tournament "YYYY Country" format (returns the year).
#'
#' VECTORIZED over `season`. It was scalar-only until 2026-08-17: the opening
#' guard was `if (is.na(season) || !nzchar(season))`, and `||` on a length > 1
#' argument is a hard error under R >= 4.3. Every call site had to remember to
#' wrap it in `vapply()`/`sapply()`, and one that didn't was a latent crash
#' rather than a wrong number -- `.season_end_year_for_date()` (R/spm_asof.R)
#' passed `extract_season_from_date()` straight through. Scalar behaviour is
#' unchanged, so existing `vapply(x, extract_season_end_year, numeric(1))` call
#' sites keep working; new callers can pass the whole column.
#'
#' @param season Character vector of season strings (e.g., "2023-2024",
#'   "2018 Russia", "Intl_Friendlies_2024")
#' @return Numeric vector of end years, `NA_real_` where unparseable
#' @keywords internal
extract_season_end_year <- function(season) {
  season <- as.character(season)
  out <- rep(NA_real_, length(season))
  if (length(season) == 0L) return(out)

  usable <- !is.na(season) & nzchar(season)

  # Format 1: "2023-2024" -- domestic season, end year is the second
  fmt1 <- usable & grepl("^\\d{4}-\\d{4}$", season)
  out[fmt1] <- as.numeric(substr(season[fmt1], 6, 9))

  # Format 2: starts with a 4-digit year -- tournament name "2018 Russia",
  # "2026 Canada-Mexico-USA". `sub()` returns the subject unchanged when the
  # anchored pattern doesn't match, so as.numeric() yields NA there and the
  # row falls through to format 3 -- same dispatch the scalar version used.
  fmt2 <- usable & !fmt1
  if (any(fmt2)) {
    out[fmt2] <- suppressWarnings(
      as.numeric(sub("^(\\d{4}).*", "\\1", season[fmt2]))
    )
  }

  # Format 3: trailing 4-digit year -- "Intl_Friendlies_2024",
  # "Intl_Friendlies_2026". The intl-friendlies scrape uses this convention.
  # Take the LAST 4-digit number anywhere in the string; otherwise NA.
  fmt3 <- usable & is.na(out)
  if (any(fmt3)) {
    out[fmt3] <- vapply(
      regmatches(season[fmt3], gregexpr("\\d{4}", season[fmt3])),
      function(m) if (length(m) > 0L) as.numeric(m[length(m)]) else NA_real_,
      numeric(1)
    )
  }

  out
}


#' Format a duration in seconds as a human-readable string
#'
#' @param secs Duration in seconds
#' @return Formatted string (e.g., "3.2 seconds", "1.5 minutes", "2.1 hours")
#' @keywords internal
format_duration <- function(secs) {
  if (secs < 60) return(sprintf("%.1f seconds", secs))
  if (secs < 3600) return(sprintf("%.1f minutes", secs / 60))
  sprintf("%.1f hours", secs / 3600)
}


#' Safely extract a column from a data frame, returning zeros if missing
#'
#' Returns the column as numeric with NAs replaced by 0. If the column
#' doesn't exist, returns a vector of zeros. Used by SPM feature calculations.
#'
#' @param df Data frame
#' @param col_name Column name to extract
#' @return Numeric vector (same length as nrow(df)), NAs replaced with 0
#' @keywords internal
.safe_col <- function(df, col_name) {
  if (col_name %in% names(df)) {
    x <- as.numeric(df[[col_name]])
    ifelse(is.na(x), 0, x)
  } else {
    if (!exists(col_name, envir = .get_col_warned, inherits = FALSE)) {
      cli::cli_warn("Column {.val {col_name}} not found, defaulting to 0.")
      assign(col_name, TRUE, envir = .get_col_warned)
    }
    rep(0, nrow(df))
  }
}


#' Memoization environment for .get_col warnings
#'
#' Tracks which missing-column warnings have been emitted by \code{.get_col()}.
#' Each column name is stored as a key once warned, preventing duplicate warnings
#' within a session. To reset: \code{rm(list = ls(.get_col_warned), envir = .get_col_warned)}
#' @keywords internal
.get_col_warned <- new.env(parent = emptyenv())

#' Extract column from data frame with zero fallback
#'
#' Returns the column as numeric if it exists, otherwise a vector of zeros.
#' Used internally by player stat aggregation functions.
#'
#' @param df Data frame
#' @param col Column name
#' @return Numeric vector
#' @keywords internal
.get_col <- function(df, col) {
  if (col %in% names(df)) return(as.numeric(df[[col]]))
  if (!exists(col, envir = .get_col_warned, inherits = FALSE)) {
    cli::cli_warn("Column {.val {col}} not found, defaulting to 0.")
    assign(col, TRUE, envir = .get_col_warned)
  }
  rep(0, nrow(df))
}


#' Build SQL WHERE clause from filters
#'
#' Constructs a SQL WHERE clause from a named list of filter conditions.
#' Values are properly quoted for SQL safety. NULL values are skipped.
#'
#' @param filters Named list where names are column names and values are
#'   filter values. Values can be character (quoted), numeric (unquoted),
#'   or NULL (skipped).
#' @param prefix Whether to include "WHERE " prefix. If FALSE, returns just
#'   the conditions joined by AND.
#'
#' @return Character string with SQL WHERE clause, or empty string if no filters.
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' build_where_clause(list(league = "ENG", season = "2023-2024"))
#' # Returns: "WHERE league = 'ENG' AND season = '2023-2024'"
#'
#' build_where_clause(list(league = "ENG", min_goals = 5))
#' # Returns: "WHERE league = 'ENG' AND min_goals = 5"
#'
#' build_where_clause(list(league = NULL, season = "2023-2024"))
#' # Returns: "WHERE season = '2023-2024'"
#'
#' build_where_clause(list())
#' # Returns: ""
#' }
build_where_clause <- function(filters, prefix = TRUE) {
  if (is.null(filters) || length(filters) == 0) {
    return("")
  }

  # Remove NULL values
  filters <- Filter(Negate(is.null), filters)

  if (length(filters) == 0) {
    return("")
  }

  # Validate column names to prevent SQL injection
  validate_sql_columns(names(filters))

  # Build conditions
  conditions <- vapply(names(filters), function(col_name) {
    value <- filters[[col_name]]
    if (length(value) > 1) {
      # Multiple values: use IN clause
      if (is.character(value)) {
        escaped <- gsub("'", "''", value)
        vals <- paste0("'", escaped, "'", collapse = ", ")
      } else if (is.numeric(value)) {
        vals <- paste(value, collapse = ", ")
      } else {
        escaped <- gsub("'", "''", as.character(value))
        vals <- paste0("'", escaped, "'", collapse = ", ")
      }
      sprintf("%s IN (%s)", col_name, vals)
    } else if (is.character(value)) {
      escaped <- gsub("'", "''", value)
      sprintf("%s = '%s'", col_name, escaped)
    } else if (is.numeric(value)) {
      sprintf("%s = %s", col_name, value)
    } else {
      escaped <- gsub("'", "''", as.character(value))
      sprintf("%s = '%s'", col_name, escaped)
    }
  }, character(1))

  where_sql <- paste(conditions, collapse = " AND ")

  if (prefix && nzchar(where_sql)) {
    paste("WHERE", where_sql)
  } else {
    where_sql
  }
}


#' Clean Opta summary goal events: drop phantom copies, credit own goals
#'
#' Two defects in `opta_events.parquet`'s `event_type == "goal"` rows, both
#' found in the 2026-10-11 codebase review:
#' \enumerate{
#'   \item \strong{Phantom copies.} Older feeds (in the RAPM leagues: about all
#'     matches 2014-2017, about 30\% in 2018, none from 2019) carry each goal
#'     twice: once timed, once at minute 0 second 0 (the scraper's fallback
#'     when a goal record has no time). Counted by team, a 2-1 becomes 4-2,
#'     and in the splint timeline the copies all land at kick-off. A row at
#'     0:00 is dropped when the same player has a timed goal in that match,
#'     one copy per timed goal. A genuine untimed goal by a player who also
#'     scored a timed one is indistinguishable and is dropped too (about 2 of
#'     238k matches in the 2026-10 corpus).
#'   \item \strong{Wrong team, including own goals (R022).} An own goal row
#'     carries the CONCEDING team, so Fulham 1-1 Man Utd (Martinez OG) counted
#'     0-2, and some older rows carry the wrong team outright. Each goal is
#'     matched to its goal shot (same match and player, nearest minute within
#'     2; old seasons store minute+1 and second 0) and takes the shooter's
#'     team, or the opponent when the shot has Opta's own-goal qualifier 28.
#' }
#'
#' @param events Summary events with `match_id`, `event_type`, `team_id`,
#'   `player_id`, `minute`, `second`.
#' @param goal_shots Goal shot events (type 16) with `match_id`, `player_id`,
#'   `team_id` (the shooter's team), `minute` and `is_own_goal`.
#' @param match_teams One row per match: `match_id`, `home_team_id`,
#'   `away_team_id`.
#' @return `events` without the phantom rows, with `team_id` switched to the
#'   opponent on own goals and a logical `is_own_goal` column, plus attribute
#'   `goal_cleaning` = c(phantoms_dropped, own_goals_flipped,
#'   own_goals_unmatched, wrong_team_fixed).
#' @keywords internal
.clean_goal_events <- function(events, goal_shots, match_teams) {
  was_dt <- data.table::is.data.table(events)
  ev <- data.table::as.data.table(events)
  ev[, is_own_goal := FALSE]
  ev[, .row := .I]
  goal <- ev$event_type == "goal"

  # 1. Phantom 0:00 copies: drop up to one per timed goal by the same player.
  sec <- if ("second" %in% names(ev)) ev$second else rep(NA_real_, nrow(ev))
  ph <- goal & ev$minute %in% 0 & (is.na(sec) | sec %in% 0)
  timed <- ev[goal & !ph, .(n_timed = .N), by = .(match_id, player_id)]
  phr <- ev[ph, .(.row, match_id, player_id)]
  phr[, .k := seq_len(.N), by = .(match_id, player_id)]
  phr <- timed[phr, on = .(match_id, player_id)]
  drop_rows <- phr[!is.na(n_timed) & .k <= n_timed, .row]
  n_ph <- length(drop_rows)
  if (n_ph > 0L) ev <- ev[!.row %in% drop_rows]

  # 2. Team from the shot events. Each summary goal is matched to a goal shot
  #    (type 16) by the same player in the same match, nearest minute within 2
  #    (old seasons store minute+1 and second 0). The scoring team is the
  #    shooter's team, or the opponent on an own goal (qualifier 28). This fixes
  #    own goals (R022) and older rows logged under the wrong team.
  gs <- data.table::as.data.table(goal_shots)
  gs <- gs[, .(match_id, player_id, shot_team = team_id, sh_minute = as.numeric(minute),
               og = is_own_goal %in% TRUE)]
  n_og <- sum(gs$og); n_flip <- 0L; n_team_fix <- 0L; n_unmatched_og <- n_og
  if (nrow(gs) > 0L && any(ev$event_type == "goal")) {
    gs[, .gs := seq_len(.N)]
    cand <- ev[event_type == "goal", .(.row, match_id, player_id, ev_minute = as.numeric(minute), team_id)]
    pairs <- cand[gs, on = .(match_id, player_id), nomatch = NULL, allow.cartesian = TRUE]
    pairs[, .d := abs(ev_minute - sh_minute)]
    pairs <- pairs[.d <= 2]
    data.table::setorder(pairs, .d)
    pairs <- pairs[!duplicated(.gs)][!duplicated(.row)]   # one-to-one, nearest first
    # Second pass: the two feeds sometimes name different scorers for one goal
    # (a deflection credited to the shooter in one, logged as a defender's own
    # goal in the other). Pair what is left by match and nearest minute.
    left_ev <- cand[!.row %in% pairs$.row]
    left_gs <- gs[!.gs %in% pairs$.gs]
    if (nrow(left_ev) > 0L && nrow(left_gs) > 0L) {
      p2 <- left_ev[left_gs[, !"player_id"], on = "match_id", nomatch = NULL, allow.cartesian = TRUE]
      p2[, .d := abs(ev_minute - sh_minute)]
      p2 <- p2[.d <= 2]
      data.table::setorder(p2, .d)
      p2 <- p2[!duplicated(.gs)][!duplicated(.row)]
      pairs <- data.table::rbindlist(list(pairs, p2), use.names = TRUE, fill = TRUE)
    }
    mt <- unique(data.table::as.data.table(match_teams)[, .(match_id, home_team_id, away_team_id)], by = "match_id")
    pairs <- mt[pairs, on = "match_id"]
    pairs[, .new_team := data.table::fifelse(
      og,
      data.table::fcase(shot_team == home_team_id, away_team_id,
                        shot_team == away_team_id, home_team_id, default = NA_character_),
      data.table::fifelse(shot_team %in% c(home_team_id, away_team_id), shot_team, NA_character_))]
    pairs <- pairs[!is.na(.new_team)]
    idx <- match(pairs$.row, ev$.row)
    changed <- ev$team_id[idx] != pairs$.new_team
    n_flip <- sum(pairs$og); n_unmatched_og <- n_og - n_flip
    n_team_fix <- sum(changed & !pairs$og)
    ev[idx, `:=`(team_id = pairs$.new_team, is_own_goal = pairs$og)]
    # splint_creation.R prefers team_position over team_id for is_home.
    if ("team_position" %in% names(ev)) {
      home <- pairs$.new_team == pairs$home_team_id
      ev[idx, team_position := data.table::fifelse(home, "home", "away")]
    }
  }
  ev[, .row := NULL]
  out <- if (was_dt) ev else as.data.frame(ev)
  attr(out, "goal_cleaning") <- c(phantoms_dropped = n_ph, own_goals_flipped = n_flip,
                                  own_goals_unmatched = n_unmatched_og,
                                  wrong_team_fixed = n_team_fix)
  out
}


#' Load a model from pannamodels without hiding why it failed
#'
#' The model loaders try pannamodels first and fall back to a local copy.
#' They used to swallow every pannamodels error, including a failed sha256
#' integrity check, and quietly use the local file, which is often an older
#' vintage (review R052/R091). An integrity failure now aborts; any other
#' error is reported before the caller falls back.
#'
#' @param name Model name passed to `pannamodels::load_panna_model()`.
#' @param loader Function taking `name` and returning the model; defaults to
#'   pannamodels. Tests inject a stub so they run without pannamodels.
#' @return The model, or `NULL` when pannamodels is not installed or the load
#'   failed for a reason other than integrity.
#' @keywords internal
.load_from_pannamodels <- function(name,
                                   loader = function(n) pannamodels::load_panna_model(n, verbose = FALSE)) {
  # Capture first, decide after: an abort raised INSIDE a tryCatch handler is
  # caught by a sibling `error =` handler, which turned the integrity abort
  # back into a quiet fallback.
  res <- tryCatch(loader(name), error = function(e) e)
  if (inherits(res, "vb_error_integrity")) {
    cli::cli_abort(c(
      "pannamodels integrity check failed for {.val {name}}: {conditionMessage(res)}",
      "x" = "Refusing to fall back to an unverified local copy."
    ), parent = res)
  }
  if (inherits(res, "error")) {
    cli::cli_alert_warning("pannamodels could not load {.val {name}} ({conditionMessage(res)}); trying the local copy, which may be an older model.")
    return(NULL)
  }
  res
}

#' Bind a list of tables like rbindlist(fill = TRUE), freeing the inputs as it goes
#'
#' `data.table::rbindlist()` holds every input AND the full result at once, so its
#' peak is twice the result. Skills step 01 binds ~2.5M player-match rows x 421
#' columns (8.4 GB a copy), which put the peak at ~16.9 GB and killed 16 GB GitHub
#' runners (panna#475). This builds the result one column at a time and drops that
#' column from every input once copied, so the peak is the result plus one column.
#'
#' Each column is bound by rbindlist itself (one single-column table per input,
#' a typed-NA column where an input lacks it), so type coercion and NA filling
#' follow rbindlist's rules. Columns come out in order of first appearance, as
#' rbindlist(use.names = TRUE, fill = TRUE) gives them.
#'
#' DESTRUCTIVE: the inputs are emptied column by column. The caller's list is
#' invalid afterwards; pass it once and drop it.
#'
#' @param tables A list of data.frames / data.tables (NULL elements skipped).
#' Atomic columns only: the filler is a plain `NA`, so a list-column (rbindlist fills
#' NULL) or integer64 column would not match rbindlist exactly. Opta match stats have
#' neither.
#'
#' @return A data.table, identical to `rbindlist(tables, use.names = TRUE, fill = TRUE)`
#'   for atomic columns.
#' @keywords internal
.rbindlist_freeing <- function(tables) {
  tables <- Filter(Negate(is.null), tables)
  if (!length(tables)) return(data.table::data.table())
  # A data.frame input is converted (one copy of that input); only data.table inputs
  # are freed in the CALLER's list, because only they are modified by reference.
  for (i in seq_along(tables)) {
    if (!data.table::is.data.table(tables[[i]])) tables[[i]] <- data.table::as.data.table(tables[[i]])
  }
  cols <- unique(unlist(lapply(tables, names), use.names = FALSE))
  n <- vapply(tables, nrow, integer(1))
  out <- vector("list", length(cols)); names(out) <- cols
  k <- 0L
  for (cc in cols) {
    # Freed columns are only reclaimed at a collection, and R grows the heap rather
    # than collect, so without this the peak stays ~2x the result (measured).
    k <- k + 1L
    if (k %% 20L == 0L) invisible(gc(verbose = FALSE))
    parts <- lapply(seq_along(tables), function(i) {
      v <- tables[[i]][[cc]]
      data.table::data.table(x = if (is.null(v)) rep(NA, n[i]) else v)
    })
    out[[cc]] <- data.table::rbindlist(parts, use.names = TRUE, fill = TRUE)[["x"]]
    rm(parts)
    for (i in seq_along(tables)) {
      if (cc %in% names(tables[[i]])) data.table::set(tables[[i]], j = cc, value = NULL)
    }
  }
  data.table::setDT(out)
  out
}

#' Write one table to a temp file for .bind_spilled(), keeping only its shape in memory
#'
#' Skills step 01 used to hold ~340 league-season tables in memory until the bind;
#' at 2.49M rows x 421 columns the process peaked at 13.6-14.6 GB on a 16 GB runner
#' (panna#475). Spilling each piece as it is built keeps the loop's memory flat.
#'
#' @param dt A data.frame / data.table.
#' @param dir Directory for the file (created if missing).
#' @return A list: `path`, `n` (rows), `cols` (names), `types` (typeof per column),
#'   `classes` (first class per column).
#' @keywords internal
.spill_piece <- function(dt, dir) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  types <- vapply(dt, typeof, character(1))
  classes <- vapply(dt, function(x) class(x)[1], character(1))
  basic <- c("logical", "integer", "numeric", "character")
  use_feather <- requireNamespace("arrow", quietly = TRUE) &&
    all(classes %in% basic) &&
    all(types %in% c("logical", "integer", "double", "character"))
  if (use_feather) {
    path <- tempfile("piece_", tmpdir = dir, fileext = ".ipc")
    # LZ4 Arrow IPC is ~15-30x faster than gzip RDS while keeping spill files compact.
    tryCatch(arrow::write_ipc_file(dt, path, compression = "lz4"),
             error = function(e) { unlink(path); stop(e) })
    tryCatch(arrow::default_memory_pool()$ReleaseUnused(), error = function(e) NULL)
    fmt <- "ipc"
  } else {
    path <- tempfile("piece_", tmpdir = dir, fileext = ".rds")
    # A failed write (disk full) leaves a partial file: remove it, then re-raise.
    tryCatch(saveRDS(dt, path, compress = FALSE),
             error = function(e) { unlink(path); stop(e) })
    fmt <- "rds"
  }
  list(path = path, format = fmt, n = nrow(dt), cols = names(dt),
       types = types, classes = classes)
}

#' Bind spilled pieces into one data.table, reading each piece once
#'
#' Pre-allocates every column at its final length and type, then reads the pieces
#' one at a time and writes their rows in place with data.table::set(), so the peak
#' is the result plus one piece. The result equals
#' `rbindlist(pieces, use.names = TRUE, fill = TRUE)` when every column is a plain
#' logical / integer / double / character vector and no column mixes character with
#' another type: column order is first appearance, the type is the widest of
#' logical < integer < double (character stays character, and a logical piece
#' beside it becomes character), and rows a piece lacks
#' are NA. Anything else (factors, Dates, list-columns, character mixed with
#' numbers) falls back to reading every piece and .rbindlist_freeing(), and says so.
#'
#' @param spilled List of `.spill_piece()` results, in bind order (NULLs skipped).
#' @param delete Remove each piece file after reading it.
#' @return A data.table.
#' @keywords internal
.bind_spilled <- function(spilled, delete = TRUE) {
  spilled <- Filter(Negate(is.null), spilled)
  if (!length(spilled)) return(data.table::data.table())
  .read_piece <- function(s) {
    if (identical(s$format, "ipc")) {
      arrow::read_ipc_file(s$path)
    } else {
      readRDS(s$path)
    }
  }
  on.exit(tryCatch(arrow::default_memory_pool()$ReleaseUnused(), error = function(e) NULL),
          add = TRUE)
  # One piece needs no bind, and reading it beside a pre-allocated copy would double it.
  if (length(spilled) == 1L) {
    out <- data.table::as.data.table(.read_piece(spilled[[1]]))
    if (delete) unlink(spilled[[1]]$path)
    return(out)
  }
  cols <- unique(unlist(lapply(spilled, `[[`, "cols"), use.names = FALSE))
  basic <- c("logical", "integer", "numeric", "character")
  ok <- TRUE; target <- character(length(cols)); names(target) <- cols
  rank <- c(logical = 1L, integer = 2L, double = 3L)
  for (cc in cols) {
    ty <- unlist(lapply(spilled, function(s) if (cc %in% s$cols) s$types[[cc]]), use.names = FALSE)
    cl <- unlist(lapply(spilled, function(s) if (cc %in% s$cols) s$classes[[cc]]), use.names = FALSE)
    # Text may sit beside logical (an all-NA piece): rbindlist makes it character too.
    if (!all(cl %in% basic) || (any(ty == "character") && !all(ty %in% c("character", "logical")))) { ok <- FALSE; break }
    target[[cc]] <- if (any(ty == "character")) "character" else names(rank)[max(rank[ty])]
  }
  if (!ok) {
    message("  .bind_spilled: a column is not a plain vector, or mixes text with numbers -- falling back to an in-memory bind")
    pieces <- lapply(spilled, .read_piece)
    if (delete) unlink(vapply(spilled, `[[`, "", "path"))
    return(.rbindlist_freeing(pieces))
  }
  N <- sum(vapply(spilled, `[[`, 0L, "n"))
  na_of <- list(logical = NA, integer = NA_integer_, double = NA_real_, character = NA_character_)
  # setDT, not as.data.table: the latter copies the whole pre-allocated table,
  # which put the peak back at 2.4x the result (measured).
  out <- lapply(target, function(t) rep(na_of[[t]], N))
  names(out) <- cols
  data.table::setDT(out)
  start <- 0L; k <- 0L
  for (s in spilled) {
    # Each piece read leaves garbage R collects late, so without this the heap
    # peak climbed piece by piece (measured: 934 -> 1,342 MB over 22 pieces while
    # memory in use stayed at 933 MB).
    k <- k + 1L
    if (k %% 10L == 0L) {
      tryCatch(arrow::default_memory_pool()$ReleaseUnused(), error = function(e) NULL)
      invisible(gc(verbose = FALSE))
    }
    if (s$n > 0L) {
      p <- .read_piece(s)
      idx <- start + seq_len(s$n)
      for (cc in s$cols) {
        v <- p[[cc]]
        if (typeof(v) != target[[cc]]) storage.mode(v) <- target[[cc]]
        data.table::set(out, i = idx, j = cc, value = v)
      }
      rm(p)
    }
    if (delete) unlink(s$path)
    start <- start + s$n
  }
  out
}

#' Season-wide piero percentile for a game-logs table
#'
#' Rank of each player's summed `piero` over every row in `game_logs`, scaled to
#' 0-100 (ties take the lowest rank). A player with no `piero` in any game gets
#' NA rather than a total of 0 ranked mid-table. This is the same formula
#' `10b_export_game_logs.R` applies, but it is only a season-wide rank when
#' `game_logs` holds the whole season: a part built from a subset of leagues
#' ranks its players among themselves, so the table that joins the parts must
#' call this again (panna#507).
#'
#' @param game_logs data.table with `player_id`, `piero` and `piero_percentile`;
#'   modified by reference.
#' @return `game_logs`, invisibly, with `piero_percentile` recomputed. Returned
#'   unchanged when `piero` or `piero_percentile` is absent.
#' @noRd
recompute_piero_percentile <- function(game_logs) {
  if (!all(c("player_id", "piero", "piero_percentile") %in% names(game_logs))) {
    return(invisible(game_logs))
  }
  pt <- game_logs[, .(total_piero = if (all(is.na(piero))) NA_real_ else
                        sum(piero, na.rm = TRUE)), by = player_id]
  pt[, pp := round(100 * rank(total_piero, ties.method = "min", na.last = "keep") /
                     sum(!is.na(total_piero)), 1)]
  game_logs[pt, piero_percentile := i.pp, on = "player_id"]
  invisible(game_logs)
}
