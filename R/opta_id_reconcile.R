# Reconcile player ids between the Opta lineups and the Opta event feed (panna#541).
#
# For some players the event feed carries a second Opta id that appears in
# events only, in a handful of matches (Hamad Al Yami, SAU: lineup id
# 27jg2mdz..., 46 events under b8ic8ak0... in match d680up6m...). The lineup
# id is the long-lived one: it appears in lineups across every season and
# competition, and in the events of the player's other matches. The event-only
# id never appears in a lineup, so his minutes and his actions never meet and
# the player-match has no game-log row.

#' Map event-only player ids to the lineup id of the same player
#'
#' In a match whose event feed is full (\code{min_feed_players}+ players with
#' events), looks per team for lineup players with minutes but no event under
#' their id, and event ids that no lineup row of the match carries. They are
#' taken to be one player when the team has exactly one of each, or when the
#' names agree exactly (accents, case and punctuation aside), which settles a
#' team with several such players in one match. The pairing is kept only if the
#' same (lineup id, event id) pair shows up in \code{min_matches}+ matches of
#' the data handed in, so a one-off coincidence (an unused sub, a stray id)
#' never remaps anything. Events with a blank player_id are not touched.
#'
#' Names are returned for review; they decide only the exact-agreement rule,
#' since the event feed spells some differently ("Ali Al Mazyadi" / "Ali Al
#' Mazidi") and leaves others blank.
#'
#' @param events Raw match events with match_id, team_id, player_id
#'   (optionally player_name).
#' @param lineups Lineups with match_id, team_id, player_id, minutes_played
#'   (optionally player_name).
#' @param min_matches Matches a pair must repeat in to be kept. Default 2.
#' @param min_feed_players A match counts as a full feed with this many distinct
#'   players with events. Default 20.
#' @param verbose Print a one-line count and the pairs.
#'
#' @return data.table (match_id, event_player_id, lineup_player_id, team_id,
#'   lineup_name, event_name), one row per remapped match; zero rows when
#'   nothing pairs.
#' @keywords internal
#' @noRd
build_event_lineup_id_map <- function(events, lineups, min_matches = 2L,
                                       min_feed_players = 20L, verbose = TRUE) {
  empty <- data.table::data.table(match_id = character(), event_player_id = character(),
                                  lineup_player_id = character(), team_id = character(),
                                  lineup_name = character(), event_name = character())
  need_ev <- c("match_id", "team_id", "player_id")
  need_lu <- c("match_id", "team_id", "player_id", "minutes_played")
  if (is.null(events) || is.null(lineups) ||
      !all(need_ev %in% names(events)) || !all(need_lu %in% names(lineups))) {
    return(empty)
  }

  ev_name <- if ("player_name" %in% names(events)) "player_name" else NULL
  ev <- data.table::as.data.table(events)[
    !is.na(player_id) & player_id != "", c(need_ev, ev_name), with = FALSE]
  if (is.null(ev_name)) ev[, player_name := NA_character_]
  ev <- ev[, .(player_name = player_name[!is.na(player_name) & player_name != ""][1L]),
           by = .(match_id, team_id, player_id)]

  lu_name <- if ("player_name" %in% names(lineups)) "player_name" else NULL
  lu <- data.table::as.data.table(lineups)[, c(need_lu, lu_name), with = FALSE]
  if (is.null(lu_name)) lu[, player_name := NA_character_]
  lu <- unique(lu, by = c("match_id", "player_id"))

  full_feed <- ev[, .(n = data.table::uniqueN(player_id)), by = match_id][n >= min_feed_players, match_id]

  # Lineup players with minutes and no event under their id, in full-feed matches.
  missing_lu <- lu[match_id %in% full_feed & !is.na(minutes_played) & minutes_played > 0][
    !ev[, .(match_id, player_id)], on = c("match_id", "player_id")]
  # Event ids no lineup row of the match carries.
  ev_only <- ev[match_id %in% full_feed][!lu[, .(match_id, player_id)], on = c("match_id", "player_id")]
  if (!nrow(missing_lu) || !nrow(ev_only)) return(empty)

  data.table::setnames(ev_only, c("player_id", "player_name"), c("event_player_id", "event_name"))
  data.table::setnames(missing_lu, c("player_id", "player_name"), c("lineup_player_id", "lineup_name"))
  # Pairing rule 1: the team has exactly one unmatched lineup player and exactly
  # one event-only id. Rule 2 (resolves teams with several of each, e.g. two
  # such players in one match): the names agree exactly once accents, case and
  # punctuation are stripped. Rule 2 wins where they disagree.
  one_lu <- missing_lu[, if (.N == 1L) .SD, by = .(match_id, team_id)]
  one_ev <- ev_only[, if (.N == 1L) .SD, by = .(match_id, team_id)]
  by_count <- if (nrow(one_lu) && nrow(one_ev)) {
    merge(one_lu[, .(match_id, team_id, lineup_player_id, lineup_name)],
          one_ev[, .(match_id, team_id, event_player_id, event_name)],
          by = c("match_id", "team_id"))
  }
  missing_lu[, name_key := .norm_person_name(lineup_name)]
  ev_only[, name_key := .norm_person_name(event_name)]
  by_name <- merge(missing_lu[name_key != "", .(match_id, team_id, lineup_player_id, lineup_name, name_key)],
                   ev_only[name_key != "", .(match_id, team_id, event_player_id, event_name, name_key)],
                   by = c("match_id", "team_id", "name_key"))
  by_name[, c("n_l", "n_e") := .(.N, .N), by = .(match_id, lineup_player_id)]
  by_name <- by_name[n_l == 1L][, n_e := .N, by = .(match_id, event_player_id)][n_e == 1L]
  by_name[, c("name_key", "n_l", "n_e") := NULL]
  pairs <- data.table::rbindlist(list(by_name, by_count), use.names = TRUE)
  pairs <- unique(pairs, by = c("match_id", "lineup_player_id"))
  pairs <- unique(pairs, by = c("match_id", "event_player_id"))
  if (!nrow(pairs)) return(empty)

  pairs[, n_matches := .N, by = .(lineup_player_id, event_player_id)]
  # A lineup id paired with two different event ids (or the reverse) is not
  # one player with one duplicate: drop both sides.
  pairs[, n_ev_ids := data.table::uniqueN(event_player_id), by = lineup_player_id]
  pairs[, n_lu_ids := data.table::uniqueN(lineup_player_id), by = event_player_id]
  out <- pairs[n_matches >= min_matches & n_ev_ids == 1L & n_lu_ids == 1L]
  out[, c("n_matches", "n_ev_ids", "n_lu_ids") := NULL]
  data.table::setcolorder(out, names(empty))

  if (verbose && nrow(out)) {
    summ <- out[, .(matches = .N, lineup_name = lineup_name[1L], event_name = event_name[1L]),
                by = .(lineup_player_id, event_player_id)][order(-matches)]
    message(sprintf("    id reconcile: %d player-match(es) across %d player(s) had their events under a second id; remapped to the lineup id (panna#541)",
                    nrow(out), nrow(summ)))
    for (i in seq_len(min(nrow(summ), 10L))) {
      message(sprintf("      %s -> %s  (%d matches; lineup '%s', events '%s')",
                      summ$event_player_id[i], summ$lineup_player_id[i], summ$matches[i],
                      summ$lineup_name[i], ifelse(is.na(summ$event_name[i]), "", summ$event_name[i])))
    }
  }
  out
}


#' Apply an event-id -> lineup-id map to a table of events or SPADL actions
#'
#' Rewrites \code{player_id} (and \code{receiver_player_id} when present) from
#' the event-only id to the lineup id, in the matches the map lists and nowhere
#' else. Idempotent, so it can be run on both the raw events and a cached SPADL
#' built from the old ids.
#'
#' @param x Data frame with match_id and the id columns.
#' @param id_map Output of \code{build_event_lineup_id_map()}.
#' @param id_cols Columns holding player ids.
#' @return \code{x} with the ids replaced (same class as given).
#' @keywords internal
#' @noRd
apply_event_lineup_id_map <- function(x, id_map, id_cols = c("player_id", "receiver_player_id")) {
  if (is.null(id_map) || !nrow(id_map) || is.null(x)) return(x)
  key <- paste(id_map$match_id, id_map$event_player_id)
  to  <- id_map$lineup_player_id
  rows <- which(x$match_id %in% id_map$match_id)  # a few matches: keep the paste() small
  if (!length(rows)) return(x)
  for (col in intersect(id_cols, names(x))) {
    hit <- match(paste(x$match_id[rows], x[[col]][rows]), key)
    ok <- !is.na(hit)
    if (any(ok)) x[[col]][rows[ok]] <- to[hit[ok]]
  }
  x
}


#' Name key for comparing a lineup name with an event-feed name
#' @param x Character vector.
#' @return Lower-case letters only, accents folded; "" for NA.
#' @keywords internal
#' @noRd
.norm_person_name <- function(x) {
  x <- iconv(ifelse(is.na(x), "", x), to = "ASCII//TRANSLIT")
  x[is.na(x)] <- ""
  gsub("[^a-z]", "", tolower(x))
}
