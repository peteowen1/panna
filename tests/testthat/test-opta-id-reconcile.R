# panna#541: events carry a second, events-only id for some players

.mk_feed <- function(match_id, team = "t1", extra_ev_id = NULL, drop_lineup_id = NULL) {
  ids <- sprintf("p%02d", 1:22)
  lineups <- data.frame(match_id = match_id, team_id = rep(c("t1", "t2"), each = 11),
                        player_id = ids, player_name = paste("Player", LETTERS[1:22]),
                        minutes_played = 90, stringsAsFactors = FALSE)
  ev_ids <- ids
  if (!is.null(extra_ev_id)) ev_ids[ev_ids == drop_lineup_id] <- extra_ev_id
  events <- data.frame(match_id = match_id, team_id = rep(c("t1", "t2"), each = 11),
                       player_id = ev_ids, player_name = paste("Player", LETTERS[1:22]),
                       stringsAsFactors = FALSE)
  list(events = events, lineups = lineups)
}

test_that("a repeated, unambiguous event-only id is mapped to the lineup id", {
  a <- .mk_feed("m1", extra_ev_id = "ZZ", drop_lineup_id = "p03")
  b <- .mk_feed("m2", extra_ev_id = "ZZ", drop_lineup_id = "p03")
  c <- .mk_feed("m3")                                   # clean match: p03 under its own id
  events  <- rbind(a$events, b$events, c$events)
  lineups <- rbind(a$lineups, b$lineups, c$lineups)
  m <- build_event_lineup_id_map(events, lineups, verbose = FALSE)
  expect_equal(nrow(m), 2L)
  expect_setequal(m$match_id, c("m1", "m2"))
  expect_true(all(m$event_player_id == "ZZ" & m$lineup_player_id == "p03"))
  fixed <- apply_event_lineup_id_map(events, m)
  expect_false("ZZ" %in% fixed$player_id)
  expect_equal(sum(fixed$player_id == "p03"), 3L)       # one event row per match
  # idempotent, and a table with no match in the map is untouched
  expect_equal(apply_event_lineup_id_map(fixed, m), fixed)
  expect_identical(apply_event_lineup_id_map(events, m[0, ]), events)
})

test_that("a pair seen in one match only is not mapped", {
  a <- .mk_feed("m1", extra_ev_id = "ZZ", drop_lineup_id = "p03")
  m <- build_event_lineup_id_map(a$events, a$lineups, verbose = FALSE)
  expect_equal(nrow(m), 0L)
  expect_equal(nrow(build_event_lineup_id_map(a$events, a$lineups, min_matches = 1L, verbose = FALSE)), 1L)
})

test_that("an ambiguous team-match (two lineup ids unmatched) is left alone", {
  a <- .mk_feed("m1", extra_ev_id = "ZZ", drop_lineup_id = "p03")
  b <- .mk_feed("m2", extra_ev_id = "ZZ", drop_lineup_id = "p03")
  for (f in list(a, b)) NULL
  # second unmatched lineup player on the same team in each match
  ev <- rbind(a$events, b$events); lu <- rbind(a$lineups, b$lineups)
  ev$player_id[ev$player_id == "p04"] <- "YY"
  ev$player_name[ev$player_id %in% c("ZZ", "YY")] <- c("Someone", "Else")[1]  # names disagree
  m <- build_event_lineup_id_map(ev, lu, verbose = FALSE)
  expect_equal(nrow(m), 0L)
})

test_that("a thin event feed is never paired", {
  a <- .mk_feed("m1", extra_ev_id = "ZZ", drop_lineup_id = "p03")
  b <- .mk_feed("m2", extra_ev_id = "ZZ", drop_lineup_id = "p03")
  ev <- rbind(a$events, b$events); lu <- rbind(a$lineups, b$lineups)
  ev <- ev[ev$team_id == "t1", ]                         # 11 players with events per match
  expect_equal(nrow(build_event_lineup_id_map(ev, lu, verbose = FALSE)), 0L)
})

test_that("an unused substitute (0 minutes) does not pair with an event-only id", {
  a <- .mk_feed("m1", extra_ev_id = "ZZ", drop_lineup_id = "p03")
  b <- .mk_feed("m2", extra_ev_id = "ZZ", drop_lineup_id = "p03")
  lu <- rbind(a$lineups, b$lineups); ev <- rbind(a$events, b$events)
  lu$minutes_played[lu$player_id == "p03"] <- 0
  expect_equal(nrow(build_event_lineup_id_map(ev, lu, verbose = FALSE)), 0L)
})

test_that("missing columns give an empty map, not an error", {
  expect_equal(nrow(build_event_lineup_id_map(data.frame(match_id = "m"), data.frame(match_id = "m"))), 0L)
  expect_equal(nrow(build_event_lineup_id_map(NULL, NULL)), 0L)
})

test_that("a remapped id gives the lineup player a game row (aggregate with include_lineup_only)", {
  a <- .mk_feed("m1", extra_ev_id = "ZZ", drop_lineup_id = "p03")
  b <- .mk_feed("m2", extra_ev_id = "ZZ", drop_lineup_id = "p03")
  ev <- rbind(a$events, b$events); lu <- rbind(a$lineups, b$lineups)
  m <- build_event_lineup_id_map(ev, lu, verbose = FALSE)
  spadl <- data.frame(match_id = ev$match_id, team_id = ev$team_id, player_id = ev$player_id,
                      player_name = ev$player_name, action_type = "pass", player_credit = 0.1,
                      receiver_player_id = ev$player_id[c(2:nrow(ev), 1)], stringsAsFactors = FALSE)
  spadl2 <- apply_event_lineup_id_map(spadl, m)
  expect_false(any(c(spadl2$player_id, spadl2$receiver_player_id) == "ZZ"))
  agg <- aggregate_player_game_epv(spadl2, lu)
  expect_true(all(c("m1", "m2") %in% agg$match_id[agg$player_id == "p03"]))
  expect_false("ZZ" %in% agg$player_id)
})

test_that("two unmatched players on one team are paired by exact name", {
  a <- .mk_feed("m1"); b <- .mk_feed("m2")
  ev <- rbind(a$events, b$events); lu <- rbind(a$lineups, b$lineups)
  ev$player_id[ev$player_id == "p03"] <- "ZZ"
  ev$player_id[ev$player_id == "p04"] <- "YY"
  ev$player_name[ev$player_id == "YY"] <- "Pláyer  D."   # accents/punctuation do not matter
  m <- build_event_lineup_id_map(ev, lu, verbose = FALSE)
  expect_equal(nrow(m), 4L)
  expect_equal(unique(m$lineup_player_id[m$event_player_id == "ZZ"]), "p03")
  expect_equal(unique(m$lineup_player_id[m$event_player_id == "YY"]), "p04")
  # names that do not agree leave the two-and-two team alone
  ev$player_name[ev$player_id %in% c("ZZ", "YY")] <- "Someone"
  expect_equal(nrow(build_event_lineup_id_map(ev, lu, verbose = FALSE)), 0L)
})

test_that("events with a blank player_id are never mapped", {
  a <- .mk_feed("m1"); b <- .mk_feed("m2")
  ev <- rbind(a$events, b$events); lu <- rbind(a$lineups, b$lineups)
  ev$player_id[ev$player_id == "p03"] <- ""
  expect_equal(nrow(build_event_lineup_id_map(ev, lu, verbose = FALSE)), 0L)
})
