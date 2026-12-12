# .ng_breakdown(): a published player-match's categories add up exactly to its
# net_goals, and the gate refuses anything that does not.

ng_bd_fixture <- function() {
  # Match m1, team A: p1 and p2 published, p3 (unused sub) not. Team B: q1.
  pay <- data.table::data.table(
    match_id  = "m1",
    player_id = c("p1", "p1", "p2", "p2", "p3", "q1", "q1"),
    team_id   = c("A", "A", "A", "A", "A", "B", "B"),
    play_type = c("pass", "shot", "tackle", "pass", "pass", "shot", "clearance"),
    role      = c("actor", "shot_strike", "actor", "receiver", "actor", "defender", "actor"),
    value_own = c(0.10, 0.30, 0.05, -0.02, 0.04, -0.20, 0.07))
  pre <- pay[, .(net_goals = sum(value_own)), by = .(match_id, player_id, team_id)]
  pre[, minutes_played := c(90, 30, 0, 90)]
  # Fold p3's 0.04 to p1/p2 by minutes (90:30), then anchor.
  pub <- data.table::data.table(match_id = "m1", player_id = c("p1", "p2", "q1"),
                                team_id = c("A", "A", "B"))
  pub[, net_goals := c(0.40 + 0.03, 0.03 + 0.01, -0.13)]
  pub[, ng_recon := c(0.2, 0.1, -0.05)]
  pub[, net_goals := net_goals + ng_recon]
  list(pay = pay, pre = pre, pub = pub)
}

test_that("parts add up to published net_goals, with fold and anchor as their own rows", {
  f <- ng_bd_fixture()
  out <- .ng_breakdown(f$pay, f$pre, f$pub)
  tot <- out[, .(v = sum(value)), by = .(match_id, player_id)]
  m <- merge(tot, f$pub, by = c("match_id", "player_id"))
  expect_equal(m$v, m$net_goals, tolerance = 1e-12)
  expect_false("p3" %in% out$player_id)
  expect_equal(out[player_id == "p1" & category == "Share of unlisted team-mates", value], 0.03)
  expect_equal(out[player_id == "p1" & category == "Anchor to the real goal difference", value], 0.2)
  expect_equal(out[player_id == "p1" & category == "Shooting: placement (xG to xGOT)", value], 0.30)
  expect_equal(out[player_id == "q1" & category == "Stopping shots", value], -0.20)
})

test_that("float noise in the fold remainder is not a row", {
  f <- ng_bd_fixture()
  # q1's team has no unlisted players, so nothing is folded to q1; 1e-16 stands
  # in for the rounding left by net_goals - ng_recon - pre.
  f$pub[player_id == "q1", net_goals := net_goals + 1e-16]
  out <- .ng_breakdown(f$pay, f$pre, f$pub)
  expect_equal(nrow(out[player_id == "q1" & category == "Share of unlisted team-mates"]), 0L)
  expect_equal(out[player_id == "p1" & category == "Share of unlisted team-mates", value], 0.03)
})

test_that("a fold that does not match the unlisted players' value is refused", {
  f <- ng_bd_fixture()
  f$pub[player_id == "p1", net_goals := net_goals + 0.01]   # extra value from nowhere
  expect_error(.ng_breakdown(f$pay, f$pre, f$pub), "unlisted team-mates", class = "panna_ng_breakdown_mismatch")
})

test_that("a payment table that disagrees with ng_player_game is refused", {
  f <- ng_bd_fixture()
  f$pay[1, value_own := 0.5]     # pre_fold was built from the old value
  expect_error(.ng_breakdown(f$pay, f$pre, f$pub), "do not add up", class = "panna_ng_breakdown_mismatch")
})

test_that("a team with no published rows does not trip the fold check", {
  f <- ng_bd_fixture()
  extra <- data.table::data.table(match_id = "m1", player_id = "z1", team_id = "C",
                                  net_goals = 0.5, minutes_played = 90)
  f$pre <- rbind(f$pre, extra)
  expect_silent(out <- .ng_breakdown(f$pay, f$pre, f$pub))
  expect_false("z1" %in% out$player_id)
})

test_that("play types map role first", {
  expect_equal(.ng_play_type(c("shot", "shot", "pass", "pass", "keeper_save"),
                             c("shot_finish", "defender", "receiver", "actor", "actor")),
               c("Shooting: against the keeper", "Stopping shots", "Receiving a pass",
                 "Passing", "Keeper: handling"))
})

test_that("player season totals sum each player's matches across competitions", {
  bd <- data.table::data.table(
    match_id  = c("m1", "m1", "m2", "m3", "m3"),
    player_id = c("p1", "p1", "p1", "p2", "p1"),
    category  = c("Passing", "Team pool share", "Passing", "Passing", "Passing"),
    value     = c(0.1, -0.05, 0.2, 0.3, 0.4))
  out <- .ng_breakdown_players(bd)
  expect_setequal(out$player_id, c("p1", "p1", "p2")); expect_false(is.unsorted(out$bucket))
  expect_equal(out[player_id == "p1" & category == "Passing", value], 0.7)
  expect_equal(unique(out[player_id == "p1", games]), 3L)
  expect_equal(unique(out[player_id == "p1", net_goals]), 0.65)
  expect_error(.ng_breakdown_players(bd[0]), "No breakdown rows")
})

test_that("player bucket matches the website's twin on known ids", {
  # Values computed by ngPlayerBucket() in football/player.qmd; if either side
  # changes, the page stops finding players.
  expect_identical(.ng_player_bucket(c("1ehcji0j9s8b0qsj8v5zinjvu", "5ilkkfbsss0bxd6ttdlqg0uz9", "a", "")),
                   c(205969L, 498678L, 97L, 0L))
  expect_true(all(.ng_player_bucket(c("zzzzzzzzzzzzzzzzzzzzzzzzz", "5ilkkfbsss0bxd6ttdlqg0uz9")) < 1000003L))
})


test_that(".ng_breakdown_baselines computes position and ALL baselines with full-match denominators", {
  bd <- data.table::data.table(
    match_id  = c("m1", "m1", "m2", "m1", "m1"),
    player_id = c("p1", "p1", "p1", "p2", "p2"),
    category  = c("Passing", "Shooting: placement (xG to xGOT)", "Passing", "Passing", "Stopping shots"),
    value     = c(0.10, 0.20, 0.06, 0.02, 0.08)
  )
  gl <- data.table::data.table(
    match_id = c("m1", "m2", "m1"),
    player_id = c("p1", "p1", "p2"),
    pos_grp = c("FWD", "FWD", "GK"),
    total_minutes = c(90, 45, 90)
  )
  bl <- .ng_breakdown_baselines(bd, gl)
  expect_true(all(c("FWD", "GK", "ALL") %in% bl$position))
  # FWD has 2 games (135 min): Passing sum 0.16 -> per_game 0.08, Shooting sum 0.20 -> per_game 0.10
  expect_equal(bl[position == "FWD" & category == "Passing", per_game], 0.08, tolerance = 1e-5)
  expect_equal(bl[position == "FWD" & category == "Shooting: placement (xG to xGOT)", per_game], 0.10, tolerance = 1e-5)
  expect_equal(bl[position == "FWD", sum(per_game)], 0.18, tolerance = 1e-5)
  # ALL has 3 games (225 min): total value 0.46 -> sum(per_game) = 0.46 / 3
  expect_equal(bl[position == "ALL", sum(per_game)], 0.46 / 3, tolerance = 1e-4)
})

test_that(".wpa_breakdown, .wpa_breakdown_players, and .wpa_breakdown_baselines conserve wpa_neutral", {
  act <- data.frame(
    match_id = "m1", action_id = 1:4,
    team_id = c("H", "A", "H", "H"), player_id = c("h1", "a1", "h2", "h3"),
    action_type = c("pass", "pass", "pass", "shot"),
    result = rep("success", 4), period_id = 1L, time_seconds = c(10, 20, 30, 40),
    stringsAsFactors = FALSE
  )
  wp <- data.frame(
    match_id = "m1", action_id = 1:4, team_id = c("H", "A", "H", "H"),
    wp = c(0.54, 0.40, 0.62, 0.70), wpa = c(0.10, 0.04, 0.10, 0.30),
    stringsAsFactors = FALSE
  )
  fx <- data.frame(match_id = "m1", home_team_id = "H", away_team_id = "A",
                   home_score = 1, away_score = 0, stringsAsFactors = FALSE)
  lu <- data.frame(
    match_id = "m1", player_id = c(paste0("h", 1:11), paste0("a", 1:11)),
    team_id = rep(c("H", "A"), each = 11),
    player_name = c(paste0("Home ", 1:11), paste0("Away ", 1:11)),
    position = rep(c("Goalkeeper", rep("Defender", 4), rep("Midfielder", 4), rep("Striker", 2)), 2),
    match_date = "2026-01-01", is_starter = TRUE, minutes_played = 90,
    sub_on_minute = 0, sub_off_minute = 0, competition = "ENG", season = "2025-2026",
    stringsAsFactors = FALSE
  )
  pg <- wpa_build_ledger(act, wp, fx, lu, keep_payments = TRUE, verbose = FALSE)
  pay <- attr(pg, "payments")
  bd <- .wpa_breakdown(pay, pg, pg)
  pl <- .wpa_breakdown_players(bd)
  expect_equal(pl[, sum(value), by = player_id][pg, on = "player_id", max(abs(V1 - wpa_neutral))], 0, tolerance = 1e-10)
  gl <- data.table::data.table(match_id = pg$match_id, player_id = pg$player_id,
                               position = lu$position[match(pg$player_id, lu$player_id)],
                               total_minutes = pg$minutes_played)
  bl <- .wpa_breakdown_baselines(bd, gl)
  expect_true(all(c("GK", "DEF", "MID", "FWD", "ALL") %in% bl$position))
})
