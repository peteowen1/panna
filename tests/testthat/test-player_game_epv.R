# Tests for aggregate_player_game_epv()

test_that("aggregate_player_game_epv groups by match_id", {
  # Synthetic SPADL: 2 matches, 2 players each

  spadl <- data.frame(
    player_id = c("p1", "p1", "p2", "p2", "p1", "p1", "p2", "p2"),
    player_name = c("Alice", "Alice", "Bob", "Bob", "Alice", "Alice", "Bob", "Bob"),
    team_id = c("t1", "t1", "t1", "t1", "t1", "t1", "t1", "t1"),
    match_id = c("m1", "m1", "m1", "m1", "m2", "m2", "m2", "m2"),
    action_type = c("pass", "shot", "tackle", "pass", "pass", "pass", "shot", "take_on"),
    player_credit = c(0.1, 0.3, -0.05, 0.15, 0.2, 0.1, 0.4, 0.08),
    stringsAsFactors = FALSE
  )

  result <- aggregate_player_game_epv(spadl)

  # Should have 4 rows: 2 players x 2 matches

  expect_equal(nrow(result), 4)

  # Check Alice in m1: actor credit = 0.1 + 0.3 = 0.4
  alice_m1 <- result[result$player_id == "p1" & result$match_id == "m1", ]
  expect_equal(alice_m1$epv_as_actor, 0.4)
  expect_equal(alice_m1$n_actions, 2L)
  expect_equal(alice_m1$epv_passing, 0.1)
  expect_equal(alice_m1$epv_shooting, 0.3)

  # Check Alice in m2: actor credit = 0.2 + 0.1 = 0.3

  alice_m2 <- result[result$player_id == "p1" & result$match_id == "m2", ]
  expect_equal(alice_m2$epv_as_actor, 0.3)
  expect_equal(alice_m2$epv_passing, 0.3)
})

test_that("aggregate_player_game_epv handles receiver credit", {
  spadl <- data.frame(
    player_id = c("p1", "p1"),
    player_name = c("Alice", "Alice"),
    team_id = c("t1", "t1"),
    match_id = c("m1", "m1"),
    action_type = c("pass", "pass"),
    player_credit = c(0.1, 0.2),
    receiver_player_id = c("p2", "p2"),
    receiver_player_name = c("Bob", "Bob"),
    receiver_credit = c(0.05, 0.08),
    stringsAsFactors = FALSE
  )

  result <- aggregate_player_game_epv(spadl)

  bob <- result[result$player_id == "p2" & result$match_id == "m1", ]
  expect_equal(bob$epv_as_receiver, 0.13)
})

test_that("aggregate_player_game_epv computes offensive/defensive split", {
  spadl <- data.frame(
    player_id = rep("p1", 4),
    player_name = rep("Alice", 4),
    team_id = rep("t1", 4),
    match_id = rep("m1", 4),
    action_type = c("pass", "shot", "take_on", "tackle"),
    player_credit = c(0.1, 0.3, 0.05, -0.02),
    stringsAsFactors = FALSE
  )

  result <- aggregate_player_game_epv(spadl)
  expect_equal(nrow(result), 1)

  # Offensive = passing + shooting + dribbling = 0.1 + 0.3 + 0.05
  expect_equal(result$epv_offensive, 0.45)

  # Defensive = defending + duel_blame = -0.02 + 0

  expect_equal(result$epv_defensive, -0.02)
})

test_that("aggregate_player_game_epv computes per-90 with lineups", {
  spadl <- data.frame(
    player_id = c("p1", "p1"),
    player_name = c("Alice", "Alice"),
    team_id = c("t1", "t1"),
    match_id = c("m1", "m1"),
    action_type = c("pass", "shot"),
    player_credit = c(0.1, 0.2),
    stringsAsFactors = FALSE
  )

  lineups <- data.frame(
    player_id = "p1",
    match_id = "m1",
    minutes_played = 45,
    position = "MID",
    stringsAsFactors = FALSE
  )

  result <- aggregate_player_game_epv(spadl, lineups = lineups)
  expect_true("minutes_played" %in% names(result))
  expect_true("epv_total_p90" %in% names(result))

  # EPV total = 0.3, minutes = 45, per-90 = 0.3 / (45/90) = 0.6
  expect_equal(result$epv_total_p90, 0.6)
})

test_that("aggregate_player_game_epv handles opponent credit", {
  spadl <- data.frame(
    player_id = c("p1", "p2"),
    player_name = c("Alice", "Bob"),
    team_id = c("t1", "t2"),
    match_id = c("m1", "m1"),
    action_type = c("take_on", "tackle"),
    player_credit = c(0.1, -0.05),
    opponent_player_id = c("p2", "p1"),
    opponent_player_name = c("Bob", "Alice"),
    opponent_credit = c(-0.08, 0.03),
    stringsAsFactors = FALSE
  )

  result <- aggregate_player_game_epv(spadl)

  # Bob gets duel_blame = -0.08 (from Alice's take_on)
  bob <- result[result$player_id == "p2" & result$match_id == "m1", ]
  expect_equal(bob$epv_duel_blame, -0.08)

  # Alice gets duel_blame = 0.03 (from Bob's tackle — positive, she won)
  alice <- result[result$player_id == "p1" & result$match_id == "m1", ]
  expect_equal(alice$epv_duel_blame, 0.03)
})

test_that("aggregate_player_game_epv position centering works", {
  spadl <- data.frame(
    player_id = c("p1", "p2", "p3"),
    player_name = c("Alice", "Bob", "Charlie"),
    team_id = c("t1", "t1", "t1"),
    match_id = c("m1", "m1", "m1"),
    action_type = c("pass", "pass", "tackle"),
    player_credit = c(0.3, 0.1, -0.05),
    stringsAsFactors = FALSE
  )

  lineups <- data.frame(
    player_id = c("p1", "p2", "p3"),
    match_id = c("m1", "m1", "m1"),
    minutes_played = c(90, 90, 90),
    position = c("MID", "MID", "DEF"),
    stringsAsFactors = FALSE
  )

  result <- aggregate_player_game_epv(spadl, lineups = lineups,
                                       position_center = TRUE)
  expect_true("epv_adj" %in% names(result))

  # Two MIDs: Alice=0.3, Bob=0.1 → mean=0.2
  # epv_adj for Alice = 0.3 - 0.2 = 0.1
  alice <- result[result$player_id == "p1", ]
  expect_equal(alice$epv_adj, 0.1)
})

test_that("aggregate_player_game_epv gives NA per-90 without lineup minutes (R114)", {
  spadl <- data.frame(
    player_id = c("p1", "p2"), player_name = c("Alice", "Bob"),
    team_id = "t1", match_id = "m1", action_type = c("pass", "pass"),
    player_credit = c(0.3, 0.3), stringsAsFactors = FALSE
  )
  lineups <- data.frame(player_id = "p1", match_id = "m1", minutes_played = 45,
                        position = "MID", stringsAsFactors = FALSE)
  expect_message(result <- aggregate_player_game_epv(spadl, lineups = lineups),
                 "have no lineup minutes", fixed = TRUE)
  expect_equal(result$epv_total_p90[result$player_id == "p1"], 0.6)
  expect_true(is.na(result$epv_total_p90[result$player_id == "p2"]))  # was 0.3 * 90 = 27
})

test_that("epv_shot_stopping is the keeper_save subset of epv_keeping and moves no headline number (#210)", {
  spadl <- data.frame(
    player_id = rep("gk", 5),
    player_name = rep("Keeper", 5),
    team_id = rep("t1", 5),
    match_id = rep("m1", 5),
    action_type = c("keeper_save", "keeper_save", "keeper_claim", "pass", "tackle"),
    player_credit = c(0.20, 0.10, 0.04, 0.03, -0.01),
    stringsAsFactors = FALSE
  )
  r <- aggregate_player_game_epv(spadl)

  expect_equal(r$epv_shot_stopping, 0.30)
  # epv_keeping stays the goalkeeping total (handling + saves)
  expect_equal(r$epv_keeping, 0.34)
  expect_equal(r$epv_keeping - r$epv_shot_stopping, 0.04)  # handling
  expect_equal(r$epv_passing, 0.03)
  expect_equal(r$epv_defending, -0.01)
  # Subset, not an extra bucket: the roll-up still reconciles and is unchanged
  expect_equal(r$epv_defensive, -0.01 + 0.34)
  expect_equal(r$epv_offensive + r$epv_defensive, r$epv_total)

  # Players with no saves get 0, not NA
  r2 <- aggregate_player_game_epv(spadl[4:5, ])
  expect_equal(r2$epv_shot_stopping, 0)
})

test_that("include_lineup_only adds a zero row for a player on the pitch with no action (panna#540)", {
  spadl <- data.frame(
    player_id = c("p1", "p1"), player_name = c("Alice", "Alice"), team_id = c("t1", "t1"),
    match_id = c("m1", "m1"), action_type = c("pass", "shot"), player_credit = c(0.1, 0.3),
    stringsAsFactors = FALSE
  )
  lineups <- data.frame(
    player_id = c("p1", "p3", "p4", "p5"), player_name = c("Alice", "Cara", "Dan", "Eve"),
    team_id = "t1", match_id = c("m1", "m1", "m1", "m2"),
    minutes_played = c(90, 2, 0, 90), stringsAsFactors = FALSE
  )
  off <- aggregate_player_game_epv(spadl, lineups)
  expect_false("p3" %in% off$player_id)                       # default unchanged
  # p6 has 90 lineup minutes but no event under that id (an id mismatch): no row
  lineups <- rbind(lineups, data.frame(player_id = "p6", player_name = "Fay", team_id = "t1",
                                       match_id = "m1", minutes_played = 90))
  ev <- data.frame(match_id = c("m1", "m1", "m1", "m2"), player_id = c("p1", "p3", "p4", "p5"))
  expect_error(aggregate_player_game_epv(spadl, lineups, include_lineup_only = TRUE), "event_players")
  on <- aggregate_player_game_epv(spadl, lineups, include_lineup_only = TRUE, event_players = ev)
  expect_false("p6" %in% on$player_id)                         # not in the event feed -> no row
  cara <- on[on$player_id == "p3", ]
  expect_equal(nrow(cara), 1L)                                 # on the pitch, no action -> a row
  expect_equal(cara$epv_total, 0)
  expect_equal(cara$n_actions, 0L)
  expect_equal(cara$minutes_played, 2)
  expect_equal(cara$team_id, "t1")
  expect_false("p4" %in% on$player_id)                         # 0 minutes -> no row
  expect_false("p5" %in% on$player_id)                         # match with no actions -> no row
  expect_equal(on[on$player_id == "p1", ]$epv_total, 0.4)      # existing rows untouched
})
