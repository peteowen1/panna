# Tests for enriched Opta event context:
# - type_id 22/23 excluded from SPADL (no (0, 0) "other" fallthrough)
# - type_id 70 (Injury Time Announcement, q277): causal stoppage clocks for WP/EPV
# - type_id 45 (Dribbled Past), 74 (Blocked Pass), 59 (Keeper Sweeper) attachment
# - type_id 2 + 55 (Offside Pass + Offside Provoked) 1:1 pairing
# - opt-in credit_45_blame in assign_epv_credit() (zero-sum, default untouched)

test_that("type_id 22 and 23 are excluded from SPADL", {
  expect_true(all(c(22L, 23L) %in% panna:::OPTA_NON_GAMEPLAY_TYPES))
})

test_that("extract_stoppage_time and add_stoppage_time_to_chains are strictly causal and wire into WP/EPV", {
  events <- data.frame(
    match_id = c("m1", "m1"),
    type_id = c(70L, 70L),
    period_id = c(1L, 2L),
    minute = c(45L, 90L),
    second = c(0L, 0L),
    qualifier_json = c('{"277":"3"}', '{"277":"8"}'),
    stringsAsFactors = FALSE
  )

  st <- panna::extract_stoppage_time(events, stoppage_buffer_sec = 30)
  expect_equal(nrow(st), 2L)
  expect_equal(st$added_minutes, c(3L, 8L))
  expect_equal(st$expected_end_seconds, c(2700 + 180 + 30, 5400 + 480 + 30))

  chains <- data.frame(
    match_id = rep("m1", 5),
    action_id = 1:5,
    period_id = c(1L, 1L, 2L, 2L, 2L),
    time_seconds = c(
      2600,  # P1 43:20 -> BEFORE board goes up at 2700 (causal: NA!)
      2760,  # P1 46:00 -> AFTER +3' board (exp_end = 2910 -> 150s left in 1H)
      5340,  # P2 89:00 -> BEFORE +8' board at 5400 (causal: NA! 60s left nominal)
      5460,  # P2 91:00 -> AFTER +8' board (exp_end = 5910 -> 450s left!)
      5880   # P2 98:00 -> 30s left
    ),
    team_id = rep("H", 5),
    start_x = rep(50, 5), start_y = rep(50, 5),
    end_x = rep(60, 5), end_y = rep(50, 5),
    action_type = rep("pass", 5),
    result = rep("success", 5),
    is_own_goal = rep(FALSE, 5),
    xg = rep(0, 5),
    epv = rep(0.02, 5),
    stringsAsFactors = FALSE
  )

  ch <- panna::add_stoppage_time_to_chains(chains, events, stoppage_buffer_sec = 30)
  expect_true(is.na(ch$stoppage_announced_sec[1]))
  expect_equal(ch$stoppage_announced_sec[2], 180)
  expect_true(is.na(ch$stoppage_announced_sec[3]))
  expect_equal(ch$stoppage_announced_sec[4], 480)
  # Smooth Bayesian clock: prior 1H=175s (2875-2600=275), prior 2H=330s (5730-5340=390)
  expect_equal(ch$est_period_remaining_sec, c(275, 150, 390, 450, 30))
  expect_equal(ch$est_match_remaining_sec, c(275 + 2700 + 330, 150 + 2700 + 330, 390, 450, 30))

  # Default WP (use_stoppage_time = FALSE): clamps 91:00 and 98:00 to 0
  ht <- data.frame(match_id = "m1", home_team_id = "H", stringsAsFactors = FALSE)
  wp_def <- panna::create_wp_features(ch, home_teams = ht, use_stoppage_time = FALSE)
  expect_equal(wp_def$time_remaining[4:5], c(0, 0))

  # Opt-in WP (use_stoppage_time = TRUE): distinguishes +8' at 91:00 (450/5400) vs 98:00 (30/5400)
  wp_st <- panna::create_wp_features(ch, home_teams = ht, use_stoppage_time = TRUE)
  expect_equal(wp_st$time_remaining[4], 450 / 5400, tolerance = 1e-6)
  expect_equal(wp_st$time_remaining[5], 30 / 5400, tolerance = 1e-6)
  expect_equal(wp_st$stoppage_announced_sec[4], 480)

  # Opt-in EPV (use_stoppage_time = TRUE): preserves stoppage remaining in-half & match
  epv_st <- panna:::create_epv_features_simple(ch, league = "ENG", use_stoppage_time = TRUE)
  expect_equal(epv_st$time_remaining[4], 450 / 5400, tolerance = 1e-6)
})

test_that("attach_defensive_counterparts links types 45, 74, and 59 cleanly and respects credit_45_blame gate", {
  spadl <- data.frame(
    match_id = rep("m1", 4),
    action_id = 1:4,
    period_id = rep(1L, 4),
    time_seconds = c(600, 900, 1201, 1500),
    team_id = c("H", "H", "A", "H"),
    player_id = c("winger", "passer", "gk_away", "mid"),
    player_name = c("Winger", "Passer", "GK Away", "Mid"),
    opta_type_id = c(3L, 1L, 12L, 1L),
    action_type = c("take_on", "pass", "clearance", "pass"),
    result = c("success", "fail", "success", "success"),
    epv_delta = c(0.06, -0.04, 0.02, 0.01),
    possession_change = c(FALSE, TRUE, FALSE, FALSE),
    stringsAsFactors = FALSE
  )

  events <- data.frame(
    match_id = rep("m1", 3),
    type_id = c(45L, 74L, 59L),
    period_id = rep(1L, 3),
    minute = c(10L, 15L, 20L),
    second = c(0L, 0L, 0L),
    team_id = c("A", "A", "A"),
    player_id = c("fullback", "blocker", "gk_away"),
    player_name = c("Fullback", "Blocker", "GK Away"),
    stringsAsFactors = FALSE
  )

  out <- panna::attach_defensive_counterparts(spadl, events, apply_45_to_opponent = TRUE)
  expect_equal(out$dribbled_past_player_id[1], "fullback")
  expect_equal(out$opponent_player_id[1], "fullback")
  expect_true(out$opponent_from_45[1])
  expect_equal(out$pass_blocker_player_id[2], "blocker")
  expect_true(out$is_sweeper_keeper[3])
  expect_false(out$is_sweeper_keeper[4])

  # Default assign_epv_credit (credit_45_blame = FALSE): does NOT shift existing credit
  c_off <- panna::assign_epv_credit(out, credit_45_blame = FALSE)
  expect_equal(c_off$player_credit[1], 0.06)
  expect_true(is.na(c_off$opponent_credit[1]))

  # Opt-in credit_45_blame = TRUE: zero-sum blame split on beaten defender
  c_on <- panna::assign_epv_credit(out, credit_45_blame = TRUE)
  expect_equal(c_on$player_credit[1] + c_on$opponent_credit[1], 0.0, tolerance = 1e-12)
  expect_lt(c_on$opponent_credit[1], 0)
  expect_equal(c_on$opponent_credit[1], -0.06 * panna:::EPV_TURNOVER_BLAME_SHARE)
})

test_that("extract_offside_traps pairs type 2 Offside Pass 1:1 with type 55 Offside Provoked", {
  events <- data.frame(
    match_id = rep("m1", 4),
    type_id = c(2L, 55L, 2L, 55L),
    period_id = c(1L, 1L, 2L, 2L),
    minute = c(12L, 12L, 67L, 67L),
    second = c(30L, 30L, 5L, 5L),
    team_id = c("H", "A", "A", "H"),
    player_id = c("att1", "cb1", "att2", "cb2"),
    player_name = c("Att1", "CB1", "Att2", "CB2"),
    x = c(64.0, 26.0, 70.0, 22.0),
    y = c(50.0, 48.0, 30.0, 65.0),
    stringsAsFactors = FALSE
  )

  traps <- panna::extract_offside_traps(events)
  expect_equal(nrow(traps), 2L)
  expect_equal(traps$passer_player_id, c("att1", "att2"))
  expect_equal(traps$provoker_player_id, c("cb1", "cb2"))
  expect_equal(traps$pass_x, c(64.0, 70.0))
  expect_equal(traps$provoker_x, c(26.0, 22.0))
})
