# Regression tests for Shipment 1 red-card & own-goal splint hygiene:
# - opta_qualifier_is_red(): rejects q244 (rescinded) and q242 (bench/touchline)
# - prepare_opta_events_for_splints(): deduplicates 2nd-yellow + red double rows,
#   drops blank/coach red cards, drops unused bench / already-subbed-off reds when
#   lineups are provided, and flips is_home on own goals
# - add_red_card_to_chains(..., lineups = ...): drops bench/subbed-off/rescinded
#   reds while preserving valid on-pitch reds and backwards compatibility

test_that("opta_qualifier_is_red rejects rescinded (q244) and bench (q242) reds", {
  fn <- panna:::opta_qualifier_is_red

  expect_true(fn('{"33": "1"}'))
  expect_true(fn('{"32": "1", "31": "1"}'))
  expect_false(fn('{"31": "1"}'))                        # yellow only
  expect_false(fn('{"33": "1", "244": "1"}'))             # rescinded straight red
  expect_false(fn('{"32": "1", "244": "1"}'))             # rescinded 2nd yellow
  expect_false(fn('{"33": "1", "242": "1"}'))             # bench / touchline red
  expect_false(fn(NA_character_))
  expect_false(fn(""))
  expect_false(fn("not-json"))
})

test_that("prepare_opta_events_for_splints deduplicates reds, filters bench/coach, and flips own goals", {
  prep <- panna:::prepare_opta_events_for_splints

  opta_events <- data.frame(
    match_id = rep("m1", 8),
    team_id = c("H", "H", "A", "A", "H", "A", "H", "A"),
    player_id = c("p1", "p1", "", "p_bench", "p_subbed", "p_ok", "p_og", "p_g"),
    player_name = c("P1", "P1", "Coach", "Bench", "Subbed", "Ok", "OG", "Scorer"),
    event_type = c(
      "second_yellow", "red_card",    # Opta double row for same player p1
      "red_card",                     # Coach / touchline (blank player_id)
      "red_card",                     # Unused bench sub
      "red_card",                     # Already subbed off at 55', carded at 70'
      "red_card",                     # Valid on-pitch away red
      "own_goal",                     # Home player scores own goal -> benefits Away
      "goal"                          # Away player scores normal goal -> Away
    ),
    minute = c(30, 30, 40, 50, 70, 60, 20, 80),
    second = c(10, 12, 0, 0, 0, 15, 5, 0),
    team_position = c("home", "home", "away", "away", "home", "away", "home", "away"),
    is_own_goal = c(FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE, FALSE),
    stringsAsFactors = FALSE
  )

  lineups <- data.frame(
    match_id = rep("m1", 5),
    player_id = c("p1", "p_bench", "p_subbed", "p_ok", "p_g"),
    minutes = c(30, 0, 55, 60, 90),
    off_minute = c(30, 0, 55, 60, 90),
    stringsAsFactors = FALSE
  )

  out <- prep(opta_events, lineups = lineups)

  reds <- out[out$is_red_card, ]
  # Only p1 (deduplicated to 1 row) and p_ok should survive
  expect_equal(nrow(reds), 2L)
  expect_setequal(reds$player_id, c("p1", "p_ok"))
  expect_equal(reds$is_home[reds$player_id == "p1"], TRUE)
  expect_equal(reds$is_home[reds$player_id == "p_ok"], FALSE)

  goals <- out[out$is_goal, ]
  expect_equal(nrow(goals), 2L)
  # Both own goal by home player and regular goal by away player credit Away (is_home = FALSE)
  expect_true(all(goals$is_home == FALSE))
})

test_that("add_red_card_to_chains filters bench/subbed-off/rescinded reds when lineups supplied", {
  chains <- data.frame(
    match_id = rep("m1", 6),
    period_id = rep(1L, 6),
    action_id = 1:6,
    time_seconds = c(600, 1200, 1800, 2400, 3000, 3600),
    team_id = c("H", "A", "H", "A", "H", "A"),
    stringsAsFactors = FALSE
  )

  events <- data.frame(
    match_id = rep("m1", 5),
    type_id = rep(17L, 5),
    period_id = rep(1L, 5),
    minute = c(15, 25, 35, 45, 55),
    second = rep(0, 5),
    team_id = c("H", "A", "H", "A", "H"),
    player_id = c("p_rescinded", "p_bench", "p_subbed", "p_valid", "p_valid2"),
    qualifier_json = c(
      '{"33": "1", "244": "1"}', # rescinded -> dropped by opta_qualifier_is_red
      '{"33": "1"}',             # bench -> dropped by lineups
      '{"33": "1"}',             # subbed off at 20' -> dropped by lineups
      '{"33": "1"}',             # valid on-pitch red at 45' (2700s -> action 5 at 3000s)
      '{"33": "1", "242": "1"}'  # bench qualifier -> dropped by opta_qualifier_is_red
    ),
    stringsAsFactors = FALSE
  )

  lineups <- data.frame(
    match_id = rep("m1", 4),
    player_id = c("p_rescinded", "p_bench", "p_subbed", "p_valid"),
    minutes_played = c(90, 0, 20, 45),
    sub_off_minute = c(NA_real_, NA_real_, 20, NA_real_),
    stringsAsFactors = FALSE
  )

  # With lineups: only p_valid survives
  res_lu <- panna::add_red_card_to_chains(chains, events, lineups = lineups)
  expect_equal(sum(res_lu$red_card), 1L)
  expect_equal(res_lu$action_id[res_lu$red_card == 1L], 5L)
  expect_equal(res_lu$red_card_team_id[res_lu$red_card == 1L], "A")

  # Backwards compatibility with lineups = NULL: q244 and q242 still dropped,
  # while p_bench, p_subbed, p_valid survive (3 cards)
  res_no_lu <- panna::add_red_card_to_chains(chains, events)
  expect_equal(sum(res_no_lu$red_card), 3L)
})
