# Tests for unified on-pitch man-count state:
# - Opta type_id 90 ("Player Off Pitch (Temp)") / 91 ("Player Re-enters Pitch")
#   and type_id 20 ("Player Retired") naming + SPADL exclusion
# - extract_man_count_intervals() across red cards (17), retired (20), and
#   temporary off-pitch treatment spells (90 -> 91 / 18 / 20 / 30)
# - add_man_count_to_chains() separating perm_man_diff, temp_man_diff, man_diff
#   with per-player dedup and half-open boundary handling
# - EPV v2 opt-in use_man_diff wiring vs backwards-compatible default
# - WP red_card_diff stays strictly permanent (zero temporary contamination)
# - compute_player_man_adv_share(..., man_intervals = ...) exact integration

test_that("OPTA_TYPE_NAMES accurately names 90/91 and keeps 20/90/91 out of SPADL", {
  expect_equal(unname(panna:::OPTA_TYPE_NAMES["90"]), "Player Off Pitch (Temp)")
  expect_equal(unname(panna:::OPTA_TYPE_NAMES["91"]), "Player Re-enters Pitch")
  expect_true(all(c(20L, 90L, 91L) %in% panna:::OPTA_NON_GAMEPLAY_TYPES))
})

test_that("extract_man_count_intervals handles red cards, type 20 retired, and 90->91/18/20/30 spells", {
  events <- data.frame(
    match_id = c(rep("m1", 8), rep("m2", 5)),
    event_id = c(1:8, 1:5),
    period_id = c(1L, 1L, 1L, 1L, 2L, 2L, 2L, 2L,  1L, 1L, 1L, 2L, 2L),
    minute = c(10, 11, 44, 46, 55, 56, 82, 82,     20, 22, 40, 70, 75),
    second = c( 0, 15, 30,  0,  0, 30,  9, 10,      0,  0,  0,  0,  0),
    type_id = c(
      90L, 91L,      # m1 P1: p_a1 off for injury [600, 675) -> 91_return
      90L, 30L,      # m1 P1: p_h1 off at 44:30 -> 30_period_end at 46:00 (2760)
      90L, 18L,      # m1 P2: p_a2 off for equipment [3300, 3390) -> 18_sub_off
      90L, 20L,      # m1 P2: p_h2 off at 82:09 -> 20_retired at 82:10 (permanent from 4930)
      17L, 17L, 17L, # m2 P1: p_res (rescinded), p_bench (bench), p_red (valid on-pitch red at 40')
      20L, 90L       # m2 P2: p_ret retired at 70', p_end temp off at 75' with no 91/30
    ),
    team_id = c("A", "A", "H", "H", "A", "A", "H", "H", "H", "A", "A", "H", "A"),
    player_id = c("p_a1", "p_a1", "p_h1", "", "p_a2", "p_a2", "p_h2", "p_h2",
                  "p_res", "p_bench", "p_red", "p_ret", "p_end"),
    qualifier_json = c(
      '{"41":null}', "", '{"41":null}', "", '{"488":null}', "", '{"41":null}', "",
      '{"33":"1","244":"1"}', '{"33":"1"}', '{"33":"1"}', "", '{"41":null}'
    ),
    stringsAsFactors = FALSE
  )

  lineups <- data.frame(
    match_id = rep("m2", 3),
    player_id = c("p_res", "p_bench", "p_red"),
    minutes_played = c(90, 0, 40),
    sub_off_minute = c(NA_real_, NA_real_, NA_real_),
    stringsAsFactors = FALSE
  )

  iv <- panna::extract_man_count_intervals(events, lineups = lineups)

  # m1: 4 temp_off intervals + 1 retired interval
  m1 <- iv[match_id == "m1"]
  expect_equal(nrow(m1), 5L)
  expect_equal(m1[player_id == "p_a1"]$end_reason, "91_return")
  expect_equal(m1[player_id == "p_a1"]$qualifier_type, "injury")
  expect_equal(m1[player_id == "p_a1"]$end_time_seconds, 675)

  expect_equal(m1[player_id == "p_h1"]$end_reason, "30_period_end")
  expect_equal(m1[player_id == "p_h1"]$end_time_seconds, 2760)

  expect_equal(m1[player_id == "p_a2"]$end_reason, "18_sub_off")
  expect_equal(m1[player_id == "p_a2"]$qualifier_type, "equipment")
  expect_equal(m1[player_id == "p_a2"]$end_time_seconds, 3390)

  expect_equal(m1[player_id == "p_h2" & reason == "temp_off"]$end_reason, "20_retired")
  expect_equal(m1[player_id == "p_h2" & reason == "temp_off"]$end_time_seconds, 4930)
  expect_equal(m1[player_id == "p_h2" & reason == "retired"]$is_permanent, TRUE)
  expect_equal(m1[player_id == "p_h2" & reason == "retired"]$start_time_seconds, 4930)

  # m2: rescinded & bench reds dropped; valid red + retired + period_change temp_off kept
  m2 <- iv[match_id == "m2"]
  expect_equal(nrow(m2), 3L)
  expect_setequal(m2$player_id, c("p_red", "p_ret", "p_end"))
  expect_equal(m2[player_id == "p_red"]$reason, "red_card")
  expect_equal(m2[player_id == "p_ret"]$reason, "retired")
  expect_equal(m2[player_id == "p_end"]$end_reason, "period_change")
})

test_that("add_man_count_to_chains separates perm vs temp, handles boundaries, and never double-counts", {
  events <- data.frame(
    match_id = rep("m1", 7),
    event_id = 1:7,
    period_id = c(1L, 1L, 1L, 1L, 2L, 2L, 2L),
    minute = c(10, 11, 44, 46, 60, 62, 62),
    second = c( 0, 15, 30,  0,  0,  0, 10),
    type_id = c(
      90L, 91L,  # A player p_a1 off [600, 675) in P1
      90L, 30L,  # H player p_h1 off [2670, 2760] in P1 (must NOT bleed to P2!)
      17L,       # A player p_a2 red card at 60:00 (3600s, permanent)
      90L, 20L   # H player p_h2 off at 62:00 (3720s) -> retired at 62:10 (3730s)
    ),
    team_id = c("A", "A", "H", "H", "A", "H", "H"),
    player_id = c("p_a1", "p_a1", "p_h1", "", "p_a2", "p_h2", "p_h2"),
    qualifier_json = c('{"41":null}', "", '{"41":null}', "", '{"33":"1"}', '{"41":null}', ""),
    stringsAsFactors = FALSE
  )

  chains <- data.frame(
    match_id = rep("m1", 10),
    action_id = 1:10,
    period_id = c(1L, 1L, 1L, 1L, 1L, 2L, 2L, 2L, 2L, 2L),
    time_seconds = c(
      500,   # 1 (H): before spell -> 0, 0, 0
      630,   # 2 (H): inside A temp_off [600,675) -> perm=0, temp=+1, man=+1
      650,   # 3 (A): inside A temp_off [600,675) -> perm=0, temp=-1, man=-1
      675,   # 4 (H): exact 91 return timestamp (half-open) -> 0, 0, 0
      2700,  # 5 (A): inside H P1 late temp_off [2670,2760] -> perm=0, temp=+1, man=+1
      2800,  # 6 (A): P2 start (P1 spell MUST be closed!) -> 0, 0, 0
      3650,  # 7 (H): after A red at 3600 -> perm=+1, temp=0, man=+1
      3725,  # 8 (H): A red + H temp_off (10v10!) -> perm=+1, temp=-1, man=0
      3730,  # 9 (H): exact 90->20 handoff (A red + H retired = 10v10, NO double count!) -> perm=0, temp=0, man=0
      3800   # 10 (A): A red + H retired (10v10) -> perm=0, temp=0, man=0
    ),
    team_id = c("H", "H", "A", "H", "A", "A", "H", "H", "H", "A"),
    stringsAsFactors = FALSE
  )

  out <- panna::add_man_count_to_chains(chains, events)

  expect_equal(out$perm_man_diff, c(0L, 0L,  0L, 0L, 0L, 0L, 1L,  1L, 0L, 0L))
  expect_equal(out$temp_man_diff, c(0L, 1L, -1L, 0L, 1L, 0L, 0L, -1L, 0L, 0L))
  expect_equal(out$man_diff,      c(0L, 1L, -1L, 0L, 1L, 0L, 1L,  0L, 0L, 0L))
  expect_true(data.table::is.data.table(attr(out, "man_count_intervals")))
})

test_that("EPV v2 opt-in use_man_diff feeds instantaneous 11v10 while default stays red-card-only and WP stays permanent", {
  events <- data.frame(
    match_id = rep("m1", 3),
    event_id = 1:3,
    period_id = c(1L, 1L, 2L),
    minute = c(20, 21, 70),
    second = c(0, 15, 0),
    type_id = c(90L, 91L, 17L),
    team_id = c("A", "A", "A"),
    player_id = c("p_a1", "p_a1", "p_a2"),
    qualifier_json = c('{"41":null}', "", '{"33":"1"}'),
    stringsAsFactors = FALSE
  )

  spadl <- data.frame(
    match_id = rep("m1", 5),
    period_id = c(1L, 1L, 1L, 2L, 2L),
    action_id = 1:5,
    time_seconds = c(600, 1230, 1500, 4100, 4300),
    team_id = c("H", "H", "H", "H", "H"),
    home_team_id = rep("H", 5),
    start_x = rep(50, 5), start_y = rep(50, 5),
    end_x = rep(60, 5), end_y = rep(50, 5),
    action_type = rep("pass", 5),
    result = rep("success", 5),
    is_own_goal = rep(FALSE, 5),
    xg = rep(0, 5),
    epv = rep(0.02, 5),
    stringsAsFactors = FALSE
  )

  ch <- panna::add_red_card_to_chains(spadl, events)
  ch <- panna::add_man_count_to_chains(ch, events)

  # Default EPV v2 (use_man_diff = FALSE): only red card at action 5 (4300s >= 4200s)
  f_rc <- panna:::create_epv_features_simple(ch, league = "ENG", include_red_card = TRUE, use_man_diff = FALSE)
  expect_equal(f_rc$red_card_diff, c(0L, 0L, 0L, 0L, 1L))

  # Opt-in EPV v2 (use_man_diff = TRUE): picks up BOTH treatment spell at action 2 AND red card at action 5
  f_mc <- panna:::create_epv_features_simple(ch, league = "ENG", include_red_card = TRUE, use_man_diff = TRUE)
  expect_equal(names(f_mc), c("match_id", "action_id", panna:::EPV_V2_FEATURE_COLS))
  expect_equal(f_mc$red_card_diff, c(0L, 1L, 0L, 0L, 1L))

  # WP features: red_card_diff stays strictly permanent (0 during 60s treatment spell!),
  # while temp_man_diff and man_diff are preserved for diagnostics
  ht <- data.frame(match_id = "m1", home_team_id = "H", stringsAsFactors = FALSE)
  wp_f <- panna::create_wp_features(ch, home_teams = ht)
  expect_equal(wp_f$red_card_diff, c(0L, 0L, 0L, 0L, -1L)) # home-POV: home_reds - away_reds = -1 at action 5
  expect_equal(wp_f$temp_man_diff, c(0L, 1L, 0L, 0L, 0L))
  expect_equal(wp_f$man_diff,      c(0L, 1L, 0L, 0L, 1L))
})

test_that("compute_player_man_adv_share integrates finite temp_off spells and retired exits via man_intervals", {
  game_logs <- data.frame(
    match_id = c("m1", "m1"),
    player_id = c("p_h", "p_a"),
    team_id = c("H", "A"),
    on_minute = c(0, 0),
    off_minute = c(90, 90),
    stringsAsFactors = FALSE
  )

  # A player off [20, 22] (2 min temp_off); H player retired [75, 90] (15 min)
  iv <- data.table::data.table(
    match_id = c("m1", "m1"),
    team_id = c("A", "H"),
    player_id = c("p_a1", "p_h2"),
    reason = c("temp_off", "retired"),
    is_permanent = c(FALSE, TRUE),
    start_period_id = c(1L, 2L),
    start_time_seconds = c(1200, 4500),
    end_period_id = c(1L, 99L),
    end_time_seconds = c(1320, Inf),
    end_reason = c("91_return", "match_end"),
    qualifier_type = c("injury", "retired")
  )

  sh <- panna::compute_player_man_adv_share(game_logs, man_intervals = iv)
  rh <- sh[player_id == "p_h"]
  ra <- sh[player_id == "p_a"]

  expect_equal(rh$mins_up, 2, tolerance = 1e-6)
  expect_equal(rh$mins_dn, 15, tolerance = 1e-6)
  expect_equal(ra$mins_up, 15, tolerance = 1e-6)
  expect_equal(ra$mins_dn, 2, tolerance = 1e-6)
  expect_equal(rh$share_up, 2 / 90, tolerance = 1e-6)
  expect_equal(rh$share_dn, 15 / 90, tolerance = 1e-6)
})

test_that("GK red cards are flagged via lineups or type_id == 22 and EPV_LEAGUE_MAP_V2 covers all OPTA_LEAGUES", {
  events <- data.frame(
    match_id = c("m1", "m2", "m2"),
    event_id = c(1L, 1L, 2L),
    period_id = c(1L, 2L, 2L),
    minute = c(30L, 75L, 76L),
    second = c(0L, 0L, 15L),
    type_id = c(17L, 17L, 22L),
    team_id = c("A", "H", "H"),
    player_id = c("gk_a", "gk_h", "outfield_h"),
    qualifier_json = c('{"33":"1"}', '{"33":"1"}', ""),
    stringsAsFactors = FALSE
  )
  lineups <- data.frame(
    match_id = "m1",
    player_id = "gk_a",
    position = "Goalkeeper",
    minutes_played = 30,
    sub_off_minute = NA_real_,
    stringsAsFactors = FALSE
  )

  iv <- panna::extract_man_count_intervals(events, lineups = lineups)
  expect_true(all(iv$is_gk))

  chains <- data.frame(
    match_id = c("m1", "m1", "m2", "m2"),
    period_id = c(1L, 1L, 2L, 2L),
    action_id = c(1L, 2L, 1L, 2L),
    time_seconds = c(1000, 2000, 4000, 4600),
    team_id = c("H", "H", "H", "A"),
    stringsAsFactors = FALSE
  )
  ch <- panna::add_man_count_to_chains(chains, events, lineups = lineups)
  expect_equal(ch$gk_red_diff, c(0L, 1L, 0L, 1L))

  # EPV_LEAGUE_MAP_V2 preserves all 15 v1 IDs and maps every OPTA_LEAGUES entry
  expect_equal(panna:::EPV_LEAGUE_MAP_V2[names(panna:::EPV_LEAGUE_MAP)], panna:::EPV_LEAGUE_MAP)
  expect_true(all(names(panna:::OPTA_LEAGUES) %in% names(panna:::EPV_LEAGUE_MAP_V2)))
})
