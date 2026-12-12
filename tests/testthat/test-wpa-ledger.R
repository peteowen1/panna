# Tests for the WPA net ledger (panna#273). Expected numbers are computed by hand
# in the comments, never from the function under test.
#
# Fixture: one match, H (home) 1-0 A. Four actions, WPA in the ACTING team's frame,
# not centred:
#   action 1  h1  H  pass  wp 0.54  wpa +0.10
#   action 2  a1  A  pass  wp 0.40  wpa +0.04   (home frame -0.04)
#   action 3  h2  H  pass  wp 0.62  wpa +0.10
#   action 4  h3  H  shot  wp 0.70  wpa +0.30   (the goal)
# Home-frame total 0.10 - 0.04 + 0.10 + 0.30 = 0.46 = result 1 - opening 0.54.
# Targets with the even start: H 1 - 0.5 = +0.5, A 0 - 0.5 = -0.5.
# Start term: H opens at 0.54, so +0.04 spread over its 11 players (90 min each):
# 0.04 / 11 each; A opens at 0.46, so -0.04 / 11 each.

wpa_fx_actions <- function() {
  data.frame(
    match_id = "m1", action_id = 1:4,
    team_id = c("H", "A", "H", "H"), player_id = c("h1", "a1", "h2", "h3"),
    action_type = c("pass", "pass", "pass", "shot"),
    result = rep("success", 4), period_id = 1L, time_seconds = c(10, 20, 30, 40),
    stringsAsFactors = FALSE)
}
wpa_fx_wp <- function() {
  data.frame(match_id = "m1", action_id = 1:4, team_id = c("H", "A", "H", "H"),
             wp = c(0.54, 0.40, 0.62, 0.70), wpa = c(0.10, 0.04, 0.10, 0.30),
             stringsAsFactors = FALSE)
}
wpa_fx_fixtures <- function() {
  data.frame(match_id = "m1", home_team_id = "H", away_team_id = "A",
             home_score = 1, away_score = 0, stringsAsFactors = FALSE)
}
wpa_fx_lineup <- function() {
  data.frame(
    match_id = "m1", player_id = c(paste0("h", 1:11), paste0("a", 1:11)),
    team_id = rep(c("H", "A"), each = 11),
    player_name = c(paste0("Home ", 1:11), paste0("Away ", 1:11)),
    match_date = "2026-01-01", is_starter = TRUE, minutes_played = 90,
    sub_on_minute = 0, sub_off_minute = 0, competition = "ENG", season = "2025-2026",
    stringsAsFactors = FALSE)
}

test_that("each team sums to its result minus 0.5, and the start term is spread by minutes", {
  pg <- wpa_build_ledger(wpa_fx_actions(), wpa_fx_wp(), wpa_fx_fixtures(), wpa_fx_lineup(),
                         verbose = FALSE)
  tot <- pg[, .(s = sum(wpa_neutral)), by = team_id]
  expect_equal(tot[team_id == "H", s], 0.5, tolerance = 1e-12)
  expect_equal(tot[team_id == "A", s], -0.5, tolerance = 1e-12)
  expect_equal(pg[team_id == "H", unique(round(wpa_start, 12))], round(0.04 / 11, 12))
  expect_equal(pg[team_id == "A", unique(round(wpa_start, 12))], round(-0.04 / 11, 12))
  # The parts add up to the ledger value on every row.
  expect_equal(pg$wpa_offence + pg$wpa_defence + pg$wpa_start, pg$wpa_neutral, tolerance = 1e-12)
  # torp's channels add up too; the start sits in `shared`, and `won` is only the named role.
  expect_equal(pg$wpa_own + pg$wpa_won + pg$wpa_shared, pg$wpa_neutral, tolerance = 1e-12)
  expect_equal(pg$wpa_won, if ("wpa_defender" %in% names(pg)) pg$wpa_defender else rep(0, nrow(pg)),
               tolerance = 1e-12)
  pools <- intersect(c("wpa_pool_off_spread", "wpa_pool_def_spread"), names(pg))
  expect_equal(pg$wpa_shared, rowSums(as.matrix(pg[, pools, with = FALSE])) + pg$wpa_start, tolerance = 1e-12)
  tg <- attr(pg, "targets")
  expect_equal(sort(tg$target), c(-0.5, 0.5))
})

test_that("a turnover puts the winner's named share in `won` and the passer's blame in `own`", {
  # Action 2 becomes a1's FAILED pass, -0.04 in A's frame (home +0.04), won back by h2
  # (action 3). The goal is cut to +0.22 so home still totals 1 - 0.54 = 0.46:
  # 0.10 + 0.04 + 0.10 + 0.22. Default shares: exec_blame 0.30, named_share 0.70.
  #   a1 own: -0.04 x 0.30 = -0.012 (A's pool carries the other -0.028)
  #   h2 won: +0.04 x 0.70 = +0.028 (H's pool carries the other +0.012)
  act <- wpa_fx_actions(); act$result[2] <- "fail"
  # What ng_build_adjacency() would say: the ball changed hands after action 2, to h2.
  act$true_possession_change <- c(FALSE, TRUE, FALSE, FALSE)
  act$true_next_player <- c(NA, "h2", NA, NA)
  act$gap_player_id <- NA_character_
  wp <- wpa_fx_wp(); wp$wpa[2] <- -0.04; wp$wpa[4] <- 0.22
  pg <- wpa_build_ledger(act, wp, wpa_fx_fixtures(), wpa_fx_lineup(), verbose = FALSE)
  expect_equal(pg[player_id == "h2", wpa_won], 0.028, tolerance = 1e-12)
  expect_equal(sum(pg$wpa_won), 0.028, tolerance = 1e-12)
  expect_equal(pg[player_id == "a1", wpa_own], -0.012, tolerance = 1e-12)
  expect_equal(pg$wpa_own + pg$wpa_won + pg$wpa_shared, pg$wpa_neutral, tolerance = 1e-12)
  expect_equal(pg[, sum(wpa_neutral), by = team_id][order(team_id), V1], c(-0.5, 0.5), tolerance = 1e-12)
  expect_equal(nrow(pg), 22L)
})

test_that("a draw sums to 0 for both teams, and start = 0.6 moves both targets", {
  fx <- wpa_fx_fixtures(); fx$away_score <- 1
  w <- wpa_fx_wp()
  # For a 1-1 the home total must be 0.5 - 0.54 = -0.04: make the goal row +0.30 -> -0.20.
  w$wpa[4] <- -0.20
  pg <- wpa_build_ledger(wpa_fx_actions(), w, fx, wpa_fx_lineup(), verbose = FALSE)
  expect_equal(pg[, sum(wpa_neutral), by = team_id]$V1, c(0, 0), tolerance = 1e-12)
  pg6 <- wpa_build_ledger(wpa_fx_actions(), w, fx, wpa_fx_lineup(), start = 0.6, verbose = FALSE)
  expect_equal(sort(pg6[, sum(wpa_neutral), by = team_id]$V1), c(-0.1, -0.1), tolerance = 1e-12)
})

test_that("centred WPA is refused rather than spread as a start term", {
  w <- wpa_fx_wp(); w$wpa <- w$wpa - mean(w$wpa)
  expect_error(wpa_build_ledger(wpa_fx_actions(), w, wpa_fx_fixtures(), wpa_fx_lineup(), verbose = FALSE),
               "centre = FALSE")
})

test_that("an action with no WPA is refused", {
  w <- wpa_fx_wp()[1:3, ]
  expect_error(wpa_build_ledger(wpa_fx_actions(), w, wpa_fx_fixtures(), wpa_fx_lineup(), verbose = FALSE),
               "no WPA")
})

test_that("an old epv_delta on actions is ignored while WP-unit xGOT prices keeper saves and goals cleanly", {
  base <- wpa_build_ledger(wpa_fx_actions(), wpa_fx_wp(), wpa_fx_fixtures(), wpa_fx_lineup(), verbose = FALSE)
  # Old goal-unit epv_delta alone (no xgot) must be ignored completely.
  a0 <- wpa_fx_actions(); a0$epv_delta <- 9
  alt0 <- wpa_build_ledger(a0, wpa_fx_wp(), wpa_fx_fixtures(), wpa_fx_lineup(), verbose = FALSE)
  data.table::setorder(base, player_id); data.table::setorder(alt0, player_id)
  expect_equal(alt0$wpa_neutral, base$wpa_neutral, tolerance = 1e-12)

  # Now give A a named Goalkeeper (a11) and provide xG (epv), xGOT, and wp_goal_value
  # on action 4 (h3 scores a goal: xG = 0.40, xGOT = 0.60, L = 0.50, wpa = +0.30).
  # Hand-calculated WP-unit split:
  #   strike = (0.60 - 0.40) * 0.50 = +0.10  -> h3 shot_strike = +0.09, H pool_off = +0.01
  #   finish = 0.30 - 0.10 = +0.20           -> h3 shot_finish = +0.18, H pool_off = +0.02
  #   defence on finish (-0.20): a11 (GK) takes -0.20 * 0.70 = -0.14 (wpa_won),
  #                              A pool_def takes -0.20 * 0.30 = -0.06, plus -strike = -0.10.
  lu <- wpa_fx_lineup()
  lu$position <- rep(c("Goalkeeper", rep("Midfielder", 10)), 2)
  # Put keeper at h11 / a11
  lu$position <- ifelse(lu$player_id %in% c("h11", "a11"), "Goalkeeper", "Midfielder")
  a <- wpa_fx_actions(); a$xgot <- c(NA, NA, NA, 0.60); a$epv <- c(NA, NA, NA, 0.40)
  w <- wpa_fx_wp(); w$wp_goal_value <- c(0.50, 0.50, 0.50, 0.50)
  pg <- wpa_build_ledger(a, w, wpa_fx_fixtures(), lu, verbose = FALSE)
  expect_equal(pg[player_id == "h3", wpa_shot_strike], 0.09, tolerance = 1e-12)
  expect_equal(pg[player_id == "h3", wpa_shot_finish], 0.18, tolerance = 1e-12)
  expect_equal(pg[player_id == "a11", wpa_won], -0.14, tolerance = 1e-12)
  expect_equal(pg[, sum(wpa_neutral), by = team_id][order(team_id), V1], c(-0.5, 0.5), tolerance = 1e-12)
  expect_equal(pg$wpa_own + pg$wpa_won + pg$wpa_shared, pg$wpa_neutral, tolerance = 1e-12)
})

test_that("keeper nets zero shot-stopping WPA when goals conceded equal xGOT faced", {
  # Two shots in one 1-0 match (L = 0.50, xG = 0.20, xGOT = 0.50 on both):
  #   action 1: h1 shot SAVED by a11 (action 2 = keeper_save, wpa = 0)
  #     shot wpa = -0.20 * 0.50 = -0.10; strike = (0.50 - 0.20) * 0.50 = +0.15;
  #     finish = -0.10 - 0.15 = -0.25 -> a11 gets +0.25 * 0.70 = +0.175
  #   action 3: h2 shot GOAL vs a11
  #     shot wpa = +0.80 * 0.50 = +0.40; strike = +0.15; finish = +0.25 -> a11 gets -0.25 * 0.70 = -0.175
  #   action 4: h3 pass wpa = +0.16 so home total = -0.10 + 0 + 0.40 + 0.16 = +0.46 = 1 - 0.54.
  # Sum of a11's shot-stopping wpa_won = +0.175 - 0.175 = 0.000000!
  act <- data.frame(
    match_id = "m1", action_id = 1:4,
    team_id = c("H", "A", "H", "H"), player_id = c("h1", "a11", "h2", "h3"),
    action_type = c("shot", "keeper_save", "shot", "pass"),
    result = c("fail", "success", "success", "success"),
    period_id = 1L, time_seconds = c(10, 11, 30, 40),
    epv = c(0.20, NA, 0.20, NA), xgot = c(0.50, NA, 0.50, NA),
    stringsAsFactors = FALSE
  )
  wp <- data.frame(
    match_id = "m1", action_id = 1:4, team_id = c("H", "A", "H", "H"),
    wp = c(0.54, 0.56, 0.44, 0.84), wpa = c(-0.10, 0.00, 0.40, 0.16),
    wp_goal_value = c(0.50, 0.50, 0.50, 0.50), stringsAsFactors = FALSE
  )
  lu <- wpa_fx_lineup()
  lu$position <- ifelse(lu$player_id %in% c("h11", "a11"), "Goalkeeper", "Midfielder")
  pg <- wpa_build_ledger(act, wp, wpa_fx_fixtures(), lu, verbose = FALSE)
  expect_equal(pg[player_id == "a11", wpa_won], 0, tolerance = 1e-12)
  expect_equal(pg[, sum(wpa_neutral), by = team_id][order(team_id), V1], c(-0.5, 0.5), tolerance = 1e-12)
})

test_that("add_wp_vars(centre = FALSE) keeps the raw change; the default still centres", {
  d <- data.table::data.table(match_id = "m1", team_id = c("H", "A", "H"), is_home = c(1L, 0L, 1L),
                              wp_label = c(1, 0, 1), fake_wp = c(0.54, 0.40, 0.70))
  testthat::local_mocked_bindings(predict_wp = function(wp_model, dt, ...) dt$fake_wp)
  raw <- add_wp_vars(data.table::copy(d), wp_model = NULL, centre = FALSE)
  # 1 -> 2 flips possession: (1 - 0.40) - 0.54 = 0.06; 2 -> 3 flips: (1 - 0.70) - 0.40 = -0.10;
  # last row falls back to its label, same team: 1 - 0.70 = 0.30.
  expect_equal(raw$wpa, c(0.06, -0.10, 0.30), tolerance = 1e-12)
  cen <- add_wp_vars(data.table::copy(d), wp_model = NULL)
  expect_equal(sum(cen$wpa), 0, tolerance = 1e-12)
})

test_that("an own goal pays a share of the scoring side's gain to its last player before it", {
  # Action 4 becomes an own goal by a2 (team A): A's win chance falls 0.30 in A's
  # frame, the same +0.30 for H. The engine books all of H's +0.30 to H's pool
  # (nobody on H is named for it); with own_goal_credit = 0.25, 0.25 x 0.30 = 0.075
  # goes to h2 (H's last action before it, action 3) and the pool keeps 0.225,
  # spread over H's 11 players. a2's blame and both team totals do not move.
  act <- wpa_fx_actions(); act$team_id[4] <- "A"; act$player_id[4] <- "a2"
  act$is_own_goal <- c(FALSE, FALSE, FALSE, TRUE)
  wp <- wpa_fx_wp(); wp$team_id[4] <- "A"; wp$wp[4] <- 0.30; wp$wpa[4] <- -0.30
  p0 <- wpa_build_ledger(act, wp, wpa_fx_fixtures(), wpa_fx_lineup(), own_goal_credit = 0,
                         own_goal_relief = 0, verbose = FALSE)
  p1 <- wpa_build_ledger(act, wp, wpa_fx_fixtures(), wpa_fx_lineup(), own_goal_relief = 0, verbose = FALSE)
  v <- function(p, id, col = "wpa_neutral") p[player_id == id][[col]]
  expect_equal(v(p1, "h2", "wpa_own_goal_setup"), 0.075, tolerance = 1e-12)
  expect_equal(v(p1, "h2") - v(p0, "h2"), 0.075 - 0.075 / 11, tolerance = 1e-12)
  expect_equal(v(p1, "h5") - v(p0, "h5"), -0.075 / 11, tolerance = 1e-12)
  expect_equal(v(p1, "a2"), v(p0, "a2"), tolerance = 1e-12)
  expect_equal(p1[, sum(wpa_neutral), by = team_id]$V1, p0[, sum(wpa_neutral), by = team_id]$V1, tolerance = 1e-12)
  expect_equal(p1$wpa_own + p1$wpa_won + p1$wpa_shared, p1$wpa_neutral, tolerance = 1e-12)
  expect_error(wpa_build_ledger(act, wp, wpa_fx_fixtures(), wpa_fx_lineup(), own_goal_credit = 2,
                                verbose = FALSE), "between 0 and 1")

  # Relief: the engine books 0.9 x 0.30 = 0.27 of A's loss to a2 as the shooter
  # (ng_shares() shot_keep = 0.9); own_goal_relief = 0.25 moves 0.0675 of it to A's
  # pool, spread over A's 11 players. H is untouched by the relief.
  p2 <- wpa_build_ledger(act, wp, wpa_fx_fixtures(), wpa_fx_lineup(), own_goal_credit = 0, verbose = FALSE)
  expect_equal(v(p0, "a2", "wpa_shooter"), -0.27, tolerance = 1e-12)
  expect_equal(v(p2, "a2", "wpa_shooter"), -0.27 * 0.75, tolerance = 1e-12)
  expect_equal(v(p2, "a2") - v(p0, "a2"), 0.0675 - 0.0675 / 11, tolerance = 1e-12)
  expect_equal(v(p2, "a5") - v(p0, "a5"), -0.0675 / 11, tolerance = 1e-12)
  expect_equal(v(p2, "h2"), v(p0, "h2"), tolerance = 1e-12)
  expect_equal(p2[, sum(wpa_neutral), by = team_id]$V1, p0[, sum(wpa_neutral), by = team_id]$V1, tolerance = 1e-12)
  expect_equal(p2$wpa_own + p2$wpa_won + p2$wpa_shared, p2$wpa_neutral, tolerance = 1e-12)
})

test_that("defensive-foul penalty clears taker turnover bonus and reprices (88.5, 50) at PENALTY_XG", {
  # Away defender a2 commits handball/foul (action 3, fail, wpa = -0.20 in A frame -> +0.20 H).
  # Home taker h3 scores penalty from (88.5, 50.0) without is_penalty flag, raw epv = 0.5165,
  # xgot = 0.85, L = 0.50, wpa = +0.20 in H frame.
  # Action 1 (H pass +0.10), Action 2 (A pass +0.04 -> -0.04 H), Action 3 (A foul -0.20 -> +0.20 H),
  # Action 4 (H pen goal +0.20). Home total = 0.10 - 0.04 + 0.20 + 0.20 = 0.46 = 1 - 0.54.
  act <- data.frame(
    match_id = "m1", action_id = 1:4,
    team_id = c("H", "A", "A", "H"), player_id = c("h1", "a1", "a2", "h3"),
    action_type = c("pass", "pass", "foul", "shot"),
    result = c("success", "success", "fail", "success"),
    period_id = 1L, time_seconds = c(10, 20, 30, 40),
    start_x = c(50, 50, 12, 88.5), start_y = c(50, 50, 50, 50.0),
    epv = c(NA, NA, NA, 0.5165), xgot = c(NA, NA, NA, 0.85),
    true_possession_change = c(FALSE, FALSE, TRUE, FALSE),
    true_next_player = c(NA, NA, "h3", NA),
    gap_player_id = NA_character_,
    stringsAsFactors = FALSE
  )
  wp <- data.frame(
    match_id = "m1", action_id = 1:4, team_id = c("H", "A", "A", "H"),
    wp = c(0.54, 0.40, 0.36, 0.80), wpa = c(0.10, 0.04, -0.20, 0.20),
    wp_goal_value = rep(0.50, 4), stringsAsFactors = FALSE
  )
  lu <- wpa_fx_lineup()
  lu$position <- ifelse(lu$player_id %in% c("h11", "a11"), "Goalkeeper", "Midfielder")
  pg <- wpa_build_ledger(act, wp, wpa_fx_fixtures(), lu, keep_payments = TRUE, verbose = FALSE)
  pay <- attr(pg, "payments")

  # Taker h3 gets ZERO defender credit on a2's defensive foul (action 3)
  expect_equal(sum(pay[action_id == 3L & player_id == "h3", value_own]), 0, tolerance = 1e-12)
  # Penalty shot strike is priced at PENALTY_XG (0.7694), not stale 0.5165
  expected_strike <- (0.85 - PENALTY_XG) * 0.50 * 0.90
  expect_equal(pg[player_id == "h3", wpa_shot_strike], expected_strike, tolerance = 1e-12)
  # Exact zero-sum conservation
  expect_equal(pg[, sum(wpa_neutral), by = team_id][order(team_id), V1], c(-0.5, 0.5), tolerance = 1e-12)
  expect_equal(pg$wpa_own + pg$wpa_won + pg$wpa_shared, pg$wpa_neutral, tolerance = 1e-12)
})

test_that("fouled-player penalty routes repriced PENALTY_XG WP lift to the fouled player", {
  # Action 3: H player h2 wins penalty foul (success, +0.16); Action 4: h3 scores pen (+0.24).
  # Raw epv = 0.5165 -> shift_wp = (PENALTY_XG - 0.5165) * 0.50.
  act <- data.frame(
    match_id = "m1", action_id = 1:4,
    team_id = c("H", "A", "H", "H"), player_id = c("h1", "a1", "h2", "h3"),
    action_type = c("pass", "pass", "foul", "shot"),
    result = c("success", "success", "success", "success"),
    period_id = 1L, time_seconds = c(10, 20, 30, 40),
    start_x = c(50, 50, 88, 88.5), start_y = c(50, 50, 50, 50.0),
    epv = c(NA, NA, NA, 0.5165), xgot = c(NA, NA, NA, 0.85),
    stringsAsFactors = FALSE
  )
  wp <- data.frame(
    match_id = "m1", action_id = 1:4, team_id = c("H", "A", "H", "H"),
    wp = c(0.54, 0.40, 0.60, 0.76), wpa = c(0.10, 0.04, 0.16, 0.24),
    wp_goal_value = rep(0.50, 4), stringsAsFactors = FALSE
  )
  pg <- wpa_build_ledger(act, wp, wpa_fx_fixtures(), wpa_fx_lineup(), verbose = FALSE)
  shift_wp <- (PENALTY_XG - 0.5165) * 0.50
  expect_equal(pg[player_id == "h2", wpa_actor], (0.16 + shift_wp) * 0.90, tolerance = 1e-12)
  expect_equal(pg[, sum(wpa_neutral), by = team_id][order(team_id), V1], c(-0.5, 0.5), tolerance = 1e-12)
  expect_equal(pg$wpa_own + pg$wpa_won + pg$wpa_shared, pg$wpa_neutral, tolerance = 1e-12)
})

test_that("straight red card attributes WP loss directly to sent-off player with exact conservation", {
  # Action 2: Away player a1 wins foul (+0.12 in A frame = -0.12 H) drawing red card on Home h4.
  # Action 3: Away player a1 takes the resulting free kick (first action after red card!).
  # Home total = 0.10 - 0.12 + 0.02 + 0.46 = 0.46 = 1 - 0.54.
  act <- data.frame(
    match_id = "m1", action_id = 1:4,
    team_id = c("H", "A", "A", "H"), player_id = c("h1", "a1", "a1", "h3"),
    action_type = c("pass", "foul", "shot", "shot"),
    result = c("success", "success", "fail", "success"),
    period_id = 2L, time_seconds = c(2900, 2916, 3296, 3400),
    stringsAsFactors = FALSE
  )
  wp <- data.frame(
    match_id = "m1", action_id = 1:4, team_id = c("H", "A", "A", "H"),
    wp = c(0.54, 0.36, 0.48, 0.54), wpa = c(0.10, 0.12, -0.02, 0.46),
    red_card = c(0L, 0L, 1L, 0L),
    red_card_team_id = c(NA_character_, NA_character_, "H", NA_character_),
    red_card_player_id = c(NA_character_, NA_character_, "h4", NA_character_),
    stringsAsFactors = FALSE
  )
  pg <- wpa_build_ledger(act, wp, wpa_fx_fixtures(), wpa_fx_lineup(), verbose = FALSE)
  expect_equal(pg[player_id == "h4", wpa_red_card], -0.12, tolerance = 1e-12)
  expect_equal(pg[player_id == "h4", wpa_own], -0.12, tolerance = 1e-12)
  expect_equal(pg[, sum(wpa_neutral), by = team_id][order(team_id), V1], c(-0.5, 0.5), tolerance = 1e-12)
  expect_equal(pg$wpa_own + pg$wpa_won + pg$wpa_shared, pg$wpa_neutral, tolerance = 1e-12)
})
