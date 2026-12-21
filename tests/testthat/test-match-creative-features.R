test_that("add_match_creative_features is strictly causal, handles unplayed fixtures, and mirrors cleanly", {
  df <- data.frame(
    match_id = sprintf("m%02d", 1:6),
    match_date = as.Date(c("2025-08-01", "2025-08-08", "2025-08-11",
                           "2025-08-18", "2025-08-25", "2025-09-01")),
    league = c("ENG", "ENG", "UCL", "ENG", "ENG", "ENG"),
    home_team = c("A", "B", "A", "A", "B", "A"),
    away_team = c("B", "C", "C", "C", "A", "B"),
    home_goals = c(3, 1, 2, 0, 1, NA),
    away_goals = c(1, 0, 0, 1, 2, NA),
    home_xg    = c(1.5, 1.0, 1.0, 1.2, 1.0, NA),
    away_xg    = c(1.0, 0.8, 0.5, 0.9, 1.1, NA),
    home_field = rep(1, 6),
    outcome_label = c(0L, 0L, 0L, 2L, 2L, NA_integer_),
    stringsAsFactors = FALSE
  )

  res <- add_match_creative_features(df)

  # Match 1 has no prior history -> rest_days & luck are NA
  expect_true(is.na(res$home_rest_days[1]))
  expect_true(is.na(res$home_fin_luck[1]))
  expect_equal(res$home_m14[1], 0)

  # Match 3 (Aug 11) for team A is 10 days after Match 1 (Aug 1) -> rest_days = 10
  expect_equal(res$home_rest_days[3], 10)
  # Match 4 (Aug 18) for team A is 7 days after UCL Match 3 (Aug 11) -> cross-comp rest = 7!
  expect_equal(res$home_rest_days[4], 7)
  expect_equal(res$home_m14[4], 1)

  # Unplayed fixture (Match 6, Sep 1) gets causal pre-match features from Matches 1-5
  expect_equal(res$home_rest_days[6], 7)
  expect_true(is.finite(res$home_fin_luck[6]))
  expect_true(is.finite(res$home_gk_luck[6]))
  expect_true(res$home_fin_luck[6] > 0) # Team A outscored xG across matches 1,3,4,5

  # Exact mirror_match_rows() symmetry check
  mir <- mirror_match_rows(res)
  expect_equal(mir$home_fin_luck, res$away_fin_luck)
  expect_equal(mir$away_fin_luck, res$home_fin_luck)
  expect_equal(mir$fin_luck_diff, -res$fin_luck_diff)
  expect_equal(mir$rest_days_diff, -res$rest_days_diff)
  expect_equal(mir$promoted_diff, -res$promoted_diff)
})

test_that("add_match_motivation_features is strictly causal and calibrator preserves symmetry", {
  # Build a mini 10-team league across 18 rounds
  teams <- paste0("T", 1:10)
  rows <- list(); k <- 1L
  for (rd in 1:18) {
    d <- as.Date("2025-08-01") + (rd - 1L) * 7L
    for (p in 1:5) {
      h <- teams[p]; a <- teams[11L - p]
      # Top teams win every game, bottom teams lose every game
      rows[[k]] <- data.frame(
        match_id = sprintf("m%03d", k), match_date = d, league = "ENG", season = "2025-26",
        home_team = h, away_team = a, home_goals = 2L, away_goals = 0L,
        home_field = 1, outcome_label = 0L, stringsAsFactors = FALSE
      )
      k <- k + 1L
    }
  }
  df <- do.call(rbind, rows)
  out <- add_match_motivation_features(df)

  # Early season (rd=1) has zero stakes/dead/rel_fight
  expect_equal(out$home_stakes[1], 0.0)
  expect_equal(out$home_dead[1], 0.0)
  # Mirror symmetry holds exactly
  mir <- mirror_match_rows(out)
  expect_equal(mir$stakes_diff, -out$stakes_diff)
  expect_equal(mir$dead_diff, -out$dead_diff)
  expect_equal(mir$rel_fight_diff, -out$rel_fight_diff)

  # Motivation calibrator is strictly antisymmetric
  cal <- structure(list(beta = c(stakes_diff = 0.05, dead_diff = -0.15, rel_fight_diff = 0.10)),
                   class = "panna_motivation_calibrator")
  p1 <- apply_motivation_calibrator(cal, 0.45, 0.25, 0.30, 0.5, -1.0, 1.0)
  p2 <- apply_motivation_calibrator(cal, 0.30, 0.25, 0.45, -0.5, 1.0, -1.0)
  expect_equal(p1$prob_H, p2$prob_A, tolerance = 1e-12)
  expect_equal(p1$prob_D, p2$prob_D, tolerance = 1e-12)
  expect_equal(p1$prob_H + p1$prob_D + p1$prob_A, 1.0, tolerance = 1e-12)
  expect_gt(p1$prob_H, 0.45)
})

test_that("add_match_lookahead_features flags upcoming European cup sandwiches symmetrically", {
  df <- data.frame(
    match_id = c("m1", "m2", "m3"),
    match_date = as.Date(c("2026-04-11", "2026-04-14", "2026-04-18")),
    league = c("ENG", "UCL", "ENG"),
    home_team = c("Arsenal", "Arsenal", "Chelsea"),
    away_team = c("Everton", "Bayern", "Arsenal"),
    home_field = c(1, 1, 1),
    stringsAsFactors = FALSE
  )
  out <- add_match_lookahead_features(df, window_days = 4L)
  expect_equal(out$home_next_cup4, c(1, 0, 0))
  expect_equal(out$away_next_cup4, c(0, 0, 0))
  expect_equal(out$next_cup4_diff, c(1, 0, 0))
  mir <- mirror_match_rows(out)
  expect_equal(mir$next_cup4_diff, -out$next_cup4_diff)
})

test_that("apply_euro_ko_sandwich_cal adjusts Apr (<=10d) and May (<=14d) domestic Euro-KO ties symmetrically", {
  sched <- data.frame(
    match_date = as.Date(c("2026-04-11", "2026-04-18", "2026-05-11", "2026-05-21", "2026-10-18", "2026-10-21")),
    league     = c("ENG", "UCL", "ENG", "UEL", "ENG", "UCL"),
    home_team  = c("Arsenal", "Arsenal", "Spurs", "Spurs", "Arsenal", "Arsenal"),
    away_team  = c("Everton", "Bayern", "Palace", "Man Utd", "Everton", "Bayern"),
    stringsAsFactors = FALSE
  )
  fx <- sched[c(1, 3, 5), ]
  pH <- c(0.55, 0.55, 0.55); pD <- c(0.25, 0.25, 0.25); pA <- c(0.20, 0.20, 0.20)
  out <- apply_euro_ko_sandwich_cal(fx, sched, pH, pD, pA, beta = -0.15)
  expect_equal(out$cup_ko_diff, c(1L, 1L, 0L))
  expect_equal(out$n_adjusted, 2L)
  expect_lt(out$prob_H[1], 0.55)
  expect_lt(out$prob_H[2], 0.55)
  expect_equal(out$prob_H[3], 0.55, tolerance = 1e-12)
  expect_equal(out$prob_H + out$prob_D + out$prob_A, c(1, 1, 1), tolerance = 1e-12)
  # Exact orientation symmetry
  fx_m <- fx; fx_m$home_team <- fx$away_team; fx_m$away_team <- fx$home_team
  out_m <- apply_euro_ko_sandwich_cal(fx_m, sched, pA, pD, pH, beta = -0.15)
  expect_equal(out_m$prob_A, out$prob_H, tolerance = 1e-12)
  expect_equal(out_m$prob_H, out$prob_A, tolerance = 1e-12)
  expect_equal(out_m$cup_ko_diff, -out$cup_ko_diff)
})

test_that("fill_predicted_xi_for_fixtures backfills Lag-1 XI causally without overwriting confirmed lineups", {
  df <- data.frame(
    match_id = c("m1", "m2", "m3", "m4"),
    match_date = as.Date(c("2026-01-01", "2026-01-08", "2026-01-15", "2026-01-16")),
    match_status = c("Played", "Played", "Fixture", "Fixture"),
    split = c("train", "train", "fixture", "fixture"),
    home_team = c("A", "B", "A", "B"),
    away_team = c("C", "A", "B", "C"),
    home_sum_panna = c(10.0, 20.0, NA_real_, 25.0),
    away_sum_panna = c(5.0, 12.0, NA_real_, NA_real_),
    sum_panna_diff = c(5.0, 8.0, NA_real_, NA_real_),
    stringsAsFactors = FALSE
  )
  out <- fill_predicted_xi_for_fixtures(df)
  # m3: A's last played XI was 12.0 (away in m2), B's last played XI was 20.0 (home in m2)
  expect_equal(out$home_sum_panna[3], 12.0)
  expect_equal(out$away_sum_panna[3], 20.0)
  expect_equal(out$sum_panna_diff[3], -8.0)
  expect_true(out$pred_xi_filled[3])
  # m4: B already has confirmed lineup 25.0 (MUST NOT be overwritten!); C gets Lag-1 = 5.0
  expect_equal(out$home_sum_panna[4], 25.0)
  expect_equal(out$away_sum_panna[4], 5.0)
  expect_equal(out$sum_panna_diff[4], 20.0)
  expect_true(out$pred_xi_filled[4])
  # Played rows untouched
  expect_false(out$pred_xi_filled[1])
  expect_false(out$pred_xi_filled[2])
})
