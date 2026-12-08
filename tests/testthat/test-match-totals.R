test_that("adjust_football_totals_context handles roof-closed invariance, weather suppression, and striker/GK shocks", {
  base <- adjust_football_totals_context(1.50, 1.20)
  expect_equal(base$pred_home_goals, 1.50, tolerance = 1e-6)
  expect_equal(base$pred_away_goals, 1.20, tolerance = 1e-6)
  expect_equal(base$prob_H + base$prob_D + base$prob_A, 1.0, tolerance = 1e-6)

  # Heavy wind suppresses expected goals & Over 2.5 (n=2,812 Euro-10 calibrated wind_beta=-0.08, wet_beta=0.0)
  storm <- adjust_football_totals_context(1.50, 1.20, wind_disruption = 1.5, wet_ball_index = 1.2, roof_closed = FALSE)
  expect_lt(storm$pred_home_goals, base$pred_home_goals)
  expect_lt(storm$pred_away_goals, base$pred_away_goals)
  expect_lt(storm$prob_over25, base$prob_over25)
  # Calm rain alone has zero default suppression (wet_beta = 0.0 empirically on modern drained turf)
  calm_rain <- adjust_football_totals_context(1.50, 1.20, wind_disruption = 0.0, wet_ball_index = 1.5, roof_closed = FALSE)
  expect_equal(calm_rain$prob_over25, base$prob_over25, tolerance = 1e-10)

  # Roof closed zeros outdoor weather completely
  indoor <- adjust_football_totals_context(1.50, 1.20, wind_disruption = 1.5, wet_ball_index = 1.2, roof_closed = TRUE)
  expect_equal(indoor$prob_over25, base$prob_over25, tolerance = 1e-10)
  expect_equal(indoor$weather_log_shift, 0.0)

  # Home star striker benched lowers home goals & Over 2.5; Away backup GK raises home goals & Over 2.5
  no_striker <- adjust_football_totals_context(1.50, 1.20, home_striker_delta = -0.8)
  expect_lt(no_striker$pred_home_goals, base$pred_home_goals)
  expect_lt(no_striker$prob_over25, base$prob_over25)

  backup_gk <- adjust_football_totals_context(1.50, 1.20, away_gk_delta = -0.8)
  expect_gt(backup_gk$pred_home_goals, base$pred_home_goals)
  expect_gt(backup_gk$prob_over25, base$prob_over25)

  # Strict Home <-> Away orientation symmetry
  s1 <- adjust_football_totals_context(1.65, 1.15, wind_disruption = 0.8, home_striker_delta = -0.5, away_gk_delta = -0.4)
  s2 <- adjust_football_totals_context(1.15, 1.65, wind_disruption = 0.8, away_striker_delta = -0.5, home_gk_delta = -0.4)
  expect_equal(s1$prob_over25, s2$prob_over25, tolerance = 1e-6)
  expect_equal(s1$prob_btts, s2$prob_btts, tolerance = 1e-6)
  expect_equal(s1$prob_H, s2$prob_A, tolerance = 1e-6)
})

test_that("compute_lineup_striker_gk_deltas and build_symmetric_totals_features work cleanly", {
  pr <- data.frame(player_id = c("gk1", "gk2", "f1", "f2", "m1"), osr = c(0, 0, 1.2, 0.3, 0.4), dsr = c(0.8, 0.1, 0, 0, 0.2))
  exp_xi <- data.frame(player_id = c("gk1", "f1", "m1"), pos_group = c("gk", "fwd", "mid"))
  conf_xi <- data.frame(player_id = c("gk2", "f2", "m1"), pos_group = c("gk", "fwd", "mid"))
  d <- compute_lineup_striker_gk_deltas(conf_xi, exp_xi, pr)
  expect_true(d$gk_changed)
  expect_equal(d$striker_delta, -0.9, tolerance = 1e-10)
  expect_equal(d$gk_delta, -0.7, tolerance = 1e-10)

  df1 <- data.frame(
    home_sum_osr = 3.2, away_sum_osr = 2.1,
    home_roll_xg_for = 1.8, away_roll_xg_for = 1.1,
    home_roll_xg_ag = 0.9, away_roll_xg_ag = 1.5,
    home_roll_op_xg_for = 1.4, away_roll_op_xg_for = 0.8,
    home_roll_op_xg_ag = 0.7, away_roll_op_xg_ag = 1.2,
    home_roll_offsides_provoked = 2.8, away_roll_offsides_provoked = 2.1
  )
  df2 <- data.frame(
    home_sum_osr = 2.1, away_sum_osr = 3.2,
    home_roll_xg_for = 1.1, away_roll_xg_for = 1.8,
    home_roll_xg_ag = 1.5, away_roll_xg_ag = 0.9,
    home_roll_op_xg_for = 0.8, away_roll_op_xg_for = 1.4,
    home_roll_op_xg_ag = 1.2, away_roll_op_xg_ag = 0.7,
    home_roll_offsides_provoked = 2.1, away_roll_offsides_provoked = 2.8
  )
  f1 <- build_symmetric_totals_features(df1)
  f2 <- build_symmetric_totals_features(df2)
  expect_equal(f1$sum_sum_osr, f2$sum_sum_osr)
  expect_equal(f1$absd_sum_osr, f2$absd_sum_osr)
  expect_equal(f1$tot_xg_matchup, f2$tot_xg_matchup)
  expect_equal(f1$tot_op_xg_matchup, f2$tot_op_xg_matchup)
  expect_equal(f1$sum_high_line, f2$sum_high_line)
  expect_equal(f1$sum_high_line, 4.9, tolerance = 1e-10)
})

test_that("compute_opta_totals_tactics is strictly causal and high_line_sum lifts O/U 2.5 cleanly", {
  # 6 chronological matches between team A and team B: match 6 must use ONLY matches 1..5
  fx <- data.frame(
    match_id = paste0("m", 1:6),
    match_date = as.Date("2025-01-01") + seq(0, 35, by = 7),
    home_team_id = rep("A", 6),
    away_team_id = rep("B", 6)
  )
  tm <- data.frame(
    match_id = rep(paste0("m", 1:6), each = 2),
    team_id = rep(c("A", "B"), times = 6),
    op_xg = c(1.0, 0.5, 1.0, 0.5, 1.0, 0.5, 1.0, 0.5, 1.0, 0.5, 9.9, 9.9),
    offsides_provoked = c(3.0, 2.0, 3.0, 2.0, 3.0, 2.0, 3.0, 2.0, 3.0, 2.0, 99.0, 99.0)
  )
  res <- compute_opta_totals_tactics(fx, tm, window = 15L, min_matches = 5L)
  m5 <- res[match_id == "m5"]
  m6 <- res[match_id == "m6"]
  # First 5 matches must be NA (min_matches = 5 prior matches)
  expect_true(is.na(m5$home_roll_op_xg_for))
  # Match 6 uses ONLY matches 1..5 (9.9 and 99.0 in match 6 must NOT leak!)
  expect_equal(m6$home_roll_op_xg_for, 1.0, tolerance = 1e-10)
  expect_equal(m6$home_roll_op_xg_ag, 0.5, tolerance = 1e-10)
  expect_equal(m6$away_roll_op_xg_for, 0.5, tolerance = 1e-10)
  expect_equal(m6$sum_high_line, 5.0, tolerance = 1e-10)

  # High-line adjustment lifts Over 2.5 symmetrically and is zero when NA or at baseline
  base <- adjust_football_totals_context(1.45, 1.25)
  hi <- adjust_football_totals_context(1.45, 1.25, high_line_sum = 6.0)
  lo <- adjust_football_totals_context(1.45, 1.25, high_line_sum = 1.6)
  expect_gt(hi$prob_over25, base$prob_over25)
  expect_lt(lo$prob_over25, base$prob_over25)
  expect_equal(adjust_football_totals_context(1.45, 1.25, high_line_sum = 3.6)$prob_over25, base$prob_over25, tolerance = 1e-10)

  # compute_xi_u23_counts counts only starters strictly under 23 on match_date
  fx_u <- data.frame(match_id = "m1", match_date = as.Date("2025-10-01"), home_team_id = "H", away_team_id = "A")
  lu_u <- data.frame(
    match_id = rep("m1", 5),
    team_id = c("H", "H", "H", "A", "A"),
    player_id = c("p1", "p2", "p3", "p4", "p5"),
    is_starter = c(TRUE, TRUE, FALSE, TRUE, TRUE)
  )
  pl_u <- data.frame(
    player_id = c("p1", "p2", "p3", "p4", "p5"),
    dob = as.Date(c("2004-05-01", "2003-08-01", "2005-01-01", "1998-01-01", "2004-01-01"))
  )
  u_res <- compute_xi_u23_counts(fx_u, lu_u, pl_u)
  expect_equal(u_res$home_n_u23, 2L)
  expect_equal(u_res$away_n_u23, 1L)
  expect_equal(u_res$diff_u23, 1L)

  # Mirror symmetry + Lag-1 predicted-XI backfill parity on new Opta tactics & U23 cols
  m_df <- data.frame(
    match_id = c("m1", "m2"),
    match_date = as.Date(c("2025-10-01", "2025-10-08")),
    match_status = c("Played", "Fixture"),
    home_team = c("TeamA", "TeamA"),
    away_team = c("TeamB", "TeamB"),
    home_roll_op_xg_for = c(1.4, 1.4), away_roll_op_xg_for = c(0.8, 0.8),
    tot_op_xg_matchup = c(2.2, 2.2), sum_high_line = c(4.9, 4.9),
    home_n_u23 = c(3, NA_real_), away_n_u23 = c(1, NA_real_), diff_u23 = c(2, NA_real_)
  )
  mir <- mirror_match_rows(m_df[1, , drop = FALSE])
  expect_equal(mir$home_roll_op_xg_for, 0.8)
  expect_equal(mir$home_n_u23, 1)
  expect_equal(mir$away_n_u23, 3)
  expect_equal(mir$diff_u23, -2)
  expect_equal(mir$tot_op_xg_matchup, 2.2)
  expect_equal(mir$sum_high_line, 4.9)

  bf <- fill_predicted_xi_for_fixtures(m_df, fixtures_only = TRUE)
  expect_equal(bf$home_n_u23[2], 3)
  expect_equal(bf$away_n_u23[2], 1)
  expect_equal(bf$diff_u23[2], 2)
})
