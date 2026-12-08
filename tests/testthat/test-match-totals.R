test_that("adjust_football_totals_context handles roof-closed invariance, weather suppression, and striker/GK shocks", {
  base <- adjust_football_totals_context(1.50, 1.20)
  expect_equal(base$pred_home_goals, 1.50, tolerance = 1e-6)
  expect_equal(base$pred_away_goals, 1.20, tolerance = 1e-6)
  expect_equal(base$prob_H + base$prob_D + base$prob_A, 1.0, tolerance = 1e-6)

  # Heavy wind + rain suppresses expected goals & Over 2.5
  storm <- adjust_football_totals_context(1.50, 1.20, wind_disruption = 1.5, wet_ball_index = 1.2, roof_closed = FALSE)
  expect_lt(storm$pred_home_goals, base$pred_home_goals)
  expect_lt(storm$pred_away_goals, base$pred_away_goals)
  expect_lt(storm$prob_over25, base$prob_over25)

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

  df1 <- data.frame(home_sum_osr = 3.2, away_sum_osr = 2.1, home_roll_xg_for = 1.8, away_roll_xg_for = 1.1, home_roll_xg_ag = 0.9, away_roll_xg_ag = 1.5)
  df2 <- data.frame(home_sum_osr = 2.1, away_sum_osr = 3.2, home_roll_xg_for = 1.1, away_roll_xg_for = 1.8, home_roll_xg_ag = 1.5, away_roll_xg_ag = 0.9)
  f1 <- build_symmetric_totals_features(df1)
  f2 <- build_symmetric_totals_features(df2)
  expect_equal(f1$sum_sum_osr, f2$sum_sum_osr)
  expect_equal(f1$absd_sum_osr, f2$absd_sum_osr)
  expect_equal(f1$tot_xg_matchup, f2$tot_xg_matchup)
})
