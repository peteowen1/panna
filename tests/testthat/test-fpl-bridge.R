test_that("price_football_derivatives is exact, coherent, and orientation-symmetric", {
  d <- price_football_derivatives(c(1.8, 1.1), c(1.1, 1.8), rho = -0.05)
  expect_equal(d$p_home + d$p_draw + d$p_away, c(1, 1), tolerance = 1e-12)
  # Orientation symmetry
  expect_equal(d$p_home[1], d$p_away[2], tolerance = 1e-12)
  expect_equal(d$p_draw[1], d$p_draw[2], tolerance = 1e-12)
  expect_equal(d$p_over_2_5[1], d$p_over_2_5[2], tolerance = 1e-12)
  expect_equal(d$p_btts_yes[1], d$p_btts_yes[2], tolerance = 1e-12)
  expect_equal(d$p_clean_sheet_home[1], d$p_clean_sheet_away[2], tolerance = 1e-12)
  expect_equal(d$p_ah_home_m1_5[1], 1 - d$p_ah_home_p1_5[2], tolerance = 1e-12)
  # Monotonicity of Over totals
  expect_true(all(d$p_over_1_5 > d$p_over_2_5 & d$p_over_2_5 > d$p_over_3_5))
})

test_that("summarise_fpl_team_availability quantifies starter absence cleanly", {
  avail <- data.table::data.table(
    team = c("Arsenal", "Arsenal", "Arsenal", "Chelsea", "Chelsea"),
    player_name = c("P1", "P2", "P3", "C1", "C2"),
    play_prob = c(0.0, 1.0, 0.5, 1.0, 1.0),
    minutes = c(900, 900, 200, 900, 900),
    now_cost = c(10.0, 8.0, 5.0, 9.0, 9.0)
  )
  s <- summarise_fpl_team_availability(avail, min_starter_minutes = 180)
  ars <- s[team == "Arsenal"]
  che <- s[team == "Chelsea"]
  expect_equal(ars$missing_min_share, (900 + 100) / 2000, tolerance = 1e-9)
  expect_equal(ars$n_key_out, 1L)
  expect_equal(che$missing_min_share, 0.0)
  expect_equal(che$n_key_out, 0L)
})

test_that("load_fpl_availability handles missing directory gracefully and parses live snapshot if present", {
  empty <- load_fpl_availability("C:/dev/nonexistent_fpl_dir_xyz")
  expect_equal(nrow(empty), 0L)
  if (dir.exists("C:/dev/fplverse/data/raw/fpl")) {
    live <- load_fpl_availability("C:/dev/fplverse/data/raw/fpl", asof_date = as.Date("2026-12-04"))
    expect_gt(nrow(live), 400L)
    summ <- summarise_fpl_team_availability(live)
    expect_equal(nrow(summ), 20L)
    expect_true(all(summ$missing_min_share >= 0 & summ$missing_min_share <= 1))
  }
})

test_that("apply_fpl_availability_adjustment attenuates depleted squads symmetrically", {
  adj <- apply_fpl_availability_adjustment(
    lambda_home = c(1.6, 1.6), lambda_away = c(1.2, 1.2),
    home_missing_min_share = c(0.30, 0.00), away_missing_min_share = c(0.00, 0.30)
  )
  expect_lt(adj$adj_lambda_home[1], 1.6)
  expect_gt(adj$adj_lambda_away[1], 1.2)
  expect_gt(adj$adj_lambda_home[2], 1.6)
  expect_lt(adj$adj_lambda_away[2], 1.2)
  expect_equal(adj$home_avail_factor[1], adj$away_avail_factor[2], tolerance = 1e-12)
})

test_that("compute_matchup_style_features is strictly causal and captures set-piece mismatches", {
  tm <- data.table::data.table(
    match_id   = c("m1", "m1", "m2", "m2"),
    match_date = as.Date(c("2025-08-10", "2025-08-10", "2025-08-17", "2025-08-17")),
    team       = c("SetPieceFC", "WeakDefFC", "SetPieceFC", "WeakDefFC"),
    is_home    = c(TRUE, FALSE, TRUE, FALSE),
    sp_xg_for      = c(1.2, 0.1, 0.0, 9.9), # m2 future values must NOT leak into m2!
    sp_xg_against  = c(0.1, 1.4, 9.9, 0.0),
    direct_ratio   = c(0.8, 0.2, 0.0, 0.0),
    press_intensity = c(0.2, 0.9, 0.0, 0.0)
  )
  res <- compute_matchup_style_features(tm, alpha = 0.5)
  m1 <- res[match_id == "m1"]
  m2 <- res[match_id == "m2"]
  expect_equal(m1$sp_matchup_diff, 0.0)
  expect_gt(m2$sp_matchup_diff, 0.0) # SetPieceFC threat x WeakDefFC vuln > reverse
  expect_gt(m2$direct_press_diff, 0.0)
})

test_that("price_football_asian_handicap and goal_line handle quarter/integer/half lines with exact symmetry", {
  # Quarter line -0.75 vs swapped +0.75 MUST sum to exactly 1.0
  ah <- price_football_asian_handicap(c(1.8, 1.1), c(1.1, 1.8), line_home = c(-0.75, 0.75))
  expect_equal(ah$p_home_win + ah$p_home_half_win + ah$p_push + ah$p_home_half_loss + ah$p_home_loss,
               c(1, 1), tolerance = 1e-12)
  expect_equal(ah$p_home_fair[1], 1.0 - ah$p_home_fair[2], tolerance = 1e-12)
  expect_gt(ah$p_home_half_win[1], 0.15) # margin == 1 is a half-win on -0.75

  # DNB (line 0.0) gives exact non-zero push mass (draw) and symmetric 0.50 when equal
  dnb <- price_football_asian_handicap(1.4, 1.4, line_home = 0.0)
  expect_equal(dnb$p_home_fair, 0.50, tolerance = 1e-12)
  expect_gt(dnb$p_push, 0.20)

  # Goal line monotonicity: O/U 2.25 > O/U 2.5 > O/U 2.75
  gl <- price_football_goal_line(c(1.5, 1.5, 1.5), c(1.2, 1.2, 1.2), total_line = c(2.25, 2.5, 2.75))
  expect_gt(gl$p_over_fair[1], gl$p_over_fair[2])
  expect_gt(gl$p_over_fair[2], gl$p_over_fair[3])
  expect_equal(gl$p_over_fair + gl$p_under_fair, c(1, 1, 1), tolerance = 1e-12)
})
