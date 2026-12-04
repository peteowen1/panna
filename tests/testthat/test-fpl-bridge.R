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
