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
