test_that("add_sportweather_football_features shields retractable-roof stadiums from rain and wind", {
  skip_if_not_installed("sportweather")
  df <- data.frame(
    venue = c("Anfield", "Santiago Bernab\u00e9u", "Veltins-Arena"),
    temp_avg = c(12, 16, 11),
    precipitation_total = c(12, 12, 12),
    wind_avg = c(38, 38, 38),
    humidity_avg = c(85, 85, 85),
    stringsAsFactors = FALSE
  )
  out <- add_sportweather_football_features(df)

  expect_false(out$roof_closed[1])
  expect_true(out$roof_closed[2])
  expect_true(out$roof_closed[3])

  expect_gt(out$wet_ball_index[1], 0.90)
  expect_equal(out$wet_ball_index[2], 0.0)
  expect_equal(out$wet_ball_index[3], 0.0)

  expect_gt(out$wind_disruption[1], 0.70)
  expect_equal(out$wind_disruption[2], 0.0)
  expect_equal(out$wind_disruption[3], 0.0)
  # Madrid altitude (~710m) has higher carry index than Anfield (~63m)
  expect_gt(out$carry_index[2], out$carry_index[1] + 0.05)
})
