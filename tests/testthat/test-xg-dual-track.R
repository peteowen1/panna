test_that("predict_xg_full respects sign convention, bounds, and Gauss-Hermite attenuation", {
  p0 <- c(0.05, 0.20, 0.50, 0.80)
  # Zero skill and zero SD matches Track A identically
  expect_equal(predict_xg_full(p0, 0, 0, 0, 0), p0, tolerance = 1e-6)
  # Positive shooter skill increases goal prob; positive GK skill (good keeper) lowers goal prob
  p_elite_shooter <- predict_xg_full(p0, shooter_log_mult = 0.25)
  p_elite_gk <- predict_xg_full(p0, gk_log_skill = 0.25)
  expect_true(all(p_elite_shooter > p0))
  expect_true(all(p_elite_gk < p0))
  # Equal opposing skills cancel out
  expect_equal(predict_xg_full(p0, shooter_log_mult = 0.2, gk_log_skill = 0.2), p0, tolerance = 1e-6)
  # Large epistemic SD pulls extreme probabilities gently toward 0.5 (Jensen attenuation)
  p_hi_sd <- predict_xg_full(0.80, shooter_log_mult = 0, shooter_log_sd = 0.8)
  expect_lt(p_hi_sd, 0.80)
  expect_gt(p_hi_sd, 0.50)
  # predict_xgot_full delegates with positive = good keeper lowering goal prob
  expect_true(all(predict_xgot_full(p0, gk_log_skill = 0.2) < p0))
})

test_that("compute_causal_football_finishing is strictly causal and separates elite vs poor finishers", {
  set.seed(42)
  dates <- seq.Date(as.Date("2022-08-01"), by = "7 days", length.out = 60)
  df <- data.frame(
    player_id = rep(c("elite", "poor"), each = 60),
    player_name = rep(c("Elite Finisher", "Poor Finisher"), each = 60),
    team_name = rep(c("Club A", "Club B"), each = 60),
    league = "EPL",
    match_id = paste0("m_", rep(seq_len(60), 2)),
    match_date = rep(dates, 2),
    shots = 3L,
    penalty_goals = 0L,
    npxg = 0.40,
    npgoals = c(rbinom(60, 3, 0.22), rbinom(60, 3, 0.05)),
    stringsAsFactors = FALSE
  )
  res <- compute_causal_football_finishing(df, k_prior = 20, min_shots = 20L)
  expect_equal(unique(res$leaderboard$sign_convention), "positive_is_good")
  # Strict causality: day-1 predictions see zero prior history -> log_mult == 0
  day1 <- res$match_preds[match_date == dates[1]]
  expect_true(all(abs(day1$shooter_log_mult) < 1e-12))
  # Elite finisher ranks #1 with positive skill; poor finisher ranks #2 with negative skill
  expect_equal(res$leaderboard$player_id[1], "elite")
  expect_gt(res$leaderboard$finishing_goals_per_100[1], 0)
  expect_lt(res$leaderboard$finishing_goals_per_100[2], 0)
  # Monthly snapshots produced cleanly
  expect_true(nrow(res$monthly) > 0)
  expect_equal(unique(res$monthly$sign_convention), "positive_is_good")
})

test_that("compute_causal_gk_shotstopping is strictly causal with positive = good convention", {
  set.seed(99)
  dates <- seq.Date(as.Date("2022-08-01"), by = "7 days", length.out = 60)
  df <- data.frame(
    player_id = rep(c("wall", "sieve"), each = 60),
    player_name = rep(c("Wall GK", "Sieve GK"), each = 60),
    team_name = rep(c("Club A", "Club B"), each = 60),
    league = "EPL",
    match_id = paste0("m_", rep(seq_len(60), 2)),
    match_date = rep(dates, 2),
    xgot_faced = 1.5,
    goals_conceded = c(rpois(60, 0.9), rpois(60, 2.1)),
    stringsAsFactors = FALSE
  )
  res <- compute_causal_gk_shotstopping(df, k_prior = 40, min_xgot = 10)
  expect_equal(unique(res$leaderboard$sign_convention), "positive_is_good")
  # Strict causality: day-1 predictions have zero skill
  day1 <- res$match_preds[match_date == dates[1]]
  expect_true(all(abs(day1$gk_log_skill) < 1e-12))
  # Wall GK concedes fewer goals -> ranks #1 with POSITIVE saved_per_100_xgot
  expect_equal(res$leaderboard$player_id[1], "wall")
  expect_gt(res$leaderboard$saved_per_100_xgot[1], 0)
  expect_lt(res$leaderboard$saved_per_100_xgot[2], 0)
})
