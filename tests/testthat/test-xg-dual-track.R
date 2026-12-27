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

test_that("compute_causal_xi_finishing_gk is strictly causal, detects backup GK dropoff, and mirrors cleanly", {
  dates <- seq.Date(as.Date("2024-08-01"), by = "7 days", length.out = 8)
  matches <- data.frame(
    match_id = paste0("m", 1:8),
    match_date = dates,
    home_team_id = "H",
    away_team_id = "A",
    stringsAsFactors = FALSE
  )
  # Build 11 starters per side; on match 6, Home switches from regular GK ("h_gk1") to backup ("h_gk2")
  lu_list <- lapply(1:8, function(k) {
    h_gk <- if (k == 6L) "h_gk2" else "h_gk1"
    data.frame(
      match_id = paste0("m", k),
      match_date = dates[k],
      team_id = c(rep("H", 11), rep("A", 11)),
      player_id = c(h_gk, paste0("h_of", 1:10), "a_gk1", paste0("a_of", 1:10)),
      position = c("Goalkeeper", rep("Midfielder", 10), "Goalkeeper", rep("Midfielder", 10)),
      formation_place = c("1", as.character(2:11), "1", as.character(2:11)),
      is_starter = TRUE,
      stringsAsFactors = FALSE
    )
  })
  lu <- do.call(rbind, lu_list)

  # Home striker h_of1 finishes above xG; regular GK h_gk1 is elite (concedes 0.2 on 2.0 xGOT);
  # Away GK a_gk1 is poor (concedes 3.0 on 2.0 xGOT); backup GK h_gk2 has zero prior history.
  xm_list <- lapply(1:8, function(k) {
    h_gk <- if (k == 6L) "h_gk2" else "h_gk1"
    data.frame(
      match_id = paste0("m", k),
      match_date = dates[k],
      player_id = c("h_of1", "a_of1", h_gk, "a_gk1"),
      shots = c(4L, 4L, 0L, 0L),
      penalty_goals = 0L,
      npgoals = c(2, 0, NA, NA),
      npxg = c(0.6, 0.6, NA, NA),
      xgot_faced = c(NA, NA, 2.0, 2.0),
      goals_conceded = c(NA, NA, if (k == 6L) 4.0 else 0.2, 3.0),
      stringsAsFactors = FALSE
    )
  })
  xm <- do.call(rbind, xm_list)

  out <- compute_causal_xi_finishing_gk(matches, lu, xm, k_fin = 10, k_gk = 10, reg_gk_min_starts = 3L)
  expect_equal(attr(out, "sign_convention"), "positive_is_good")
  expect_equal(nrow(out), 8L)

  # Strict causality on match 1: zero prior history -> 0 finishing & 0 GK skill, NA backup_gk
  expect_equal(out[match_id == "m1", xi_fin_weighted_diff], 0, tolerance = 1e-12)
  expect_equal(out[match_id == "m1", gk_skill_diff], 0, tolerance = 1e-12)
  expect_true(is.na(out[match_id == "m1", home_backup_gk]))

  # Match 5 (regular GK starts after 4 prior matches): positive finishing & GK advantage, backup_gk = 0
  expect_gt(out[match_id == "m5", xi_fin_weighted_diff], 0)
  expect_gt(out[match_id == "m5", xi_fin_xgoals_diff], 0)
  expect_gt(out[match_id == "m5", gk_skill_diff], 0)
  expect_equal(out[match_id == "m5", home_backup_gk], 0)
  expect_equal(out[match_id == "m5", home_gk_vs_reg], 0, tolerance = 1e-12)

  # Match 6 (backup GK h_gk2 starts for Home): backup_gk == 1, negative gk_vs_reg dropoff & exp dropoff!
  expect_equal(out[match_id == "m6", home_backup_gk], 1)
  expect_equal(out[match_id == "m6", away_backup_gk], 0)
  expect_equal(out[match_id == "m6", backup_gk_diff], 1)
  expect_lt(out[match_id == "m6", home_gk_vs_reg], 0)
  expect_lt(out[match_id == "m6", home_gk_vs_reg_exp], 0)

  # Strict future-mutation invariance: modifying match 7-8 outcomes must NOT alter matches 1-6!
  xm_mut <- xm
  xm_mut$npgoals[xm_mut$match_id %in% c("m7", "m8")] <- 99
  xm_mut$goals_conceded[xm_mut$match_id %in% c("m7", "m8")] <- 99
  out_mut <- compute_causal_xi_finishing_gk(matches, lu, xm_mut, k_fin = 10, k_gk = 10, reg_gk_min_starts = 3L)
  expect_equal(out[1:6], out_mut[1:6], tolerance = 1e-12)

  # Orientation symmetry under mirror_match_rows()
  mir <- mirror_match_rows(out[match_id == "m6"])
  expect_equal(mir$home_gk_skill, out[match_id == "m6", away_gk_skill])
  expect_equal(mir$gk_skill_diff, -out[match_id == "m6", gk_skill_diff])
  expect_equal(mir$backup_gk_diff, -out[match_id == "m6", backup_gk_diff])
  expect_equal(mir$tot_backup_gk, out[match_id == "m6", tot_backup_gk])
})
