# Tests for Shipment 2: Joint Opponent-Adjusted Poisson Team Strength Ratings

make_synth_matches <- function(n_rounds = 20L, seed = 42L) {
  withr::local_seed(seed)
  teams <- c("Elite", "Good", "AvgA", "AvgB", "Weak", "Poor")
  true_att <- c(Elite = 0.55, Good = 0.25, AvgA = 0.0, AvgB = 0.0, Weak = -0.25, Poor = -0.50)
  true_def <- c(Elite = 0.50, Good = 0.20, AvgA = 0.0, AvgB = 0.0, Weak = -0.20, Poor = -0.45)

  pairs <- expand.grid(home = teams, away = teams, stringsAsFactors = FALSE)
  pairs <- pairs[pairs$home != pairs$away, ]

  rows <- vector("list", n_rounds)
  start_dt <- as.Date("2024-01-01")
  mid_counter <- 0L
  for (r in seq_len(n_rounds)) {
    d <- pairs
    d$match_date <- start_dt + (r - 1L) * 14L
    d$league <- "SYN"
    d$match_id <- sprintf("syn_%04d", mid_counter + seq_len(nrow(d)))
    mid_counter <- mid_counter + nrow(d)
    mu_h <- exp(0.15 + true_att[d$home] - true_def[d$away] + 0.25)
    mu_a <- exp(0.15 + true_att[d$away] - true_def[d$home])
    d$home_xg <- stats::rgamma(nrow(d), shape = 6, rate = 6 / mu_h)
    d$away_xg <- stats::rgamma(nrow(d), shape = 6, rate = 6 / mu_a)
    d$home_goals <- stats::rpois(nrow(d), lambda = mu_h)
    d$away_goals <- stats::rpois(nrow(d), lambda = mu_a)
    d$is_neutral_venue <- 0L
    names(d)[names(d) == "home"] <- "home_team"
    names(d)[names(d) == "away"] <- "away_team"
    rows[[r]] <- d
  }
  do.call(rbind, rows)
}

test_that("fit_joint_team_strength converges and follows positive = good sign convention", {
  df <- make_synth_matches(n_rounds = 12L)
  fit <- panna::fit_joint_team_strength(df, target = "blend", xg_weight = 0.70, lambda_team = 5.0)

  expect_s3_class(fit, "joint_team_strength")
  expect_true(fit$converged)
  expect_identical(fit$sign_convention, "positive_is_good")
  expect_identical(attr(fit$ratings, "sign_convention"), "positive_is_good")

  # Elite has highest att, def, and net; Poor has lowest
  expect_gt(fit$att[["Elite"]], fit$att[["Poor"]])
  expect_gt(fit$def[["Elite"]], fit$def[["Poor"]])
  expect_gt(fit$att[["Elite"]], 0.20)
  expect_gt(fit$def[["Elite"]], 0.20)
  expect_lt(fit$att[["Poor"]], -0.20)
  expect_lt(fit$def[["Poor"]], -0.20)

  # Positive home-field advantage recovered
  expect_gt(fit$cov[["is_home"]], 0.10)

  # Predictions: Elite vs Poor at home has higher expected goals for Elite than Poor
  pr <- panna::predict_joint_team_goals(fit, home_team = "Elite", away_team = "Poor", league = "SYN")
  expect_gt(pr$home_joint_pred_goals, pr$away_joint_pred_goals * 2)
  expect_gt(pr$joint_net_diff, 0.8)

  # Neutral venue symmetry: Elite vs Elite neutral gives identical home/away pred goals
  pr_neut <- panna::predict_joint_team_goals(
    fit, home_team = "Elite", away_team = "Elite", league = "SYN", is_neutral = TRUE
  )
  expect_equal(pr_neut$home_joint_pred_goals, pr_neut$away_joint_pred_goals, tolerance = 1e-12)
})

test_that("fit_joint_team_strength handles missing xG by falling back to goals", {
  df <- make_synth_matches(n_rounds = 8L)
  df$home_xg[seq(1L, nrow(df), by = 2L)] <- NA_real_
  df$away_xg[seq(1L, nrow(df), by = 2L)] <- NA_real_

  fit <- panna::fit_joint_team_strength(df, target = "blend")
  expect_true(fit$converged)
  expect_true(all(is.finite(fit$att)))
  expect_true(all(is.finite(fit$def)))
  expect_gt(fit$att[["Elite"]], fit$att[["Poor"]])
})

test_that("fit_joint_team_strength splint_mode recovers positive net_players man-advantage", {
  withr::local_seed(99L)
  df <- make_synth_matches(n_rounds = 10L)
  df$duration <- 45
  # Assign half the splints to 11v10 (home up a man) and inflate home scoring / deflate away scoring
  up_idx <- seq_len(nrow(df)) %% 3L == 0L
  df$n_players_home <- 11L
  df$n_players_away <- ifelse(up_idx, 10L, 11L)
  df$home_goals[up_idx] <- stats::rpois(sum(up_idx), lambda = 1.6)
  df$away_goals[up_idx] <- stats::rpois(sum(up_idx), lambda = 0.25)
  df$home_xg[up_idx] <- 1.6
  df$away_xg[up_idx] <- 0.25

  fit_sp <- panna::fit_joint_team_strength(df, target = "blend", splint_mode = TRUE, lambda_team = 5.0)
  expect_true(fit_sp$converged)
  expect_true(fit_sp$splint_mode)
  expect_true(all(c("is_home", "net_players", "abs_reds") %in% names(fit_sp$cov)))
  expect_gt(fit_sp$cov[["net_players"]], 0.30)
})

test_that("compute_walkforward_team_strength has zero future leakage and is mirror_match_rows safe", {
  df <- make_synth_matches(n_rounds = 12L)
  upcoming <- data.frame(
    match_id = "up_1",
    league = "SYN",
    home_team = "Elite",
    away_team = "Poor",
    is_neutral_venue = 0L,
    stringsAsFactors = FALSE
  )

  wf1 <- panna::compute_walkforward_team_strength(
    played = df, upcoming = upcoming, step_days = 30L, min_train_matches = 60L
  )

  # Mutate the final 2 rounds drastically (give Poor 20 goals every game)
  df2 <- df
  late_cut <- max(df$match_date) - 20L
  late_idx <- df2$match_date >= late_cut
  df2$home_goals[late_idx] <- 20L
  df2$away_goals[late_idx] <- 0L
  df2$home_xg[late_idx] <- 20
  df2$away_xg[late_idx] <- 0

  wf2 <- panna::compute_walkforward_team_strength(
    played = df2, upcoming = upcoming, step_days = 30L, min_train_matches = 60L
  )

  # Every match BEFORE late_cut must have BIT-FOR-BIT identical predictions
  early_ids <- df$match_id[df$match_date < late_cut]
  p1 <- wf1$per_match[wf1$per_match$match_id %in% early_ids, ]
  p2 <- wf2$per_match[wf2$per_match$match_id %in% early_ids, ]
  expect_equal(p1, p2, tolerance = 0)

  # Upcoming fixture must change (because final_fit sees the mutated late games)
  expect_false(isTRUE(all.equal(wf1$upcoming$home_joint_pred_goals, wf2$upcoming$home_joint_pred_goals)))

  # Mirror safety check: mirror_match_rows swaps home_joint_* <-> away_joint_* and negates joint_*_diff
  scored <- wf1$per_match[!is.na(wf1$per_match$home_joint_pred_goals), ][1:5, ]
  mir <- panna::mirror_match_rows(scored)
  expect_equal(mir$home_joint_att, scored$away_joint_att)
  expect_equal(mir$away_joint_att, scored$home_joint_att)
  expect_equal(mir$home_joint_def, scored$away_joint_def)
  expect_equal(mir$home_joint_pred_goals, scored$away_joint_pred_goals)
  expect_equal(mir$joint_att_diff, -scored$joint_att_diff)
  expect_equal(mir$joint_def_diff, -scored$joint_def_diff)
  expect_equal(mir$joint_net_diff, -scored$joint_net_diff)
})
