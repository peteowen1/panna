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

test_that("fit_joint_team_strength clean penalty target removes binary penalty-conversion noise", {
  df_base <- make_synth_matches(n_rounds = 10L, seed = 101L)
  # Construct explicit non-penalty components + penalties
  df_scored <- df_base
  df_scored$home_npxg <- df_base$home_xg
  df_scored$away_npxg <- df_base$away_xg
  pen_rows <- seq(1L, nrow(df_base), by = 3L)
  df_scored$home_pens <- ifelse(seq_len(nrow(df_base)) %in% pen_rows, 1L, 0L)
  df_scored$away_pens <- 0L
  df_scored$home_pen_goals <- df_scored$home_pens
  df_scored$away_pen_goals <- 0L
  # Total goals = non-penalty goals + penalty goals
  df_scored$home_goals <- df_base$home_goals + df_scored$home_pen_goals
  df_scored$home_xg <- df_scored$home_npxg + df_scored$home_pens * 0.76

  # Identical match history EXCEPT every penalty was MISSED (pen_goals = 0, pens = 1)
  df_missed <- df_scored
  df_missed$home_pen_goals <- 0L
  df_missed$home_goals <- df_base$home_goals

  fit_scored <- panna::fit_joint_team_strength(
    df_scored, target = "blend", xg_weight = 0.70, pen_weight = 0.50, pen_xg = 0.76, lambda_team = 5.0
  )
  fit_missed <- panna::fit_joint_team_strength(
    df_missed, target = "blend", xg_weight = 0.70, pen_weight = 0.50, pen_xg = 0.76, lambda_team = 5.0
  )

  # Identical target y -> identical mu0, fe, att, def, cov (zero conversion noise!)
  expect_identical(fit_scored$n_clean_pen_obs, as.integer(2L * nrow(df_base)))
  expect_equal(fit_scored$mu0, fit_missed$mu0, tolerance = 1e-12)
  expect_equal(fit_scored$att, fit_missed$att, tolerance = 1e-12)
  expect_equal(fit_scored$def, fit_missed$def, tolerance = 1e-12)
  expect_equal(fit_scored$cov, fit_missed$cov, tolerance = 1e-12)
  # Only goal_scale differs because total observed goals differ between scored vs missed
  expect_gt(fit_scored$goal_scale, fit_missed$goal_scale)

  # Exact formula equivalence: passing pre-blended target as target = "xg" matches
  # 0.70*npxG + 0.30*npG + 0.50*(0.76*pens) bit-for-bit on theta
  df_exact <- df_scored
  df_exact$home_npxg <- 0.70 * df_scored$home_npxg +
    0.30 * pmax(df_scored$home_goals - df_scored$home_pen_goals, 0) +
    0.50 * (0.76 * df_scored$home_pens)
  df_exact$away_npxg <- 0.70 * df_scored$away_npxg +
    0.30 * pmax(df_scored$away_goals - df_scored$away_pen_goals, 0) +
    0.50 * (0.76 * df_scored$away_pens)
  fit_exact <- panna::fit_joint_team_strength(
    df_exact, target = "xg", prefer_npxg = TRUE, lambda_team = 5.0
  )
  expect_equal(fit_scored$mu0, fit_exact$mu0, tolerance = 1e-12)
  expect_equal(fit_scored$att, fit_exact$att, tolerance = 1e-12)
  expect_equal(fit_scored$def, fit_exact$def, tolerance = 1e-12)
  expect_equal(fit_scored$goal_scale, fit_exact$goal_scale, tolerance = 1e-12)

  # Equivalent when specifying home_np_goals/away_np_goals instead of home_pen_goals/away_pen_goals
  df_npg <- df_scored
  df_npg$home_np_goals <- df_base$home_goals
  df_npg$away_np_goals <- df_base$away_goals
  df_npg$home_pen_goals <- NULL
  df_npg$away_pen_goals <- NULL
  fit_npg <- panna::fit_joint_team_strength(
    df_npg, target = "blend", xg_weight = 0.70, pen_weight = 0.50, pen_xg = 0.76, lambda_team = 5.0
  )
  expect_equal(fit_npg$att, fit_scored$att, tolerance = 1e-12)
  expect_equal(fit_npg$def, fit_scored$def, tolerance = 1e-12)
})

test_that("fit_joint_team_strength falls back row-by-row when penalty columns are NA or absent", {
  df <- make_synth_matches(n_rounds = 8L, seed = 202L)

  # Absent penalty columns -> bit-for-bit identical regardless of pen_weight/pen_xg
  fit_a <- panna::fit_joint_team_strength(df, target = "blend", xg_weight = 0.70, pen_weight = 0.50)
  fit_b <- panna::fit_joint_team_strength(df, target = "blend", xg_weight = 0.70, pen_weight = 0.00, pen_xg = 0.50)
  expect_identical(fit_a$n_clean_pen_obs, 0L)
  expect_equal(fit_a$mu0, fit_b$mu0, tolerance = 0)
  expect_equal(fit_a$att, fit_b$att, tolerance = 0)
  expect_equal(fit_a$def, fit_b$def, tolerance = 0)
  expect_equal(fit_a$goal_scale, fit_b$goal_scale, tolerance = 0)

  # All-NA penalty columns -> bit-for-bit identical to absent penalty columns
  df_na <- df
  df_na$home_npxg <- NA_real_
  df_na$away_npxg <- NA_real_
  df_na$home_pens <- NA_real_
  df_na$away_pens <- NA_real_
  df_na$home_pen_goals <- NA_real_
  df_na$away_pen_goals <- NA_real_
  fit_na <- panna::fit_joint_team_strength(df_na, target = "blend", xg_weight = 0.70, pen_weight = 0.50)
  expect_identical(fit_na$n_clean_pen_obs, 0L)
  expect_equal(fit_na$att, fit_a$att, tolerance = 0)
  expect_equal(fit_na$def, fit_a$def, tolerance = 0)

  # Mixed rows: half clean-penalty, quarter xG fallback (NA pens), quarter goals fallback (NA npxg & xG)
  df_mix <- df
  n <- nrow(df_mix)
  idx_clean <- seq_len(n) <= floor(n / 2)
  idx_xg_fb <- seq_len(n) > floor(n / 2) & seq_len(n) <= floor(3 * n / 4)
  idx_g_fb  <- seq_len(n) > floor(3 * n / 4)

  df_mix$home_npxg <- ifelse(idx_clean, df$home_xg, NA_real_)
  df_mix$away_npxg <- ifelse(idx_clean, df$away_xg, NA_real_)
  df_mix$home_pens <- ifelse(idx_clean, 0, NA_real_)
  df_mix$away_pens <- ifelse(idx_clean, 0, NA_real_)
  df_mix$home_pen_goals <- ifelse(idx_clean, 0, NA_real_)
  df_mix$away_pen_goals <- ifelse(idx_clean, 0, NA_real_)
  df_mix$home_xg[idx_g_fb] <- NA_real_
  df_mix$away_xg[idx_g_fb] <- NA_real_

  fit_mix <- panna::fit_joint_team_strength(df_mix, target = "blend", xg_weight = 0.70, pen_weight = 0.50)
  expect_true(fit_mix$converged)
  expect_identical(fit_mix$n_clean_pen_obs, as.integer(2L * sum(idx_clean)))

  # With 0 pens and npxg == xg on idx_clean, fit_mix must match df with idx_g_fb xG set to NA
  df_ref <- df
  df_ref$home_xg[idx_g_fb] <- NA_real_
  df_ref$away_xg[idx_g_fb] <- NA_real_
  fit_ref <- panna::fit_joint_team_strength(df_ref, target = "blend", xg_weight = 0.70)
  expect_equal(fit_mix$att, fit_ref$att, tolerance = 1e-12)
  expect_equal(fit_mix$def, fit_ref$def, tolerance = 1e-12)

  # compute_walkforward_team_strength forwards pen_weight & pen_xg cleanly
  wf_clean <- panna::compute_walkforward_team_strength(
    played = df_mix, step_days = 30L, min_train_matches = 60L,
    pen_weight = 0.50, pen_xg = 0.76
  )
  expect_equal(wf_clean$final_fit$pen_weight, 0.50)
  expect_equal(wf_clean$final_fit$pen_xg, 0.76)
  expect_identical(wf_clean$final_fit$n_clean_pen_obs, as.integer(2L * sum(idx_clean)))
})
