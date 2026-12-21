test_that("fit_ridge_poisson_strength supports asymmetric att/def shrinkage and Bayesian mu0 priors", {
  dates <- seq.Date(as.Date("2025-08-15"), by = "7 days", length.out = 6)
  matches <- data.frame(
    match_date = rep(dates, each = 2),
    league = "ENG",
    home_team = rep(c("Strong", "Weak"), 6),
    away_team = rep(c("Weak", "Strong"), 6),
    home_goals = rep(c(3, 0), 6),
    away_goals = rep(c(0, 3), 6),
    home_xg = rep(c(2.6, 0.4), 6),
    away_xg = rep(c(0.4, 2.6), 6),
    stringsAsFactors = FALSE
  )

  # Default asymmetric: lambda_att = 2.5, lambda_def = 5.0
  fit_asym <- fit_ridge_poisson_strength(matches, as_of_date = as.Date("2025-10-01"))
  expect_equal(fit_asym$lambda_att, 2.5)
  expect_equal(fit_asym$lambda_def, 5.0)
  st <- fit_asym$teams[fit_asym$teams$team == "Strong", ]
  expect_true(st$att > 0 && st$def > 0)
  # Because lambda_def (5.0) > lambda_att (2.5) on perfectly symmetric scoring/conceding data,
  # defence is shrunk closer to 0 than attack!
  expect_true(abs(st$def) < abs(st$att))

  # Explicit symmetric lambda_team backward compatibility
  fit_sym <- fit_ridge_poisson_strength(matches, as_of_date = as.Date("2025-10-01"), lambda_team = 6.0)
  expect_equal(fit_sym$lambda_att, 6.0)
  expect_equal(fit_sym$lambda_def, 6.0)

  # Bayesian prior mean mu0_att / mu0_def shifts estimates smoothly in prior direction
  prior_att <- c(Strong = 0.0, Weak = 0.40)
  prior_def <- c(Strong = 0.0, Weak = 0.30)
  fit_pr <- fit_ridge_poisson_strength(matches, as_of_date = as.Date("2025-10-01"),
                                       mu0_att = prior_att, mu0_def = prior_def)
  wk0 <- fit_asym$teams[fit_asym$teams$team == "Weak", ]
  wk1 <- fit_pr$teams[fit_pr$teams$team == "Weak", ]
  expect_true(wk1$att > wk0$att)
  expect_true(wk1$def > wk0$def)
})

test_that("dixon_coles_probs_gh probabilities sum to 1 and preserve home/away symmetry", {
  p1 <- dixon_coles_probs_gh(c(log(1.8), log(1.1)), c(log(1.1), log(1.8)), var_h = 0.04, var_a = 0.04)
  expect_equal(p1$prob_H + p1$prob_D + p1$prob_A, c(1, 1), tolerance = 1e-12)
  expect_equal(p1$prob_H[1], p1$prob_A[2], tolerance = 1e-6)
  expect_equal(p1$prob_D[1], p1$prob_D[2], tolerance = 1e-6)
  expect_equal(p1$exp_hg[1], p1$exp_ag[2], tolerance = 1e-6)
  # Asian Handicap symmetry & monotonicity
  expect_equal(p1$prob_ah_h_m15[1], 1 - p1$prob_ah_h_p15[2], tolerance = 1e-6)
  expect_equal(p1$prob_ah_h_00[1], 1 - p1$prob_ah_h_00[2], tolerance = 1e-6)
  expect_true(all(p1$prob_ah_h_m15 <= p1$prob_ah_h_m05 + 1e-9 &
                    p1$prob_ah_h_m05 <= p1$prob_ah_h_00 + 1e-9 &
                    p1$prob_ah_h_00 <= p1$prob_ah_h_p05 + 1e-9 &
                    p1$prob_ah_h_p05 <= p1$prob_ah_h_p15 + 1e-9))
})

test_that("dixon_coles_probs_gh is mean-preserving under high epistemic variance", {
  # Newly promoted club scenario: var_h = 0.30, var_a = 0.30 previously inflated E[G] by ~+17%
  p_mp <- dixon_coles_probs_gh(log(1.5), log(1.2), var_h = 0.30, var_a = 0.30, sigma_form = 0.15)
  expect_equal(p_mp$exp_hg, 1.5, tolerance = 5e-3)
  expect_equal(p_mp$exp_ag, 1.2, tolerance = 5e-3)
  # Legacy mean_preserve = FALSE remains available and exhibits Jensen inflation
  p_raw <- dixon_coles_probs_gh(log(1.5), log(1.2), var_h = 0.30, var_a = 0.30, sigma_form = 0.15,
                                mean_preserve = FALSE)
  expect_true(p_raw$exp_hg > 1.5 * exp(0.5 * 0.30))
  expect_true(p_raw$exp_ag > 1.2 * exp(0.5 * 0.30))
  # Fast pure-DC path (default sigma_form=0, rho_form=0, var=0) matches GH with tiny variance
  p_fast <- dixon_coles_probs_gh(log(1.6), log(1.1))
  p_gh0 <- dixon_coles_probs_gh(log(1.6), log(1.1), var_h = 1e-8, var_a = 1e-8, sigma_form = 0, rho_form = 0)
  expect_equal(p_fast$prob_H, p_gh0$prob_H, tolerance = 1e-5)
  expect_equal(p_fast$prob_over25, p_gh0$prob_over25, tolerance = 1e-5)
  expect_equal(p_fast$prob_btts, p_gh0$prob_btts, tolerance = 1e-5)
  expect_equal(p_fast$exp_hg, 1.6, tolerance = 1e-12)
})

test_that("compute_player_rating_priors is strictly causal, centered, and preserves EPR/OSR/DSR signs", {
  m <- data.frame(
    match_date = as.Date(c("2025-08-10", "2025-08-10", "2025-08-17", "2025-08-17", "2025-09-01")),
    home_team = c("A", "C", "B", "D", "D"),
    away_team = c("B", "D", "A", "C", "A"),
    home_sum_epr_off = c(3.0, 1.0, 2.0, -1.0, 99.0),
    away_sum_epr_off = c(2.0, -1.0, 3.0, 1.0, -99.0),
    home_sum_epr_def = c(2.0, 0.5, 1.0, -1.5, 99.0),
    away_sum_epr_def = c(1.0, -1.5, 2.0, 0.5, -99.0),
    home_sum_osr     = c(4.0, 1.0, 2.5, -1.0, 99.0),
    away_sum_osr     = c(2.5, -1.0, 4.0, 1.0, -99.0),
    home_sum_dsr     = c(-2.0, 0.5, -0.5, 2.0, -99.0),
    away_sum_dsr     = c(-0.5, 2.0, -2.0, 0.5, 99.0),
    stringsAsFactors = FALSE
  )
  pr <- compute_player_rating_priors(m, active_teams = c("A", "B", "C", "D"),
                                     as_of_date = as.Date("2025-08-20"), scale = 0.50)
  expect_true(is.list(pr) && all(c("mu0_att", "mu0_def") %in% names(pr)))
  expect_equal(mean(pr$mu0_att), 0, tolerance = 1e-12)
  expect_equal(mean(pr$mu0_def), 0, tolerance = 1e-12)
  # Future row (2025-09-01 with D=+99 / A=-99) must be ignored strictly!
  expect_true(pr$mu0_att[["A"]] > pr$mu0_att[["D"]])
  expect_true(pr$mu0_def[["A"]] > pr$mu0_def[["D"]])
  # Graceful NULL fallback when rating columns are missing
  expect_null(compute_player_rating_priors(m[, 1:3], active_teams = c("A", "B", "C", "D")))
  # data.table input produces identical priors
  pr_dt <- compute_player_rating_priors(data.table::as.data.table(m),
                                        active_teams = c("A", "B", "C", "D"),
                                        as_of_date = as.Date("2025-08-20"), scale = 0.50)
  expect_equal(pr_dt, pr, tolerance = 1e-12)
})
