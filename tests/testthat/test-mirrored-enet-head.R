# Tests for exact H/A mirrored sparse Elastic-Net head (exp13_mirrored_enet_maxsharpe)

.make_synthetic_enet_data <- function(n = 320L, seed = 42L) {
  set.seed(seed)
  seasons <- rep(c(2022L, 2023L, 2024L, 2025L), length.out = n)
  dates <- as.Date("2021-08-15") + as.integer(seq_len(n) * 4L)
  home_elo <- stats::rnorm(n, 1500, 120)
  away_elo <- stats::rnorm(n, 1500, 120)
  home_sum_epr <- stats::rnorm(n, 0.2, 0.8)
  away_sum_epr <- stats::rnorm(n, 0.2, 0.8)
  home_form <- stats::rnorm(n, 1.4, 0.5)
  away_form <- stats::rnorm(n, 1.4, 0.5)
  elo_diff <- home_elo - away_elo
  epr_diff <- home_sum_epr - away_sum_epr
  diff_form <- home_form - away_form
  sym_tempo <- stats::rnorm(n, 2.5, 0.4)
  home_field <- rep(1.0, n)

  # True latent log-odds combining Elo, EPR, form, and home field
  zH <- 0.35 * home_field + 0.004 * elo_diff + 0.55 * epr_diff + 0.30 * diff_form
  zD <- -0.15 - 0.05 * sym_tempo
  zA <- -0.35 * home_field - 0.004 * elo_diff - 0.55 * epr_diff - 0.30 * diff_form
  m <- pmax(zH, zD, zA)
  eH <- exp(zH - m); eD <- exp(zD - m); eA <- exp(zA - m)
  s <- eH + eD + eA
  pH_true <- eH / s; pD_true <- eD / s; pA_true <- eA / s

  u <- stats::runif(n)
  res <- ifelse(u < pH_true, "H", ifelse(u < pH_true + pD_true, "D", "A"))

  # Slightly under-informed base model (uses only elo_diff, missing epr_diff & form)
  bH <- 0.30 * home_field + 0.003 * elo_diff
  bD <- rep(-0.15, n)
  bA <- -0.30 * home_field - 0.003 * elo_diff
  bm <- pmax(bH, bD, bA)
  beH <- exp(bH - bm); beD <- exp(bD - bm); beA <- exp(bA - bm)
  bs <- beH + beD + beA

  df <- data.frame(
    match_id = sprintf("m_%04d", seq_len(n)),
    match_date = dates,
    season_end_year = seasons,
    league = rep("ENG", n),
    league_ENG = rep(1.0, n),
    match_month = as.integer(format(dates, "%m")),
    home_elo = home_elo,
    away_elo = away_elo,
    home_sum_epr = home_sum_epr,
    away_sum_epr = away_sum_epr,
    home_form = home_form,
    away_form = away_form,
    elo_diff = elo_diff,
    epr_diff = epr_diff,
    diff_form = diff_form,
    sym_tempo = sym_tempo,
    home_field = home_field,
    is_neutral_venue = rep(0.0, n),
    result = res,
    stringsAsFactors = FALSE
  )
  list(df = df, base_pH = beH / bs, base_pD = beD / bs, base_pA = beA / bs)
}

test_that("fit_mirrored_enet_head and predict_mirrored_enet_head preserve exact H/A mirror symmetry and valid simplex", {
  skip_if_not_installed("glmnet")
  syn <- .make_synthetic_enet_data(n = 320L, seed = 42L)

  head_obj <- fit_mirrored_enet_head(
    syn$df,
    base_pH = syn$base_pH,
    base_pD = syn$base_pD,
    base_pA = syn$base_pA,
    alpha_grid = c(0.05, 0.15),
    lambda_grid = c(0.08, 0.02, 0.005),
    w_grid = c(0.08, 0.15),
    min_season_n = 20L,
    min_finite_obs = 20L
  )

  expect_s3_class(head_obj, "panna_mirrored_enet_head")
  # Structural/league/target columns must be excluded
  expect_false(any(grepl("^league_", head_obj$spec$cols_ord)))
  expect_false(any(c("match_month", "season_end_year", "home_field", "is_neutral_venue") %in% head_obj$spec$cols_ord))
  # Paired stats must be exactly symmetric between home and away
  nh <- length(head_obj$spec$home_cols)
  expect_gt(nh, 0L)
  expect_equal(head_obj$stats$med[seq_len(nh)], head_obj$stats$med[(nh + 1L):(2L * nh)], tolerance = 1e-12)
  expect_equal(head_obj$stats$sd_[seq_len(nh)], head_obj$stats$sd_[(nh + 1L):(2L * nh)], tolerance = 1e-12)

  # Valid 3-way simplex on full dataset
  test_df <- syn$df[1:40, ]
  p_orig <- predict_mirrored_enet_head(
    head_obj, test_df,
    syn$base_pH[1:40], syn$base_pD[1:40], syn$base_pA[1:40]
  )
  expect_equal(nrow(p_orig), 40L)
  expect_true(all(is.finite(p_orig$prob_H) & p_orig$prob_H > 0 & p_orig$prob_H < 1))
  expect_true(all(is.finite(p_orig$prob_D) & p_orig$prob_D > 0 & p_orig$prob_D < 1))
  expect_true(all(is.finite(p_orig$prob_A) & p_orig$prob_A > 0 & p_orig$prob_A < 1))
  expect_equal(p_orig$prob_H + p_orig$prob_D + p_orig$prob_A, rep(1.0, 40L), tolerance = 1e-12)

  # Exact H/A mirror symmetry via mirror_match_rows()
  test_mir <- mirror_match_rows(test_df)
  p_mir <- predict_mirrored_enet_head(
    head_obj, test_mir,
    syn$base_pA[1:40], syn$base_pD[1:40], syn$base_pH[1:40]
  )
  expect_equal(p_orig$prob_H, p_mir$prob_A, tolerance = 1e-12)
  expect_equal(p_orig$prob_D, p_mir$prob_D, tolerance = 1e-12)
  expect_equal(p_orig$prob_A, p_mir$prob_H, tolerance = 1e-12)

  # Exact neutral-venue symmetry (home_field == 0: identical teams -> prob_H == prob_A)
  neutral_eq <- test_df[1L, , drop = FALSE]
  neutral_eq$home_elo <- 1600; neutral_eq$away_elo <- 1600; neutral_eq$elo_diff <- 0
  neutral_eq$home_sum_epr <- 0.5; neutral_eq$away_sum_epr <- 0.5; neutral_eq$epr_diff <- 0
  neutral_eq$home_form <- 1.5; neutral_eq$away_form <- 1.5; neutral_eq$diff_form <- 0
  neutral_eq$home_field <- 0; neutral_eq$is_neutral_venue <- 1
  p_neut <- predict_mirrored_enet_head(head_obj, neutral_eq, 0.36, 0.28, 0.36)
  expect_equal(p_neut$prob_H, p_neut$prob_A, tolerance = 1e-12)
  expect_equal(p_neut$prob_H + p_neut$prob_D + p_neut$prob_A, 1.0, tolerance = 1e-12)

  # Neutral-venue swap symmetry for unequal teams
  neutral_uneq <- test_df[1:5, , drop = FALSE]
  neutral_uneq$home_field <- 0; neutral_uneq$is_neutral_venue <- 1
  p_nu1 <- predict_mirrored_enet_head(head_obj, neutral_uneq, rep(0.42, 5), rep(0.28, 5), rep(0.30, 5))
  p_nu2 <- predict_mirrored_enet_head(head_obj, mirror_match_rows(neutral_uneq), rep(0.30, 5), rep(0.28, 5), rep(0.42, 5))
  expect_equal(p_nu1$prob_H, p_nu2$prob_A, tolerance = 1e-12)
  expect_equal(p_nu1$prob_D, p_nu2$prob_D, tolerance = 1e-12)
  expect_equal(p_nu1$prob_A, p_nu2$prob_H, tolerance = 1e-12)
})

test_that("predict_mirrored_enet_head handles single rows, missing columns, NAs, and Inf safely", {
  skip_if_not_installed("glmnet")
  syn <- .make_synthetic_enet_data(n = 240L, seed = 7L)
  head_obj <- fit_mirrored_enet_head(
    syn$df,
    base_pH = syn$base_pH, base_pD = syn$base_pD, base_pA = syn$base_pA,
    alpha_grid = 0.15, lambda_grid = c(0.04, 0.01), w_grid = 0.10,
    min_season_n = 20L, min_finite_obs = 20L
  )

  # Single-row prediction with missing column, NA, and Inf
  one <- syn$df[1L, , drop = FALSE]
  one$home_form <- NA_real_
  one$away_elo <- Inf
  one$sym_tempo <- NULL
  p1 <- predict_mirrored_enet_head(head_obj, one, 0.45, 0.27, 0.28)
  expect_equal(nrow(p1), 1L)
  expect_true(all(is.finite(unlist(p1))))
  expect_equal(p1$prob_H + p1$prob_D + p1$prob_A, 1.0, tolerance = 1e-12)

  # Zero-row prediction returns empty 3-column data.frame
  p0 <- predict_mirrored_enet_head(head_obj, syn$df[0L, , drop = FALSE], numeric(0), numeric(0), numeric(0))
  expect_equal(nrow(p0), 0L)
  expect_identical(names(p0), c("prob_H", "prob_D", "prob_A"))
})
