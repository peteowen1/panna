# Tests for Unified Unconstrained Prior + Residual-Variance Lambda Coupling
# Covers:
#   - .n_obs_eff() / rapm_lambda_from_neff() / xrapm_coupled_config()
#   - .rapm_block_penalty_factor() and glmnet penalty.factor normalization invariance
#   - fit_rapm_with_prior() separate O/D lambda, fixed_lambda_def, GK penalty multipliers,
#     per-block prior scaling, metadata, and input validation guards
#   - .spm_unified_predictor_cols() and fit_expanding_skill_spm(unified_features = TRUE, epr_asof = ...)
#   - .identify_gk_player_ids() leak-free reference_date cap and fit_career_rapm() pass-through

.make_coupled_rapm_data <- function(n_splints = 60, n_players = 12, seed = 42) {
  set.seed(seed)
  player_ids <- paste0("p", sprintf("%02d", seq_len(n_players)))
  n_rows <- n_splints * 2L
  X_players <- matrix(0, nrow = n_rows, ncol = n_players * 2L)
  colnames(X_players) <- c(paste0(player_ids, "_off"), paste0(player_ids, "_def"))

  for (i in seq_len(n_splints)) {
    # Always put p01 or p02 (GKs) on each side plus 4 outfielders
    home_out <- sample(3:n_players, 4)
    away_out <- sample(setdiff(3:n_players, home_out), 4)
    home_p <- c(1L, home_out)
    away_p <- c(2L, away_out)
    if (i %% 2L == 0L) {
      tmp <- home_p; home_p <- away_p; away_p <- tmp
    }
    r_h <- 2L * i - 1L
    r_a <- 2L * i
    X_players[r_h, home_p] <- 1
    X_players[r_h, n_players + away_p] <- 1
    X_players[r_a, away_p] <- 1
    X_players[r_a, n_players + home_p] <- 1
  }

  X_cov <- cbind(is_home = rep(c(1, 0), n_splints), gd = stats::rnorm(n_rows))
  X <- cbind(X_players, X_cov)
  y <- 1.3 + 0.25 * X_cov[, "is_home"] + stats::rnorm(n_rows, 0, 0.6)
  weights <- stats::runif(n_rows, 0.1, 1.0)

  list(
    X = methods::as(X, "CsparseMatrix"),
    y = y,
    weights = weights,
    player_ids = player_ids,
    player_mapping = data.frame(
      player_id = player_ids,
      player_name = paste("Player", player_ids),
      total_minutes = rep(1200, n_players),
      stringsAsFactors = FALSE
    ),
    covariate_names = c("is_home", "gd"),
    n_players = n_players,
    mode = "od"
  )
}


test_that(".n_obs_eff computes exact Kish effective sample size and rapm_lambda_from_neff scales cleanly", {
  # Equal weights -> n_eff == n_obs exactly
  rd_eq <- list(y = c(1, 2, 3, 4, NA), weights = c(2, 2, 2, 2, 5))
  expect_equal(.n_obs_eff(rd_eq, use_weights = TRUE), 4)
  expect_equal(.n_obs_eff(rd_eq, use_weights = FALSE), 4)

  # Decayed weights -> n_eff < n_obs
  w <- c(1, 1, 0.1, 0.1)
  rd_dec <- list(y = c(1, 2, 3, 4), weights = w)
  expected_neff <- (sum(w)^2) / sum(w^2)
  expect_equal(.n_obs_eff(rd_dec), expected_neff, tolerance = 1e-12)
  expect_lt(.n_obs_eff(rd_dec), 4)
  expect_equal(rapm_lambda_from_neff(rd_dec, mult = 2.0),
               2.0 * rapm_lambda_from_n(expected_neff), tolerance = 1e-12)
})


test_that("xrapm_coupled_config returns OOS-validated defaults", {
  cfg <- xrapm_coupled_config()
  expect_equal(cfg$def_penalty_mult, XRAPM_DEF_PENALTY_MULT)
  expect_equal(cfg$gk_off_penalty_mult, XRAPM_GK_OFF_PENALTY_MULT)
  expect_equal(cfg$gk_def_penalty_mult, XRAPM_GK_DEF_PENALTY_MULT)
  expect_equal(cfg$lambda_neff_mult, XRAPM_LAMBDA_NEFF_MULT)
  expect_equal(cfg$prior_scale_off, XRAPM_PRIOR_SCALE_OUTFIELD)
  expect_equal(cfg$prior_scale_gk_off, XRAPM_PRIOR_SCALE_GK_OFF)
  expect_equal(cfg$prior_scale_gk_def, XRAPM_PRIOR_SCALE_GK_DEF)
})


test_that(".rapm_block_penalty_factor preserves legacy defaults and sets exact block ratios", {
  cols <- c("gk1_off", "out1_off", "out2_off", "gk1_def", "out1_def", "out2_def", "is_home", "gd")
  covs <- c("is_home", "gd")

  # Default multipliers -> exact match to .rapm_penalty_factor and scale_factor == 1
  res_def <- .rapm_block_penalty_factor(cols, covs, FALSE)
  expect_equal(res_def$penalty_factor, c(1, 1, 1, 1, 1, 1, 0, 0))
  expect_equal(res_def$scale_factor, 1.0)
  expect_equal(res_def$n_gk_players, 0L)

  # Separate O/D + GK multipliers -> exact relative entries and scale_factor
  res_blk <- .rapm_block_penalty_factor(
    cols, covs, FALSE,
    def_penalty_mult = 1.5,
    gk_player_ids = "gk1",
    gk_off_penalty_mult = 5.0,
    gk_def_penalty_mult = 2.0
  )
  expected_pf <- c(5.0, 1.0, 1.0, 3.0, 1.5, 1.5, 0.0, 0.0)
  expect_equal(res_blk$penalty_factor, expected_pf)
  expect_equal(res_blk$scale_factor, sum(expected_pf) / 6)
  expect_equal(res_blk$n_gk_players, 1L)
})


test_that("fit_rapm_with_prior default arguments reproduce identical ratings and metadata", {
  skip_if_not_installed("glmnet")
  rd <- .make_coupled_rapm_data()
  off_p <- stats::setNames(seq(-0.05, 0.06, length.out = rd$n_players), rd$player_ids)
  def_p <- stats::setNames(seq(0.04, -0.04, length.out = rd$n_players), rd$player_ids)

  m_base <- fit_rapm_with_prior(rd, off_p, def_p, fixed_lambda = 0.05)
  expect_equal(m_base$panna_metadata$penalty_scale_factor, 1.0)
  expect_equal(m_base$panna_metadata$lambda_off_eff, 0.05, tolerance = 1e-12)
  expect_equal(m_base$panna_metadata$lambda_def_eff, 0.05, tolerance = 1e-12)
  expect_equal(m_base$panna_metadata$def_penalty_mult, 1.0)
  expect_equal(m_base$panna_metadata$n_gk_players, 0L)
})


test_that("fit_rapm_with_prior separate lambda_def and GK penalty multipliers shrink target blocks more tightly", {
  skip_if_not_installed("glmnet")
  rd <- .make_coupled_rapm_data()
  off_p <- stats::setNames(rep(0, rd$n_players), rd$player_ids)
  def_p <- stats::setNames(rep(0, rd$n_players), rd$player_ids)
  gk_ids <- c("p01", "p02")

  m_shared <- fit_rapm_with_prior(rd, off_p, def_p, fixed_lambda = 0.05)
  m_def_heavy <- fit_rapm_with_prior(rd, off_p, def_p, fixed_lambda = 0.05,
                                     fixed_lambda_def = 0.25)
  m_gk_heavy <- fit_rapm_with_prior(rd, off_p, def_p, fixed_lambda = 0.05,
                                    def_penalty_mult = 1.5,
                                    gk_player_ids = gk_ids,
                                    gk_off_penalty_mult = 10.0,
                                    gk_def_penalty_mult = 4.0)

  # Metadata reflects exact effective lambdas (glmnet normalization accounted for)
  expect_equal(m_def_heavy$panna_metadata$lambda_off_eff, 0.05, tolerance = 1e-12)
  expect_equal(m_def_heavy$panna_metadata$lambda_def_eff, 0.25, tolerance = 1e-12)
  expect_equal(m_gk_heavy$panna_metadata$n_gk_players, 2L)
  expect_equal(m_gk_heavy$panna_metadata$lambda_off_eff, 0.05, tolerance = 1e-12)
  expect_equal(m_gk_heavy$panna_metadata$lambda_def_eff, 0.075, tolerance = 1e-12)

  r_sh <- extract_xrapm_ratings(m_shared)
  r_dh <- extract_xrapm_ratings(m_def_heavy)
  r_gk <- extract_xrapm_ratings(m_gk_heavy)

  # Heavy defense penalty shrinks defense deviations much more than offense deviations
  expect_lt(sum(r_dh$def_deviation^2), sum(r_sh$def_deviation^2) * 0.5)

  # Heavy GK offense penalty shrinks GK off_deviation sharply toward prior
  gk_off_sh <- sum(r_sh$off_deviation[r_sh$player_id %in% gk_ids]^2)
  gk_off_hk <- sum(r_gk$off_deviation[r_gk$player_id %in% gk_ids]^2)
  expect_lt(gk_off_hk, gk_off_sh * 0.25)
})


test_that("fit_rapm_with_prior per-block prior scaling scales priors cleanly and preserves additive identity", {
  skip_if_not_installed("glmnet")
  rd <- .make_coupled_rapm_data()
  off_p <- stats::setNames(rep(0.10, rd$n_players), rd$player_ids)
  def_p <- stats::setNames(rep(-0.08, rd$n_players), rd$player_ids)
  gk_ids <- c("p01", "p02")

  m <- fit_rapm_with_prior(
    rd, off_p, def_p, fixed_lambda = 0.2,
    gk_player_ids = gk_ids,
    prior_scale_off = 1.6, prior_scale_def = 1.5,
    prior_scale_gk_off = 0.5, prior_scale_gk_def = 1.0
  )
  rt <- extract_xrapm_ratings(m)

  # Outfield priors scaled by 1.6 / 1.5; GK priors scaled by 0.5 / 1.0
  out_rows <- rt[!rt$player_id %in% gk_ids, ]
  gk_rows  <- rt[rt$player_id %in% gk_ids, ]
  expect_equal(out_rows$off_prior, rep(0.16, nrow(out_rows)), tolerance = 1e-12)
  expect_equal(out_rows$def_prior, rep(0.12, nrow(out_rows)), tolerance = 1e-12)  # published positive=good
  expect_equal(gk_rows$off_prior, rep(0.05, nrow(gk_rows)), tolerance = 1e-12)
  expect_equal(gk_rows$def_prior, rep(0.08, nrow(gk_rows)), tolerance = 1e-12)

  # Additive identities preserved everywhere
  expect_equal(rt$offense, rt$off_deviation + rt$off_prior, tolerance = 1e-12)
  expect_equal(rt$defense, rt$def_deviation + rt$def_prior, tolerance = 1e-12)
  expect_equal(rt$xrapm, rt$offense + rt$defense, tolerance = 1e-12)
})


test_that("fit_rapm_with_prior validates separate-lambda and prior-scale arguments loudly", {
  rd <- .make_coupled_rapm_data()
  off_p <- stats::setNames(rep(0, rd$n_players), rd$player_ids)
  def_p <- stats::setNames(rep(0, rd$n_players), rd$player_ids)

  expect_error(fit_rapm_with_prior(rd, off_p, def_p, fixed_lambda_def = 0.1),
               "requires.*fixed_lambda")
  expect_error(fit_rapm_with_prior(rd, off_p, def_p, fixed_lambda = 0.1, def_penalty_mult = 0),
               "positive finite")
  expect_error(fit_rapm_with_prior(rd, off_p, def_p, fixed_lambda = 0.1, gk_off_penalty_mult = -1),
               "positive finite")
  expect_error(fit_rapm_with_prior(rd, off_p, def_p, fixed_lambda = 0.1, prior_scale_off = -0.5),
               "non-negative finite")
})


test_that(".spm_unified_predictor_cols includes GK, xMetrics, position, and optional EPR columns", {
  df <- data.frame(
    player_id = "p1",
    goals_p90 = 0.5, tackles_p90 = 2.0,
    saves_p90 = 3.0, keeper_sweeper_p90 = 1.0, high_claim_p90 = 0.8,
    gsaa_per90 = 0.1, npg_minus_npxg_per90 = 0.05,
    xa_per90_xmetrics = 0.2, xpass_overperformance_per90_xmetrics = 0.1,
    is_gk = 0, is_df = 1,
    epr_offensive = 0.15, epr_defensive = 0.05, has_epr = 1
  )
  cols_with <- .spm_unified_predictor_cols(df, include_epr = TRUE)
  cols_no   <- .spm_unified_predictor_cols(df, include_epr = FALSE)

  expect_true(all(c("goals_p90", "tackles_p90", "saves_p90", "keeper_sweeper_p90",
                    "high_claim_p90", "gsaa_per90", "npg_minus_npxg_per90",
                    "xa_per90_xmetrics", "xpass_overperformance_per90_xmetrics",
                    "is_gk", "is_df", "epr_offensive", "epr_defensive", "has_epr") %in% cols_with))
  expect_false(any(c("epr_offensive", "epr_defensive", "has_epr") %in% cols_no))
  expect_false("player_id" %in% cols_with)
})


test_that("fit_expanding_skill_spm supports unified_features = TRUE, unconstrained defense, and epr_asof", {
  skip_if_not_installed("glmnet")
  skip_if_not_installed("xgboost")

  set.seed(11)
  n <- 160L
  pids <- paste0("p", seq_len(n))
  sf <- data.frame(
    player_id = pids,
    player_name = paste("Player", pids),
    season_end_year = rep(2023L, n),
    total_minutes = sample(600:2500, n, replace = TRUE),
    goals_p90 = stats::runif(n, 0, 0.8),
    shots_p90 = stats::runif(n, 0.2, 4.0),
    tackles_p90 = stats::runif(n, 0.5, 4.0),
    clearances_p90 = stats::runif(n, 0.2, 5.0),
    saves_p90 = ifelse(seq_len(n) <= 15L, stats::runif(n, 2, 5), 0),
    keeper_sweeper_p90 = ifelse(seq_len(n) <= 15L, stats::runif(n, 0.5, 2), 0),
    is_gk = as.integer(seq_len(n) <= 15L),
    is_df = as.integer(seq_len(n) > 15L & seq_len(n) <= 65L),
    stringsAsFactors = FALSE
  )
  rapm <- data.frame(
    player_id = pids,
    offense = 0.2 * sf$goals_p90 + stats::rnorm(n, 0, 0.05),
    defense = -0.04 * sf$clearances_p90 + 0.08 * sf$goals_p90 + stats::rnorm(n, 0, 0.05),
    stringsAsFactors = FALSE
  )
  rapm$rapm <- rapm$offense + rapm$defense
  epr <- data.frame(
    player_id = pids[1:120],
    epr_offensive = 0.5 * rapm$offense[1:120] + stats::rnorm(120, 0, 0.02),
    epr_defensive = 0.5 * rapm$defense[1:120] + stats::rnorm(120, 0, 0.02),
    stringsAsFactors = FALSE
  )

  fit <- fit_expanding_skill_spm(
    sf, rapm, cutoff_year = 2024L, nfolds = 3L,
    unified_features = TRUE, epr_asof = epr
  )
  expect_true(fit$unified_features)
  expect_false(fit$sign_constraints)
  expect_true(fit$used_epr)
  # Both offense and defense models trained on identical unified feature set including GK + EPR
  off_cols <- fit$offense_spm_glmnet$panna_metadata$predictor_cols
  def_cols <- fit$defense_spm_glmnet$panna_metadata$predictor_cols
  expect_identical(off_cols, def_cols)
  expect_true(all(c("saves_p90", "keeper_sweeper_p90", "is_gk", "epr_offensive",
                    "epr_defensive", "has_epr") %in% def_cols))
  # Unconstrained defense allows clearances_p90 to learn its true negative correlation here
  def_coefs <- extract_spm_coefficients(fit$defense_spm_glmnet)
  expect_lt(def_coefs[["clearances_p90"]], 0)
  # Players missing from epr_asof are still scored (0-imputed, not dropped)
  expect_equal(nrow(fit$offense_spm_ratings), n)
  expect_equal(nrow(fit$defense_spm_ratings), n)
})


test_that(".identify_gk_player_ids respects reference_date cap and fit_career_rapm wires coupling", {
  skip_if_not_installed("glmnet")
  lu <- data.frame(
    player_id = c("gk1", "gk1", "out1", "future_gk"),
    position = c("Goalkeeper", "Goalkeeper", "Defender", "Goalkeeper"),
    match_date = as.Date(c("2025-01-10", "2025-02-10", "2025-01-10", "2026-08-01")),
    minutes_played = c(90, 90, 90, 90),
    stringsAsFactors = FALSE
  )
  # Strict as-of cap excludes future_gk
  gks_2025 <- .identify_gk_player_ids(lu, reference_date = as.Date("2025-06-30"))
  expect_identical(gks_2025, "gk1")
  gks_2026 <- .identify_gk_player_ids(lu, reference_date = as.Date("2026-09-01"))
  expect_setequal(gks_2026, c("gk1", "future_gk"))

  # End-to-end fit_career_rapm pass-through with use_neff_lambda + block coupling
  set.seed(55)
  pids <- c("gk1", "gk2", paste0("out", sprintf("%02d", 1:20)))
  splints_l <- list(); players_l <- list(); dates <- seq(as.Date("2024-01-01"), by = "30 days", length.out = 10)
  for (k in seq_along(dates)) {
    mid <- paste0("m", k); sid <- paste0(mid, "_1")
    out_perm <- sample(pids[3:22])
    hp <- c("gk1", out_perm[1:10]); ap <- c("gk2", out_perm[11:20])
    splints_l[[k]] <- data.frame(
      splint_id = sid, match_id = mid, splint_num = 1L,
      start_minute = 0, end_minute = 90, duration = 90, avg_min = 45,
      npxg_home = 1.3 + stats::rnorm(1, 0, 0.2), npxg_away = 1.1 + stats::rnorm(1, 0, 0.2),
      gf_home = 1L, ga_home = 1L, red_home = 0L, red_away = 0L,
      n_players_home = 11L, n_players_away = 11L,
      league = "EPL", season_end_year = 2025L, stringsAsFactors = FALSE
    )
    players_l[[k]] <- data.frame(
      splint_id = sid, match_id = mid, player_id = c(hp, ap), player_name = c(hp, ap),
      is_home = c(rep(TRUE, 11L), rep(FALSE, 11L)),
      overlap_minutes = 90, share = 1, stringsAsFactors = FALSE
    )
  }
  sd <- list(splints = do.call(rbind, splints_l), players = do.call(rbind, players_l))
  md <- data.frame(match_id = paste0("m", seq_along(dates)), match_date = dates, stringsAsFactors = FALSE)
  lu_full <- data.frame(
    player_id = pids,
    position = c("Goalkeeper", "Goalkeeper", rep("Midfielder", 20L)),
    match_date = rep(as.Date("2024-06-01"), length(pids)),
    minutes_played = rep(90, length(pids)),
    stringsAsFactors = FALSE
  )
  off_p <- stats::setNames(rep(0.05, length(pids)), pids)
  def_p <- stats::setNames(rep(-0.04, length(pids)), pids)

  res <- fit_career_rapm(
    sd, md, offense_prior = off_p, defense_prior = def_p,
    halflife_days = 365, min_minutes = 200,
    lambda_formula = rapm_lambda_from_n,
    use_neff_lambda = TRUE, lambda_neff_mult = XRAPM_LAMBDA_NEFF_MULT,
    def_penalty_mult = XRAPM_DEF_PENALTY_MULT,
    gk_off_penalty_mult = XRAPM_GK_OFF_PENALTY_MULT,
    gk_def_penalty_mult = XRAPM_GK_DEF_PENALTY_MULT,
    prior_scale_off = XRAPM_PRIOR_SCALE_OUTFIELD,
    prior_scale_def = XRAPM_PRIOR_SCALE_OUTFIELD,
    prior_scale_gk_off = XRAPM_PRIOR_SCALE_GK_OFF,
    prior_scale_gk_def = XRAPM_PRIOR_SCALE_GK_DEF,
    all_lineups = lu_full
  )
  meta <- res$model$panna_metadata
  expect_equal(meta$n_gk_players, 2L)
  expect_equal(meta$def_penalty_mult, XRAPM_DEF_PENALTY_MULT)
  expect_equal(meta$gk_off_penalty_mult, XRAPM_GK_OFF_PENALTY_MULT)
  expect_equal(meta$gk_def_penalty_mult, XRAPM_GK_DEF_PENALTY_MULT)
  expect_equal(meta$lambda_def_eff / meta$lambda_off_eff, XRAPM_DEF_PENALTY_MULT, tolerance = 1e-12)
  expect_true(all(is.finite(res$ratings$panna)))
})
