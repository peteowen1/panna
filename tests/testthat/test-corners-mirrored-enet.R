# Tests for Wave 3 Exact H/A Mirrored Dual-Head Sparse Elastic-Net Football Corners
# (h5_dual_head_sym_tot_enet_residual)

.make_synthetic_corners_data <- function(n = 360L, seed = 2026L) {
  set.seed(seed)
  seasons <- rep(c(2022L, 2023L, 2024L, 2025L), length.out = n)
  dates <- as.Date("2021-08-14") + as.integer(seq_len(n) * 3L)

  c_h_att <- stats::rnorm(n, 0, 0.14)
  c_a_def <- stats::rnorm(n, 0, 0.12)
  c_a_att <- stats::rnorm(n, 0, 0.14)
  c_h_def <- stats::rnorm(n, 0, 0.12)
  off_h_att <- stats::rnorm(n, 0, 0.12)
  off_a_def <- stats::rnorm(n, 0, 0.10)
  off_a_att <- stats::rnorm(n, 0, 0.12)
  off_h_def <- stats::rnorm(n, 0, 0.10)
  sot_h_att <- stats::rnorm(n, 0, 0.12)
  sot_a_def <- stats::rnorm(n, 0, 0.10)
  sot_a_att <- stats::rnorm(n, 0, 0.12)
  sot_h_def <- stats::rnorm(n, 0, 0.10)
  foul_h_att <- stats::rnorm(n, 0, 0.08)
  foul_a_def <- stats::rnorm(n, 0, 0.08)
  foul_a_att <- stats::rnorm(n, 0, 0.08)
  foul_h_def <- stats::rnorm(n, 0, 0.08)
  ktot_c_sum <- stats::rnorm(n, 0, 0.10)
  ktot_s_sum <- stats::rnorm(n, 0, 0.10)
  elo_diff <- stats::rnorm(n, 0, 0.70)

  home_sk_att_crosses <- stats::rnorm(n, 1.5, 0.45)
  away_sk_att_crosses <- stats::rnorm(n, 1.5, 0.45)
  home_sk_att_touches_opp_box <- stats::rnorm(n, 2.0, 0.50)
  away_sk_att_touches_opp_box <- stats::rnorm(n, 2.0, 0.50)
  home_sk_att_shots <- stats::rnorm(n, 1.2, 0.30)
  away_sk_att_shots <- stats::rnorm(n, 1.2, 0.30)
  home_sk_att_shots_on_target <- stats::rnorm(n, 0.6, 0.20)
  away_sk_att_shots_on_target <- stats::rnorm(n, 0.6, 0.20)
  home_sk_att_composite <- stats::rnorm(n, 0, 0.50)
  away_sk_att_composite <- stats::rnorm(n, 0, 0.50)
  home_sk_def_blocks <- stats::rnorm(n, 0.8, 0.25)
  away_sk_def_blocks <- stats::rnorm(n, 0.8, 0.25)
  home_sk_def_clearances <- stats::rnorm(n, 1.8, 0.40)
  away_sk_def_clearances <- stats::rnorm(n, 1.8, 0.40)
  home_sk_def_aerial_won <- stats::rnorm(n, 1.4, 0.35)
  away_sk_def_aerial_won <- stats::rnorm(n, 1.4, 0.35)
  home_sk_def_composite <- stats::rnorm(n, 0, 0.50)
  away_sk_def_composite <- stats::rnorm(n, 0, 0.50)
  home_roll_op_xg_for <- stats::rnorm(n, 1.2, 0.30)
  away_roll_op_xg_for <- stats::rnorm(n, 1.2, 0.30)
  home_roll_op_xg_ag <- stats::rnorm(n, 1.2, 0.30)
  away_roll_op_xg_ag <- stats::rnorm(n, 1.2, 0.30)
  home_sum_epr <- stats::rnorm(n, 0.1, 0.60)
  away_sum_epr <- stats::rnorm(n, 0.1, 0.60)
  epr_diff <- home_sum_epr - away_sum_epr
  panna_diff <- stats::rnorm(n, 0, 0.40)
  sum_high_line <- stats::rnorm(n, 3.5, 0.70)
  tot_op_xg_matchup <- 0.5 * (home_roll_op_xg_for + away_roll_op_xg_ag) +
    0.5 * (away_roll_op_xg_for + home_roll_op_xg_ag)
  h_s2c_eb <- pmax(0.20, pmin(0.60, stats::rnorm(n, 0.39, 0.05)))
  a_s2c_eb <- pmax(0.20, pmin(0.60, stats::rnorm(n, 0.39, 0.05)))

  bh_c <- rep(5.4, n)
  ba_c <- rep(4.4, n)
  mu_h <- bh_c * exp(0.6 * c_h_att + 0.5 * c_a_def + 0.12 * (home_sk_att_crosses - 1.5) +
                       0.08 * (away_sk_def_blocks - 0.8) + 0.10 * epr_diff)
  mu_a <- ba_c * exp(0.6 * c_a_att + 0.5 * c_h_def + 0.12 * (away_sk_att_crosses - 1.5) +
                       0.08 * (home_sk_def_blocks - 0.8) - 0.10 * epr_diff)
  hc <- stats::rnbinom(n, size = 10.5, mu = mu_h)
  ac <- stats::rnbinom(n, size = 10.5, mu = mu_a)

  data.frame(
    match_id = sprintf("cm_%04d", seq_len(n)),
    match_date = dates,
    season_end_year = seasons,
    league = rep("ENG", n),
    bh_c = bh_c,
    ba_c = ba_c,
    lg_ewma = bh_c + ba_c,
    min_n_c = rep(15.0, n),
    c_h_att = c_h_att, c_a_def = c_a_def, c_a_att = c_a_att, c_h_def = c_h_def,
    off_h_att = off_h_att, off_a_def = off_a_def, off_a_att = off_a_att, off_h_def = off_h_def,
    sot_h_att = sot_h_att, sot_a_def = sot_a_def, sot_a_att = sot_a_att, sot_h_def = sot_h_def,
    foul_h_att = foul_h_att, foul_a_def = foul_a_def, foul_a_att = foul_a_att, foul_h_def = foul_h_def,
    ktot_c_sum = ktot_c_sum, ktot_s_sum = ktot_s_sum,
    elo_diff = elo_diff, neg_elo_diff = -elo_diff, abs_elo_diff = abs(elo_diff),
    h_s2c_eb = h_s2c_eb, a_s2c_eb = a_s2c_eb,
    home_sk_att_crosses = home_sk_att_crosses, away_sk_att_crosses = away_sk_att_crosses,
    home_sk_att_touches_opp_box = home_sk_att_touches_opp_box, away_sk_att_touches_opp_box = away_sk_att_touches_opp_box,
    home_sk_att_shots = home_sk_att_shots, away_sk_att_shots = away_sk_att_shots,
    home_sk_att_shots_on_target = home_sk_att_shots_on_target, away_sk_att_shots_on_target = away_sk_att_shots_on_target,
    home_sk_att_composite = home_sk_att_composite, away_sk_att_composite = away_sk_att_composite,
    home_sk_def_blocks = home_sk_def_blocks, away_sk_def_blocks = away_sk_def_blocks,
    home_sk_def_clearances = home_sk_def_clearances, away_sk_def_clearances = away_sk_def_clearances,
    home_sk_def_aerial_won = home_sk_def_aerial_won, away_sk_def_aerial_won = away_sk_def_aerial_won,
    home_sk_def_composite = home_sk_def_composite, away_sk_def_composite = away_sk_def_composite,
    home_roll_op_xg_for = home_roll_op_xg_for, away_roll_op_xg_for = away_roll_op_xg_for,
    home_roll_op_xg_ag = home_roll_op_xg_ag, away_roll_op_xg_ag = away_roll_op_xg_ag,
    home_sum_epr = home_sum_epr, away_sum_epr = away_sum_epr,
    epr_diff = epr_diff, panna_diff = panna_diff,
    sum_high_line = sum_high_line, tot_op_xg_matchup = tot_op_xg_matchup,
    home_field = rep(1.0, n),
    HC = hc, AC = ac, tot_corners = hc + ac,
    stringsAsFactors = FALSE
  )
}

test_that("fit_corners_mirrored_enet and predict_corners_mirrored_enet preserve exact H/A mirror symmetry and valid probabilities", {
  skip_if_not_installed("glmnet")
  syn <- .make_synthetic_corners_data(n = 360L, seed = 2026L)

  mod <- fit_corners_mirrored_enet(
    syn,
    min_matches = 8L,
    alpha_grid = c(0.05, 0.15),
    lambda_grid = c(0.08, 0.02, 0.005),
    w_grid = c(0.25, 0.50),
    sym_alpha_grid = c(0.25, 0.50),
    sym_lambda_grid = c(0.20, 0.08),
    w_sym_grid = c(0.00, 0.35),
    min_season_n = 30L
  )

  expect_s3_class(mod, "panna_corners_mirrored_enet")
  expect_true(isTRUE(mod$enet_active))
  expect_identical(mod$model_version, "corners_v3_kalman_nb_dual_head_enet")
  expect_true(!is.null(mod$sym_fit) && !is.null(mod$sym_stats))
  expect_true(is.finite(mod$r_tot) && mod$r_tot >= 10.0 && mod$r_tot <= 300.0)
  expect_true(mod$best_w %in% c(0.25, 0.50))
  expect_true(mod$best_ws %in% c(0.00, 0.35))
  expect_true(mod$best_wt + mod$best_ws <= 0.90 + 1e-9)

  # Score test slice
  te <- syn[1:40, , drop = FALSE]
  p_orig <- predict_corners_mirrored_enet(mod, te)
  expect_equal(nrow(p_orig), 40L)
  expect_true(all(p_orig$enet_applied))

  # Zero NaNs and strictly positive expected corners
  num_cols <- c("exp_home_corners", "exp_away_corners", "exp_total_corners", "r_tot",
                "prob_over_85", "prob_over_95", "prob_over_105", "prob_over_115", "prob_over_125",
                "prob_3way_u10", "prob_3way_10_12", "prob_3way_o12")
  for (cl in num_cols) {
    expect_true(all(is.finite(p_orig[[cl]])), info = paste("non-finite in", cl))
  }
  expect_true(all(p_orig$exp_home_corners > 0 & p_orig$exp_away_corners > 0 & p_orig$exp_total_corners > 0))

  # Valid O/U monotonicity and 3-way simplex
  expect_true(all(p_orig$prob_over_85 > p_orig$prob_over_95))
  expect_true(all(p_orig$prob_over_95 > p_orig$prob_over_105))
  expect_true(all(p_orig$prob_over_105 > p_orig$prob_over_115))
  expect_true(all(p_orig$prob_over_115 > p_orig$prob_over_125))
  expect_true(all(p_orig$prob_over_85 < 1.0 & p_orig$prob_over_125 > 0.0))
  expect_equal(
    p_orig$prob_3way_u10 + p_orig$prob_3way_10_12 + p_orig$prob_3way_o12,
    rep(1.0, 40L),
    tolerance = 1e-12
  )

  # Exact H/A mirror symmetry via mirror_corners_rows() (tolerance < 1e-12)
  te_mir <- mirror_corners_rows(te)
  p_mir <- predict_corners_mirrored_enet(mod, te_mir)
  expect_equal(p_orig$exp_home_corners, p_mir$exp_away_corners, tolerance = 1e-12)
  expect_equal(p_orig$exp_away_corners, p_mir$exp_home_corners, tolerance = 1e-12)
  expect_equal(p_orig$exp_total_corners, p_mir$exp_total_corners, tolerance = 1e-12)
  expect_equal(p_orig$prob_over_95, p_mir$prob_over_95, tolerance = 1e-12)
  expect_equal(p_orig$prob_over_105, p_mir$prob_over_105, tolerance = 1e-12)
  expect_equal(p_orig$prob_3way_10_12, p_mir$prob_3way_10_12, tolerance = 1e-12)

  # Involution check: mirror(mirror(te)) == te
  te_back <- mirror_corners_rows(te_mir)
  expect_equal(te_back$c_h_att, te$c_h_att, tolerance = 1e-15)
  expect_equal(te_back$elo_diff, te$elo_diff, tolerance = 1e-15)
  expect_equal(te_back$home_field, te$home_field, tolerance = 1e-15)

  # Neutral-venue exact symmetry (home_field == 0)
  neut <- te[1:5, , drop = FALSE]
  neut$home_field <- 0.0
  p_n1 <- predict_corners_mirrored_enet(mod, neut)
  p_n2 <- predict_corners_mirrored_enet(mod, mirror_corners_rows(neut))
  expect_equal(p_n1$exp_home_corners, p_n2$exp_away_corners, tolerance = 1e-12)
  expect_equal(p_n1$exp_away_corners, p_n2$exp_home_corners, tolerance = 1e-12)
  expect_equal(p_n1$exp_total_corners, p_n2$exp_total_corners, tolerance = 1e-12)

  # Identical teams at a neutral venue must yield identical home & away corners
  eq_row <- neut[1L, , drop = FALSE]
  eq_row$c_a_att <- eq_row$c_h_att; eq_row$c_a_def <- eq_row$c_h_def
  eq_row$off_a_att <- eq_row$off_h_att; eq_row$off_a_def <- eq_row$off_h_def
  eq_row$sot_a_att <- eq_row$sot_h_att; eq_row$sot_a_def <- eq_row$sot_h_def
  eq_row$foul_a_att <- eq_row$foul_h_att; eq_row$foul_a_def <- eq_row$foul_h_def
  eq_row$a_s2c_eb <- eq_row$h_s2c_eb
  eq_row$elo_diff <- 0.0; eq_row$neg_elo_diff <- 0.0; eq_row$abs_elo_diff <- 0.0
  eq_row$epr_diff <- 0.0; eq_row$panna_diff <- 0.0
  eq_row$away_sum_epr <- eq_row$home_sum_epr
  for (hc in grep("^home_sk_|^home_roll_", names(eq_row), value = TRUE)) {
    ac <- sub("^home_", "away_", hc)
    if (ac %in% names(eq_row)) eq_row[[ac]] <- eq_row[[hc]]
  }
  p_eq <- predict_corners_mirrored_enet(mod, eq_row)
  expect_equal(p_eq$exp_home_corners, p_eq$exp_away_corners, tolerance = 1e-12)

  # Force active Head 2 (best_ws > 0) and verify exact H/A mirror symmetry + H+A == Total
  mod_sym <- mod
  mod_sym$best_wt <- 0.15
  mod_sym$best_ws <- 0.45
  ps_o <- predict_corners_mirrored_enet(mod_sym, te)
  ps_m <- predict_corners_mirrored_enet(mod_sym, te_mir)
  expect_equal(ps_o$exp_home_corners + ps_o$exp_away_corners, ps_o$exp_total_corners, tolerance = 1e-12)
  expect_equal(ps_o$exp_home_corners, ps_m$exp_away_corners, tolerance = 1e-12)
  expect_equal(ps_o$exp_away_corners, ps_m$exp_home_corners, tolerance = 1e-12)
  expect_equal(ps_o$exp_total_corners, ps_m$exp_total_corners, tolerance = 1e-12)
  expect_equal(ps_o$prob_over_95, ps_m$prob_over_95, tolerance = 1e-12)

  # Backward compatibility with legacy Wave 2 model objects (sym_fit = NULL)
  mod_v2 <- mod
  mod_v2$sym_fit <- NULL
  mod_v2$sym_stats <- NULL
  mod_v2$best_ws <- 0.0
  mod_v2$model_version <- "corners_v2_kalman_nb_mirrored_enet"
  pv2 <- predict_corners_mirrored_enet(mod_v2, te[1:5, , drop = FALSE])
  expect_equal(nrow(pv2), 5L)
  expect_true(all(pv2$enet_applied))
  expect_true(all(is.finite(pv2$exp_total_corners)))
})

test_that("predict_corners_mirrored_enet handles missing Opta columns, NAs, Inf, single/zero rows, and base fallback", {
  skip_if_not_installed("glmnet")
  syn <- .make_synthetic_corners_data(n = 240L, seed = 99L)
  mod <- fit_corners_mirrored_enet(
    syn,
    alpha_grid = 0.15, lambda_grid = c(0.04, 0.01), w_grid = 0.35,
    min_season_n = 20L
  )

  # Strip ALL Opta columns + inject NA and Inf into a single-row dataframe
  minimal <- syn[1L, c("match_id", "bh_c", "ba_c", "c_h_att", "c_a_def", "c_a_att", "c_h_def", "elo_diff"), drop = FALSE]
  minimal$c_h_att <- NA_real_
  minimal$elo_diff <- Inf
  p1 <- predict_corners_mirrored_enet(mod, minimal)
  expect_equal(nrow(p1), 1L)
  expect_true(all(is.finite(c(p1$exp_home_corners, p1$exp_away_corners, p1$exp_total_corners,
                              p1$prob_over_85, p1$prob_over_95, p1$prob_over_105,
                              p1$prob_3way_u10, p1$prob_3way_10_12, p1$prob_3way_o12))))
  expect_true(p1$exp_home_corners > 0 && p1$exp_away_corners > 0 && p1$exp_total_corners > 0)
  expect_equal(p1$prob_3way_u10 + p1$prob_3way_10_12 + p1$prob_3way_o12, 1.0, tolerance = 1e-12)

  # Zero-row prediction returns valid empty schema
  p0 <- predict_corners_mirrored_enet(mod, syn[0L, , drop = FALSE])
  expect_equal(nrow(p0), 0L)
  expect_true(all(c("match_id", "exp_home_corners", "exp_away_corners", "exp_total_corners",
                    "prob_over_85", "prob_over_105", "prob_3way_u10", "model_version") %in% names(p0)))

  # Graceful fallback when use_enet = FALSE (no glmnet head)
  mod_base <- fit_corners_mirrored_enet(syn, use_enet = FALSE)
  expect_false(isTRUE(mod_base$enet_active))
  expect_identical(mod_base$model_version, "corners_v2_kalman_nb")
  pb_o <- predict_corners_mirrored_enet(mod_base, syn[1:10, , drop = FALSE])
  pb_m <- predict_corners_mirrored_enet(mod_base, mirror_corners_rows(syn[1:10, , drop = FALSE]))
  expect_false(any(pb_o$enet_applied))
  expect_equal(pb_o$exp_home_corners, pb_m$exp_away_corners, tolerance = 1e-12)
  expect_equal(pb_o$exp_total_corners, pb_m$exp_total_corners, tolerance = 1e-12)
})

test_that("build_corners_causal_features is strictly causal and previews upcoming fixtures cleanly", {
  set.seed(123L)
  teams <- c("Arsenal", "Chelsea", "Liverpool", "Man City", "Everton", "Fulham")
  n_days <- 30L
  rows <- list()
  for (d in seq_len(n_days)) {
    perm <- sample(teams)
    for (g in 1:3) {
      rows[[length(rows) + 1L]] <- data.frame(
        match_date = as.Date("2025-08-15") + d * 4L,
        season_end_year = 2026L,
        league = "ENG",
        home_team = perm[2L * g - 1L],
        away_team = perm[2L * g],
        HC = stats::rpois(1L, 5.5),
        AC = stats::rpois(1L, 4.5),
        HS = stats::rpois(1L, 14),
        AS = stats::rpois(1L, 11),
        HST = stats::rpois(1L, 5),
        AST = stats::rpois(1L, 4),
        HF = stats::rpois(1L, 11),
        AF = stats::rpois(1L, 12),
        FTHG = stats::rpois(1L, 1.5),
        FTAG = stats::rpois(1L, 1.1),
        stringsAsFactors = FALSE
      )
    }
  }
  hist_df <- do.call(rbind, rows)
  fx_df <- data.frame(
    match_id = c("fx_1", "fx_2"),
    match_date = as.Date(c("2026-12-17", "2026-12-18")),
    league = c("ENG", "UECL"),
    home_team = c("Arsenal", "Ajax"),
    away_team = c("Chelsea", "Unknown Club FC"),
    stringsAsFactors = FALSE
  )

  res1 <- build_corners_causal_features(hist_df, fixtures_df = fx_df)
  # Perturb last day's corners heavily; earlier days' features MUST remain identical (strict causality)
  hist_pert <- hist_df
  last_d <- max(hist_pert$match_date)
  hist_pert$HC[hist_pert$match_date == last_d] <- 25
  res2 <- build_corners_causal_features(hist_pert)
  early <- res1$history$match_date < last_d
  expect_equal(res1$history$c_h_att[early], res2$history$c_h_att[early], tolerance = 1e-15)
  expect_equal(res1$history$ktot_c_sum[early], res2$history$ktot_c_sum[early], tolerance = 1e-15)

  # Upcoming fixture preview handles both known domestic and unseen cross-league teams with 0 NaNs
  expect_equal(nrow(res1$fixtures), 2L)
  expect_true(all(is.finite(res1$fixtures$bh_c) & res1$fixtures$bh_c > 0))
  expect_true(all(is.finite(res1$fixtures$ba_c) & res1$fixtures$ba_c > 0))
  expect_true(res1$fixtures$min_n_c[1L] > 0)
  expect_equal(res1$fixtures$min_n_c[2L], 0)

  # Opta <-> Football-Data club alias normalization parity
  expect_identical(.corners_norm_team("Newcastle United"), .corners_norm_team("Newcastle"))
  expect_identical(.corners_norm_team("Nottingham Forest"), .corners_norm_team("Nott'm Forest"))
  expect_identical(.corners_norm_team("Brighton & Hove Albion"), .corners_norm_team("Brighton"))
  expect_identical(.corners_norm_team("AFC Bournemouth"), .corners_norm_team("Bournemouth"))
  expect_identical(.corners_norm_team("Eintracht Frankfurt"), .corners_norm_team("Ein Frankfurt"))
  expect_identical(.corners_norm_team("Atlético de Madrid"), .corners_norm_team("Ath Madrid"))
  expect_identical(.corners_norm_team("Athletic Club"), .corners_norm_team("Ath Bilbao"))
  expect_identical(.corners_norm_team("Sporting CP"), .corners_norm_team("Sp Lisbon"))
  expect_identical(.corners_norm_team("Sporting Braga"), .corners_norm_team("Sp Braga"))
  expect_identical(.corners_norm_team("Fortuna Sittard"), .corners_norm_team("For Sittard"))
})
