test_that("shots/cards/sot autoresearch candidates satisfy validity, slice-invariance, and O/U monotonicity", {
  skip_if_not_installed("glmnet")
  skip_if_not_installed("data.table")

  cand_path <- testthat::test_path("..", "..", "scripts", "autoresearch", "candidate_shots_cards.R")
  skip_if_not(file.exists(cand_path), "candidate_shots_cards.R not available in installed test context")

  env <- new.env(parent = globalenv())
  source(cand_path, local = env)
  expect_true(is.function(env$fit_candidate))
  expect_true(is.function(env$predict_candidate))

  set.seed(20261216L)
  n <- 320L
  szns <- rep(c(2022L, 2023L, 2024L, 2025L), each = n / 4L)
  dates <- as.Date("2021-08-15") + seq_len(n) * 4L

  make_syn <- function(nn, sz, dt_v, prefix = "m") {
    data.table::data.table(
      match_id = sprintf("%s_%04d", prefix, seq_len(nn)),
      match_date = dt_v,
      season_end_year = sz,
      min_n_card = 12, min_n_s = 12, min_n_sot = 12,
      bh_card = rep(2.0, nn), ba_card = rep(2.2, nn),
      lg_cards_ewma = rep(4.2, nn), lg_szn_cards_ewma = rep(4.25, nn),
      lg_szn_cards_delta = rnorm(nn, 0.01, 0.03),
      bh_s = rep(13.5, nn), ba_s = rep(11.0, nn), lg_s_ewma = rep(24.5, nn),
      bh_sot = rep(4.7, nn), ba_sot = rep(3.9, nn), lg_sot_ewma = rep(8.6, nn),
      card_h_att = rnorm(nn, 0, 0.08), card_a_def = rnorm(nn, 0, 0.08),
      card_a_att = rnorm(nn, 0, 0.08), card_h_def = rnorm(nn, 0, 0.08),
      foul_h_att = rnorm(nn, 0, 0.08), foul_a_def = rnorm(nn, 0, 0.08),
      foul_a_att = rnorm(nn, 0, 0.08), foul_h_def = rnorm(nn, 0, 0.08),
      s_h_att = rnorm(nn, 0, 0.08), s_a_def = rnorm(nn, 0, 0.08),
      s_a_att = rnorm(nn, 0, 0.08), s_h_def = rnorm(nn, 0, 0.08),
      sot_h_att = rnorm(nn, 0, 0.08), sot_a_def = rnorm(nn, 0, 0.08),
      sot_a_att = rnorm(nn, 0, 0.08), sot_h_def = rnorm(nn, 0, 0.08),
      off_h_att = rnorm(nn, 0, 0.08), off_a_def = rnorm(nn, 0, 0.08),
      off_a_att = rnorm(nn, 0, 0.08), off_h_def = rnorm(nn, 0, 0.08),
      c_h_att = rnorm(nn, 0, 0.08), c_a_def = rnorm(nn, 0, 0.08),
      c_a_att = rnorm(nn, 0, 0.08), c_h_def = rnorm(nn, 0, 0.08),
      g_h_att = rnorm(nn, 0, 0.08), g_a_def = rnorm(nn, 0, 0.08),
      g_a_att = rnorm(nn, 0, 0.08), g_h_def = rnorm(nn, 0, 0.08),
      ktot_cards = rnorm(nn, 0, 0.08), ktot_fouls = rnorm(nn, 0, 0.08),
      ktot_s_sum = rnorm(nn, 0, 0.08), ktot_sot_sum = rnorm(nn, 0, 0.08), ktot_c_sum = rnorm(nn, 0, 0.08),
      elo_diff = rnorm(nn, 0, 0.6), neg_elo_diff = 0.0, abs_elo_diff = 0.0, elo_sum = rnorm(nn, 0, 0.3),
      h_y10 = pmax(0.5, rnorm(nn, 2.0, 0.3)), a_y10 = pmax(0.5, rnorm(nn, 2.1, 0.3)),
      h_y40 = pmax(0.5, rnorm(nn, 2.0, 0.25)), a_y40 = pmax(0.5, rnorm(nn, 2.1, 0.25)),
      h_yag10 = pmax(0.5, rnorm(nn, 2.0, 0.3)), a_yag10 = pmax(0.5, rnorm(nn, 2.0, 0.3)),
      h_yag40 = pmax(0.5, rnorm(nn, 2.0, 0.25)), a_yag40 = pmax(0.5, rnorm(nn, 2.0, 0.25)),
      y10_sum = 4.1, y40_sum = 4.1,
      h_cpf_eb = rnorm(nn, 0.18, 0.02), a_cpf_eb = rnorm(nn, 0.18, 0.02),
      h_red_eb = rnorm(nn, 0.10, 0.02), a_red_eb = rnorm(nn, 0.10, 0.02),
      h_card_disp = rep(5.0, nn), a_card_disp = rep(5.0, nn),
      h_s_disp = rep(38.0, nn), a_s_disp = rep(38.0, nn),
      h_sot_disp = rep(9.5, nn), a_sot_disp = rep(9.5, nn),
      h_sot_rat = rep(0.34, nn), a_sot_rat = rep(0.34, nn),
      h_sot_ag_rat = rep(0.34, nn), a_sot_ag_rat = rep(0.34, nn),
      ref_eb_slow = rnorm(nn, 0, 0.35), ref_eb_fast = rnorm(nn, 0, 0.35),
      ref_szn_eb = rnorm(nn, 0, 0.3), ref_y_eb = rnorm(nn, 0, 0.3),
      ref_r_eb = rnorm(nn, 0, 0.03), ref_f_eb = rnorm(nn, 0, 0.8),
      ref_cpf_eb = rnorm(nn, 0, 0.015), ref_disp_eb = rep(5.0, nn),
      h2h_cards_eb = rnorm(nn, 0, 0.4), h2h_fouls_eb = rnorm(nn, 0, 1.0),
      szn_prog = runif(nn, 0.1, 0.95),
      table_ppg_gap = runif(nn, 0, 1.2), table_rank_gap = runif(nn, 0, 0.8),
      table_rank_min = runif(nn, 0, 0.5), table_rank_max = runif(nn, 0.5, 1.0),
      h_rank_pct = runif(nn, 0, 1), a_rank_pct = runif(nn, 0, 1),
      home_stakes = runif(nn, 0, 0.5), away_stakes = runif(nn, 0, 0.5),
      home_dead = rbinom(nn, 1, 0.1), away_dead = rbinom(nn, 1, 0.1),
      home_sk_def_tackles_won = rnorm(nn, 0.85, 0.1), away_sk_def_tackles_won = rnorm(nn, 0.85, 0.1),
      home_sk_def_interceptions = rnorm(nn, 0.85, 0.1), away_sk_def_interceptions = rnorm(nn, 0.85, 0.1),
      home_sk_def_aerial_won = rnorm(nn, 1.3, 0.2), away_sk_def_aerial_won = rnorm(nn, 1.3, 0.2),
      home_sk_def_ball_recovery = rnorm(nn, 4.8, 0.5), away_sk_def_ball_recovery = rnorm(nn, 4.8, 0.5),
      home_sk_def_blocks = rnorm(nn, 0.4, 0.1), away_sk_def_blocks = rnorm(nn, 0.4, 0.1),
      home_sk_def_clearances = rnorm(nn, 1.5, 0.3), away_sk_def_clearances = rnorm(nn, 1.5, 0.3),
      home_sk_def_composite = rnorm(nn, 1.6, 0.2), away_sk_def_composite = rnorm(nn, 1.6, 0.2),
      home_sk_att_shots = rnorm(nn, 1.2, 0.2), away_sk_att_shots = rnorm(nn, 1.2, 0.2),
      home_sk_att_shots_on_target = rnorm(nn, 0.4, 0.1), away_sk_att_shots_on_target = rnorm(nn, 0.4, 0.1),
      home_sk_att_touches_opp_box = rnorm(nn, 1.8, 0.4), away_sk_att_touches_opp_box = rnorm(nn, 1.8, 0.4),
      home_sk_att_crosses = rnorm(nn, 1.2, 0.3), away_sk_att_crosses = rnorm(nn, 1.2, 0.3),
      home_sk_att_key_passes = rnorm(nn, 0.9, 0.2), away_sk_att_key_passes = rnorm(nn, 0.9, 0.2),
      home_sk_att_big_chance_created = rnorm(nn, 0.18, 0.05), away_sk_att_big_chance_created = rnorm(nn, 0.18, 0.05),
      home_sk_att_composite = rnorm(nn, 0.8, 0.15), away_sk_att_composite = rnorm(nn, 0.8, 0.15),
      home_gk_epr_def = rnorm(nn, 0, 0.1), away_gk_epr_def = rnorm(nn, 0, 0.1),
      home_roll_op_xg_for = rnorm(nn, 1.1, 0.2), away_roll_op_xg_for = rnorm(nn, 1.0, 0.2),
      home_roll_op_xg_ag = rnorm(nn, 1.0, 0.2), away_roll_op_xg_ag = rnorm(nn, 1.1, 0.2),
      home_xg_for_last_10 = rnorm(nn, 1.4, 0.3), away_xg_for_last_10 = rnorm(nn, 1.2, 0.3),
      home_xg_against_last_10 = rnorm(nn, 1.2, 0.3), away_xg_against_last_10 = rnorm(nn, 1.4, 0.3),
      epr_diff = rnorm(nn, 0, 0.25), panna_diff = rnorm(nn, 0, 0.25),
      home_sum_epr = rnorm(nn, 0.2, 0.3), away_sum_epr = rnorm(nn, 0.1, 0.3),
      sum_high_line = rnorm(nn, 3.5, 0.6), tot_op_xg_matchup = rnorm(nn, 2.2, 0.3),
      home_rest_days = rep(7, nn), away_rest_days = rep(7, nn),
      home_next_cup4 = rep(0, nn), away_next_cup4 = rep(0, nn),
      home_promoted = rep(0, nn), away_promoted = rep(0, nn)
    )
  }

  tr <- make_syn(n, szns, dates, "tr")
  tr[, `:=`(neg_elo_diff = -elo_diff, abs_elo_diff = abs(elo_diff),
            y10_sum = h_y10 + a_y10, y40_sum = h_y40 + a_y40)]
  tr[, `:=`(
    hc_cards = rnbinom(n, size = 16, mu = 2.0 * exp(0.15 * ref_eb_slow + 0.3 * card_h_att)),
    ac_cards = rnbinom(n, size = 16, mu = 2.2 * exp(0.15 * ref_eb_slow + 0.3 * card_a_att)),
    HS       = rnbinom(n, size = 20, mu = 13.5 * exp(0.3 * s_h_att + 0.1 * elo_diff)),
    AS       = rnbinom(n, size = 20, mu = 11.0 * exp(0.3 * s_a_att - 0.1 * elo_diff)),
    HST      = rnbinom(n, size = 10, mu = 4.7 * exp(0.3 * sot_h_att + 0.1 * elo_diff)),
    AST      = rnbinom(n, size = 10, mu = 3.9 * exp(0.3 * sot_a_att - 0.1 * elo_diff))
  )]
  tr[, `:=`(tot_cards = hc_cards + ac_cards, tot_shots = HS + AS, tot_sot = HST + AST)]

  te <- make_syn(40L, rep(2026L, 40L), as.Date("2025-09-01") + seq_len(40L) * 4L, "te")
  te[, `:=`(neg_elo_diff = -elo_diff, abs_elo_diff = abs(elo_diff),
            y10_sum = h_y10 + a_y10, y40_sum = h_y40 + a_y40)]

  for (tgt in c("cards", "shots", "sot")) {
    mod <- env$fit_candidate(data.table::copy(tr), target = tgt)
    pr  <- env$predict_candidate(mod, data.table::copy(te), target = tgt)
    pr_rev <- env$predict_candidate(mod, data.table::copy(te[rev(seq_len(nrow(te)))]), target = tgt)
    pr_rev <- pr_rev[match(pr$match_id, match_id)]

    expect_equal(nrow(pr), nrow(te))
    expect_true(all(is.finite(pr$mu_tot) & pr$mu_tot > 0))
    expect_true(all(is.finite(pr$r_tot)  & pr$r_tot > 1))
    expect_true(all(is.finite(pr$mu_h)   & pr$mu_h > 0))
    expect_true(all(is.finite(pr$mu_a)   & pr$mu_a > 0))
    expect_lt(max(abs(pr$mu_tot - (pr$mu_h + pr$mu_a))), 1e-8)
    # Zero test-set leakage / transductive peeking
    expect_lt(max(abs(pr$mu_tot - pr_rev$mu_tot)), 1e-10)
    expect_lt(max(abs(pr$r_tot  - pr_rev$r_tot)),  1e-10)
    # Exact NB O/U survival monotonicity across representative lines
    lines <- if (tgt == "cards") c(3.5, 4.5, 5.5) else if (tgt == "shots") c(22.5, 24.5, 26.5) else c(7.5, 8.5, 9.5)
    p1 <- 1.0 - stats::pnbinom(floor(lines[1]), size = pr$r_tot, mu = pr$mu_tot)
    p2 <- 1.0 - stats::pnbinom(floor(lines[2]), size = pr$r_tot, mu = pr$mu_tot)
    p3 <- 1.0 - stats::pnbinom(floor(lines[3]), size = pr$r_tot, mu = pr$mu_tot)
    expect_true(all(p1 >= p2 - 1e-12 & p2 >= p3 - 1e-12))
  }
})
