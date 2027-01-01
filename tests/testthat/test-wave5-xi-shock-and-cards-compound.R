test_that("compute_causal_xi_shock_features is strictly causal (< match_date) with zero mins_played leakage", {
  # Build 5 chronological matches between Team H and Team A, 11 starters each
  dates <- as.Date("2025-01-01") + seq(0L, 28L, by = 7L)
  make_xi <- function(mid, mdate, tid, tpos, pids, positions = c("Goalkeeper", rep("Midfielder", 10L)),
                      add_bench = TRUE) {
    df <- data.frame(
      match_id = rep(mid, length(pids)),
      match_date = rep(mdate, length(pids)),
      team_id = rep(tid, length(pids)),
      team_position = rep(tpos, length(pids)),
      player_id = pids,
      position = positions,
      is_starter = rep(TRUE, length(pids)),
      stringsAsFactors = FALSE
    )
    if (add_bench) {
      # Add a superstar bench player who must be ignored (is_starter == FALSE)
      df <- rbind(df, data.frame(
        match_id = mid, match_date = mdate, team_id = tid, team_position = tpos,
        player_id = paste0(tid, "_bench_star"), position = "Forward",
        is_starter = FALSE, stringsAsFactors = FALSE
      ))
    }
    df
  }

  h_base <- c("h_gk1", paste0("h_p", 1:10))
  a_base <- c("a_gk1", paste0("a_p", 1:10))

  # Match 5: Home starts backup GK h_gk2 + swaps 2 outfielders (turnover = 3/11)
  h_m5 <- c("h_gk2", "h_sub1", "h_sub2", paste0("h_p", 3:10))

  lu_list <- list()
  for (i in 1:5) {
    hp <- if (i == 5L) h_m5 else h_base
    lu_list[[length(lu_list) + 1L]] <- make_xi(paste0("m", i), dates[i], "H", "home", hp)
    lu_list[[length(lu_list) + 1L]] <- make_xi(paste0("m", i), dates[i], "A", "away", a_base)
  }
  lu <- do.call(rbind, lu_list)

  # Weekly EPR & PSR snapshots:
  # - 2024-12-25: valid prior snapshot for all 5 matches
  # - 2025-01-29 (EXACT match_date of m5!): poisoned +999 value MUST NOT leak into m5!
  # - 2025-02-05 (future): poisoned +999 value MUST NOT leak!
  all_pids <- unique(lu$player_id)
  psr_base <- ifelse(all_pids == "h_p1", 0.50,
              ifelse(all_pids == "h_sub1", -0.30,
              ifelse(all_pids == "H_bench_star", 50.0, 0.10)))
  epr_def_base <- ifelse(all_pids == "h_p2", 0.05,
                  ifelse(all_pids == "h_sub2", -0.05, 0.01))

  epr_wk <- rbind(
    data.frame(player_id = all_pids, snapshot_date = as.Date("2024-12-25"),
               epr = 0.05, epr_offensive = 0.04, epr_defensive = epr_def_base),
    data.frame(player_id = all_pids, snapshot_date = dates[5],
               epr = 999.0, epr_offensive = 999.0, epr_defensive = 999.0),
    data.frame(player_id = all_pids, snapshot_date = dates[5] + 7L,
               epr = 999.0, epr_offensive = 999.0, epr_defensive = 999.0)
  )
  psr_wk <- rbind(
    data.frame(player_id = all_pids, snapshot_date = as.Date("2024-12-25"),
               psr = psr_base, osr = psr_base * 0.6, dsr = psr_base * 0.4),
    data.frame(player_id = all_pids, snapshot_date = dates[5],
               psr = 999.0, osr = 999.0, dsr = 999.0)
  )

  # GK PSxG-GA xmetrics: h_gk1 has +2.0 gsaa in matches 1..4; h_gk2 has -1.5 in a prior match,
  # and a poisoned +500 gsaa on dates[5] itself which MUST NOT leak into m5!
  xm <- data.frame(
    player_id = c(rep("h_gk1", 4L), "h_gk2", "h_gk2", rep("a_gk1", 4L)),
    match_id = c(paste0("m", 1:4), "m_prior_gk2", "m5", paste0("m", 1:4)),
    match_date = c(dates[1:4], as.Date("2024-12-20"), dates[5], dates[1:4]),
    gsaa = c(2.0, 2.0, 2.0, 2.0, -1.5, 500.0, 0.0, 0.0, 0.0, 0.0),
    xgot_faced = rep(3.0, 10L),
    stringsAsFactors = FALSE
  )

  res <- compute_causal_xi_shock_features(lu, epr_weekly = epr_wk, psr_weekly = psr_wk, xmetrics_bymatch = xm)
  expect_equal(nrow(res), 5L)
  expect_true(all(c(
    "diff_shk_xi_psr", "diff_shk_xi_epr_def", "diff_shk_xi_gk_gsaa",
    "diff_xi_turnover", "sum_xi_turnover", "sum_shk_xi_osr", "sum_shk_xi_gk_gsaa"
  ) %in% names(res)))

  # Match 1 has 0 prior matches -> shocks and turnover are NA
  m1 <- res[match_id == "m1"]
  expect_equal(m1$h_xi_prev_n, 0)
  expect_true(is.na(m1$diff_shk_xi_psr))
  expect_true(is.na(m1$diff_xi_turnover))

  # Match 5: exact-date poisoned snapshots (999) and m5 gsaa (+500) must NOT leak!
  m5 <- res[match_id == "m5"]
  expect_equal(m5$h_xi_prev_n, 4)
  expect_equal(m5$a_xi_prev_n, 4)
  # Home swapped h_p1 (0.50 -> h_sub1 -0.30, delta = -0.80) vs constant Away (0 shock)
  expect_equal(m5$diff_shk_xi_psr, -0.80, tolerance = 1e-10)
  # Home swapped h_p2 (0.05 -> h_sub2 -0.05, delta = -0.10) vs constant Away
  expect_equal(m5$diff_shk_xi_epr_def, -0.10, tolerance = 1e-10)
  # Home swapped 3 of 11 starters vs Away 0 of 11
  expect_equal(m5$h_xi_turnover, 3 / 11, tolerance = 1e-12)
  expect_equal(m5$a_xi_turnover, 0.0, tolerance = 1e-12)
  expect_equal(m5$diff_xi_turnover, 3 / 11, tolerance = 1e-12)
  expect_equal(m5$sum_xi_turnover, 3 / 11, tolerance = 1e-12)
  # GK shock: h_gk2 prior EB = -1.5 / 26 vs h_gk1 positive prior EWMA -> strictly negative (no +500 leak!)
  expect_lt(m5$diff_shk_xi_gk_gsaa, -0.05)
  expect_gt(m5$diff_shk_xi_gk_gsaa, -1.0)
  # OSR shock sum = -0.80 * 0.6 = -0.48
  expect_equal(m5$sum_shk_xi_osr, -0.48, tolerance = 1e-10)

  # Exact Home <-> Away swap symmetry of compute_causal_xi_shock_features()
  lu_swap <- lu
  lu_swap$team_position <- ifelse(lu$team_position == "home", "away", "home")
  res_swap <- compute_causal_xi_shock_features(lu_swap, epr_weekly = epr_wk, psr_weekly = psr_wk, xmetrics_bymatch = xm)
  m5_sw <- res_swap[match_id == "m5"]
  expect_equal(m5$diff_shk_xi_psr, -m5_sw$diff_shk_xi_psr, tolerance = 1e-12)
  expect_equal(m5$diff_shk_xi_epr_def, -m5_sw$diff_shk_xi_epr_def, tolerance = 1e-12)
  expect_equal(m5$diff_shk_xi_gk_gsaa, -m5_sw$diff_shk_xi_gk_gsaa, tolerance = 1e-12)
  expect_equal(m5$diff_xi_turnover, -m5_sw$diff_xi_turnover, tolerance = 1e-12)
  expect_equal(m5$sum_xi_turnover, m5_sw$sum_xi_turnover, tolerance = 1e-12)
  expect_equal(m5$sum_shk_xi_osr, m5_sw$sum_shk_xi_osr, tolerance = 1e-12)
  expect_equal(m5$sum_shk_xi_gk_gsaa, m5_sw$sum_shk_xi_gk_gsaa, tolerance = 1e-12)
})

test_that("apply_xi_shock_1x2_overlay satisfies exact Home<->Away symmetry (< 1e-12), directionality, and history gating", {
  pH <- c(0.50, 0.35, 0.22)
  pD <- c(0.27, 0.30, 0.28)
  pA <- c(0.23, 0.35, 0.50)

  d_psr <- c(0.25, -0.18, 0.05)
  d_edef <- c(0.01, -0.008, 0.004)
  d_gk <- c(0.15, -0.12, -0.05)
  d_turn <- c(-0.20, 0.30, 0.10)
  s_turn <- c(0.40, 0.70, 0.55)

  for (v in c("t24", "e2", "open_market")) {
    fwd <- apply_xi_shock_1x2_overlay(
      prob_H = pH, prob_D = pD, prob_A = pA,
      diff_shk_xi_psr = d_psr, diff_shk_xi_epr_def = d_edef,
      diff_shk_xi_gk_gsaa = d_gk, diff_xi_turnover = d_turn,
      sum_xi_turnover = s_turn, variant = v
    )
    rev <- apply_xi_shock_1x2_overlay(
      prob_H = pA, prob_D = pD, prob_A = pH,
      diff_shk_xi_psr = -d_psr, diff_shk_xi_epr_def = -d_edef,
      diff_shk_xi_gk_gsaa = -d_gk, diff_xi_turnover = -d_turn,
      sum_xi_turnover = s_turn, variant = v
    )
    # Valid simplex
    expect_equal(fwd$prob_H + fwd$prob_D + fwd$prob_A, rep(1.0, 3L), tolerance = 1e-12)
    expect_true(all(fwd$prob_H > 0 & fwd$prob_D > 0 & fwd$prob_A > 0))
    # Exact Home <-> Away symmetry (< 1e-12)
    expect_lt(max(abs(fwd$prob_H - rev$prob_A)), 1e-12)
    expect_lt(max(abs(fwd$prob_A - rev$prob_H)), 1e-12)
    expect_lt(max(abs(fwd$prob_D - rev$prob_D)), 1e-12)
    expect_lt(max(abs(fwd$delta_H + rev$delta_H)), 1e-12)
    expect_lt(max(abs(fwd$delta_D - rev$delta_D)), 1e-12)
  }

  # Directionality: stronger Home XI / weaker Away XI lifts prob_H and lowers prob_A
  base <- apply_xi_shock_1x2_overlay(0.45, 0.28, 0.27)
  expect_equal(base$prob_H, 0.45, tolerance = 1e-12)
  expect_equal(base$prob_D, 0.28, tolerance = 1e-12)
  expect_equal(base$prob_A, 0.27, tolerance = 1e-12)

  pos_home <- apply_xi_shock_1x2_overlay(0.45, 0.28, 0.27, diff_shk_xi_psr = 0.30, diff_shk_xi_gk_gsaa = 0.20)
  expect_gt(pos_home$prob_H, 0.45)
  expect_lt(pos_home$prob_A, 0.27)

  # Higher Home lineup rotation (positive diff_xi_turnover) hurts Home
  rot_home <- apply_xi_shock_1x2_overlay(0.45, 0.28, 0.27, diff_xi_turnover = 0.45)
  expect_lt(rot_home$prob_H, 0.45)
  expect_gt(rot_home$prob_A, 0.27)

  # History warm-up gate: h_xi_prev_n < min_prev_n leaves baseline untouched
  gated <- apply_xi_shock_1x2_overlay(
    0.45, 0.28, 0.27,
    diff_shk_xi_psr = 0.50, h_xi_prev_n = 2, a_xi_prev_n = 5, min_prev_n = 3L
  )
  expect_false(gated$shock_applied)
  expect_equal(gated$prob_H, 0.45, tolerance = 1e-12)
  expect_equal(gated$prob_D, 0.28, tolerance = 1e-12)
  expect_equal(gated$prob_A, 0.27, tolerance = 1e-12)

  # Empty input returns 0-row data.frame cleanly
  emp <- apply_xi_shock_1x2_overlay(numeric(0), numeric(0), numeric(0))
  expect_equal(nrow(emp), 0L)
})

test_that("predict_betfair_cards_compound_probs matches exact NB + 3*Poisson convolution and invariants", {
  mu_n2y <- c(2.4, 3.8, 4.9)
  r_n2y <- c(18.0, 25.0, 12.0)
  mu_sy <- c(0.05, 0.12, 0.22)

  res <- predict_betfair_cards_compound_probs(mu_n2y, r_n2y, mu_sy, lines = c(2.5, 3.5, 4.5, 5.5, 6.5))
  expect_equal(nrow(res), 3L)

  # Exact moments: E[Y] = mu_non2y + 3*mu_2y; Var[Y] = mu + mu^2/r + 9*mu_2y
  expect_equal(res$mu_total, mu_n2y + 3 * mu_sy, tolerance = 1e-12)
  expect_equal(res$var_total, mu_n2y + mu_n2y^2 / r_n2y + 9 * mu_sy, tolerance = 1e-12)

  # Exact brute-force discrete convolution cross-check on every line (incl. s = 0, 1, 2)
  brute_over <- function(k, mu, r, lam) {
    cdf <- 0.0
    for (s in 0L:floor(k / 3L)) {
      p_s <- stats::dpois(s, lam)
      rem <- k - 3L * s
      cdf <- cdf + p_s * sum(stats::dnbinom(0L:rem, size = r, mu = mu))
    }
    1.0 - cdf
  }
  for (i in seq_along(mu_n2y)) {
    expect_equal(res$p_over_2_5[i], brute_over(2L, mu_n2y[i], r_n2y[i], mu_sy[i]), tolerance = 1e-12)
    expect_equal(res$p_over_3_5[i], brute_over(3L, mu_n2y[i], r_n2y[i], mu_sy[i]), tolerance = 1e-12)
    expect_equal(res$p_over_4_5[i], brute_over(4L, mu_n2y[i], r_n2y[i], mu_sy[i]), tolerance = 1e-12)
    expect_equal(res$p_over_5_5[i], brute_over(5L, mu_n2y[i], r_n2y[i], mu_sy[i]), tolerance = 1e-12)
    expect_equal(res$p_over_6_5[i], brute_over(6L, mu_n2y[i], r_n2y[i], mu_sy[i]), tolerance = 1e-12)
  }

  # Strict (0, 1) bounds and Over + Under == 1 on half-integer lines
  for (col in c("2_5", "3_5", "4_5", "5_5", "6_5")) {
    ov <- res[[paste0("p_over_", col)]]
    un <- res[[paste0("p_under_", col)]]
    expect_true(all(ov > 0 & ov < 1))
    expect_true(all(un > 0 & un < 1))
    expect_equal(ov + un, rep(1.0, 3L), tolerance = 1e-12)
  }

  # Exact monotonicity in line: p_over strictly decreases as line increases
  expect_true(all(res$p_over_2_5 > res$p_over_3_5))
  expect_true(all(res$p_over_3_5 > res$p_over_4_5))
  expect_true(all(res$p_over_4_5 > res$p_over_5_5))
  expect_true(all(res$p_over_5_5 > res$p_over_6_5))

  # Exact monotonicity in mu_non2y
  mu_grid <- seq(1.5, 6.0, by = 0.5)
  m_res <- predict_betfair_cards_compound_probs(mu_grid, r_non2y = 20.0, mu_2y = 0.10)
  expect_true(all(diff(m_res$p_over_2_5) > 0))
  expect_true(all(diff(m_res$p_over_3_5) > 0))

  # Exact monotonicity in mu_2y
  sy_grid <- seq(0.0, 0.35, by = 0.05)
  s_res <- predict_betfair_cards_compound_probs(mu_non2y = 3.5, r_non2y = 20.0, mu_2y = sy_grid)
  expect_true(all(diff(s_res$p_over_2_5) > 0))
  expect_true(all(diff(s_res$p_over_3_5) > 0))

  # mu_2y == 0 reduces identically to pure Negative Binomial
  nb0 <- predict_betfair_cards_compound_probs(3.5, 20.0, 0.0, lines = c(2.5, 3.5))
  expect_equal(nb0$p_over_2_5, 1.0 - stats::pnbinom(2L, size = 20.0, mu = 3.5), tolerance = 1e-12)
  expect_equal(nb0$p_over_3_5, 1.0 - stats::pnbinom(3L, size = 20.0, mu = 3.5), tolerance = 1e-12)

  # Exact Home <-> Away symmetry (< 1e-12) when inputs are symmetric match sums
  h_mu <- 1.9; a_mu <- 2.3; h_sy <- 0.07; a_sy <- 0.09
  p_ha <- predict_betfair_cards_compound_probs(h_mu + a_mu, 22.0, h_sy + a_sy)
  p_ah <- predict_betfair_cards_compound_probs(a_mu + h_mu, 22.0, a_sy + h_sy)
  expect_lt(abs(p_ha$p_over_2_5 - p_ah$p_over_2_5), 1e-12)
  expect_lt(abs(p_ha$p_over_3_5 - p_ah$p_over_3_5), 1e-12)

  # NA handling and domain errors
  na_res <- predict_betfair_cards_compound_probs(c(3.5, NA_real_), c(20.0, 20.0), c(0.1, 0.1))
  expect_true(is.finite(na_res$p_over_2_5[1]))
  expect_true(is.na(na_res$p_over_2_5[2]))
  expect_error(predict_betfair_cards_compound_probs(-1, 20, 0.1))
  expect_error(predict_betfair_cards_compound_probs(3.5, 0, 0.1))
  expect_error(predict_betfair_cards_compound_probs(3.5, 20, -0.05))
})
