# Tests for Hybrid Bottom-Up + Top-Down Team Stat Forecaster & Coherent Reconciliation

test_that("compute_causal_team_stat_features is strictly causal and aggregates player rows cleanly", {
  dates <- as.Date(c("2025-08-15", "2025-08-22", "2025-08-29", "2025-09-05"))
  rows <- list()
  for (i in seq_along(dates)) {
    mid <- sprintf("M%02d", i)
    rows[[i]] <- data.table::data.table(
      match_id = mid,
      match_date = dates[i],
      competition = "EPL",
      team_id = c("T1", "T1", "T2", "T2"),
      player_id = c("P1", "P2", "P3", "P4"),
      is_home = c(1L, 1L, 0L, 0L),
      shots = c(5, 7, 4, 4),
      passes_accurate = c(200, 220, 180, 170),
      corners = c(3, 3, 2, 2)
    )
  }
  df1 <- data.table::rbindlist(rows)
  df2 <- data.table::copy(df1)
  df2[match_id == "M04", `:=`(shots = shots * 10, passes_accurate = passes_accurate * 3, corners = corners + 15)]

  f1 <- compute_causal_team_stat_features(df1, stat_cols = c("shots", "passes_accurate", "corners"))
  f2 <- compute_causal_team_stat_features(df2, stat_cols = c("shots", "passes_accurate", "corners"))

  # Aggregated to 8 team-matches (2 teams x 4 matches)
  expect_equal(nrow(f1), 8L)
  expect_equal(f1[match_id == "M01" & team_id == "T1"]$shots, 12)
  # Strictly causal: perturbing M04 must not change pre-match EWMAs on M01..M04
  expect_equal(f1$own_ew6_shots, f2$own_ew6_shots, tolerance = 1e-12)
  expect_equal(f1$opp_alw6_shots, f2$opp_alw6_shots, tolerance = 1e-12)
  expect_equal(f1$poss_mismatch, f2$poss_mismatch, tolerance = 1e-12)
})


test_that("fit_team_stat_model, Hybrid blending, and coherent player reconciliation work end-to-end", {
  set.seed(1234L)
  n_matches <- 350L
  dates <- as.Date("2023-08-15") + seq_len(n_matches) * 2L
  teams <- sprintf("T%02d", 1:10)
  team_str <- stats::setNames(seq(-0.25, 0.25, length.out = 10), teams)

  tm_rows <- vector("list", n_matches)
  for (i in seq_len(n_matches)) {
    pair <- sample(teams, 2L)
    ht <- pair[1L]; at <- pair[2L]
    # True shots = team signal + lineup-specific noise (captured by Bottom-Up) + idiosyncratic noise
    lineup_h <- stats::rnorm(1, 0, 1.8)
    lineup_a <- stats::rnorm(1, 0, 1.8)
    td_sig_h <- 13 + 6 * team_str[ht] - 4 * team_str[at] + 1.2
    td_sig_a <- 13 + 6 * team_str[at] - 4 * team_str[ht] - 1.2
    sh_h <- max(0, round(td_sig_h + lineup_h + stats::rnorm(1, 0, 2.5)))
    sh_a <- max(0, round(td_sig_a + lineup_a + stats::rnorm(1, 0, 2.5)))
    # Simulated Bottom-Up sum knows lineup_h/a plus independent measurement noise
    bu_h <- max(0.5, td_sig_h * 0.85 + 2.0 + lineup_h + stats::rnorm(1, 0, 1.6))
    bu_a <- max(0.5, td_sig_a * 0.85 + 2.0 + lineup_a + stats::rnorm(1, 0, 1.6))
    tm_rows[[i]] <- data.table::data.table(
      match_id = sprintf("M%04d", i),
      match_date = dates[i],
      competition = "EPL",
      team_id = c(ht, at),
      is_home = c(1L, 0L),
      elo_diff = c((team_str[ht] - team_str[at]) * 400, (team_str[at] - team_str[ht]) * 400),
      pred_team_goals = c(1.5 + team_str[ht], 1.2 + team_str[at]),
      pred_opp_goals  = c(1.2 + team_str[at], 1.5 + team_str[ht]),
      shots = c(sh_h, sh_a),
      bu_shots_sim = c(bu_h, bu_a)
    )
  }
  tm_raw <- data.table::rbindlist(tm_rows)
  tm_feat <- compute_causal_team_stat_features(tm_raw, stat_cols = "shots")

  # Split: Train (< 2024-07-01), Tune (2024-07-01..2025-01-01), Holdout (>= 2025-01-01)
  cut_tr <- as.Date("2024-07-01")
  cut_ho <- as.Date("2025-01-01")
  tm_tune <- tm_feat[match_date >= cut_tr & match_date < cut_ho]
  tm_ho   <- tm_feat[match_date >= cut_ho]

  # 1. Fit Top-Down strictly before cut_tr to get OOS Tune predictions
  mod_tr <- fit_team_stat_model(tm_feat, stat_cols = "shots", train_cutoff = cut_tr, verbose = FALSE)
  expect_s3_class(mod_tr, "panna_team_stat_model")
  td_tune <- predict_team_match_stats(mod_tr, tm_tune)

  bu_tune <- tm_tune[, .(match_id, team_id, shots_bu_pred = bu_shots_sim)]
  w_tune <- fit_hybrid_team_weights(tm_tune, td_tune, bu_tune, stat_cols = "shots")
  expect_gte(w_tune["shots"], 0)
  expect_lte(w_tune["shots"], 1)
  expect_gt(w_tune["shots"], 0.15) # Lineup signal in BU gets positive weight

  # 2. Refit Top-Down strictly before cut_ho with frozen Tune weight w_tune, evaluate on Holdout
  mod_final <- fit_team_stat_model(tm_feat, stat_cols = "shots", train_cutoff = cut_ho,
                                   hybrid_weights = w_tune, verbose = FALSE)
  bu_ho <- tm_ho[, .(match_id, team_id, shots_bu_pred = bu_shots_sim)]
  pred_ho <- predict_team_match_stats(mod_final, tm_ho, bottom_up_preds = bu_ho)

  rmse <- function(p, y) sqrt(mean((p - y)^2))
  expect_lt(rmse(pred_ho$shots_hybrid_pred, tm_ho$shots), rmse(pred_ho$shots_td_pred, tm_ho$shots))
  expect_lt(rmse(pred_ho$shots_hybrid_pred, tm_ho$shots), rmse(pred_ho$shots_bu_pred, tm_ho$shots))

  # 3. Test aggregate_player_to_team_stats + reconcile_player_to_team_stats exact coherence!
  pl_ho <- tm_ho[, {
    p_shares <- c(0.35, 0.25, 0.20, 0.15, 0.05)
    p_play_v <- c(1.0, 1.0, 1.0, 0.6, 0.4)
    # Construct conditional player preds so sum(p_play * cond_pred) == bu_shots_sim
    cond_p <- (bu_shots_sim * p_shares) / p_play_v
    .(player_id = paste0(team_id, "_P", 1:5),
      expected_minutes = c(85, 85, 80, 25, 20),
      p_play = p_play_v,
      shots_pred = cond_p)
  }, by = .(match_id, team_id)]

  agg <- aggregate_player_to_team_stats(pl_ho, stat_cols = "shots", p_play_col = "p_play")
  m_chk <- merge(agg, bu_ho, by = c("match_id", "team_id"))
  expect_equal(m_chk$shots_bu_pred.x, m_chk$shots_bu_pred.y, tolerance = 1e-10)

  rec <- reconcile_player_to_team_stats(pl_ho, pred_ho, stat_cols = "shots", p_play_col = "p_play")
  agg_rec <- aggregate_player_to_team_stats(rec, stat_cols = "shots", p_play_col = "p_play")
  m_rec <- merge(agg_rec, pred_ho[, .(match_id, team_id, shots_hybrid_pred)], by = c("match_id", "team_id"))
  # Exact accounting coherence: weighted sum of reconciled player forecasts == S_hybrid!
  expect_equal(m_rec$shots_bu_pred, m_rec$shots_hybrid_pred, tolerance = 1e-10)
})
