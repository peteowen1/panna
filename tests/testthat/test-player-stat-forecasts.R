# Tests for next-game player stat matchup and competition calibration

.mk_stat_forecast_fixture <- function(seed = 42L) {
  set.seed(seed)
  n_train <- 1200L
  n_test <- 400L
  n_tot <- n_train + n_test

  pids <- sprintf("p%02d", 1:40)
  pos_map <- stats::setNames(c(rep("Goalkeeper", 8), rep("Defender", 12),
                               rep("Midfielder", 12), rep("Striker", 8)), pids)
  # True player skill (with a deliberate +10% positive bias in raw prior skill to test debiasing)
  true_passes <- stats::setNames(c(rep(25, 8), rep(55, 12), rep(60, 12), rep(28, 8)) +
                                   stats::rnorm(40, 0, 5), pids)
  true_saves <- stats::setNames(c(rep(3.0, 8), rep(0, 32)) +
                                  c(stats::rnorm(8, 0, 0.3), rep(0, 32)), pids)

  p_draw <- sample(pids, n_tot, replace = TRUE)
  pos_draw <- unname(pos_map[p_draw])
  elo_diff <- stats::rnorm(n_tot, 0, 150)
  is_home <- stats::rbinom(n_tot, 1, 0.5)
  comp <- sample(c("EPL", "Serie_A"), n_tot, replace = TRUE)
  dates <- c(
    as.Date("2024-08-15") + sample(0:250, n_train, replace = TRUE),
    as.Date("2025-08-15") + sample(0:120, n_test, replace = TRUE)
  )

  # Data generating process:
  # - passes increase with own_elo - opp_elo (+6 per 100 Elo) and home (+3) and EPL (+2)
  # - GK saves DECREASE strongly with own_elo - opp_elo (-0.6 per 100 Elo) and home (-0.3); outfield = 0
  passes_real <- pmax(0, true_passes[p_draw] + 6 * (elo_diff / 100) + 3 * is_home +
                        ifelse(comp == "EPL", 2, -2) + stats::rnorm(n_tot, 0, 6))
  saves_real <- ifelse(
    pos_draw == "Goalkeeper",
    pmax(0, true_saves[p_draw] - 0.6 * (elo_diff / 100) - 0.3 * is_home + stats::rnorm(n_tot, 0, 0.7)),
    0
  )

  ms <- data.table::data.table(
    match_id = sprintf("m%04d", seq_len(n_tot)),
    match_date = dates,
    player_id = p_draw,
    position = pos_draw,
    competition = comp,
    is_home = is_home,
    is_starter = 1L,
    total_minutes = 90,
    elo_diff = elo_diff,
    passes_accurate = passes_real,
    saves = saves_real
  )
  # Biased prior skills (+10% inflated to simulate raw Bayesian per-90 starter bias)
  sk <- data.table::data.table(
    player_id = pids,
    primary_position = c(rep("GK", 8), rep("DEF", 12), rep("MID", 12), rep("FWD", 8)),
    passes_accurate_p90 = unname(true_passes) * 1.10,
    saves_p90 = unname(true_saves) * 1.10
  )
  list(ms = ms, sk = sk, cutoff = as.Date("2025-07-01"))
}

test_that("fit_stat_matchup_adjustments is strictly leak-free and improves OOS RMSE and bias", {
  fx <- .mk_stat_forecast_fixture()
  m <- fit_stat_matchup_adjustments(
    match_stats = fx$ms,
    skills = fx$sk,
    stat_cols = c("passes_accurate", "saves"),
    train_cutoff = fx$cutoff,
    verbose = FALSE
  )
  expect_s3_class(m, "panna_stat_matchup_model")
  # Strictly < train_cutoff: only the 1200 pre-cutoff rows used
  expect_equal(m$meta$n_train_rows, 1200L)

  # GK saves Elo slope is strongly negative; passes Elo slope is strongly positive
  expect_lt(m$models[stat == "saves" & pos_group == "GK", beta_elo], -0.3)
  expect_gt(m$models[stat == "passes_accurate" & pos_group == "MID", beta_elo], 3.0)
  # Outfield saves stays structurally 0
  expect_equal(m$models[stat == "saves" & pos_group == "FWD", beta_elo], 0)

  test_dt <- fx$ms[match_date >= fx$cutoff]
  preds <- predict_player_match_stats(m, test_dt, skills = fx$sk, scale = "per90")

  # Evaluate passes_accurate OOS
  raw_pass <- fx$sk$passes_accurate_p90[match(test_dt$player_id, fx$sk$player_id)]
  rmse_b_p <- sqrt(mean((raw_pass - test_dt$passes_accurate)^2))
  rmse_a_p <- sqrt(mean((preds$passes_accurate_p90_pred - test_dt$passes_accurate)^2))
  bias_b_p <- abs(mean(raw_pass - test_dt$passes_accurate))
  bias_a_p <- abs(mean(preds$passes_accurate_p90_pred - test_dt$passes_accurate))
  expect_lt(rmse_a_p, rmse_b_p)
  expect_lt(bias_a_p, bias_b_p)

  # Evaluate GK saves OOS
  gk <- test_dt$position == "Goalkeeper"
  raw_sv <- fx$sk$saves_p90[match(test_dt$player_id[gk], fx$sk$player_id)]
  rmse_b_s <- sqrt(mean((raw_sv - test_dt$saves[gk])^2))
  rmse_a_s <- sqrt(mean((preds$saves_p90_pred[gk] - test_dt$saves[gk])^2))
  expect_lt(rmse_a_s, rmse_b_s)
  # Outfield saves predicted identically 0
  expect_true(all(preds$saves_p90_pred[!gk] == 0))
})

test_that("predict_player_match_stats scales cleanly to match counts and clamps non-negative", {
  fx <- .mk_stat_forecast_fixture(seed = 99L)
  m <- fit_stat_matchup_adjustments(
    match_stats = fx$ms, skills = fx$sk,
    stat_cols = c("passes_accurate", "saves"),
    train_cutoff = fx$cutoff, verbose = FALSE
  )
  probe <- data.table::data.table(
    match_id = c("x1", "x2"),
    player_id = c("p01", "p01"),
    position = "Goalkeeper",
    competition = "EPL",
    is_home = c(1L, 0L),
    is_starter = 1L,
    elo_diff = c(600, -400),
    expected_minutes = c(45, 90)
  )
  p90 <- predict_player_match_stats(m, probe, skills = fx$sk, scale = "per90")
  pm  <- predict_player_match_stats(m, probe, skills = fx$sk, scale = "match")
  expect_true(all(p90$saves_p90_pred >= 0))
  expect_equal(pm$saves_pred[1], p90$saves_p90_pred[1] * 0.5, tolerance = 1e-12)
  expect_equal(pm$saves_pred[2], p90$saves_p90_pred[2] * 1.0, tolerance = 1e-12)
  # Weak team GK (-400 Elo, away) predicted more saves than heavy favorite GK (+600 Elo, home)
  expect_gt(p90$saves_p90_pred[2], p90$saves_p90_pred[1])
})
