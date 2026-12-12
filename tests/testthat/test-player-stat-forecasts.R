# Tests for next-game player stat matchup, club expected minutes, and competition calibration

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

test_that("compute_causal_football_stat_features is strictly causal and flags midweek Euro congestion", {
  dates <- as.Date(c("2025-09-14", "2025-09-17", "2025-09-20", "2025-09-27"))
  comps <- c("EPL", "UCL", "EPL", "EPL")
  rows <- list()
  for (i in seq_along(dates)) {
    mid <- sprintf("M%02d", i)
    rows[[i]] <- data.table::data.table(
      match_id = mid,
      match_date = dates[i],
      competition = comps[i],
      player_id = c("A1", "A2", "B1", "B2"),
      team_id = c("TA", "TA", "TB", "TB"),
      position = c("Striker", "Midfielder", "Defender", "Midfielder"),
      is_starter = c(1L, 1L, 1L, 0L),
      total_minutes = c(90, 80, 90, 25),
      shots = c(4, 2, 1, 1),
      tackles = c(1, 3, 4, 2)
    )
  }
  df1 <- data.table::rbindlist(rows)
  df2 <- data.table::copy(df1)
  # Massively perturb the final match only
  df2[match_id == "M04", `:=`(shots = shots * 20, tackles = tackles + 30, total_minutes = 10)]

  f1 <- compute_causal_football_stat_features(df1, stat_cols = c("shots", "tackles"))
  f2 <- compute_causal_football_stat_features(df2, stat_cols = c("shots", "tackles"))

  # Pre-match causal features on M01..M04 must be bit-identical
  expect_equal(f1$log_opp_shots, f2$log_opp_shots, tolerance = 1e-12)
  expect_equal(f1$log_opp_tackles, f2$log_opp_tackles, tolerance = 1e-12)
  expect_equal(f1$m5, f2$m5, tolerance = 1e-12)
  expect_equal(f1$em_prior_mix, f2$em_prior_mix, tolerance = 1e-12)

  # Match M01 (Sep 14) has UCL M02 in 3 days -> next_is_euro_4d == 1
  expect_true(all(f1[match_id == "M01"]$next_is_euro_4d == 1L))
  # Match M03 (Sep 20) follows UCL M02 (Sep 17, 3 days ago): A1/A2/B1 played >=45 mins -> prev_played_euro == 1, B2 played 25 -> 0
  expect_equal(f1[match_id == "M03" & player_id == "A1"]$prev_played_euro, 1L)
  expect_equal(f1[match_id == "M03" & player_id == "B2"]$prev_played_euro, 0L)
  expect_equal(f1[match_id == "M03" & player_id == "A1"]$team_short_rest, 1L)

  # update_skills_in_season_causal is also strictly causal (future match never alters earlier skill)
  sk_pr <- data.table::data.table(player_id = c("A1", "A2", "B1", "B2"), shots_p90 = c(2.0, 1.5, 0.5, 1.0))
  u1 <- update_skills_in_season_causal(df1, skills = sk_pr, stat_cols = "shots", prior_90s = 12)
  u2 <- update_skills_in_season_causal(df2, skills = sk_pr, stat_cols = "shots", prior_90s = 12)
  expect_equal(u1$shots_sk_upd, u2$shots_sk_upd, tolerance = 1e-12)
  # Match 1 for A1 uses exact prior (2.0); Match 2 updates with Match 1's 4 shots in 90 mins: (12*2 + 4)/(12+1)
  expect_equal(u1[match_id == "M01" & player_id == "A1"]$shots_sk_upd, 2.0, tolerance = 1e-12)
  expect_equal(u1[match_id == "M02" & player_id == "A1"]$shots_sk_upd, (12 * 2 + 4) / 13, tolerance = 1e-12)
})

test_that("fit_club_expected_minutes and target_mode='count' improve OOS MAE/RMSE with opp & goal context", {
  set.seed(2026)
  n_tr <- 1800L
  n_te <- 600L
  n <- n_tr + n_te

  pids <- sprintf("p%02d", 1:60)
  pos_map <- stats::setNames(c(rep("Defender", 20), rep("Midfielder", 20), rep("Striker", 20)), pids)
  sk_shots <- stats::setNames(c(rep(0.6, 20), rep(1.6, 20), rep(3.2, 20)) + stats::rnorm(60, 0, 0.25), pids)
  sk_shots <- pmax(sk_shots, 0.1)

  p_draw <- sample(pids, n, replace = TRUE)
  pos_draw <- unname(pos_map[p_draw])
  p_start <- stats::runif(n, 0.2, 0.98)
  prev_euro <- stats::rbinom(n, 1, 0.25)
  short_rest <- stats::rbinom(n, 1, 0.25)
  # True minutes drop under midweek Euro congestion & short rest, and revert toward pos mean
  true_mins <- pmin(pmax(
    18 + 66 * p_start - 10 * prev_euro - 6 * short_rest + stats::rnorm(n, 0, 12),
    5
  ), 90)
  # Noisy last-5 average m5
  m5 <- pmin(pmax(20 + 65 * p_start + stats::rnorm(n, 0, 14), 5), 90)

  elo_diff <- stats::rnorm(n, 0, 150)
  is_home <- stats::rbinom(n, 1, 0.5)
  log_opp_shots <- stats::rnorm(n, 0, 0.22)
  log_pred_team_goals <- stats::rnorm(n, 0, 0.20)
  log_pred_opp_goals <- stats::rnorm(n, 0, 0.20)

  mu_shots <- (sk_shots[p_draw] * true_mins / 90) *
    exp(0.75 * log_opp_shots + 0.55 * log_pred_team_goals + 0.08 * (elo_diff / 100) + 0.06 * is_home)
  shots_obs <- stats::rpois(n, pmax(mu_shots, 0.01))

  dt <- data.table::data.table(
    match_id = sprintf("m%04d", seq_len(n)),
    match_date = c(as.Date("2024-08-15") + sample(0:250, n_tr, replace = TRUE),
                   as.Date("2025-08-15") + sample(0:150, n_te, replace = TRUE)),
    player_id = p_draw,
    position = pos_draw,
    competition = sample(c("EPL", "La_Liga"), n, replace = TRUE),
    is_home = is_home,
    is_starter = as.integer(true_mins >= 60),
    total_minutes = true_mins,
    m5 = m5,
    m10 = m5,
    prev_mins = m5,
    p_start_ew = p_start,
    st5 = p_start,
    st10 = p_start,
    prev_started = as.integer(p_start >= 0.5),
    ms_hat = 82,
    msb_hat = 20,
    em_prior_mix = p_start * 82 + (1 - p_start) * 20,
    team_short_rest = short_rest,
    player_short_rest = short_rest,
    prev_played_euro = prev_euro,
    next_is_euro_4d = 0L,
    player_mins_9d = prev_euro * 85,
    elo_diff = elo_diff,
    log_opp_shots = log_opp_shots,
    log_pred_team_goals = log_pred_team_goals,
    log_pred_opp_goals = log_pred_opp_goals,
    shots = shots_obs
  )
  sk <- data.table::data.table(
    player_id = pids,
    primary_position = c(rep("DEF", 20), rep("MID", 20), rep("FWD", 20)),
    shots_p90 = unname(sk_shots)
  )
  cutoff <- as.Date("2025-07-01")

  # Expected minutes model beats naive m5 OOS
  mm <- fit_club_expected_minutes(dt, train_cutoff = cutoff)
  expect_s3_class(mm, "panna_club_minutes_model")
  expect_equal(mm$n_train, n_tr)
  te <- dt[match_date >= cutoff]
  em_pred <- predict_club_expected_minutes(mm, te)
  expect_lt(sqrt(mean((em_pred - te$total_minutes)^2)), sqrt(mean((te$m5 - te$total_minutes)^2)))

  # Upgraded count model with embedded minutes model beats legacy per90 * m5/90
  m_legacy <- fit_stat_matchup_adjustments(
    dt[, .(match_id, match_date, player_id, position, competition, is_home, total_minutes, elo_diff, shots)],
    skills = sk, stat_cols = "shots", train_cutoff = cutoff,
    target_mode = "per90", include_starter = FALSE, verbose = FALSE
  )
  p_legacy <- predict_player_match_stats(m_legacy, te, skills = sk, expected_minutes = te$m5, scale = "match")

  m_upg <- fit_stat_matchup_adjustments(
    dt, skills = sk, stat_cols = "shots", train_cutoff = cutoff,
    target_mode = "count", fit_minutes = TRUE, verbose = FALSE
  )
  expect_s3_class(m_upg$minutes_model, "panna_club_minutes_model")
  p_upg <- predict_player_match_stats(m_upg, te, skills = sk, scale = "match")

  expect_lt(mean(abs(p_upg$shots_pred - te$shots)), mean(abs(p_legacy$shots_pred - te$shots)))
  expect_lt(sqrt(mean((p_upg$shots_pred - te$shots)^2)), sqrt(mean((p_legacy$shots_pred - te$shots)^2)))
  expect_true(all(p_upg$shots_pred >= 0))
})
