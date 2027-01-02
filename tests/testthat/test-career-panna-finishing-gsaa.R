# Tests for Career Panna Total Goal Impact:
# Pre-Shot Coupled xRAPM + Era-Calibrated EB Finishing + EB GK Shot-Stopping GSAA

test_that(".compute_causal_daily_alpha is strictly causal (< match_date) and tracks era shifts", {
  dates <- seq(as.Date("2020-01-01"), by = "1 day", length.out = 200L)
  # Era 1 (days 1-100): ratio = 0.95; Era 2 (days 101-200): ratio = 0.75
  den <- rep(10.0, 200L)
  num <- c(rep(9.5, 100L), rep(7.5, 100L))
  d1 <- data.table::data.table(match_date = dates, num = num, den = den)

  a1 <- .compute_causal_daily_alpha(d1, halflife_days = 60, min_den = 50, default_val = 0.90)
  expect_equal(nrow(a1), 200L)
  # Burn-in before min_den uses default_val
  expect_equal(a1$alpha[1L], 0.90)
  # Late Era 1 settles near 0.95
  expect_equal(a1$alpha[100L], 0.95, tolerance = 1e-6)
  # Day 101 (first day of Era 2) still sees ONLY < day 101 -> still ~0.95
  expect_equal(a1$alpha[101L], 0.95, tolerance = 1e-6)
  # By end of Era 2, alpha has adapted downward toward 0.75
  expect_lt(a1$alpha[200L], 0.82)
  expect_gt(a1$alpha[200L], 0.74)

  # Strict causality check: mutating day 100+ must leave days 1..100 bit-for-bit identical
  d2 <- data.table::copy(d1)
  d2[100:200, num := 999.0]
  a2 <- .compute_causal_daily_alpha(d2, halflife_days = 60, min_den = 50, default_val = 0.90)
  expect_identical(a1$alpha[1:100], a2$alpha[1:100])
})


test_that("compute_career_finishing_gsaa enforces sign convention, GK/outfield separation, and strict causality", {
  ref <- as.Date("2025-06-30")
  dates <- seq(as.Date("2024-08-01"), as.Date("2025-06-01"), length.out = 40L)

  # Construct 4 players: elite finisher, poor finisher, elite GK, poor GK
  rows <- list()
  for (i in seq_along(dates)) {
    mid <- paste0("m", i)
    md <- dates[i]
    rows[[length(rows) + 1L]] <- data.table::data.table(
      player_id = c("fin_good", "fin_bad", "gk_good", "gk_bad"),
      match_id = mid,
      match_date = md,
      minutes = c(90, 90, 90, 90),
      shots = c(4, 4, 0, 0),
      npgoals = c(1.0, 0.1, 0, 0),
      npxg = c(0.5, 0.5, 0, 0),
      xgot_faced = c(0, 0, 1.5, 1.5),
      goals_conceded = c(0, 0, 0.8, 2.2)
    )
  }
  xm <- data.table::rbindlist(rows)
  lu <- data.table::data.table(
    player_id = c("fin_good", "fin_bad", "gk_good", "gk_bad"),
    position = c("Striker", "Striker", "Goalkeeper", "Goalkeeper"),
    match_date = rep(as.Date("2025-05-01"), 4L),
    minutes_played = rep(90, 4L)
  )

  res <- compute_career_finishing_gsaa(xm, reference_date = ref, all_lineups = lu)
  rt <- res$ratings

  # Sign convention (positive = good) and strict GK vs outfield separation
  expect_gt(rt[player_id == "fin_good", panna_finishing], 0.05)
  expect_lt(rt[player_id == "fin_bad", panna_finishing], -0.05)
  expect_equal(rt[player_id == "fin_good", panna_gsaa], 0.0)
  expect_equal(rt[player_id == "fin_bad", panna_gsaa], 0.0)

  expect_gt(rt[player_id == "gk_good", panna_gsaa], 0.05)
  expect_lt(rt[player_id == "gk_bad", panna_gsaa], -0.05)
  expect_equal(rt[player_id == "gk_good", panna_finishing], 0.0)
  expect_equal(rt[player_id == "gk_bad", panna_finishing], 0.0)

  # Strict causality: appending extreme future matches after `ref` leaves result identical
  xm_future <- data.table::rbindlist(list(
    xm,
    data.table::data.table(
      player_id = c("fin_good", "gk_good"),
      match_id = c("m_fut", "m_fut"),
      match_date = c(as.Date("2025-07-01"), as.Date("2025-07-01")),
      minutes = c(90, 90),
      shots = c(10, 0),
      npgoals = c(0, 0),
      npxg = c(50.0, 0),
      xgot_faced = c(0, 50.0),
      goals_conceded = c(0, 50.0)
    )
  ))
  res_fut <- compute_career_finishing_gsaa(xm_future, reference_date = ref, all_lineups = lu)
  expect_equal(res_fut$ratings, res$ratings, tolerance = 1e-12)
  expect_equal(res_fut$metadata$avg_gc_p90, res$metadata$avg_gc_p90, tolerance = 1e-12)
})


test_that("compute_career_finishing_gsaa removes multi-era xGOT calibration drift", {
  # Era 1 (2018-2020): xGOT calibrated at alpha_gk = 0.95 (veteran GK average)
  # Era 2 (2021-2024): xGOT calibrated at alpha_gk = 0.75 (modern GK average)
  # Realistic daily volume (~25 GKs/day) so EMA tracks the era shift cleanly;
  # gk_new plays 2022-2024 at EXACT era average (0.75) and must stay near 0.
  d_old <- seq(as.Date("2018-01-01"), as.Date("2020-12-31"), by = "10 days")
  d_new <- seq(as.Date("2021-01-10"), as.Date("2024-12-31"), by = "10 days")
  bg_old <- paste0("bg_old_", seq_len(25L))
  bg_new <- paste0("bg_new_", seq_len(25L))
  xm_old <- data.table::rbindlist(lapply(seq_along(d_old), function(i) {
    pids_i <- c("gk_old", bg_old)
    data.table::data.table(
      player_id = pids_i,
      match_id = paste0("mo_", i), match_date = d_old[i],
      minutes = 90, shots = 0, npgoals = 0, npxg = 0,
      xgot_faced = 1.5, goals_conceded = 1.5 * 0.95
    )
  }))
  xm_new <- data.table::rbindlist(lapply(seq_along(d_new), function(i) {
    pids_i <- if (d_new[i] >= as.Date("2022-01-01")) c("gk_new", bg_new) else bg_new
    data.table::data.table(
      player_id = pids_i,
      match_id = paste0("mn_", i), match_date = d_new[i],
      minutes = 90, shots = 0, npgoals = 0, npxg = 0,
      xgot_faced = 1.8, goals_conceded = 1.8 * 0.75
    )
  }))
  xm <- data.table::rbindlist(list(xm_old, xm_new))
  gks <- unique(xm$player_id)

  res_cal <- compute_career_finishing_gsaa(
    xm, reference_date = as.Date("2025-01-01"),
    gk_player_ids = gks, cal_half_life_days = 180,
    inactivity_halflife_days = Inf
  )
  res_flat <- compute_career_finishing_gsaa(
    xm, reference_date = as.Date("2025-01-01"),
    gk_player_ids = gks, cal_half_life_days = Inf,
    inactivity_halflife_days = Inf
  )
  # Modern average GK stays near 0 under causal era calibration and cuts drift vs flat alpha
  expect_lt(abs(res_cal$ratings[player_id == "gk_new", panna_gsaa]), 0.015)
  expect_lt(abs(res_cal$ratings[player_id == "gk_new", panna_gsaa]),
            abs(res_flat$ratings[player_id == "gk_new", panna_gsaa]))
})


test_that("compute_career_finishing_gsaa applies cross-league inactivity decay", {
  xm <- data.table::data.table(
    player_id = rep(c("p_retired", "p_active_other_league"), each = 30L),
    match_id = paste0("m", seq_len(60L)),
    match_date = rep(seq(as.Date("2022-01-01"), as.Date("2022-12-31"), length.out = 30L), 2L),
    minutes = 90, shots = 4, npgoals = 1.0, npxg = 0.4,
    xgot_faced = 0, goals_conceded = 0
  )
  # p_active_other_league played recently in all_lineups; p_retired did not
  lu <- data.table::data.table(
    player_id = c("p_retired", "p_active_other_league"),
    position = c("Striker", "Striker"),
    match_date = as.Date(c("2022-12-31", "2025-06-01")),
    minutes_played = c(90, 90)
  )
  res <- compute_career_finishing_gsaa(
    xm, reference_date = as.Date("2025-06-30"), all_lineups = lu,
    inactivity_halflife_days = 365, inactivity_grace_days = 180
  )
  r_ret <- res$ratings[player_id == "p_retired", panna_finishing]
  r_act <- res$ratings[player_id == "p_active_other_league", panna_finishing]
  expect_gt(r_act, 0)
  expect_lt(r_ret, r_act * 0.35)
})


test_that("fit_career_rapm enforces exact telescoping identity and backwards compatibility", {
  skip_if_not_installed("glmnet")
  set.seed(123)
  pids <- c("gk1", "gk2", paste0("out", sprintf("%02d", 1:20)))
  dates <- seq(as.Date("2024-08-01"), by = "14 days", length.out = 12L)
  splints_l <- list(); players_l <- list(); xm_l <- list()
  for (k in seq_along(dates)) {
    mid <- paste0("m", k); sid <- paste0(mid, "_1")
    perm <- sample(pids[3:22])
    hp <- c("gk1", perm[1:10]); ap <- c("gk2", perm[11:20])
    splints_l[[k]] <- data.frame(
      splint_id = sid, match_id = mid, splint_num = 1L,
      start_minute = 0, end_minute = 90, duration = 90, avg_min = 45,
      npxg_home = 1.4 + stats::rnorm(1, 0, 0.2), npxg_away = 1.1 + stats::rnorm(1, 0, 0.2),
      gf_home = 1L, ga_home = 1L, red_home = 0L, red_away = 0L,
      n_players_home = 11L, n_players_away = 11L,
      league = "EPL", season_end_year = 2025L, stringsAsFactors = FALSE
    )
    players_l[[k]] <- data.frame(
      splint_id = sid, match_id = mid, player_id = c(hp, ap), player_name = c(hp, ap),
      is_home = c(rep(TRUE, 11L), rep(FALSE, 11L)),
      overlap_minutes = 90, share = 1, stringsAsFactors = FALSE
    )
    xm_l[[k]] <- data.table::data.table(
      player_id = c(hp, ap),
      match_id = mid,
      minutes = 90,
      shots = ifelse(c(hp, ap) == "out01", 5, ifelse(c(hp, ap) %in% c("gk1", "gk2"), 0, 1)),
      npgoals = ifelse(c(hp, ap) == "out01", 1.5, ifelse(c(hp, ap) %in% c("gk1", "gk2"), 0, 0.1)),
      npxg = ifelse(c(hp, ap) == "out01", 0.5, ifelse(c(hp, ap) %in% c("gk1", "gk2"), 0, 0.15)),
      xgot_faced = ifelse(c(hp, ap) %in% c("gk1", "gk2"), 1.6, 0),
      goals_conceded = ifelse(c(hp, ap) == "gk1", 0.6, ifelse(c(hp, ap) == "gk2", 2.4, 0))
    )
  }
  sd <- list(splints = do.call(rbind, splints_l), players = do.call(rbind, players_l))
  md <- data.frame(match_id = paste0("m", seq_along(dates)), match_date = dates, stringsAsFactors = FALSE)
  xm <- data.table::rbindlist(xm_l)
  lu <- data.frame(
    player_id = pids,
    position = c("Goalkeeper", "Goalkeeper", rep("Striker", 20L)),
    match_date = rep(max(dates), length(pids)),
    minutes_played = rep(90, length(pids)),
    stringsAsFactors = FALSE
  )
  off_p <- stats::setNames(rep(0, length(pids)), pids)
  def_p <- stats::setNames(rep(0, length(pids)), pids)

  # 1. Backwards compatibility: match_xmetrics = NULL -> finishing/gsaa == 0, panna == panna_xg
  r_pre <- fit_career_rapm(
    sd, md, offense_prior = off_p, defense_prior = def_p,
    halflife_days = 365, fixed_lambda = 0.05, all_lineups = lu
  )$ratings
  expect_true(all(c("panna_xg", "panna_xg_offense", "panna_xg_defense",
                    "panna_finishing", "panna_gsaa") %in% names(r_pre)))
  expect_equal(r_pre$panna_finishing, rep(0, nrow(r_pre)))
  expect_equal(r_pre$panna_gsaa, rep(0, nrow(r_pre)))
  expect_equal(r_pre$panna, r_pre$panna_xg, tolerance = 1e-12)

  # 2. Total Goal Impact with match_xmetrics
  fit_tot <- fit_career_rapm(
    sd, md, offense_prior = off_p, defense_prior = def_p,
    halflife_days = 365, fixed_lambda = 0.05, all_lineups = lu,
    match_xmetrics = xm
  )
  r_tot <- fit_tot$ratings
  # Exact telescoping identities to machine precision
  expect_equal(r_tot$panna_offense, r_tot$panna_xg_offense + r_tot$panna_finishing, tolerance = 1e-12)
  expect_equal(r_tot$panna_defense, r_tot$panna_xg_defense + r_tot$panna_gsaa, tolerance = 1e-12)
  expect_equal(r_tot$panna, r_tot$panna_xg + r_tot$panna_finishing + r_tot$panna_gsaa, tolerance = 1e-12)
  expect_equal(r_tot$panna, r_tot$panna_offense + r_tot$panna_defense, tolerance = 1e-12)
  # Pre-shot xRAPM components are strictly invariant to adding match_xmetrics
  m_cmp <- merge(r_pre[, .(player_id, xg0 = panna_xg)], r_tot[, .(player_id, xg1 = panna_xg)], by = "player_id")
  expect_equal(m_cmp$xg0, m_cmp$xg1, tolerance = 1e-12)
  # Elite finisher out01 gained offense, elite shot-stopper gk1 gained defense, poor gk2 lost defense
  expect_gt(r_tot[player_id == "out01", panna_finishing], 0.01)
  expect_equal(r_tot[player_id == "out01", panna_gsaa], 0)
  expect_gt(r_tot[player_id == "gk1", panna_gsaa], 0.02)
  expect_equal(r_tot[player_id == "gk1", panna_finishing], 0)
  expect_lt(r_tot[player_id == "gk2", panna_gsaa], -0.02)
  # Replacement row stays strictly 0 for finishing & GSAA
  if ("replacement" %in% r_tot$player_id) {
    expect_equal(r_tot[player_id == "replacement", panna_finishing], 0)
    expect_equal(r_tot[player_id == "replacement", panna_gsaa], 0)
  }
})
