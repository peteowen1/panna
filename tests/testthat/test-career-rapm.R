test_that(".assert_career_panna_sign_convention aborts on a missing sign_convention column", {
  cp <- data.frame(player_id = "p1", panna_defense = 0.1)
  expect_error(
    .assert_career_panna_sign_convention(cp, "test caller"),
    "no.*sign_convention.*column"
  )
})

test_that(".assert_career_panna_sign_convention aborts on a mismatched tag", {
  cp <- data.frame(player_id = "p1", panna_defense = 0.1,
                    sign_convention = "defense_negative_good")
  expect_error(
    .assert_career_panna_sign_convention(cp, "test caller"),
    "tagged.*expected"
  )
})

test_that(".assert_career_panna_sign_convention passes on a correctly-tagged file", {
  cp <- data.frame(player_id = "p1", panna_defense = 0.1,
                    sign_convention = CAREER_PANNA_SIGN_CONVENTION)
  expect_true(.assert_career_panna_sign_convention(cp, "test caller"))
})

test_that("decay_prior_by_inactivity leaves active players untouched and decays retired players toward 0", {
  ref <- as.Date("2026-09-01")
  prior <- c(active = 0.12, offseason = 0.12, ret_1y = 0.12, ret_3y = 0.12,
             neg_ret = -0.08, unknown = 0.05)
  last_dates <- c(
    active    = as.Date("2026-08-25"),  # 7d inactive  (< 180d grace)
    offseason = as.Date("2026-03-10"),  # 175d inactive (< 180d grace)
    ret_1y    = as.Date("2025-03-05"),  # 545d = 180 + 365 -> exactly 0.5x
    ret_3y    = as.Date("2023-03-05"),  # 1276d = 180 + 1096 -> ~0.125x
    neg_ret   = as.Date("2025-03-05")   # negative prior also decays toward 0
  )

  dec <- decay_prior_by_inactivity(prior, last_dates, reference_date = ref,
                                   halflife_days = 365, grace_days = 180)
  expect_equal(unname(dec["active"]), 0.12, tolerance = 1e-12)
  expect_equal(unname(dec["offseason"]), 0.12, tolerance = 1e-12)
  expect_equal(unname(dec["ret_1y"]), 0.06, tolerance = 1e-4)
  expect_equal(unname(dec["ret_3y"]), 0.12 * 0.5^((as.numeric(ref - last_dates["ret_3y"]) - 180) / 365),
               tolerance = 1e-8)
  expect_lt(abs(dec["ret_3y"]), abs(dec["ret_1y"]))
  expect_equal(unname(dec["neg_ret"]), -0.04, tolerance = 1e-4)
  # Unmatched player_id is left untouched (factor = 1)
  expect_equal(unname(dec["unknown"]), 0.05, tolerance = 1e-12)
  # Disabling decay via NULL or Inf returns prior unchanged
  expect_identical(decay_prior_by_inactivity(prior, last_dates, ref, halflife_days = NULL), prior)
  expect_identical(decay_prior_by_inactivity(prior, last_dates, ref, halflife_days = Inf), prior)
})

test_that(".compute_player_last_match_date computes exact last dates and respects reference_date cap", {
  sd <- list(
    splints = data.frame(splint_id = c("s1", "s2", "s3"),
                         match_id = c("m1", "m2", "m3"), stringsAsFactors = FALSE),
    players = data.frame(splint_id = c("s1", "s2", "s3"),
                         player_id = c("p_old", "p_cur", "p_cur"), stringsAsFactors = FALSE)
  )
  md <- data.frame(
    match_id = c("m1", "m2", "m3"),
    match_date = as.Date(c("2022-05-01", "2026-08-01", "2027-01-15")),
    stringsAsFactors = FALSE
  )
  sk <- list(offense_spm_ratings = data.frame(
    player_id = c("p_old", "p_fallback"),
    offense_spm = c(0.1, 0.05),
    last_date = as.Date(c("2023-01-01", "2021-06-30")),
    stringsAsFactors = FALSE
  ))

  got <- .compute_player_last_match_date(sd, md, reference_date = as.Date("2026-09-01"),
                                         skill_spm = sk)
  # p_old uses exact splint date (not overridden by fallback)
  expect_equal(unname(got["p_old"]), as.Date("2022-05-01"))
  # p_cur caps at reference_date (ignores future 2027-01-15 match m3)
  expect_equal(unname(got["p_cur"]), as.Date("2026-08-01"))
  # p_fallback absent from splints picks up skill_spm last_date
  expect_equal(unname(got["p_fallback"]), as.Date("2021-06-30"))
})

test_that("fit_career_rapm decays frozen priors for retired players toward 0", {
  # Synthetic two-era league: 22 players in 2021 (retired) and 22 players in
  # 2026 (active), playing 6 matches per era so everyone clears min_minutes.
  # Give one retired player (r1) and one active player (a1) the exact same high
  # prior (+0.20 off, +0.10 def). With prior inactivity decay enabled, r1 must
  # decay cleanly toward 0 while a1 stays strongly positive.
  set.seed(101)
  make_era <- function(prefix, match_ids, dates, season_yr) {
    pids <- paste0(prefix, sprintf("%02d", 1:22))
    splints_l <- list()
    players_l <- list()
    for (k in seq_along(match_ids)) {
      mid <- match_ids[k]
      sid <- paste0(mid, "_1")
      perm <- sample(pids)
      home_p <- perm[1:11]
      away_p <- perm[12:22]
      splints_l[[k]] <- data.frame(
        splint_id = sid, match_id = mid, splint_num = 1L,
        start_minute = 0, end_minute = 90, duration = 90, avg_min = 45,
        npxg_home = 1.2 + stats::rnorm(1, 0, 0.1),
        npxg_away = 1.2 + stats::rnorm(1, 0, 0.1),
        gf_home = 1L, ga_home = 1L, red_home = 0L, red_away = 0L,
        n_players_home = 11L, n_players_away = 11L,
        league = "EPL", season_end_year = season_yr,
        stringsAsFactors = FALSE
      )
      players_l[[k]] <- data.frame(
        splint_id = sid, match_id = mid,
        player_id = c(home_p, away_p),
        player_name = c(home_p, away_p),
        is_home = c(rep(TRUE, 11L), rep(FALSE, 11L)),
        overlap_minutes = 90, share = 1,
        stringsAsFactors = FALSE
      )
    }
    list(splints = do.call(rbind, splints_l),
         players = do.call(rbind, players_l),
         dates = data.frame(match_id = match_ids, match_date = dates,
                            stringsAsFactors = FALSE))
  }

  era_old <- make_era("r", paste0("m_old_", 1:8),
                      seq(as.Date("2021-01-01"), by = "14 days", length.out = 8), 2021L)
  era_new <- make_era("a", paste0("m_new_", 1:8),
                      seq(as.Date("2026-05-01"), by = "14 days", length.out = 8), 2026L)
  sd <- list(splints = rbind(era_old$splints, era_new$splints),
             players = rbind(era_old$players, era_new$players))
  md <- rbind(era_old$dates, era_new$dates)

  all_pids <- c(paste0("r", sprintf("%02d", 1:22)), paste0("a", sprintf("%02d", 1:22)))
  off_p <- stats::setNames(rep(0, length(all_pids)), all_pids)
  def_p <- stats::setNames(rep(0, length(all_pids)), all_pids)
  off_p[c("r01", "a01")] <- 0.20
  def_p[c("r01", "a01")] <- -0.10  # raw scale: negative = good defense

  res_frozen <- fit_career_rapm(
    sd, md, offense_prior = off_p, defense_prior = def_p,
    halflife_days = 365, min_minutes = 200, fixed_lambda = 0.05,
    prior_halflife_days = Inf
  )
  res_decayed <- fit_career_rapm(
    sd, md, offense_prior = off_p, defense_prior = def_p,
    halflife_days = 365, min_minutes = 200, fixed_lambda = 0.05,
    prior_halflife_days = 365, prior_grace_days = 180
  )

  r_f <- res_frozen$ratings
  r_d <- res_decayed$ratings
  # Frozen prior pinned retired r01 near +0.30; decayed prior pulls r01 near 0
  expect_gt(r_f[player_id == "r01", panna], 0.20)
  expect_lt(r_d[player_id == "r01", panna], 0.05)
  # Active a01 is virtually unchanged between frozen and decayed
  expect_equal(r_d[player_id == "a01", panna], r_f[player_id == "a01", panna],
               tolerance = 0.01)
  expect_gt(r_d[player_id == "a01", panna], 0.20)
})

test_that("apply_age_drift adjusts post-32 ratings and leaves <=32 and NA-DOB players untouched", {
  ref <- as.Date("2026-09-01")
  ratings <- data.table::data.table(
    player_id = c("young", "prime32", "vet37", "missing_dob"),
    panna_offense = c(0.15, 0.15, 0.15, 0.15),
    panna_defense = c(0.05, 0.05, 0.05, 0.05),
    panna = c(0.20, 0.20, 0.20, 0.20)
  )
  dob <- data.frame(
    player_id = c("young", "prime32", "vet37", "missing_dob"),
    dob = as.Date(c("2002-01-01", "1994-09-02", "1989-09-01", NA)),
    stringsAsFactors = FALSE
  )

  adj <- apply_age_drift(ratings, dob = dob, reference_date = ref)
  # Under 32, right at <=32, and missing DOB are untouched
  expect_equal(adj[player_id == "young", panna], 0.20, tolerance = 1e-12)
  expect_equal(adj[player_id == "prime32", panna], 0.20, tolerance = 1e-12)
  expect_equal(adj[player_id == "missing_dob", panna], 0.20, tolerance = 1e-12)
  # Age 37 (5 years past 32) receives exact O/D drift and panna == off + def
  expect_equal(adj[player_id == "vet37", panna_offense], 0.15 - 0.00177 * 5, tolerance = 1e-4)
  expect_equal(adj[player_id == "vet37", panna_defense], 0.05 - 0.00070 * 5, tolerance = 1e-4)
  expect_equal(adj[player_id == "vet37", panna],
               adj[player_id == "vet37", panna_offense + panna_defense], tolerance = 1e-12)
})


test_that("football_age_curve and football_age_delta match OOS concave calibration and handle NA gracefully", {
  # Peak at 25.6 achieves curve maximum (0)
  expect_equal(football_age_curve(25.6), 0, tolerance = 1e-12)
  # Check exact OOS bake-off deltas (football_results.json, rounded to 4 d.p.)
  expect_equal(round(football_age_delta(25.6, 20.0), 4), 0.0304)
  expect_equal(round(football_age_delta(33.0, 25.6), 4), -0.0228)
  expect_equal(round(football_age_delta(36.0, 25.6), 4), -0.0449)
  expect_equal(round(football_age_delta(40.0, 25.6), 4), -0.0862)

  # Young rising player (18 -> 19) improves; aging veteran (38 -> 39) declines
  expect_gt(football_age_delta(19.0, 18.0), 0)
  expect_lt(football_age_delta(39.0, 38.0), 0)
  # Aging accelerates with age (strict concavity)
  expect_lt(football_age_delta(40.0, 39.0), football_age_delta(31.0, 30.0))

  # Graceful 0 fallback when either age is missing/non-finite
  expect_identical(football_age_delta(c(NA, 30, NaN), c(29, NA, 28)), c(0, 0, 0))
  expect_true(is.na(football_age_curve(NA_real_)))
})


test_that("apply_concave_age_delta applies additive delta, preserves off+def identity, and falls back to 0 on missing DOB", {
  ref <- as.Date("2026-09-01")
  ratings <- data.table::data.table(
    player_id = c("yamal", "peak", "vet", "no_dob", "no_last"),
    panna_offense = rep(0.12, 5),
    panna_defense = rep(0.06, 5),
    panna = rep(0.18, 5)
  )
  dob <- data.frame(
    player_id = c("yamal", "peak", "vet", "no_dob", "no_last"),
    dob = as.Date(c("2007-07-13", "2001-01-25", "1986-09-01", NA, "1986-09-01")),
    stringsAsFactors = FALSE
  )
  last_dates <- c(
    yamal = as.Date("2025-09-01"),
    peak  = as.Date("2025-09-01"),
    vet   = as.Date("2025-09-01"),
    no_dob = as.Date("2025-09-01")
    # no_last omitted -> NA last date -> 0 delta
  )

  orig <- data.table::copy(ratings)
  adj <- apply_concave_age_delta(
    ratings, dob = dob, last_dates = last_dates,
    reference_date = ref, add_delta_col = TRUE
  )
  # Input not mutated
  expect_identical(ratings, orig)
  # Identity panna == panna_offense + panna_defense preserved everywhere
  expect_equal(adj$panna, adj$panna_offense + adj$panna_defense, tolerance = 1e-12)
  # Young player improves, veteran declines, missing DOB / last date untouched
  expect_gt(adj[player_id == "yamal", age_delta], 0)
  expect_lt(adj[player_id == "vet", age_delta], 0)
  expect_equal(adj[player_id == "no_dob", age_delta], 0, tolerance = 1e-12)
  expect_equal(adj[player_id == "no_last", age_delta], 0, tolerance = 1e-12)
  expect_equal(adj[player_id == "no_dob", panna], 0.18, tolerance = 1e-12)
})


test_that("project_player_rating_asof implements exact M7b_BayesPrior_Age with cross-league lineup hygiene", {
  as_of <- as.Date("2025-05-01")
  # Two players with identical strong historical game logs ending 300d before as_of:
  # - p_injured: truly inactive for 300d
  # - p_transfer: moved to another league and played 10d before as_of in all_lineups
  # - p_old_inj: 41yo player truly inactive for 300d
  # - p_nodob: missing DOB, truly inactive for 300d
  dates_hist <- seq(as.Date("2023-08-01"), as.Date("2024-07-05"), by = "14 days")
  n_g <- length(dates_hist)
  make_gl <- function(pid, val = 0.22) {
    data.table::data.table(
      player_id = pid,
      player_name = pid,
      match_id = paste0(pid, "_", seq_len(n_g)),
      match_date = dates_hist,
      total_minutes = 90,
      piero_univ_p90 = val
    )
  }
  gl <- data.table::rbindlist(list(
    make_gl("p_injured", 0.22),
    make_gl("p_transfer", 0.22),
    make_gl("p_old_inj", 0.22),
    make_gl("p_nodob", 0.22),
    # Future match after as_of must be ignored (strict causality)
    data.table::data.table(
      player_id = "p_injured", player_name = "p_injured",
      match_id = "future_1", match_date = as_of + 5L,
      total_minutes = 90, piero_univ_p90 = -5.0
    )
  ))
  dob <- data.frame(
    player_id = c("p_injured", "p_transfer", "p_old_inj", "p_nodob"),
    dob = as.Date(c("1994-05-01", "1994-05-01", "1984-01-01", NA)),
    stringsAsFactors = FALSE
  )
  all_lineups <- data.table::data.table(
    player_id = c("p_transfer", "p_injured"),
    match_date = c(as_of - 10L, as_of + 10L), # second row is future -> must be ignored
    minutes_played = c(90, 90)
  )

  res <- project_player_rating_asof(
    gl, as_of = as_of, dob = dob, all_lineups = all_lineups
  )
  r_inj <- res[player_id == "p_injured"]
  r_trn <- res[player_id == "p_transfer"]
  r_old <- res[player_id == "p_old_inj"]
  r_nd  <- res[player_id == "p_nodob"]

  # Cross-league transfer gap hygiene: p_transfer has 10d inactivity, not 300d
  expect_equal(r_trn$days_inactive, 10)
  expect_equal(r_inj$days_inactive, as.numeric(as_of - max(dates_hist)))
  expect_gt(r_trn$wt_games, r_inj$wt_games)
  expect_gt(r_trn$rating, r_inj$rating)

  # Older injured veteran drops MORE than prime injured star via additive age delta
  expect_lt(r_old$age_delta, r_inj$age_delta)
  expect_lt(r_old$rating, r_inj$rating)

  # Missing DOB gracefully gets age_delta = 0 and rating == rating_m1
  expect_equal(r_nd$age_delta, 0, tolerance = 1e-12)
  expect_equal(r_nd$rating, r_nd$rating_m1, tolerance = 1e-12)

  # Exact additive M7b identity: rating == rating_m1 + age_delta
  expect_equal(res$rating, res$rating_m1 + res$age_delta, tolerance = 1e-12)

  # Hand-verify M1 Bayesian decay math for p_injured
  w_to_last <- exp(-as.numeric(max(dates_hist) - dates_hist) / FOOTBALL_M7B_DECAY_DAYS)
  dec_eff <- exp(-r_inj$days_inactive / FOOTBALL_M7B_DECAY_DAYS)
  S_eff <- sum(w_to_last * 0.22) * dec_eff
  W_eff <- sum(w_to_last) * dec_eff
  expected_m1 <- (S_eff + FOOTBALL_M7B_PRIOR_GAMES * FOOTBALL_M7B_MU_REPL) /
    (W_eff + FOOTBALL_M7B_PRIOR_GAMES)
  expect_equal(r_inj$rating_m1, expected_m1, tolerance = 1e-10)
})


test_that("Unbiased EMA-Lag adjusts active veterans down, active 20yo up, collapses to gap on 1 match, and preserves all identities", {
  as_of <- as.Date("2026-05-01")
  # Weekly appearances for 4 years (200 matches ending 7 days before as_of)
  weekly_dates <- seq(as_of - 7L - 7L * 199L, as_of - 7L, by = "7 days")
  make_weekly <- function(pid, val = 0.15) {
    data.table::data.table(
      player_id = pid,
      player_name = pid,
      match_id = paste0(pid, "_", seq_along(weekly_dates)),
      match_date = weekly_dates,
      total_minutes = 90,
      piero_univ_p90 = val
    )
  }
  gl <- data.table::rbindlist(list(
    make_weekly("vet38"),
    make_weekly("young20"),
    make_weekly("nodob"),
    # Single-match player: EMA-Lag must equal gap-only identically
    data.table::data.table(
      player_id = "one_game", player_name = "one_game",
      match_id = "og_1", match_date = as_of - 200L,
      total_minutes = 90, piero_univ_p90 = 0.15
    )
  ))
  dob <- data.frame(
    player_id = c("vet38", "young20", "nodob", "one_game"),
    dob = as.Date(c("1988-05-01", "2006-05-01", NA, "1988-05-01")),
    stringsAsFactors = FALSE
  )

  res_lag <- project_player_rating_asof(gl, as_of = as_of, dob = dob, age_mode = "ema_lag")
  res_gap <- project_player_rating_asof(gl, as_of = as_of, dob = dob, age_mode = "gap")

  # Hand-verify exact Unbiased EMA-Lag formula for active 38yo & active 20yo
  w_ref <- exp(-as.numeric(max(weekly_dates) - weekly_dates) / FOOTBALL_M7B_DECAY_DAYS)
  age_v38_i <- as.numeric(weekly_dates - as.Date("1988-05-01")) / 365.25
  age_y20_i <- as.numeric(weekly_dates - as.Date("2006-05-01")) / 365.25
  expected_delta_v38 <- football_age_curve(as.numeric(as_of - as.Date("1988-05-01")) / 365.25) -
    sum(w_ref * football_age_curve(age_v38_i)) / sum(w_ref)
  expected_delta_y20 <- football_age_curve(as.numeric(as_of - as.Date("2006-05-01")) / 365.25) -
    sum(w_ref * football_age_curve(age_y20_i)) / sum(w_ref)

  v38_lag <- res_lag[player_id == "vet38"]
  v38_gap <- res_gap[player_id == "vet38"]
  y20_lag <- res_lag[player_id == "young20"]
  y20_gap <- res_gap[player_id == "young20"]

  expect_equal(v38_lag$age_delta, expected_delta_v38, tolerance = 1e-10)
  expect_equal(y20_lag$age_delta, expected_delta_y20, tolerance = 1e-10)
  # Active 38yo playing weekly gets material negative EMA-Lag (~-0.015), >> gap-only (~-0.0002)
  expect_lt(v38_lag$age_delta, -0.010)
  expect_lt(v38_lag$age_delta, v38_gap$age_delta - 0.010)
  expect_gt(v38_lag$age_as_of - v38_lag$age_bar_ema, 1.0)
  # Active 20yo playing weekly gets positive upward maturation EMA-Lag, >> gap-only
  expect_gt(y20_lag$age_delta, 0.010)
  expect_gt(y20_lag$age_delta, y20_gap$age_delta + 0.010)
  # Single-match player collapses identically to gap-only
  expect_equal(res_lag[player_id == "one_game", age_delta],
               res_gap[player_id == "one_game", age_delta], tolerance = 1e-12)
  # Missing DOB gracefully gets 0 delta
  expect_equal(res_lag[player_id == "nodob", age_delta], 0, tolerance = 1e-12)
  # Zero double-penalty: exact additive identity rating == rating_m1 + age_delta
  expect_equal(res_lag$rating, res_lag$rating_m1 + res_lag$age_delta, tolerance = 1e-12)

  # apply_concave_age_delta with match_history + graceful gap fallback + SPMR identity
  spmr_tbl <- data.table::data.table(
    player_id = c("vet38", "young20", "gap_only", "nodob"),
    ospmr = rep(0.10, 4),
    dspmr = rep(0.05, 4),
    spmr = rep(0.15, 4)
  )
  dob2 <- data.frame(
    player_id = c("vet38", "young20", "gap_only", "nodob"),
    dob = as.Date(c("1988-05-01", "2006-05-01", "1988-05-01", NA)),
    stringsAsFactors = FALSE
  )
  last_d <- c(vet38 = as_of - 7L, young20 = as_of - 7L,
              gap_only = as_of - 365L, nodob = as_of - 7L)
  adj_spmr <- apply_concave_age_delta(
    spmr_tbl, dob = dob2, last_dates = last_d, reference_date = as_of,
    match_history = gl, add_delta_col = TRUE
  )
  expect_equal(adj_spmr[player_id == "vet38", age_delta], expected_delta_v38, tolerance = 1e-10)
  expect_equal(adj_spmr[player_id == "young20", age_delta], expected_delta_y20, tolerance = 1e-10)
  # gap_only absent from match_history falls back cleanly to gap-only delta
  expect_equal(
    adj_spmr[player_id == "gap_only", age_delta],
    football_age_delta(as.numeric(as_of - as.Date("1988-05-01")) / 365.25,
                       as.numeric((as_of - 365L) - as.Date("1988-05-01")) / 365.25),
    tolerance = 1e-10
  )
  expect_equal(adj_spmr[player_id == "nodob", age_delta], 0, tolerance = 1e-12)
  # Exact SPMR identity: spmr == ospmr + dspmr
  expect_equal(adj_spmr$spmr, adj_spmr$ospmr + adj_spmr$dspmr, tolerance = 1e-12)
})


test_that("fit_career_rapm supports Unbiased EMA-Lag age curve and preserves panna == off + def", {
  set.seed(202)
  pids <- sprintf("p%02d", 1:22)
  dates <- seq(as.Date("2022-09-01"), as.Date("2026-04-24"), by = "30 days")
  splints_l <- vector("list", length(dates))
  players_l <- vector("list", length(dates))
  for (k in seq_along(dates)) {
    mid <- sprintf("m_%02d", k)
    sid <- paste0(mid, "_1")
    perm <- sample(pids)
    splints_l[[k]] <- data.frame(
      splint_id = sid, match_id = mid, splint_num = 1L,
      start_minute = 0, end_minute = 90, duration = 90, avg_min = 45,
      npxg_home = 1.1 + stats::rnorm(1, 0, 0.15), npxg_away = 1.1 + stats::rnorm(1, 0, 0.15), gf_home = 1L, ga_home = 1L,
      red_home = 0L, red_away = 0L, n_players_home = 11L, n_players_away = 11L,
      league = "EPL", season_end_year = as.integer(format(dates[k], "%Y")),
      stringsAsFactors = FALSE
    )
    players_l[[k]] <- data.frame(
      splint_id = sid, match_id = mid,
      player_id = perm, player_name = perm,
      is_home = c(rep(TRUE, 11L), rep(FALSE, 11L)),
      overlap_minutes = 90, share = 1, stringsAsFactors = FALSE
    )
  }
  sd <- list(splints = do.call(rbind, splints_l), players = do.call(rbind, players_l))
  md <- data.frame(match_id = sprintf("m_%02d", seq_along(dates)), match_date = dates,
                   stringsAsFactors = FALSE)
  off_p <- stats::setNames(rep(0, 22), pids)
  def_p <- stats::setNames(rep(0, 22), pids)
  dob <- data.frame(
    player_id = c("p01", "p02", "p03"),
    dob = as.Date(c("1988-05-01", "2006-05-01", NA)),
    stringsAsFactors = FALSE
  )
  ref <- as.Date("2026-05-01")
  r_base <- fit_career_rapm(sd, md, offense_prior = off_p, defense_prior = def_p,
                            halflife_days = 365, reference_date = ref,
                            fixed_lambda = 0.05, apply_age_curve = FALSE)$ratings
  r_lag  <- fit_career_rapm(sd, md, offense_prior = off_p, defense_prior = def_p,
                            halflife_days = 365, reference_date = ref,
                            fixed_lambda = 0.05, dob = dob,
                            apply_age_curve = TRUE, age_mode = "ema_lag")$ratings
  r_gap  <- fit_career_rapm(sd, md, offense_prior = off_p, defense_prior = def_p,
                            halflife_days = 365, reference_date = ref,
                            fixed_lambda = 0.05, dob = dob,
                            apply_age_curve = TRUE, age_mode = "gap")$ratings

  # Active 38yo (p01) drops more under EMA-Lag than gap-only; active 20yo (p02) rises more
  expect_lt(r_lag[player_id == "p01", panna] - r_base[player_id == "p01", panna], -0.008)
  expect_lt(r_lag[player_id == "p01", panna], r_gap[player_id == "p01", panna])
  expect_gt(r_lag[player_id == "p02", panna] - r_base[player_id == "p02", panna], 0.008)
  expect_gt(r_lag[player_id == "p02", panna], r_gap[player_id == "p02", panna])
  # Missing DOB (p03) untouched
  expect_equal(r_lag[player_id == "p03", panna], r_base[player_id == "p03", panna], tolerance = 1e-12)
  # Exact identity panna == panna_offense + panna_defense
  expect_equal(r_lag$panna, r_lag$panna_offense + r_lag$panna_defense, tolerance = 1e-12)
})
