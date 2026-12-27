# Dual-Track Football Live Win Probability tests (Track A neutral vs Track B full + red cards)

test_that("predict_live_wp_dual_track emits valid 3-way probabilities and exact xPts/WP identities", {
  grid <- data.table::CJ(
    score_diff = c(-2L, -1L, 0L, 1L, 2L),
    minute = c(1, 25, 45, 70, 88, 90),
    red_card_diff = c(-1L, 0L, 1L),
    is_home = c(0L, 1L)
  )
  grid[, `:=`(
    period_id = ifelse(minute <= 45, 1L, 2L),
    time_seconds = minute * 60,
    epv = rep_len(c(-0.04, 0, 0.08, 0.25), .N),
    pred_gd = rep_len(c(-1.0, 0, 0.8), .N)
  )]

  pr <- predict_live_wp_dual_track(default_live_wp_model(), grid)

  # Exact simplex sums == 1 on BOTH Track A and Track B
  expect_equal(pr$p_home_neutral + pr$p_draw_neutral + pr$p_away_neutral, rep(1, nrow(grid)), tolerance = 1e-12)
  expect_equal(pr$p_home_full + pr$p_draw_full + pr$p_away_full, rep(1, nrow(grid)), tolerance = 1e-12)
  expect_true(all(pr$p_home_neutral >= 0 & pr$p_draw_neutral >= 0 & pr$p_away_neutral >= 0))
  expect_true(all(pr$p_home_full >= 0 & pr$p_draw_full >= 0 & pr$p_away_full >= 0))

  # Exact expected points (3-1-0) and Win + 0.5*Draw WP identities
  expect_equal(pr$wp_home_neutral, pr$p_home_neutral + 0.5 * pr$p_draw_neutral, tolerance = 1e-12)
  expect_equal(pr$wp_home_full, pr$p_home_full + 0.5 * pr$p_draw_full, tolerance = 1e-12)
  expect_equal(pr$xpts_home_neutral, 3 * pr$p_home_neutral + pr$p_draw_neutral, tolerance = 1e-12)
  expect_equal(pr$xpts_away_neutral, 3 * pr$p_away_neutral + pr$p_draw_neutral, tolerance = 1e-12)
  expect_equal(pr$xpts_home_full, 3 * pr$p_home_full + pr$p_draw_full, tolerance = 1e-12)
  expect_equal(pr$xpts_away_full, 3 * pr$p_away_full + pr$p_draw_full, tolerance = 1e-12)

  # Possession-POV WP matches home frame for home rows and complement for away rows
  expect_equal(pr$wp_neutral, ifelse(grid$is_home == 1L, pr$wp_home_neutral, 1 - pr$wp_home_neutral), tolerance = 1e-12)
  expect_equal(pr$wp_full, ifelse(grid$is_home == 1L, pr$wp_home_full, 1 - pr$wp_home_full), tolerance = 1e-12)
})

test_that("Track A (wp_neutral) is 100% blind to pre-match team strength while Track B responds monotonically", {
  probe <- data.table::data.table(
    minute = 20, period_id = 1L, time_seconds = 1200,
    score_diff = 0L, red_card_diff = 0L, is_home = 1L, epv = 0,
    pred_gd = c(-1.5, -0.5, 0, 0.5, 1.5)
  )
  pr <- predict_live_wp_dual_track(default_live_wp_model(), probe)

  # Track A must be bit-identical across all pre-match strengths
  expect_equal(pr$wp_neutral, rep(pr$wp_neutral[1], 5L), tolerance = 0)
  expect_equal(pr$p_home_neutral, rep(pr$p_home_neutral[1], 5L), tolerance = 0)
  expect_equal(pr$p_draw_neutral, rep(pr$p_draw_neutral[1], 5L), tolerance = 0)

  # Track B must strictly increase with pred_gd
  expect_true(all(diff(pr$wp_full) > 0))
  expect_true(all(diff(pr$p_home_full) > 0))
  expect_true(all(diff(pr$p_away_full) < 0))
})

test_that("invert_prematch_3way_to_lambdas gives exact kickoff boundary coherence for Track B", {
  pre <- data.table::data.table(
    minute = 0, period_id = 1L, time_seconds = 0,
    score_diff = 0L, red_card_diff = 0L, is_home = 1L, epv = 0,
    pre_p_home = c(0.65, 0.44, 0.22, 0.35),
    pre_p_draw = c(0.21, 0.28, 0.26, 0.34),
    pre_p_away = c(0.14, 0.28, 0.52, 0.31)
  )
  # At t = 0 with gamma_time = 1 and stop_h2_min = 0 -> tau_eff = 1.0 exactly
  mdl <- default_live_wp_model(params = list(gamma_time = 1.0, stop_h2_min = 0.0, strength_shrink = 1.0))
  pr <- predict_live_wp_dual_track(mdl, pre)
  expect_equal(pr$p_home_full, pre$pre_p_home, tolerance = 1e-4)
  expect_equal(pr$p_draw_full, pre$pre_p_draw, tolerance = 1e-4)
  expect_equal(pr$p_away_full, pre$pre_p_away, tolerance = 1e-4)
})

test_that("Red cards, score diff, EPV threat, H1 stoppage, and 90+ damping behave monotonically", {
  mdl <- default_live_wp_model()

  # Red cards: rc_diff = -2, -1, 0, +1, +2 (more home reds -> strictly lower home WP)
  rc_probe <- data.table::data.table(
    minute = 30, period_id = 1L, time_seconds = 1800,
    score_diff = 0L, red_card_diff = c(-2L, -1L, 0L, 1L, 2L),
    is_home = 1L, epv = 0, pred_gd = 0
  )
  pr_rc <- predict_live_wp_dual_track(mdl, rc_probe, use_red_cards = TRUE)
  expect_true(all(diff(pr_rc$wp_home_full) < 0))
  expect_true(all(diff(pr_rc$wp_home_neutral) < 0))
  expect_gt(pr_rc$wp_home_full[3] - pr_rc$wp_home_full[4], 0.10) # 30' home red hurts >10pp

  # use_red_cards = FALSE cleanly disables red-card adjustment
  pr_norc <- predict_live_wp_dual_track(mdl, rc_probe, use_red_cards = FALSE)
  expect_equal(pr_norc$wp_home_full, rep(pr_norc$wp_home_full[3], 5L), tolerance = 1e-12)

  # EPV threat increases possessor WP and damps smoothly in 90+ stoppage time
  epv_probe <- data.table::data.table(
    period_id = 2L, time_seconds = c(5400, 5400, 5760, 5760),
    score_diff = 0L, red_card_diff = 0L, is_home = 1L,
    epv = c(0, 0.25, 0, 0.25), pred_gd = 0
  )
  pr_e <- predict_live_wp_dual_track(mdl, epv_probe)
  lift_90 <- pr_e$wp_full[2] - pr_e$wp_full[1]
  lift_96 <- pr_e$wp_full[4] - pr_e$wp_full[3]
  expect_gt(lift_90, 0)
  expect_lt(lift_96, lift_90)

  # H1 stoppage (period 1, 45+2' = 2820s) has MORE remaining time than H2 47:00 (period 2, 2820s)
  # so a 1-0 lead is slightly LESS safe at 45+2' H1 than at 47:00 H2
  h1_vs_h2 <- data.table::data.table(
    period_id = c(1L, 2L), time_seconds = c(2820, 2820),
    score_diff = 1L, red_card_diff = 0L, is_home = 1L, epv = 0, pred_gd = 0
  )
  pr_h <- predict_live_wp_dual_track(mdl, h1_vs_h2)
  expect_lt(pr_h$wp_home_full[1], pr_h$wp_home_full[2])
})

test_that("Luis Suarez handball / DOGSO red-card breakeven curve crosses cleanly from negative to positive", {
  mdl <- default_live_wp_model()
  be <- suarez_handball_breakeven(mdl, score_diff = 0L, pred_gd = 0, p_pen = 0.78, minutes = 1:90)
  be_min <- attr(be, "breakeven_minute")

  # Early game (15'): NEVER take the red card
  expect_lt(be[minute == 15, net_wp_gain], -0.05)
  expect_false(be[minute == 15, take_red_card])

  # Late game (85'): ALWAYS take the red card
  expect_gt(be[minute == 85, net_wp_gain], 0.02)
  expect_true(be[minute == 85, take_red_card])

  # Realistic breakeven crossing in the second half (between 45' and 82')
  expect_true(is.finite(be_min))
  expect_gt(be_min, 45)
  expect_lt(be_min, 82)

  # Monotonicity: taking the red card becomes monotonically more attractive as time runs out
  expect_true(all(diff(be$net_wp_gain) > -1e-6))

  # Extra-time 120' (Luis Suarez vs Ghana, 2010 World Cup): massive positive gain!
  be_et <- suarez_handball_breakeven(mdl, score_diff = 0L, pred_gd = 0, p_pen = 0.78, minutes = c(115, 120))
  expect_true(all(be_et$take_red_card))
  expect_gt(be_et[minute == 120, net_wp_gain], 0.08)
})

test_that("add_dual_track_wp conserves match totals (telescoping) on BOTH neutral and full tracks", {
  set.seed(123)
  dt <- data.table::data.table(
    match_id = "m1",
    action_id = 1:40,
    team_id = rep(c("H", "A"), length.out = 40),
    is_home = rep(c(1L, 0L), length.out = 40),
    period_id = c(rep(1L, 20), rep(2L, 20)),
    time_seconds = seq(120, 5340, length.out = 40),
    score_diff = c(rep(0L, 15), rep(1L, 25)),
    red_card_diff = c(rep(0L, 25), rep(1L, 15)),
    epv = stats::runif(40, -0.02, 0.06),
    pred_gd = 0.65,
    wp_label = ifelse(rep(c(1L, 0L), length.out = 40) == 1L, 1.0, 0.0) # Home won 1-0
  )

  out <- add_dual_track_wp(dt, default_live_wp_model(), centre = FALSE)
  expect_true(all(c("wp_neutral", "wpa_neutral", "wp_full", "wpa_full",
                    "p_home_neutral", "p_draw_neutral", "p_away_neutral",
                    "p_home_full", "p_draw_full", "p_away_full") %in% names(out)))

  # Exact telescoping conservation in home frame for BOTH Track A and Track B
  for (tr in c("neutral", "full")) {
    wpa_h <- data.table::fifelse(out$is_home == 1L, out[[paste0("wpa_", tr)]], -out[[paste0("wpa_", tr)]])
    open_h <- if (out$is_home[1] == 1L) out[[paste0("wp_", tr)]][1] else 1 - out[[paste0("wp_", tr)]][1]
    res_h <- 1.0
    expect_equal(sum(wpa_h), res_h - open_h, tolerance = 1e-9)
  }
  # Opening wp_full > opening wp_neutral since home has pred_gd = +0.65
  expect_gt(out$wp_home_full[1], out$wp_home_neutral[1])
})

test_that("fit_live_wp_params recovers red-card & team-strength signal on synthetic PBP", {
  set.seed(77)
  n_m <- 250L
  rows_list <- lapply(seq_len(n_m), function(i) {
    gd <- stats::rnorm(1, 0.25, 0.75)
    lh0 <- max(0.3, 1.35 + 0.5 * gd)
    la0 <- max(0.3, 1.35 - 0.5 * gd)
    rc <- sample(c(-1L, 0L, 1L), 1L, prob = c(0.12, 0.76, 0.12))
    rc_t <- if (rc != 0L) stats::runif(1, 0.2, 0.6) else 2.0

    # Simulate goals in [0, rc_t) and [rc_t, 1] with true red-card multipliers
    t1 <- min(1, rc_t); t2 <- 1 - t1
    hg1 <- stats::rpois(1, lh0 * t1); ag1 <- stats::rpois(1, la0 * t1)
    mh <- if (rc == 1L) exp(-0.40) else if (rc == -1L) exp(0.45) else 1
    ma <- if (rc == 1L) exp(0.45) else if (rc == -1L) exp(-0.40) else 1
    hg2 <- stats::rpois(1, lh0 * mh * t2); ag2 <- stats::rpois(1, la0 * ma * t2)

    hgt <- c(if (hg1 > 0) stats::runif(hg1, 0, t1), if (hg2 > 0) stats::runif(hg2, t1, 1))
    agt <- c(if (ag1 > 0) stats::runif(ag1, 0, t1), if (ag2 > 0) stats::runif(ag2, t1, 1))
    res_h <- if ((hg1 + hg2) > (ag1 + ag2)) "H" else if ((hg1 + hg2) < (ag1 + ag2)) "A" else "D"

    ts_frac <- c(0.1, 0.3, 0.55, 0.75, 0.9)
    sd_v <- vapply(ts_frac, function(s) sum(hgt < s) - sum(agt < s), numeric(1))
    rc_v <- ifelse(ts_frac >= rc_t, rc, 0L)
    data.table::data.table(
      match_id = sprintf("s%03d", i),
      team_id = "H", is_home = 1L,
      period_id = ifelse(ts_frac < 0.5, 1L, 2L),
      time_seconds = ts_frac * 5400,
      score_diff = sd_v, red_card_diff = rc_v,
      epv = 0, pre_lambda_home = lh0, pre_lambda_away = la0,
      result_home = res_h
    )
  })
  sim <- data.table::rbindlist(rows_list)
  fit_rc <- fit_live_wp_params(sim, use_red_cards = TRUE, fit_epv_scale = FALSE, maxit = 60L)
  fit_no <- fit_live_wp_params(sim, use_red_cards = FALSE, fit_epv_scale = FALSE, maxit = 60L)

  expect_s3_class(fit_rc, "panna_live_wp_dual_track")
  expect_lt(fit_rc$train_mlogloss_full, fit_rc$train_mlogloss_neutral)
  expect_lt(fit_rc$train_mlogloss_full, fit_no$train_mlogloss_full)
  expect_gt(fit_rc$params_full$beta_rc_att + fit_rc$params_full$beta_rc_def, 0.1)
})

test_that("structural WP team_agnostic zeroes pred_gd as well as elo_diff", {
  skip_if_not_installed("xgboost")
  set.seed(11)
  n_m <- 120L
  d <- data.table::rbindlist(lapply(seq_len(n_m), function(i) {
    gd <- stats::rnorm(1, 0, 0.8)
    hg <- stats::rpois(1, max(0.3, 1.3 + 0.5 * gd))
    ag <- stats::rpois(1, max(0.3, 1.3 - 0.5 * gd))
    res <- if (hg > ag) 1 else if (hg < ag) 0 else 0.5
    data.table::data.table(
      match_id = sprintf("m%03d", i), team_id = "H",
      time_seconds = seq(300, 5100, length.out = 20),
      period_id = c(rep(1L, 10), rep(2L, 10)),
      time_remaining = seq(0.95, 0.05, length.out = 20),
      score_diff = 0L, red_card_diff = 0L,
      is_second_half = c(rep(0L, 10), rep(1L, 10)),
      is_extra_time = 0L, is_home = 1L, epv = 0,
      elo_diff = gd * 200, pred_gd = gd, wp_label = res
    )
  }))
  m <- suppressMessages(train_wp_structural(d, nrounds = 25L, nfolds = 2L, extra_features = "pred_gd"))
  probe <- data.table::data.table(
    match_id = "p", team_id = "H", time_remaining = 0.5, score_diff = 0L,
    red_card_diff = 0L, is_second_half = 1L, is_extra_time = 0L, is_home = 1L,
    epv = 0, elo_diff = c(-300, 0, 300), pred_gd = c(-1.5, 0, 1.5)
  )
  ag <- predict_wp(m, probe, team_agnostic = TRUE)
  expect_equal(ag[1], ag[2], tolerance = 1e-12)
  expect_equal(ag[3], ag[2], tolerance = 1e-12)
})
