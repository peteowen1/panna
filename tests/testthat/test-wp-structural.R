# Structural (home-frame) WP model, panna#273.

# Synthetic matches: the home side wins more when it leads, when it is stronger,
# and (deliberately) NOT because it has the ball.
wps_fx <- function(n_match = 300L, rows = 60L, seed = 1L) {
  set.seed(seed)
  rbindlist <- data.table::rbindlist
  rbindlist(lapply(seq_len(n_match), function(i) {
    elo <- stats::rnorm(1, 0, 150)
    hg <- stats::rpois(1, 1.5 * exp(elo / 600)); ag <- stats::rpois(1, 1.2 * exp(-elo / 600))
    t <- sort(stats::runif(rows))
    # goals land at random times; score_diff is the home margin so far
    hgt <- sort(stats::runif(hg)); agt <- sort(stats::runif(ag))
    sd <- vapply(t, function(s) sum(hgt < s) - sum(agt < s), numeric(1))
    is_home <- stats::rbinom(rows, 1, 0.5)
    res <- if (hg > ag) 1 else if (hg < ag) 0 else 0.5
    data.table::data.table(
      match_id = sprintf("m%03d", i), team_id = ifelse(is_home == 1L, "H", "A"),
      time_seconds = t * 5400, period_id = ifelse(t < 0.5, 1L, 2L),
      time_remaining = 1 - t, score_diff = sd, red_card_diff = 0L,
      is_second_half = as.integer(t >= 0.5), is_extra_time = 0L, is_home = is_home,
      epv = stats::runif(rows, -0.02, 0.05), elo_diff = elo,
      wp_label = ifelse(is_home == 1L, res, 1 - res))
  }))
}

test_that("add_wp_match_elo joins pre-match Elo, reports and drops uncovered matches", {
  wf <- data.table::data.table(match_id = c("a", "a", "b", "c"), x = 1:4)
  me <- data.frame(match_id = c("a", "b"), home_elo = c(1600, 1500), away_elo = c(1500, 1550))
  out <- add_wp_match_elo(wf, me, min_coverage = 0.5)
  expect_equal(out$elo_diff, c(100, 100, -50))
  expect_error(add_wp_match_elo(wf, me, min_coverage = 0.9), "covers only")
  kept <- add_wp_match_elo(wf, me, min_coverage = 0.5, drop_missing = FALSE)
  expect_true(is.na(kept$elo_diff[4]))
})

test_that("train/predict: possession POV, monotone in lead and strength, agnostic sets the gap to 0", {
  skip_if_not_installed("xgboost")
  d <- wps_fx()
  m <- suppressMessages(train_wp_structural(d, use_possession = FALSE, nrounds = 60L, nfolds = 3L))
  expect_s3_class(m, "panna_wp_structural")
  expect_false("home_has_ball" %in% m$feature_names)
  probe <- data.table::data.table(match_id = "p", team_id = "H", time_remaining = 0.3,
                                  score_diff = c(-1, 0, 1, 0, 0), red_card_diff = 0L,
                                  is_second_half = 1L, is_extra_time = 0L, is_home = 1L,
                                  epv = 0, elo_diff = c(0, 0, 0, -300, 300))
  p <- predict_wp(m, probe)
  expect_true(p[1] <= p[2] && p[2] <= p[3])          # more home goals, never lower
  expect_true(p[4] <= p[2] && p[2] <= p[5])          # stronger home side, never lower
  # Same state seen from the away side is the complement (no possession input).
  away <- data.table::copy(probe)[, `:=`(is_home = 0L, team_id = "A")]
  expect_equal(predict_wp(m, away), 1 - p, tolerance = 1e-6)
  # Team-agnostic: the Elo gap is ignored.
  ag <- predict_wp(m, probe, team_agnostic = TRUE)
  expect_equal(ag[4], ag[2], tolerance = 1e-6); expect_equal(ag[5], ag[2], tolerance = 1e-6)
  expect_true(isTRUE(formals(train_wp_structural)$use_possession))   # SEP is the default
  # Threat: more epv for the possessor never lowers its win chance.
  thr <- data.table::copy(probe[2])[rep(1, 3)][, epv := c(-0.1, 0, 0.3)]
  pt <- predict_wp(m, thr)
  expect_true(pt[1] <= pt[2] && pt[2] <= pt[3])
})

test_that("a home red card lowers the home win chance (panna#511: red_home = home reds - away reds)", {
  skip_if_not_installed("xgboost")
  # Second-half red cards that really cost the carded side: a red for home (red_card_diff
  # +1) makes an away win likely, a red for away (-1) a home win.
  set.seed(7)
  d <- wps_fx(n_match = 400L)
  red <- data.table::data.table(match_id = unique(d$match_id))[
    , red := sample(c(-1L, 0L, 1L), .N, replace = TRUE, prob = c(0.25, 0.5, 0.25))]
  d <- red[d, on = "match_id"]
  d[, red_card_diff := data.table::fifelse(is_second_half == 1L, red, 0L)]
  res_h <- d[, .(r = data.table::fifelse(red[1] == 1L, 0, data.table::fifelse(red[1] == -1L, 1,
              data.table::fifelse(is_home[1] == 1L, wp_label[1], 1 - wp_label[1])))), by = match_id]
  d <- res_h[d, on = "match_id"][, wp_label := data.table::fifelse(is_home == 1L, r, 1 - r)][, c("r", "red") := NULL]
  m <- suppressMessages(train_wp_structural(d, use_possession = FALSE, nrounds = 60L, nfolds = 3L))
  probe <- data.table::data.table(match_id = "p", team_id = "H", time_remaining = 0.3,
                                  score_diff = 0, red_card_diff = c(-1L, 0L, 1L),
                                  is_second_half = 1L, is_extra_time = 0L, is_home = 1L,
                                  epv = 0, elo_diff = 0)
  p <- predict_wp(m, probe)
  expect_true(p[1] >= p[2] && p[2] >= p[3])   # never rises with more home reds
  expect_gt(p[1] - p[3], 0.1)                 # and the model actually uses the feature
})

test_that("use_possession adds home_has_ball; a published-style model refuses team_agnostic", {
  skip_if_not_installed("xgboost")
  d <- wps_fx(n_match = 120L)
  m <- suppressMessages(train_wp_structural(d, use_possession = TRUE, nrounds = 30L, nfolds = 3L))
  expect_true("home_has_ball" %in% m$feature_names)
  expect_length(predict_wp(m, d[1:5]), 5L)
  expect_error(predict_wp(list(type = NULL, feature_names = "x"), d[1:2], team_agnostic = TRUE),
               "structural")
})

test_that("extra_features are stored, used at prediction, NA-tolerant, and required", {
  skip_if_not_installed("xgboost")
  d <- wps_fx(n_match = 100L)
  d[, stoppage_min := pmax(0, time_seconds - 5400) / 60 + ifelse(seq_len(.N) %% 7 == 0, NA, 0)]
  m <- suppressMessages(train_wp_structural(d, nrounds = 20L, nfolds = 2L, extra_features = "stoppage_min"))
  expect_identical(m$extra_features, "stoppage_min")
  expect_true("stoppage_min" %in% m$feature_names)
  expect_length(predict_wp(m, d[1:10]), 10L)
  expect_error(predict_wp(m, d[, !"stoppage_min"]), "stoppage_min")
  expect_error(train_wp_structural(d, extra_features = "elo_diff"), "repeats")
})

test_that("add_wp_xi_strength uses the snapshot before match day, x11 mean, NA under min_rated", {
  wf <- data.table::data.table(match_id = c("m1", "m1", "m2", "m2"), team_id = c("H", "A", "H", "A"),
                               is_home = c(1L, 0L, 1L, 0L))
  lu <- data.table::rbindlist(list(
    data.table::data.table(match_id = "m1", team_id = "H", player_id = paste0("h", 1:11), match_date = "2026-03-01", is_starter = TRUE),
    data.table::data.table(match_id = "m1", team_id = "A", player_id = paste0("a", 1:11), match_date = "2026-03-01", is_starter = TRUE),
    data.table::data.table(match_id = "m2", team_id = "H", player_id = paste0("h", 1:11), match_date = "2026-01-15", is_starter = TRUE),
    data.table::data.table(match_id = "m2", team_id = "A", player_id = paste0("a", 1:11), match_date = "2026-01-15", is_starter = TRUE),
    data.table::data.table(match_id = "m1", team_id = "H", player_id = "sub1", match_date = "2026-03-01", is_starter = FALSE)))
  rt <- data.table::rbindlist(list(
    data.table::data.table(player_id = paste0("h", 1:11), ref_date = as.Date("2026-02-01"), panna = 0.10),
    data.table::data.table(player_id = paste0("h", 1:11), ref_date = as.Date("2026-03-01"), panna = 9),   # match day: never used
    data.table::data.table(player_id = paste0("a", 1:10), ref_date = as.Date("2026-02-01"), panna = -0.05),
    data.table::data.table(player_id = "sub1", ref_date = as.Date("2026-02-01"), panna = 5)))
  out <- suppressMessages(add_wp_xi_strength(wf, lu, rt))
  # m1: home 11 x 0.10 = 1.1; away 10 rated x -0.05 -> 11 x mean = -0.55; diff 1.65
  expect_equal(out[match_id == "m1", unique(xi_diff)], 1.65, tolerance = 1e-12)
  # m2 (2026-01-15): no snapshot on or before 2026-01-14 -> NA, not 0
  expect_true(all(is.na(out[match_id == "m2", xi_diff])))
  out9 <- suppressMessages(add_wp_xi_strength(wf, lu, rt, min_rated = 11L))
  expect_true(all(is.na(out9[match_id == "m1", xi_diff])))   # away has only 10 rated
  # A repeated (player_id, ref_date) row must not double-count a starter (panna#484).
  # The repeats carry a DIFFERENT value, so a double-counted starter would move the mean;
  # identical repeats leave the mean unchanged and the test would pass without the fix.
  # unique() keeps the first row, i.e. the original value.
  dups <- rt[player_id %in% c("h1", "a1") & ref_date == as.Date("2026-02-01")][, panna := 100]
  rt_dup <- data.table::rbindlist(list(rt, dups))
  out_dup <- suppressMessages(add_wp_xi_strength(wf, lu, rt_dup))
  expect_equal(out_dup[match_id == "m1", unique(xi_diff)], 1.65, tolerance = 1e-12)
  xt <- attr(out_dup, "xi_table")
  expect_equal(xt[match_id == "m1" & team_id == "H", c(n_starters, n_rated)], c(11L, 11L))
  expect_equal(xt[match_id == "m1" & team_id == "A", c(n_starters, n_rated)], c(11L, 10L))
})

test_that("missing Elo or epv is refused, not filled", {
  skip_if_not_installed("xgboost")
  d <- wps_fx(n_match = 80L)
  m <- suppressMessages(train_wp_structural(d, nrounds = 20L, nfolds = 2L))
  expect_error(predict_wp(m, d[, !"elo_diff"]), "elo_diff")
  expect_error(predict_wp(m, d[, !"epv"]), "epv")
  expect_error(train_wp_structural(d[, !"elo_diff"]), "elo_diff")
})

test_that("add_wp_vars with a structural model: raw match total = result minus opening chance", {
  skip_if_not_installed("xgboost")
  d <- wps_fx(n_match = 80L)
  m <- suppressMessages(train_wp_structural(d, nrounds = 20L, nfolds = 2L))
  one <- d[match_id == "m001"]
  out <- add_wp_vars(data.table::copy(one), m, centre = FALSE)
  # Telescoping: summed in the HOME frame, the changes add to home result - home opening chance.
  home_frame <- out[, data.table::fifelse(is_home == 1L, wpa, -wpa)]
  open_home <- if (out$is_home[1] == 1L) out$wp[1] else 1 - out$wp[1]
  res_home <- if (one$is_home[1] == 1L) one$wp_label[1] else 1 - one$wp_label[1]
  expect_equal(sum(home_frame), res_home - open_home, tolerance = 1e-6)
})

test_that("team_agnostic zeroes the XI gap as well as the Elo gap and centers to mean(y)", {
  skip_if_not_installed("xgboost")
  d <- wps_fx(n_match = 150L)
  d[, xi_diff := elo_diff / 100 + stats::rnorm(.N, 0, 0.1)]
  m <- suppressMessages(train_wp_structural(d, nrounds = 30L, nfolds = 2L, extra_features = "xi_diff"))
  probe <- data.table::data.table(match_id = "p", team_id = "H", time_remaining = 0.5, score_diff = 0,
                                  red_card_diff = 0L, is_second_half = 1L, is_extra_time = 0L, is_home = 1L,
                                  epv = 0, elo_diff = c(0, 300, -300), xi_diff = c(0, 3, -3))
  ag <- predict_wp(m, probe, team_agnostic = TRUE)
  expect_equal(ag[2], ag[1], tolerance = 1e-9); expect_equal(ag[3], ag[1], tolerance = 1e-9)
  # Centered team_agnostic mean matches training home outcome mean cleanly.
  pa_all <- predict_wp(m, d, team_agnostic = TRUE)
  pa_home <- data.table::fifelse(d$is_home == 1L, pa_all, 1 - pa_all)
  y_home <- data.table::fifelse(d$is_home == 1L, d$wp_label, 1 - d$wp_label)
  expect_equal(mean(pa_home), mean(y_home), tolerance = 1e-3)
  # With center_agnostic = FALSE, team_agnostic matches scoring an explicitly even match.
  m0 <- suppressMessages(train_wp_structural(d, nrounds = 30L, nfolds = 2L,
                                             extra_features = "xi_diff", center_agnostic = FALSE))
  even <- data.table::copy(probe[1])
  expect_equal(predict_wp(m0, even), predict_wp(m0, probe, team_agnostic = TRUE)[1], tolerance = 1e-9)
})

test_that("stoppage_seconds feature and 90+ EPV mixture damping reduce late threat impact", {
  skip_if_not_installed("xgboost")
  d <- wps_fx(n_match = 120L)
  m <- suppressMessages(train_wp_structural(d, nrounds = 30L, nfolds = 2L, epv_stoppage_tau = 180))
  expect_true("stoppage_seconds" %in% m$feature_names)
  # Compare EPV lift at 90+0 vs 90+6 (360s past 90:00) with identical scoreboard state
  base_row <- data.table::data.table(
    match_id = "p", team_id = "H", period_id = 2L, time_seconds = c(5400, 5760),
    time_remaining = 0, score_diff = 0, red_card_diff = 0L,
    is_second_half = 1L, is_extra_time = 0L, is_home = 1L,
    epv = 0, elo_diff = 0
  )
  threat_row <- data.table::copy(base_row)[, epv := 0.25]
  lift_0 <- predict_wp(m, threat_row)[1] - predict_wp(m, base_row)[1]
  lift_6 <- predict_wp(m, threat_row)[2] - predict_wp(m, base_row)[2]
  expect_gt(lift_0, 0)
  expect_lt(lift_6, lift_0)
})

test_that("3-way structural WP predicts (P_H, P_D, P_A), xPts, and neutral collapse cleanly", {
  skip_if_not_installed("xgboost")
  d <- wps_fx(n_match = 200L)
  m3 <- suppressMessages(train_wp_structural_3way(d, nrounds = 40L, nfolds = 2L))
  expect_s3_class(m3, "panna_wp_structural_3way")
  pr <- predict_wp_structural_3way(m3, d)
  expect_equal(pr$p_home + pr$p_draw + pr$p_away, rep(1, nrow(d)), tolerance = 1e-9)
  expect_true(all(pr$p_home >= 0 & pr$p_draw >= 0 & pr$p_away >= 0))
  expect_equal(pr$xpts_home, 3 * pr$p_home + pr$p_draw, tolerance = 1e-12)
  expect_equal(pr$xpts_away, 3 * pr$p_away + pr$p_draw, tolerance = 1e-12)
  expect_equal(pr$wp_home, pr$p_home + 0.5 * pr$p_draw, tolerance = 1e-12)
  expect_equal(predict_wp(m3, d), pr$wp, tolerance = 1e-12)
  # Sanity: a 3-0 home lead at 85' must have high P_H and low P_A (catches matrix transpose bugs)
  lead_probe <- data.table::data.table(
    match_id = "p", team_id = "H", period_id = 2L, time_seconds = 5100,
    time_remaining = 0.05, score_diff = 3, red_card_diff = 0L,
    is_second_half = 1L, is_extra_time = 0L, is_home = 1L, epv = 0, elo_diff = 0
  )
  pr_lead <- predict_wp_structural_3way(m3, lead_probe)
  expect_gt(pr_lead$p_home, 0.85)
  expect_lt(pr_lead$p_away, 0.05)
  # Agnostic calibration matches class proportions on training data
  pr_a <- predict_wp_structural_3way(m3, d, team_agnostic = TRUE)
  y_home <- data.table::fifelse(d$is_home == 1L, d$wp_label, 1 - d$wp_label)
  expect_equal(mean(pr_a$p_home), mean(y_home > 0.75), tolerance = 5e-3)
  expect_equal(mean(pr_a$p_draw), mean(y_home >= 0.25 & y_home <= 0.75), tolerance = 5e-3)
  expect_equal(mean(pr_a$p_away), mean(y_home < 0.25), tolerance = 5e-3)
})

test_that("ng_fold_unpublished folds any value columns and keeps team totals", {
  ng <- data.table::data.table(match_id = "m", player_id = c("a", "b", "c"), team_id = "T",
                               minutes_played = c(90, 30, 5), wpa_x = c(0.2, 0.1, 0.05))
  out <- suppressMessages(ng_fold_unpublished(ng, data.frame(match_id = "m", player_id = c("a", "b")),
                                              value_cols = "wpa_x"))
  expect_equal(sum(out$wpa_x), 0.35, tolerance = 1e-12)
  expect_equal(out[player_id == "a", wpa_x], 0.2 + 0.05 * 0.75, tolerance = 1e-12)
  # A column NA for the whole match (team-value WPA where the match has no Elo) stays NA, not 0.
  ng[, wpa_y := NA_real_]
  out2 <- suppressMessages(ng_fold_unpublished(ng, data.frame(match_id = "m", player_id = c("a", "b")),
                                               value_cols = c("wpa_x", "wpa_y")))
  expect_true(all(is.na(out2$wpa_y)))
  expect_equal(sum(out2$wpa_x), 0.35, tolerance = 1e-12)
})
