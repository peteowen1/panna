# Tests for Shipment 3: EPV v2 red_card_diff & EPR man-advantage exposure controls

make_tiny_spadl <- function() {
  data.frame(
    match_id = rep("m1", 8),
    period_id = c(1L, 1L, 1L, 1L, 2L, 2L, 2L, 2L),
    action_id = 1:8,
    time_seconds = c(300, 900, 1500, 2100, 3000, 3600, 4200, 4800),
    team_id = c("H", "A", "H", "A", "H", "A", "H", "A"),
    start_x = c(40, 55, 70, 60, 80, 35, 75, 50),
    start_y = c(50, 45, 52, 48, 46, 55, 50, 50),
    end_x   = c(55, 62, 82, 70, 90, 45, 85, 60),
    end_y   = c(48, 50, 50, 52, 48, 50, 50, 50),
    action_type = c("pass", "pass", "cross", "tackle", "pass", "pass", "shot", "clearance"),
    result = rep("success", 8),
    # Away gets a red at action 3 (1500s, taken by H); Home gets a red at action 6 (3600s, taken by A)
    red_card = c(0L, 0L, 1L, 0L, 0L, 1L, 0L, 0L),
    red_card_team_id = c(NA_character_, NA_character_, "A", NA_character_,
                         NA_character_, "H", NA_character_, NA_character_),
    stringsAsFactors = FALSE
  )
}

test_that("create_epv_features_simple preserves 14-feat v1 by default and emits exact 15-feat v2 red_card_diff", {
  spadl <- make_tiny_spadl()

  # Default v1 (14 features): backwards compatible, no red_card_diff
  f_v1 <- panna:::create_epv_features_simple(spadl, league = "ENG")
  expect_equal(names(f_v1), c("match_id", "action_id", panna:::EPV_SIMPLE_FEATURE_COLS))
  expect_false("red_card_diff" %in% names(f_v1))

  # v2 (15 features): includes red_card_diff in acting-team POV
  f_v2 <- panna:::create_epv_features_simple(spadl, league = "ENG", include_red_card = TRUE)
  expect_equal(names(f_v2), c("match_id", "action_id", panna:::EPV_V2_FEATURE_COLS))

  # Action 1-2: 11v11 -> 0, 0
  # Action 3 (H): A got red -> H is up a man (+1)
  # Action 4 (A): A got red -> A is down a man (-1)
  # Action 5 (H): still 11v10 -> H is up a man (+1)
  # Action 6 (A): H also gets red -> 10v10 -> 0
  # Action 7-8: 10v10 -> 0, 0
  expect_equal(f_v2$red_card_diff, c(0L, 0L, 1L, -1L, 1L, 0L, 0L, 0L))
})

test_that("predict_epv_probs accepts both simple (14-feat) and simple_v2 (15-feat) and rejects legacy dx/dy", {
  spadl <- make_tiny_spadl()
  f_v2 <- panna:::create_epv_features_simple(spadl, league = "ENG", include_red_card = TRUE)

  # Dummy constant-output xgboost booster with 15 features (v2)
  X15 <- as.matrix(f_v2[, panna:::EPV_V2_FEATURE_COLS])
  dtr <- xgboost::xgb.DMatrix(data = X15, label = c(0.1, 0.0, 0.2, -0.1, 0.15, 0.0, 0.3, -0.05))
  bst <- xgboost::xgb.train(params = list(objective = "reg:squarederror", max_depth = 2, eta = 0.3),
                            data = dtr, nrounds = 3, verbose = 0)

  mdl_v2 <- structure(list(
    model = bst,
    method = "xg",
    panna_metadata = list(feature_mode = "simple_v2", feature_cols = panna:::EPV_V2_FEATURE_COLS)
  ), class = c("epv_model", "list"))

  preds <- panna:::predict_epv_probs(mdl_v2, f_v2)
  expect_equal(nrow(preds), nrow(f_v2))
  expect_true("expected_xg" %in% names(preds))

  # Stale legacy model with dx/dy MUST still abort under both simple and simple_v2
  mdl_bad <- mdl_v2
  mdl_bad$panna_metadata$feature_cols <- c(panna:::EPV_V2_FEATURE_COLS, "dx")
  expect_error(panna:::predict_epv_probs(mdl_bad, f_v2), "feature-contract MISMATCH")
})

test_that("compute_player_man_adv_share integrates exact 11v10, 10v11, and 10v10 overlap intervals", {
  game_logs <- data.frame(
    match_id = c("m1", "m1", "m1", "m2"),
    player_id = c("p_h_full", "p_h_sub", "p_a_full", "p_clean"),
    team_id = c("H", "H", "A", "X"),
    on_minute = c(0, 60, 0, 0),
    off_minute = c(90, 90, 90, 90),
    stringsAsFactors = FALSE
  )
  # Match m1: Away red at 30', Home red at 75' ->
  #   [0,30]: 11v11; [30,75]: H up (+1) 45 mins; [75,90]: 10v10 (0) 15 mins
  red_cards <- data.frame(
    match_id = c("m1", "m1"),
    team_id = c("A", "H"),
    red_minute = c(30, 75),
    stringsAsFactors = FALSE
  )

  sh <- panna::compute_player_man_adv_share(game_logs, red_cards)

  # p_h_full [0,90]: 45 mins up, 0 mins down -> share_up = 0.5, share_dn = 0
  r1 <- sh[player_id == "p_h_full"]
  expect_equal(r1$mins_up, 45)
  expect_equal(r1$mins_dn, 0)
  expect_equal(r1$share_up, 0.5)
  expect_equal(r1$man_adv_share, 0.5)

  # p_h_sub [60,90]: [60,75] = 15 mins up, [75,90] = 15 mins 10v10 -> share_up = 0.5
  r2 <- sh[player_id == "p_h_sub"]
  expect_equal(r2$mins_up, 15)
  expect_equal(r2$share_up, 0.5)

  # p_a_full [0,90]: 0 mins up, 45 mins down -> share_dn = 0.5, man_adv_share = -0.5
  r3 <- sh[player_id == "p_a_full"]
  expect_equal(r3$mins_dn, 45)
  expect_equal(r3$share_dn, 0.5)
  expect_equal(r3$man_adv_share, -0.5)

  # p_clean (no reds in m2): 0, 0
  r4 <- sh[player_id == "p_clean"]
  expect_equal(r4$share_up, 0)
  expect_equal(r4$share_dn, 0)
})

test_that("calculate_epr_regression strips synthetic 11v10/10v11 bias when share_up/share_dn present", {
  withr::local_seed(123L)
  # 20 players, 30 games each, identical true skill = 0.0 except player "lucky"
  # plays 40% of their minutes up a man (+0.12/90 boost) and "unlucky" plays
  # 40% of their minutes down a man (-0.10/90 hit).
  pids <- c("lucky", "unlucky", sprintf("p%02d", 1:18))
  n_g <- 30L
  rows <- lapply(pids, function(pid) {
    sh_up <- if (pid == "lucky") rep(0.40, n_g) else stats::rbinom(n_g, 1, 0.05) * 0.40
    sh_dn <- if (pid == "unlucky") rep(0.40, n_g) else stats::rbinom(n_g, 1, 0.05) * 0.40
    noise_off <- stats::rnorm(n_g, 0, 0.02)
    noise_def <- stats::rnorm(n_g, 0, 0.02)
    data.frame(
      player_id = pid,
      player_name = pid,
      match_id = sprintf("%s_g%02d", pid, seq_len(n_g)),
      match_date = as.Date("2025-08-01") + seq_len(n_g) * 3L,
      league = "ENG",
      minutes_played = 90,
      share_up = sh_up,
      share_dn = sh_dn,
      epv_offensive = 0.12 * sh_up - 0.10 * sh_dn + noise_off,
      epv_defensive = 0.03 * sh_up - 0.04 * sh_dn + noise_def,
      stringsAsFactors = FALSE
    )
  })
  gl <- do.call(rbind, rows)

  # Without man-adv control: lucky looks much better than unlucky (~+0.09 gap)
  res_no_ctrl <- panna::calculate_epr_regression(
    gl, ref_date = as.Date("2026-01-01"), prior_strength = 2, control_man_adv = FALSE
  )
  gap_no_ctrl <- res_no_ctrl$epr[res_no_ctrl$player_id == "lucky"] -
    res_no_ctrl$epr[res_no_ctrl$player_id == "unlucky"]
  expect_gt(gap_no_ctrl, 0.07)

  # With man-adv control: gap collapses near zero & covariates recover true +0.12 / -0.10!
  res_ctrl <- panna::calculate_epr_regression(
    gl, ref_date = as.Date("2026-01-01"), prior_strength = 2, control_man_adv = TRUE
  )
  gap_ctrl <- abs(res_ctrl$epr[res_ctrl$player_id == "lucky"] -
                    res_ctrl$epr[res_ctrl$player_id == "unlucky"])
  expect_lt(gap_ctrl, 0.025)

  coefs <- attr(res_ctrl, "man_adv_coefs")
  expect_false(is.null(coefs))
  expect_gt(coefs$off[["share_up"]], 0.09)
  expect_lt(coefs$off[["share_dn"]], -0.07)
})
