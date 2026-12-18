# Pre-shot context for xG v5 / xGOT v3 (R/shot_context.R). The full-data check
# (identical to the training features on 54,948 A-League and 147,120 EPL shots)
# lives in the plan; these pin the rules on a match small enough to read.

ev_fixture <- function() {
  q <- function(...) paste0("{", paste(sprintf('"%s":null', c(...)), collapse = ","), "}")
  data.frame(
    match_id = "M1",
    event_id = c(10, 11, 12, 13, 14, 15, 16, 17),
    type_id  = c(1L, 1L, 1L, 15L, 16L, 1L, 16L, 13L),
    team_id  = c("A", "B", "B", "B", "B", "A", "A", "B"),
    period_id = 1L,
    minute   = c(1L, 2L, 2L, 2L, 2L, 5L, 6L, 8L),
    second   = c(0L, 0L, 10L, 20L, 23L, 0L, 0L, 0L),
    outcome  = c(1L, 1L, 1L, 1L, 1L, 1L, 1L, 0L),
    x = c(50, 60, 80, 90, 92, 40, 30, 85), y = 50,
    qualifier_json = c(q("5"), q("2"), q("4", "210"), q("23"), q("89"), q("1"), q("28"), q("215")),
    stringsAsFactors = FALSE)
}

test_that(".shot_context reads assist, possession, rebound and score correctly", {
  cx <- panna:::.shot_context(ev_fixture())
  data.table::setkey(cx, event_id)
  expect_equal(nrow(cx), 4L)
  s13 <- cx["13"]; s14 <- cx["14"]; s16 <- cx["16"]; s17 <- cx["17"]
  # shot 13: through ball (tagged 210) 10 s earlier by the same team; fast break tag
  expect_true(s13$has_assist); expect_equal(s13$a4, 1L); expect_equal(s13$a2, 0L); expect_equal(s13$q23, 1L)
  # B last lost the ball to A at 01:00 -> 80 s of possession, two completed passes since
  expect_equal(s13$poss_secs, 80); expect_equal(s13$poss_passes, 2L)
  # shot 14: 3 s after shot 13 -> rebound; the 210 pass is 13 s back, still the assist
  expect_equal(s14$rebound, 1L); expect_equal(s13$rebound, 0L); expect_true(s14$has_assist)
  # shot 16 is A's OWN goal (qualifier 28): it counts for B. Shot 17 is B's,
  # after B's goal (14) and that own goal: B lead 2-0
  expect_equal(s17$goals_for, 2L); expect_equal(s17$goals_against, 0L); expect_equal(s17$score_diff, 2L)
  # shot 17: no assist within 20 s, so every assist column is NA, not 0
  expect_false(s17$has_assist); expect_true(is.na(s17$a4)); expect_true(is.na(s17$a_len))
  # outcome-revealing tags are never produced
  expect_false(any(c("q217", "q468", "q214") %in% names(cx)))
})

test_that(".shot_context orders same-second events by the NUMERIC event id", {
  ev <- ev_fixture()
  # two events in the same second: the pass must count as BEFORE the shot even
  # though "9" sorts after "13" as text
  ev <- rbind(ev, transform(ev[ev$event_id == 12, ], event_id = 9, minute = 2L, second = 20L))
  cx <- panna:::.shot_context(ev)
  expect_equal(cx[event_id == "13", poss_passes], 3L)
})

test_that(".shot_foot_history counts only EARLIER matches", {
  se <- data.frame(player_id = "P", match_id = c("m1", "m1", "m2", "m3"),
                   body_part = c("RightFoot", "LeftFoot", "RightFoot", "RightFoot"),
                   match_date = as.Date(c("2025-01-01", "2025-01-01", "2025-01-08", "2025-01-15")))
  fh <- panna:::.shot_foot_history(se)
  data.table::setkey(fh, match_id)
  expect_equal(fh["m1"]$n_prev, 0L)                     # nothing before the first match
  expect_equal(fh["m2"]$n_prev, 2L); expect_equal(fh["m2"]$r_prev, 1L)
  expect_equal(fh["m3"]$n_prev, 3L); expect_equal(fh["m3"]$r_prev, 2L)   # m3's own shot is not counted
  expect_equal(panna:::.foot_share(0, 1, r_prev = 1, n_prev = 3, min_n = 2), 1 / 3)
  expect_true(is.na(panna:::.foot_share(0, 1, r_prev = 1, n_prev = 3, min_n = 10)))
  expect_true(is.na(panna:::.foot_share(1, 0, r_prev = 1, n_prev = 30)))   # headers: no foot
})

test_that("a context model refuses to score without events or foot history", {
  shots <- data.frame(match_id = "M1", original_event_id = 13, player_id = "P")
  feats <- data.frame(is_header = 0, is_right_foot = 1)
  expect_error(panna:::.add_shot_context_features(feats, shots, c("poss_secs", "rebound")), "no .*events")
  expect_error(panna:::.add_shot_context_features(feats, shots, "foot_share"), "foot_history")
  # with events: filled from .shot_context, matched on original_event_id
  out <- panna:::.add_shot_context_features(feats, shots, c("poss_secs", "rebound"), events = ev_fixture())
  expect_equal(out$poss_secs, 80); expect_equal(out$rebound, 0)
  # a same-named column already on SPADL is ignored: context always comes from the events
  shots_wp <- transform(shots, score_diff = -5)
  out_wp <- panna:::.add_shot_context_features(feats, shots_wp, "score_diff", events = ev_fixture())
  expect_equal(out_wp$score_diff, 0)
  expect_error(panna:::.add_shot_context_features(feats, shots_wp, "score_diff"), "no .*events")
  # events for the wrong match abort instead of scoring blind
  shots_x <- data.frame(match_id = "OTHER", original_event_id = 13, player_id = "P")
  expect_error(panna:::.add_shot_context_features(feats, shots_x, "rebound", events = ev_fixture()), "only 0%")
})

test_that("predict_xg keeps NA for na_is_missing models and zero-fills older ones", {
  skip_if_not_installed("xgboost")
  set.seed(1)
  n <- 400
  X <- cbind(a = c(rep(NA, n / 2), runif(n / 2)), b = runif(n))
  y <- as.numeric(is.na(X[, "a"]))                        # NA itself is the signal
  m <- xgboost::xgb.train(params = list(objective = "binary:logistic", max_depth = 2, nthread = 1),
                          data = xgboost::xgb.DMatrix(X, label = y, missing = NA), nrounds = 20, verbose = 0)
  newx <- data.frame(a = NA_real_, b = 0.5)
  new_model <- list(model = m, panna_metadata = list(feature_cols = c("a", "b"), na_is_missing = TRUE))
  old_model <- list(model = m, panna_metadata = list(feature_cols = c("a", "b")))
  expect_gt(panna::predict_xg(new_model, newx), 0.8)   # NA branch -> high
  expect_lt(panna::predict_xg(old_model, newx), 0.2)   # zero-filled -> the non-NA branch
})

test_that(".penalty_xg_for uses the model's by-season table, else PENALTY_XG", {
  m <- list(panna_metadata = list(penalty_xg_by_season = c(`2025` = 0.7783, `2026` = 0.7783, `2027` = 0.7775)))
  expect_equal(panna:::.penalty_xg_for(m, "2026-2027"), 0.7775)
  expect_equal(panna:::.penalty_xg_for(m, "2030"), 0.7775)          # latest known season
  expect_equal(panna:::.penalty_xg_for(m, "2020-2021"), 0.7783)     # before the table: its first season
  expect_equal(panna:::.penalty_xg_for(list(panna_metadata = list()), "2026-2027"), PENALTY_XG)
  expect_equal(panna:::.penalty_xg_for(m, NULL), PENALTY_XG)
  expect_equal(panna:::.penalty_xg_for(m, "not a season"), PENALTY_XG)   # unreadable: the constant, not the table's first row
})

test_that(".needs_shot_context tells context models from older ones", {
  expect_true(panna:::.needs_shot_context(list(panna_metadata = list(feature_cols = c("x", "rebound")))))
  expect_true(panna:::.needs_shot_context(list(panna_metadata = list(feature_cols = c("x", "foot_share")))))
  expect_false(panna:::.needs_shot_context(list(panna_metadata = list(feature_cols = c("x", "season_num")))))
})

test_that("a named model loader never falls back to a differently named model", {
  withr::local_options(pannamodels.cache_dir = withr::local_tempdir())
  d <- withr::local_tempdir()
  dir.create(file.path(d, "models"))
  saveRDS(list(tag = "published"), file.path(d, "models", "xg_model.rds"))
  saveRDS(list(tag = "published"), file.path(d, "models", "xgot_model.rds"))
  local_mocked_bindings(opta_data_dir = function(...) d)
  if (requireNamespace("pannamodels", quietly = TRUE))   # keep it offline: local files only
    local_mocked_bindings(load_panna_model = function(...) stop("offline"), .package = "pannamodels")
  expect_equal(suppressMessages(load_xg_model())$tag, "published")
  expect_error(suppressMessages(load_xg_model(name = "xg_model_v5")), "xg_model_v5")
  expect_null(suppressWarnings(suppressMessages(load_xgot_model(name = "xgot_model_v3"))))
  saveRDS(list(tag = "v5"), file.path(d, "models", "xg_model_v5.rds"))
  expect_equal(suppressMessages(load_xg_model(name = "xg_model_v5"))$tag, "v5")
})

test_that(".load_shot_foot_history reads the consolidated files, checks dates and caches", {
  skip_if_not_installed("arrow")
  # separate folders per case: on Windows arrow keeps a read parquet mapped, so it can't be overwritten
  write_case <- function(fx_rows) {
    d <- withr::local_tempdir(.local_envir = parent.frame(2))
    se <- data.frame(player_id = c("P", "P", "P"), match_id = c("m1", "m2", "m3"),
                     body_part = c("RightFoot", "LeftFoot", "RightFoot"), is_own_goal = FALSE)
    fx <- data.frame(match_id = c("m1", "m2", "m3"), match_date = as.Date(c("2024-01-01", "2024-01-08", "2024-01-15")))
    arrow::write_parquet(se, file.path(d, "opta_shot_events.parquet"))
    if (length(fx_rows)) arrow::write_parquet(fx[fx_rows, ], file.path(d, "opta_fixtures.parquet"))
    d
  }
  clear <- function() rm(list = ls(panna:::.shot_history_cache), envir = panna:::.shot_history_cache)
  full <- write_case(1:3); short <- write_case(1); nofx <- write_case(integer(0))
  cur <- full
  local_mocked_bindings(opta_data_dir = function(...) cur)
  clear(); withr::defer(clear())
  fh <- suppressMessages(panna:::.load_shot_foot_history())
  expect_equal(fh[match_id == "m3", c(r_prev, n_prev)], c(1, 2))   # only EARLIER matches count
  cur <- short
  expect_identical(suppressMessages(panna:::.load_shot_foot_history()), fh)             # cached
  expect_error(suppressMessages(panna:::.load_shot_foot_history(refresh = TRUE)), "match date")  # fixtures look short
  cur <- nofx; clear()
  expect_error(panna:::.load_shot_foot_history(), "missing")
})

test_that("R047: a foot history that does not cover the shots is loud, a healthy one is silent", {
  fh <- data.frame(player_id = c("P1", "P2"), match_id = c("M1", "M1"),
                   r_prev = c(8, 2), n_prev = c(12, 12))
  shots <- data.frame(match_id = "M1", player_id = c("P1", "P2"), original_event_id = 1:2)
  feats <- data.frame(is_header = c(0, 0), is_right_foot = c(1, 1))
  out <- panna:::.add_shot_context_features(feats, shots, "foot_share", foot_history = fh)
  expect_equal(out$foot_share, c(8 / 12, 2 / 12))
  # headers are expected to be unmatched and do not count against coverage
  shots_h <- rbind(shots, data.frame(match_id = "M1", player_id = "P3", original_event_id = 3L))
  feats_h <- data.frame(is_header = c(0, 0, 1), is_right_foot = c(1, 1, 0))
  expect_no_warning(panna:::.add_shot_context_features(feats_h, shots_h, "foot_share", foot_history = fh))
  # 1 of 2 foot shots matched (50%): warn; 0 of 2: abort
  fh_short <- fh[1, ]
  expect_warning(panna:::.add_shot_context_features(feats, shots, "foot_share", foot_history = fh_short),
                 "only 50%")
  fh_none <- transform(fh, match_id = "OLD")
  expect_error(panna:::.add_shot_context_features(feats, shots, "foot_share", foot_history = fh_none),
               "only 0%")
})

test_that(".shot_context computes v6 leak-free derived assist/cutback/tempo geometry features", {
  ev <- ev_fixture()
  # Turn shot 13's assist (event 12) into a byline cutback from (95, 20) -> shot at (90, 50)
  ev$x[ev$event_id == 12] <- 95
  ev$y[ev$event_id == 12] <- 20
  cx <- panna:::.shot_context(ev)
  data.table::setkey(cx, event_id)
  s13 <- cx["13"]
  s17 <- cx["17"]
  expect_equal(s13$assist_dx, -5)
  expect_equal(s13$assist_abs_dy, 30)
  expect_equal(s13$is_cutback_geom, 1L)
  expect_gt(s13$assist_angle_change, 0.5)
  expect_equal(s13$poss_tempo, 2 / 80)
  # Shot 17 has no assist: assist geometry stays NA, cutback is 0
  expect_true(is.na(s17$assist_dx))
  expect_true(is.na(s17$assist_abs_dy))
  expect_equal(s17$is_cutback_geom, 0L)
  expect_true(panna:::.needs_shot_context(list(panna_metadata = list(feature_cols = c("x", "is_cutback_geom")))))
})

test_that(".shot_context & .foot_share_eb build v7 leak-free dt>=1s event-stream features", {
  # Synthetic sequence: opponent loses ball at (20, 40) -> rotated opp_last_x = 80, opp_last_y = 60
  # Shooter P1 completes take-on at t=62, shoots saved (not blocked) at t=64, rebounds first-touch (q328) at t=66
  # Plus a same-second Save (type_id=10) at t=66 that MUST be ignored (dt == 0s causality rule!)
  ev <- data.frame(
    match_id = "m1",
    event_id = as.character(1:5),
    type_id  = c(1L, 3L, 15L, 10L, 16L),
    team_id  = c("B", "A", "A", "B", "A"),
    player_id = c("O1", "P1", "P2", "GK", "P1"),
    period_id = 1L,
    minute = c(1L, 1L, 1L, 1L, 1L),
    second = c(0L, 2L, 4L, 6L, 6L),
    outcome = c(1L, 1L, 1L, 1L, 1L),
    x = c(20, 82, 88, 95, 92),
    y = c(40, 48, 50, 50, 52),
    qualifier_json = c("{}", "{}", "{}", "{}", '{"328":""}'),
    stringsAsFactors = FALSE
  )
  cx <- panna:::.shot_context(ev)
  data.table::setkey(cx, event_id)
  s5 <- cx["5"]
  expect_equal(s5$q328, 1L)
  expect_equal(s5$opp_last_x, 80)
  expect_equal(s5$opp_last_y, 60)
  expect_equal(s5$high_press_regain, 1L)
  expect_equal(s5$poss_prog_x, 12)
  expect_equal(s5$poss_speed_x, 12 / 6)
  expect_equal(s5$prev_shot_was_saved, 1L)
  expect_equal(s5$prev_shot_was_blocked, 0L)
  expect_equal(s5$prev_shot_same_team, 1L)
  expect_equal(s5$prev_ev_was_takeon, 1L)
  expect_equal(s5$n_takeons_poss, 1L)

  # EB foot_share shrinks smoothly with zero MIN_FOOT=10 cliff (headers stay NA)
  eb <- panna:::.foot_share_eb(c(0, 0, 1), c(1, 0, 0), c(0, 10, NA), c(0, 10, NA))
  expect_equal(eb[1], 7.98 / 12.0, tolerance = 1e-6)
  expect_equal(eb[2], 1 - (10 + 7.98) / (10 + 12.0), tolerance = 1e-6)
  expect_true(is.na(eb[3]))
  expect_true(panna:::.needs_shot_context(list(panna_metadata = list(feature_cols = c("x", "foot_share_eb")))))
})
