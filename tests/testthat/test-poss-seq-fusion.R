test_that("add_poss_seq_fusion_to_spadl gracefully no-ops when ONNX bundle is absent", {
  spadl <- data.frame(
    match_id = "m1",
    original_event_id = "100",
    action_type = "shot",
    start_x = 90,
    start_y = 50,
    xg = 0.25,
    is_penalty = FALSE,
    stringsAsFactors = FALSE
  )
  events <- data.frame(
    match_id = "m1", event_id = "100", type_id = 16L, team_id = "t1",
    player_id = "p1", period_id = 1L, minute = 10L, second = 5L,
    outcome = 1L, x = 90, y = 50, end_x = NA_real_, end_y = NA_real_,
    qualifier_json = "{}", stringsAsFactors = FALSE
  )

  # Point at a guaranteed-empty directory with download = FALSE
  empty_dir <- tempfile("no_onnx_")
  dir.create(empty_dir)
  on.exit(unlink(empty_dir, recursive = TRUE), add = TRUE)

  old_env <- Sys.getenv("PANNA_POSS_SEQ_DIR", unset = NA)
  Sys.setenv(PANNA_POSS_SEQ_DIR = empty_dir)
  on.exit({
    if (is.na(old_env)) Sys.unsetenv("PANNA_POSS_SEQ_DIR") else Sys.setenv(PANNA_POSS_SEQ_DIR = old_env)
  }, add = TRUE)

  # Override candidate search by using an invalid python_bin so it is deterministic
  res <- add_poss_seq_fusion_to_spadl(
    spadl, events, task = "xg", model_dir = empty_dir,
    python_bin = file.path(empty_dir, "nonexistent_python.exe"),
    download = FALSE
  )
  expect_identical(res$xg, spadl$xg)
  expect_false("xg_seq" %in% names(res))
})

test_that("PossSeqEncoder ONNX fusion enforces strict dt >= 1s and type_id != 51 causality", {
  model_dir <- .resolve_poss_seq_dir(task = "xg", download = FALSE)
  py <- .find_onnx_python()
  script_path <- .find_poss_seq_script()
  skip_if(is.null(model_dir) || is.null(py) || is.null(script_path),
          "ONNX bundle or onnxruntime Python not available locally")

  base_events <- data.frame(
    match_id = rep("m1", 6),
    event_id = c("101", "102", "103", "104", "105", "999"),
    type_id = c(1L, 1L, 3L, 1L, 16L, 16L),
    team_id = c("t2", "t1", "t1", "t1", "t1", "t1"),
    player_id = c("opp1", "p2", "p1", "p2", "p1", "p1"),
    period_id = rep(1L, 6),
    minute = c(20L, 20L, 20L, 20L, 20L, 25L),
    second = c(10L, 13L, 16L, 18L, 20L, 0L),
    outcome = c(1L, 1L, 1L, 1L, 1L, 1L),
    x = c(40, 62, 75, 82, 91, 88),
    y = c(50, 45, 42, 48, 52, 50),
    end_x = c(38, 74, 82, 90, NA_real_, NA_real_),
    end_y = c(48, 43, 47, 51, NA_real_, NA_real_),
    qualifier_json = c("{}", "{}", "{}", '{"210":"1","212":"10.5"}', '{"328":"1"}', '{"9":"1"}'),
    stringsAsFactors = FALSE
  )

  # Inject a leaky same-second (dt = 0s) Save (type_id = 10) AND retrospective Error (type_id = 51)
  leaky_events <- rbind(
    base_events[1:4, ],
    data.frame(
      match_id = c("m1", "m1"),
      event_id = c("1041", "1042"),
      type_id = c(51L, 10L),
      team_id = c("t2", "t2"),
      player_id = c("opp2", "gk1"),
      period_id = c(1L, 1L),
      minute = c(20L, 20L),
      second = c(19L, 20L),
      outcome = c(1L, 1L),
      x = c(15, 2),
      y = c(50, 50),
      end_x = c(NA_real_, NA_real_),
      end_y = c(NA_real_, NA_real_),
      qualifier_json = c("{}", "{}"),
      stringsAsFactors = FALSE
    ),
    base_events[5:6, ]
  )

  spadl <- data.frame(
    match_id = c("m1", "m1"),
    original_event_id = c("105", "105"),
    action_type = c("shot", "shot"),
    start_x = c(91, 88),
    start_y = c(52, 50),
    xg = c(0.28, PENALTY_XG),
    is_penalty = c(FALSE, TRUE),
    stringsAsFactors = FALSE
  )
  # Use a unique penalty row event_id so lookup is 1:1
  spadl$original_event_id[2] <- "999"
  lookup <- data.frame(
    match_id = c("m1", "m1"),
    event_id = c("105", "999"),
    body_part = c("RightFoot", "RightFoot"),
    situation = c("OpenPlay", "Penalty"),
    type_id = c(16L, 16L),
    goalmouth_y = c(46.2, 47.0),
    goalmouth_z = c(8.5, 10.0),
    is_blocked = c(FALSE, FALSE),
    stringsAsFactors = FALSE
  )

  res_clean <- add_poss_seq_fusion_to_spadl(
    spadl, base_events, shot_lookup = lookup, task = "xg",
    model_dir = model_dir, replace = TRUE, python_bin = py
  )
  res_leaky <- add_poss_seq_fusion_to_spadl(
    spadl, leaky_events, shot_lookup = lookup, task = "xg",
    model_dir = model_dir, replace = TRUE, python_bin = py
  )

  expect_true(is.finite(res_clean$xg_seq[1]))
  expect_gt(res_clean$xg_seq[1], 0)
  expect_lt(res_clean$xg_seq[1], 1)
  # Bit-for-bit causal invariance against dt=0 Save and retrospective Error (type 51)
  expect_equal(res_clean$xg_seq[1], res_leaky$xg_seq[1], tolerance = 1e-12)
  expect_equal(res_clean$xg_fused[1], res_leaky$xg_fused[1], tolerance = 1e-12)
  # Penalty override preserved even when replace = TRUE
  expect_equal(res_clean$xg[2], PENALTY_XG)
  expect_equal(res_clean$xg_fused[2], PENALTY_XG)

  # Also verify xGOT ONNX path end-to-end
  spadl$xgot <- c(0.45, NA_real_)
  res_xgot <- add_poss_seq_fusion_to_spadl(
    spadl[1, , drop = FALSE], base_events, shot_lookup = lookup[1, , drop = FALSE],
    task = "xgot", model_dir = model_dir, replace = FALSE, python_bin = py
  )
  expect_true(is.finite(res_xgot$xgot_seq[1]))
  expect_true(is.finite(res_xgot$xgot_fused[1]))
  expect_gt(res_xgot$xgot_fused[1], 0)
  expect_lt(res_xgot$xgot_fused[1], 1)
})
