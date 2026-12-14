# Tests for calculate_epr() and calculate_epr_batch()

test_that("calculate_epr produces one row per player", {
  pgd <- data.frame(
    player_id = rep(c("p1", "p2"), each = 3),
    player_name = rep(c("Alice", "Bob"), each = 3),
    match_id = paste0("m", 1:6),
    match_date = as.Date("2024-01-01") + c(0, 30, 60, 0, 30, 60),
    minutes_played = rep(90, 6),
    epv_offensive = c(0.5, 0.3, 0.7, 0.1, 0.2, 0.15),
    epv_defensive = c(-0.1, 0.0, -0.05, 0.2, 0.1, 0.15),
    stringsAsFactors = FALSE
  )

  result <- calculate_epr(pgd, ref_date = "2024-04-01")

  expect_equal(nrow(result), 2)
  expect_true("epr" %in% names(result))
  expect_true("epr_offensive" %in% names(result))
  expect_true("epr_defensive" %in% names(result))

  # Alice has higher offensive EPV → higher epr_offensive
  alice <- result[result$player_id == "p1", ]
  bob <- result[result$player_id == "p2", ]
  expect_gt(alice$epr_offensive, bob$epr_offensive)
})

test_that("calculate_epr applies decay weighting", {
  # Two identical EPV values but at different times
  pgd <- data.frame(
    player_id = c("p1", "p2"),
    player_name = c("Alice", "Bob"),
    match_id = c("m1", "m2"),
    match_date = as.Date(c("2023-01-01", "2024-01-01")),
    minutes_played = c(90, 90),
    epv_offensive = c(1.0, 1.0),
    epv_defensive = c(0, 0),
    stringsAsFactors = FALSE
  )

  result <- calculate_epr(pgd, ref_date = "2024-03-01")

  alice <- result[result$player_id == "p1", ]
  bob <- result[result$player_id == "p2", ]

  # Bob's match is more recent → higher EPR (less decay)
  expect_gt(bob$epr_offensive, alice$epr_offensive)
})

test_that("calculate_epr shrinks toward prior for low-sample players", {
  # Player with 1 game vs player with 20 games, same per-90 EPV
  pgd <- data.frame(
    player_id = c("p1", rep("p2", 20)),
    player_name = c("Alice", rep("Bob", 20)),
    match_id = paste0("m", 1:21),
    match_date = as.Date("2024-01-01") + c(0, seq(0, 190, 10)),
    minutes_played = rep(90, 21),
    epv_offensive = rep(0.5, 21),
    epv_defensive = rep(0, 21),
    stringsAsFactors = FALSE
  )

  result <- calculate_epr(pgd, ref_date = "2024-12-01")

  alice <- result[result$player_id == "p1", ]
  bob <- result[result$player_id == "p2", ]

  # Alice (1 game) should be shrunk more toward prior (negative)
  # Bob (20 games) should be closer to his true 0.5
  expect_lt(alice$epr_offensive, bob$epr_offensive)
})

test_that("calculate_epr epr = epr_offensive + epr_defensive", {
  pgd <- data.frame(
    player_id = "p1",
    player_name = "Alice",
    match_id = "m1",
    match_date = as.Date("2024-01-01"),
    minutes_played = 90,
    epv_offensive = 0.5,
    epv_defensive = -0.1,
    stringsAsFactors = FALSE
  )

  result <- calculate_epr(pgd, ref_date = "2024-06-01")
  expect_equal(result$epr, result$epr_offensive + result$epr_defensive)
})

test_that("calculate_epr adjusts for minutes played", {
  # Same total EPV but different minutes → different per-90 rates
  # Use many games to overwhelm the prior
  pgd <- data.frame(
    player_id = c(rep("p1", 20), rep("p2", 20)),
    player_name = c(rep("Alice", 20), rep("Bob", 20)),
    match_id = paste0("m", 1:40),
    match_date = rep(as.Date("2024-01-01") + seq(0, 190, 10), 2),
    minutes_played = c(rep(45, 20), rep(90, 20)),
    epv_offensive = rep(0.5, 40),  # Same total EPV per game
    epv_defensive = rep(0, 40),
    stringsAsFactors = FALSE
  )

  result <- calculate_epr(pgd, ref_date = "2024-12-01")

  alice <- result[result$player_id == "p1", ]
  bob <- result[result$player_id == "p2", ]

  # Alice played 45 min with same total EPV → higher per-90 rate → higher EPR
  expect_gt(alice$epr_offensive, bob$epr_offensive)
})

test_that("calculate_epr returns empty for no data before ref_date", {
  pgd <- data.frame(
    player_id = "p1",
    player_name = "Alice",
    match_id = "m1",
    match_date = as.Date("2024-06-01"),
    minutes_played = 90,
    epv_offensive = 0.5,
    epv_defensive = 0,
    stringsAsFactors = FALSE
  )

  expect_warning(
    result <- calculate_epr(pgd, ref_date = "2024-01-01"),
    "No matches before"
  )
  expect_equal(nrow(result), 0)
})

test_that("calculate_epr_batch produces multiple dates", {
  pgd <- data.frame(
    player_id = rep("p1", 5),
    player_name = rep("Alice", 5),
    match_id = paste0("m", 1:5),
    match_date = as.Date("2024-01-01") + seq(0, 120, 30),
    minutes_played = rep(90, 5),
    epv_offensive = c(0.3, 0.5, 0.4, 0.6, 0.2),
    epv_defensive = rep(0, 5),
    stringsAsFactors = FALSE
  )

  ref_dates <- as.Date(c("2024-03-01", "2024-05-01", "2024-07-01"))
  result <- calculate_epr_batch(pgd, ref_dates)

  expect_true("ref_date" %in% names(result))
  expect_equal(length(unique(result$ref_date)), 3)

  # Later dates should use more data → different EPR
  epr_early <- result$epr[result$ref_date == "2024-03-01"]
  epr_late <- result$epr[result$ref_date == "2024-07-01"]
  expect_false(identical(epr_early, epr_late))
})

# ---------------------------------------------------------------------------
# apply_epr_league_offsets() — end-add cross-league calibration (PSR-consistent)
# ---------------------------------------------------------------------------

test_that("apply_epr_league_offsets end-adds off/def and preserves epr = off + def", {
  offs <- data.table::data.table(
    league = c("WEAK", "EPL"),
    offset_off = c(-0.08, 0), offset_def = c(-0.02, 0)
  )
  dt <- data.table::data.table(
    player_id = c("x", "y"), league = c("WEAK", "EPL"),
    epr_offensive = c(0.05, 0.05), epr_defensive = c(0.01, 0.01)
  )
  dt[, epr := epr_offensive + epr_defensive]
  out <- apply_epr_league_offsets(dt, offs)
  expect_true("epr_league_offset" %in% names(out))
  expect_equal(out[league == "WEAK"]$epr_offensive, 0.05 - 0.08, tolerance = 1e-9)
  expect_equal(out[league == "WEAK"]$epr_defensive, 0.01 - 0.02, tolerance = 1e-9)
  expect_equal(out[league == "WEAK"]$epr, (0.05 - 0.08) + (0.01 - 0.02), tolerance = 1e-9)
  expect_equal(out[league == "EPL"]$epr, 0.06)                         # anchor unchanged
  expect_equal(out$epr, out$epr_offensive + out$epr_defensive, tolerance = 1e-9)  # identity
  expect_equal(out[league == "WEAK"]$epr_league_offset, -0.10, tolerance = 1e-9)
})

test_that("apply_epr_league_offsets leaves unknown leagues unchanged (offset 0)", {
  offs <- data.table::data.table(league = "WEAK", offset_off = -0.08, offset_def = -0.02)
  dt <- data.table::data.table(player_id = "z", league = "UNKNOWN_LG",
                               epr_offensive = 0.04, epr_defensive = 0.01, epr = 0.05)
  out <- apply_epr_league_offsets(dt, offs)
  expect_equal(out$epr, 0.05)
  expect_equal(out$epr_league_offset, 0)
})

test_that("calculate_epr_regression defaults match the published EPR (no tier interaction)", {
  # Every production caller (build_epr_weekly.R, the net-goals gates) passes
  # tier_interaction = FALSE. A TRUE default silently gave direct callers a
  # different model from the published EPR.
  defaults <- formals(calculate_epr_regression)
  expect_false(eval(defaults$tier_interaction))
  expect_null(eval(defaults$league_offsets))
})


test_that("build_epr_from_net_goals centres ng_offensive/ng_defensive with true half-life", {
  skip_if_not_installed("glmnet")
  skip_if_not_installed("Matrix")
  set.seed(101)
  n_m <- 40L
  dates <- as.Date("2025-01-01") + seq_len(n_m) * 4L
  players <- c("g1", "g2", "d1", "d2", "f1", "f2")
  pos_map <- c(g1 = "Goalkeeper", g2 = "Goalkeeper", d1 = "Defender", d2 = "Defender",
               f1 = "Striker", f2 = "Striker")
  gl <- data.table::rbindlist(lapply(seq_len(n_m), function(i) {
    data.table::data.table(
      match_id = sprintf("m%02d", i), match_date = dates[i],
      league = "ENG", season = "2024-2025",
      player_id = players, player_name = players,
      position = unname(pos_map[players]),
      total_minutes = 90,
      ng_offensive = c(-0.05, -0.04, 0.02, -0.02, 0.25, 0.05) + stats::rnorm(6, 0, 0.02),
      ng_defensive = c(0.12, -0.08, 0.10, -0.06, -0.02, -0.02) + stats::rnorm(6, 0, 0.02)
    )
  }))
  res <- build_epr_from_net_goals(gl, ref_date = as.Date("2025-08-01"), half_life = 300)
  expect_equal(nrow(res), 6L)
  expect_gt(res[player_id == "g1", epr_defensive], res[player_id == "g2", epr_defensive])
  expect_gt(res[player_id == "f1", epr_offensive], res[player_id == "f2", epr_offensive])
  expect_gt(res[player_id == "d1", epr_defensive], res[player_id == "d2", epr_defensive])
})

test_that("build_epr_from_net_goals defaults to half_life=600, supports verbose=TRUE and external/PSR offsets", {
  skip_if_not_installed("glmnet")
  skip_if_not_installed("Matrix")
  expect_equal(eval(formals(build_epr_from_net_goals)$half_life), 600)
  set.seed(202)
  n_m <- 20L
  dates <- as.Date("2025-01-01") + seq_len(n_m) * 4L
  gl <- data.table::rbindlist(lapply(seq_len(n_m), function(i) {
    data.table::data.table(
      match_id = sprintf("m%02d", i), match_date = dates[i],
      league = c("ENG", "ENG", "SCO", "SCO"), season = "2024-2025",
      player_id = c("p1", "p2", "p3", "p4"), player_name = c("P1", "P2", "P3", "P4"),
      position = "Midfielder", total_minutes = 90,
      ng_offensive = c(0.10, -0.05, 0.10, -0.05) + stats::rnorm(4, 0, 0.01),
      ng_defensive = c(0.05, -0.02, 0.05, -0.02) + stats::rnorm(4, 0, 0.01)
    )
  }))
  # verbose = TRUE must NOT crash with %d format error on non-integer decay = 600 / log(2)
  expect_no_error(capture.output(
    res_v <- build_epr_from_net_goals(gl, ref_date = as.Date("2025-08-01"), verbose = TRUE)
  ))
  expect_equal(nrow(res_v), 4L)

  # External single-offset table (PSR / RAPM style) end-adds cleanly
  ext_off <- data.table::data.table(league = c("EPL", "Scottish_Premiership"), offset = c(0.0, -0.08))
  res_off <- build_epr_from_net_goals(gl, ref_date = as.Date("2025-08-01"), league_offsets = ext_off)
  expect_true("epr_league_offset" %in% names(res_off))
  expect_equal(res_off[player_id == "p1", epr_league_offset], 0, tolerance = 1e-9)
  expect_equal(res_off[player_id == "p3", epr_league_offset], -0.08, tolerance = 1e-9)
  expect_equal(res_off$epr, res_off$epr_offensive + res_off$epr_defensive, tolerance = 1e-9)
})


test_that("calculate_epr supports cross-league all_lineups hygiene and additive concave age delta", {
  ref <- as.Date("2025-06-01")
  pgd <- data.frame(
    player_id = c(rep("p_inj", 5), rep("p_trn", 5), rep("p_nodob", 5)),
    player_name = c(rep("Injured", 5), rep("Transferred", 5), rep("NoDOB", 5)),
    match_id = paste0("m", 1:15),
    match_date = rep(as.Date("2024-06-01") + seq(0, 60, 15), 3),
    minutes_played = rep(90, 15),
    epv_offensive = rep(0.6, 15),
    epv_defensive = rep(0.2, 15),
    stringsAsFactors = FALSE
  )
  dob <- data.frame(
    player_id = c("p_inj", "p_trn", "p_nodob"),
    dob = as.Date(c("1986-06-01", "1986-06-01", NA)),
    stringsAsFactors = FALSE
  )
  all_lu <- data.frame(
    player_id = "p_trn",
    match_date = as.Date("2025-05-20"),
    minutes_played = 90,
    stringsAsFactors = FALSE
  )

  # Default call (no age, no all_lineups)
  base <- calculate_epr(pgd, ref_date = ref)
  # With cross-league lineups + additive concave age delta
  m7b <- calculate_epr(pgd, ref_date = ref, dob = dob, apply_age = TRUE, all_lineups = all_lu)

  # Transferred player is NOT falsely penalized for a 300d single-league gap
  expect_gt(m7b[player_id == "p_trn", wt_games], m7b[player_id == "p_inj", wt_games])
  expect_gt(m7b[player_id == "p_trn", epr], m7b[player_id == "p_inj", epr])

  # 39yo injured player gets negative concave age delta vs M1 baseline
  expect_lt(m7b[player_id == "p_inj", epr], base[player_id == "p_inj", epr])
  # Missing-DOB player gets graceful 0 age delta (exact match to base)
  expect_equal(m7b[player_id == "p_nodob", epr], base[player_id == "p_nodob", epr], tolerance = 1e-12)
  # Identity epr == epr_offensive + epr_defensive holds everywhere
  expect_equal(m7b$epr, m7b$epr_offensive + m7b$epr_defensive, tolerance = 1e-12)
})


test_that("calculate_epr applies exact Unbiased EMA-Lag delta for active veterans and youth while preserving epr = off + def", {
  ref <- as.Date("2026-05-01")
  dates <- seq(ref - 7L - 14L * 79L, ref - 7L, by = "14 days")  # ~3 yrs active biweekly
  n_g <- length(dates)
  pgd <- data.table::rbindlist(lapply(c("vet38", "young20", "nodob"), function(pid) {
    data.table::data.table(
      player_id = pid,
      player_name = pid,
      match_id = paste0(pid, "_", seq_len(n_g)),
      match_date = dates,
      minutes_played = 90,
      epv_offensive = 0.45,
      epv_defensive = 0.15
    )
  }))
  dob <- data.frame(
    player_id = c("vet38", "young20", "nodob"),
    dob = as.Date(c("1988-05-01", "2006-05-01", NA)),
    stringsAsFactors = FALSE
  )

  base <- calculate_epr(pgd, ref_date = ref, apply_age = FALSE)
  lag  <- calculate_epr(pgd, ref_date = ref, dob = dob, apply_age = TRUE, age_mode = "ema_lag")
  gap  <- calculate_epr(pgd, ref_date = ref, dob = dob, apply_age = TRUE, age_mode = "gap")

  # Hand-verify exact EMA-Lag delta using EPR decay weights (decay_offensive == decay_defensive == 400)
  w_epr <- exp(-as.numeric(ref - dates) / EPR_DECAY_OFFENSIVE)
  exp_v38 <- football_age_curve(as.numeric(ref - as.Date("1988-05-01")) / 365.25) -
    sum(w_epr * football_age_curve(as.numeric(dates - as.Date("1988-05-01")) / 365.25)) / sum(w_epr)
  exp_y20 <- football_age_curve(as.numeric(ref - as.Date("2006-05-01")) / 365.25) -
    sum(w_epr * football_age_curve(as.numeric(dates - as.Date("2006-05-01")) / 365.25)) / sum(w_epr)

  expect_equal(lag[player_id == "vet38", epr] - base[player_id == "vet38", epr], exp_v38, tolerance = 1e-10)
  expect_equal(lag[player_id == "young20", epr] - base[player_id == "young20", epr], exp_y20, tolerance = 1e-10)
  # Active 38yo drops substantially more under EMA-Lag than gap-only; active 20yo rises more
  expect_lt(lag[player_id == "vet38", epr], gap[player_id == "vet38", epr] - 0.005)
  expect_gt(lag[player_id == "young20", epr], gap[player_id == "young20", epr] + 0.005)
  # Missing DOB untouched
  expect_equal(lag[player_id == "nodob", epr], base[player_id == "nodob", epr], tolerance = 1e-12)
  # Exact epr == epr_offensive + epr_defensive identity everywhere
  expect_equal(lag$epr, lag$epr_offensive + lag$epr_defensive, tolerance = 1e-12)
  expect_equal(gap$epr, gap$epr_offensive + gap$epr_defensive, tolerance = 1e-12)
})
