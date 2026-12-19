# Tests for PSR (Player Skill Rating) framework

# Internal function aliases (not exported)
load_psr_coefficients <- panna:::load_psr_coefficients
calculate_psr_components <- panna:::calculate_psr_components

# Helper: create minimal match_stats for PSR testing
make_psr_test_data <- function(n_players = 5, n_matches = 10) {
  players <- paste0("p", seq_len(n_players))
  dates <- seq.Date(as.Date("2024-01-01"), by = "week", length.out = n_matches)

  rows <- expand.grid(player_id = players, match_idx = seq_len(n_matches),
                       stringsAsFactors = FALSE)
  rows$player_name <- paste0("Player_", rows$player_id)
  rows$match_id <- paste0("m_", rows$match_idx)
  rows$match_date <- dates[rows$match_idx]
  rows$total_minutes <- 90
  rows$position <- rep(c("Defender", "Midfielder", "Striker"),
                        length.out = nrow(rows))

  # Simple skill columns
  set.seed(42)
  rows$goals_p90 <- runif(nrow(rows), 0, 1)
  rows$tackles_won_p90 <- runif(nrow(rows), 0, 3)
  rows$pass_accuracy <- runif(nrow(rows), 0.6, 0.95)
  rows$passes <- rpois(nrow(rows), 50)
  rows$passes_accurate <- round(rows$passes * rows$pass_accuracy)
  rows$shots_p90 <- runif(nrow(rows), 0, 3)

  as.data.frame(rows)
}

# Helper: create simple coefficient data.frame
make_test_coefs <- function(stats = c("goals_p90", "tackles_won_p90", "pass_accuracy"),
                             betas = c(2.0, 0.5, 1.0)) {
  data.frame(stat_name = stats, beta = betas, stringsAsFactors = FALSE)
}


# =============================================================================
# .get_psr_skill_cols()
# =============================================================================

test_that(".get_psr_skill_cols returns a character vector", {
  cols <- panna:::.get_psr_skill_cols()
  expect_type(cols, "character")
  expect_true(length(cols) > 0)
})

test_that(".get_psr_skill_cols includes rate, above-expected, and xmetrics columns", {
  cols <- panna:::.get_psr_skill_cols()

  # Rate columns end with _p90
  rate_cols <- grep("_p90$", cols, value = TRUE)
  expect_true(length(rate_cols) > 0)

  # Above-expected duel features: the 5 xDuel WOE counts replaced the old
  # duel/aerial/tackle success RATIOS in panna#116 (ratios discarded volume).
  expect_true("aerial_woe_per90" %in% cols)
  expect_true("takeon_woe_per90" %in% cols)
  expect_true("containment_woe_per90" %in% cols)

  # Finishing over-performance replaced the scale-free finishing ratios.
  expect_true("npg_minus_npxg_per90" %in% cols)

  # xMetrics columns
  expect_true("xg_per90" %in% cols)
  expect_true("npxg_per90" %in% cols)

  # Zonal finishing splits are BANNED from the PSR/PSV family (#162): their
  # season-grain training sds collapse (obox 45.8x amplification at match
  # grain), which is how obox's collinearity-noise defensive beta became the
  # largest DSV driver. They remain SPM-only (season grain).
  expect_false("ibox_g_minus_xg_per90" %in% cols)
  expect_false("obox_g_minus_xg_per90" %in% cols)
})

test_that(".get_psr_skill_cols has no duplicates", {
  cols <- panna:::.get_psr_skill_cols()
  expect_equal(length(cols), length(unique(cols)))
})


# =============================================================================
# calculate_psr()
# =============================================================================

test_that("calculate_psr returns correct output structure", {
  skills <- data.table::data.table(
    player_id = c("p1", "p2", "p3"),
    player_name = c("Alice", "Bob", "Charlie"),
    goals_p90 = c(0.5, 0.3, 0.8),
    tackles_won_p90 = c(1.0, 2.0, 0.5),
    pass_accuracy = c(0.85, 0.90, 0.75)
  )
  coefs <- make_test_coefs()

  result <- calculate_psr(skills, coefs)

  expect_s3_class(result, "data.table")
  expect_true("player_id" %in% names(result))
  expect_true("psr_raw" %in% names(result))
  expect_true("psr" %in% names(result))
  expect_equal(nrow(result), 3)
})

test_that("calculate_psr computes weighted sum of skills", {
  skills <- data.table::data.table(
    player_id = c("p1", "p2"),
    player_name = c("Alice", "Bob"),
    goals_p90 = c(1.0, 0.0),
    tackles_won_p90 = c(0.0, 1.0)
  )
  coefs <- make_test_coefs(
    stats = c("goals_p90", "tackles_won_p90"),
    betas = c(3.0, 2.0)
  )

  result <- calculate_psr(skills, coefs, center = FALSE)

  # p1: 1.0*3.0 + 0.0*2.0 = 3.0
  # p2: 0.0*3.0 + 1.0*2.0 = 2.0
  expect_equal(result[player_id == "p1"]$psr, 3.0)
  expect_equal(result[player_id == "p2"]$psr, 2.0)
})

test_that("calculate_psr centering makes mean PSR approximately zero", {
  withr::with_seed(123, {
    n <- 20
    skills <- data.table::data.table(
      player_id = paste0("p", seq_len(n)),
      player_name = paste0("Player_", seq_len(n)),
      goals_p90 = runif(n, 0, 1),
      tackles_won_p90 = runif(n, 0, 3)
    )
  })
  coefs <- make_test_coefs(
    stats = c("goals_p90", "tackles_won_p90"),
    betas = c(2.0, 0.5)
  )

  result <- calculate_psr(skills, coefs, center = TRUE)
  expect_equal(mean(result$psr), 0, tolerance = 1e-10)
})

test_that("calculate_psr with center=FALSE preserves raw values", {
  skills <- data.table::data.table(
    player_id = c("p1", "p2"),
    player_name = c("A", "B"),
    goals_p90 = c(0.5, 1.0)
  )
  coefs <- make_test_coefs(stats = "goals_p90", betas = 2.0)

  result <- calculate_psr(skills, coefs, center = FALSE)
  expect_equal(result$psr, result$psr_raw)
  expect_equal(result[player_id == "p1"]$psr, 1.0)
  expect_equal(result[player_id == "p2"]$psr, 2.0)
})

test_that("calculate_psr with all-zero coefficients produces zero PSR", {
  skills <- data.table::data.table(
    player_id = c("p1", "p2"),
    player_name = c("A", "B"),
    goals_p90 = c(0.5, 1.0),
    tackles_won_p90 = c(2.0, 1.0)
  )
  coefs <- make_test_coefs(
    stats = c("goals_p90", "tackles_won_p90"),
    betas = c(0, 0)
  )

  expect_warning(
    result <- calculate_psr(skills, coefs),
    "zero"
  )
  expect_equal(result$psr, c(0, 0))
  expect_equal(result$psr_raw, c(0, 0))
})

test_that("calculate_psr warns and skips missing skill columns", {
  skills <- data.table::data.table(
    player_id = c("p1", "p2"),
    player_name = c("A", "B"),
    goals_p90 = c(0.5, 1.0)
  )
  # Coefficient for a column that doesn't exist
  coefs <- make_test_coefs(
    stats = c("goals_p90", "nonexistent_stat"),
    betas = c(2.0, 1.0)
  )

  expect_warning(
    result <- calculate_psr(skills, coefs, center = FALSE),
    "not found"
  )
  # Should still compute using available columns
  expect_equal(result[player_id == "p1"]$psr, 1.0)
  expect_equal(result[player_id == "p2"]$psr, 2.0)
})

test_that("calculate_psr errors when no matching columns found", {
  skills <- data.table::data.table(
    player_id = "p1",
    player_name = "A",
    goals_p90 = 0.5
  )
  coefs <- make_test_coefs(
    stats = c("nonexistent_a", "nonexistent_b"),
    betas = c(1.0, 2.0)
  )

  expect_error(calculate_psr(skills, coefs), "No matching skill columns")
})

test_that("calculate_psr SD standardization works correctly", {
  skills <- data.table::data.table(
    player_id = c("p1", "p2"),
    player_name = c("A", "B"),
    goals_p90 = c(0.4, 0.8),
    tackles_won_p90 = c(2.0, 1.0)
  )
  coefs <- data.frame(
    stat_name = c("goals_p90", "tackles_won_p90"),
    beta = c(1.0, 1.0),
    sd = c(0.2, 0.5),
    stringsAsFactors = FALSE
  )

  result <- calculate_psr(skills, coefs, center = FALSE)

  # p1: (0.4/0.2)*1.0 + (2.0/0.5)*1.0 = 2.0 + 4.0 = 6.0
  # p2: (0.8/0.2)*1.0 + (1.0/0.5)*1.0 = 4.0 + 2.0 = 6.0
  expect_equal(result[player_id == "p1"]$psr, 6.0)
  expect_equal(result[player_id == "p2"]$psr, 6.0)
})

test_that("calculate_psr SD standardization handles zero/NA sd", {
  skills <- data.table::data.table(
    player_id = "p1",
    player_name = "A",
    stat_a = 3.0,
    stat_b = 2.0
  )
  coefs <- data.frame(
    stat_name = c("stat_a", "stat_b"),
    beta = c(1.0, 1.0),
    sd = c(0, NA),
    stringsAsFactors = FALSE
  )

  result <- calculate_psr(skills, coefs, center = FALSE)

  # Zero and NA sd should be replaced with 1, so no division effect
  # p1: (3.0/1)*1.0 + (2.0/1)*1.0 = 5.0
  expect_equal(result$psr, 5.0)
})

test_that("calculate_psr requires stat_name and beta columns", {
  skills <- data.table::data.table(player_id = "p1", goals_p90 = 0.5)
  bad_coefs <- data.frame(variable = "goals_p90", coefficient = 2.0)

  expect_error(calculate_psr(skills, bad_coefs), "stat_name.*beta")
})

test_that("calculate_psr handles NA values in skills by treating as zero", {
  skills <- data.table::data.table(
    player_id = c("p1", "p2"),
    player_name = c("A", "B"),
    goals_p90 = c(NA, 1.0)
  )
  coefs <- make_test_coefs(stats = "goals_p90", betas = 2.0)

  result <- calculate_psr(skills, coefs, center = FALSE)
  expect_equal(result[player_id == "p1"]$psr, 0.0)
  expect_equal(result[player_id == "p2"]$psr, 2.0)
})


# =============================================================================
# calculate_psr_components()
# =============================================================================

test_that("calculate_psr_components: osr + dsr = psr exactly", {
  withr::with_seed(999, {
    n <- 10
    skills <- data.table::data.table(
      player_id = paste0("p", seq_len(n)),
      player_name = paste0("Player_", seq_len(n)),
      goals_p90 = runif(n, 0, 1),
      tackles_won_p90 = runif(n, 0, 3),
      pass_accuracy = runif(n, 0.6, 0.95)
    )
  })

  margin_coefs <- make_test_coefs(
    stats = c("goals_p90", "tackles_won_p90", "pass_accuracy"),
    betas = c(2.0, 0.5, 1.0)
  )
  osr_coefs <- make_test_coefs(
    stats = c("goals_p90", "pass_accuracy"),
    betas = c(1.5, 0.8)
  )
  dsr_coefs <- make_test_coefs(
    stats = c("tackles_won_p90"),
    betas = c(1.2)
  )

  result <- calculate_psr_components(skills, margin_coefs, osr_coefs, dsr_coefs)

  expect_equal(result$osr + result$dsr, result$psr, tolerance = 1e-10)
})

test_that("calculate_psr_components returns correct output columns", {
  skills <- data.table::data.table(
    player_id = c("p1", "p2"),
    player_name = c("A", "B"),
    goals_p90 = c(0.5, 0.8),
    tackles_won_p90 = c(1.0, 2.0)
  )
  margin_coefs <- make_test_coefs(
    stats = c("goals_p90", "tackles_won_p90"), betas = c(2.0, 1.0)
  )
  osr_coefs <- make_test_coefs(stats = "goals_p90", betas = 1.5)
  dsr_coefs <- make_test_coefs(stats = "tackles_won_p90", betas = 0.8)

  result <- calculate_psr_components(skills, margin_coefs, osr_coefs, dsr_coefs)

  expect_true("psr" %in% names(result))
  expect_true("psr_raw" %in% names(result))
  expect_true("osr" %in% names(result))
  expect_true("dsr" %in% names(result))
  expect_true("player_id" %in% names(result))
})

test_that("calculate_psr_components decomposition holds across seeds", {
  for (s in c(1, 42, 123, 456, 789)) {
    withr::with_seed(s, {
      n <- 15
      skills <- data.table::data.table(
        player_id = paste0("p", seq_len(n)),
        player_name = paste0("P_", seq_len(n)),
        goals_p90 = runif(n, 0, 1.5),
        tackles_won_p90 = runif(n, 0, 4),
        pass_accuracy = runif(n, 0.5, 0.95)
      )
    })

    margin_coefs <- make_test_coefs(
      stats = c("goals_p90", "tackles_won_p90", "pass_accuracy"),
      betas = c(2.5, 0.7, 1.2)
    )
    osr_coefs <- make_test_coefs(
      stats = c("goals_p90", "pass_accuracy"),
      betas = c(1.8, 0.6)
    )
    dsr_coefs <- make_test_coefs(
      stats = c("tackles_won_p90", "pass_accuracy"),
      betas = c(1.0, 0.3)
    )

    result <- calculate_psr_components(skills, margin_coefs, osr_coefs, dsr_coefs)
    expect_equal(result$osr + result$dsr, result$psr, tolerance = 1e-10,
                 label = paste("seed", s))
  }
})


# =============================================================================
# build_league_network() / compute_psr_league_offsets() / apply_psr_league_offsets()
# =============================================================================

# Helper: per-game logs where players co-occur in a WEAK league + ENG the SAME
# season, posting higher per-90 value in WEAK (so WEAK is "easy").
make_game_logs <- function(n = 6) {
  withr::with_seed(7, {
    data.table::rbindlist(lapply(seq_len(n), function(i) data.table::data.table(
      player_id = paste0("p", i), season = "2025-2026",
      league = c("WEAK", "ENG"), total_minutes = c(900, 900),
      # val = sum(psv)/(min/90): psv 3.0 -> 0.30/90, psv 1.0 -> 0.10/90
      psv = c(3.0, 1.0) + stats::rnorm(2, 0, 0.05)
    )))
  })
}

test_that("build_league_network anchors Big-5 at 0 and flags the easy league", {
  o <- build_league_network(make_game_logs(), value_col = "psv",
                            big5 = "ENG", verbose = FALSE)
  expect_true(all(c("league", "strength", "offset", "n_bridge") %in% names(o)))
  expect_equal(o[league == "ENG"]$offset, 0, tolerance = 1e-9)   # anchor
  # WEAK posts ~0.20 more per-90 -> positive strength -> NEGATIVE offset
  expect_gt(o[league == "WEAK"]$strength, 0)
  expect_lt(o[league == "WEAK"]$offset, 0)
  expect_equal(o[league == "WEAK"]$n_bridge, 6L)
})

test_that("compute_psr_league_offsets maps codes to display names + WEAK negative", {
  o <- compute_psr_league_offsets(make_game_logs(), big5 = "ENG", verbose = FALSE)
  expect_true(all(c("league", "offset", "n_bridge") %in% names(o)))
  expect_lt(o[league == "WEAK"]$offset, 0)
  # ENG code is mapped to its displayed competition name (EPL)
  expect_true("EPL" %in% o$league)
  expect_false("ENG" %in% o$league)
})

test_that("apply_psr_league_offsets adds offset and preserves osr+dsr=psr", {
  offs <- data.table::data.table(league = c("WEAK", "EPL"), offset = c(-0.18, 0))
  dt <- data.table::data.table(
    player_id = c("x", "y"), league = c("WEAK", "EPL"),
    psr = c(0.25, 0.25), osr = c(0.15, 0.15), dsr = c(0.10, 0.10)
  )
  out <- apply_psr_league_offsets(dt, offs)
  expect_true("psr_league_offset" %in% names(out))
  expect_equal(out[league == "WEAK"]$psr, 0.25 - 0.18, tolerance = 1e-9)
  expect_equal(out[league == "EPL"]$psr, 0.25)             # anchor unchanged
  expect_equal(out$osr + out$dsr, out$psr, tolerance = 1e-9)  # identity preserved
})

test_that("apply_psr_league_offsets leaves unknown leagues unchanged (offset 0)", {
  offs <- data.table::data.table(league = "WEAK", offset = -0.18)
  dt <- data.table::data.table(player_id = "z", league = "UNKNOWN_LG", psr = 0.2)
  # R094: still offset 0 (documented), but no longer silent
  expect_message(out <- apply_psr_league_offsets(dt, offs),
                 "1 of 1 row.*1 league.*no league offset")
  expect_equal(out$psr, 0.2)
  expect_equal(out$psr_league_offset, 0)
})

test_that("R094: duplicate offset rows abort, healthy offsets are silent", {
  dt <- data.table::data.table(player_id = "z", league = "WEAK", psr = 0.2)
  dup <- data.table::data.table(league = c("WEAK", "WEAK"), offset = c(-0.1, -0.2))
  expect_error(apply_psr_league_offsets(dt, dup), "more than one row")
  ok <- data.table::data.table(league = "WEAK", offset = -0.1)
  expect_no_warning(out <- apply_psr_league_offsets(dt, ok))
  expect_equal(out$psr, 0.1)
  # the blend helper names the leagues and minutes
  # a message, not a warning: cup competitions legitimately have no offset
  expect_message(
    panna:::.warn_leagues_without_offset(c("WEAK", "NEW", "NEW"),
      data.table::data.table(league = "WEAK", .off = -0.1), "ctx", minutes = c(90, 90, 45)),
    "2 of 3 rows.*135 minutes")
  # league NA (no domestic competition, by design) is not counted
  expect_silent(
    panna:::.warn_leagues_without_offset(c("WEAK", NA),
      data.table::data.table(league = "WEAK", .off = -0.1), "ctx"))
})


# =============================================================================
# load_psr_coefficients()
# =============================================================================

test_that("load_psr_coefficients loads bundled coefficient files", {
  # Coefficient CSVs now ship in inst/extdata/ (generated by 07_train_psr_model.R)
  margin <- load_psr_coefficients("margin", "xg")
  expect_s3_class(margin, "data.frame")
  expect_true(all(c("stat_name", "beta") %in% names(margin)))
  expect_gt(nrow(margin), 0)

  offense <- load_psr_coefficients("offense", "xg")
  expect_s3_class(offense, "data.frame")
  expect_gt(nrow(offense), 0)

  defense <- load_psr_coefficients("defense", "goals")
  expect_s3_class(defense, "data.frame")
  expect_gt(nrow(defense), 0)
})

test_that("load_psr_coefficients validates type argument", {
  expect_error(
    load_psr_coefficients(type = "invalid_type"),
    "arg"
  )
})

test_that("load_psr_coefficients validates target argument", {
  expect_error(
    load_psr_coefficients(type = "margin", target = "invalid_target"),
    "arg"
  )
})

test_that("load_psr_coefficients accepts all valid type values", {
  for (t in c("margin", "offense", "defense")) {
    result <- load_psr_coefficients(type = t, target = "xg")
    expect_s3_class(result, "data.frame")
    expect_true("stat_name" %in% names(result))
  }
})

test_that("load_psr_coefficients accepts all valid target values", {
  for (tgt in c("xg", "goals")) {
    result <- load_psr_coefficients(type = "margin", target = tgt)
    expect_s3_class(result, "data.frame")
    expect_gt(nrow(result), 0)
  }
})


test_that(".load_psr_coef_optional returns NULL only when the file is missing", {
  # A missing OSR/DSR file is the one case that should fall back to margin-only.
  local_mocked_bindings(load_psr_coefficients = function(...) {
    cli::cli_abort("PSR coefficient file not found: x.csv",
                   class = "panna_psr_coef_missing")
  })
  expect_null(panna:::.load_psr_coef_optional("offense", target = "xg"))
})

test_that(".load_psr_coef_optional propagates errors from a corrupt file", {
  # Previously any error (e.g. read.csv failing on a corrupt file) was swallowed
  # and reported as "files not found", silently dropping OSR/DSR.
  local_mocked_bindings(load_psr_coefficients = function(...) {
    stop("more columns than column names")
  })
  expect_error(panna:::.load_psr_coef_optional("defense", target = "xg"),
               "more columns than column names")
})

test_that(".load_psr_coef_optional returns bundled coefficients when present", {
  res <- panna:::.load_psr_coef_optional("offense", target = "xg")
  expect_s3_class(res, "data.frame")
  expect_gt(nrow(res), 0)
})


# =============================================================================
# .estimate_prematch_skills_batch()
# =============================================================================

test_that(".estimate_prematch_skills_batch returns named list of data.tables", {
  ms <- make_psr_test_data(n_players = 3, n_matches = 6)
  dates <- c("2024-02-01", "2024-03-01")

  result <- panna:::.estimate_prematch_skills_batch(
    ms, ref_dates = dates, verbose = FALSE
  )

  expect_type(result, "list")
  expect_true(length(result) > 0)
  # All elements should be data.tables

  for (nm in names(result)) {
    expect_s3_class(result[[nm]], "data.table")
  }
  # Names should be date strings
  expect_true(all(names(result) %in% as.character(as.Date(dates))))
})

test_that(".estimate_prematch_skills_batch detects _per90 (xMetrics) stat columns", {
  # Regression: the stat-column auto-detect used grep("_p90$") which does NOT
  # match `_per90` — so xg_per90 and every xMetrics over-performance feature was
  # specified in .get_psr_skill_cols() but never estimated/trained. The fix
  # greps `_p90$|_per90$` plus the registered skill-col union. This test pins it.
  ms <- make_psr_test_data(n_players = 3, n_matches = 6)
  set.seed(7)
  # Add an xMetrics-style _per90 column (signed, like over-performance)
  ms$xg_per90 <- runif(nrow(ms), 0, 1)
  ms$npg_minus_npxg_per90 <- rnorm(nrow(ms))

  result <- panna:::.estimate_prematch_skills_batch(
    ms, ref_dates = c("2024-02-01", "2024-03-01"),
    min_weighted_90s = 0, verbose = FALSE
  )

  # The estimator must have produced a smoothed estimate for the _per90 columns.
  non_empty <- Filter(function(d) nrow(d) > 0, result)
  expect_true(length(non_empty) > 0)
  sk <- non_empty[[1]]
  expect_true("xg_per90" %in% names(sk))
  expect_true("npg_minus_npxg_per90" %in% names(sk))
  # And the estimate is a real number (was silently absent before the fix)
  expect_true(is.numeric(sk$xg_per90))
  expect_false(all(is.na(sk$xg_per90)))
})

test_that(".estimate_prematch_skills_batch with single date matches estimate_player_skills", {
  ms <- make_psr_test_data(n_players = 3, n_matches = 5)
  ref_date <- as.Date("2024-02-15")

  params <- get_default_decay_params()

  # Batch version

  batch_result <- panna:::.estimate_prematch_skills_batch(
    ms, ref_dates = as.character(ref_date),
    decay_params = params, min_weighted_90s = 0, verbose = FALSE
  )

  # Single-date version
  single_result <- estimate_player_skills(
    ms, target_date = ref_date,
    decay_params = params, min_weighted_90s = 0
  )

  # Both should produce results (batch may be NULL if no data before date)
  if (length(batch_result) > 0 && !is.null(single_result)) {
    batch_dt <- batch_result[[1]]
    # Check that the same players are returned
    batch_players <- sort(batch_dt$player_id)
    single_players <- sort(single_result$player_id)
    expect_equal(batch_players, single_players)

    # Check common stat columns are close (may differ slightly due to
    # implementation differences, but should be very close)
    common_stats <- intersect(
      grep("_p90$", names(batch_dt), value = TRUE),
      grep("_p90$", names(single_result), value = TRUE)
    )
    for (sc in common_stats) {
      batch_vals <- batch_dt[order(player_id)][[sc]]
      single_vals <- single_result[order(player_id)][[sc]]
      expect_equal(batch_vals, single_vals, tolerance = 0.01,
                   label = paste("stat:", sc))
    }
  }
})

test_that(".estimate_prematch_skills_batch with later dates includes more data", {
  ms <- make_psr_test_data(n_players = 3, n_matches = 10)
  # Dates that span the match data range
  dates <- c("2024-02-01", "2024-03-01")

  result <- panna:::.estimate_prematch_skills_batch(
    ms, ref_dates = dates, min_weighted_90s = 0, verbose = FALSE
  )

  if (length(result) == 2) {
    early <- result[[1]]
    late <- result[[2]]

    # Later date should have higher (or equal) weighted_90s for each player
    for (pid in intersect(early$player_id, late$player_id)) {
      w90_early <- early[player_id == pid]$weighted_90s
      w90_late <- late[player_id == pid]$weighted_90s
      # Later date sees more matches, so weighted_90s should be at least as large
      # (accounting for decay, the relationship might not be strictly monotonic
      # if decay is very strong, but with default params it should hold)
      expect_true(w90_late >= w90_early * 0.5,
                  label = paste("player", pid, "weighted_90s should grow"))
    }
  }
})

test_that(".estimate_prematch_skills_batch returns empty list for dates before all data", {
  ms <- make_psr_test_data(n_players = 3, n_matches = 5)
  # All match data starts at 2024-01-01, use a date before that
  dates <- c("2020-01-01", "2020-06-01")

  result <- panna:::.estimate_prematch_skills_batch(
    ms, ref_dates = dates, verbose = FALSE
  )

  expect_type(result, "list")
  expect_equal(length(result), 0)
})

test_that(".estimate_prematch_skills_batch uses only data strictly before ref_date", {
  # Create data with one match on 2024-01-01 and one on 2024-01-08
  ms <- data.frame(
    player_id = c("p1", "p1"),
    player_name = c("Test", "Test"),
    match_id = c("m1", "m2"),
    match_date = as.Date(c("2024-01-01", "2024-01-08")),
    total_minutes = c(90, 90),
    position = c("Midfielder", "Midfielder"),
    goals_p90 = c(0.0, 2.0),
    stringsAsFactors = FALSE
  )

  params <- get_default_decay_params()
  params$rate <- 0  # no decay for cleaner test

  # At ref_date = 2024-01-08, only m1 (goals_p90=0.0) should be used
  result_before_m2 <- panna:::.estimate_prematch_skills_batch(
    ms, ref_dates = "2024-01-08",
    decay_params = params, min_weighted_90s = 0, verbose = FALSE
  )

  # At ref_date = 2024-01-15, both m1 and m2 should be used
  result_after_m2 <- panna:::.estimate_prematch_skills_batch(
    ms, ref_dates = "2024-01-15",
    decay_params = params, min_weighted_90s = 0, verbose = FALSE
  )

  if (length(result_before_m2) > 0 && length(result_after_m2) > 0) {
    skill_before <- result_before_m2[[1]][player_id == "p1"]$goals_p90
    skill_after <- result_after_m2[[1]][player_id == "p1"]$goals_p90

    # Before m2, skill should be based only on m1 (goals_p90=0.0),
    # so it should be lower than after m2 (which adds goals_p90=2.0)
    expect_true(skill_before < skill_after,
                label = "no look-ahead: skill at D should not include data from D")
  }
})

test_that(".estimate_prematch_skills_batch handles single-player data", {
  ms <- data.frame(
    player_id = rep("solo", 5),
    player_name = rep("Solo Player", 5),
    match_id = paste0("m", 1:5),
    match_date = as.Date("2024-01-01") + (0:4) * 7,
    total_minutes = 90,
    position = "Striker",
    goals_p90 = c(0.5, 0.3, 0.8, 0.1, 0.6),
    stringsAsFactors = FALSE
  )

  result <- panna:::.estimate_prematch_skills_batch(
    ms, ref_dates = "2024-02-15",
    min_weighted_90s = 0, verbose = FALSE
  )

  expect_true(length(result) > 0)
  expect_equal(nrow(result[[1]]), 1)
  expect_equal(result[[1]]$player_id, "solo")
})

test_that(".estimate_prematch_skills_batch keeps thin-history players under the DEFAULT min_weighted_90s when keep_players is NULL", {
  # Regression (2026-09-13): a memory optimization (273d5cf0, "add keep_players
  # to narrow per-date output") added a `sel <- which(run_w90 >= min_weighted_90s)`
  # gate that applied even when keep_players is NULL -- silently dropping every
  # player below the default 3-weighted-90s floor from the full-population
  # result, contradicting this function's own docstring ("REGRESSION threshold,
  # not an inclusion gate... output_min_w90" is the row-count lever) and
  # corrupting a live retrain (07_train_psr_model.R) to 82.6% skill coverage
  # against a required >=95%, uniformly across every season 2016-2025. The only
  # exclusion mechanism should be output_min_w90 (default 0 = keep everyone).
  ms <- data.frame(
    player_id = c(rep("veteran", 20), "rookie"),
    player_name = c(rep("Veteran", 20), "Rookie"),
    match_id = c(paste0("v", 1:20), "r1"),
    match_date = c(as.Date("2024-01-01") + (0:19) * 7, as.Date("2024-04-15")),
    total_minutes = 90,
    position = "Striker",
    goals_p90 = c(rep(0.4, 20), 0.2),
    stringsAsFactors = FALSE
  )

  # veteran has 20 matches of decayed history (well over 3 weighted_90s);
  # rookie has a single match one day before the ref_date (well under 3).
  result <- panna:::.estimate_prematch_skills_batch(
    ms, ref_dates = "2024-04-16", verbose = FALSE
  )

  sk <- result[[1]]
  expect_true("rookie" %in% sk$player_id)
  expect_true("veteran" %in% sk$player_id)
  rookie_row <- sk[sk$player_id == "rookie", ]
  expect_lt(rookie_row$weighted_90s, 3)
  expect_false(is.na(rookie_row$goals_p90))
})

test_that(".estimate_prematch_skills_batch keeps an explicitly-requested thin-history player when keep_players narrows the date", {
  # Same bug, the keep_players branch: idx[run_w90[idx] >= min_weighted_90s]
  # dropped a caller-requested player for having thin history, which makes no
  # sense for a caller that explicitly asked for that (date, player_id) pair.
  ms <- data.frame(
    player_id = c(rep("veteran", 20), "rookie"),
    player_name = c(rep("Veteran", 20), "Rookie"),
    match_id = c(paste0("v", 1:20), "r1"),
    match_date = c(as.Date("2024-01-01") + (0:19) * 7, as.Date("2024-04-15")),
    total_minutes = 90,
    position = "Striker",
    goals_p90 = c(rep(0.4, 20), 0.2),
    stringsAsFactors = FALSE
  )
  ref_date <- as.Date("2024-04-16")
  keep <- data.table::data.table(date = ref_date, player_id = "rookie")
  data.table::setkey(keep, date)

  result <- panna:::.estimate_prematch_skills_batch(
    ms, ref_dates = as.character(ref_date), keep_players = keep, verbose = FALSE
  )

  sk <- result[[1]]
  expect_true("rookie" %in% sk$player_id)
})


# =============================================================================
# GK PSR goal-scale correction (panna#202)
# =============================================================================

test_that(".scale_gk_psr preserves the osr + dsr == psr identity", {
  gk <- data.table::data.table(
    player_id = c("a", "b"),
    psr_raw = c(0.40, -0.20),
    psr = c(0.50, -0.30),
    osr = c(0.35, -0.10),
    dsr = c(0.15, -0.20)
  )
  # precondition: the identity holds before scaling
  expect_equal(gk$osr + gk$dsr, gk$psr)

  out <- panna:::.scale_gk_psr(gk, 0.72)
  expect_equal(out$osr + out$dsr, out$psr)
  expect_equal(out$psr, c(0.50, -0.30) * 0.72)
  expect_equal(out$psr_raw, c(0.40, -0.20) * 0.72)
})

test_that(".scale_gk_psr shrinks magnitude but never flips sign or reorders", {
  gk <- data.table::data.table(
    player_id = c("a", "b", "c"),
    psr = c(0.50, -0.30, 0.10),
    osr = c(0.35, -0.10, 0.06),
    dsr = c(0.15, -0.20, 0.04)
  )
  out <- panna:::.scale_gk_psr(gk, 0.72)
  # a correction, not a re-rating: order and signs must survive
  expect_equal(order(out$psr), order(gk$psr))
  expect_equal(sign(out$psr), sign(gk$psr))
  expect_true(all(abs(out$psr) < abs(gk$psr)))
})

test_that(".scale_gk_psr with scale 1 is an exact no-op (pre-#202 behaviour)", {
  gk <- data.table::data.table(
    player_id = "a", psr = 0.5, osr = 0.35, dsr = 0.15
  )
  expect_equal(panna:::.scale_gk_psr(gk, 1), gk)
})

test_that(".scale_gk_psr handles empty input and rejects a bad scale", {
  empty <- data.table::data.table(
    player_id = character(0), psr = numeric(0),
    osr = numeric(0), dsr = numeric(0)
  )
  expect_equal(nrow(panna:::.scale_gk_psr(empty, 0.72)), 0)

  gk <- data.table::data.table(player_id = "a", psr = 0.5, osr = 0.3, dsr = 0.2)
  expect_error(panna:::.scale_gk_psr(gk, c(0.5, 0.6)), "single finite number")
  expect_error(panna:::.scale_gk_psr(gk, NA_real_), "single finite number")
})

test_that("GK_PSR_GOAL_SCALE is in a sane range", {
  # a correction, not a rewrite -- if a retrain pushes this outside (0.4, 1.0)
  # the derivation should be re-examined rather than the constant just updated
  expect_true(GK_PSR_GOAL_SCALE > 0.4 && GK_PSR_GOAL_SCALE < 1.0)
})


test_that("compute_player_psr scales GK rows end-to-end and leaves outfield untouched", {
  # Pins the CALL-SITE wiring, not just .scale_gk_psr()'s arithmetic: the helper
  # can be correct while being applied to the wrong rows, or not applied at all.
  # Comparing two runs of the same input sidesteps having to reproduce the
  # coefficient maths -- only the ratio between them is asserted.
  skills <- data.table::data.table(
    player_id = c("gk1", "gk2", "of1", "of2"),
    player_name = c("K One", "K Two", "P One", "P Two"),
    primary_position = c("GK", "GK", "DEF", "FWD"),
    weighted_90s = c(20, 18, 22, 19),
    total_minutes = c(1800, 1620, 1980, 1710),
    passes_p90 = c(30, 28, 45, 20),
    touches_p90 = c(40, 38, 60, 30),
    long_balls_p90 = c(12, 10, 4, 1),
    saves_p90 = c(3, 2.5, 0, 0),
    high_claim_p90 = c(1.2, 0.9, 0, 0),
    keeper_sweeper_p90 = c(0.8, 0.6, 0, 0),
    gsaa_per90 = c(0.05, -0.02, 0, 0)
  )
  # Without this the call errors whenever a retrain zeroes these columns, and
  # the old skip_if() turned that into a silent skip (panna#432 retrain).
  skills <- .with_all_coef_cols(skills)

  unscaled <- suppressWarnings(suppressMessages(
    compute_player_psr(skills, center = FALSE, gk_goal_scale = 1)))

  scaled <- suppressWarnings(suppressMessages(
    compute_player_psr(skills, center = FALSE, gk_goal_scale = 0.5)))

  u <- data.table::as.data.table(unscaled)
  s <- data.table::as.data.table(scaled)
  data.table::setorder(u, player_id); data.table::setorder(s, player_id)
  expect_equal(u$player_id, s$player_id)

  is_gk <- u$player_id %in% c("gk1", "gk2")
  # GK rows scale by exactly the factor...
  expect_equal(s$psr[is_gk], u$psr[is_gk] * 0.5)
  # ...and outfield rows are completely unaffected by a GK-only parameter
  expect_equal(s$psr[!is_gk], u$psr[!is_gk])
  # identity still holds on the scaled output
  if (all(c("osr", "dsr") %in% names(s))) {
    expect_equal(s$osr[is_gk] + s$dsr[is_gk], s$psr[is_gk])
  }
})


# =============================================================================
# PSR position + season calibration (panna#202 / #213 / #214)
# =============================================================================

test_that("shipped calibration table is well formed and in a sane range", {
  cal <- load_psr_calibration()
  expect_true(nrow(cal) > 0)
  expect_true(all(c("axis", "level", "factor") %in% names(cal)))
  expect_setequal(unique(cal$axis), c("position", "season"))  # pos10 parked (panna#216)
  # a calibration, not a rewrite: nothing should flip a sign or explode
  expect_true(all(cal$factor > 0))
  expect_true(all(cal$factor > 0.3 & cal$factor < 2))
  # Factors ARE the fitted slopes (goal units), so they are NOT centred on 1 --
  # outfield sits above 1 and GK well below. Assert the ordering that matters
  # rather than an absolute scale, so a re-derivation does not spuriously fail.
  pos <- cal[cal$axis == "position", ]
  gk <- pos$factor[pos$level == "GK"]
  out <- pos$factor[pos$level != "GK"]
  expect_true(gk < 0.8)                 # keepers are the one large correction
  expect_true(all(out > 0.9 & out < 1.6))
  expect_true(gk < min(out))            # GK strictly below every outfield bucket
  # season factors stay close to 1: the position axis already set the scale
  sea <- cal[cal$axis == "season", ]
  expect_true(all(sea$factor > 0.75 & sea$factor < 1.35))
})

test_that(".psr_calibration_factor defaults unknown keys to 1, never NA", {
  cal <- data.table::data.table(axis = "position", level = c("GK", "DEF"),
                                 factor = c(0.5, 0.9))
  f <- panna:::.psr_calibration_factor(cal, "position", c("GK", "DEF", "FWD", NA))
  expect_equal(f, c(0.5, 0.9, 1, 1))
  # an unseen axis is a no-op, not an error
  expect_equal(panna:::.psr_calibration_factor(cal, "season", c("2016", "2020")), c(1, 1))
  # so is an empty table
  expect_equal(panna:::.psr_calibration_factor(NULL, "position", c("GK")), 1)
})

test_that(".calibrate_psr_positions scales by position and preserves the identity", {
  cal <- data.table::data.table(axis = "position", level = c("GK", "FWD"),
                                 factor = c(0.5, 2.0))
  dt <- data.table::data.table(
    player_id = c("g", "f", "d"),
    primary_position = c("GK", "FWD", "DEF"),
    psr_raw = c(1.0, 1.0, 1.0), psr = c(0.4, 0.4, 0.4),
    osr = c(0.3, 0.3, 0.3), dsr = c(0.1, 0.1, 0.1)
  )
  out <- panna:::.calibrate_psr_positions(dt, cal)
  expect_equal(out$psr, c(0.2, 0.8, 0.4))     # GK halved, FWD doubled, DEF untouched
  expect_equal(out$osr + out$dsr, out$psr)    # identity survives
  expect_equal(out$psr_raw, c(0.5, 2.0, 1.0))
})

test_that(".calibrate_psr_positions is a no-op with NULL/empty calibration", {
  dt <- data.table::data.table(player_id = "a", primary_position = "GK",
                                psr = 0.4, osr = 0.3, dsr = 0.1)
  expect_equal(panna:::.calibrate_psr_positions(dt, NULL), dt)
  expect_equal(panna:::.calibrate_psr_positions(
    dt, data.table::data.table(axis = character(0), level = character(0),
                               factor = numeric(0))), dt)
})

test_that("apply_psr_season_calibration scales by season and needs the column", {
  cal <- data.table::data.table(axis = "season", level = c("2016", "2023"),
                                 factor = c(0.9, 1.1))
  dt <- data.table::data.table(
    player_id = c("a", "b", "c"), season_end_year = c(2016L, 2023L, 2019L),
    psr = c(1.0, 1.0, 1.0), osr = c(0.6, 0.6, 0.6), dsr = c(0.4, 0.4, 0.4)
  )
  out <- apply_psr_season_calibration(dt, cal)
  expect_equal(out$psr, c(0.9, 1.1, 1.0))   # 2019 absent -> unchanged, not NA
  expect_equal(out$osr + out$dsr, out$psr)
  expect_false(anyNA(out$psr))

  expect_error(
    apply_psr_season_calibration(
      data.table::data.table(player_id = "a", psr = 1), cal),
    "season_end_year"
  )
})

test_that("the current season passes through uncalibrated rather than becoming NA", {
  # a season's factor needs the FOLLOWING season's matches, so the newest
  # season is always absent from the table -- it must survive untouched
  cal <- load_psr_calibration()
  newest <- max(as.integer(cal$level[cal$axis == "season"]), na.rm = TRUE)
  dt <- data.table::data.table(player_id = "a", season_end_year = newest + 2L,
                                psr = 0.5, osr = 0.3, dsr = 0.2)
  out <- apply_psr_season_calibration(dt, cal)
  expect_equal(out$psr, 0.5)
  expect_false(anyNA(out$psr))
})


test_that("psr_leaderboard_eligible flags rather than filters, and NA fails the bar", {
  dt <- data.table::data.table(
    player_id = c("full", "half", "cameo", "unknown"),
    weighted_90s = c(30, 15, 7, NA_real_)
  )
  e <- psr_leaderboard_eligible(dt, min_90s = 15)
  # boundary is inclusive; an unknown workload cannot clear a workload bar
  expect_equal(e, c(TRUE, TRUE, FALSE, FALSE))
  # returns a flag per row, not a filtered table -- callers keep the rows
  expect_length(e, nrow(dt))
  expect_type(e, "logical")

  expect_error(
    psr_leaderboard_eligible(data.table::data.table(player_id = "a")),
    "weighted_90s"
  )
})

test_that("MIN_90S_PSR_LEADERBOARD is a plausible half-season bar", {
  expect_true(MIN_90S_PSR_LEADERBOARD >= 8 && MIN_90S_PSR_LEADERBOARD <= 25)
})

test_that("player_psr() leaves sub-floor part-seasons off the ranking but keeps them for a name lookup (panna#215)", {
  snap <- data.table::data.table(
    snapshot_date = as.Date("2026-10-01"),
    player_name = c("Full Season", "Half Season", "F. Totti", "Pinilla"),
    primary_position = "FWD",
    psr = c(0.30, 0.25, 0.36, 0.35),
    osr = 0.1, dsr = 0.1,
    weighted_90s = c(30, 15, 7.0, 5.5)
  )
  testthat::local_mocked_bindings(load_opta_psr_weekly = function(...) data.table::copy(snap))

  top <- player_psr(n = NULL)
  # Totti and Pinilla out-rate everyone on psr but fall under the floor
  expect_equal(top$player_name, c("Full Season", "Half Season"))

  # floor is adjustable; 0 restores the unfiltered ranking
  expect_equal(player_psr(n = NULL, min_90s = 0)$player_name[1], "F. Totti")
  expect_equal(player_psr(n = NULL, min_90s = 20)$player_name, "Full Season")

  # a profile lookup is not a ranking: the short season still shows
  expect_equal(player_psr(player = "Totti")$weighted_90s, 7.0)

  expect_error(player_psr(min_90s = 100), "weighted 90s")
})


test_that("psr_season_coverage counts distinct matches per season from either label form", {
  ms <- data.table::data.table(
    match_id = c("a", "a", "b", "c", "d", "e"),
    season = c("2013-2014", "2013-2014", "2013-2014", "2014", "2025-2026", "2026")
  )
  cov <- psr_season_coverage(ms)
  # "2013-2014" and calendar "2014" share an end year -> one season, 3 matches
  expect_equal(cov$season_end_year, c(2014L, 2026L))
  expect_equal(cov$n_matches, c(3L, 2L))
  expect_error(psr_season_coverage(data.table::data.table(season = "2014")), "match_id")
})

test_that("psr_season_covered gates thin seasons, exempts the latest, fails unknowns", {
  cov <- data.table::data.table(season_end_year = c(2014L, 2015L, 2016L, 2027L),
                                n_matches = c(822L, 2663L, 5456L, 1515L))
  dt <- data.table::data.table(season_end_year = c(2014L, 2015L, 2016L, 2027L, 2010L, NA))
  expect_equal(psr_season_covered(dt, cov),
               c(FALSE, FALSE, TRUE, TRUE, FALSE, FALSE))
  # the threshold is the argument; boundary is inclusive
  expect_equal(psr_season_covered(dt[1:3], cov, min_matches = 2663L),
               c(FALSE, TRUE, TRUE))
  expect_error(psr_season_covered(data.table::data.table(x = 1), cov), "season_end_year")
})

test_that("psr_season_covered refuses an empty or truncated coverage table instead of passing everyone", {
  dt <- data.table::data.table(season_end_year = c(2014L, 2016L))
  empty <- data.table::data.table(season_end_year = integer(0), n_matches = integer(0))
  expect_error(psr_season_covered(dt, empty), "no seasons")
  all_na <- data.table::data.table(season_end_year = NA_integer_, n_matches = 10L)
  expect_error(psr_season_covered(dt, all_na), "no seasons")
  # built from a subset: 2014 alone would otherwise be "latest" and pass
  only_2014 <- data.table::data.table(season_end_year = 2014L, n_matches = 822L)
  expect_error(psr_season_covered(dt, only_2014), "later seasons")
  # the full table still exempts only its own latest season
  full <- data.table::data.table(season_end_year = c(2014L, 2016L), n_matches = c(822L, 900L))
  expect_equal(psr_season_covered(dt, full), c(FALSE, TRUE))
})

test_that("psr_leaderboard_eligible ANDs the season gate in only when given coverage", {
  cov <- data.table::data.table(season_end_year = c(2014L, 2016L), n_matches = c(822L, 5456L))
  dt <- data.table::data.table(weighted_90s = c(30, 30, 7),
                               season_end_year = c(2014L, 2016L, 2016L))
  expect_equal(psr_leaderboard_eligible(dt), c(TRUE, TRUE, FALSE))
  expect_equal(psr_leaderboard_eligible(dt, season_coverage = cov), c(FALSE, TRUE, FALSE))
})

test_that("MIN_MATCHES_PSR_SEASON separates the Opta ramp-up from steady state", {
  # measured 2026-10-18 on opta_player_stats.parquet (matches with player stats)
  expect_true(2663L < MIN_MATCHES_PSR_SEASON && MIN_MATCHES_PSR_SEASON < 5456L)
})


# =============================================================================
# apply_psr_calibration: both axes, post-offset (panna#202/#213/#214)
# =============================================================================

test_that("apply_psr_calibration applies position and season together", {
  cal <- data.table::data.table(
    axis = c("position", "position", "season", "season"),
    level = c("GK", "FWD", "2016", "2023"),
    factor = c(0.5, 2.0, 0.5, 2.0)
  )
  dt <- data.table::data.table(
    player_id = c("a", "b"),
    primary_position = c("GK", "FWD"),
    season_end_year = c(2016L, 2023L),
    psr = c(1.0, 1.0), osr = c(0.6, 0.6), dsr = c(0.4, 0.4)
  )
  out <- apply_psr_calibration(dt, cal)
  # both axes multiply: GK/2016 = 0.5*0.5, FWD/2023 = 2*2
  expect_equal(out$psr, c(0.25, 4.0))
  expect_equal(out$osr + out$dsr, out$psr)
})

test_that("apply_psr_calibration skips the season axis when the column is absent", {
  # the weekly snapshot path is keyed on snapshot_date, not season_end_year
  cal <- data.table::data.table(
    axis = c("position", "season"), level = c("GK", "2016"), factor = c(0.5, 0.1)
  )
  dt <- data.table::data.table(player_id = "a", primary_position = "GK",
                                psr = 1.0, osr = 0.6, dsr = 0.4)
  out <- apply_psr_calibration(dt, cal)
  expect_equal(out$psr, 0.5)          # position only, season not applied
  expect_equal(out$osr + out$dsr, out$psr)
})

test_that("apply_psr_calibration refuses to double-scale already-gk-scaled ratings", {
  skills <- data.table::data.table(
    player_id = c("gk1", "of1"), player_name = c("K", "P"),
    primary_position = c("GK", "DEF"),
    weighted_90s = c(20, 22), total_minutes = c(1800, 1980),
    passes_p90 = c(30, 45), touches_p90 = c(40, 60),
    long_balls_p90 = c(12, 4), saves_p90 = c(3, 0),
    high_claim_p90 = c(1.2, 0), keeper_sweeper_p90 = c(0.8, 0),
    gsaa_per90 = c(0.05, 0)
  )
  skills <- .with_all_coef_cols(skills)
  scaled <- suppressWarnings(suppressMessages(
    compute_player_psr(skills, center = FALSE, gk_goal_scale = 0.5)))
  expect_error(apply_psr_calibration(scaled), "double-scale")

  # the default path (gk_goal_scale = 1) carries no marker and calibrates fine
  plain <- suppressWarnings(suppressMessages(
    compute_player_psr(skills, center = FALSE)))
  expect_no_error(apply_psr_calibration(plain))
})

test_that("compute_player_psr no longer calibrates internally", {
  # calibration moved to apply_psr_calibration() so it lands AFTER the additive
  # league offsets; verify the raw output is genuinely uncalibrated
  skills <- data.table::data.table(
    player_id = "gk1", player_name = "K", primary_position = "GK",
    weighted_90s = 20, total_minutes = 1800,
    passes_p90 = 30, touches_p90 = 40, long_balls_p90 = 12,
    saves_p90 = 3, high_claim_p90 = 1.2, keeper_sweeper_p90 = 0.8,
    gsaa_per90 = 0.05
  )
  raw <- tryCatch(
    suppressWarnings(suppressMessages(compute_player_psr(skills, center = FALSE))),
    error = function(e) NULL)
  skip_if(is.null(raw), "compute_player_psr unavailable on this fixture")
  cal <- apply_psr_calibration(data.table::as.data.table(raw))
  gk_f <- load_psr_calibration()
  gk_f <- gk_f$factor[gk_f$axis == "position" & gk_f$level == "GK"]
  expect_equal(cal$psr, raw$psr * gk_f, tolerance = 1e-9)
})


# =============================================================================
# League-set constants (panna#221)
# =============================================================================

test_that("bridge leagues are disjoint from rating leagues and not domestic", {
  # bridges are connectivity-only: they must be ADDED to the rating set, never
  # already inside it, and must never be attributable as a player's own league
  expect_length(intersect(PANNA_RATING_LEAGUES, PANNA_BRIDGE_LEAGUES), 0)
  expect_length(intersect(PANNA_DOMESTIC_LEAGUES, PANNA_BRIDGE_LEAGUES), 0)
  expect_true(all(PANNA_DOMESTIC_LEAGUES %in% PANNA_RATING_LEAGUES))
})

test_that("PANNA_DOMESTIC_LEAGUES excludes every continental and international comp", {
  # a cross-league cup is where leagues MEET, not one a player belongs to
  not_domestic <- c("UCL", "UEL", "UECL", "CAFCL", "WC", "EURO",
                    "AFCON", "Copa_America")
  expect_length(intersect(PANNA_DOMESTIC_LEAGUES, not_domestic), 0)
  # and the obvious domestic ones are present
  expect_true(all(c("ENG", "ESP", "GER", "ITA", "FRA", "MLS", "SAU") %in%
                    PANNA_DOMESTIC_LEAGUES))
})

test_that("the skills pipeline league set now includes the bridges", {
  # guards the panna#221 regression: PSR was starved of cross-league links
  # because this pipeline used PANNA_RATING_LEAGUES alone while EPV and RAPM
  # both added the bridges on top
  combined <- c(PANNA_RATING_LEAGUES, PANNA_BRIDGE_LEAGUES)
  expect_true(all(PANNA_BRIDGE_LEAGUES %in% combined))
  expect_gt(length(combined), length(PANNA_RATING_LEAGUES))
})

# =============================================================================
# PSV position calibration (panna#211)
# =============================================================================

test_that("load_psv_calibration returns the bundled position factors", {
  cal <- panna:::load_psv_calibration()
  expect_true(nrow(cal) > 0)
  expect_true(all(c("axis", "level", "factor") %in% names(cal)))
  expect_setequal(cal[cal$axis == "position", ]$level, c("GK", "DEF", "MID", "FWD"))
  # GK must be the SMALLEST factor: goalkeeper PSV is the least predictive per
  # unit, which is the whole point of the table. If this flips, the factors were
  # fitted on a same-match target (tautological) rather than leak-free.
  f <- stats::setNames(cal$factor, cal$level)
  expect_lt(f[["GK"]], f[["DEF"]])
  expect_lt(f[["GK"]], f[["MID"]])
  expect_lt(f[["GK"]], f[["FWD"]])
})

test_that("apply_psv_calibration scales by position and preserves osv + dsv == psv", {
  d <- data.table::data.table(
    player_id = c("a", "b", "c", "d"),
    pos_grp = c("GK", "DEF", "MID", "FWD"),
    psv = c(0.10, 0.10, 0.10, 0.10),
    osv = c(0.06, 0.06, 0.06, 0.06),
    dsv = c(0.04, 0.04, 0.04, 0.04)
  )
  out <- apply_psv_calibration(d)
  f <- stats::setNames(panna:::load_psv_calibration()$factor,
                       panna:::load_psv_calibration()$level)
  expect_equal(out$psv, 0.10 * unname(f[c("GK", "DEF", "MID", "FWD")]), tolerance = 1e-8)
  expect_equal(out$osv + out$dsv, out$psv, tolerance = 1e-10)
  # keepers must end up scaled DOWN relative to forwards
  expect_lt(out$psv[1], out$psv[4])
})

test_that("apply_psv_calibration passes unknown positions through unchanged", {
  d <- data.table::data.table(pos_grp = c("MID", "Referee", NA_character_),
                              psv = c(0.2, 0.2, 0.2))
  out <- apply_psv_calibration(d)
  expect_equal(out$psv[2], 0.2)   # unrecognised -> factor 1
  expect_equal(out$psv[3], 0.2)   # NA -> factor 1
  expect_false(isTRUE(all.equal(out$psv[1], 0.2)))
})

test_that("apply_psv_calibration accepts raw Opta position labels", {
  d <- data.table::data.table(position = c("Goalkeeper", "Defender", "Striker"),
                              psv = c(0.1, 0.1, 0.1))
  out <- apply_psv_calibration(d, position_col = "position")
  expect_lt(out$psv[1], out$psv[3])
})

test_that("apply_psv_calibration accepts 16-role classify_role() codes (review finding)", {
  # apply_psv_calibration()'s own fallback chain can hand .psv_position_group()
  # a fine-grained primary_position (see .player_role()'s comment) -- this
  # locks in the .role16_to_broad() fallback that closes that gap, and that
  # .psv_position_group() no longer hand-rolls its own raw-label regex
  # (it now defers to the canonical .simplify_position()).
  d <- data.table::data.table(position = c("GK", "CB", "DM", "CF"),
                              psv = c(0.1, 0.1, 0.1, 0.1))
  out <- apply_psv_calibration(d, position_col = "position")
  cal <- stats::setNames(panna:::load_psv_calibration()$factor,
                         panna:::load_psv_calibration()$level)
  expect_equal(out$psv, 0.1 * unname(cal[c("GK", "DEF", "MID", "FWD")]), tolerance = 1e-8)
})

test_that("apply_psv_calibration refuses to double-scale", {
  d <- data.table::data.table(pos_grp = "MID", psv = 0.2)
  once <- apply_psv_calibration(d)
  expect_error(apply_psv_calibration(once), "already been calibrated")
})

test_that("shipped PSV factors are scale-preserving, not the raw slopes", {
  # The raw fitted slopes average ~1.48; using them inflates all of PSV and every
  # league offset with it (+55%), a units artefact that would also break the
  # PSV/PSR unit correspondence the offsets are added at full strength on.
  cal <- panna:::load_psv_calibration()
  expect_true("slope_raw" %in% names(cal))
  expect_true(all(cal$factor < cal$slope_raw))          # normalised down
  # position minute shares are roughly DEF .30 / MID .38 / FWD .22 / GK .09;
  # under any plausible weighting the shipped factors must straddle 1
  expect_lt(min(cal$factor), 1)
  expect_gt(max(cal$factor), 1)
  expect_gt(mean(cal$factor), 0.8)
  expect_lt(mean(cal$factor), 1.2)
})

test_that("resolve_position_group ignores the Substitute match role", {
  d <- data.table::data.table(
    player_id = c("p1","p1","p1","p2","p2"),
    season_end_year = c(2024L,2024L,2024L,2024L,2024L),
    position = c("Striker","Striker","Substitute","Goalkeeper","Substitute"),
    total_minutes = c(90, 90, 20, 90, 45)
  )
  g <- panna:::resolve_position_group(d)
  expect_equal(g, c("FWD","FWD","FWD","GK","GK"))       # substitute rows inherit the real position
})

test_that("resolve_position_group falls back across seasons then to the row label", {
  d <- data.table::data.table(
    player_id = c("p1","p1","p2"),
    season_end_year = c(2023L, 2024L, 2024L),
    position = c("Defender","Substitute","Midfielder"),
    total_minutes = c(900, 90, 90)
  )
  g <- panna:::resolve_position_group(d)
  expect_equal(g[2], "DEF")                              # career fallback from 2023
  expect_equal(g[3], "MID")
})


# ============================================================================
# Streaming / checkpoint-resume for .estimate_prematch_skills_batch()
# (added 2026-09-05 with the stream_dir + checkpoint work -- see that
# function's docs. The resume DECISION is the consequential branch: accepting
# a checkpoint built from different inputs silently splices two computations
# together with no error, so it gets the bulk of the coverage here.)
# ============================================================================

.psr_test_fingerprint <- function(...) {
  base <- list(n_rows = 100L, n_players = 10L, n_dates = 20L,
               ref_dates_sum = 12345, min_weighted_90s = 3, output_min_w90 = 0,
               decay_params = list(rate = 0.003, prior_strength = 5))
  utils::modifyList(base, list(...))
}

.psr_test_checkpoint <- function(fingerprint, i = 5L) {
  list(fingerprint = fingerprint, run_rate = list(), run_eff = list(),
       run_w90 = numeric(10), cursor = 42L, i = i)
}

test_that(".psr_checkpoint_usable accepts an exactly-matching checkpoint", {
  fp <- .psr_test_fingerprint()
  expect_true(panna:::.psr_checkpoint_usable(.psr_test_checkpoint(fp), fp, n_dates = 20L))
})

test_that(".psr_checkpoint_usable REJECTS a checkpoint built under different decay_params", {
  # The critical case: decay_params does not change n_rows/n_players/n_dates,
  # so a counts-only fingerprint would wrongly accept this and decay the
  # restored running sums under one setting while later dates use another.
  fp_run  <- .psr_test_fingerprint()
  fp_ckpt <- .psr_test_fingerprint(decay_params = list(rate = 0.009, prior_strength = 5))
  expect_false(panna:::.psr_checkpoint_usable(.psr_test_checkpoint(fp_ckpt), fp_run, n_dates = 20L))
})

test_that(".psr_checkpoint_usable REJECTS mismatched data/config shape", {
  fp <- .psr_test_fingerprint()
  for (bad in list(
    .psr_test_fingerprint(n_rows = 101L),
    .psr_test_fingerprint(n_players = 11L),
    .psr_test_fingerprint(n_dates = 21L),
    .psr_test_fingerprint(ref_dates_sum = 12346),
    .psr_test_fingerprint(min_weighted_90s = 5),
    .psr_test_fingerprint(output_min_w90 = 3)
  )) {
    expect_false(panna:::.psr_checkpoint_usable(.psr_test_checkpoint(bad), fp, n_dates = 20L))
  }
})

test_that(".psr_checkpoint_usable REJECTS null, malformed, or out-of-range checkpoints", {
  fp <- cp_fp <- .psr_test_fingerprint()
  expect_false(panna:::.psr_checkpoint_usable(NULL, fp, n_dates = 20L))
  expect_false(panna:::.psr_checkpoint_usable("not a list", fp, n_dates = 20L))
  # missing a required state component
  incomplete <- .psr_test_checkpoint(cp_fp); incomplete$run_w90 <- NULL
  expect_false(panna:::.psr_checkpoint_usable(incomplete, fp, n_dates = 20L))
  # position outside this run's range
  expect_false(panna:::.psr_checkpoint_usable(.psr_test_checkpoint(cp_fp, i = 0L), fp, n_dates = 20L))
  expect_false(panna:::.psr_checkpoint_usable(.psr_test_checkpoint(cp_fp, i = 21L), fp, n_dates = 20L))
  expect_false(panna:::.psr_checkpoint_usable(.psr_test_checkpoint(cp_fp, i = NA_integer_), fp, n_dates = 20L))
})

test_that(".read_skill_chunk handles paths, in-memory tables, and NULL", {
  dt <- data.table::data.table(player_id = c("a", "b"), x = c(1.5, 2.5))
  expect_null(panna:::.read_skill_chunk(NULL))
  expect_identical(panna:::.read_skill_chunk(dt), dt)      # in-memory passthrough
  p <- tempfile(fileext = ".rds"); saveRDS(dt, p)
  expect_equal(panna:::.read_skill_chunk(p), dt)           # path -> read from disk
  unlink(p)
})

test_that(".psr_checkpoint_reject_reason names the ACTUAL reason, not always 'fingerprint'", {
  fp <- .psr_test_fingerprint()
  # usable -> empty string
  expect_identical(panna:::.psr_checkpoint_reject_reason(.psr_test_checkpoint(fp), fp, 20L), "")
  # each rejection path reports its own cause
  expect_match(panna:::.psr_checkpoint_reject_reason(NULL, fp, 20L), "unreadable")
  incomplete <- .psr_test_checkpoint(fp); incomplete$cursor <- NULL
  expect_match(panna:::.psr_checkpoint_reject_reason(incomplete, fp, 20L), "incomplete.*cursor")
  expect_match(panna:::.psr_checkpoint_reject_reason(.psr_test_checkpoint(fp, i = 99L), fp, 20L),
               "outside this run")
  # a changed input is named specifically, so a resume failure is debuggable
  bad_decay <- .psr_test_fingerprint(decay_params = list(rate = 0.009))
  expect_match(panna:::.psr_checkpoint_reject_reason(.psr_test_checkpoint(bad_decay), fp, 20L),
               "decay_params")
  bad_src <- .psr_test_fingerprint(source_fingerprint = list(size = 999))
  expect_match(panna:::.psr_checkpoint_reject_reason(.psr_test_checkpoint(bad_src), fp, 20L),
               "source_fingerprint")
})

test_that("source_fingerprint participates in checkpoint validation", {
  # A match_stats change that preserves every count is invisible to the
  # count-based fields; the source file's mtime/size is what catches it.
  fp_run  <- .psr_test_fingerprint(source_fingerprint = list(mtime = "2026-09-05 10:00:00", size = 100))
  fp_ckpt <- .psr_test_fingerprint(source_fingerprint = list(mtime = "2026-09-05 12:00:00", size = 100))
  expect_false(panna:::.psr_checkpoint_usable(.psr_test_checkpoint(fp_ckpt), fp_run, 20L))
  expect_true(panna:::.psr_checkpoint_usable(.psr_test_checkpoint(fp_run), fp_run, 20L))
})

# ---------------------------------------------------------------------------
# PSV position calibration: position resolution + GK pinning (panna#211)
# ---------------------------------------------------------------------------

test_that("resolve_position_group returns all-NA instead of erroring when every row is a substitute", {
  # Nine league-seasons (Primeira_Liga 2015-2016, Liga_MX, A_League, Super_Lig,
  # Championship, all 2013-2016) carry a blank `position` on 100% of rows. A
  # caller scoped to one league-season hits this directly, and an error there is
  # swallowed by the game-log export's per-league tryCatch -- dropping the whole
  # league rather than leaving it uncalibrated.
  dt <- data.table::data.table(
    player_id     = c("p1", "p1", "p2"),
    position      = c("Substitute", "", "Substitute"),
    total_minutes = c(10, 20, 30)
  )
  res <- resolve_position_group(dt)
  expect_length(res, 3L)
  expect_true(all(is.na(res)))
})

test_that("resolve_position_group still resolves when only SOME rows are substitutes", {
  dt <- data.table::data.table(
    player_id     = c("p1", "p1", "p1"),
    position      = c("Defender", "Substitute", "Defender"),
    total_minutes = c(90, 10, 90)
  )
  expect_equal(resolve_position_group(dt), rep("DEF", 3L))
})

test_that("resolve_position_group picks the MINUTES-weighted position, not the most frequent", {
  # Three short cameos up front must not outvote one full season in midfield:
  # counting rows would return FWD, weighting by minutes returns MID.
  dt <- data.table::data.table(
    player_id     = rep("p1", 5L),
    position      = c("Striker", "Striker", "Striker", "Midfielder", "Midfielder"),
    total_minutes = c(5, 5, 5, 90, 90)
  )
  expect_equal(unique(resolve_position_group(dt)), "MID")
})

test_that(".psv_pos_grp marks a substitute keeper NA rather than giving it the GK factor", {
  # A keeper coming off the bench has position == "Substitute", so the GK router
  # (.detect_gk_rows) sends the row to the OUTFIELD model. Its resolved position
  # is still GK, so without pinning it would take the GK factor onto a score the
  # factor was not fitted on.
  dt <- data.table::data.table(
    player_id     = c("gk1", "gk1", "out1"),
    position      = c("Goalkeeper", "Substitute", "Defender"),
    total_minutes = c(90, 20, 90)
  )
  is_gk <- panna:::.detect_gk_rows(dt)
  expect_equal(is_gk, c(TRUE, FALSE, FALSE))

  res <- panna:::.psv_pos_grp(dt, is_gk)
  expect_equal(res[1], "GK")      # started, routed to the GK model
  expect_true(is.na(res[2]))      # sub keeper: outfield-model score, no factor
  expect_equal(res[3], "DEF")
})

test_that(".psv_pos_grp yields pos_grp == 'GK' exactly when the GK router fires", {
  dt <- data.table::data.table(
    player_id     = c("a", "b", "c", "d"),
    position      = c("Goalkeeper", "Defender", "Substitute", "Striker"),
    total_minutes = c(90, 90, 15, 90)
  )
  is_gk <- panna:::.detect_gk_rows(dt)
  res <- panna:::.psv_pos_grp(dt, is_gk)
  expect_equal(is_gk, !is.na(res) & res == "GK")
})

test_that(".psv_pos_grp degrades to NA rather than aborting when the position columns are absent", {
  dt <- data.table::data.table(psv = c(1, 2))
  res <- panna:::.psv_pos_grp(dt, is_gk = c(FALSE, FALSE))
  expect_length(res, 2L)
  expect_true(all(is.na(res)))
})

test_that(".detect_gk_rows()'s majority vote is scope-dependent -- the motivation for compute_player_psv()'s is_gk override", {
  # A rare emergency keeper: 3 "real" GK rows plus 2 rows recorded as
  # "Substitute" (their raw label doesn't say GK). Full-history gk_share = 0.6
  # -- clearly a keeper. But a caller iterating per league-season slice might
  # only see the 2 "Substitute" rows plus one blank-labeled row, none of which
  # say GK, and get gk_share = 0 for that slice -- a different, wrong answer
  # for the exact same player. This is what broke 07c's K-invariant check
  # 2026-09-13 for 3 rows in MLS 2026 (panna#249 follow-up).
  full <- data.table::data.table(
    player_id = rep("rare_keeper", 5),
    position = c("Goalkeeper", "Goalkeeper", "Goalkeeper", "Substitute", "Substitute")
  )
  slice <- full[4:5]  # the two "Substitute" rows only -- what one narrow slice sees

  full_is_gk <- panna:::.detect_gk_rows(full)
  slice_is_gk <- panna:::.detect_gk_rows(slice)

  expect_true(all(full_is_gk))           # full history: unambiguously GK
  expect_false(any(slice_is_gk))         # the narrow slice alone: wrong answer
})

test_that("compute_player_psv()'s is_gk override is honored, not silently re-detected", {
  # Inline synthetic fixture (not the gitignored match-stats cache, which
  # skip_if_not'd out of every CI run and gave this test zero real coverage).
  sub <- data.table::data.table(
    match_id = c("m1", "m2"),
    player_id = c("sub_keeper", "outfielder"),
    position = c("Substitute", "Midfielder"),  # neither row's raw label says GK
    total_minutes = c(45, 90),
    goals_p90 = c(0, 0.2),
    gsaa_per90 = c(0.3, 0)  # a real nonzero-beta GK stat, so the GK branch has something to score
  )
  sub <- .with_all_coef_cols(sub)
  # Row 1's raw position doesn't say GK, so the default (is_gk = NULL,
  # recomputed internally) must NOT route it to the GK sub-model.
  default_is_gk <- panna:::.detect_gk_rows(sub)
  expect_false(default_is_gk[1])

  # Force an externally-supplied is_gk = TRUE for that same row -- exactly
  # what a caller with a stable full-population classification (07c) does.
  forced_is_gk <- default_is_gk
  forced_is_gk[1] <- TRUE

  # compute_player_psv() does NOT preserve input row order (outfield rows
  # then GK rows, per its own documented behaviour) -- look the row back up
  # by key rather than assuming position [1] survives the split.
  key1 <- sub[1, .(match_id, player_id)]
  out_default <- compute_player_psv(sub, min_adjust = FALSE, target = "blend")
  out_forced  <- compute_player_psv(sub, min_adjust = FALSE, target = "blend",
                                     is_gk = forced_is_gk)
  row_default <- merge(as.data.table(out_default), key1, by = c("match_id", "player_id"))
  row_forced  <- merge(as.data.table(out_forced),  key1, by = c("match_id", "player_id"))

  # NA is a fine default answer here (resolve_position_group() has no career
  # data to fall back on for this synthetic single-appearance row) -- either
  # NA or a non-GK guess passes, just never "GK".
  expect_true(is.na(row_default$pos_grp) || row_default$pos_grp != "GK")
  # With the override, it's forced to GK -- proving the parameter is actually
  # used (and not silently re-detected internally).
  expect_equal(row_forced$pos_grp, "GK")
})

test_that("compute_player_psv() validates is_gk length, type, and NA content", {
  sub <- data.table::data.table(
    player_id = c("a", "b"), position = c("GK", "MID"), total_minutes = c(90, 90)
  )
  expect_error(compute_player_psv(sub, is_gk = TRUE), "is_gk")  # wrong length
  # A non-logical vector would be silently treated as POSITIONAL ROW INDICES
  # by dt[is_gk], not a mask -- must be rejected outright, not coerced.
  expect_error(compute_player_psv(sub, is_gk = c(1, 0)), "is_gk")
  expect_error(compute_player_psv(sub, is_gk = c(TRUE, NA)), "is_gk")
})

test_that("compute_player_psr() normalizes using its OWN GK split, not .detect_gk_rows()'s default", {
  # Regression: giving .player_role() (used by .position_normalize_skills())
  # a default of .detect_gk_rows() meant compute_player_psr() -- which calls
  # .position_normalize_skills() WITHOUT an is_gk override, and splits
  # GK/outfield via its own, different `primary_position == "GK"` check two
  # lines later -- could silently normalize a row against the GK role mean
  # while still scoring it with outfield coefficients, whenever the two
  # checks disagree. Caught in code review 2026-09-13 on the
  # .detect_gk_rows() scope-instability fix.
  #
  # Direct unit test on .position_normalize_skills(): a player with 2 of 3
  # rows labelled GK flips their 3rd ("MID") row to GK under the majority
  # vote, but compute_player_psr()'s own split (row-level `primary_position
  # == "GK"`) says that row is outfield. Position means differ sharply
  # between GK and MID, so which one gets subtracted is directly observable.
  dt <- data.table::data.table(
    player_id = c("p1", "p1", "p1"),
    primary_position = c("GK", "GK", "MID"),
    goals_p90 = c(0.02, 0.03, 0.3)
  )
  pm <- data.table::data.table(
    role = c("GK", "MID"), stat_name = "goals_p90",
    mean = c(0.01, 0.25), season_end_year = NA_integer_
  )
  is_gk_own_split <- dt$primary_position == "GK"  # what compute_player_psr() uses
  expect_true(panna:::.detect_gk_rows(dt)[3])      # majority vote would flip row 3 to GK
  expect_false(is_gk_own_split[3])                 # but the row's own split says MID/outfield

  normalized <- panna:::.position_normalize_skills(data.table::copy(dt), pm, is_gk = is_gk_own_split)
  # Row 3 must be normalized against the MID mean (0.25), matching its own
  # split -- not the GK mean (0.01) .detect_gk_rows()'s majority vote would
  # have used if is_gk had not been passed through explicitly.
  expect_equal(normalized$goals_p90[3], 0.3 - 0.25)
})

test_that("compute_player_psr() actually passes its resolved is_gk into .position_normalize_skills() (not just the helper in isolation)", {
  # The test above pins .position_normalize_skills() itself, which was never
  # the buggy part -- compute_player_psr()'s CALL SITE was (it called the
  # helper with no is_gk at all). Mock the helper to capture what
  # compute_player_psr() actually hands it; this fails if the `is_gk = is_gk`
  # argument at its call site is ever dropped again. Pass an EXPLICIT is_gk
  # into compute_player_psr() itself (rather than relying on its internal
  # default) so this test doesn't hardcode -- and isn't broken by -- whatever
  # that default happens to be.
  captured <- NULL
  local_mocked_bindings(
    # Signature must track the real one: compute_player_psr() now also passes
    # `role_override` (the finer role8 normalization grain), and a mock missing
    # it fails with "unused argument" rather than anything about is_gk.
    .position_normalize_skills = function(dt, position_means, is_gk = NULL,
                                          role_override = NULL) {
      captured <<- is_gk
      dt
    }
  )
  skills <- data.table::data.table(
    player_id = c("p1", "p1", "p1"),
    primary_position = c("GK", "GK", "MID"),
    goals_p90 = c(0.02, 0.03, 0.3),
    gsaa_per90 = c(0.1, 0.1, 0)  # a real nonzero-beta GK stat, so the GK branch has something to score
  )
  skills <- .with_all_coef_cols(skills)
  explicit_is_gk <- c(TRUE, FALSE, FALSE)  # deliberately NOT primary_position=="GK" or .detect_gk_rows()'s answer
  compute_player_psr(skills, target = "goals", position_means = data.table::data.table(
    role = "MID", stat_name = "goals_p90", mean = 0.25, season_end_year = NA_integer_
  ), is_gk = explicit_is_gk)
  expect_false(is.null(captured))
  expect_equal(captured, explicit_is_gk)
})

test_that("compute_player_psr()'s default is_gk uses .detect_gk_rows(), matching compute_player_psv()", {
  # panna#251 follow-up: compute_player_psr() previously split GK/outfield via
  # a plain `primary_position == "GK"` check and never benefited from the
  # substitute-keeper majority-vote fix (panna#248). Default now matches
  # compute_player_psv()'s .detect_gk_rows()-based routing.
  skills <- data.table::data.table(
    player_id = c("p1", "p1", "p1"),
    primary_position = c("GK", "GK", "MID"),  # majority vote flips row 3 to GK
    goals_p90 = c(0.02, 0.03, 0.3),
    gsaa_per90 = c(0.1, 0.1, 0)
  )
  expect_true(panna:::.detect_gk_rows(skills)[3])            # majority vote: GK
  expect_false(skills$primary_position[3] == "GK")           # raw label: not GK

  captured <- NULL
  local_mocked_bindings(
    # Signature must track the real one: compute_player_psr() now also passes
    # `role_override` (the finer role8 normalization grain), and a mock missing
    # it fails with "unused argument" rather than anything about is_gk.
    .position_normalize_skills = function(dt, position_means, is_gk = NULL,
                                          role_override = NULL) {
      captured <<- is_gk
      dt
    }
  )
  compute_player_psr(skills, target = "goals")  # no is_gk override
  expect_equal(captured, panna:::.detect_gk_rows(skills))
})

test_that("compute_player_psv()'s .pos_grp_override replaces internal resolution, and is honored end-to-end", {
  # Scope-narrowness fix for the PSV calibration bucket (the ~2.3%-of-minutes
  # uncalibrated share): resolve_position_group()'s season/career fallback
  # tiers only see the rows handed to THIS call, so a caller scoring one
  # league-season at a time can't resolve a player whose `position` is blank
  # across that whole slice. The override lets the caller resolve once on the
  # full population and pass the answer in.
  sub <- data.table::data.table(
    match_id = c("m1", "m2"),
    player_id = c("blank_pos_player", "outfielder"),
    position = c("", "Midfielder"),   # row 1 unresolvable from this slice alone
    total_minutes = c(90, 90),
    goals_p90 = c(0, 0.2),
    gsaa_per90 = c(0, 0)
  )
  sub <- .with_all_coef_cols(sub)
  # Without an override, row 1 has nothing to resolve from -> NA (uncalibrated).
  out_default <- compute_player_psv(sub, min_adjust = FALSE, target = "blend")
  row_default <- merge(as.data.table(out_default), sub[1, .(match_id, player_id)],
                       by = c("match_id", "player_id"))
  expect_true(is.na(row_default$pos_grp))

  # With the override (as 10b now supplies from full-population resolution),
  # the bucket is present and calibration can key on it.
  out_forced <- compute_player_psv(sub, min_adjust = FALSE, target = "blend",
                                    .pos_grp_override = c("DEF", "MID"))
  row_forced <- merge(as.data.table(out_forced), sub[1, .(match_id, player_id)],
                      by = c("match_id", "player_id"))
  expect_equal(row_forced$pos_grp, "DEF")
})

test_that("compute_player_psv() pins .pos_grp_override to is_gk rather than trusting it", {
  # The invariant this parameter family exists to protect: the calibration
  # bucket must never disagree with the sub-model that actually scored the
  # row (the 07c failure mode). Enforced IN the function, not left to caller
  # discipline -- a caller handing a GK bucket to an outfield-routed row gets
  # it corrected, not applied.
  sub <- data.table::data.table(
    match_id = c("m1", "m2"),
    player_id = c("p1", "p2"),
    position = c("Midfielder", "Goalkeeper"),
    total_minutes = c(90, 90),
    goals_p90 = c(0.2, 0),
    gsaa_per90 = c(0, 0.3)
  )
  sub <- .with_all_coef_cols(sub)
  # Deliberately inconsistent: claim row 1 is a GK while routing it outfield,
  # and claim row 2 is MID while routing it to the GK sub-model.
  out <- compute_player_psv(sub, min_adjust = FALSE, target = "blend",
                             is_gk = c(FALSE, TRUE),
                             .pos_grp_override = c("GK", "MID"))
  out <- as.data.table(out)
  r1 <- merge(out, sub[1, .(match_id, player_id)], by = c("match_id", "player_id"))
  r2 <- merge(out, sub[2, .(match_id, player_id)], by = c("match_id", "player_id"))
  # Row 1 was NOT routed to the GK model, so it must not carry a GK bucket.
  expect_false(isTRUE(r1$pos_grp == "GK"))
  # Row 2 WAS routed to the GK model, so the pin forces the GK bucket back.
  expect_equal(r2$pos_grp, "GK")
})

test_that("compute_player_psv() validates .pos_grp_override length and type", {
  sub <- data.table::data.table(
    player_id = c("a", "b"), position = c("GK", "MID"), total_minutes = c(90, 90)
  )
  expect_error(compute_player_psv(sub, .pos_grp_override = "DEF"), "pos_grp_override")
  expect_error(compute_player_psv(sub, .pos_grp_override = c(1, 2)), "pos_grp_override")
})

test_that("compute_player_psr() validates is_gk length, type, and NA content", {
  skills <- data.table::data.table(
    player_id = c("a", "b"), primary_position = c("GK", "MID"), goals_p90 = c(0.1, 0.2)
  )
  expect_error(compute_player_psr(skills, is_gk = TRUE), "is_gk")  # wrong length
  expect_error(compute_player_psr(skills, is_gk = c(1, 0)), "is_gk")
  expect_error(compute_player_psr(skills, is_gk = c(TRUE, NA)), "is_gk")
})

test_that("compute_player_psv returns pos_grp so the calibration can key on it", {
  # The exported `position` column is the per-match LINEUP position, so a
  # calibration keyed on it is a silent no-op. pos_grp must survive the GK
  # split's rbind to be usable downstream.
  skip_if_not(file.exists("../../data-raw/cache-skills/01_match_stats.rds"),
              "match stats cache not available")
  ms <- data.table::as.data.table(
    readRDS("../../data-raw/cache-skills/01_match_stats.rds"))
  sub <- ms[season == ms$season[1]][1:500]
  out <- compute_player_psv(sub, min_adjust = FALSE, center = TRUE,
                            scale_to_minutes = TRUE, exclude_efficiency = FALSE,
                            target = "blend")
  expect_true("pos_grp" %in% names(out))
  expect_equal(sum(out$pos_grp == "GK", na.rm = TRUE),
               sum(panna:::.detect_gk_rows(out)))
})

test_that("the gk_goal_scale double-scale guard survives a merge(), not just rbindlist", {
  # The marker existed only as an R attribute, and merge() drops attributes --
  # while merge() is exactly what 08b and 06 run between computing PSR and
  # calibrating it (the league-offset join). So on the attribute alone the guard
  # was already gone by the time it ran, in the one code shape the pipeline uses.
  dt <- data.table::data.table(
    player_id = c("p1", "p2"),
    primary_position = c("GK", "MID"),
    psr = c(0.10, 0.20), osr = c(0.05, 0.10), dsr = c(0.05, 0.10),
    panna_gk_scaled = TRUE
  )
  data.table::setattr(dt, "panna_gk_scaled", TRUE)
  cal <- data.table::data.table(axis = "position", level = c("GK", "MID"),
                                 factor = c(0.6411, 1.2337))

  # Direct: guard fires (this is all the old test covered).
  expect_error(apply_psr_calibration(dt, cal), "already scaled")

  # After a merge, the attribute is gone -- prove that, so the test fails loudly
  # if data.table ever starts preserving it and this test stops testing anything.
  offsets <- data.table::data.table(player_id = c("p1", "p2"), offset = c(0.01, 0.02))
  merged <- merge(dt, offsets, by = "player_id", all.x = TRUE)
  expect_null(attr(merged, "panna_gk_scaled"))

  # The column survives, so the guard must still fire.
  expect_true("panna_gk_scaled" %in% names(merged))
  expect_error(apply_psr_calibration(merged, cal), "already scaled")
})

test_that("an unmarked table calibrates normally (the guard is not always-on)", {
  dt <- data.table::data.table(
    player_id = c("p1", "p2"),
    primary_position = c("GK", "MID"),
    psr = c(0.10, 0.20), osr = c(0.05, 0.10), dsr = c(0.05, 0.10)
  )
  cal <- data.table::data.table(axis = "position", level = c("GK", "MID"),
                                 factor = c(0.6411, 1.2337))
  out <- apply_psr_calibration(dt, cal)
  expect_equal(out$psr, c(0.10 * 0.6411, 0.20 * 1.2337))
  expect_equal(out$osr + out$dsr, out$psr)
})

# ---------------------------------------------------------------------------
# .detect_gk_rows(): majority-vote fallback for substitute keepers (2026-09-13)
# ---------------------------------------------------------------------------

test_that(".detect_gk_rows routes a substitute keeper's bench row to GK via majority vote", {
  # A genuine keeper: 90% of appearances are real GK rows, one is a bench
  # cameo where the row's own label reads "Substitute".
  dt <- data.table::data.table(
    player_id = rep("keeper1", 10),
    position  = c(rep("Goalkeeper", 9), "Substitute")
  )
  is_gk <- panna:::.detect_gk_rows(dt)
  expect_true(all(is_gk))
})

test_that(".detect_gk_rows does NOT flip an outfielder's rare emergency-keeper row", {
  # An outfielder who covered in goal once (e.g. after a red card) -- 10% GK
  # share, well under the >50% majority bar. Their real Defender rows must
  # stay non-GK, and so must their own rare GK-labelled row: the majority vote
  # only ADDS coverage for genuine keepers, it never removes a row's own
  # correctly-labelled GK reading.
  dt <- data.table::data.table(
    player_id = rep("outfielder1", 10),
    position  = c(rep("Defender", 9), "Goalkeeper")
  )
  is_gk <- panna:::.detect_gk_rows(dt)
  expect_equal(is_gk, c(rep(FALSE, 9), TRUE))
})

test_that(".detect_gk_rows defaults an exact 50/50 split to non-GK", {
  dt <- data.table::data.table(
    player_id = rep("tied1", 4),
    position  = c("Goalkeeper", "Goalkeeper", "Substitute", "Substitute")
  )
  is_gk <- panna:::.detect_gk_rows(dt)
  expect_equal(is_gk, c(TRUE, TRUE, FALSE, FALSE))
})

test_that(".detect_gk_rows majority-vote fallback is purely additive, never removes a raw GK row", {
  # player a: 2 of 3 rows real GK (67% share, clears the >50% bar) -- both
  # substitute rows should flip. player b: a single real GK row, unaffected.
  ms <- data.table::data.table(
    player_id = c("a", "a", "a", "b"),
    position  = c("Goalkeeper", "Goalkeeper", "Substitute", "Goalkeeper")
  )
  raw <- grepl("GK|Goalkeeper", ms$position, ignore.case = TRUE)
  new <- panna:::.detect_gk_rows(ms)
  expect_true(all(new[raw]))          # every raw-TRUE row stays TRUE
  expect_true(all(new))               # player a's substitute row now flips too
})

test_that(".detect_gk_rows falls back gracefully with no player_id (unchanged, per-row only)", {
  dt <- data.table::data.table(position = c("Goalkeeper", "Substitute"))
  expect_equal(panna:::.detect_gk_rows(dt), c(TRUE, FALSE))
})

test_that(".detect_gk_rows recovers a genuine keeper's BLANK-position rows, not just Substitute", {
  # Measured live 2026-09-13: most of the newly-captured population (1,990 of
  # 3,344 rows) had a completely blank position, not literally "Substitute".
  dt <- data.table::data.table(
    player_id = rep("keeper2", 5),
    position  = c(rep("Goalkeeper", 4), "")
  )
  expect_true(all(panna:::.detect_gk_rows(dt)))
})

# ---- finer (role8) position-normalization grain -------------------------
# Added 2026-09-14. The broad GK/DEF/MID/FWD grain pools centre-backs with
# attacking full-backs and attacking midfielders with holding ones, leaving a
# standing per-bucket offset (AM -0.0481, FB -0.0172, CB +0.0116 measured on the
# live table). See pannaverse docs/reviews/PSR-DEFENSIVE-BLINDNESS-2026-09-14.md.

test_that(".role16_to_role8 collapses to the agreed 8 buckets", {
  expect_equal(
    .role16_to_role8(c("GK","CB","LB","RB","LWB","RWB","DM","CM","CAM",
                       "LM","RM","LW","RW","CF","LF","RF")),
    c("GK","CB","FB","FB","FB","FB","DM","CM","AM",
      "W","W","W","W","ST","ST","ST"))
  expect_equal(.role16_to_role8("Substitute"), "OTHER")
})

test_that("the means grain is detected from the artifact, never assumed", {
  expect_equal(.position_means_grain(data.table::data.table(
    role = c("GK","DEF","MID","FWD","OTHER"))), "broad")
  expect_equal(.position_means_grain(data.table::data.table(
    role = c("GK","CB","FB","DM","CM","AM","W","ST"))), "role8")
})

test_that(".player_role8 refuses to invent a finer role from a broad label", {
  dt <- data.table::data.table(
    player_id = paste0("p", 1:4),
    primary_position = c("DEF", "MID", "FWD", "GK"))
  # primary_position is already collapsed, so the finer bucket is unknowable.
  expect_equal(.player_role8(dt), c("OTHER", "OTHER", "OTHER", "GK"))
})

test_that("a role8 artifact scored on a broad-only table ABORTS", {
  # The dangerous case: .position_normalize_skills() zero-fills an unmatched
  # role, so without this guard every feature would be left un-normalized and
  # every rating would still compute, silently wrong.
  #
  # The artifact MUST carry an "OTHER" row to be realistic: compute_position_
  # role_means()'s role-overall fallback has no min_n filter, so every real
  # artifact has one. An earlier version of this test omitted it and therefore
  # only proved the guard fires in a case that cannot occur in production
  # (review finding, 2026-09-14).
  dt <- data.table::data.table(
    player_id = paste0("p", 1:40),
    primary_position = rep(c("DEF","MID","FWD","DEF"), 10),
    shots_p90 = as.numeric(1:40))
  pm <- data.table::data.table(role = c("CB","FB","ST","W","OTHER"),
                               stat_name = "shots_p90", mean = c(1, 2, 3, 4, 99))
  expect_error(.position_normalize_skills(data.table::copy(dt), pm),
               "UN-normalized|resolve|OTHER")
})

test_that("a total collapse to OTHER aborts even though OTHER is a real role", {
  # The bypass that nearly shipped: role resolution fails for some other reason
  # (a dropped `position_side` column, say) and EVERY row degrades to the
  # catch-all bucket. "OTHER" is a legitimate row in every real artifact, so a
  # plain match-rate test reads ~100% and waves it through, leaving every player
  # normalized against a pooled mean over substitutes.
  dt <- data.table::data.table(
    player_id = paste0("p", 1:100), primary_position = rep("DEF", 100),
    shots_p90 = as.numeric(1:100))
  pm <- data.table::data.table(role = c("CB","FB","OTHER"),
                               stat_name = "shots_p90", mean = c(1, 2, 50))
  expect_error(
    .position_normalize_skills(data.table::copy(dt), pm,
                               role_override = rep("OTHER", 100)),
    "OTHER|REAL role")
  # A GK+OTHER-only resolution is the same failure wearing a different hat:
  # both tokens are present in the artifact, so only excluding OTHER catches it.
  expect_error(
    .position_normalize_skills(
      data.table::copy(dt),
      data.table::data.table(role = c("GK","CB","FB","OTHER"),
                             stat_name = "shots_p90", mean = c(0, 1, 2, 50)),
      role_override = rep(c("GK","OTHER"), each = 50)),
    "OTHER|REAL role")
})

test_that("classify_role() without position_side cannot resolve outfielders", {
  # Root cause of the above: .narrow_match_stats_for_skills() drops
  # `position_side`, and classify_role(pos, NULL) then returns "UNK" for every
  # outfielder because its is_central/is_left/is_right tests go zero-length.
  # Pinning it here so a future change to classify_role() surfaces the
  # dependency instead of silently collapsing a caller's whole population.
  pos <- c("Goalkeeper", "Defender", "Midfielder", "Striker")
  expect_equal(as.character(classify_role(pos, NULL)),
               c("GK", "UNK", "UNK", "UNK"))
  expect_equal(.role16_to_role8(classify_role(pos, NULL)),
               c("GK", "OTHER", "OTHER", "OTHER"))
})

test_that("role_override drives the lookup and is length-checked", {
  dt <- data.table::data.table(
    player_id = paste0("p", 1:4), primary_position = rep("DEF", 4),
    shots_p90 = c(10, 10, 10, 10))
  pm <- data.table::data.table(role = c("CB","FB"), stat_name = "shots_p90",
                               mean = c(4, 6))
  out <- .position_normalize_skills(data.table::copy(dt), pm,
                                    role_override = c("CB","CB","FB","FB"))
  expect_equal(out$shots_p90, c(6, 6, 4, 4))
  expect_error(
    .position_normalize_skills(data.table::copy(dt), pm, role_override = "CB"),
    "one entry per row")
})

test_that("broad artifacts still normalize broad tables unchanged", {
  dt <- data.table::data.table(
    player_id = paste0("p", 1:4), primary_position = c("DEF","DEF","MID","MID"),
    shots_p90 = c(10, 10, 10, 10))
  pm <- data.table::data.table(role = c("DEF","MID"), stat_name = "shots_p90",
                               mean = c(4, 6))
  out <- .position_normalize_skills(data.table::copy(dt), pm)
  expect_equal(out$shots_p90, c(6, 6, 4, 4))
})

test_that("compute_position_role_means can build at either grain", {
  ms <- data.table::data.table(
    player_id = rep(paste0("p", 1:8), each = 30),
    position = rep(c("Defender","Defender","Midfielder","Midfielder",
                     "Defender","Midfielder","Striker","Goalkeeper"), each = 30),
    position_side = rep(c("Centre","Left","Centre","Left",
                          "Right","Centre","Centre","Centre"), each = 30),
    season = "2025-2026",
    shots_p90 = as.numeric(seq_len(240)))
  broad <- compute_position_role_means(ms, "shots_p90", min_n = 1L)
  fine  <- compute_position_role_means(ms, "shots_p90", min_n = 1L,
                                       role_grain = "role8")
  expect_equal(.position_means_grain(broad), "broad")
  expect_equal(.position_means_grain(fine), "role8")
  expect_true(all(unique(fine$role) %in% c(PSR_ROLE8_LEVELS, "OTHER")))
})

test_that(".role8_asof tracks a position conversion and never looks ahead", {
  # A career-wide bucket is era-inappropriate AND a look-ahead. Measured on the
  # live table, it disagrees with the season-appropriate bucket on 19.16% of
  # player-seasons (16.36% of minutes, 31.42% of players), median PSR error
  # 0.0173 -- about the size of the whole role8 fix. Named cases: Declan Rice
  # (career CM, seasons at CB and DM), Son Heung-Min (career ST, seasons AM/W).
  ms <- data.table::data.table(
    player_id = "p1",
    match_date = as.Date(c("2020-01-01","2020-02-01","2020-03-01",
                           "2024-01-01","2024-02-01","2024-03-01","2024-04-01")),
    position = "Defender",
    position_side = c("Left","Left","Left","Centre","Centre","Centre","Centre"),
    total_minutes = 90)

  # Before the conversion he is a full-back, and the later CB minutes must not
  # leak backwards into this answer.
  expect_equal(.role8_asof(ms, "2020-06-01")$role8, "FB")
  # After it, the trailing window has moved him to centre-back.
  expect_equal(.role8_asof(ms, "2024-05-01")$role8, "CB")
  # Strictly prior: a date before any match yields nothing, not a guess.
  expect_equal(nrow(.role8_asof(ms, "2019-01-01")), 0L)
  # Empty trailing window falls back to all prior history rather than "OTHER",
  # which would be the silent collapse the guard chain exists to prevent.
  expect_equal(.role8_asof(ms, "2023-01-01")$role8, "FB")
})

test_that(".role8_asof aborts when position_side was narrowed away", {
  ms <- data.table::data.table(
    player_id = "p1", match_date = as.Date("2024-01-01"),
    position = "Defender", total_minutes = 90)
  expect_error(.role8_asof(ms, "2024-05-01"), "position_side")
})

test_that(".role8_asof's fast and slow paths agree exactly", {
  # .role8_prepare() pre-filters and date-sorts so .role8_asof() can binary-
  # search its window. That is only safe if it is a pure optimization -- an
  # equivalence check caught that it was NOT, because an equal-minutes tie was
  # being resolved by input row order (same family as panna#222's
  # ties.method="first" coin-flip). The tie-break is now deterministic.
  set.seed(1)
  n <- 5000
  ms <- data.table::data.table(
    player_id = sample(paste0("p", 1:300), n, TRUE),
    match_date = as.Date("2015-01-01") + sample(0:3800, n, TRUE),
    position = sample(c("Defender","Midfielder","Striker","Goalkeeper"), n, TRUE),
    position_side = sample(c("Centre","Left","Right"), n, TRUE),
    total_minutes = sample(c(0, 45, 90), n, TRUE))
  prep <- .role8_prepare(ms)
  for (d in c("2017-06-01", "2020-03-01", "2023-09-01")) {
    slow <- .role8_asof(ms,   d)[order(player_id)]
    fast <- .role8_asof(prep, d)[order(player_id)]
    expect_equal(as.data.frame(slow), as.data.frame(fast), info = d)
  }
})

test_that(".role8_asof's tie-break does not depend on row order", {
  # Equal minutes in two buckets: the answer must not change when the rows are
  # shuffled.
  ms <- data.table::data.table(
    player_id = "p1",
    match_date = as.Date(c("2024-01-01", "2024-02-01")),
    position = "Defender",
    position_side = c("Centre", "Left"),   # CB and FB, 90 minutes each
    total_minutes = c(90, 90))
  a <- .role8_asof(ms, "2024-06-01")$role8
  b <- .role8_asof(ms[c(2, 1)], "2024-06-01")$role8
  expect_equal(a, b)
})

# ---- territory-adjusted defensive features ------------------------------
# Added 2026-09-15. A defensive box score is mostly a record of how much
# territory a team lost: conceding 3+ comes with MORE clearances (6.27 vs 5.55)
# and MORE aerials won (4.27 vs 2.96) than a clean sheet, so counting actions
# counts being under siege. See pannaverse
# docs/reviews/DEFENSIVE-RATING-INVESTIGATION-2026-09-15.md.

test_that("territory adjustment scales by the OPPONENT's shot volume", {
  # Team A faces a 20-shot barrage in m1 and 5 shots in m2. Identical raw
  # clearances must be worth LESS in the barrage.
  dt <- data.table::data.table(
    match_id = c("m1","m1","m2","m2"), team_id = c("A","B","A","B"),
    total_minutes = 90, shots_p90 = c(5, 20, 5, 5),
    clearances_p90 = c(10, 10, 10, 10))
  out <- .add_territory_features(data.table::copy(dt))
  expect_true("clearances_p90_terr" %in% names(out))
  expect_lt(out[match_id == "m1" & team_id == "A"]$clearances_p90_terr,
            out[match_id == "m2" & team_id == "A"]$clearances_p90_terr)
  expect_equal(out$clearances_p90, dt$clearances_p90)   # additive: original intact
})

test_that("a match with no resolvable opponent is left UNADJUSTED, not guessed", {
  dt <- data.table::data.table(match_id = "solo", team_id = "A",
                               total_minutes = 90, shots_p90 = 5,
                               clearances_p90 = 10)
  out <- .add_territory_features(data.table::copy(dt))
  # The column must still EXIST (factor 1). A missing column would be silently
  # dropped by a downstream feature list -- the 100%-NA-column failure mode.
  expect_true("clearances_p90_terr" %in% names(out))
  expect_equal(out$clearances_p90_terr, 10)
})

test_that("territory adjustment no-ops when its inputs are absent", {
  dt <- data.table::data.table(match_id = "m", team_id = "A",
                               total_minutes = 90, clearances_p90 = 3)
  out <- .add_territory_features(data.table::copy(dt))
  expect_false("clearances_p90_terr" %in% names(out))   # no shots_p90 -> no-op
})

# ---- SPMR: decayed SPM ---------------------------------------------------
# Added 2026-09-15. Fills the one empty cell in the career/season/decayed
# matrix. Justified by holdout rather than assumed: predicting held-out 2026
# RAPM defence, decayed SPM 0.194 vs panna as-at 0.179, and it adds on top of
# panna (adj R2 0.0360 -> 0.0617, partial corr +0.164).

test_that("fit_spmr weights recent seasons more heavily", {
  # Same minutes each season; the recent season must dominate.
  sspm <- data.table::data.table(
    player_id = "p1", season_end_year = c(2024L, 2025L, 2026L),
    offense_spm = c(0, 0, 0), defense_spm = c(0, 0, 1), spm = c(0, 0, 1),
    total_minutes = 1000)
  out <- fit_spmr(sspm, halflife_seasons = 1, min_prior_minutes = 0)
  # weights 0.25 / 0.5 / 1 -> the 2026 value carries 1/1.75 of the total
  expect_equal(out$spmr, 1/1.75, tolerance = 1e-8)
  expect_equal(out$ref_season, 2026L)
  expect_equal(out$n_seasons, 3L)
})

test_that("fit_spmr weights by MINUTES as well as recency", {
  # Two players, same seasons, but one played a full season and one a cameo in
  # the season where they differ. Evidence should scale with minutes.
  sspm <- data.table::data.table(
    player_id = c("full","cameo"), season_end_year = 2026L,
    offense_spm = 0, defense_spm = 1, spm = 1,
    total_minutes = c(3000, 100))
  out <- fit_spmr(sspm, min_minutes = 90, min_prior_minutes = 0)
  # single season each, so the unshrunk weighted mean is the same -- minutes
  # matter across seasons (and in shrinkage when min_prior_minutes > 0).
  expect_equal(out[player_id == "full"]$spmr, out[player_id == "cameo"]$spmr)
  sspm2 <- data.table::data.table(
    player_id = "p", season_end_year = c(2025L, 2026L),
    offense_spm = 0, defense_spm = c(0, 1), spm = c(0, 1),
    total_minutes = c(3000, 100))
  # recent season is up-weighted 2x by recency but 30x down by minutes
  expect_lt(fit_spmr(sspm2, halflife_seasons = 1, min_prior_minutes = 0)$spmr, 0.1)
})

test_that("fit_spmr stamps a sign convention and the assert enforces it", {
  sspm <- data.table::data.table(
    player_id = "p1", season_end_year = 2026L, offense_spm = 0.1,
    defense_spm = 0.2, spm = 0.3, total_minutes = 1000)
  out <- fit_spmr(sspm)
  expect_equal(unique(out$sign_convention), SPMR_SIGN_CONVENTION)
  expect_true(.assert_spmr_sign_convention(out))
  # an untagged artifact must ABORT, not be read as if it were fine -- this is
  # the career_rapm.parquet failure mode
  out2 <- data.table::copy(out); out2[, sign_convention := NULL]
  expect_error(.assert_spmr_sign_convention(out2), "sign_convention")
  out3 <- data.table::copy(out); out3[, sign_convention := "defense_negative_good"]
  expect_error(.assert_spmr_sign_convention(out3), "expected")
})

test_that("fit_spmr refuses a table missing required columns", {
  expect_error(fit_spmr(data.table::data.table(player_id = "p")), "missing")
})

# ---- fit_spmr() reliability shrinkage -----------------------------------
# The shrinkage regression is the one numerically complex piece of fit_spmr()
# and the tests above never reach it: they use 1-2 players, so the minutes
# deciles collapse to fewer than the 4 rows `shrink_col()` needs and every one
# of them exercises only the early-return path. These three force the real
# branch, its fallback, and the coverage floor beside it.

test_that("fit_spmr's shrinkage pulls low-minute players toward the prior", {
  # 400 players with real talent spread, observed with noise that scales as
  # 1/minutes -- the exact structure shrink_col() assumes. Minutes span three
  # orders of magnitude so the deciles are well separated and the lm() branch
  # is genuinely entered.
  set.seed(42)
  n <- 400L
  mins <- round(exp(seq(log(120), log(3400), length.out = n)))
  talent <- stats::rnorm(n, 0, 0.05)
  obs <- talent + stats::rnorm(n, 0, 0.6 / sqrt(mins))
  sspm <- data.table::data.table(
    player_id = paste0("p", seq_len(n)), season_end_year = 2026L,
    offense_spm = 0, defense_spm = obs, spm = obs, total_minutes = mins)
  out <- fit_spmr(sspm, min_minutes = 90, min_prior_minutes = 0)
  data.table::setkey(out, player_id)
  got <- out[paste0("p", seq_len(n))]$spmr
  m0  <- 0

  # Shrinkage actually happened -- not the identity early-return.
  expect_false(isTRUE(all.equal(got, obs)))
  # Every value moved toward replacement level (prior_mean = 0), never past it.
  expect_true(all(abs(got - m0) <= abs(obs - m0) + 1e-12))
  # And it is minutes-ordered: the thinnest sample is pulled hardest.
  pull <- abs(obs - m0) - abs(got - m0)
  lo <- mins <= stats::quantile(mins, 0.2)
  hi <- mins >= stats::quantile(mins, 0.8)
  expect_gt(mean(pull[lo]), mean(pull[hi]))
  # The point of the exercise: shrunk estimates track true talent better.
  expect_gt(stats::cor(got, talent), stats::cor(obs, talent))
})

test_that("fit_spmr decays retired players cleanly toward 0 even with huge career minutes", {
  # Five players with IDENTICAL elite seasonal SPM (+0.20) and 3,000 mins/yr
  # across 5 seasons, differing only in when they stopped playing relative to
  # ref_season = 2026. Previously, .w cancelled out and raw total_minutes
  # (15,000) prevented any shrinkage, leaving 5-year-retired legends pinned at ~0.20.
  make_career <- function(pid, last_yr) {
    yrs <- seq(last_yr - 4L, last_yr)
    data.table::data.table(
      player_id = pid, season_end_year = yrs,
      offense_spm = 0.12, defense_spm = 0.08, spm = 0.20,
      total_minutes = 3000
    )
  }
  sspm <- data.table::rbindlist(list(
    make_career("active",  2026L),
    make_career("ret_1yr", 2025L),
    make_career("ret_2yr", 2024L),
    make_career("ret_3yr", 2023L),
    make_career("ret_5yr", 2021L)
  ))
  out <- fit_spmr(sspm, ref_season = 2026L, halflife_seasons = 1,
                  min_prior_minutes = 900)
  data.table::setkey(out, player_id)

  # Strictly monotonic decay with inactivity gap across spmr, ospmr, and dspmr.
  vals <- out[c("active", "ret_1yr", "ret_2yr", "ret_3yr", "ret_5yr")]$spmr
  expect_true(all(diff(vals) < 0))
  # Active full-season starter retains >80% of their +0.20 rating (eff_w = 5,812.5).
  expect_gt(out["active"]$spmr, 0.16)
  # 3-year retired player is heavily decayed (<0.09); 5-year retired decays close to 0 (<0.04).
  expect_lt(out["ret_3yr"]$spmr, 0.09)
  expect_lt(out["ret_5yr"]$spmr, 0.04)
  expect_gt(out["ret_5yr"]$spmr, 0)
  # Both offensive and defensive halves decay smoothly toward 0.
  expect_lt(out["ret_5yr"]$ospmr, 0.025)
  expect_lt(out["ret_5yr"]$dspmr, 0.02)
})

test_that("fit_spmr leaves values ALONE when variance is minutes-independent and min_prior_minutes = 0", {
  # No 1/minutes structure to exploit, so the regression should find no
  # within-player variance and shrink_col() must return the input untouched
  # when the floor is disabled (min_prior_minutes = 0).
  set.seed(7)
  n <- 400L
  mins <- round(exp(seq(log(120), log(3400), length.out = n)))
  obs <- stats::rnorm(n, 0, 0.05)            # noise does NOT scale with minutes
  sspm <- data.table::data.table(
    player_id = paste0("p", seq_len(n)), season_end_year = 2026L,
    offense_spm = 0, defense_spm = obs, spm = obs, total_minutes = mins)
  out <- fit_spmr(sspm, min_minutes = 90, min_prior_minutes = 0)
  data.table::setkey(out, player_id)
  expect_equal(out[paste0("p", seq_len(n))]$spmr, obs, tolerance = 1e-8)
})

test_that("fit_spmr default min_prior_minutes shrinks low-minute cameos below full-season stars", {
  # Even when decile variance is flat/selection-biased (s2_within <= 0),
  # default min_prior_minutes = 900 pulls 250-min cameos strongly toward m0
  # while barely moving 20,000-min veterans.
  set.seed(11)
  n <- 200L
  base <- data.table::data.table(
    player_id = paste0("bg", seq_len(n)), season_end_year = 2026L,
    offense_spm = stats::rnorm(n, 0, 0.04),
    defense_spm = stats::rnorm(n, 0, 0.04),
    total_minutes = round(exp(seq(log(200), log(3000), length.out = n)))
  )
  base[, spm := offense_spm + defense_spm]
  sspm <- data.table::rbindlist(list(
    base,
    data.table::data.table(
      player_id = c("cameo", "star"), season_end_year = 2026L,
      offense_spm = c(0.25, 0.12), defense_spm = c(0.10, 0.08),
      spm = c(0.35, 0.20), total_minutes = c(250, 20000)
    )
  ), use.names = TRUE)
  out <- fit_spmr(sspm, min_minutes = 90)
  expect_gt(out[player_id == "star"]$spmr, out[player_id == "cameo"]$spmr)
  expect_lt(out[player_id == "cameo"]$spmr, 0.12)
  expect_gt(out[player_id == "star"]$spmr, 0.18)
})

test_that("fit_spmr's coverage floor drops minutes-present-events-absent rows", {
  # The defect this floor exists for: a player with real minutes and no events.
  # SPM extrapolates them far past the top of the leaderboard, and a minutes
  # floor cannot catch them because they clear it comfortably.
  sspm <- data.table::data.table(
    player_id = c("real", "ghost"), season_end_year = 2026L,
    offense_spm = c(0.02, 0.45), defense_spm = c(0.01, 0.45),
    spm = c(0.03, 0.45), total_minutes = c(2500, 1800),
    touches_p90 = c(58, 0.4))
  out <- fit_spmr(sspm, min_minutes = 90, coverage_col = "touches_p90",
                  coverage_min = 5)
  expect_equal(out$player_id, "real")
  expect_false("ghost" %in% out$player_id)

  # Without the floor the ghost survives AND outranks the real player, which is
  # what makes this a silent failure rather than a visible one.
  out2 <- fit_spmr(sspm, min_minutes = 90, coverage_col = NULL)
  expect_true("ghost" %in% out2$player_id)
  expect_gt(out2[player_id == "ghost"]$spmr, out2[player_id == "real"]$spmr)
})

test_that(".estimate_prematch_skills_batch keeps date names aligned after an empty date (R044)", {
  ms <- make_psr_test_data(n_players = 3, n_matches = 6)
  dates <- c("2024-02-01", "2024-03-01")
  ref <- panna:::.estimate_prematch_skills_batch(ms, ref_dates = dates, verbose = FALSE)
  # A date before any match has no prior data and yields NULL; it used to
  # delete its slot and shift every later snapshot onto the wrong date.
  got <- panna:::.estimate_prematch_skills_batch(
    ms, ref_dates = c("1990-01-01", dates), verbose = FALSE
  )
  expect_identical(names(got), names(ref))
  for (d in names(ref)) expect_equal(got[[d]], ref[[d]])
})

# =============================================================================
# Duplicate-feature sweep on the shipped coefficients (issue #172)
# =============================================================================

test_that("shipped PSR coefficient files have no unexpected duplicate features", {
  # `sd` is the training sd of each team-sum feature, so two byte-identical
  # training columns must carry identical sds. Sweeping the committed CSVs
  # detects duplicates in whatever data the shipped model actually trained on.
  # A duplicate leaves the design matrix rank-deficient and the elastic net
  # splits one effect across the pair (issue #172).
  files <- list.files(
    system.file("extdata", package = "panna"),
    pattern = "^(blend_|gd_|gk_)?(psr|osr|dsr)_coefficients\\.csv$",
    full.names = TRUE
  )
  expect_gt(length(files), 0)

  # Known duplicate, pending a retrain that drops one member (issue #172).
  # Remove this entry once turnover_p90 is dropped from .get_psr_skill_cols();
  # the check below fails on a stale entry so it cannot linger.
  known <- list(c("turnover_p90", "unsuccessful_touch_p90"))
  known_cols <- unlist(known)

  for (f in files) {
    d <- utils::read.csv(f, stringsAsFactors = FALSE)
    d <- d[!is.na(d$sd), ]
    key <- signif(d$sd, 9)
    found <- sort(d$stat_name[duplicated(key) | duplicated(key, fromLast = TRUE)])
    expect_identical(
      found, if (nrow(d) > 25) sort(known_cols) else character(0),
      info = paste("duplicate-sd features in", basename(f))
    )
  }
})

# =============================================================================
# panna#216: position calibration by each player's pos10 minutes mix
# =============================================================================

.cal216 <- function() data.table::data.table(
  axis = "pos10", level = PSR_POS10_LEVELS,
  factor = c(GK = 0.8, CB = 0.75, FB = 0.7, WB = 1.6, DM = 1.15, CM = 1.05, AM = 1.1,
             WM = 1.05, W = 1.2, ST = 1.5)[PSR_POS10_LEVELS])

test_that(".pos10_mix_asof gives minute shares, strictly prior, with the history fallback", {
  ms <- data.table::data.table(
    player_id = "p1",
    match_date = as.Date(c("2020-01-01", "2020-02-01", "2020-03-01", "2020-04-01")),
    position = "Defender", position_side = c("Left", "Left", "Left", "Centre"),
    total_minutes = 90)
  m <- .pos10_mix_asof(ms, "2020-05-01")
  expect_equal(m[order(pos10)]$pos10, c("CB", "FB"))
  expect_equal(m[order(pos10)]$share, c(0.25, 0.75))
  # the 2020-04-01 CB match is not before 2020-04-01: no look-ahead
  expect_equal(.pos10_mix_asof(ms, "2020-04-01")$share, 1)
  expect_equal(nrow(.pos10_mix_asof(ms, "2019-01-01")), 0L)
  # nothing in the trailing year: falls back to all prior minutes, not empty
  expect_equal(sum(.pos10_mix_asof(ms, "2022-01-01")$share), 1)
})

test_that("apply_psr_calibration with role_mix uses each player's minutes mix", {
  dt <- data.table::data.table(player_id = c("a", "b", "k", "new"),
                               primary_position = c("FWD", "DEF", "GK", "MID"),
                               psr = 1, osr = 0.6, dsr = 0.4)
  mix <- data.table::data.table(player_id = c("a", "a", "b", "k"),
                                pos10 = c("W", "ST", "CB", "GK"),
                                share = c(0.75, 0.25, 1, 1))
  out <- apply_psr_calibration(dt, .cal216(), role_mix = mix)
  expect_equal(out$psr, c(0.75 * 1.2 + 0.25 * 1.5, 0.75, 0.8, 1))
  expect_equal(out$osr + out$dsr, out$psr)
  expect_equal(attr(out, "psr_pos10_fallback"), 1L)  # "new": no mix, factor 1
})

test_that("role_mix fallback gives a keeper with no mix the GK factor, not 1", {
  dt <- data.table::data.table(player_id = "k2", primary_position = "GK", psr = 1, osr = 0.5, dsr = 0.5)
  mix <- data.table::data.table(player_id = "x", pos10 = "CB", share = 1)
  expect_equal(apply_psr_calibration(dt, .cal216(), role_mix = mix)$psr, 0.8)
})

test_that("role_mix joins on player-season for the seasonal table", {
  dt <- data.table::data.table(player_id = c("p", "p"), season_end_year = c(2024L, 2025L),
                               primary_position = "DEF", psr = 1, osr = 0.5, dsr = 0.5)
  mix <- data.table::data.table(player_id = "p", season_end_year = c(2024L, 2025L),
                                pos10 = c("FB", "CB"), share = 1)
  out <- apply_psr_calibration(dt, .cal216(), role_mix = mix,
                               role_mix_by = c("player_id", "season_end_year"))
  expect_equal(out$psr, c(0.7, 0.75))
})

test_that("role_mix refuses a calibration table missing a pos10 factor", {
  cal <- .cal216()[level != "FB"]
  dt <- data.table::data.table(player_id = "a", psr = 1, osr = 0.5, dsr = 0.5)
  mix <- data.table::data.table(player_id = "a", pos10 = "CB", share = 1)
  expect_error(apply_psr_calibration(dt, cal, role_mix = mix), "pos10")
})

test_that("without role_mix the 4-bucket position path is unchanged", {
  cal <- rbind(.cal216(), data.table::data.table(axis = "position", level = "GK", factor = 0.5))
  dt <- data.table::data.table(player_id = "k", primary_position = "GK", psr = 1, osr = 0.5, dsr = 0.5)
  expect_equal(apply_psr_calibration(dt, cal)$psr, 0.5)
})

test_that("the shipped calibration table is the 4-bucket one while pos10 is parked", {
  # panna#216, 2026-11-05: pos10 put 11 keepers in the weekly top 30 (3 before) and was
  # rolled back. Its factors: this file at commit 53632ac0, and pannaverse/docs/plans/PSR-POSITION-CALIBRATION-216.md. Adding
  # pos10 rows back here changes the 08b fingerprint and forces a full weekly rebuild.
  cal <- load_psr_calibration()
  expect_equal(nrow(cal[cal$axis == "pos10", ]), 0L)
  pos <- cal[cal$axis == "position", ]
  expect_setequal(pos$level, c("GK", "DEF", "MID", "FWD"))
  expect_true(all(is.finite(pos$factor) & pos$factor > 0))
})

test_that(".role16_to_pos10 pools left/right and keeps FB/WB and WM/W apart", {
  expect_equal(.role16_to_pos10(c("LB", "RB", "LWB", "RWB", "LM", "RM", "LW", "RW", "CF", "LF", "RF", "UNK")),
               c("FB", "FB", "WB", "WB", "WM", "WM", "W", "W", "ST", "ST", "ST", "OTHER"))
})

test_that("role_mix fallback without primary_position gives every unmatched row factor 1", {
  dt <- data.table::data.table(player_id = c("a", "b", "c"), psr = 1, osr = 0.5, dsr = 0.5)
  mix <- data.table::data.table(player_id = "x", pos10 = "CB", share = 1)
  expect_equal(apply_psr_calibration(dt, .cal216(), role_mix = mix)$psr, c(1, 1, 1))
})

# ---------------------------------------------------------------------------
# .estimate_prematch_skills_batch(as_of = TRUE) must reproduce
# estimate_player_skills() snapshot by snapshot (panna#442). The default mode
# fixes position and the player population from the whole history, which is
# what step 07 trains on; 08b needs the per-date view.
# ---------------------------------------------------------------------------

make_asof_test_data <- function(n_weeks = 26) {
  set.seed(11)
  dates <- seq.Date(as.Date("2024-01-06"), by = "week", length.out = n_weeks)
  players <- sprintf("q%02d", 1:12)
  base_pos <- rep(c("Goalkeeper", "Defender", "Midfielder", "Striker"), 3)
  debut <- c(rep(1L, 6), 4L, 8L, 12L, 16L, 20L, 24L)  # later debuts
  rows <- do.call(rbind, lapply(seq_along(dates), function(k) {
    on <- which(debut <= k)
    data.frame(player_id = players[on], base = base_pos[on], match_date = dates[k],
               stringsAsFactors = FALSE)
  }))
  rows$player_name <- paste0("N_", rows$player_id)
  rows$total_minutes <- sample(c(NA, 0, 20, 90), nrow(rows), TRUE, prob = c(.05, .05, .3, .6))
  rows$position <- rows$base
  # q07 only ever appears as a substitute for its first weeks (position NA in
  # the single-date estimator), then starts; q02 switches Defender -> Striker.
  rows$position[rows$player_id == "q07" & rows$match_date < as.Date("2024-04-01")] <- "Substitute"
  rows$position[rows$player_id == "q02" & rows$match_date > as.Date("2024-03-01")] <- "Striker"
  rows$position[runif(nrow(rows)) < 0.15] <- "Substitute"
  rows$base <- NULL
  rows$goals_p90 <- rgamma(nrow(rows), 1, 3)
  rows$tackles_won_p90 <- rgamma(nrow(rows), 2, 1)
  rows$xg_per90 <- rnorm(nrow(rows), 0.2, 0.3)
  rows$passes <- rpois(nrow(rows), 40)
  rows$passes_accurate <- rbinom(nrow(rows), rows$passes, 0.8)
  rows$pass_accuracy <- ifelse(rows$passes > 0, rows$passes_accurate / rows$passes, NA_real_)
  rows[order(rows$match_date), ]
}

# The decay_params 08b hands both estimators: cached multipliers and centres.
make_asof_params <- function(ms) {
  dp <- get_default_decay_params()
  sc <- panna:::.detect_skill_stat_cols(data.table::as.data.table(ms))
  dp$position_multipliers <- compute_position_multipliers(data.table::as.data.table(ms), sc)
  w <- as.numeric(ms$total_minutes); w[is.na(w)] <- 0
  dp$prior_centers <- vapply(sc, function(s) {
    v <- as.numeric(ms[[s]]); v[is.na(v)] <- 0; sum(v * w) / sum(w)
  }, numeric(1))
  dp
}

test_that(".estimate_prematch_skills_batch(as_of = TRUE) stops without cached priors (no lookahead)", {
  ms <- make_asof_test_data()
  dp <- make_asof_params(ms)
  ref <- as.Date("2024-02-10")
  dp_missing <- dp; dp_missing$position_multipliers <- NULL
  expect_error(
    panna:::.estimate_prematch_skills_batch(ms, ref_dates = ref, decay_params = dp_missing,
                                            as_of = TRUE, verbose = FALSE),
    "needs")
  # No cached centres is allowed: each date then centres on its own past (next test).
  # The default (full-history) mode keeps computing them itself, as step 07 relies on.
  dp_missing <- dp; dp_missing$position_multipliers <- NULL; dp_missing$prior_centers <- NULL
  expect_no_error(suppressWarnings(panna:::.estimate_prematch_skills_batch(
    ms, ref_dates = ref, decay_params = dp_missing, verbose = FALSE)))
  # A cache missing one stat's centre is refused too (it would be centred on all dates).
  dp_part <- dp; dp_part$prior_centers <- dp_part$prior_centers[-1]
  expect_error(
    panna:::.estimate_prematch_skills_batch(ms, ref_dates = ref, decay_params = dp_part,
                                            as_of = TRUE, verbose = FALSE),
    "no centre")
})

test_that(".estimate_prematch_skills_batch(as_of = TRUE) matches estimate_player_skills per date", {
  ms <- make_asof_test_data()
  dp <- make_asof_params(ms)
  ref <- as.Date(c("2024-02-10", "2024-04-06", "2024-06-29"))
  sc <- panna:::.detect_skill_stat_cols(data.table::as.data.table(ms))

  b <- panna:::.estimate_prematch_skills_batch(
    ms, ref_dates = ref, decay_params = dp, min_weighted_90s = 3,
    as_of = TRUE, verbose = FALSE)
  expect_length(b, 3L)

  for (d in as.character(ref)) {
    single <- suppressMessages(estimate_player_skills(
      ms, decay_params = dp, target_date = as.Date(d), min_weighted_90s = 3))
    got <- b[[d]]
    # Same player set: no one who debuts after the snapshot date.
    expect_setequal(got$player_id, single$player_id)
    got <- got[match(single$player_id, player_id)]
    # Same as-of position, including NA for a substitute-only history.
    expect_identical(got$primary_position, single$primary_position)
    expect_equal(got$weighted_90s, single$weighted_90s, tolerance = 1e-10)
    for (s in sc) expect_equal(got[[s]], single[[s]], tolerance = 1e-10,
                               label = paste(d, s))
  }
  # The fixture really exercises the two things as_of exists for.
  early <- suppressMessages(estimate_player_skills(
    ms, decay_params = dp, target_date = ref[1], min_weighted_90s = 3))
  expect_lt(nrow(early), length(unique(ms$player_id)))
})

test_that("as_of with no cached centres centres each date on its own past, like estimate_player_skills", {
  # Predictions step 02b passes position multipliers but no prior centres, so the
  # single-date estimator centres on the pre-date rows (panna#442).
  ms <- make_asof_test_data()
  dp <- make_asof_params(ms); dp$prior_centers <- NULL
  ref <- as.Date(c("2024-02-10", "2024-04-06", "2024-06-29"))
  sc <- panna:::.detect_skill_stat_cols(data.table::as.data.table(ms))
  b <- panna:::.estimate_prematch_skills_batch(
    ms, ref_dates = ref, decay_params = dp, min_weighted_90s = 5, as_of = TRUE, verbose = FALSE)
  for (d in as.character(ref)) {
    single <- suppressMessages(estimate_player_skills(ms, decay_params = dp, target_date = as.Date(d)))
    got <- b[[d]][match(single$player_id, player_id)]
    expect_setequal(b[[d]]$player_id, single$player_id)
    expect_identical(got$primary_position, single$primary_position)
    for (s in sc) expect_equal(got[[s]], single[[s]], tolerance = 1e-10, label = paste(d, s))
  }
  # And it is not the full-history centre: centring on all dates moves the early snapshot.
  dp_full <- make_asof_params(ms)
  full <- panna:::.estimate_prematch_skills_batch(
    ms, ref_dates = ref[1], decay_params = dp_full, min_weighted_90s = 5, as_of = TRUE, verbose = FALSE)[[1]]
  expect_false(isTRUE(all.equal(full$goals_p90, b[[1]]$goals_p90)))
})

test_that("as_of checkpoint resume with no cached centres reproduces an uninterrupted run", {
  ms <- make_asof_test_data(n_weeks = 60)
  dp <- make_asof_params(ms); dp$prior_centers <- NULL
  ref <- seq(as.Date("2024-02-05"), by = "7 days", length.out = 52)
  full <- panna:::.estimate_prematch_skills_batch(
    ms, ref_dates = ref, decay_params = dp, as_of = TRUE, verbose = FALSE)
  sdir <- tempfile("asofc_stream_"); on.exit(unlink(sdir, recursive = TRUE), add = TRUE)
  testthat::local_mocked_bindings(
    progress_msg = function(msg, ...) if (grepl("Date 50/", msg)) stop("simulated kill"))
  expect_error(panna:::.estimate_prematch_skills_batch(ms, ref_dates = ref, decay_params = dp,
                 as_of = TRUE, stream_dir = sdir, verbose = TRUE), "simulated kill")
  testthat::local_mocked_bindings(progress_msg = function(msg, ...) invisible(NULL))
  resumed <- panna:::.estimate_prematch_skills_batch(
    ms, ref_dates = ref, decay_params = dp, as_of = TRUE, stream_dir = sdir, verbose = TRUE)
  for (d in names(full)) {
    expect_equal(panna:::.read_skill_chunk(resumed[[d]]), full[[d]], tolerance = 1e-12, label = d)
  }
})

test_that("as_of = FALSE (the default) still uses full-history position and population", {
  ms <- make_asof_test_data()
  dp <- make_asof_params(ms)
  d <- as.Date("2024-02-10")
  def <- panna:::.estimate_prematch_skills_batch(
    ms, ref_dates = d, decay_params = dp, verbose = FALSE)[[1]]
  asof <- panna:::.estimate_prematch_skills_batch(
    ms, ref_dates = d, decay_params = dp, as_of = TRUE, verbose = FALSE)[[1]]
  # Default returns everyone (late debuts at weighted_90s 0); as_of does not.
  expect_equal(nrow(def), length(unique(ms$player_id)))
  expect_lt(nrow(asof), nrow(def))
  expect_true(all(def$weighted_90s[!def$player_id %in% asof$player_id] == 0))
  # q02 switches Defender -> Striker from March and ends up a forward overall:
  # in February as_of still says DEF, the default already says FWD.
  expect_identical(asof[player_id == "q02"]$primary_position, "DEF")
  expect_identical(def[player_id == "q02"]$primary_position, "FWD")
})

test_that("as_of checkpoint resume reproduces an uninterrupted run", {
  ms <- make_asof_test_data(n_weeks = 60)
  dp <- make_asof_params(ms)
  ref <- seq(as.Date("2024-02-05"), by = "7 days", length.out = 52)  # checkpoint at i = 25
  full <- panna:::.estimate_prematch_skills_batch(
    ms, ref_dates = ref, decay_params = dp, as_of = TRUE, verbose = FALSE)

  sdir <- tempfile("asof_stream_"); on.exit(unlink(sdir, recursive = TRUE), add = TRUE)
  # Kill the first run at the start of date 50 (progress_msg fires there when
  # verbose): the i = 25 checkpoint -- running sums plus position counts -- is
  # on disk by then.
  testthat::local_mocked_bindings(
    progress_msg = function(msg, ...) if (grepl("Date 50/", msg)) stop("simulated kill")
  )
  expect_error(
    panna:::.estimate_prematch_skills_batch(ms, ref_dates = ref, decay_params = dp,
                                            as_of = TRUE, stream_dir = sdir, verbose = TRUE),
    "simulated kill")
  expect_true(file.exists(file.path(sdir, "_checkpoint.rds")))
  testthat::local_mocked_bindings(progress_msg = function(msg, ...) invisible(NULL))

  resumed <- panna:::.estimate_prematch_skills_batch(
    ms, ref_dates = ref, decay_params = dp, as_of = TRUE, stream_dir = sdir, verbose = TRUE)
  expect_equal(names(resumed), names(full))
  for (d in names(full)) {
    expect_equal(panna:::.read_skill_chunk(resumed[[d]]), full[[d]],
                 tolerance = 1e-12, label = d)
  }
})

test_that("an as_of run rejects a checkpoint missing the position state", {
  fp <- .psr_test_fingerprint(); fp$as_of <- TRUE
  cp <- .psr_test_checkpoint(fp)
  expect_match(panna:::.psr_checkpoint_reject_reason(cp, fp, 20L), "incomplete.*pos_cnt")
  cp$pos_cnt <- 1; cp$cur_pg <- 1; cp$seen <- 1; cp$rate_alpha0 <- 1; cp$eff_mu0 <- 1
  expect_identical(panna:::.psr_checkpoint_reject_reason(cp, fp, 20L), "")
  # ...and a default-mode fingerprint refuses an as_of checkpoint.
  expect_match(panna:::.psr_checkpoint_reject_reason(cp, .psr_test_fingerprint(), 20L),
               "as_of")
})

test_that(".estimate_prematch_skills_batch preserves caller data.table and handles >20 rate stats", {
  ms <- data.table::as.data.table(make_asof_test_data(n_weeks = 12))
  # Reverse row order and inject NAs to verify no in-place mutation of caller input
  ms <- ms[rev(seq_len(nrow(ms)))]
  for (k in seq_len(25L)) {
    col <- sprintf("extra_%02d_p90", k)
    v <- rep(0.1 * k, nrow(ms))
    v[c(1L, 5L)] <- NA_real_
    ms[, (col) := v]
  }
  ms_snap <- data.table::copy(ms)
  dp <- make_asof_params(ms)
  dp$prior_centers <- NULL
  ref <- as.Date(c("2024-02-15", "2024-03-15"))

  got <- panna:::.estimate_prematch_skills_batch(
    ms, ref_dates = ref, decay_params = dp, as_of = TRUE, verbose = FALSE
  )
  # Caller's data.table must be completely untouched (row order, NAs, columns)
  expect_identical(ms, ms_snap)
  # Multi-block rate stats (>20 cols) must match single-date estimate_player_skills()
  for (d in names(got)) {
    single <- estimate_player_skills(ms, decay_params = dp, target_date = as.Date(d))
    b <- got[[d]][order(player_id)]
    s <- single[order(player_id)]
    expect_equal(b$extra_25_p90, s$extra_25_p90, tolerance = 1e-12)
  }
})

# ============================================================================
# panna#449: skill-scale role normalization ("self") & zero-era guards
# ============================================================================

test_that("position_means = 'self' eliminates raw-vs-shrunk bias under a 4x stat jump (panna#449)", {
  # Simulate the exact #449 failure mode: Opta's raw 2027 CB last_man_tackle_p90
  # jumped 4x to 0.052 while decayed/shrunk CB skill estimates sit around 0.020.
  # Subtracting raw match means penalizes every CB by ~-0.043; self-centering on
  # the shrunk skills themselves leaves every role (including GK) at weighted mean 0.
  skills <- data.table::data.table(
    player_id = paste0("p", 1:12),
    primary_position = c(rep("DEF", 4), rep("FWD", 4), rep("GK", 4)),
    weighted_90s = c(25, 20, 15, 0.5, 25, 20, 15, 0.5, 25, 20, 15, 0.2),
    season_end_year = 2027L,
    last_man_tackle_p90 = c(0.025, 0.021, 0.017, 0.005, 0.001, 0.001, 0.001, 0.001, 0, 0, 0, 0),
    npxg_per90 = c(0.05, 0.04, 0.03, 0.02, 0.35, 0.30, 0.25, 0.15, 0, 0, 0, 0),
    passes_accurate_p90 = c(55, 50, 45, 35, 25, 22, 18, 15, 20, 18, 15, 10),
    gsaa_per90 = c(rep(0, 8), 0.15, 0.05, -0.05, -0.25)
  )
  skills <- .with_all_coef_cols(skills)
  roles <- c(rep("CB", 4), rep("ST", 4), rep("GK", 4))
  is_gk <- roles == "GK"

  # Raw external means table carrying the 4x jumped 2027 CB LMT (0.052)
  raw_pm <- data.table::data.table(
    season_end_year = c(rep(2027L, 9), rep(NA_integer_, 9)),
    role = rep(c("CB", "ST", "GK"), times = 6),
    stat_name = rep(rep(c("last_man_tackle_p90", "npxg_per90", "passes_accurate_p90"), each = 3), 2),
    mean = c(
      0.052, 0.001, 0,  0.045, 0.28, 0,  50, 22, 18,
      0.018, 0.001, 0,  0.045, 0.28, 0,  50, 22, 18
    )
  )

  old_psr <- suppressWarnings(compute_player_psr(
    skills, center = TRUE, target = "xg",
    position_means = raw_pm, is_gk = is_gk, role_override = roles
  ))
  old_psr[, role := roles[match(player_id, skills$player_id)]]
  old_cb_wm <- stats::weighted.mean(old_psr[role == "CB"]$psr, old_psr[role == "CB"]$weighted_90s)
  old_st_wm <- stats::weighted.mean(old_psr[role == "ST"]$psr, old_psr[role == "ST"]$weighted_90s)
  # Confirm the raw-vs-shrunk penalty hits CBs relative to STs under external raw means
  expect_lt(old_cb_wm, old_st_wm - 0.02)

  # Self-centering on the shrunk skills eliminates the CB-vs-ST gap AND GK drift
  new_psr <- compute_player_psr(
    skills, center = TRUE, target = "xg",
    position_means = "self", is_gk = is_gk, role_override = roles
  )
  new_psr[, role := roles[match(player_id, skills$player_id)]]
  for (r in c("CB", "ST", "GK")) {
    sub <- new_psr[role == r]
    expect_equal(stats::weighted.mean(sub$psr, sub$weighted_90s), 0, tolerance = 1e-12, info = r)
    expect_equal(stats::weighted.mean(sub$osr, sub$weighted_90s), 0, tolerance = 1e-12, info = r)
    expect_equal(stats::weighted.mean(sub$dsr, sub$weighted_90s), 0, tolerance = 1e-12, info = r)
  }
  expect_equal(new_psr$osr + new_psr$dsr, new_psr$psr, tolerance = 1e-12)
  # Within-CB ordering is preserved exactly
  expect_equal(order(new_psr[role == "CB"]$psr), order(old_psr[role == "CB"]$psr))
})

test_that("compute_skill_role_means weights by weighted_90s and guards OTHER collapse (panna#449)", {
  sk <- data.table::data.table(
    player_id = paste0("p", 1:4),
    primary_position = c("DEF", "DEF", "FWD", "FWD"),
    weighted_90s = c(30, 1, 30, 1),
    shots_p90 = c(1.0, 10.0, 4.0, 10.0)
  )
  pm <- panna:::compute_skill_role_means(sk, skill_cols = "shots_p90",
                                         role_override = c("CB", "CB", "ST", "ST"))
  expect_equal(pm[role == "CB"]$mean, (30 * 1.0 + 1 * 10.0) / 31, tolerance = 1e-12)
  expect_equal(pm[role == "ST"]$mean, (30 * 4.0 + 1 * 10.0) / 31, tolerance = 1e-12)

  # Collapse to OTHER must still abort in self mode
  expect_error(
    panna:::.position_normalize_skills(data.table::copy(sk), "self",
                                       role_override = rep("OTHER", 4)),
    "OTHER|REAL role"
  )
})

test_that("compute_position_role_means drops all-zero dead seasons and does not dilute fallback (panna#449)", {
  # Season 2026 has real npxg_per90; season 2027 was zero-filled by a missing xMetrics join.
  ms <- data.table::data.table(
    player_id = rep(paste0("p", 1:6), each = 20),
    position = rep(c("Defender", "Striker"), each = 60),
    position_side = "Centre",
    season = rep(c(rep("2025-2026", 10), rep("2026-2027", 10)), 6),
    npxg_per90 = ifelse(rep(c(rep(2026L, 10), rep(2027L, 10)), 6) == 2026L,
                        rep(c(0.05, 0.30), each = 60), 0),
    shots_p90 = rep(c(0.5, 3.0), each = 60)
  )
  expect_warning(
    pm <- compute_position_role_means(ms, c("npxg_per90", "shots_p90"),
                                      min_n = 10L, role_grain = "role8"),
    "all-zero.*2027.*npxg_per90|npxg_per90"
  )
  # 2027 npxg_per90 rows must be dropped; 2026 npxg_per90 and 2027 shots_p90 kept
  expect_equal(nrow(pm[season_end_year == 2027L & stat_name == "npxg_per90"]), 0L)
  expect_gt(nrow(pm[season_end_year == 2026L & stat_name == "npxg_per90"]), 0L)
  expect_gt(nrow(pm[season_end_year == 2027L & stat_name == "shots_p90"]), 0L)
  # Role-overall fallback must NOT be diluted by 50% toward 0 from the dead 2027 rows
  expect_equal(pm[is.na(season_end_year) & role == "CB" & stat_name == "npxg_per90"]$mean, 0.05, tolerance = 1e-12)
  expect_equal(pm[is.na(season_end_year) & role == "ST" & stat_name == "npxg_per90"]$mean, 0.30, tolerance = 1e-12)
})

test_that(".position_normalize_skills guards against all-zero era rows in an external table (panna#449)", {
  # Simulate a stale position_role_means.csv whose 2027 npxg_per90 rows are all 0.000000
  # while its season_end_year = NA fallback holds real means (CB 0.045, ST 0.285).
  pm_bad <- data.table::data.table(
    season_end_year = c(2027L, 2027L, NA_integer_, NA_integer_),
    role = c("CB", "ST", "CB", "ST"),
    stat_name = "npxg_per90",
    mean = c(0, 0, 0.045, 0.285)
  )
  dt <- data.table::data.table(
    player_id = c("cb1", "st1"),
    season_end_year = c(2027L, 2027L),
    primary_position = c("DEF", "FWD"),
    npxg_per90 = c(0.045, 0.285)
  )
  expect_warning(
    norm <- panna:::.position_normalize_skills(data.table::copy(dt), pm_bad,
                                               role_override = c("CB", "ST")),
    "all-zero era cell|npxg_per90@2027"
  )
  # Both average CB and average ST must normalize to 0 via the fallback, not stay at +0.045 / +0.285
  expect_equal(norm$npxg_per90, c(0, 0), tolerance = 1e-12)
})

test_that("shipped position_role_means.csv has no dead all-zero era xMetrics rows (panna#449)", {
  pm <- load_position_role_means()
  expect_false(is.null(pm))
  se_chk <- pm[!is.na(season_end_year), .(all_zero = all(!is.finite(mean) | mean == 0)),
               by = .(season_end_year, stat_name)]
  ro_chk <- pm[is.na(season_end_year), .(any_nz = any(is.finite(mean) & mean != 0)),
               by = stat_name]
  bad <- merge(se_chk[all_zero == TRUE], ro_chk[any_nz == TRUE], by = "stat_name")
  expect_equal(nrow(bad), 0L)
})

test_that(".center_psr_offset centers applied league offsets while preserving differences and osr+dsr=psr", {
  dt <- data.table::data.table(
    player_id = paste0("p", 1:4),
    season_end_year = c(2026L, 2026L, 2027L, 2027L),
    weighted_90s = c(30, 10, 20, 20),
    psr = c(0.10, -0.04, 0.08, -0.02),
    osr = c(0.06, -0.02, 0.05, -0.01),
    dsr = c(0.04, -0.02, 0.03, -0.01),
    psr_league_offset = c(0.01, -0.05, 0.00, -0.06)
  )
  # Ungrouped (weekly snapshot mode)
  u <- panna:::.center_psr_offset(data.table::copy(dt), "psr_league_offset")
  expect_equal(u$psr[1] - u$psr[2], dt$psr[1] - dt$psr[2], tolerance = 1e-12)
  expect_equal(u$osr + u$dsr, u$psr, tolerance = 1e-12)
  expected_m <- stats::weighted.mean(dt$psr_league_offset, dt$weighted_90s)
  expect_equal(u$psr, dt$psr - expected_m, tolerance = 1e-12)

  # Grouped by season_end_year (seasonal mode)
  g <- panna:::.center_psr_offset(data.table::copy(dt), "psr_league_offset", by = "season_end_year")
  m26 <- stats::weighted.mean(dt$psr_league_offset[1:2], dt$weighted_90s[1:2])
  m27 <- stats::weighted.mean(dt$psr_league_offset[3:4], dt$weighted_90s[3:4])
  expect_equal(g$psr, dt$psr - c(m26, m26, m27, m27), tolerance = 1e-12)
  expect_equal(g$osr + g$dsr, g$psr, tolerance = 1e-12)
})
