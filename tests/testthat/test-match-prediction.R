# Tests for match prediction functions (Elo + lineup skill aggregation)


# =============================================================================
# Elo Rating System Tests
# =============================================================================

test_that("update_elo is zero-sum", {
  result <- update_elo(1500, 1500, home_goals = 2, away_goals = 1)
  total_before <- 1500 + 1500
  total_after <- result$new_home_elo + result$new_away_elo
  expect_equal(total_after, total_before, tolerance = 1e-10)
})

test_that("update_elo: home win increases home Elo", {
  result <- update_elo(1500, 1500, home_goals = 1, away_goals = 0)
  expect_true(result$new_home_elo > 1500)
  expect_true(result$new_away_elo < 1500)
})

test_that("update_elo: draw between equals causes small changes", {
  result <- update_elo(1500, 1500, home_goals = 1, away_goals = 1)
  # Home has advantage built in, so a draw means home slightly underperformed
  home_change <- abs(result$new_home_elo - 1500)
  expect_true(home_change < 20)  # small update
})

test_that("update_elo: goal difference multiplier amplifies large margins", {
  result_1goal <- update_elo(1500, 1500, home_goals = 1, away_goals = 0)
  result_3goal <- update_elo(1500, 1500, home_goals = 3, away_goals = 0)

  change_1 <- result_1goal$new_home_elo - 1500
  change_3 <- result_3goal$new_home_elo - 1500

  expect_true(change_3 > change_1)
})

test_that("update_elo remains zero-sum across many scenarios", {
  scenarios <- list(
    list(1600, 1400, 0, 0),
    list(1200, 1800, 3, 1),
    list(1500, 1500, 0, 2),
    list(1700, 1300, 1, 1)
  )

  for (s in scenarios) {
    result <- update_elo(s[[1]], s[[2]], s[[3]], s[[4]])
    total_before <- s[[1]] + s[[2]]
    total_after <- result$new_home_elo + result$new_away_elo
    expect_equal(total_after, total_before, tolerance = 1e-10)
  }
})

test_that("update_elo margin_sqrt mode is zero-sum", {
  result <- update_elo(1500, 1500, home_goals = 2, away_goals = 0,
                       update_mode = "margin_sqrt", home_xg = 1.8, away_xg = 0.4)
  expect_equal(result$new_home_elo + result$new_away_elo, 3000, tolerance = 1e-10)
})

test_that("update_elo margin_sqrt: a heavy favourite who draws LOSES Elo", {
  # Home far stronger -> expected to win by a margin; a 0-0 is a big
  # underperformance, so home Elo drops (the Spain-0-0 behaviour the margin
  # form exists to capture; a pure-outcome draw would barely move).
  result <- update_elo(2000, 1400, home_goals = 0, away_goals = 0,
                       update_mode = "margin_sqrt", margin_slope = 1.66)
  expect_true(result$new_home_elo < 2000)
})

test_that("update_elo margin_sqrt: NA xG falls back to goal diff; xG flatters less", {
  fallback <- update_elo(1500, 1500, 2, 0, update_mode = "margin_sqrt")  # xG NA -> GD
  # A 2-0 with weak xG (a lucky scoreline) should move home LESS than the
  # goal-diff-only update, because the blended margin is smaller.
  low_xg <- update_elo(1500, 1500, 2, 0, update_mode = "margin_sqrt",
                       home_xg = 0.8, away_xg = 0.6)
  expect_true(low_xg$new_home_elo < fallback$new_home_elo)
  expect_true(fallback$new_home_elo > 1500)  # still a win, still rises
})

test_that("update_elo defaults to outcome mode (back-compat)", {
  default_mode <- update_elo(1600, 1400, 2, 1)
  explicit     <- update_elo(1600, 1400, 2, 1, update_mode = "outcome")
  expect_equal(default_mode$new_home_elo, explicit$new_home_elo)
})


test_that("compute_match_elos returns correct structure", {
  results <- data.frame(
    match_id = paste0("m", 1:4),
    match_date = as.Date("2024-01-01") + c(0, 7, 14, 21),
    home_team = c("Team A", "Team B", "Team A", "Team C"),
    away_team = c("Team B", "Team C", "Team C", "Team A"),
    home_goals = c(2, 1, 0, 3),
    away_goals = c(1, 1, 1, 0)
  )

  res <- compute_match_elos(results)

  # New return shape: list(per_match, final_elos)
  expect_true(is.list(res))
  expect_true(all(c("per_match", "final_elos") %in% names(res)))
  elos <- res$per_match
  expect_true(is.data.frame(elos))
  expect_equal(nrow(elos), 4)
  expect_true(all(c("match_id", "home_elo", "away_elo", "elo_diff") %in% names(elos)))

  # First match: all teams start at 1500
  expect_equal(elos$home_elo[1], 1500)
  expect_equal(elos$away_elo[1], 1500)

  # final_elos covers exactly the unique teams in the input
  expect_setequal(names(res$final_elos), c("Team A", "Team B", "Team C"))
})


test_that("compute_match_elos disambiguates two different real clubs sharing one name (panna#204-sibling)", {
  # "Arsenal" the EPL club and "Arsenal" the Argentine club are different
  # team_ids and must not blend into one Elo trajectory. The one with more
  # rows here ("Arsenal", id a1) keeps the plain name; the other (id a2)
  # gets disambiguated.
  results <- data.frame(
    match_id = paste0("m", 1:6),
    match_date = as.Date("2024-01-01") + c(0, 7, 14, 21, 28, 35),
    home_team = c("Arsenal", "Team X", "Arsenal", "Team X", "Arsenal", "Team Y"),
    away_team = c("Team X", "Arsenal", "Team X", "Arsenal", "Team Z", "Arsenal"),
    home_team_id = c("a1", "x1", "a1", "x1", "a1", "y1"),
    away_team_id = c("x1", "a1", "x1", "a2", "z1", "a2"),
    home_goals = c(2, 1, 3, 0, 1, 2),
    away_goals = c(0, 1, 1, 0, 1, 1)
  )

  res <- compute_match_elos(results)

  expect_true("id_rename_map" %in% names(res))
  expect_length(res$id_rename_map, 1)
  expect_identical(names(res$id_rename_map), "a2")
  disambiguated <- res$id_rename_map[["a2"]]
  expect_true(grepl("^Arsenal \\[id:", disambiguated))

  # Both identities are present in final_elos under distinct keys, and the
  # low-volume identity's trajectory is NOT the same as the high-volume
  # one's (they never merged into a single state).
  expect_true("Arsenal" %in% names(res$final_elos))
  expect_true(disambiguated %in% names(res$final_elos))
  expect_false(isTRUE(all.equal(
    unname(res$final_elos["Arsenal"]), unname(res$final_elos[disambiguated])
  )))
})


test_that("compute_match_elos is unchanged when no team_id columns are present (backward compat)", {
  # Old callers / existing tests without home_team_id/away_team_id must see
  # zero behavior change -- .disambiguate_collided_team_names() is a no-op.
  results <- data.frame(
    match_id = paste0("m", 1:2),
    match_date = as.Date("2024-01-01") + c(0, 7),
    home_team = c("Arsenal", "Team X"),
    away_team = c("Team X", "Arsenal"),
    home_goals = c(2, 1),
    away_goals = c(0, 1)
  )
  res <- compute_match_elos(results)
  expect_length(res$id_rename_map, 0)
  expect_setequal(names(res$final_elos), c("Arsenal", "Team X"))
})


test_that("compute_match_elos handles NA goals (unplayed matches)", {
  results <- data.frame(
    match_id = paste0("m", 1:3),
    match_date = as.Date("2024-01-01") + c(0, 7, 14),
    home_team = c("Team A", "Team A", "Team A"),
    away_team = c("Team B", "Team B", "Team B"),
    home_goals = c(1, NA, 2),
    away_goals = c(0, NA, 1)
  )

  elos <- compute_match_elos(results)$per_match

  # Match 2 has NA goals, so Elos shouldn't change between match 2 and 3's pre-match
  # Match 1 updates Elo; match 2 records but doesn't update; match 3 uses same pre-match Elo as match 2
  expect_equal(elos$home_elo[2], elos$home_elo[3])
})


test_that("compute_match_elos: pre-match Elo reflects prior results", {
  results <- data.frame(
    match_id = c("m1", "m2"),
    match_date = as.Date("2024-01-01") + c(0, 7),
    home_team = c("Team A", "Team A"),
    away_team = c("Team B", "Team B"),
    home_goals = c(3, 0),
    away_goals = c(0, 0)
  )

  elos <- compute_match_elos(results)$per_match

  # After a 3-0 home win, Team A's Elo for match 2 should be above 1500
  expect_true(elos$home_elo[2] > 1500)
  expect_true(elos$away_elo[2] < 1500)
})


test_that("compute_match_elos does NOT poison via NA team_name (regression test)", {
  # This is the bug from 2026-05-28: a single match with NA team_name
  # caused init_team_elos to have an NA-named entry, then the iteration's
  # `NA %in% names(elos)` returned TRUE, then elos[NA] returned NA,
  # which update_elo propagated to legitimate opponents. Cascaded so
  # every team that ever played a poisoned opponent ended up with NA Elo.
  results <- data.frame(
    match_id = paste0("m", 1:4),
    match_date = as.Date("2024-01-01") + c(0, 7, 14, 21),
    home_team = c("France", NA,    "France", "France"),
    away_team = c("Iceland", "Iceland", "Brazil", "Iceland"),
    home_goals = c(2, 1, 1, 3),
    away_goals = c(0, 0, 2, 1)
  )
  res <- compute_match_elos(results)
  # France should have a real Elo, not NA
  expect_false(is.na(res$final_elos["France"]))
  expect_true(res$final_elos["France"] > 1500)
  # Iceland too (it faced an NA-team in m2, but that should be skipped)
  expect_false(is.na(res$final_elos["Iceland"]))
})


test_that("init_team_elos filters NA team names", {
  e <- init_team_elos(c("A", "B", NA, "C"))
  expect_setequal(names(e), c("A", "B", "C"))
  expect_false(any(is.na(names(e))))
})


# =============================================================================
# aggregate_lineup_skills Tests
# =============================================================================

test_that("aggregate_lineup_skills returns correct structure", {
  lineups <- data.frame(
    match_id = rep("m1", 22),
    player_name = paste0("Player_", 1:22),
    team_name = rep(c("Home FC", "Away FC"), each = 11),
    team_position = rep(c("home", "away"), each = 11),
    is_starter = TRUE
  )

  skills <- data.frame(
    player_name = paste0("Player_", 1:22),
    goals_p90 = runif(22, 0, 1),
    tackles_won_p90 = runif(22, 0, 3)
  )

  result <- aggregate_lineup_skills(lineups, skills,
                                     attacking_stats = "goals_p90",
                                     defensive_stats = "tackles_won_p90")

  expect_true(is.data.frame(result))
  expect_equal(nrow(result), 1)  # one match
  expect_true("home_sk_att_goals" %in% names(result))
  expect_true("away_sk_def_tackles_won" %in% names(result))
})


test_that("aggregate_lineup_skills computes correct means", {
  lineups <- data.frame(
    match_id = rep("m1", 22),
    player_name = paste0("Player_", 1:22),
    team_name = rep(c("Home FC", "Away FC"), each = 11),
    team_position = rep(c("home", "away"), each = 11),
    is_starter = TRUE
  )

  skills <- data.frame(
    player_name = paste0("Player_", 1:22),
    goals_p90 = c(rep(1.0, 11), rep(0.5, 11))  # home=1.0, away=0.5
  )

  result <- aggregate_lineup_skills(lineups, skills,
                                     attacking_stats = "goals_p90",
                                     defensive_stats = character(0))

  expect_equal(result$home_sk_att_goals, 1.0, tolerance = 1e-10)
  expect_equal(result$away_sk_att_goals, 0.5, tolerance = 1e-10)
})


test_that("aggregate_lineup_skills warns about unmatched players", {
  lineups <- data.frame(
    match_id = rep("m1", 22),
    player_name = paste0("Player_", 1:22),
    team_name = rep(c("Home FC", "Away FC"), each = 11),
    team_position = rep(c("home", "away"), each = 11),
    is_starter = TRUE
  )

  # Only provide skills for half the players
  skills <- data.frame(
    player_name = paste0("Player_", 1:11),
    goals_p90 = rep(1.0, 11)
  )

  expect_warning(
    aggregate_lineup_skills(lineups, skills,
                             attacking_stats = "goals_p90",
                             defensive_stats = character(0)),
    "no matching"
  )
})


test_that("aggregate_lineup_skills composite is mean-of-means", {
  lineups <- data.frame(
    match_id = rep("m1", 22),
    player_name = paste0("Player_", 1:22),
    team_name = rep(c("Home FC", "Away FC"), each = 11),
    team_position = rep(c("home", "away"), each = 11),
    is_starter = TRUE
  )

  # Set up skills so stat1 mean = 2.0 and stat2 mean = 4.0 for home team
  skills <- data.frame(
    player_name = paste0("Player_", 1:22),
    goals_p90 = c(rep(2.0, 11), rep(1.0, 11)),
    shots_p90 = c(rep(4.0, 11), rep(1.0, 11))
  )

  result <- aggregate_lineup_skills(lineups, skills,
                                     attacking_stats = c("goals_p90", "shots_p90"),
                                     defensive_stats = character(0))

  # Mean-of-means: (2.0 + 4.0) / 2 = 3.0 (not pooled mean of all player-stat values)
  expect_equal(result$home_sk_att_composite, 3.0, tolerance = 1e-10)
})


test_that("aggregate_lineup_skills does not mutate input", {
  skills_orig <- data.frame(
    player_name = paste0("Player_", 1:22),
    goals_p90 = runif(22)
  )

  lineups <- data.frame(
    match_id = rep("m1", 22),
    player_name = paste0("Player_", 1:22),
    team_name = rep(c("Home FC", "Away FC"), each = 11),
    team_position = rep(c("home", "away"), each = 11),
    is_starter = TRUE
  )

  names_before <- names(skills_orig)
  nrow_before <- nrow(skills_orig)

  aggregate_lineup_skills(lineups, skills_orig,
                           attacking_stats = "goals_p90",
                           defensive_stats = character(0))

  expect_equal(names(skills_orig), names_before)
  expect_equal(nrow(skills_orig), nrow_before)
  # Verify no clean_name column was added to the original
  expect_false("clean_name" %in% names(skills_orig))
})


test_that("aggregate_lineup_skills computes defensive composite and differentials", {
  lineups <- data.frame(
    match_id = rep("m1", 22),
    player_name = paste0("Player_", 1:22),
    team_name = rep(c("Home FC", "Away FC"), each = 11),
    team_position = rep(c("home", "away"), each = 11),
    is_starter = TRUE
  )

  skills <- data.frame(
    player_name = paste0("Player_", 1:22),
    goals_p90 = c(rep(2.0, 11), rep(1.0, 11)),
    tackles_won_p90 = c(rep(3.0, 11), rep(1.0, 11))
  )

  result <- aggregate_lineup_skills(lineups, skills,
                                     attacking_stats = "goals_p90",
                                     defensive_stats = "tackles_won_p90")

  expect_true("home_sk_def_tackles_won" %in% names(result))
  expect_true("away_sk_def_tackles_won" %in% names(result))
  expect_true("sk_att_diff" %in% names(result))
  expect_true("sk_def_diff" %in% names(result))
  expect_equal(result$sk_att_diff, 2.0 - 1.0, tolerance = 1e-10)
  expect_equal(result$sk_def_diff, 3.0 - 1.0, tolerance = 1e-10)
})


test_that("aggregate_lineup_skills errors with no matching stat columns", {
  lineups <- data.frame(
    match_id = rep("m1", 22),
    player_name = paste0("Player_", 1:22),
    team_name = rep(c("Home FC", "Away FC"), each = 11),
    team_position = rep(c("home", "away"), each = 11),
    is_starter = TRUE
  )

  skills <- data.frame(
    player_name = paste0("Player_", 1:22),
    unrelated_col = runif(22)
  )

  expect_error(
    aggregate_lineup_skills(lineups, skills,
                             attacking_stats = "nonexistent_p90",
                             defensive_stats = character(0)),
    "No skill stat columns found"
  )
})


# =============================================================================
# Edge Case Tests (from code review)
# =============================================================================

test_that("update_elo rejects vector inputs", {
  expect_error(
    update_elo(1500, 1500, home_goals = c(1, 2), away_goals = c(0, 1)),
    "length"
  )
})

test_that("compute_match_elos handles NA team names without corruption", {
  results <- data.frame(
    match_id = paste0("m", 1:4),
    match_date = as.Date("2024-01-01") + c(0, 7, 14, 21),
    home_team = c("Team A", NA, "Team A", "Team B"),
    away_team = c("Team B", "Team A", "Team B", "Team A"),
    home_goals = c(2, 1, 1, 0),
    away_goals = c(1, 0, 0, 1)
  )

  elos <- compute_match_elos(results)$per_match

  # Row 2 should have NA Elos (NA team)
  expect_true(is.na(elos$home_elo[2]))
  expect_true(is.na(elos$away_elo[2]))

  # Rows 1, 3, 4 should have valid Elos (NA row should not corrupt them)
  expect_false(is.na(elos$home_elo[1]))
  expect_false(is.na(elos$home_elo[3]))
  expect_false(is.na(elos$home_elo[4]))
})


# =============================================================================
# .grouped_cv_folds Tests
# =============================================================================

test_that(".grouped_cv_folds keeps every group's rows in a single fold", {
  group_ids <- rep(c("m1", "m2", "m3", "m4", "m5", "m6"), each = 2)
  folds <- panna:::.grouped_cv_folds(group_ids, nfolds = 3)

  expect_length(folds, 3)
  # Every row covered exactly once across the folds
  expect_equal(sort(unname(unlist(folds))), seq_along(group_ids))
  # A group's two rows never split across folds
  row_fold <- integer(length(group_ids))
  for (f in seq_along(folds)) row_fold[folds[[f]]] <- f
  for (g in unique(group_ids)) {
    idx <- which(group_ids == g)
    expect_equal(length(unique(row_fold[idx])), 1)
  }
})

test_that(".grouped_cv_folds errors on NA group_ids", {
  expect_error(
    panna:::.grouped_cv_folds(c("m1", NA, "m2"), nfolds = 2),
    "must not contain NA"
  )
})

test_that(".grouped_cv_folds reduces nfolds when there are fewer groups than folds", {
  group_ids <- rep(c("m1", "m2"), each = 3)
  expect_warning(
    folds <- panna:::.grouped_cv_folds(group_ids, nfolds = 5),
    "distinct group"
  )
  expect_length(folds, 2)
  expect_equal(sort(unname(unlist(folds))), seq_along(group_ids))
})


test_that("compute_team_rolling_features keeps same-name clubs apart (R033)", {
  # Two different clubs called "Liverpool" (L1, L2). L1 wins m1 and m3; L2
  # loses m2 in between. L1's form going into m4 is its own two wins only.
  results <- data.frame(
    match_id = paste0("m", 1:4),
    match_date = as.Date("2024-01-01") + 0:3,
    home_team = c("Liverpool", "Liverpool", "Liverpool", "Liverpool"),
    away_team = c("X", "Y", "Z", "W"),
    home_team_id = c("L1", "L2", "L1", "L1"),
    away_team_id = c("x", "y", "z", "w"),
    home_goals = c(2, 0, 1, 1), away_goals = c(0, 3, 0, 1),
    home_xg = 1, away_xg = 1
  )
  rf <- data.table::as.data.table(compute_team_rolling_features(results, windows = 2L))
  expect_equal(rf[match_id == "m4", home_points_last_2], 3)
  # L2 has played once before nothing: its only match carries no 2-match form
  expect_true(is.na(rf[match_id == "m2", home_points_last_2]))
})

test_that(".fit_xgb_model is reproducible and leaves the caller's random stream alone", {
  skip_if_not_installed("xgboost")
  set.seed(1); n <- 600
  X <- matrix(stats::rnorm(n * 5), n); colnames(X) <- paste0("f", 1:5)
  y <- sample(0:2, n, replace = TRUE)
  fit <- function(...) fit_outcome_xgb(X, y, nfolds = 3L, nrounds = 30L, early_stopping = 5L, verbose = 0L, ...)
  set.seed(11); a <- fit()
  set.seed(99); b <- fit()                       # different caller state, same result
  expect_identical(a$best_nrounds, b$best_nrounds)
  expect_equal(predict(a$model, xgboost::xgb.DMatrix(X)), predict(b$model, xgboost::xgb.DMatrix(X)))
  set.seed(5); before <- stats::runif(1); set.seed(5); invisible(fit()); after <- stats::runif(1)
  expect_identical(before, after)                 # with_seed restored the stream
})

test_that(".fit_xgb_model is reproducible on the grouped-fold path the pipeline uses", {
  skip_if_not_installed("xgboost")
  set.seed(2); n <- 600
  X <- matrix(stats::rnorm(n * 5), n); colnames(X) <- paste0("f", 1:5)
  y <- sample(0:2, n, replace = TRUE)
  g <- rep(seq_len(n / 2), 2)                    # a match and its mirror share a group
  fit <- function() fit_outcome_xgb(X, y, nfolds = 3L, nrounds = 30L, early_stopping = 5L,
                                    verbose = 0L, group_ids = g)
  set.seed(21); a <- fit()
  set.seed(77); b <- fit()
  expect_identical(a$best_nrounds, b$best_nrounds)
  expect_equal(predict(a$model, xgboost::xgb.DMatrix(X)), predict(b$model, xgboost::xgb.DMatrix(X)))
})


# =============================================================================
# Played-Match Lineup Supplementation Regression Tests (SEY 2027 NA EPR Fix)
# =============================================================================

test_that("supplement_played_lineups fills missing newer-season matches and preserves existing ones", {
  make_xi <- function(mid, mdate, h_team, a_team, h_prefix, a_prefix) {
    data.frame(
      match_id = rep(mid, 4),
      match_date = rep(mdate, 4),
      player_id = c(paste0(h_prefix, 1:2), paste0(a_prefix, 1:2)),
      player_name = c(paste0("Home ", 1:2), paste0("Away ", 1:2)),
      team_id = c(h_team, h_team, a_team, a_team),
      team_name = c("Home FC", "Home FC", "Away FC", "Away FC"),
      team_position = c("home", "home", "away", "away"),
      position = c("Goalkeeper", "Forward", "Goalkeeper", "Forward"),
      is_starter = TRUE,
      sub_on_minute = 0,
      stringsAsFactors = FALSE
    )
  }

  # Stale RAPM cache stops at Aug 2026 (m_aug only); m_sep is missing
  rapm_lu <- make_xi("m_aug", "2026-08-22Z", "t1", "t2", "p_h_", "p_a_")
  # opta_lineups has BOTH matches plus a used-sub quirk and a duplicate row on m_sep
  opta_lu <- rbind(
    make_xi("m_aug", "2026-08-22Z", "t1", "t2", "p_alt_h_", "p_alt_a_"),
    make_xi("m_sep", "2026-09-19Z", "t1", "t2", "p_h_", "p_a_"),
    # Duplicate starter row on m_sep (should be deduplicated)
    data.frame(
      match_id = "m_sep", match_date = "2026-09-19Z",
      player_id = "p_h_1", player_name = "Home 1",
      team_id = "t1", team_name = "Home FC",
      team_position = "home", position = "Goalkeeper",
      is_starter = TRUE, sub_on_minute = 0, stringsAsFactors = FALSE
    ),
    # Feed-quirk used substitute flagged as starter (sub_on_minute = 75 -> must be dropped)
    data.frame(
      match_id = "m_sep", match_date = "2026-09-19Z",
      player_id = "p_sub_9", player_name = "Late Sub",
      team_id = "t1", team_name = "Home FC",
      team_position = "home", position = "Midfielder",
      is_starter = TRUE, sub_on_minute = 75, stringsAsFactors = FALSE
    ),
    # Non-starter bench row (must be dropped)
    data.frame(
      match_id = "m_sep", match_date = "2026-09-19Z",
      player_id = "p_bench_8", player_name = "Bench Player",
      team_id = "t2", team_name = "Away FC",
      team_position = "away", position = "Defender",
      is_starter = FALSE, sub_on_minute = NA_real_, stringsAsFactors = FALSE
    )
  )

  merged <- panna:::supplement_played_lineups(rapm_lu, c("m_aug", "m_sep"), opta_lu)

  # Existing complete match m_aug is untouched (keeps original p_h_ / p_a_ IDs, not p_alt_)
  aug_rows <- merged[merged$match_id == "m_aug", ]
  expect_equal(nrow(aug_rows), 4L)
  expect_true(all(grepl("^p_[ha]_", aug_rows$player_id)))

  # Missing match m_sep is supplemented cleanly with 4 unique starters (no dup, no sub, no bench)
  sep_rows <- merged[merged$match_id == "m_sep", ]
  expect_equal(nrow(sep_rows), 4L)
  expect_false("p_sub_9" %in% sep_rows$player_id)
  expect_false("p_bench_8" %in% sep_rows$player_id)

  # Downstream aggregate_lineup_ratings produces non-NA home_sum_epr for BOTH matches
  ratings <- data.frame(
    player_id = c("p_h_1", "p_h_2", "p_a_1", "p_a_2"),
    player_name = c("Home 1", "Home 2", "Away 1", "Away 2"),
    season_end_year = 2027L,
    panna = c(0.10, 0.30, 0.05, 0.15),
    offense = c(0.02, 0.25, 0.01, 0.12),
    defense = c(0.08, 0.05, 0.04, 0.03),
    spm = c(0.05, 0.20, 0.02, 0.10),
    epr = c(0.12, 0.28, 0.04, 0.11),
    epr_offensive = c(0.02, 0.22, 0.01, 0.09),
    epr_defensive = c(0.10, 0.06, 0.03, 0.02),
    stringsAsFactors = FALSE
  )
  tr <- aggregate_lineup_ratings(merged, ratings, season_end_year = 2027L)
  expect_setequal(tr$match_id, c("m_aug", "m_sep"))
  expect_true(all(is.finite(tr$home_sum_epr)))
  expect_true(all(is.finite(tr$away_sum_epr)))
  expect_equal(tr$home_sum_epr[tr$match_id == "m_sep"], 0.40, tolerance = 1e-8)
})


test_that("supplement_played_lineups reads parquet path and repairs single-sided matches", {
  skip_if_not_installed("arrow")

  # Partial base: m1 has only home side (missing away)
  partial_base <- data.frame(
    match_id = c("m1", "m1"),
    match_date = as.Date("2026-09-12"),
    player_id = c("h1", "h2"),
    player_name = c("H1", "H2"),
    team_id = c("th", "th"),
    team_name = c("Home", "Home"),
    team_position = c("home", "home"),
    position = c("Goalkeeper", "Forward"),
    is_starter = TRUE,
    stringsAsFactors = FALSE
  )

  supp_full <- data.frame(
    match_id = rep("m1", 4),
    match_date = rep("2026-09-12Z", 4),
    player_id = c("h1", "h2", "a1", "a2"),
    player_name = c("H1", "H2", "A1", "A2"),
    team_id = c("th", "th", "ta", "ta"),
    team_name = c("Home", "Home", "Away", "Away"),
    team_position = c("home", "home", "away", "away"),
    position = c("Goalkeeper", "Forward", "Goalkeeper", "Forward"),
    is_starter = TRUE,
    sub_on_minute = 0,
    team_kit_json = "ignored_large_blob",
    stringsAsFactors = FALSE
  )
  pq_path <- tempfile(fileext = ".parquet")
  on.exit(unlink(pq_path), add = TRUE)
  arrow::write_parquet(supp_full, pq_path)

  repaired <- panna:::supplement_played_lineups(partial_base, "m1", pq_path)
  expect_equal(nrow(repaired), 4L)
  expect_setequal(repaired$team_position, c("home", "away"))
  expect_false("team_kit_json" %in% names(repaired))
  expect_s3_class(repaired$match_date, "Date")

  # Fast path: when all played matches are already complete, missing parquet path is never needed
  same <- panna:::supplement_played_lineups(repaired, "m1", tempfile(fileext = ".parquet"))
  expect_equal(nrow(same), 4L)

  # NULL base + parquet pushdown filters out bench / NA-starter rows
  supp_mixed <- rbind(
    supp_full,
    data.frame(
      match_id = c("m1", "m1"),
      match_date = c("2026-09-12Z", "2026-09-12Z"),
      player_id = c("sub1", "na1"),
      player_name = c("Sub1", "Na1"),
      team_id = c("th", "ta"),
      team_name = c("Home", "Away"),
      team_position = c("home", "away"),
      position = c("Forward", "Midfielder"),
      is_starter = c(FALSE, NA),
      sub_on_minute = c(70, 0),
      team_kit_json = c("x", "y"),
      stringsAsFactors = FALSE
    )
  )
  pq_mixed <- tempfile(fileext = ".parquet")
  on.exit(unlink(pq_mixed), add = TRUE)
  arrow::write_parquet(supp_mixed, pq_mixed)
  from_null <- panna:::supplement_played_lineups(NULL, "m1", pq_mixed)
  expect_equal(nrow(from_null), 4L)
  expect_true(all(from_null$is_starter))
})


test_that("step 02 and 02b scripts supplement played lineups from opta_lineups.parquet", {
  step02 <- file.path("..", "..", "data-raw", "match-predictions-opta", "02_player_ratings_to_team.R")
  step02b <- file.path("..", "..", "data-raw", "match-predictions-opta", "02b_team_skill_features.R")
  skip_if_not(file.exists(step02), "data-raw/ not present in installed tarball check")
  src02 <- paste(readLines(step02, warn = FALSE), collapse = "\n")
  src02b <- paste(readLines(step02b, warn = FALSE), collapse = "\n")
  expect_true(grepl("supplement_played_lineups\\(", src02))
  expect_true(grepl("supplement_played_lineups\\(", src02b))
  # Step 02b must defer lineup loading until after .estimate_prematch_skills_batch()
  # so lineups + Arrow buffers do not stack with the skills batch peak on 16 GB runners.
  pos_batch <- regexpr("\\.estimate_prematch_skills_batch\\(", src02b)
  pos_lu <- regexpr("supplement_played_lineups\\(", src02b)
  expect_true(pos_batch > 0L && pos_lu > pos_batch)
})


test_that(".attach_asof_weekly_snapshots enforces strict pre-match R005 lookup and fails if missing", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("data.table")

  pq <- tempfile(fileext = ".parquet")
  on.exit(unlink(pq), add = TRUE)

  snaps <- data.frame(
    player_id = c("p1", "p1", "p1", "p2"),
    snapshot_date = as.Date(c("2025-08-10", "2025-08-17", "2025-08-24", "2025-08-17")),
    epr = c(0.10, 0.25, 0.99, 0.40),
    epr_offensive = c(0.06, 0.15, 0.60, 0.20),
    epr_defensive = c(0.04, 0.10, 0.39, 0.20),
    stringsAsFactors = FALSE
  )
  arrow::write_parquet(snaps, pq)

  # Match on 2025-08-17 -> ref_ = 2025-08-16: must get 2025-08-10 snapshot (NOT 2025-08-17).
  # Match on 2025-08-18 -> ref_ = 2025-08-17: gets 2025-08-17 snapshot.
  # p2 on 2025-08-17 -> ref_ = 2025-08-16: no prior snapshot -> NA.
  # Upcoming row (ref_ = NA): stays NA.
  lu <- data.table::data.table(
    i_ = 1:4,
    player_id = c("p1", "p1", "p2", "p1"),
    ref_ = as.Date(c("2025-08-16", "2025-08-17", "2025-08-16", NA))
  )

  suppressMessages(
    panna:::.attach_asof_weekly_snapshots(
      lu, pq, c("epr", "epr_offensive", "epr_defensive"), "EPR"
    )
  )

  expect_equal(lu$asof_epr, c(0.10, 0.25, NA_real_, NA_real_))
  expect_equal(lu$asof_epr_offensive, c(0.06, 0.15, NA_real_, NA_real_))
  expect_equal(lu$asof_epr_defensive, c(0.04, 0.10, NA_real_, NA_real_))

  expect_error(
    panna:::.attach_asof_weekly_snapshots(
      lu, file.path(tempdir(), "does_not_exist_epr.parquet"),
      c("epr", "epr_offensive", "epr_defensive"), "EPR"
    ),
    "R005"
  )
})


test_that("step 02 section 5b attaches as-at EPR/PSR/SPM without requiring preloaded epr_dt", {
  step02 <- file.path("..", "..", "data-raw", "match-predictions-opta", "02_player_ratings_to_team.R")
  skip_if_not(file.exists(step02), "data-raw/ not present in installed tarball check")
  skip_if_not_installed("arrow")
  skip_if_not_installed("data.table")

  src <- readLines(step02, warn = FALSE)
  i0 <- grep("^# 5b\\. As-at ratings for played matches", src)
  i1 <- grep("^# 6\\. Aggregate Ratings to Team Level", src)
  expect_length(i0, 1L)
  expect_length(i1, 1L)
  block <- parse(text = src[i0:(i1 - 1L)])

  tmp_dir <- tempfile("step02_5b_")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  arrow::write_parquet(
    data.frame(
      player_id = c("p1", "p1", "p2"),
      snapshot_date = as.Date(c("2025-08-10", "2025-08-17", "2025-08-17")),
      epr = c(0.12, 0.88, 0.30),
      epr_offensive = c(0.07, 0.50, 0.15),
      epr_defensive = c(0.05, 0.38, 0.15),
      stringsAsFactors = FALSE
    ),
    file.path(tmp_dir, "opta_epr_weekly.parquet")
  )
  arrow::write_parquet(
    data.frame(
      player_id = c("p1", "p1"),
      snapshot_date = as.Date(c("2025-08-11", "2025-08-17")),
      psr = c(0.22, 0.77),
      osr = c(0.12, 0.40),
      dsr = c(0.10, 0.37),
      stringsAsFactors = FALSE
    ),
    file.path(tmp_dir, "opta_psr_weekly.parquet")
  )

  # Run section 5b in an isolated env with NO epr_dt defined (regression test for
  # dbf29422 moving seasonal EPR into .load_seasonal_epr()).
  env <- new.env(parent = asNamespace("panna"))
  env$opta_data_dir <- function() tmp_dir
  env$played <- data.frame(
    match_id = "m1",
    match_date = as.Date("2025-08-17"),
    season_end_year = 2026L,
    stringsAsFactors = FALSE
  )
  env$lineups <- data.frame(
    match_id = c("m1", "m1"),
    player_id = c("p1", "p2"),
    stringsAsFactors = FALSE
  )
  env$ratings <- data.frame(
    player_id = c("p1", "p2"),
    season_end_year = c(2025L, 2026L),
    spm = c(0.31, 0.95),
    stringsAsFactors = FALSE
  )

  suppressMessages(for (expr in block) eval(expr, env))

  out <- env$lineups
  # p1 gets strictly pre-match EPR (0.12) and PSR (0.22), plus previous-season SPM (0.31)
  expect_equal(out$asof_epr[out$player_id == "p1"], 0.12)
  expect_equal(out$asof_psr[out$player_id == "p1"], 0.22)
  expect_equal(out$asof_spm[out$player_id == "p1"], 0.31)
  # p2 has only a match-day EPR snapshot and same-season SPM -> zero-filled (no leakage)
  expect_equal(out$asof_epr[out$player_id == "p2"], 0)
  expect_equal(out$asof_psr[out$player_id == "p2"], 0)
  expect_equal(out$asof_spm[out$player_id == "p2"], 0)
})
