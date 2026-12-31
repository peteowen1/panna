test_that("fit_hierarchical_ridge_dc separates league strength from scoring environment and is causal", {
  # Two isolated domestic leagues (StrongLg vs WeakLg) plus a handful of cross-league games:
  # StrongLg teams dominate WeakLg teams 3-0; WeakLg also has high domestic scoring (4-4 draws).
  set.seed(42)
  rows <- list()
  k <- 0L
  d0 <- as.Date("2024-08-01")
  st <- paste0("S", 1:4)
  wk <- paste0("W", 1:4)
  for (r in 1:12) {
    md <- d0 + r * 7L
    # StrongLg: tight low-scoring (1-0 / 1-1)
    k <- k + 1L; rows[[k]] <- data.frame(match_date = md, competition = "StrongLg", home_team = st[1], away_team = st[2], home_goals = 1, away_goals = 0, is_dom_league = TRUE, is_cross_league = FALSE, is_cup = FALSE)
    k <- k + 1L; rows[[k]] <- data.frame(match_date = md, competition = "StrongLg", home_team = st[3], away_team = st[4], home_goals = 1, away_goals = 1, is_dom_league = TRUE, is_cross_league = FALSE, is_cup = FALSE)
    # WeakLg: wide-open high-scoring (4-3 / 3-3)
    k <- k + 1L; rows[[k]] <- data.frame(match_date = md, competition = "WeakLg", home_team = wk[1], away_team = wk[2], home_goals = 4, away_goals = 3, is_dom_league = TRUE, is_cross_league = FALSE, is_cup = FALSE)
    k <- k + 1L; rows[[k]] <- data.frame(match_date = md, competition = "WeakLg", home_team = wk[3], away_team = wk[4], home_goals = 3, away_goals = 3, is_dom_league = TRUE, is_cross_league = FALSE, is_cup = FALSE)
  }
  # Cross-league bridge matches (StrongLg beats WeakLg 3-0 at home, 2-0 away)
  for (r in 1:4) {
    md <- d0 + (r * 2 + 2) * 7L
    k <- k + 1L; rows[[k]] <- data.frame(match_date = md, competition = "UCL", home_team = st[r], away_team = wk[r], home_goals = 3, away_goals = 0, is_dom_league = FALSE, is_cross_league = TRUE, is_cup = FALSE)
    k <- k + 1L; rows[[k]] <- data.frame(match_date = md, competition = "UCL", home_team = wk[r], away_team = st[r], home_goals = 0, away_goals = 2, is_dom_league = FALSE, is_cross_league = TRUE, is_cup = FALSE)
  }
  # Future match AFTER cutoff MUST NOT affect fit as_of_date = 2025-01-01
  df <- do.call(rbind, rows)
  df_fut <- rbind(df, data.frame(match_date = as.Date("2025-02-01"), competition = "UCL", home_team = "W1", away_team = "S1", home_goals = 9, away_goals = 0, is_dom_league = FALSE, is_cross_league = TRUE, is_cup = FALSE))

  f1 <- fit_hierarchical_ridge_dc(df, as_of_date = as.Date("2025-01-01"))
  f2 <- fit_hierarchical_ridge_dc(df_fut, as_of_date = as.Date("2025-01-01"))
  expect_equal(f1$mu, f2$mu, tolerance = 1e-12)
  expect_equal(f1$leagues, f2$leagues, tolerance = 1e-12)
  expect_equal(f1$teams, f2$teams, tolerance = 1e-12)

  # StrongLg strength Ls > WeakLg Ls; WeakLg scoring environment Le > StrongLg Le
  ls_s <- f1$leagues$ls[f1$leagues$league == "StrongLg"]
  ls_w <- f1$leagues$ls[f1$leagues$league == "WeakLg"]
  le_s <- f1$leagues$le[f1$leagues$league == "StrongLg"]
  le_w <- f1$leagues$le[f1$leagues$league == "WeakLg"]
  expect_gt(ls_s, ls_w + 0.3)
  expect_gt(le_w, le_s + 0.2)

  # Predictions: valid simplex, StrongLg favored over WeakLg, unseen teams fall back cleanly
  p <- predict_hierarchical_ridge_dc(f1, c("S1", "W1", "UnseenA"), c("W1", "S1", "UnseenB"), is_cross_league = TRUE)
  expect_equal(nrow(p), 3L)
  expect_equal(p$prob_H + p$prob_D + p$prob_A, rep(1.0, 3L), tolerance = 1e-10)
  expect_gt(p$prob_H[1], 0.70)
  expect_lt(p$prob_H[2], 0.30)
  expect_true(all(is.finite(unlist(p))))
})

test_that("fit_hierarchical_ridge_dc handles empty input and neutral venue symmetry", {
  f0 <- fit_hierarchical_ridge_dc(data.frame(
    match_date = as.Date(character(0)), competition = character(0),
    home_team = character(0), away_team = character(0),
    home_goals = numeric(0), away_goals = numeric(0)
  ))
  p <- predict_hierarchical_ridge_dc(f0, "A", "B", is_neutral_venue = TRUE)
  expect_equal(p$prob_H, p$prob_A, tolerance = 1e-12)
})
