test_that("compute_referee_profiles is strictly causal and shrinks low-sample referees smoothly", {
  m <- data.table::data.table(
    match_date = as.Date(c("2024-08-10", "2024-08-17", "2024-08-24", "2024-09-10")),
    league = rep("ENG", 4),
    referee = c("Mike\u00a0Dean", "Mike Dean", "Rookie Ref", "Mike Dean"),
    total_cards = c(6, 7, 2, 20), # 2024-09-10 MUST NOT leak before 2024-09-01!
    total_fouls = c(26, 28, 18, 45),
    total_pens = c(1, 1, 0, 5)
  )
  prof <- compute_referee_profiles(m, asof_date = as.Date("2024-09-01"), n0_cards = 15, n0_pens = 35)
  expect_equal(nrow(prof), 2L)
  md <- prof[referee == "Mike Dean"]
  rk <- prof[referee == "Rookie Ref"]
  expect_equal(md$n_matches, 2L) # future 2024-09-10 excluded
  expect_gt(md$ref_cards_delta, 0.0)
  expect_gt(md$ref_pen_delta, 0.0)
  expect_lt(rk$ref_cards_delta, 0.0)
  # Shrinkage keeps 2-match deviation modest relative to raw (+1.5)
  expect_lt(abs(md$ref_cards_delta), 0.5)
})

test_that("price_football_cards_and_penalties preserves symmetry, monotonicity, and referee response", {
  # Strict card ref vs lenient ref on identical teams
  res <- price_football_cards_and_penalties(
    league_cards = 4.2,
    home_team_cards = c(2.4, 1.8), away_team_cards = c(1.8, 2.4),
    home_team_fouls = c(13, 10),   away_team_fouls = c(10, 13),
    ref_cards_delta = c(0.8, 0.8),
    ref_pen_delta   = c(0.15, 0.15),
    cards_line = 3.5
  )
  # Exact Home <-> Away team symmetry
  expect_equal(res$exp_total_cards[1], res$exp_total_cards[2], tolerance = 1e-12)
  expect_equal(res$p_over_cards[1], res$p_over_cards[2], tolerance = 1e-12)
  expect_equal(res$p_over_cards + res$p_under_cards, c(1, 1), tolerance = 1e-12)

  # Strict ref raises expected cards, Over prob, and Penalty prob vs lenient ref
  cmp <- price_football_cards_and_penalties(
    ref_cards_delta = c(-0.8, 0.8),
    ref_pen_delta   = c(-0.1, 0.15),
    cards_line = 4.5
  )
  expect_gt(cmp$exp_total_cards[2], cmp$exp_total_cards[1] + 1.0)
  expect_gt(cmp$p_over_cards[2], cmp$p_over_cards[1] + 0.15)
  expect_gt(cmp$p_penalty_awarded[2], cmp$p_penalty_awarded[1])

  # Monotonicity across card lines 2.5 > 3.5 > 4.5 > 5.5
  mono <- price_football_cards_and_penalties(cards_line = c(2.5, 3.5, 4.5, 5.5))
  expect_true(all(diff(mono$p_over_cards) < 0))

  # Integer line 4.0 has non-zero push mass and fair probs still sum to 1
  int_l <- price_football_cards_and_penalties(cards_line = 4.0)
  expect_gt(int_l$p_push_cards, 0.10)
  expect_equal(int_l$p_over_cards + int_l$p_under_cards, 1.0, tolerance = 1e-12)
})
