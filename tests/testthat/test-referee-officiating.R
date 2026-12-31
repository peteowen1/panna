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

test_that("compute_stadium_derby_distance computes exact Haversine km and handles NA", {
  # North London Derby: Emirates (51.5549, -0.1084) vs Tottenham Hotspur Stadium (51.6043, -0.0662) ~ 6.2 km
  # Far away: Emirates vs St James' Park (54.9756, -1.6217) ~ 394 km
  d <- compute_stadium_derby_distance(
    lat1 = c(51.5549, 51.5549, NA_real_),
    lon1 = c(-0.1084, -0.1084, -0.1084),
    lat2 = c(51.6043, 54.9756, 51.6043),
    lon2 = c(-0.0662, -1.6217, -0.0662)
  )
  expect_true(d$dist_km[1] > 5.0 && d$dist_km[1] < 8.0)
  expect_equal(d$is_derby_25km[1], 1.0)
  expect_gt(d$inv_dist_derby[1], 0.80)
  expect_true(d$dist_km[2] > 380.0 && d$dist_km[2] < 410.0)
  expect_equal(d$is_derby_25km[2], 0.0)
  expect_lt(d$inv_dist_derby[2], 0.01)
  # NA fallback uses default_dist_km = 220
  expect_equal(d$dist_km[3], 220.0)
})

test_that("compute_match_cards_stakes is strictly date-batched and detects dead rubbers vs stakes", {
  # Build a 10-team synthetic season with 35 rounds played so standings are mature
  tms <- paste0("Team_", sprintf("%02d", 1:10))
  rows <- list()
  k <- 0L
  d0 <- as.Date("2025-08-10")
  # Team_01 dominates (wins all), Team_05/06 mid-table (draws), Team_09/10 lose all
  for (rnd in 1:34) {
    md <- d0 + rnd * 7L
    for (p in 1:5) {
      h <- tms[2 * p - 1]
      a <- tms[2 * p]
      hg <- if (p == 1) 3 else if (p == 5) 0 else 1
      ag <- if (p == 1) 0 else if (p == 5) 2 else 1
      k <- k + 1L
      rows[[k]] <- data.frame(
        match_date = md, league = "E0", season = "2025-26",
        home_team = h, away_team = a, home_goals = hg, away_goals = ag,
        stringsAsFactors = FALSE
      )
    }
  }
  # Add upcoming Round 35 matches (NA goals): mid-table dead rubber vs bottom-pair clash
  k <- k + 1L
  rows[[k]] <- data.frame(
    match_date = d0 + 35 * 7L, league = "E0", season = "2025-26",
    home_team = "Team_05", away_team = "Team_06", home_goals = NA_real_, away_goals = NA_real_,
    stringsAsFactors = FALSE
  )
  df <- do.call(rbind, rows)
  st1 <- compute_match_cards_stakes(df)
  expect_equal(nrow(st1), nrow(df))
  # Same-day & future causality: mutating Round 35 goals MUST NOT change Round 35 pre-match features
  df2 <- df
  df2$home_goals[nrow(df2)] <- 9
  df2$away_goals[nrow(df2)] <- 0
  st2 <- compute_match_cards_stakes(df2)
  expect_equal(st1[nrow(st1)], st2[nrow(st2)])
  # Early rounds have early_szn > 0 and frac_done near 0
  expect_gt(st1$early_szn[1], 0.9)
  expect_equal(st1$early_szn[nrow(st1)], 0.0)
})

test_that("compute_xi_card_propensity is strictly causal and separates aggressive vs clean XIs", {
  # Two teams, 11 starters each, across 5 historical matches + 1 target match
  make_match <- function(mid, mdate, h_cards, a_cards, h_wf, a_wf) {
    h <- data.frame(
      match_id = mid, match_date = mdate, league = "E0",
      player_id = paste0("H", 1:11), team_name = "HomeFC", team_position = "home",
      position = c("Goalkeeper", rep("Defender", 4), rep("Midfielder", 4), rep("Striker", 2)),
      is_starter = TRUE, minsPlayed = 90,
      yellowCard = c(0, rep(h_cards, 10)), redCard = 0,
      fouls = c(0, rep(1.5, 10)), wasFouled = c(0, rep(h_wf, 10)),
      attemptedTackleFoul = c(0, rep(0.8, 10)), challengeLost = c(0, rep(0.7, 10)),
      stringsAsFactors = FALSE
    )
    a <- data.frame(
      match_id = mid, match_date = mdate, league = "E0",
      player_id = paste0("A", 1:11), team_name = "AwayFC", team_position = "away",
      position = c("Goalkeeper", rep("Defender", 4), rep("Midfielder", 4), rep("Striker", 2)),
      is_starter = TRUE, minsPlayed = 90,
      yellowCard = c(0, rep(a_cards, 10)), redCard = 0,
      fouls = c(0, rep(1.0, 10)), wasFouled = c(0, rep(a_wf, 10)),
      attemptedTackleFoul = c(0, rep(0.5, 10)), challengeLost = c(0, rep(0.5, 10)),
      stringsAsFactors = FALSE
    )
    rbind(h, a)
  }
  ps <- do.call(rbind, lapply(1:5, function(i) {
    make_match(paste0("M", i), as.Date("2025-09-01") + i * 7L, 0.5, 0.0, 2.0, 0.5)
  }))
  # Target match M6: mutate M6 actual cards -> MUST NOT affect M6 pre-match propensity!
  m6a <- make_match("M6", as.Date("2025-11-01"), 0.0, 0.0, 0.0, 0.0)
  m6b <- make_match("M6", as.Date("2025-11-01"), 1.0, 1.0, 5.0, 5.0)
  res_a <- compute_xi_card_propensity(rbind(ps, m6a))
  res_b <- compute_xi_card_propensity(rbind(ps, m6b))
  expect_equal(res_a[match_id == "M6"], res_b[match_id == "M6"])
  # After 5 high-card matches, M6 xi_yc_sum must exceed M1 baseline
  expect_gt(res_a[match_id == "M6", xi_yc_sum], res_a[match_id == "M1", xi_yc_sum])
  expect_gt(res_a[match_id == "M6", xi_wf_sum], res_a[match_id == "M1", xi_wf_sum])
})

test_that("price_football_total_cards_v2 obeys physics, monotonicity, and graceful NA fallback", {
  base_row <- data.frame(
    lg_ewma_v2 = 4.1, ref_y_eb = 0.0, inv_dist_derby = 0.0,
    both_dead = 0.0, releg_6pt = 0.0, stakes_sum = 0.0,
    xi_yc_sum = 4.1, xi_wf_sum = 22.0, abs_elo_diff = 0.5
  )
  # 1. Stricter ref, local derby, relegation 6-pointer, card-prone XI -> higher exp_total_cards
  p_base <- price_football_total_cards_v2(base_row, mode = "confirmed_xi", cards_line = 3.5)
  p_ref  <- price_football_total_cards_v2(transform(base_row, ref_y_eb = 0.25), mode = "confirmed_xi", cards_line = 3.5)
  p_dby  <- price_football_total_cards_v2(transform(base_row, inv_dist_derby = 0.85), mode = "confirmed_xi", cards_line = 3.5)
  p_rel  <- price_football_total_cards_v2(transform(base_row, releg_6pt = 1.0, stakes_sum = 1.5), mode = "confirmed_xi", cards_line = 3.5)
  p_dead <- price_football_total_cards_v2(transform(base_row, both_dead = 1.0, dead_final4 = 1.0), mode = "confirmed_xi", cards_line = 3.5)
  p_xi   <- price_football_total_cards_v2(transform(base_row, xi_yc_sum = 5.4, xi_wf_sum = 28.0), mode = "confirmed_xi", cards_line = 3.5)

  expect_gt(p_ref$exp_total_cards, p_base$exp_total_cards)
  expect_gt(p_dby$exp_total_cards, p_base$exp_total_cards)
  expect_gt(p_rel$exp_total_cards, p_base$exp_total_cards)
  expect_lt(p_dead$exp_total_cards, p_base$exp_total_cards)
  expect_gt(p_xi$exp_total_cards, p_base$exp_total_cards)

  # 2. Predicted-XI mode works cleanly and obeys O/U monotonicity across 2.5..5.5
  p_mono <- price_football_total_cards_v2(
    data.frame(lg_ewma_v2 = rep(4.2, 4), pxi_yc_sum = rep(4.2, 4)),
    mode = "predicted_xi",
    cards_line = c(2.5, 3.5, 4.5, 5.5)
  )
  expect_true(all(diff(p_mono$p_over_cards) < 0))
  expect_equal(p_mono$p_over_cards + p_mono$p_under_cards, rep(1.0, 4), tolerance = 1e-12)

  # 3. Missing / NA optional columns fall back cleanly without NA output
  p_na <- price_football_total_cards_v2(
    data.frame(lg_ewma_v2 = 4.1, ref_y_eb = NA_real_, xi_yc_sum = NA_real_),
    mode = "confirmed_xi", cards_line = 4.0
  )
  expect_true(is.finite(p_na$exp_total_cards) && p_na$exp_total_cards > 0.5)
  expect_gt(p_na$p_push_cards, 0.10)
  expect_equal(p_na$p_over_cards + p_na$p_under_cards, 1.0, tolerance = 1e-12)
})

test_that("compute_hetero_cards_nb_size captures league, dead-rubber, and referee heterogeneity", {
  r_lg <- compute_hetero_cards_nb_size(c("SP1", "T1", "P1", "E0", "E1", "SC0", "UNKNOWN"))
  expect_true(all(is.finite(r_lg) & r_lg >= 2.5 & r_lg <= 200.0))
  # High-variance leagues (SP1, T1, P1) must have strictly lower r than E0/E1/SC0
  expect_lt(r_lg[1], r_lg[4])
  expect_lt(r_lg[2], r_lg[5])
  expect_lt(r_lg[3], r_lg[6])

  # Dead-rubber final-4 rounds and erratic referees widen variance (lower r)
  r_base <- compute_hetero_cards_nb_size("E0", dead_final4 = 0, ref_disp_eb = 0)
  r_dead <- compute_hetero_cards_nb_size("E0", dead_final4 = 1, ref_disp_eb = 0)
  r_err  <- compute_hetero_cards_nb_size("E0", dead_final4 = 0, ref_disp_eb = 0.5)
  expect_lt(r_dead, r_base)
  expect_lt(r_err, r_base)

  # NA inputs fall back gracefully
  r_na <- compute_hetero_cards_nb_size(NA_character_, dead_final4 = NA_real_, ref_disp_eb = NA_real_)
  expect_true(is.finite(r_na) && r_na > 10.0)
})
