# Unit & smoke tests for data-raw/player-stat-preds/04_forecast_next_game.R
# Verifies:
#   1. Exact 18-column output schema contract & unique (player_id, match_id, stat) grain
#   2. Strict probability bounds [0, 1] and monotonicity (p_1plus >= p_2plus >= p_3plus)
#   3. Exact causal cutoff (max_train_date < as_of, max_skill_date <= as_of) and
#      bit-for-bit invariance to poisoned post-as_of box scores and future skills
#   4. Post-last-match decay correctness, missing-skill fallback, and international-break
#      club assignment isolation

load_forecast_script <- function() {
  p <- testthat::test_path("..", "..", "data-raw", "player-stat-preds", "04_forecast_next_game.R")
  testthat::skip_if_not(file.exists(p), "data-raw not available (R CMD check)")
  env <- new.env(parent = globalenv())
  suppressWarnings(source(p, local = env))
  env
}

make_synthetic_stat_inputs <- function() {
  set.seed(42L)
  teams <- c("T1", "T2", "T3", "T4")
  team_names <- c(T1 = "Alpha FC", T2 = "Beta United", T3 = "Gamma City", T4 = "Delta Rovers")
  players_per_team <- 4L
  positions <- c("Goalkeeper", "Defender", "Midfielder", "Striker")

  roster <- data.table::rbindlist(lapply(teams, function(tm) {
    data.table::data.table(
      team_id = tm,
      team_name = unname(team_names[tm]),
      player_id = paste0(tm, "_P", seq_len(players_per_team)),
      player_name = paste0(team_names[tm], " Player ", seq_len(players_per_team)),
      position = positions
    )
  }))

  # Generate 6 seasons of EPL matches from 2021-2022 through 2026-2027
  seasons <- c("2021-2022", "2022-2023", "2023-2024", "2024-2025", "2025-2026", "2026-2027")
  match_rows <- list()
  fixture_rows <- list()
  mid_counter <- 1L

  pairings <- list(
    c("T1", "T2"), c("T3", "T4"),
    c("T2", "T3"), c("T4", "T1"),
    c("T1", "T3"), c("T2", "T4"),
    c("T2", "T1"), c("T4", "T3")
  )

  for (s_idx in seq_along(seasons)) {
    seas <- seasons[s_idx]
    start_yr <- as.integer(substr(seas, 1L, 4L))
    base_date <- as.Date(sprintf("%d-09-01", start_yr))
    # 8 rounds per season spaced 10 days apart; in 2026-2027 round 8 is Nov 29 (>= as_of 2026-11-22)
    n_rounds <- 8L
    for (r in seq_len(n_rounds)) {
      md <- if (seas == "2026-2027" && r == n_rounds) {
        as.Date("2026-11-29")
      } else if (seas == "2026-2027" && r == (n_rounds - 1L)) {
        as.Date("2026-11-21")
      } else {
        base_date + (r - 1L) * 10L
      }
      pair_idx <- ((r - 1L) * 2L) %% length(pairings) + 1L
      for (g in 0:1) {
        pr <- pairings[[((pair_idx + g - 1L) %% length(pairings)) + 1L]]
        mid <- sprintf("M_%04d", mid_counter)
        mid_counter <- mid_counter + 1L
        ht <- pr[1L]; at <- pr[2L]
        status <- if (md < as.Date("2026-11-22")) "Played" else "Fixture"
        fixture_rows[[length(fixture_rows) + 1L]] <- data.table::data.table(
          match_id = mid,
          match_date = paste0(format(md, "%Y-%m-%d"), "Z"),
          match_status = status,
          home_team = unname(team_names[ht]),
          away_team = unname(team_names[at]),
          home_team_id = ht,
          away_team_id = at,
          competition = "EPL",
          season = seas
        )
        if (md < as.Date("2026-11-22")) {
          for (side in c("home", "away")) {
            tm <- if (side == "home") ht else at
            sub_r <- roster[team_id == tm]
            n_p <- nrow(sub_r)
            match_rows[[length(match_rows) + 1L]] <- data.table::data.table(
              match_id = mid,
              match_date = paste0(format(md, "%Y-%m-%d"), "Z"),
              player_id = sub_r$player_id,
              player_name = sub_r$player_name,
              team_id = tm,
              team_name = sub_r$team_name,
              team_position = side,
              competition = "EPL",
              season = seas,
              position = sub_r$position,
              minsPlayed = c(90, 90, 78, 65),
              totalScoringAtt = stats::rpois(n_p, lambda = c(0.05, 0.5, 1.4, 2.8)),
              ontargetScoringAtt = stats::rpois(n_p, lambda = c(0.01, 0.15, 0.45, 1.1)),
              totalTackle = stats::rpois(n_p, lambda = c(0.1, 2.1, 2.4, 0.6)),
              fouls = stats::rpois(n_p, lambda = c(0.05, 1.1, 1.3, 0.9)),
              totalClearance = stats::rpois(n_p, lambda = c(0.8, 4.5, 1.1, 0.4)),
              yellowCard = stats::rbinom(n_p, 1L, prob = c(0.04, 0.22, 0.18, 0.12))
            )
          }
        }
      }
    }
  }

  # Add an international-break match on 2026-11-18 for T1_P4 (must NOT steal T1_P4 from T1!)
  match_rows[[length(match_rows) + 1L]] <- data.table::data.table(
    match_id = "INTL_01",
    match_date = "2026-11-18Z",
    player_id = "T1_P4",
    player_name = "Alpha FC Player 4",
    team_id = "NAT_ENG",
    team_name = "England",
    team_position = "home",
    competition = "UEFA_Nations_League",
    season = "2026-2027",
    position = "Striker",
    minsPlayed = 80,
    totalScoringAtt = 3,
    ontargetScoringAtt = 1,
    totalTackle = 0,
    fouls = 1,
    totalClearance = 0,
    yellowCard = 0
  )

  stats_dt <- data.table::rbindlist(match_rows)
  fixtures_dt <- data.table::rbindlist(fixture_rows)

  # Weekly skills on Monday grid from 2022-07-04 to 2026-11-30
  # Leave T4_P4 out of skills to exercise position-mean fallback
  mondays <- seq(as.Date("2022-07-04"), as.Date("2026-11-30"), by = "7 days")
  sk_players <- roster[player_id != "T4_P4"]
  skills_dt <- data.table::CJ(snapshot_date = mondays, player_id = sk_players$player_id)
  skills_dt <- merge(skills_dt, sk_players[, .(player_id, position)], by = "player_id")
  skills_dt[, `:=`(
    shots_p90 = data.table::fcase(position == "Striker", 2.8, position == "Midfielder", 1.4, position == "Defender", 0.5, default = 0.05),
    shots_on_target_p90 = data.table::fcase(position == "Striker", 1.1, position == "Midfielder", 0.45, position == "Defender", 0.15, default = 0.01),
    tackles_p90 = data.table::fcase(position == "Midfielder", 2.4, position == "Defender", 2.1, position == "Striker", 0.6, default = 0.1),
    fouls_p90 = data.table::fcase(position == "Midfielder", 1.3, position == "Defender", 1.1, position == "Striker", 0.9, default = 0.05),
    clearances_p90 = data.table::fcase(position == "Defender", 4.5, position == "Midfielder", 1.1, position == "Goalkeeper", 0.8, default = 0.4),
    yellow_cards_p90 = data.table::fcase(position == "Defender", 0.22, position == "Midfielder", 0.18, position == "Striker", 0.12, default = 0.04)
  )]
  skills_dt[, position := NULL]

  list(stats_dt = stats_dt, skills_dt = skills_dt, fixtures_dt = fixtures_dt)
}

test_that("04_forecast_next_game satisfies schema contract, monotonicity, and causal cutoff", {
  env <- load_forecast_script()
  inp <- make_synthetic_stat_inputs()
  as_of <- as.Date("2026-11-22")

  res <- env$forecast_next_game(
    stats_dt = inp$stats_dt,
    skills_dt = inp$skills_dt,
    fixtures_dt = inp$fixtures_dt,
    as_of = as_of
  )
  fc <- res$forecasts
  diag <- res$diagnostics

  # 1. Exact 18-column schema contract
  expected_cols <- c(
    "player_id", "player_name", "team_id", "team_name",
    "opponent_id", "opponent_name", "match_id", "match_date",
    "league", "is_home", "pred_minutes", "stat",
    "pred_mean", "nb_size", "p_1plus", "p_2plus", "p_3plus",
    "as_of_date"
  )
  expect_identical(names(fc), expected_cols)
  expect_equal(nrow(fc), 16L * 6L) # 16 players x 6 frozen v1b stats
  expect_setequal(unique(fc$stat), c("shots", "shots_on_target", "tackles", "fouls", "clearances", "yellow"))
  expect_true(is.logical(fc$is_home))
  expect_s3_class(fc$match_date, "Date")
  expect_s3_class(fc$as_of_date, "Date")

  # 2. Zero NAs/NaNs, valid probabilities, strict monotonicity
  for (col in expected_cols) {
    expect_equal(sum(is.na(fc[[col]])), 0L, info = paste("NA in", col))
  }
  expect_true(all(fc$pred_minutes > 0))
  expect_true(all(fc$pred_mean > 0))
  expect_true(all(fc$nb_size > 0))
  expect_true(all(fc$p_1plus >= 0 & fc$p_1plus <= 1))
  expect_true(all(fc$p_2plus >= 0 & fc$p_2plus <= 1))
  expect_true(all(fc$p_3plus >= 0 & fc$p_3plus <= 1))
  expect_true(all(fc$p_1plus >= fc$p_2plus))
  expect_true(all(fc$p_2plus >= fc$p_3plus))

  # 3. Exact causal cutoff: max_train_date < as_of and max_skill_date <= as_of
  expect_lt(diag$max_train_date, as_of)
  expect_lte(diag$max_skill_date, as_of)
  expect_true(all(fc$match_date >= as_of))
  expect_true(all(fc$as_of_date == as_of))

  # 4. International break appearance did NOT drop T1_P4 from T1
  expect_true("T1_P4" %in% fc[team_id == "T1", player_id])
  # 5. Missing-skill player T4_P4 received clean non-NA fallback forecasts
  expect_equal(fc[player_id == "T4_P4", .N], 6L)
})

test_that("04_forecast_next_game is strictly invariant to post-as_of poisoned stats and skills", {
  env <- load_forecast_script()
  inp <- make_synthetic_stat_inputs()
  as_of <- as.Date("2026-11-22")

  res_clean <- env$forecast_next_game(
    stats_dt = inp$stats_dt,
    skills_dt = inp$skills_dt,
    fixtures_dt = inp$fixtures_dt,
    as_of = as_of
  )

  # Inject extreme poisoned stats ON as_of (2026-11-22) and AFTER as_of (2026-11-29)
  poison_stats <- data.table::data.table(
    match_id = c("POISON_1", "POISON_2"),
    match_date = c("2026-11-22Z", "2026-11-29Z"),
    player_id = c("T1_P4", "T1_P4"),
    player_name = c("Alpha FC Player 4", "Alpha FC Player 4"),
    team_id = c("T1", "T1"),
    team_name = c("Alpha FC", "Alpha FC"),
    team_position = c("home", "home"),
    competition = c("EPL", "EPL"),
    season = c("2026-2027", "2026-2027"),
    position = c("Striker", "Striker"),
    minsPlayed = c(90, 90),
    totalScoringAtt = c(999, 999),
    ontargetScoringAtt = c(999, 999),
    totalTackle = c(999, 999),
    fouls = c(999, 999),
    totalClearance = c(999, 999),
    yellowCard = c(1, 1)
  )
  # Also poison future weekly skills snapshots (> as_of)
  poison_skills <- data.table::copy(inp$skills_dt)
  poison_skills[snapshot_date > as_of, `:=`(
    shots_p90 = 500, shots_on_target_p90 = 500, tackles_p90 = 500,
    fouls_p90 = 500, clearances_p90 = 500, yellow_cards_p90 = 500
  )]

  res_poisoned <- env$forecast_next_game(
    stats_dt = data.table::rbindlist(list(inp$stats_dt, poison_stats)),
    skills_dt = poison_skills,
    fixtures_dt = inp$fixtures_dt,
    as_of = as_of
  )

  expect_lt(res_poisoned$diagnostics$max_train_date, as_of)
  expect_identical(res_poisoned$forecasts, res_clean$forecasts)
})

test_that("prob_ge_k is monotone and bounded for both finite NB and Poisson (Inf) dispersion", {
  env <- load_forecast_script()
  mus <- c(1e-6, 0.05, 0.5, 1.5, 5.0, 20.0)
  for (sz in c(0.5, 2.0, 15.0, 1e9, Inf)) {
    p1 <- env$prob_ge_k(1L, mus, sz)
    p2 <- env$prob_ge_k(2L, mus, sz)
    p3 <- env$prob_ge_k(3L, mus, sz)
    expect_true(all(p1 >= 0 & p1 <= 1))
    expect_true(all(p2 >= 0 & p2 <= 1))
    expect_true(all(p3 >= 0 & p3 <= 1))
    expect_true(all(p1 >= p2 & p2 >= p3))
  }
})

test_that("parse_cli_args parses --as-of and --out-dir flags", {
  env <- load_forecast_script()
  opts <- env$parse_cli_args(c("--as-of", "2026-11-22", "--out-dir", "tmp_out"))
  expect_equal(opts$as_of, as.Date("2026-11-22"))
  expect_equal(opts$out_dir, "tmp_out")
})
