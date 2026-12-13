test_that(".assert_career_panna_sign_convention aborts on a missing sign_convention column", {
  cp <- data.frame(player_id = "p1", panna_defense = 0.1)
  expect_error(
    .assert_career_panna_sign_convention(cp, "test caller"),
    "no.*sign_convention.*column"
  )
})

test_that(".assert_career_panna_sign_convention aborts on a mismatched tag", {
  cp <- data.frame(player_id = "p1", panna_defense = 0.1,
                    sign_convention = "defense_negative_good")
  expect_error(
    .assert_career_panna_sign_convention(cp, "test caller"),
    "tagged.*expected"
  )
})

test_that(".assert_career_panna_sign_convention passes on a correctly-tagged file", {
  cp <- data.frame(player_id = "p1", panna_defense = 0.1,
                    sign_convention = CAREER_PANNA_SIGN_CONVENTION)
  expect_true(.assert_career_panna_sign_convention(cp, "test caller"))
})

test_that("decay_prior_by_inactivity leaves active players untouched and decays retired players toward 0", {
  ref <- as.Date("2026-09-01")
  prior <- c(active = 0.12, offseason = 0.12, ret_1y = 0.12, ret_3y = 0.12,
             neg_ret = -0.08, unknown = 0.05)
  last_dates <- c(
    active    = as.Date("2026-08-25"),  # 7d inactive  (< 180d grace)
    offseason = as.Date("2026-03-10"),  # 175d inactive (< 180d grace)
    ret_1y    = as.Date("2025-03-05"),  # 545d = 180 + 365 -> exactly 0.5x
    ret_3y    = as.Date("2023-03-05"),  # 1276d = 180 + 1096 -> ~0.125x
    neg_ret   = as.Date("2025-03-05")   # negative prior also decays toward 0
  )

  dec <- decay_prior_by_inactivity(prior, last_dates, reference_date = ref,
                                   halflife_days = 365, grace_days = 180)
  expect_equal(unname(dec["active"]), 0.12, tolerance = 1e-12)
  expect_equal(unname(dec["offseason"]), 0.12, tolerance = 1e-12)
  expect_equal(unname(dec["ret_1y"]), 0.06, tolerance = 1e-4)
  expect_equal(unname(dec["ret_3y"]), 0.12 * 0.5^((as.numeric(ref - last_dates["ret_3y"]) - 180) / 365),
               tolerance = 1e-8)
  expect_lt(abs(dec["ret_3y"]), abs(dec["ret_1y"]))
  expect_equal(unname(dec["neg_ret"]), -0.04, tolerance = 1e-4)
  # Unmatched player_id is left untouched (factor = 1)
  expect_equal(unname(dec["unknown"]), 0.05, tolerance = 1e-12)
  # Disabling decay via NULL or Inf returns prior unchanged
  expect_identical(decay_prior_by_inactivity(prior, last_dates, ref, halflife_days = NULL), prior)
  expect_identical(decay_prior_by_inactivity(prior, last_dates, ref, halflife_days = Inf), prior)
})

test_that(".compute_player_last_match_date computes exact last dates and respects reference_date cap", {
  sd <- list(
    splints = data.frame(splint_id = c("s1", "s2", "s3"),
                         match_id = c("m1", "m2", "m3"), stringsAsFactors = FALSE),
    players = data.frame(splint_id = c("s1", "s2", "s3"),
                         player_id = c("p_old", "p_cur", "p_cur"), stringsAsFactors = FALSE)
  )
  md <- data.frame(
    match_id = c("m1", "m2", "m3"),
    match_date = as.Date(c("2022-05-01", "2026-08-01", "2027-01-15")),
    stringsAsFactors = FALSE
  )
  sk <- list(offense_spm_ratings = data.frame(
    player_id = c("p_old", "p_fallback"),
    offense_spm = c(0.1, 0.05),
    last_date = as.Date(c("2023-01-01", "2021-06-30")),
    stringsAsFactors = FALSE
  ))

  got <- .compute_player_last_match_date(sd, md, reference_date = as.Date("2026-09-01"),
                                         skill_spm = sk)
  # p_old uses exact splint date (not overridden by fallback)
  expect_equal(unname(got["p_old"]), as.Date("2022-05-01"))
  # p_cur caps at reference_date (ignores future 2027-01-15 match m3)
  expect_equal(unname(got["p_cur"]), as.Date("2026-08-01"))
  # p_fallback absent from splints picks up skill_spm last_date
  expect_equal(unname(got["p_fallback"]), as.Date("2021-06-30"))
})

test_that("fit_career_rapm decays frozen priors for retired players toward 0", {
  # Synthetic two-era league: 22 players in 2021 (retired) and 22 players in
  # 2026 (active), playing 6 matches per era so everyone clears min_minutes.
  # Give one retired player (r1) and one active player (a1) the exact same high
  # prior (+0.20 off, +0.10 def). With prior inactivity decay enabled, r1 must
  # decay cleanly toward 0 while a1 stays strongly positive.
  set.seed(101)
  make_era <- function(prefix, match_ids, dates, season_yr) {
    pids <- paste0(prefix, sprintf("%02d", 1:22))
    splints_l <- list()
    players_l <- list()
    for (k in seq_along(match_ids)) {
      mid <- match_ids[k]
      sid <- paste0(mid, "_1")
      perm <- sample(pids)
      home_p <- perm[1:11]
      away_p <- perm[12:22]
      splints_l[[k]] <- data.frame(
        splint_id = sid, match_id = mid, splint_num = 1L,
        start_minute = 0, end_minute = 90, duration = 90, avg_min = 45,
        npxg_home = 1.2 + stats::rnorm(1, 0, 0.1),
        npxg_away = 1.2 + stats::rnorm(1, 0, 0.1),
        gf_home = 1L, ga_home = 1L, red_home = 0L, red_away = 0L,
        n_players_home = 11L, n_players_away = 11L,
        league = "EPL", season_end_year = season_yr,
        stringsAsFactors = FALSE
      )
      players_l[[k]] <- data.frame(
        splint_id = sid, match_id = mid,
        player_id = c(home_p, away_p),
        player_name = c(home_p, away_p),
        is_home = c(rep(TRUE, 11L), rep(FALSE, 11L)),
        overlap_minutes = 90, share = 1,
        stringsAsFactors = FALSE
      )
    }
    list(splints = do.call(rbind, splints_l),
         players = do.call(rbind, players_l),
         dates = data.frame(match_id = match_ids, match_date = dates,
                            stringsAsFactors = FALSE))
  }

  era_old <- make_era("r", paste0("m_old_", 1:8),
                      seq(as.Date("2021-01-01"), by = "14 days", length.out = 8), 2021L)
  era_new <- make_era("a", paste0("m_new_", 1:8),
                      seq(as.Date("2026-05-01"), by = "14 days", length.out = 8), 2026L)
  sd <- list(splints = rbind(era_old$splints, era_new$splints),
             players = rbind(era_old$players, era_new$players))
  md <- rbind(era_old$dates, era_new$dates)

  all_pids <- c(paste0("r", sprintf("%02d", 1:22)), paste0("a", sprintf("%02d", 1:22)))
  off_p <- stats::setNames(rep(0, length(all_pids)), all_pids)
  def_p <- stats::setNames(rep(0, length(all_pids)), all_pids)
  off_p[c("r01", "a01")] <- 0.20
  def_p[c("r01", "a01")] <- -0.10  # raw scale: negative = good defense

  res_frozen <- fit_career_rapm(
    sd, md, offense_prior = off_p, defense_prior = def_p,
    halflife_days = 365, min_minutes = 200, fixed_lambda = 0.05,
    prior_halflife_days = Inf
  )
  res_decayed <- fit_career_rapm(
    sd, md, offense_prior = off_p, defense_prior = def_p,
    halflife_days = 365, min_minutes = 200, fixed_lambda = 0.05,
    prior_halflife_days = 365, prior_grace_days = 180
  )

  r_f <- res_frozen$ratings
  r_d <- res_decayed$ratings
  # Frozen prior pinned retired r01 near +0.30; decayed prior pulls r01 near 0
  expect_gt(r_f[player_id == "r01", panna], 0.20)
  expect_lt(r_d[player_id == "r01", panna], 0.05)
  # Active a01 is virtually unchanged between frozen and decayed
  expect_equal(r_d[player_id == "a01", panna], r_f[player_id == "a01", panna],
               tolerance = 0.01)
  expect_gt(r_d[player_id == "a01", panna], 0.20)
})

test_that("apply_age_drift adjusts post-32 ratings and leaves <=32 and NA-DOB players untouched", {
  ref <- as.Date("2026-09-01")
  ratings <- data.table::data.table(
    player_id = c("young", "prime32", "vet37", "missing_dob"),
    panna_offense = c(0.15, 0.15, 0.15, 0.15),
    panna_defense = c(0.05, 0.05, 0.05, 0.05),
    panna = c(0.20, 0.20, 0.20, 0.20)
  )
  dob <- data.frame(
    player_id = c("young", "prime32", "vet37", "missing_dob"),
    dob = as.Date(c("2002-01-01", "1994-09-02", "1989-09-01", NA)),
    stringsAsFactors = FALSE
  )

  adj <- apply_age_drift(ratings, dob = dob, reference_date = ref)
  # Under 32, right at <=32, and missing DOB are untouched
  expect_equal(adj[player_id == "young", panna], 0.20, tolerance = 1e-12)
  expect_equal(adj[player_id == "prime32", panna], 0.20, tolerance = 1e-12)
  expect_equal(adj[player_id == "missing_dob", panna], 0.20, tolerance = 1e-12)
  # Age 37 (5 years past 32) receives exact O/D drift and panna == off + def
  expect_equal(adj[player_id == "vet37", panna_offense], 0.15 - 0.00177 * 5, tolerance = 1e-4)
  expect_equal(adj[player_id == "vet37", panna_defense], 0.05 - 0.00070 * 5, tolerance = 1e-4)
  expect_equal(adj[player_id == "vet37", panna],
               adj[player_id == "vet37", panna_offense + panna_defense], tolerance = 1e-12)
})
