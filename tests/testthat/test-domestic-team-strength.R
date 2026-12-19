# Tests for 12d_export_domestic_team_strength.R (panna#193).
#
# Domestic sibling of 12_export_wc2026_blog.R section 5: Tiento for every
# club in the current fixture window (domestic-league AND cup-only), not just
# the WC2026 48. Two things are genuinely new versus the WC exporter and get
# the most coverage here:
#   1. Elo seeding for teams with no tracked history (promoted from a
#      division panna doesn't scrape) -- the measured relegated-cohort rule.
#   2. Classifying every team as domestic-league vs cup-only, pinning a
#      dual-labelled team (domestic + continental cup this season) to its
#      domestic league.
#
# `.mocked_bindings` style: local_no_reload() stubs devtools::load_all()
# before sourcing, same helper test-wc2026-export.R and
# test-match-features-export.R already use (the script's own load_all() call
# would otherwise reload the package namespace mid-suite).

local_no_reload <- function(env = parent.frame()) {
  if (!requireNamespace("devtools", quietly = TRUE)) return(invisible(NULL))
  testthat::local_mocked_bindings(
    load_all = function(...) invisible(NULL), .package = "devtools", .env = env)
}

.dts_script <- function() {
  testthat::test_path("..", "..", "data-raw", "match-predictions-opta",
                      "12d_export_domestic_team_strength.R")
}

# --- Source-only helper: get the pure functions without any I/O fixtures ---
# `env` defaults to the CALLER's frame (the enclosing test_that() block) so
# local_no_reload()'s withr::defer un-mocks devtools::load_all() when that
# frame exits -- same lifetime local_no_reload() gets when test files call it
# directly, per test-wc2026-export.R's own comment on why this matters
# (load_all() reloading the package mid-suite breaks every later test file).
.dts_source_only <- function(env = parent.frame()) {
  script <- .dts_script()
  testthat::skip_if_not(file.exists(script), "12d script not found")
  local_no_reload(env)
  e <- new.env(parent = globalenv())
  assign("DOMESTIC_TEAM_STRENGTH_SOURCE_ONLY", TRUE, envir = e)
  source(script, local = e)
  e
}

# ============================================================
# .classify_team_leagues()
# ============================================================

test_that("dual-labelled team is pinned to its domestic league, not its cup", {
  e <- .dts_source_only()
  fr <- data.table::data.table(
    league  = c("ENG", "ENG", "UCL"),
    season_end_year = c(2027, 2027, 2027),
    home_team = c("TeamA", "TeamB", "TeamA"),
    away_team = c("TeamB", "TeamA", "CupOnlyClub"),
    match_status = "Played"
  )
  out <- e$.classify_team_leagues(fr, domestic_codes = "ENG", cup_codes = "UCL")
  a <- out[team == "TeamA"]
  expect_equal(a$league, "ENG")
  expect_true(a$is_domestic_league)
  cup <- out[team == "CupOnlyClub"]
  expect_equal(cup$league, "UCL")
  expect_false(cup$is_domestic_league)
})

test_that("current season is picked PER LEAGUE, not globally", {
  # ENG's latest season_end_year (2028) is ahead of SCO's (2027) -- SCO's
  # roster must use ITS OWN latest season, not get dragged to 2028 and come
  # back empty.
  e <- .dts_source_only()
  fr <- data.table::data.table(
    league  = c("ENG", "ENG", "SCO"),
    season_end_year = c(2027, 2028, 2027),
    home_team = c("TeamA", "TeamA", "ScoX"),
    away_team = c("TeamB", "TeamB", "ScoY"),
    match_status = "Played"
  )
  out <- e$.classify_team_leagues(fr, domestic_codes = c("ENG", "SCO"), cup_codes = "UCL")
  expect_equal(out[team == "TeamA"]$cur_sey, 2028)
  expect_equal(out[team == "ScoX"]$cur_sey, 2027)
  expect_true(all(c("ScoX", "ScoY") %in% out$team))
})

test_that("a team appearing in NO scope league is simply absent from the output", {
  e <- .dts_source_only()
  fr <- data.table::data.table(
    league  = c("ENG", "WC"),
    season_end_year = c(2027, 2027),
    home_team = c("TeamA", "France"),
    away_team = c("TeamB", "Brazil"),
    match_status = "Played"
  )
  out <- e$.classify_team_leagues(fr, domestic_codes = "ENG", cup_codes = "UCL")
  expect_false(any(c("France", "Brazil") %in% out$team))
})

# ============================================================
# .relegated_cohort()
# ============================================================

test_that("relegated cohort is last season's teams minus this season's", {
  e <- .dts_source_only()
  fr <- data.table::data.table(
    league = "ENG",
    season_end_year = c(2026, 2026, 2026, 2027, 2027),
    home_team = c("TeamA", "TeamB", "OldBad", "TeamA", "TeamB"),
    away_team = c("TeamB", "OldBad", "TeamA", "TeamB", "TeamA"),
    match_status = "Played"
  )
  out <- e$.relegated_cohort(fr, "ENG", cur_sey = 2027)
  expect_setequal(out, "OldBad")
})

test_that("no prior season at all -> empty relegated cohort (not an error)", {
  e <- .dts_source_only()
  fr <- data.table::data.table(
    league = "ENG", season_end_year = 2027,
    home_team = "TeamA", away_team = "TeamB", match_status = "Played"
  )
  out <- e$.relegated_cohort(fr, "ENG", cur_sey = 2027)
  expect_equal(out, character(0))
})

# ============================================================
# .seed_missing_elo() -- the measured rule
# ============================================================

test_that("a promoted team is seeded at the relegated cohort's mean final Elo", {
  e <- .dts_source_only()
  fr <- data.table::data.table(
    league = c("ENG", "ENG", "ENG"),
    season_end_year = c(2026, 2026, 2027),
    home_team = c("TeamA", "OldBad", "TeamA"),
    away_team = c("OldBad", "TeamA", "TeamB"),
    match_status = "Played"
  )
  team_league <- data.table::data.table(
    team = c("TeamA", "OldBad", "NewClub"),
    league = "ENG", is_domestic_league = TRUE, cur_sey = 2027
  )
  final_elos <- c(TeamA = 1550, OldBad = 1420)  # NewClub absent -- no history
  out <- e$.seed_missing_elo(final_elos, team_league, fr)

  nc <- out[team == "NewClub"]
  expect_true(nc$elo_seeded)
  expect_equal(nc$seed_method, "relegated_cohort")
  expect_equal(nc$seed_n, 1L)
  expect_equal(nc$elo, 1420)  # mean of a single-team cohort is that team's own Elo

  earned <- out[team == "TeamA"]
  expect_false(earned$elo_seeded)
  expect_equal(earned$seed_method, "earned")
  expect_equal(earned$elo, 1550)
})

test_that("mean of a MULTI-team relegated cohort, not just the first", {
  e <- .dts_source_only()
  team_league <- data.table::data.table(
    team = "NewClub", league = "ENG", is_domestic_league = TRUE, cur_sey = 2027
  )
  fr <- data.table::data.table(
    league = "ENG", season_end_year = 2026,
    home_team = c("Bad1", "Bad2"), away_team = c("Bad2", "Bad1"),
    match_status = "Played"
  )
  final_elos <- c(Bad1 = 1400, Bad2 = 1500)
  out <- e$.seed_missing_elo(final_elos, team_league, fr)
  expect_equal(out$elo, 1450)  # mean(1400, 1500)
  expect_equal(out$seed_n, 2L)
})

test_that("no identifiable relegated cohort falls back to the league mean, and says so", {
  e <- .dts_source_only()
  # No prior ENG season at all in fr -- .relegated_cohort() returns empty.
  fr <- data.table::data.table(
    league = "ENG", season_end_year = 2027,
    home_team = "PeerA", away_team = "PeerB", match_status = "Played"
  )
  team_league <- data.table::data.table(
    team = c("PeerA", "PeerB", "NewClub"),
    league = "ENG", is_domestic_league = TRUE, cur_sey = 2027
  )
  final_elos <- c(PeerA = 1600, PeerB = 1400)  # NewClub absent
  expect_message(
    out <- e$.seed_missing_elo(final_elos, team_league, fr),
    "no identifiable relegated cohort"
  )
  nc <- out[team == "NewClub"]
  expect_equal(nc$seed_method, "league_mean_fallback")
  expect_equal(nc$elo, 1500)  # mean(1600, 1400)
})

test_that("a cup-only team with no history falls back to the cup's peer mean (no relegation concept)", {
  e <- .dts_source_only()
  team_league <- data.table::data.table(
    team = c("CupPeer", "CupNewbie"),
    league = "UCL", is_domestic_league = FALSE, cur_sey = 2027
  )
  fr <- data.table::data.table(
    league = "UCL", season_end_year = 2027,
    home_team = "CupPeer", away_team = "SomeoneElse", match_status = "Played"
  )
  final_elos <- c(CupPeer = 1650)  # CupNewbie absent
  out <- e$.seed_missing_elo(final_elos, team_league, fr)
  newbie <- out[team == "CupNewbie"]
  expect_true(newbie$elo_seeded)
  expect_equal(newbie$seed_method, "league_mean_fallback_cup")
  expect_equal(newbie$elo, 1650)
})

test_that("no cohort AND no peers leaves Elo NA with a loud warning (never silently 1500)", {
  e <- .dts_source_only()
  team_league <- data.table::data.table(
    team = "Lonely", league = "ZZZ", is_domestic_league = TRUE, cur_sey = 2027
  )
  fr <- data.table::data.table(
    league = character(0), season_end_year = numeric(0),
    home_team = character(0), away_team = character(0), match_status = character(0)
  )
  final_elos <- c(SomeoneUnrelated = 1500)
  expect_message(
    out <- e$.seed_missing_elo(final_elos, team_league, fr),
    "no relegated cohort AND no league-mean peers"
  )
  expect_true(is.na(out$elo))
  expect_true(out$elo_seeded)
  # Never falls back to the bare ELO_INITIAL default -- confirms it stayed NA,
  # not silently 1500.
  expect_false(isTRUE(out$elo == 1500))
})

# ============================================================
# .compute_tiento() -- global z-score pool
# ============================================================

test_that("tiento is a weighted sum of GLOBAL z-scores, and ranks correctly", {
  e <- .dts_source_only()
  dt <- data.table::data.table(
    team = c("Strong", "Mid", "Weak"),
    panna = c(2, 0, -2), epr = c(1, 0, -1), elo = c(1600, 1500, 1400), psr = c(0.5, 0, -0.5)
  )
  out <- e$.compute_tiento(dt, weights = c(panna = 0.4, epr = 0.2, elo = 0.3, psr = 0.1))
  # Strong is above the pool mean on every metric -> highest tiento, rank 1.
  expect_equal(out[team == "Strong"]$rank_tiento, 1L)
  expect_equal(out[team == "Weak"]$rank_tiento, 3L)
  expect_true(out[team == "Strong"]$tiento > out[team == "Mid"]$tiento)
  expect_true(out[team == "Mid"]$tiento > out[team == "Weak"]$tiento)
  # Mid sits exactly at the pool mean on every metric -> z=0 on all four -> tiento 0.
  expect_equal(out[team == "Mid"]$tiento, 0)
})

test_that("a constant column contributes zero (no NaN from sd=0), not an error", {
  e <- .dts_source_only()
  dt <- data.table::data.table(
    team = c("A", "B"), panna = c(1, 1), epr = c(1, -1), elo = c(1500, 1500), psr = c(0, 0)
  )
  out <- e$.compute_tiento(dt, weights = c(panna = 0.4, epr = 0.2, elo = 0.3, psr = 0.1))
  expect_false(anyNA(out$tiento))
})

test_that("default Tiento weights use 0.15 Panna / 0.35 Elo / 0.25 PSR / 0.25 SPMR with clean fallback", {
  e <- .dts_source_only()
  expect_equal(e$TIENTO_WEIGHTS, c(panna = 0.15, elo = 0.35, psr = 0.25, spmr = 0.25))
  expect_equal(e$TIENTO_WEIGHTS_FALLBACK, c(panna = 0.25, elo = 0.40, psr = 0.35))
  dt_with <- data.table::data.table(
    team = c("A", "B", "C"),
    panna = c(2, 0, -2), elo = c(1600, 1500, 1400),
    psr = c(1, 0, -1), spmr = c(1.5, 0, -1.5)
  )
  out_with <- e$.compute_tiento(dt_with)
  expect_equal(out_with[team == "A", rank_tiento], 1L)
  expect_equal(out_with[team == "B", tiento], 0, tolerance = 1e-12)
  # Fallback when spmr column is absent
  dt_no <- dt_with[, .(team, panna, elo, psr)]
  out_no <- e$.compute_tiento(dt_no)
  out_exp <- e$.compute_tiento(dt_no, weights = c(panna = 0.25, elo = 0.40, psr = 0.35))
  expect_equal(out_no$tiento, out_exp$tiento, tolerance = 1e-12)
})

# ============================================================
# .validate_domestic_strength() -- mutation-tested guards
# ============================================================

.dts_good_strength <- function() {
  data.table::data.table(
    team = c("A", "B", "C"),
    league = c("ENG", "ENG", "UCL"),
    panna = c(1, 0.5, -0.5), epr = c(1, 0.5, -0.5), psr = c(1, 0.5, -0.5),
    elo = c(1600, 1500, 1400),
    tiento = c(2, 0, -2),
    squad_n = c(20L, 18L, 22L)
  )
}

test_that("guard: every team must have a league", {
  e <- .dts_source_only()
  good <- .dts_good_strength()
  expect_no_error(suppressMessages(e$.validate_domestic_strength(good, min_squad_n = 5L)))

  bad <- data.table::copy(good)
  bad$league[2] <- NA_character_
  expect_error(e$.validate_domestic_strength(bad, min_squad_n = 5L), "no league")

  # Revert: passes again.
  expect_no_error(suppressMessages(e$.validate_domestic_strength(good, min_squad_n = 5L)))
})

test_that("guard: every team must have non-NA tiento", {
  e <- .dts_source_only()
  good <- .dts_good_strength()
  expect_no_error(suppressMessages(e$.validate_domestic_strength(good, min_squad_n = 5L)))

  bad <- data.table::copy(good)
  bad$tiento[1] <- NA_real_
  expect_error(e$.validate_domestic_strength(bad, min_squad_n = 5L), "NA tiento")

  expect_no_error(suppressMessages(e$.validate_domestic_strength(good, min_squad_n = 5L)))
})

test_that("guard: elo must be non-NA (post-seeding) for every team", {
  e <- .dts_source_only()
  good <- .dts_good_strength()
  expect_no_error(suppressMessages(e$.validate_domestic_strength(good, min_squad_n = 5L)))

  bad <- data.table::copy(good)
  bad$elo[3] <- NA_real_
  expect_error(e$.validate_domestic_strength(bad, min_squad_n = 5L), "elo missing")

  expect_no_error(suppressMessages(e$.validate_domestic_strength(good, min_squad_n = 5L)))
})

test_that("guard: a 2-player squad is a broken join, not a small squad", {
  e <- .dts_source_only()
  good <- .dts_good_strength()
  expect_no_error(suppressMessages(e$.validate_domestic_strength(good, min_squad_n = 5L)))

  bad <- data.table::copy(good)
  bad$squad_n[1] <- 2L
  expect_error(e$.validate_domestic_strength(bad, min_squad_n = 5L), "found no lineups for them")

  expect_no_error(suppressMessages(e$.validate_domestic_strength(good, min_squad_n = 5L)))
})

test_that("guard: panna/epr/psr zero (or all-NA) for >=50% of teams refuses to publish", {
  e <- .dts_source_only()
  good <- .dts_good_strength()
  expect_no_error(suppressMessages(e$.validate_domestic_strength(good, min_squad_n = 5L)))

  bad <- data.table::copy(good)
  bad$panna <- c(0, 0, -0.5)  # 2/3 zero
  expect_error(e$.validate_domestic_strength(bad, min_squad_n = 5L), "rating-join failure")

  # And the ALL-NA variant (a metric nobody joined at all) must not crash on
  # NaN from an empty na.rm mean -- it must still refuse, not error out with
  # "missing value where TRUE/FALSE needed" or silently pass.
  bad_na <- data.table::copy(good)
  bad_na$epr <- NA_real_
  expect_error(e$.validate_domestic_strength(bad_na, min_squad_n = 5L), "rating-join failure")

  expect_no_error(suppressMessages(e$.validate_domestic_strength(good, min_squad_n = 5L)))
})

# ============================================================
# End-to-end: source() the whole script against a small real fixture set
# ============================================================

.dts_full_fixture <- function(cache_dir, opta_dir, skills_dir) {
  dir.create(opta_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(skills_dir, recursive = TRUE, showWarnings = FALSE)

  # --- fixture_results: ENG (2 seasons, 1 relegation), SCO (1 season, no
  # prior season at all), UCL (cup-only + one dual-labelled team: TeamA) ---
  mk <- function(id, date, league, season, sey, home, away, hg, ag, status = "Played") {
    data.frame(match_id = id, match_date = as.character(date), match_status = status,
              league = league, season = season, season_end_year = sey,
              home_team = home, away_team = away,
              home_team_id = paste0("id_", home), away_team_id = paste0("id_", away),
              home_goals = hg, away_goals = ag, home_xg = NA_real_, away_xg = NA_real_,
              result = if (is.na(hg)) NA_character_ else if (hg > ag) "H" else if (hg == ag) "D" else "A",
              is_neutral_venue = 0L, stringsAsFactors = FALSE)
  }
  fr <- rbind(
    # ENG season 2025-2026 (sey=2026): TeamA/TeamB/TeamC/OldBad all played.
    mk("m1", "2025-09-01", "ENG", "2025-2026", 2026, "TeamA", "TeamB", 2, 1),
    mk("m2", "2025-09-08", "ENG", "2025-2026", 2026, "TeamB", "OldBad", 0, 2),
    mk("m3", "2025-09-15", "ENG", "2025-2026", 2026, "OldBad", "TeamC", 1, 1),
    mk("m4", "2025-09-22", "ENG", "2025-2026", 2026, "TeamC", "TeamA", 0, 3),
    # ENG season 2026-2027 (sey=2027): OldBad absent (relegated), NewClub
    # present only via an upcoming fixture (zero played history anywhere).
    mk("m6", "2026-08-20", "ENG", "2026-2027", 2027, "TeamA", "TeamB", 1, 1),
    mk("m7", "2026-08-27", "ENG", "2026-2027", 2027, "TeamB", "TeamC", 2, 0),
    mk("m8", "2026-09-03", "ENG", "2026-2027", 2027, "TeamC", "TeamA", 1, 2),
    mk("m5", "2026-10-05", "ENG", "2026-2027", 2027, "NewClub", "TeamA", NA, NA, status = "Fixture"),
    # SCO: only ONE tracked season -- no prior season exists at all, so
    # ScoTeamZ (promoted, zero history) must hit the league-mean fallback.
    mk("m12", "2026-08-10", "SCO", "2026-2027", 2027, "ScoTeamX", "ScoTeamY", 1, 0),
    mk("m13", "2026-08-24", "SCO", "2026-2027", 2027, "ScoTeamZ", "ScoTeamX", NA, NA, status = "Fixture"),
    # UCL: TeamA is dual-labelled (also ENG) -- must pin to ENG. CupOnlyClub2
    # has real UCL history (earned Elo); CupOnlyClub is cup-only with zero
    # history (must hit the cup's league-mean fallback, i.e. CupOnlyClub2).
    mk("m9", "2026-09-10", "UCL", "2026-2027", 2027, "TeamA", "CupOnlyClub2", 2, 0),
    mk("m11", "2026-10-01", "UCL", "2026-2027", 2027, "CupOnlyClub", "CupOnlyClub2", NA, NA, status = "Fixture")
  )
  saveRDS(fr, file.path(cache_dir, "01_fixture_results.rds"))

  # --- opta_lineups.parquet: 4 players per team, one match each ---
  teams <- c("TeamA", "TeamB", "TeamC", "NewClub", "ScoTeamX", "ScoTeamY",
            "ScoTeamZ", "CupOnlyClub", "CupOnlyClub2")
  lu_rows <- list()
  pid <- 1L
  for (tm in teams) {
    for (j in 1:4) {
      lu_rows[[length(lu_rows) + 1L]] <- data.frame(
        team_id = paste0("id_", tm), team_name = tm,
        match_id = paste0("lu_", tm), match_date = "2026-09-01T00:00:00Z",
        player_id = sprintf("p%03d", pid), player_name = sprintf("Player %d", pid),
        position = c("Goalkeeper", "Centre Back", "Central Midfielder", "Striker")[j],
        is_starter = TRUE, minutes_played = 90L, competition = "Domestic",
        stringsAsFactors = FALSE)
      pid <- pid + 1L
    }
  }
  lu <- do.call(rbind, lu_rows)
  arrow::write_parquet(lu, file.path(opta_dir, "opta_lineups.parquet"))

  # --- career_panna.parquet / opta_epr_weekly.parquet / seasonal PSR: every
  # player gets a distinct, nonzero rating so no zero-tripwire guard fires. ---
  player_ids <- unique(lu$player_id)
  n <- length(player_ids)
  cp <- data.frame(player_id = player_ids,
                   panna = seq(0.1, by = 0.05, length.out = n),
                   panna_offense = seq(0.2, by = 0.05, length.out = n),
                   panna_defense = seq(-0.1, by = -0.02, length.out = n),
                   total_minutes = 900,
                   sign_convention = CAREER_PANNA_SIGN_CONVENTION,
                   stringsAsFactors = FALSE)
  arrow::write_parquet(cp, file.path(opta_dir, "career_panna.parquet"))

  epr <- data.frame(player_id = player_ids, snapshot_date = "2026-09-15",
                    epr = seq(0.05, by = 0.02, length.out = n), stringsAsFactors = FALSE)
  arrow::write_parquet(epr, file.path(opta_dir, "opta_epr_weekly.parquet"))

  seasonal_psr <- data.frame(player_id = player_ids, season_end_year = 2027,
                             psr = seq(0.15, by = 0.03, length.out = n), stringsAsFactors = FALSE)
  saveRDS(list(seasonal_psr = seasonal_psr), file.path(skills_dir, "06_seasonal_ratings.rds"))

  invisible(NULL)
}

.run_12d <- function(cache_dir, opta_dir, skills_dir, publish = TRUE) {
  script <- .dts_script()
  testthat::skip_if_not(file.exists(script), "12d script not found")
  if (publish) {
    assign("publish_files",
          list(predictions_latest = character(0), blog_latest = character(0)),
          envir = globalenv())
  } else if (exists("publish_files", envir = globalenv())) {
    rm("publish_files", envir = globalenv())
  }
  old_opta_dir <- tryCatch(opta_data_dir(), error = function(e) NULL)
  opta_data_dir(opta_dir)
  on.exit({
    if (!is.null(old_opta_dir)) opta_data_dir(old_opta_dir)
  }, add = TRUE)

  # Same "runner inside a closure reaching globalenv" trick 04b's test uses --
  # required for the script's `publish_files$... <<-` to find the accumulator.
  runner <- function() source(script, local = TRUE)
  environment(runner) <- list2env(
    list(cache_dir = cache_dir, script = script,
        domestic_codes = c("ENG", "SCO"), cup_codes = "UCL",
        as_of_domestic = as.Date("2026-10-15"),
        MIN_PLAUSIBLE_SQUAD_N = 3L,
        # no real step-01 build for the panna#280 extra leagues in a fixture test
        elo_extra_leagues = character(0), elo_anchor_leagues = character(0),
        skills_cache_dir = skills_dir,
        opta_cache_dir = file.path(skills_dir, "..", "cache-opta")),
    parent = globalenv())
  runner()
  invisible(NULL)
}

test_that("12d exports Tiento for every team, seeds Elo correctly, and pins dual labels", {
  skip_if_not_installed("arrow")
  local_no_reload()
  cache_dir <- withr::local_tempdir()
  opta_dir <- withr::local_tempdir()
  skills_dir <- withr::local_tempdir()
  .dts_full_fixture(cache_dir, opta_dir, skills_dir)
  on.exit(suppressWarnings(rm("publish_files", envir = globalenv())), add = TRUE)

  .run_12d(cache_dir, opta_dir, skills_dir)

  out <- arrow::read_parquet(file.path(cache_dir, "team_strength.parquet"))
  expect_equal(nrow(out), 9L)
  expect_setequal(out$team, c("TeamA", "TeamB", "TeamC", "NewClub",
                              "ScoTeamX", "ScoTeamY", "ScoTeamZ",
                              "CupOnlyClub", "CupOnlyClub2"))

  # Dual-labelled team pinned to its domestic league.
  a <- out[out$team == "TeamA", ]
  expect_equal(a$league, "ENG")
  expect_true(a$is_domestic_league)

  # Cup-only team correctly flagged.
  cup <- out[out$team == "CupOnlyClub2", ]
  expect_equal(cup$league, "UCL")
  expect_false(cup$is_domestic_league)

  # Elo seeding fired for exactly the three teams with no tracked history.
  seeded <- out[out$elo_seeded, ]
  expect_setequal(seeded$team, c("NewClub", "ScoTeamZ", "CupOnlyClub"))
  expect_equal(seeded$seed_method[seeded$team == "NewClub"], "relegated_cohort")
  expect_equal(seeded$seed_method[seeded$team == "ScoTeamZ"], "league_mean_fallback")
  expect_equal(seeded$seed_method[seeded$team == "CupOnlyClub"], "league_mean_fallback_cup")
  # Every non-seeded team is "earned".
  expect_true(all(out$seed_method[!out$elo_seeded] == "earned"))

  # No NA anywhere in the columns a publish depends on.
  expect_false(anyNA(out$elo))
  expect_false(anyNA(out$tiento))
  expect_false(anyNA(out$league))

  # Squad size sane (4 players each in the fixture).
  expect_true(all(out$squad_n == 4L))

  # build_id stamped identically across the one file this step writes.
  expect_true(all(nzchar(out$build_id)))
})

test_that("12d registers the parquet + CSV for blog-latest publish, only at the very end", {
  skip_if_not_installed("arrow")
  local_no_reload()
  cache_dir <- withr::local_tempdir()
  opta_dir <- withr::local_tempdir()
  skills_dir <- withr::local_tempdir()
  .dts_full_fixture(cache_dir, opta_dir, skills_dir)
  on.exit(suppressWarnings(rm("publish_files", envir = globalenv())), add = TRUE)

  .run_12d(cache_dir, opta_dir, skills_dir)
  pf <- get("publish_files", envir = globalenv())
  expect_length(pf$blog_latest, 2L)
  expect_true(any(grepl("team_strength[.]parquet$", pf$blog_latest)))
  expect_true(any(grepl("team_strength[.]csv$", pf$blog_latest)))
  # It is blog data, not a predictions-pipeline diagnostic.
  expect_length(pf$predictions_latest, 0L)
})

test_that("12d aborts rather than shipping a team with an impossible squad (integration-level guard)", {
  skip_if_not_installed("arrow")
  local_no_reload()
  cache_dir <- withr::local_tempdir()
  opta_dir <- withr::local_tempdir()
  skills_dir <- withr::local_tempdir()
  .dts_full_fixture(cache_dir, opta_dir, skills_dir)
  on.exit(suppressWarnings(rm("publish_files", envir = globalenv())), add = TRUE)

  # Break the join for one team: drop its lineup rows entirely (opta_lineups
  # drift / team_name mismatch), same failure shape the guard exists to catch.
  lu <- arrow::read_parquet(file.path(opta_dir, "opta_lineups.parquet"), mmap = FALSE)
  lu <- lu[lu$team_name != "TeamB", ]
  arrow::write_parquet(lu, file.path(opta_dir, "opta_lineups.parquet"))

  expect_error(.run_12d(cache_dir, opta_dir, skills_dir, publish = FALSE),
              "found no lineups for them")
})


# --- Elo-constant drift guard -----------------------------------------------
# 12d re-derives final_elos by duplicating 03_team_rolling_features.R's
# compute_match_elos() call, because step 3 keeps only the per-match features it
# derives and never persists the team-state vector a relegated cohort needs.
#
# That duplication is unavoidable today, but "MUST be kept in sync by hand" is
# exactly the instruction that does not get followed -- this repo has already
# been bitten by a vendored file drifting, a header comment claiming coverage it
# no longer had, and a `keep` vector nothing read. If step 3's constants are
# retuned and 12d's literals are not, domestic Tiento silently uses a DIFFERENT
# Elo from the one the predictions use, and nothing fails.
#
# So assert it instead of asking for it.

test_that("12d's Elo literals still match 03_team_rolling_features.R", {
  step3 <- testthat::test_path("..", "..", "data-raw", "match-predictions-opta",
                               "03_team_rolling_features.R")
  step12d <- testthat::test_path("..", "..", "data-raw", "match-predictions-opta",
                                 "12d_export_domestic_team_strength.R")
  skip_if_not(file.exists(step3) && file.exists(step12d), "pipeline scripts not present")

  # regmatches rather than a sub() backreference: this file is written through
  # shells that mangle backslash escapes, and a broken backreference silently
  # returns a control character that compares unequal to everything -- which
  # would make this guard fail for the wrong reason.
  grab <- function(path, pattern) {
    ln <- grep(pattern, readLines(path, warn = FALSE), value = TRUE)
    if (!length(ln)) return(NA_character_)
    m <- regmatches(ln[1], regexpr("[0-9]+", ln[1]))
    if (!length(m)) NA_character_ else m
  }

  expect_identical(grab(step3, "^ELO_K[[:space:]]*<-"),        "20")
  expect_identical(grab(step3, "^ELO_HOME_ADV[[:space:]]*<-"), "88")
  expect_identical(grab(step3, "^ELO_INITIAL[[:space:]]*<-"),  "1500")

  src <- readLines(step12d, warn = FALSE)
  call_line <- grep("k = .*home_advantage = .*initial_elo = ", src, value = TRUE)
  expect_length(call_line, 1L)
  # If this fails, step 3 was retuned and 12d was not. Update 12d's literals to
  # match -- do NOT relax this test. A mismatch means domestic Tiento is built
  # from a different Elo than the predictions use.
  expect_match(call_line, "k = 20", fixed = TRUE)
  expect_match(call_line, "home_advantage = 88", fixed = TRUE)
  expect_match(call_line, "initial_elo = 1500", fixed = TRUE)

  # use_venue_factor too: it has already been flipped once (FALSE -> TRUE), so
  # it is demonstrably a thing that changes. Both sites hardcode TRUE today.
  # Match the ARGUMENT, not any mention -- step 3 also names it in a comment
  # recording the FALSE -> TRUE change, which is itself the evidence that this
  # value moves.
  arg_of <- function(lines) {
    hit <- grep("^[[:space:]]*use_venue_factor[[:space:]]*=", lines, value = TRUE)
    if (!length(hit)) return(NA_character_)
    trimws(sub(".*=", "", hit[1]))
  }
  expect_identical(arg_of(readLines(step3, warn = FALSE)), arg_of(src))
})

test_that("12d asks build_team_expected_minutes for the same window the WC path does", {
  # The WC squads are built with lookback_days = 1095L; the library default is
  # 730L. Taking the default here would make a domestic Tiento mean something
  # different from a WC Tiento while the header claimed they matched -- which
  # is what review found on the first version.
  sq <- testthat::test_path("..", "..", "data-raw", "match-predictions-opta",
                            "announced_squads.R")
  step12d <- testthat::test_path("..", "..", "data-raw", "match-predictions-opta",
                                 "12d_export_domestic_team_strength.R")
  skip_if_not(file.exists(sq) && file.exists(step12d), "pipeline scripts not present")
  wc_windows <- unique(trimws(grep("lookback_days", readLines(sq, warn = FALSE), value = TRUE)))
  expect_true(all(grepl("1095", wc_windows)))
  expect_true(any(grepl("lookback_days = 1095L",
                        readLines(step12d, warn = FALSE), fixed = TRUE)))
})


# ---------------------------------------------------------------------------
# Regression tests for the 2026-08-23 team_name-join bug (found on the first
# live run of 12d). Opta reuses club names across competitions and countries,
# so a name-keyed squad join is wrong in BOTH directions at once:
#   too much -- "Liverpool" matched Liverpool FC + Liverpool FC Women (WSL) +
#     Liverpool FC Montevideo, giving a 168-player squad against a real 69,
#     about a quarter of it the women's team. Arsenal and Everton the same.
#   too little -- fixtures spell clubs "Le Mans FC" / "SV 07 Elversberg" where
#     opta_lineups says "Le Mans" / "Elversberg", so those squads came back
#     EMPTY and the min-squad guard blocked the publish.
# Both are fixed by keying the join on team_id. The min-squad guard only ever
# caught the second kind; the first inflates squad_n and looks healthier than
# a correct squad, which is why it needs a test rather than a threshold.
# ---------------------------------------------------------------------------

test_that("a second club sharing a team NAME does not merge into the squad", {
  skip_if_not_installed("arrow")
  local_no_reload()
  cache_dir <- withr::local_tempdir()
  opta_dir <- withr::local_tempdir()
  skills_dir <- withr::local_tempdir()
  .dts_full_fixture(cache_dir, opta_dir, skills_dir)
  on.exit(suppressWarnings(rm("publish_files", envir = globalenv())), add = TRUE)

  lu_path <- file.path(opta_dir, "opta_lineups.parquet")
  lu <- as.data.frame(arrow::read_parquet(lu_path, mmap = FALSE))
  # The "TeamA Women" case: same team_name, different club, different id.
  intruder <- lu[lu$team_id == "id_TeamA", ]
  intruder$team_id    <- "id_TeamA_WOMEN"
  intruder$match_id   <- paste0(intruder$match_id, "_w")
  intruder$player_id  <- paste0(intruder$player_id, "_w")
  arrow::write_parquet(rbind(lu, intruder), lu_path)

  .run_12d(cache_dir, opta_dir, skills_dir)
  out <- as.data.frame(arrow::read_parquet(file.path(cache_dir, "team_strength.parquet"),
                                           mmap = FALSE))
  # 4, not 8: the intruder's players must not be in TeamA's squad.
  expect_identical(out$squad_n[out$team == "TeamA"], 4L)
})

test_that("a club spelled differently in lineups than in fixtures still resolves", {
  skip_if_not_installed("arrow")
  local_no_reload()
  cache_dir <- withr::local_tempdir()
  opta_dir <- withr::local_tempdir()
  skills_dir <- withr::local_tempdir()
  .dts_full_fixture(cache_dir, opta_dir, skills_dir)
  on.exit(suppressWarnings(rm("publish_files", envir = globalenv())), add = TRUE)

  lu_path <- file.path(opta_dir, "opta_lineups.parquet")
  lu <- as.data.frame(arrow::read_parquet(lu_path, mmap = FALSE))
  # Fixtures call it "TeamC"; lineups call it "TeamC FC" -- the Le Mans shape.
  lu$team_name[lu$team_id == "id_TeamC"] <- "TeamC FC"
  arrow::write_parquet(lu, lu_path)

  .run_12d(cache_dir, opta_dir, skills_dir)
  out <- as.data.frame(arrow::read_parquet(file.path(cache_dir, "team_strength.parquet"),
                                           mmap = FALSE))
  # Full squad despite the spelling difference; pre-fix this was 0 and the
  # min-squad guard aborted the whole step.
  expect_identical(out$squad_n[out$team == "TeamC"], 4L)
})

test_that("the name-fallback path refuses to merge two clubs into one squad", {
  # The one route by which a merge can still happen: a team whose fixture rows
  # carry no team_id falls back to the name join. That path must abort, not
  # publish a merged squad.
  skip_if_not_installed("arrow")
  local_no_reload()
  cache_dir <- withr::local_tempdir()
  opta_dir <- withr::local_tempdir()
  skills_dir <- withr::local_tempdir()
  .dts_full_fixture(cache_dir, opta_dir, skills_dir)
  on.exit(suppressWarnings(rm("publish_files", envir = globalenv())), add = TRUE)

  fr <- readRDS(file.path(cache_dir, "01_fixture_results.rds"))
  fr$home_team_id[fr$home_team == "TeamA"] <- NA_character_
  fr$away_team_id[fr$away_team == "TeamA"] <- NA_character_
  saveRDS(fr, file.path(cache_dir, "01_fixture_results.rds"))

  lu_path <- file.path(opta_dir, "opta_lineups.parquet")
  lu <- as.data.frame(arrow::read_parquet(lu_path, mmap = FALSE))
  intruder <- lu[lu$team_id == "id_TeamA", ]
  intruder$team_id   <- "id_TeamA_WOMEN"
  intruder$match_id  <- paste0(intruder$match_id, "_w")
  intruder$player_id <- paste0(intruder$player_id, "_w")
  arrow::write_parquet(rbind(lu, intruder), lu_path)

  expect_error(.run_12d(cache_dir, opta_dir, skills_dir),
               "distinct clubs sharing a name")
})


test_that("an unresolved (present-but-unmatched) team_id does not fall back to a name match against a same-named club", {
  # Code-review finding on the team_id fix: a team_id that EXISTS on the
  # fixture side but is absent from opta_lineups.parquet (e.g. this club's
  # matches haven't been scraped yet -- 01_fixture_results.R's own "silent
  # split-identity risk") must NOT fall back to a plain team_name join. If it
  # did, and another real club shares the name, the wrong club's players
  # would be silently priced in -- and the >1-team_id structural guard cannot
  # catch it, because only ONE id is present in that slice. The safe behavior
  # is to treat it as squad_n = 0 and let the min-squad guard abort.
  skip_if_not_installed("arrow")
  local_no_reload()
  cache_dir <- withr::local_tempdir()
  opta_dir <- withr::local_tempdir()
  skills_dir <- withr::local_tempdir()
  .dts_full_fixture(cache_dir, opta_dir, skills_dir)
  on.exit(suppressWarnings(rm("publish_files", envir = globalenv())), add = TRUE)

  # Give TeamB a fixture-side id that opta_lineups has never heard of.
  fr <- readRDS(file.path(cache_dir, "01_fixture_results.rds"))
  fr$home_team_id[fr$home_team == "TeamB"] <- "id_TeamB_NOT_IN_LINEUPS"
  fr$away_team_id[fr$away_team == "TeamB"] <- "id_TeamB_NOT_IN_LINEUPS"
  saveRDS(fr, file.path(cache_dir, "01_fixture_results.rds"))

  # A DIFFERENT real club that happens to share TeamB's name -- the trap a
  # name-join fallback would fall into.
  lu_path <- file.path(opta_dir, "opta_lineups.parquet")
  lu <- as.data.frame(arrow::read_parquet(lu_path, mmap = FALSE))
  intruder <- lu[lu$team_id == "id_TeamC", ]
  intruder$team_id    <- "id_TeamB_IMPOSTOR"
  intruder$team_name  <- "TeamB"
  intruder$match_id   <- paste0(intruder$match_id, "_impostor")
  intruder$player_id  <- paste0(intruder$player_id, "_impostor")
  arrow::write_parquet(rbind(lu, intruder), lu_path)

  # squad_n < MIN_PLAUSIBLE_SQUAD_N (3L in this harness) must abort, NOT
  # silently publish the impostor's 4-player squad under TeamB.
  expect_error(.run_12d(cache_dir, opta_dir, skills_dir), "found no lineups for them")
})

test_that("two DIFFERENT clubs sharing a name both survive classification (panna#206)", {
  # .pick_one() used to collapse by team NAME, so of two real clubs sharing a
  # name one was kept and the other silently VANISHED from the export -- not a
  # blended rating like #204/#207, a missing club. Arsenal FC (ENG) and Arsenal
  # de Sarandi (ARG) are the real pair this models.
  e <- .dts_source_only()
  fr <- data.table::data.table(
    league  = c("ENG", "ENG", "ARG", "ARG"),
    season_end_year = 2027,
    home_team = c("Arsenal", "TeamB", "Arsenal", "TeamC"),
    away_team = c("TeamB", "Arsenal", "TeamC", "Arsenal"),
    home_team_id = c("ars_eng", "b_id", "ars_arg", "c_id"),
    away_team_id = c("b_id", "ars_eng", "c_id", "ars_arg"),
    match_status = "Played"
  )
  out <- e$.classify_team_leagues(fr, domestic_codes = c("ENG", "ARG"),
                                  cup_codes = "UCL")
  ars <- out[team == "Arsenal"]
  expect_equal(nrow(ars), 2L)
  expect_setequal(ars$team_id, c("ars_eng", "ars_arg"))
  expect_setequal(ars$league, c("ENG", "ARG"))
})

test_that("a cup-only club is not dropped by a same-named domestic club (panna#206)", {
  # The mirror half of the same bug: cup_only excluded on NAME, so a cup club
  # whose name matched a DIFFERENT domestic club disappeared from the cup pool.
  e <- .dts_source_only()
  fr <- data.table::data.table(
    league  = c("ENG", "ENG", "UCL", "UCL"),
    season_end_year = 2027,
    home_team = c("Arsenal", "TeamB", "Arsenal", "CupClub"),
    away_team = c("TeamB", "Arsenal", "CupClub", "Arsenal"),
    home_team_id = c("ars_eng", "b_id", "ars_arg", "cup_id"),
    away_team_id = c("b_id", "ars_eng", "cup_id", "ars_arg"),
    match_status = "Played"
  )
  out <- e$.classify_team_leagues(fr, domestic_codes = "ENG", cup_codes = "UCL")
  ars <- out[team == "Arsenal"]
  expect_equal(nrow(ars), 2L)
  expect_true(ars[team_id == "ars_eng"]$is_domestic_league)
  expect_false(ars[team_id == "ars_arg"]$is_domestic_league)
})

# ============================================================
# .anchor_league_elo() (panna#280)
# ============================================================

.anchor_fixture <- function() {
  # Five fit leagues on an exact line elo = 1500 + 400 * panna, two clubs each
  # (+-50 around the league level), plus league X sitting 100 below its line
  # and a cup-only club labelled X's cup.
  fit <- data.table::rbindlist(lapply(seq_len(5), function(i) {
    p <- (i - 3) * 0.2; lvl <- 1500 + 400 * p
    data.table::data.table(league = paste0("L", i), is_domestic_league = TRUE,
                           team = paste0("L", i, c("a", "b")),
                           elo = lvl + c(-50, 50), panna = p)
  }))
  x <- data.table::data.table(league = "X", is_domestic_league = TRUE,
                              team = c("Xa", "Xb"), elo = 1600 + c(-30, 30), panna = 0.5)
  cup <- data.table::data.table(league = "CUP", is_domestic_league = FALSE,
                                team = "Xcup", elo = 1400, panna = 0.5)
  data.table::rbindlist(list(fit, x, cup))
}

test_that("anchor moves a league's level to the fitted line and keeps its spread", {
  e <- .dts_source_only()
  out <- suppressMessages(e$.anchor_league_elo(.anchor_fixture(), "X", paste0("L", 1:5)))
  expect_equal(out[team == "Xa", elo], 1700 - 30)
  expect_equal(out[team == "Xb", elo], 1700 + 30)
  expect_equal(unique(out[league == "X", elo_league_shift]), 100)
})

test_that("anchor leaves fit leagues, unlisted leagues and cup-only rows alone", {
  e <- .dts_source_only()
  inp <- .anchor_fixture()
  out <- suppressMessages(e$.anchor_league_elo(inp, "X", paste0("L", 1:5)))
  expect_equal(out[league != "X", elo], inp[league != "X", elo])
  expect_true(all(out[league != "X", elo_league_shift] == 0))
  expect_equal(out[team == "Xcup", elo], 1400)
  expect_equal(nrow(out), nrow(inp))
  # the input table is not modified by reference
  expect_false("elo_league_shift" %in% names(inp))
})

test_that("anchor refuses to extrapolate from too few fit leagues", {
  e <- .dts_source_only()
  expect_error(suppressMessages(e$.anchor_league_elo(.anchor_fixture(), "X", c("L1", "L2"))),
               "refusing to extrapolate")
})

test_that("anchor with no listed league present is a no-op, not an error", {
  e <- .dts_source_only()
  inp <- .anchor_fixture()
  out <- suppressMessages(e$.anchor_league_elo(inp, "MLS", paste0("L", 1:5)))
  expect_equal(out$elo, inp$elo)
  expect_true(all(out$elo_league_shift == 0))
})

test_that("an anchor league with no clubs is named, and the others still shift", {
  e <- .dts_source_only()
  said <- character(0)
  out <- suppressMessages(e$.anchor_league_elo(
    .anchor_fixture(), c("X", "BEL"), paste0("L", 1:5),
    on_missing = function(msg) said <<- c(said, msg)))
  expect_length(said, 1L)
  expect_match(said, "BEL")
  expect_equal(unique(out[league == "X", elo_league_shift]), 100)
})

test_that(".note_degraded appends to the non-fatal marker the workflow reads", {
  e <- .dts_source_only()
  d <- withr::local_tempdir()
  suppressMessages(e$.note_degraded("first", marker_dir = d))
  suppressMessages(e$.note_degraded("second", marker_dir = d))
  lines <- readLines(file.path(d, ".nonfatal_step_failures"))
  expect_equal(lines, c("step 12d (degraded): first", "step 12d (degraded): second"))
})

# ============================================================
# Unrated squad coverage fill + guard (panna#503)
# ============================================================

test_that("unrated squad fill prices missing share from Elo, leaves fully rated clubs unchanged (panna#503)", {
  e <- .dts_source_only()
  # 8 fully rated clubs on an exact linear Elo -> metric relationship (with
  # negative values for weak clubs, matching real weak-league squads), plus 4
  # low-coverage cup clubs whose raw .wsum landed near 0 because unrated
  # players were summed as 0.
  elos_full <- seq(1350, 1700, by = 50)
  panna_full <- -3.0 + 0.002 * elos_full
  off_full <- -1.8 + 0.0012 * elos_full
  def_full <- panna_full - off_full
  psr_full <- -4.5 + 0.0028 * elos_full

  full_dt <- data.table::data.table(
    team = paste0("Full", seq_along(elos_full)),
    league = "ENG",
    elo = elos_full,
    panna = panna_full, offense = off_full, defense = def_full,
    epr = panna_full * 0.5, psr = psr_full, spmr = 0,
    squad_n = 26L, n_rated = 26L, rating_coverage = 1.0
  )
  # Virtus-like low-coverage clubs: weak Elo, 0% to 15% rated so raw sum ~ 0.
  low_dt <- data.table::data.table(
    team = c("Virtus", "MinnowA", "MinnowB", "MinnowC"),
    league = "UECL",
    elo = c(1430, 1360, 1490, 1400),
    panna = c(0, 0, -0.005, 0.002),
    offense = c(0, 0, -0.003, 0.001),
    defense = c(0, 0, -0.002, 0.001),
    epr = c(0, 0, -0.002, 0),
    psr = c(0, 0, -0.02, 0),
    spmr = 0,
    squad_n = 26L, n_rated = c(0L, 0L, 4L, 2L),
    rating_coverage = c(0, 0, 0.15, 0.08)
  )
  inp <- data.table::rbindlist(list(full_dt, low_dt))
  inp_snap <- data.table::copy(inp)

  out <- suppressMessages(e$.fill_unrated_squad_metrics(inp))

  # Input is not mutated by reference.
  expect_identical(inp$panna, inp_snap$panna)

  # Fully rated clubs are bit-identical across every metric.
  expect_equal(out[rating_coverage == 1, panna], full_dt$panna, tolerance = 0)
  expect_equal(out[rating_coverage == 1, psr], full_dt$psr, tolerance = 0)
  expect_equal(out[rating_coverage == 1, offense], full_dt$offense, tolerance = 0)
  expect_equal(out[rating_coverage == 1, defense], full_dt$defense, tolerance = 0)

  # 0%-rated Virtus gets the exact Elo-predicted negative squad metrics, not 0,
  # and keeps offense + defense == panna.
  virt <- out[team == "Virtus"]
  expect_equal(virt$panna, -3.0 + 0.002 * 1430, tolerance = 1e-10)
  expect_equal(virt$psr, -4.5 + 0.0028 * 1430, tolerance = 1e-10)
  expect_equal(virt$offense + virt$defense, virt$panna, tolerance = 1e-10)
  expect_lt(virt$panna, 0)

  # All-zero spmr stays zero (does not turn into NA/NaN or break fallback).
  expect_true(all(out$spmr == 0))

  # After Tiento, low-coverage clubs track Elo rank (>0.8) and none outranks
  # the median fully rated club.
  scored <- e$.compute_tiento(out)
  low_s <- scored[rating_coverage < 0.25]
  elo_rk <- data.table::frank(-low_s$elo, ties.method = "min")
  tiento_rk <- data.table::frank(-low_s$tiento, ties.method = "min")
  expect_gt(stats::cor(tiento_rk, elo_rk), 0.8)
  expect_no_error(suppressMessages(e$.validate_domestic_strength(scored, min_squad_n = 5L)))
})

test_that("partial coverage keeps rated share and uses per-metric coverage columns (panna#503)", {
  e <- .dts_source_only()
  elos <- seq(1300, 1700, by = 100)
  dt <- data.table::data.table(
    team = c(paste0("F", 1:5), "Half"),
    league = "ENG",
    elo = c(elos, 1400),
    panna = c(-3.0 + 0.002 * elos, 0.10),
    psr = c(-4.0 + 0.0025 * elos, 0.0),
    squad_n = 20L, n_rated = c(rep(20L, 5), 10L),
    rating_coverage = c(rep(1.0, 5), 0.5),
    cov_panna = c(rep(1.0, 5), 0.5),
    cov_psr = c(rep(1.0, 5), 0.0)
  )
  out <- suppressMessages(e$.fill_unrated_squad_metrics(dt, metrics = c("panna", "psr")))
  # Half has 50% panna coverage -> keeps 0.10 + 0.5 * (-3.0 + 0.002 * 1400)
  expect_equal(out[team == "Half", panna], 0.10 + 0.5 * (-0.2), tolerance = 1e-10)
  # Half has 0% psr coverage -> gets 1.0 * (-4.0 + 0.0025 * 1400) = -0.5
  expect_equal(out[team == "Half", psr], -0.5, tolerance = 1e-10)
})

test_that("guard: low-coverage (<25%) club ranking above median fully rated club aborts (panna#503)", {
  e <- .dts_source_only()
  good <- data.table::data.table(
    team = c("Top", "Mid", "Low", "Minnow"),
    league = c("ENG", "ENG", "ENG", "UECL"),
    panna = c(1.0, 0.2, -0.5, -0.6),
    epr = c(1.0, 0.2, -0.5, -0.6),
    psr = c(1.0, 0.2, -0.5, -0.6),
    elo = c(1700, 1550, 1400, 1380),
    tiento = c(1.5, 0.2, -0.8, -1.0),
    rank_tiento = c(1L, 2L, 3L, 4L),
    squad_n = c(20L, 20L, 20L, 20L),
    n_rated = c(20L, 20L, 20L, 0L),
    rating_coverage = c(1.0, 1.0, 1.0, 0.0)
  )
  expect_no_error(suppressMessages(e$.validate_domestic_strength(good, min_squad_n = 5L)))

  # Mutate: Minnow (0% rated) jumps to rank 1, above median fully rated club (rank 2).
  bad <- data.table::copy(good)
  bad[team == "Minnow", `:=`(tiento = 2.0, rank_tiento = 1L)]
  bad[team != "Minnow", rank_tiento := rank_tiento + 1L]
  expect_error(e$.validate_domestic_strength(bad, min_squad_n = 5L), "low-coverage")

  # Revert passes again.
  expect_no_error(suppressMessages(e$.validate_domestic_strength(good, min_squad_n = 5L)))
})

test_that("12d publishes rating_coverage and fills 0%-rated weak club instead of pricing at 0 (panna#503)", {
  skip_if_not_installed("arrow")
  local_no_reload()
  cache_dir <- withr::local_tempdir()
  opta_dir <- withr::local_tempdir()
  skills_dir <- withr::local_tempdir()
  .dts_full_fixture(cache_dir, opta_dir, skills_dir)
  on.exit(suppressWarnings(rm("publish_files", envir = globalenv())), add = TRUE)

  # Make ratings align with Elo (negative for weaker clubs) and strip all
  # player ratings for CupOnlyClub so it mimics Virtus (0% rated, low Elo).
  lu <- as.data.frame(arrow::read_parquet(file.path(opta_dir, "opta_lineups.parquet"), mmap = FALSE))
  team_panna <- c(TeamA = 0.20, TeamB = 0.05, TeamC = -0.10, NewClub = -0.08,
                  ScoTeamX = -0.05, ScoTeamY = -0.12, ScoTeamZ = -0.09,
                  CupOnlyClub2 = -0.06, CupOnlyClub = -0.15)
  cp_path <- file.path(opta_dir, "career_panna.parquet")
  cp <- as.data.frame(arrow::read_parquet(cp_path, mmap = FALSE))
  lu_map <- setNames(lu$team_name, lu$player_id)
  cp$panna <- unname(team_panna[lu_map[cp$player_id]])
  cp$panna_offense <- cp$panna * 0.6
  cp$panna_defense <- cp$panna * 0.4
  cup_pids <- lu$player_id[lu$team_name == "CupOnlyClub"]
  cp_drop <- cp[!cp$player_id %in% cup_pids, ]
  arrow::write_parquet(cp_drop, cp_path)

  psr_path <- file.path(skills_dir, "06_seasonal_ratings.rds")
  sr <- readRDS(psr_path)
  sr$seasonal_psr$psr <- unname(team_panna[lu_map[sr$seasonal_psr$player_id]]) * 1.5
  sr$seasonal_psr <- sr$seasonal_psr[!sr$seasonal_psr$player_id %in% cup_pids, ]
  saveRDS(sr, psr_path)

  .run_12d(cache_dir, opta_dir, skills_dir)
  out <- as.data.frame(arrow::read_parquet(file.path(cache_dir, "team_strength.parquet"), mmap = FALSE))

  expect_true("rating_coverage" %in% names(out))
  expect_equal(out$rating_coverage[out$team == "CupOnlyClub"], 0)
  expect_true(all(out$rating_coverage[out$team != "CupOnlyClub"] == 1))
  # Without the #503 fix, CupOnlyClub gets panna = 0 and psr = 0 (higher than
  # every negative-rated club). With the fix, both are filled negatively from Elo.
  expect_lt(out$panna[out$team == "CupOnlyClub"], 0)
  expect_lt(out$psr[out$team == "CupOnlyClub"], 0)
})
