# 12d_export_domestic_team_strength.R
# Export Tiento (the composite team rating) for EVERY club panna tracks --
# not just the World Cup 48. Domestic sibling of 12_export_wc2026_blog.R
# section 5 (panna#193): the blog's Team Ratings page currently shows the sum
# of the top-20 players' panna, not Tiento, because Tiento's inputs (squad EM,
# Elo as a team property) had never been pointed at club football. This step
# is that wiring.
#
# Output:
#   team_strength.parquet -- one row per team, ALL teams appearing in the
#   current fixture window (domestic-league clubs AND cup-only clubs from
#   leagues panna does not scrape, e.g. Champions League opponents), columns:
#     team, league, panna, offense, defense, epr, psr, spmr, elo, tiento,
#     rank_tiento, squad_n, n_rated, rating_coverage, elo_seeded, seed_method,
#     elo_league_shift, is_domestic_league, build_id
#
# Leagues the predictions pipeline does not model (BEL, MEX, SAU, AUS, MLS,
# ARG, BRA; panna#280) have no fixtures in 01_fixture_results.rds, so this
# step builds theirs itself (step 01 run into a temp dir, section 3a) and adds
# them to the Elo history. Most of those leagues barely meet the European ones,
# so their LEVEL is then reset from their squads' panna (section 4b); the
# spread of clubs within each league still comes from results.
#
# Squad aggregation mirrors 12_export_wc2026_blog.R section 5 EXACTLY (same
# minutes-weighted formula, same rating sources) so a domestic Tiento means the
# same thing as a WC Tiento. The one genuinely new piece is Elo: WC pulls it
# from the match dataset because every WC team already has qualifying-cycle
# history. Domestic football has real promotion/relegation, so some teams have
# NO tracked history at all (promoted from a division panna doesn't scrape) --
# see the Elo-seeding section below.
#
# Inputs:
#   01_fixture_results.rds        -- league/season/team roster + full match
#                                     history (for Elo re-derivation)
#   opta_lineups.parquet          -- squad EM source (ALL competitions; this
#                                     is domestic, so international_only=FALSE)
#   career_panna.parquet, opta_epr_weekly.parquet, cache-skills/06 or
#   cache-opta/07 seasonal ratings -- same rating sources section 5 reads

# 1. Configuration ----

if (!exists("cache_dir")) cache_dir <- file.path("data-raw", "cache-predictions-opta")

suppressPackageStartupMessages({ library(data.table); library(arrow) })
devtools::load_all()   # PANNA_LEAGUE_GROUPS, ELO_MATCH_TYPE_K, etc.

# Config-override pattern (see panna/CLAUDE.md "Config override pattern"):
# tests set these before sourcing to shrink the scope to a couple of fake
# leagues instead of the full 14 domestic + 4 continental codes.
if (!exists("domestic_codes")) {
  domestic_codes <- c(PANNA_LEAGUE_GROUPS$domestic, PANNA_LEAGUE_GROUPS$calendar)
}
if (!exists("cup_codes")) cup_codes <- PANNA_LEAGUE_GROUPS$continental
if (!exists("as_of_domestic")) as_of_domestic <- Sys.Date()
# Below this, a squad is not a small roster -- the squad join found nothing.
# Since the join is keyed on team_id (section 4), that means opta_lineups has
# no rows for this club at all, not a spelling mismatch: a club promoted from
# a division panna does not scrape has an Elo seed but no players. 26-man cap
# makes even a genuinely thin squad clear the bar comfortably.
if (!exists("MIN_PLAUSIBLE_SQUAD_N")) MIN_PLAUSIBLE_SQUAD_N <- 5L

# panna#280. Leagues with rated players but no predictions-pipeline fixtures:
# their fixtures are built here so their clubs get an Elo. Any league already
# in 01_fixture_results.rds is skipped, so adding one to the pipeline later
# needs no change here. Set to character(0) to switch the extra build off.
if (!exists("elo_extra_leagues")) elo_extra_leagues <- c("BEL", "MEX", "SAU", "AUS", "MLS", "ARG", "BRA")
if (!exists("elo_extra_min_season")) elo_extra_min_season <- "2018-2019"
# Leagues whose average Elo is reset from squad panna, fitted on the leagues
# the predictions pipeline does model. Measured 2026-10-17 on those 10:
# leave-one-league-out mean error 29 Elo against a 112 spread of league
# levels. MLS is deliberately NOT anchored (Pete, 2026-10-17): its squad panna
# may carry panna#203's MLS league-effect drift, which would lift it above MEX
# against the CONCACAF head-to-head record. Revisit once #203 is fixed.
if (!exists("elo_anchor_leagues")) elo_anchor_leagues <- c("BEL", "MEX", "SAU", "AUS", "ARG", "BRA")

# Empirically optimal Tiento weights on 2025-26 Big-5 OOS (+0.47 pp R^2 vs
# legacy 0.40 panna / 0.30 elo / 0.20 epr / 0.10 psr); matched with
# 12_export_wc2026_blog.R. Falls back cleanly when spmr is unavailable.
TIENTO_WEIGHTS <- c(panna = 0.15, elo = 0.35, psr = 0.25, spmr = 0.25)
TIENTO_WEIGHTS_FALLBACK <- c(panna = 0.25, elo = 0.40, psr = 0.35)

message("\n=== Exporting domestic + cup team strength (Tiento, all clubs) ===\n")

# 2. Helper functions (defined here so tests can source() this file and call
#    them directly on hand-built fixtures, same idiom the WC exporter uses for
#    team_metric()) ----

#' Classify every team's (league, is_domestic) for the CURRENT season
#'
#' A club plays in exactly one domestic league but can ALSO appear this same
#' season under a continental cup code (UCL/UEL/UECL/CAFCL) -- 19 such teams
#' at spec-writing time. Domestic always wins (Pete's call, DOMESTIC-TIENTO
#' plan "pin the 19 dual-labelled teams to their domestic league"): a team's
#' cup run does not change what league it is scored against.
#'
#' "Current season" is determined PER LEAGUE (max season_end_year present for
#' that league in fixture_results) rather than one global season, because
#' domestic leagues use different label formats (European "2025-2026" vs
#' calendar-year MLS/ARG/BRA) that can sit at different season_end_years at
#' the same wall-clock date.
#'
#' @param fixture_results data.table (or data.frame) with league, season_end_year,
#'   home_team, away_team, match_status.
#' @param domestic_codes,cup_codes Character vectors of league codes.
#' @return data.table(team, league, is_domestic_league, cur_sey)
.classify_team_leagues <- function(fixture_results, domestic_codes, cup_codes) {
  fr <- data.table::as.data.table(fixture_results)
  scope <- c(domestic_codes, cup_codes)
  fr <- fr[league %in% scope]
  if (nrow(fr) == 0L) {
    return(data.table::data.table(team = character(0), team_id = character(0),
                                   league = character(0),
                                   is_domestic_league = logical(0), cur_sey = numeric(0)))
  }
  cur_sey_by_league <- fr[, .(cur_sey = max(season_end_year, na.rm = TRUE)), by = league]
  fr <- merge(fr, cur_sey_by_league, by = "league")
  fr <- fr[season_end_year == cur_sey]

  # team_id, not just team NAME. Opta reuses club names across competitions and
  # countries: "Liverpool" is Liverpool FC, Liverpool FC Women (WSL) and
  # Liverpool FC Montevideo; "Arsenal" is Arsenal FC, Arsenal WFC and Arsenal de
  # Sarandi. Keying the squad join on the name merged all of them into one
  # 168-player "Liverpool" (vs 69 real), about a quarter of it the women's
  # squad -- see the id-keyed join in section 4. Step 01 backfills these ids
  # (its section 6b), but tolerate their absence rather than dropping teams:
  # a NA id falls back to the name join and is logged, never silently merged.
  .id_col <- function(nm) if (nm %in% names(fr)) fr[[nm]] else NA_character_
  rows <- data.table::rbindlist(list(
    fr[, .(team = home_team, team_id = .id_col("home_team_id"), league, cur_sey)],
    fr[, .(team = away_team, team_id = .id_col("away_team_id"), league, cur_sey)]
  ))
  rows <- rows[!is.na(team) & nzchar(team)]
  rows[is.na(team_id) | !nzchar(team_id), team_id := NA_character_]
  # Grouping by team_id as well splits a shared name into its real clubs; the
  # modal-row pick below then keeps the one this league actually means.
  tally <- rows[, .N, by = .(team, team_id, league, cur_sey)]

  is_dom_league <- tally$league %in% domestic_codes
  dom <- tally[is_dom_league]
  cup <- tally[!is_dom_league]

  # Pick the most-frequent league per team within each pool (a genuine data
  # anomaly -- mid-season rename, dual domestic entries -- should not crash
  # the export; deterministic tie-break by row count then league code).
  # Group by (team, team_id), NOT team alone. Two DIFFERENT real clubs can
  # share a name -- Arsenal FC and Arsenal de Sarandi, the panna#207 Elo case --
  # and collapsing by name kept one and silently DROPPED the other from the
  # export entirely (panna#206): not a blended rating like #204/#207, a missing
  # club. Splitting on the id keeps both, while a single club appearing in two
  # leagues still collapses to its most-frequent one, which is this function's
  # actual job. Rows with a NA id keep the old name-only behaviour, since there
  # is nothing to tell them apart with.
  .pick_one <- function(dt) {
    if (nrow(dt) == 0L) return(dt)
    data.table::setorder(dt, team, team_id, -N, league)
    dt[, .SD[1L], by = .(team, team_id)]
  }
  # .pick_one() keeps only the highest-N (team, team_id) row per team, so a
  # club with two DIFFERENT ids inside the SAME league (a mid-season Opta id
  # change, or a partial team_id backfill in 01_fixture_results.rds) has its
  # minority id silently discarded -- with no trace that it happened. That
  # matters here specifically because the discarded id might be the one that
  # actually resolves against opta_lineups.parquet's team_id, in which case
  # a wrong-but-plausible-looking squad would be exactly as silent as the
  # merge this whole step_id rework exists to catch. Log it before picking.
  .log_split_ids <- function(dt, pool_label) {
    split_id <- dt[, .(n_id = data.table::uniqueN(team_id)), by = .(team, league)][n_id > 1L]
    if (nrow(split_id) > 0L) {
      message(sprintf(
        "  NOTE: %d team(s) have >1 team_id within one %s league (kept the most-frequent id): %s",
        nrow(split_id), pool_label, paste(split_id$team, collapse = ", ")))
    }
  }
  .log_split_ids(dom, "domestic")
  .log_split_ids(cup, "cup")

  dom1 <- .pick_one(dom)
  cup1 <- .pick_one(cup)

  # uniqueN(league), not .N: now that the tally is split by team_id too, a
  # single club with two ids in ONE league would otherwise read as "matched >1
  # domestic league" and print a note about a thing that did not happen --
  # that specific case is what .log_split_ids() above reports instead.
  multi_dom <- dom[, .(n_lg = data.table::uniqueN(league)), by = team][n_lg > 1L]
  if (nrow(multi_dom) > 0L) {
    message(sprintf(
      "  NOTE: %d team(s) matched >1 domestic league this season (kept the most-frequent): %s",
      nrow(multi_dom), paste(multi_dom$team, collapse = ", ")))
  }

  # Domestic wins over cup for any team present in both pools -- matched on
  # team_id where both sides carry one, for the same reason .pick_one() groups
  # on it (panna#206). Excluding by NAME alone dropped a cup-only club whose
  # name happened to match a DIFFERENT domestic club. Where either side has no
  # id there is nothing better than the name, and the name is used -- that
  # errs toward dropping a duplicate rather than publishing two rows for one
  # club, the safer direction for a table the site ranks from.
  dom_ids     <- unique(dom1[!is.na(team_id), team_id])
  dom_names   <- unique(dom1$team)
  dom_noid_nm <- unique(dom1[is.na(team_id), team])
  cup_only <- cup1[!(
    (!is.na(team_id) & team_id %in% dom_ids) |
    (is.na(team_id)  & team    %in% dom_names) |
    (team %in% dom_noid_nm)
  )]

  out <- data.table::rbindlist(list(
    dom1[, .(team, team_id, league, is_domestic_league = TRUE, cur_sey)],
    cup_only[, .(team, team_id, league, is_domestic_league = FALSE, cur_sey)]
  ))
  out
}

#' Teams relegated OUT of `league` between `prev_sey` and `cur_sey`
#'
#' "Relegated" here is inferred, not flagged in the data: teams that played a
#' full season in `league` at `prev_sey` and do not appear in `league` at
#' `cur_sey`. Within the set of leagues panna tracks, dropping out of a
#' tracked top flight overwhelmingly means relegation to an untracked division
#' (Ligue 2, 2. Bundesliga, ...) rather than a folded club -- the one
#' operationalisation of Pete's rule that needs no relegation-table data panna
#' doesn't have.
#'
#' @return Character vector of team names (possibly empty).
.relegated_cohort <- function(fixture_results, league_code, cur_sey) {
  fr <- data.table::as.data.table(fixture_results)
  lg <- fr[league == league_code]
  prior_seys <- lg$season_end_year[lg$season_end_year < cur_sey]
  if (length(prior_seys) == 0L) return(character(0))
  prev_sey <- max(prior_seys, na.rm = TRUE)

  prev_played <- lg[season_end_year == prev_sey & match_status == "Played"]
  teams_prev <- unique(c(prev_played$home_team, prev_played$away_team))
  teams_prev <- teams_prev[!is.na(teams_prev) & nzchar(teams_prev)]

  curr <- lg[season_end_year == cur_sey]
  teams_curr <- unique(c(curr$home_team, curr$away_team))
  teams_curr <- teams_curr[!is.na(teams_curr) & nzchar(teams_curr)]

  setdiff(teams_prev, teams_curr)
}

#' Seed Elo for every team with no tracked history
#'
#' Measured rule (panna#193 spec, 57 clean league-seasons ENG/ESP/ITA/FRA/GER):
#' seeding a promoted team at the mean final Elo of the PREVIOUS season's
#' relegated cohort is essentially unbiased (mean error +15, MAE 69, sd 89) --
#' clearly better than the league mean (179 MAE) or ELO_INITIAL=1500 (97
#' MAE). No correction term: the bias is small enough relative to the spread
#' to not be worth adding one.
#'
#' Re-derive with data-raw/debug/keep/_elo_seed_rule_measurement.R rather than
#' trusting these figures -- it names the one trap that matters (738 of 7,135
#' club-seasons start at exactly ELO_INITIAL, and leaving them in inflates the
#' apparent bias from +15 to +50).
#'
#' Falls back to the league mean (excluding NA-elo teams) when no relegated
#' cohort is identifiable -- no prior season tracked at all (a league's first
#' tracked season), or the team is cup-only (a cup has no relegation concept
#' to infer from). Every fallback is logged, per the "say so in the log, don't
#' silently use 1500" instruction.
#'
#' @param final_elos Named numeric vector, team -> final Elo (NA/absent = no
#'   tracked history at all).
#' @param team_league data.table from `.classify_team_leagues()`.
#' @param fixture_results Full fixture history (for `.relegated_cohort()`).
#' @return data.table(team, team_id, elo, elo_seeded, seed_method, seed_n)
.seed_missing_elo <- function(final_elos, team_league, fixture_results,
                              id_rename_map = NULL) {
  # Resolve through id_rename_map before searching final_elos, exactly as
  # 03_team_rolling_features.R's lookup_elo() does (R/match_prediction.R:807
  # documents this as the required caller contract).
  # compute_match_elos() disambiguates two REAL clubs sharing a name by
  # renaming the less-established identity to "Arsenal [id:...]" internally,
  # so a plain-name lookup returns the OTHER club's Elo for that identity --
  # silently, and for exactly the pair panna#206 makes visible by keeping
  # both rows instead of dropping one.
  elo_of <- function(team, team_id) {
    if (length(id_rename_map) > 0L && !is.na(team_id) && nzchar(team_id) &&
        team_id %in% names(id_rename_map)) {
      team <- id_rename_map[[team_id]]
    }
    if (is.na(team) || !(team %in% names(final_elos))) return(NA_real_)
    unname(final_elos[team])
  }
  out <- data.table::copy(team_league)
  # Tolerate a team_league with no team_id at all -- same stance as
  # .classify_team_leagues()'s .id_col(). Callers hand-build this in tests,
  # and a caller with no ids is exactly the case that must keep working
  # unchanged (it simply has nothing to disambiguate with).
  if (!"team_id" %in% names(out)) out[, team_id := NA_character_]
  out[, elo := vapply(seq_len(.N), function(i) elo_of(team[i], team_id[i]), numeric(1))]
  out[, elo_seeded := is.na(elo)]
  out[, seed_method := ifelse(elo_seeded, NA_character_, "earned")]
  out[, seed_n := NA_integer_]

  needs_seed <- out[elo_seeded == TRUE]
  if (nrow(needs_seed) == 0L) return(out[, .(team, team_id, elo, elo_seeded, seed_method, seed_n)])

  for (i in seq_len(nrow(needs_seed))) {
    tm  <- needs_seed$team[i]
    lg  <- needs_seed$league[i]
    sey <- needs_seed$cur_sey[i]
    is_dom <- isTRUE(needs_seed$is_domestic_league[i])

    seed <- NA_real_; method <- NA_character_; n_used <- 0L

    if (is_dom) {
      relegated <- .relegated_cohort(fixture_results, lg, sey)
      relegated <- setdiff(relegated, tm)
      releg_elos <- vapply(relegated, elo_of, numeric(1))
      releg_elos <- releg_elos[!is.na(releg_elos)]
      if (length(releg_elos) > 0L) {
        seed <- mean(releg_elos); method <- "relegated_cohort"; n_used <- length(releg_elos)
      }
    }

    if (is.na(seed)) {
      # League-mean fallback: this season's OTHER teams in the same league
      # (or cup) with earned (non-seeded, non-NA) Elo.
      peers <- out[league == lg & team != tm & !elo_seeded & !is.na(elo)]
      if (nrow(peers) > 0L) {
        seed <- mean(peers$elo); n_used <- nrow(peers)
        method <- if (is_dom) "league_mean_fallback" else "league_mean_fallback_cup"
        message(sprintf(
          "  Elo seed [%s / %s]: no identifiable relegated cohort -- falling back to league mean (n=%d peers, mean=%.0f)",
          tm, lg, n_used, seed))
      }
    }

    if (!is.na(seed)) {
      out[team == tm, `:=`(elo = seed, seed_method = method, seed_n = n_used)]
    } else {
      message(sprintf(
        "  WARNING: Elo seed [%s / %s]: no relegated cohort AND no league-mean peers -- elo stays NA",
        tm, lg))
    }
  }

  out[, .(team, team_id, elo, elo_seeded, seed_method, seed_n)]
}

#' Weighted z-blend Tiento, z-scored across the GLOBAL pool (all teams)
#'
#' Same math as 12_export_wc2026_blog.R:360-366, factored out so it can be
#' unit-tested against hand-computed z-scores. DOMESTIC-TIENTO-2026-08-21.md
#' "The one real design decision" -- global pool, not per-league -- so a
#' Championship side reads low by construction (honest; goes in the blog
#' tooltip, not fixed here).
.compute_tiento <- function(strength_dt, weights = TIENTO_WEIGHTS) {
  dt <- data.table::copy(strength_dt)
  w <- weights
  if ("spmr" %in% names(w)) {
    spmr_ok <- "spmr" %in% names(dt) &&
      sum(is.finite(dt$spmr) & dt$spmr != 0) > 0L &&
      isTRUE(stats::sd(dt$spmr, na.rm = TRUE) > 0)
    if (!spmr_ok && identical(w, TIENTO_WEIGHTS)) {
      w <- TIENTO_WEIGHTS_FALLBACK
    } else if (!spmr_ok) {
      w <- w[setdiff(names(w), "spmr")]
      if (sum(w) > 0) w <- w / sum(w)
    }
  }
  .z_score <- function(v) {
    m <- mean(v, na.rm = TRUE); s <- stats::sd(v, na.rm = TRUE)
    if (is.na(s) || s == 0) rep(0, length(v)) else ifelse(is.na(v), 0, (v - m) / s)
  }
  dt[, tiento := rowSums(sapply(names(w),
                    function(col) w[[col]] * .z_score(dt[[col]])))]
  dt[, rank_tiento := data.table::frank(-tiento, ties.method = "min")]
  dt
}

#' Assert-before-publish guards. Refuses rather than ships something
#' half-right (panna#193 instruction). Each check here is mutation-tested in
#' tests/testthat/test-domestic-team-strength.R.
.validate_domestic_strength <- function(strength_dt, min_squad_n = MIN_PLAUSIBLE_SQUAD_N) {
  dt <- strength_dt

  no_league <- dt$team[is.na(dt$league) | !nzchar(dt$league)]
  if (length(no_league) > 0L) {
    stop(sprintf("domestic_team_strength: %d team(s) have no league: %s",
                 length(no_league), paste(no_league, collapse = ", ")), call. = FALSE)
  }
  no_tiento <- dt$team[is.na(dt$tiento)]
  if (length(no_tiento) > 0L) {
    stop(sprintf("domestic_team_strength: %d team(s) have NA tiento: %s",
                 length(no_tiento), paste(no_tiento, collapse = ", ")), call. = FALSE)
  }
  elo_na <- dt$team[is.na(dt$elo)]
  if (length(elo_na) > 0L) {
    stop(sprintf(paste("domestic_team_strength: elo missing for %d team(s) even after",
                       "seeding: %s -- no relegated cohort AND no league-mean peers."),
                 length(elo_na), paste(elo_na, collapse = ", ")), call. = FALSE)
  }
  small_squads <- dt[squad_n < min_squad_n]
  if (nrow(small_squads) > 0L) {
    stop(sprintf(paste("domestic_team_strength: %d team(s) have implausibly small squads",
                       "(<%d players -- the team_id squad join found no lineups for them,",
                       "not a genuinely small squad): %s"),
                 nrow(small_squads), min_squad_n,
                 paste(sprintf("%s(%d)", small_squads$team, small_squads$squad_n), collapse = ", ")),
         call. = FALSE)
  }
  for (mt in c("panna", "epr", "psr")) {
    nz <- mean(dt[[mt]] != 0, na.rm = TRUE)
    if (is.nan(nz) || nz < 0.5) {
      stop(sprintf(paste("domestic_team_strength: %s is zero (or all-NA) for >=50%% of teams --",
                         "likely a squad rating-join failure. Refusing to publish."), mt),
           call. = FALSE)
    }
  }

  # panna#503 guard: no low-coverage (<25% rated) club may rank above the
  # median fully rated club (the failure mode when unrated players count as 0
  # and push 0%-rated weak clubs above rated weak-league clubs).
  cov <- if ("rating_coverage" %in% names(dt)) {
    as.numeric(dt$rating_coverage)
  } else if ("n_rated" %in% names(dt)) {
    data.table::fifelse(dt$squad_n > 0L, dt$n_rated / dt$squad_n, 0)
  } else {
    NULL
  }
  if (!is.null(cov)) {
    cov[is.na(cov)] <- 0
    full_idx <- which(cov >= 1 - 1e-9)
    if (length(full_idx) == 0L) full_idx <- which(cov >= 0.8)
    low_idx <- which(cov < 0.25)
    if (length(low_idx) > 0L && length(full_idx) > 0L) {
      rk <- if ("rank_tiento" %in% names(dt)) {
        as.numeric(dt$rank_tiento)
      } else {
        as.numeric(data.table::frank(-dt$tiento, ties.method = "min"))
      }
      med_full_rank <- stats::median(rk[full_idx], na.rm = TRUE)
      above <- low_idx[rk[low_idx] < med_full_rank]
      if (length(above) > 0L) {
        stop(sprintf(paste("domestic_team_strength: %d low-coverage (<25%% rated) club(s) rank",
                           "above the median fully rated club (rank %.1f): %s -- unrated squad",
                           "players are likely being priced at 0 (panna#503)."),
                     length(above), med_full_rank,
                     paste(sprintf("%s(cov=%.0f%%,rank=%d)", dt$team[above],
                                   100 * cov[above], as.integer(rk[above])),
                           collapse = ", ")),
             call. = FALSE)
      }
    }
  }

  message(sprintf("  Guard: squad_n range %d-%d across %d teams",
                  min(dt$squad_n), max(dt$squad_n), nrow(dt)))
  message(sprintf("  Guard: tiento mean=%.3f sd=%.3f", mean(dt$tiento), stats::sd(dt$tiento)))
  top5 <- utils::head(dt[order(-tiento)], 5L)
  bot5 <- utils::head(dt[order(tiento)], 5L)
  message("  Top 5 by tiento: ", paste(sprintf("%s (%.2f)", top5$team, top5$tiento), collapse = ", "))
  message("  Bottom 5 by tiento: ", paste(sprintf("%s (%.2f)", bot5$team, bot5$tiento), collapse = ", "))
  invisible(TRUE)
}

#' Log a degraded-but-published condition where the run summary will see it
#'
#' Appends to the same `.nonfatal_step_failures` marker run_predictions_opta.R
#' writes for a failed optional step; the workflow's summary step turns each
#' line into a warning annotation, so the run stays green but not silent.
.note_degraded <- function(msg, marker_dir = cache_dir) {
  message("  WARNING: ", msg)
  cat(sprintf("step 12d (degraded): %s\n", msg),
      file = file.path(marker_dir, ".nonfatal_step_failures"), append = TRUE)
  invisible(NULL)
}

#' Reset some leagues' average Elo from their squads' panna (panna#280)
#'
#' Fits league-mean Elo ~ league-mean squad panna over `fit_leagues` (domestic
#' rows only), then shifts every domestic club of each `anchor_leagues` league
#' by (fitted level - current level). Clubs keep their order and gaps inside
#' the league; cup-only rows are never shifted.
#'
#' @param strength data.table with league, is_domestic_league, elo, panna.
#' @param anchor_leagues,fit_leagues Character vectors of league codes.
#' @param min_fit Minimum fit leagues; fewer refuses rather than extrapolating.
#' @param on_missing Called with a message naming any anchor league absent
#'   from `strength`; the driver passes `.note_degraded`.
#' @return `strength` with `elo` shifted and `elo_league_shift` (0 if unshifted).
.anchor_league_elo <- function(strength, anchor_leagues, fit_leagues, min_fit = 5L,
                               on_missing = function(msg) message("  WARNING: ", msg)) {
  dt <- data.table::copy(strength)
  dt[, elo_league_shift := 0]
  lv <- dt[is_domestic_league == TRUE,
           .(elo = mean(elo, na.rm = TRUE), panna = mean(panna, na.rm = TRUE), n = .N),
           by = league]
  fit <- lv[league %in% fit_leagues & is.finite(elo) & is.finite(panna)]
  todo <- intersect(anchor_leagues, lv$league)
  absent <- setdiff(anchor_leagues, lv$league)
  if (length(absent) > 0L) {
    on_missing(paste0("Elo anchor: league(s) to anchor have no domestic clubs, so no shift: ",
                      paste(absent, collapse = ", ")))
  }
  if (length(todo) == 0L) return(dt)
  if (nrow(fit) < min_fit) {
    stop(sprintf("Elo anchor: only %d fit league(s) (need %d); refusing to extrapolate a level for %s",
                 nrow(fit), min_fit, paste(todo, collapse = ", ")), call. = FALSE)
  }
  m <- stats::lm(elo ~ panna, data = fit)
  shift <- lv[league %in% todo]
  shift[, target := stats::predict(m, newdata = shift)]
  shift[, delta := target - elo]
  if (any(!is.finite(shift$delta))) {
    stop("Elo anchor: non-finite shift for ",
         paste(shift$league[!is.finite(shift$delta)], collapse = ", "), call. = FALSE)
  }
  message(sprintf("  Elo anchor: fit on %d leagues, elo = %.0f + %.0f x panna, R2 = %.2f",
                  nrow(fit), stats::coef(m)[1], stats::coef(m)[2],
                  stats::cor(fit$elo, stats::fitted(m))^2))
  message("  Elo anchor shifts: ", paste(sprintf("%s %+.0f (%.0f -> %.0f)", shift$league,
          shift$delta, shift$elo, shift$target), collapse = ", "))
  for (i in seq_len(nrow(shift))) {
    dt[league == shift$league[i] & is_domestic_league == TRUE,
       `:=`(elo = elo + shift$delta[i], elo_league_shift = shift$delta[i])]
  }
  dt[]
}

#' Fill the unrated squad share of each metric from an Elo regression (panna#503)
#'
#' When `.wsum()` turns unrated players' NA ratings into 0, a club with 0%
#' rated players (e.g. a minnow in UECL qualifying) gets `panna = 0`, which
#' outranks rated weak-league clubs whose true squad sums are negative.
#'
#' For each metric `m`, fits `lm(I(m / cov) ~ elo)` over high-coverage clubs
#' (`cov >= min_fit_cov`), then replaces ONLY the unrated share `(1 - cov_m)`
#' with `(1 - cov_m) * hat_m(elo)`. Fully rated clubs (`cov_m == 1`) have
#' `1 - cov_m == 0` and are untouched bit-for-bit.
#'
#' @param strength data.table with `elo`, metric columns, and `rating_coverage`
#'   (plus optional per-metric `cov_<metric>` columns, falling back to
#'   `rating_coverage` or `n_rated / squad_n`).
#' @param metrics Character vector of squad-sum columns to fill.
#' @param min_fit_cov Minimum coverage to enter the Elo regression fit pool.
#' @param min_fit Minimum clubs required in the fit pool; fewer skips filling
#'   that metric cleanly rather than extrapolating.
#' @return Copy of `strength` with unrated shares filled and `rating_coverage`
#'   ensured in `[0, 1]`.
.fill_unrated_squad_metrics <- function(
    strength,
    metrics = c("panna", "offense", "defense", "epr", "psr", "spmr"),
    min_fit_cov = 0.8,
    min_fit = 5L) {
  dt <- data.table::copy(strength)
  if (!"rating_coverage" %in% names(dt)) {
    if ("cov_panna" %in% names(dt)) {
      dt[, rating_coverage := as.numeric(cov_panna)]
    } else if (all(c("n_rated", "squad_n") %in% names(dt))) {
      dt[, rating_coverage := data.table::fifelse(squad_n > 0L, n_rated / squad_n, 0)]
    } else {
      dt[, rating_coverage := 1]
    }
  }
  dt[, rating_coverage := pmin(pmax(data.table::fifelse(is.na(rating_coverage), 0,
                                                        as.numeric(rating_coverage)), 0), 1)]

  filled_notes <- character(0)
  for (m in intersect(metrics, names(dt))) {
    cov_col <- paste0("cov_", m)
    cov_m <- if (cov_col %in% names(dt)) as.numeric(dt[[cov_col]]) else dt$rating_coverage
    cov_m <- pmin(pmax(data.table::fifelse(is.na(cov_m), 0, cov_m), 0), 1)

    vals <- as.numeric(dt[[m]])
    elos <- as.numeric(dt$elo)
    need_fill <- is.finite(vals) & is.finite(elos) & (cov_m < 1 - 1e-9)
    if (!any(need_fill)) next

    fit_idx <- which(cov_m >= min_fit_cov & is.finite(vals) & is.finite(elos))
    if (length(fit_idx) < min_fit) next
    y_full <- vals[fit_idx] / cov_m[fit_idx]
    x_elo <- elos[fit_idx]
    if (!isTRUE(stats::sd(x_elo) > 0) || !isTRUE(stats::sd(y_full) > 0) ||
        !any(y_full != 0)) {
      next
    }

    fit <- stats::lm(y_full ~ x_elo)
    b <- stats::coef(fit)
    if (any(!is.finite(b))) next
    hat <- b[[1L]] + b[[2L]] * elos[need_fill]
    vals[need_fill] <- vals[need_fill] + (1 - cov_m[need_fill]) * hat
    data.table::set(dt, j = m, value = vals)
    r2 <- stats::cor(y_full, stats::fitted(fit))^2
    filled_notes <- c(filled_notes, sprintf("%s(n=%d,fit=%d,R2=%.2f)",
                                            m, sum(need_fill), length(fit_idx), r2))
  }
  if (length(filled_notes) > 0L) {
    message("  Unrated squad fill (panna#503): ", paste(filled_notes, collapse = ", "))
  }
  dt[]
}

# 3. Driver ----
# Guarded so tests can source() this file to get the helper functions above
# (for hand-built-fixture unit tests, e.g. `.seed_missing_elo()` on a tiny
# synthetic final_elos vector) WITHOUT needing a full opta_lineups.parquet +
# career_panna.parquet + seasonal-ratings fixture set on disk. Same idiom as
# announced_squads.R's `WC2026_ANNOUNCED_SQUADS_SOURCE_ONLY` guard. Production
# (run_predictions_opta.R's step 12d) never sets this flag, so the driver
# always runs there -- this is purely a testability seam.
if (!exists("DOMESTIC_TEAM_STRENGTH_SOURCE_ONLY") ||
    !isTRUE(DOMESTIC_TEAM_STRENGTH_SOURCE_ONLY)) {

fr_path <- file.path(cache_dir, "01_fixture_results.rds")
if (!file.exists(fr_path)) {
  stop("01_fixture_results.rds not found in ", cache_dir, " -- run step 01 first.", call. = FALSE)
}
fixture_results <- data.table::as.data.table(readRDS(fr_path))

# 3a. Fixtures for leagues the predictions pipeline does not model ----
# Step 01 is sourced into its own environment with its own cache_dir (a temp
# dir) and league list, so the pipeline's 01_fixture_results.rds and global
# `leagues` are never touched. A failure here costs those leagues, not the
# whole export: it says so, and the league list printed below shows the gap.
.extra_leagues <- setdiff(elo_extra_leagues, unique(fixture_results$league))
if (length(.extra_leagues) > 0L) {
  message("  Building fixtures for leagues outside the predictions pipeline: ",
          paste(.extra_leagues, collapse = ", "))
  .extra_dir <- file.path(tempdir(), "12d_extra_fixtures")
  dir.create(.extra_dir, recursive = TRUE, showWarnings = FALSE)
  .extra_env <- new.env(parent = globalenv())
  assign("cache_dir", .extra_dir, envir = .extra_env)
  assign("leagues", .extra_leagues, envir = .extra_env)
  assign("seasons", NULL, envir = .extra_env)
  assign("min_season", elo_extra_min_season, envir = .extra_env)
  .extra_fr <- tryCatch({
    source("data-raw/match-predictions-opta/01_build_fixture_results.R", local = .extra_env)
    data.table::as.data.table(readRDS(file.path(.extra_dir, "01_fixture_results.rds")))
  }, error = function(e) {
    .note_degraded(paste0("extra-league fixture build FAILED, so ",
                          paste(.extra_leagues, collapse = ", "),
                          " drop out of team_strength: ", conditionMessage(e)))
    NULL
  })
  rm(.extra_env); invisible(gc(verbose = FALSE))
  if (!is.null(.extra_fr)) {
    .extra_fr <- .extra_fr[league %in% .extra_leagues]
    # Step 01 skips a league or season that fails to load and still saves, so
    # check requested against produced, and show each league's depth: a league
    # with one season of history would get a thin Elo and still be shifted.
    .missing <- setdiff(.extra_leagues, unique(.extra_fr$league))
    if (length(.missing) > 0L) {
      .note_degraded(paste0("extra leagues requested but no fixtures built, so they drop out of ",
                            "team_strength: ", paste(.missing, collapse = ", ")))
    }
    .depth <- .extra_fr[, .(played = sum(match_status == "Played"),
                            first = min(match_date), last = max(match_date)), by = league]
    data.table::setorder(.depth, league)
    message("  Extra-league fixtures (played, first, last): ",
            paste(sprintf("%s %d %s..%s", .depth$league, .depth$played,
                          as.Date(.depth$first), as.Date(.depth$last)), collapse = "; "))
    fixture_results <- data.table::rbindlist(list(fixture_results, .extra_fr),
                                             use.names = TRUE, fill = TRUE)
  }
}

team_league <- .classify_team_leagues(fixture_results, domestic_codes, cup_codes)
if (nrow(team_league) == 0L) {
  stop("domestic_team_strength: 0 teams matched domestic_codes/cup_codes in ",
       "01_fixture_results.rds -- check the league-code scope.", call. = FALSE)
}
message(sprintf("  Team scope: %d teams (%d domestic-league, %d cup-only)",
                nrow(team_league), sum(team_league$is_domestic_league),
                sum(!team_league$is_domestic_league)))

# 3b. Elo: re-derive final_elos ----
# compute_match_elos()'s `final_elos` (post-iteration team state) is exactly
# what step 3 (03_team_rolling_features.R) computes internally to look up
# upcoming-fixture Elo, but it is never persisted -- step 3 keeps only the
# per-match PRE-match features it derives from it. A relegated team's frozen
# final Elo needs the vector itself, so this duplicates step 3's call. K=20 /
# home_advantage=88 / initial_elo=1500 are step 3's own local constants
# (03_team_rolling_features.R:17-19, "ELO_K"/"ELO_HOME_ADV"/"ELO_INITIAL") --
# not package constants, so this MUST be kept in sync by hand if those change.
# k_table/cross_conf_mult/conf_priors ARE package constants (R/elo_calibration.R)
# and stay in sync automatically.
played <- fixture_results[match_status == "Played"]
played <- played[order(match_date)]
elo_result <- compute_match_elos(
  played,
  k = 20, home_advantage = 88, initial_elo = 1500,
  k_table = ELO_MATCH_TYPE_K,
  cross_conf_mult = ELO_CROSS_CONF_MULT,
  conf_priors = ELO_CONFEDERATION_PRIORS,
  use_venue_factor = TRUE
)
final_elos <- elo_result$final_elos

elo_dt <- .seed_missing_elo(final_elos, team_league, fixture_results,
                            id_rename_map = elo_result$id_rename_map)
n_seeded <- sum(elo_dt$elo_seeded)
if (n_seeded > 0L) {
  message(sprintf("  Elo: %d/%d teams seeded (no tracked history): %s",
                  n_seeded, nrow(elo_dt),
                  paste(elo_dt$team[elo_dt$elo_seeded], collapse = ", ")))
}

# Join on (team, team_id), not name alone. .classify_team_leagues() no longer
# guarantees one row per NAME -- two real clubs sharing one are kept as two
# rows (panna#206) -- so a name-only key cross-joins them, duplicating rows
# AND pairing each with the wrong partner's Elo. The tripwire is the point:
# no existing guard in .validate_domestic_strength() asserts row count, so a
# silent duplication would reach team_strength.parquet unnoticed.
.n_tl <- nrow(team_league)
team_league <- merge(team_league, elo_dt, by = c("team", "team_id"))
stopifnot("Elo merge changed team_league row count (name/id join key drift)" =
            nrow(team_league) == .n_tl)

# 4. Squad ratings + team strength (mirrors 12_export_wc2026_blog.R section 5
#    exactly, minus the WC-only announced-squad step -- built directly from
#    opta_lineups via build_team_expected_minutes(international_only=FALSE),
#    per the panna#193 brief) ----

lineups_path <- file.path(opta_data_dir(), "opta_lineups.parquet")
if (!file.exists(lineups_path)) {
  stop("opta_lineups.parquet not found at ", lineups_path, call. = FALSE)
}
lu_all <- as.data.table(read_parquet(
  lineups_path,
  col_select = c("team_id", "team_name", "match_id", "match_date", "player_id",
                "player_name", "position", "is_starter", "minutes_played",
                "competition")))
tryCatch(arrow::default_memory_pool()$ReleaseUnused(), error = function(e) NULL)
data.table::setkey(lu_all, team_id)
lu_known_ids <- unique(lu_all$team_id)
lu_known_teams <- unique(lu_all$team_name)

cp_path <- file.path(opta_data_dir(), "career_panna.parquet")
if (!file.exists(cp_path)) {
  stop("career_panna.parquet not found at ", cp_path, " -- domestic Tiento needs ",
       "the same career-trait panna the blog publishes elsewhere.", call. = FALSE)
}
cp_raw <- as.data.table(read_parquet(cp_path))
.assert_career_panna_sign_convention(cp_raw, "12d_export_domestic_team_strength.R")
sq_panna <- cp_raw[, .(player_id, panna, offense = panna_offense, defense = panna_defense)]

if (!exists("skills_cache_dir")) skills_cache_dir <- file.path("data-raw", "cache-skills")
if (!exists("opta_cache_dir")) opta_cache_dir <- file.path("data-raw", "cache-opta")
sq_skill_path <- file.path(skills_cache_dir, "06_seasonal_ratings.rds")
sq_raw_path   <- file.path(opta_cache_dir, "07_seasonal_ratings.rds")
sq_seasonal <- if (file.exists(sq_skill_path)) {
  readRDS(sq_skill_path)
} else if (file.exists(sq_raw_path)) {
  readRDS(sq_raw_path)
} else {
  NULL
}
sq_psr <- if (!is.null(sq_seasonal) && !is.null(sq_seasonal$seasonal_psr) &&
              nrow(sq_seasonal$seasonal_psr) > 0) {
  p <- as.data.table(sq_seasonal$seasonal_psr)
  data.table::setorder(p, player_id, -season_end_year)
  unique(p, by = "player_id")[, .(player_id, psr)]
} else NULL

sq_epr <- {
  ep <- file.path(opta_data_dir(), "opta_epr_weekly.parquet")
  if (file.exists(ep)) .load_latest_epr_per_player(ep) else NULL
}

sq_spmr <- {
  sp <- file.path(opta_data_dir(), "career_spm.parquet")
  if (file.exists(sp)) {
    x <- as.data.table(read_parquet(sp))
    .assert_spmr_sign_convention(x)
    x[, .(player_id, spmr)]
  } else NULL
}

.wsum <- function(x, w) sum(w * data.table::fifelse(is.na(x), 0, x))
.wcov <- function(x, w) {
  sw <- sum(w, na.rm = TRUE)
  if (is.na(sw) || sw <= 0) 0 else sum(w[!is.na(x)], na.rm = TRUE) / sw
}

teams <- team_league$team
team_ids <- team_league$team_id
# Two DIFFERENT conditions land in a name-join fallback, and 01_fixture_results.R
# (section 6b) already names the second one as worth a loud warning on its own:
# a fixture team_id absent from opta_lineups' team_id set is "the silent
# split-identity risk" -- a promoted team that hasn't played yet, about to
# start producing a lineup variant once it does. Conflating it with "this team
# simply has no team_id" would bury exactly the signal step 01 already flags.
no_id <- character(0)          # tid is NA/empty -- no id on the fixture side at all
unresolved_id <- character(0)  # tid is present but absent from opta_lineups' ids
agg_rows <- vector("list", length(teams))
for (i in seq_along(teams)) {
  tm  <- teams[i]
  tid <- team_ids[i]
  has_id <- !is.na(tid) && nzchar(tid)
  if (has_id && tid %in% lu_known_ids) {
    lu_team <- lu_all[.(tid)]
  } else if (has_id) {
    # tid EXISTS but is not among opta_lineups' ids -- 01_fixture_results.R
    # names this "the silent split-identity risk" and warns loudly on it for
    # a reason: falling back to a name join here can silently match a
    # DIFFERENT real club that happens to share this name, because only ONE
    # id is present in that slice -- the structural >1-team_id guard below
    # cannot see a single-id wrong match. Do NOT attempt the name join; treat
    # this exactly like "no lineups for this club" (empty squad), which the
    # min-squad guard is built to catch and refuse to publish.
    lu_team <- lu_all[0L]
    unresolved_id <- c(unresolved_id, tm)
  } else {
    # No id at all: the name join is the only option, and it is the
    # documented, intentional degrade path -- but still SAY SO.
    lu_team <- if (tm %in% lu_known_teams) lu_all[team_name == tm] else lu_all[0L]
    no_id <- c(no_id, tm)
  }
  # Structural, not a magic threshold: one row of this export is one club, so
  # its lineup slice must contain exactly one team_id. A size ceiling would
  # have to guess where a real squad ends and a merged one begins; this cannot
  # be fooled by a merge that happens to look plausible.
  if (nrow(lu_team) > 0L && data.table::uniqueN(lu_team$team_id) > 1L) {
    stop(sprintf(paste("domestic_team_strength: squad slice for %s covers %d distinct",
                       "team_id(s) (%s) -- distinct clubs sharing a name have been",
                       "merged into one squad. Refusing to publish."),
                 tm, data.table::uniqueN(lu_team$team_id),
                 paste(utils::head(unique(lu_team$team_id), 4L), collapse = ", ")),
         call. = FALSE)
  }
  # The NAME to filter on comes from the lineups slice, not from the fixture
  # side. build_team_expected_minutes() does `lineups[team_name == team]`
  # internally, and the two sources spell clubs differently -- fixtures say
  # "Le Mans FC" and "SV 07 Elversberg" where lineups say "Le Mans" and
  # "Elversberg". Passing the fixture spelling emptied both squads to 0
  # players, which is what the min-squad guard caught on the 2026-08-23 run.
  em_team <- if (nrow(lu_team) > 0L) lu_team$team_name[1L] else tm
  # lookback_days = 1095L, NOT the 730L library default. announced_squads.R
  # passes 1095 at both of its build_team_expected_minutes() call sites, so
  # taking the default here would have quietly made domestic Tiento mean
  # something different from WC Tiento -- which is the one thing this step is
  # not allowed to do. Caught in review; the header claimed parity the code did
  # not have. Practical effect is on which fringe players clear the evidence
  # bar, which matters most for exactly the thin-history clubs this step
  # handles specially.
  em <- panna::build_team_expected_minutes(
    team = em_team, lineups = lu_team, as_of = as_of_domestic,
    international_only = FALSE, lookback_days = 1095L
  )
  if (is.null(em) || nrow(em) == 0L || !"player_id" %in% names(em)) {
    agg_rows[[i]] <- data.table::data.table(
      team = tm, team_id = tid, panna = NA_real_, offense = NA_real_,
      defense = NA_real_, epr = NA_real_, psr = NA_real_, spmr = NA_real_,
      squad_n = 0L, n_rated = 0L, rating_coverage = 0,
      cov_panna = 0, cov_offense = 0, cov_defense = 0,
      cov_epr = 0, cov_psr = 0, cov_spmr = 0)
    next
  }
  em <- data.table::as.data.table(em)
  em <- merge(em[, .(player_id, expected_minutes_norm)], sq_panna, by = "player_id", all.x = TRUE)
  if (!is.null(sq_psr)) em <- merge(em, sq_psr, by = "player_id", all.x = TRUE)
  if (!is.null(sq_epr)) em <- merge(em, sq_epr, by = "player_id", all.x = TRUE)
  if (!is.null(sq_spmr)) em <- merge(em, sq_spmr, by = "player_id", all.x = TRUE)
  for (col in c("panna", "offense", "defense", "epr", "psr", "spmr"))
    if (!col %in% names(em)) em[[col]] <- NA_real_

  w <- em$expected_minutes_norm / 90
  cov_p <- .wcov(em$panna, w)
  agg_rows[[i]] <- data.table::data.table(
    team = tm,
    team_id = tid,
    panna   = .wsum(em$panna,   w),
    offense = .wsum(em$offense, w),
    defense = .wsum(em$defense, w),
    epr     = .wsum(em$epr,     w),
    psr     = .wsum(em$psr,     w),
    spmr    = .wsum(em$spmr,    w),
    squad_n = nrow(em),
    n_rated = sum(!is.na(em$panna)),
    rating_coverage = cov_p,
    cov_panna   = cov_p,
    cov_offense = .wcov(em$offense, w),
    cov_defense = .wcov(em$defense, w),
    cov_epr     = .wcov(em$epr,     w),
    cov_psr     = .wcov(em$psr,     w),
    cov_spmr    = .wcov(em$spmr,    w)
  )
}
agg <- data.table::rbindlist(agg_rows)

n_fallback <- length(no_id) + length(unresolved_id)
message(sprintf("  Squad join: %d/%d team(s) resolved by team_id",
                length(teams) - n_fallback, length(teams)))
if (length(no_id) > 0L) {
  message(sprintf(paste("  NOTE: %d team(s) have no team_id at all and fell back to the",
                        "NAME join -- these are the only rows where distinct clubs",
                        "sharing a name could still merge: %s"),
                  length(no_id), paste(no_id, collapse = ", ")))
}
if (length(unresolved_id) > 0L) {
  message(sprintf(paste("  WARNING: %d team(s) have a team_id that does NOT appear in",
                        "opta_lineups.parquet -- treated as having no lineups (squad_n=0)",
                        "rather than risking a name-join match against a different club.",
                        "This is 01_fixture_results.R's 'silent split-identity risk' (a",
                        "team_id namespace drift between fixtures and lineups, not a",
                        "missing id) -- expect the min-squad guard to abort on these unless",
                        "opta_lineups.parquet is refreshed: %s"),
                  length(unresolved_id), paste(unresolved_id, collapse = ", ")))
}

.n_tl2 <- nrow(team_league)
strength <- merge(team_league, agg, by = c("team", "team_id"), all.x = TRUE)
stopifnot("squad merge changed row count (name/id join key drift)" =
            nrow(strength) == .n_tl2)

# 4b. League-level Elo anchor (panna#280) ----
# Fit on the domestic leagues the pipeline models; the extra leagues are
# exactly the ones whose level results alone cannot pin down.
strength <- .anchor_league_elo(
  strength, anchor_leagues = elo_anchor_leagues,
  fit_leagues = setdiff(unique(strength$league[strength$is_domestic_league]), elo_extra_leagues),
  on_missing = .note_degraded)
message("  Leagues in team_strength: ",
        paste(sort(unique(strength$league[strength$is_domestic_league])), collapse = ", "),
        " + cups: ", paste(sort(unique(strength$league[!strength$is_domestic_league])), collapse = ", "))

# 4c. Fill unrated squad share from Elo over high-coverage clubs (panna#503) ----
# Runs after .anchor_league_elo() so Elo is on its final anchored scale.
# Fully rated clubs (cov == 1) are untouched bit-for-bit.
strength <- .fill_unrated_squad_metrics(strength)

for (m in c("panna", "offense", "defense", "epr", "psr", "spmr", "elo",
            "elo_league_shift", "rating_coverage")) {
  strength[[m]] <- round(strength[[m]], 4)
}
# Published convention: defence positive = good. Since 2026-09-03 this is
# ALSO the internal convention (career_panna.parquet's panna_defense comes
# from extract_xrapm_ratings(), which negates at extraction time), so no
# export-boundary flip happens here any more.

strength <- .compute_tiento(strength, TIENTO_WEIGHTS)

.validate_domestic_strength(strength)

# 5. Stamp build_id, order columns, write ----

.build_id_val <- .vb_generation_stamp()
strength[, build_id := .build_id_val]

# Explicit column selection (not a blind setcolorder pass-through) so an
# internal-only field (cur_sey, used only to pick the relegated cohort) never
# leaks into the published schema by accident. seed_method is kept -- it is
# the "why" behind elo_seeded and cheap forensic value for a wrong-looking
# seed on the blog side.
strength <- strength[, .(
  team, league, panna, offense, defense, epr, psr, spmr, elo,
  tiento, rank_tiento, squad_n, n_rated, rating_coverage, elo_seeded,
  seed_method, elo_league_shift, is_domestic_league, build_id)]
data.table::setorder(strength, -tiento)

out_path <- file.path(cache_dir, "team_strength.parquet")
write_parquet(strength, out_path, compression = "snappy")
csv_path <- sub("\\.parquet$", ".csv", out_path)
write.csv(strength, csv_path, row.names = FALSE)
message(sprintf("  team_strength.parquet: %d teams (build_id=%s)", nrow(strength), .build_id_val))

# 6. Register for step-13 publish (registers ONLY at the very end, after every
#    write above has succeeded -- deliberately, same reasoning as step 12: a
#    mid-step failure must register nothing rather than a half-written file) ----

if (exists("publish_files", envir = .GlobalEnv)) {
  publish_files$blog_latest <<- c(publish_files$blog_latest, out_path, csv_path)
  message("  Registered team_strength.parquet (+ CSV) for blog-latest publish (step 13).")
} else {
  message("  (standalone run -- not registered for step-13 publish)")
}

message("\n=== Domestic + cup team strength export complete ===")

}  # end DOMESTIC_TEAM_STRENGTH_SOURCE_ONLY guard
