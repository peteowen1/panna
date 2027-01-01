# 03_team_rolling_features.R
# Compute rolling form features, Elo ratings, and rest days per team
#
# All rolling features are strictly lagged (no future data leakage).
# Uses data.table frollmean + shift for efficient rolling calculations.

# 1. Setup ----

library(dplyr)
devtools::load_all()

# 2. Configuration ----

if (!exists("cache_dir")) cache_dir <- file.path("data-raw", "cache-predictions-opta")
output_path <- file.path(cache_dir, "03_rolling_features.rds")

ELO_K <- 20                    # fallback for any league NOT in ELO_MATCH_TYPE_K
ELO_HOME_ADV <- 88             # v6 optimized (was 65 pre-2026-05-29; package constant in R/elo_calibration.R)
ELO_INITIAL <- 1500            # fallback when a team has no confederation in conf_priors
ROLLING_WINDOWS <- c(5L, 10L, 20L)

# 3. Check Cache ----

# NOTE (review R060/R068/R076): there is deliberately NO cache-hit early exit here.
# A top-level return() inside a source()d script does not stop the script, so the
# old "Cache exists - loading" branch only logged and then rebuilt anyway. Making it
# work would serve a stale rolling-features table: the key is file existence only, so it ignores new matches.
# Always rebuild; clear_cache_files()/force_rebuild_from only governs downstream files.

# 4. Load Data ----

message("\n=== Computing Rolling Features ===\n")

fixture_results <- readRDS(file.path(cache_dir, "01_fixture_results.rds"))
played <- fixture_results[fixture_results$match_status == "Played", ]
played <- played[order(played$match_date), ]

message(sprintf("  %d played matches to process", nrow(played)))

# 5. Compute Elo Ratings ----

message("\n  Computing Elo ratings...")

elo_result <- compute_match_elos(
  played,
  k = ELO_K,
  home_advantage = ELO_HOME_ADV,
  initial_elo = ELO_INITIAL,
  # v6 OPTIMIZED 2026-05-29 (DEoptim, 3-fold CV, 3-way logloss + Davidson
  # draw + venue factor) on the expanded intl corpus (WC 2022 Qatar +
  # AFCON 2023 + many historical WCQ cycles for AFC/CAF/CONMEBOL).
  # Best CV-mean logloss = 0.9782, -3.49% vs v4 seed. Decay halflife
  # converged to ~7000d (effectively off; the expanded recent-data
  # set carries enough signal without explicit weighting).
  #
  # Major changes vs v3/v4:
  #   - K_wc dropped from 94 to 44 (better prior reduces per-match swing)
  #   - K_continental dropped from 110 to 50
  #   - K_qualifier raised from 25 to 59 (more qualifier data = more signal)
  #   - K_friendly raised from 5 to 15
  #   - cross_conf_mult raised from 1.5 to 2.49 (rare but high-info matches)
  #   - home_advantage raised from 65 to 88
  #   - conf priors switched from parametric spread to per-conf deltas
  #   - use_venue_factor=TRUE (was FALSE) — neutral tournament matches now
  #     correctly get 0 home advantage instead of arbitrary +HA to whichever
  #     team Opta listed as "home"
  k_table          = ELO_MATCH_TYPE_K,
  cross_conf_mult  = ELO_CROSS_CONF_MULT,
  conf_priors      = ELO_CONFEDERATION_PRIORS,
  use_venue_factor = TRUE
)
elo_features <- elo_result$per_match
final_elos <- elo_result$final_elos

# Report range with na.rm so a handful of NA-team rows (which compute_match_elos
# correctly returns as NA pre-match Elo) don't make the whole range read NA.
# Also report NA count explicitly — a non-trivial count means upstream
# scraper gaps that should be reported, not silently filtered.
n_na <- sum(is.na(elo_features$home_elo))
message(sprintf("  Elo pre-match range: %.0f to %.0f (across %d matches; %d NA from missing-team rows)",
                min(elo_features$home_elo, na.rm = TRUE),
                max(elo_features$home_elo, na.rm = TRUE),
                nrow(elo_features), n_na))
message(sprintf("  Final-state Elo range across %d teams: %.0f to %.0f",
                length(final_elos),
                min(final_elos, na.rm = TRUE),
                max(final_elos, na.rm = TRUE)))

# 6. Compute Rolling Features ----

message("  Computing rolling team features...")

# Save un-imputed xG copy for joint Poisson team strength (falls back to goals
# where xG is missing rather than imputing league-average xG).
played_for_joint <- played

# Fill missing xG with the league's average xG (less noisy than actual goals),
# taken over matches played BEFORE the row's date only. The all-seasons mean
# used until 2026-10 let later seasons' xG into earlier rows' rolling form
# (HONEST-PREDICTIONS-PLAN.md section 2). A league with no earlier xG falls back
# to the earlier mean over all leagues; a row with no earlier xG anywhere stays
# NA, and step 04 imputes its rolling features from train rows.
prior_xg_mean <- function(xg, group, date) {
  d <- data.table::data.table(xg = xg, g = group, date = date)
  by_day <- d[, .(s = sum(xg, na.rm = TRUE), n = sum(!is.na(xg))), by = .(g, date)]
  data.table::setorder(by_day, g, date)
  by_day[, `:=`(prior_s = cumsum(s) - s, prior_n = cumsum(n) - n), by = g]
  by_day[, prior_mean := data.table::fifelse(prior_n > 0, prior_s / prior_n, NA_real_)]
  by_day[d, on = .(g, date), prior_mean]
}
xg_fill_date <- as.Date(substr(as.character(played$match_date), 1, 10))
for (side in c("home_xg", "away_xg")) {
  fill <- prior_xg_mean(played[[side]], played$league, xg_fill_date)
  fill_all <- prior_xg_mean(played[[side]], rep("all", nrow(played)), xg_fill_date)
  fill[is.na(fill)] <- fill_all[is.na(fill)]
  na_idx <- is.na(played[[side]])
  played[[side]][na_idx] <- fill[na_idx]
  message(sprintf("  %s: %d missing values filled from earlier matches; %d left NA (no earlier xG)",
                  side, sum(na_idx & !is.na(fill)), sum(na_idx & is.na(fill))))
}

# R033: form is keyed by team name, and Opta reuses names across clubs
# ("Liverpool" is 3 clubs). Give each colliding club its own name for the form
# features only, from ONE map built on all fixtures so training rows and the
# upcoming carry-forward agree. The Elo lookup below keeps the raw names and
# step 02's own id_rename_map. No collisions in the current league set
# (869 names = 869 ids, 2026-10-13), so today this is a no-op.
.form_map <- attr(.disambiguate_collided_team_names(fixture_results), "id_rename_map")
.form_names <- function(d) {
  if (length(.form_map) == 0) return(d)
  for (s in c("home", "away")) {
    id <- d[[paste0(s, "_team_id")]]
    hit <- !is.na(id) & id %in% names(.form_map)
    d[[paste0(s, "_team")]][hit] <- unname(.form_map[id[hit]])
  }
  d
}
if (length(.form_map) > 0) message(sprintf("  Form: %d club(s) renamed apart from a same-name club", length(.form_map)))

rolling_team <- compute_team_rolling_features(.form_names(played), windows = ROLLING_WINDOWS)

message(sprintf("  Rolling features: %d matches, %d columns",
                nrow(rolling_team), ncol(rolling_team) - 1))

# 6b. Compute Joint Opponent-Adjusted Team Strength (B_M0 clean penalty target) ----
# Strictly causal monthly walk-forward Poisson Ridge (halflife=365d, lam=10).
# Base B_M0 validated on 2024-2026 top-10 European OOS (-0.00218 PNLL /
# -0.00203 1X2 LL on top of all 248 existing features, p < 0.0001). Clean
# penalty target (0.70*npxG + 0.30*npG + 0.50*(PENALTY_XG*pens)) adds a further
# -0.000242 Euro-10 1X2 LL (p = 0.0037) / -0.000123 PNLL with 0 extra params
# by removing binary penalty-conversion noise while retaining half-weighted
# penalty-winning/conceding signal. Column names (home_joint_*, away_joint_*,
# joint_*_diff) are mirror_match_rows()-safe.
#
# Enrich played_for_joint ONLY (dropped immediately below; never persisted to
# 01/03/04 caches) with non-penalty xG, penalties taken, and penalty goals:
#   1. Primary: opta_xmetrics_bymatch.parquet (panna's own xG model; already
#      excludes penalty-shootout kicks and own goals).
#   2. Fallback: opta_shot_events.parquet (minute <= 120, excluding shootout-like
#      >= 4 pen team-matches) when xmetrics_bymatch is absent.
#   3. Graceful no-op when neither file is on disk (falls back to 0.70*xG + 0.30*G).
message("  Computing walk-forward joint Poisson team strength...")
played_for_joint <- local({
  pj <- played_for_joint
  has_pen_cols <- all(c("home_npxg", "away_npxg", "home_pens", "away_pens",
                        "home_pen_goals", "away_pen_goals") %in% names(pj))
  if (!has_pen_cols &&
      all(c("home_team_id", "away_team_id") %in% names(pj)) &&
      requireNamespace("arrow", quietly = TRUE)) {
    opta_dir <- tryCatch(opta_data_dir(), error = function(e) NULL)
    xmb_path <- if (!is.null(opta_dir)) file.path(opta_dir, "opta_xmetrics_bymatch.parquet") else ""
    se_path  <- if (!is.null(opta_dir)) file.path(opta_dir, "opta_shot_events.parquet") else ""
    pen_agg <- NULL
    pen_src <- NULL

    if (nzchar(xmb_path) && file.exists(xmb_path)) {
      pen_agg <- tryCatch({
        xmb <- data.table::as.data.table(arrow::read_parquet(
          xmb_path,
          col_select = c("match_id", "team_id", "xg", "npxg", "penalty_goals")
        ))
        agg <- xmb[!is.na(team_id), .(
          npxg      = sum(npxg, na.rm = TRUE),
          pen_goals = as.numeric(sum(penalty_goals, na.rm = TRUE)),
          pen_xg    = sum(pmax(xg - npxg, 0), na.rm = TRUE)
        ), by = .(match_id, team_id)]
        agg[, pens := pmax(round(pen_xg / PENALTY_XG), pen_goals)]
        agg[, pen_xg := NULL]
        rm(xmb)
        tryCatch(arrow::default_memory_pool()$ReleaseUnused(), error = function(e) NULL)
        agg
      }, error = function(e) {
        message(sprintf("  NOTE: clean penalty target skipped opta_xmetrics_bymatch.parquet (%s)",
                        conditionMessage(e)))
        NULL
      })
      if (!is.null(pen_agg)) pen_src <- "opta_xmetrics_bymatch.parquet"
    }

    if (is.null(pen_agg) && nzchar(se_path) && file.exists(se_path)) {
      pen_agg <- tryCatch({
        se <- data.table::as.data.table(arrow::read_parquet(
          se_path,
          col_select = c("match_id", "team_id", "situation", "is_goal", "xg", "minute")
        ))
        se <- se[!is.na(team_id) & (is.na(minute) | minute <= 120)]
        agg <- se[, .(
          npxg      = sum(data.table::fifelse(situation != "Penalty" & !is.na(xg), xg, 0)),
          pens      = as.numeric(sum(situation == "Penalty", na.rm = TRUE)),
          pen_goals = as.numeric(sum(situation == "Penalty" & !is.na(is_goal) & is_goal, na.rm = TRUE))
        ), by = .(match_id, team_id)]
        # Guard against 90' cup shootouts lacking period_id in shot_events
        bad_mids <- unique(agg[pens >= 4, match_id])
        if (length(bad_mids) > 0L) agg <- agg[!(match_id %chin% bad_mids)]
        rm(se)
        tryCatch(arrow::default_memory_pool()$ReleaseUnused(), error = function(e) NULL)
        agg
      }, error = function(e) {
        message(sprintf("  NOTE: clean penalty target skipped opta_shot_events.parquet (%s)",
                        conditionMessage(e)))
        NULL
      })
      if (!is.null(pen_agg)) pen_src <- "opta_shot_events.parquet"
    }

    if (!is.null(pen_agg) && nrow(pen_agg) > 0L) {
      k_agg <- paste(pen_agg$match_id, pen_agg$team_id)
      ih <- match(paste(pj$match_id, pj$home_team_id), k_agg)
      ia <- match(paste(pj$match_id, pj$away_team_id), k_agg)

      pj$home_npxg      <- pen_agg$npxg[ih]
      pj$away_npxg      <- pen_agg$npxg[ia]
      pj$home_pens      <- pen_agg$pens[ih]
      pj$away_pens      <- pen_agg$pens[ia]
      pj$home_pen_goals <- pen_agg$pen_goals[ih]
      pj$away_pen_goals <- pen_agg$pen_goals[ia]

      if (identical(pen_src, "opta_shot_events.parquet")) {
        has_any <- !is.na(ih) | !is.na(ia)
        for (col in c("home_npxg", "away_npxg", "home_pens", "away_pens",
                      "home_pen_goals", "away_pen_goals")) {
          pj[[col]][has_any & is.na(pj[[col]])] <- 0
        }
      }

      n_clean <- sum(!is.na(pj$home_npxg) & !is.na(pj$away_npxg) &
                     !is.na(pj$home_pens) & !is.na(pj$away_pens))
      message(sprintf("  Clean penalty target inputs (%s): %d/%d played matches (%.1f%%)",
                      pen_src, n_clean, nrow(pj), 100 * n_clean / max(nrow(pj), 1L)))
    }
  }
  pj
})
upcoming_raw <- fixture_results[fixture_results$match_status != "Played", ]
joint_res <- compute_walkforward_team_strength(
  played   = .form_names(played_for_joint),
  upcoming = if (nrow(upcoming_raw) > 0L) .form_names(upcoming_raw) else NULL,
  step_days = 30L,
  min_train_matches = 200L,
  target = "blend",
  xg_weight = 0.70,
  pen_weight = 0.50,
  pen_xg = PENALTY_XG,
  halflife_days = 365,
  lambda_team = 10.0,
  verbose = TRUE
)
joint_played <- joint_res$per_match
joint_upcoming <- joint_res$upcoming
rm(played_for_joint, upcoming_raw)

# Upcoming fixtures get each team's form AS OF ITS LAST PLAYED MATCH (review
# R069/R070): the mean of its last w played matches (NA with fewer than w,
# exactly like frollmean in compute_team_rolling_features() for training rows)
# and rest days from that match to the fixture date. The old carry-forward
# reused the pre-match values of the team's last HOME (or AWAY) match, which
# missed that match's own result and measured rest days to it. (Appending the
# fixtures to the rolling window instead fills it with result-less rows: by a
# team's 6th-11th upcoming fixture the form went NaN.)
upcoming_ids <- fixture_results$match_id[fixture_results$match_status != "Played"]
rolling_upcoming <- NULL
if (length(upcoming_ids) > 0) {
  .pl <- data.table::as.data.table(.form_names(played))
  .tm <- data.table::rbindlist(list(
    .pl[, .(match_date, team = home_team, goals_scored = home_goals, goals_conceded = away_goals,
            xg_for = home_xg, xg_against = away_xg)],
    .pl[, .(match_date, team = away_team, goals_scored = away_goals, goals_conceded = home_goals,
            xg_for = away_xg, xg_against = home_xg)]))
  .tm <- .tm[order(match_date)]
  .tm[, `:=`(points = data.table::fifelse(goals_scored > goals_conceded, 3L,
                        data.table::fifelse(goals_scored == goals_conceded, 1L, 0L)),
             win = as.integer(goals_scored > goals_conceded),
             clean_sheet = as.integer(goals_conceded == 0),
             npxgd = xg_for - xg_against)]
  .metrics <- c("goals_scored", "goals_conceded", "xg_for", "xg_against",
                "points", "win", "clean_sheet", "npxgd")
  .last_w <- function(x, w) if (length(x) < w) NA_real_ else mean(utils::tail(x, w), na.rm = TRUE)
  .state <- .tm[, c(list(last_date = match_date[.N]),
                    unlist(lapply(ROLLING_WINDOWS, function(w)
                      stats::setNames(lapply(.SD, .last_w, w = w),
                                      sprintf("%s_last_%d", .metrics, w))), recursive = FALSE)),
                by = team, .SDcols = .metrics]
  .fx <- data.table::as.data.table(.form_names(fixture_results))[match_id %in% upcoming_ids,
                                                    .(match_id, match_date, home_team, away_team)]
  .feat <- setdiff(names(.state), c("team", "last_date"))
  .side <- function(side) {
    st <- data.table::copy(.state)
    data.table::setnames(st, c("team", .feat), c(paste0(side, "_team"), paste0(side, "_", .feat)))
    out <- st[.fx, on = paste0(side, "_team")]
    out[, (paste0(side, "_days_since_last")) := as.numeric(difftime(match_date, last_date, units = "days"))]
    out[, c("match_id", paste0(side, "_", .feat), paste0(side, "_days_since_last")), with = FALSE]
  }
  ru <- .side("home")[.side("away"), on = "match_id"]
  for (w in ROLLING_WINDOWS) {
    for (m in c("goals_scored", "xg_for", "points", "npxgd")) {
      ru[, (sprintf("diff_%s_last_%d", m, w)) :=
           get(sprintf("home_%s_last_%d", m, w)) - get(sprintf("away_%s_last_%d", m, w))]
    }
  }
  ru[, rest_diff := home_days_since_last - away_days_since_last]
  rolling_upcoming <- as.data.frame(ru)
  rm(.pl, .tm, .state, .fx)
}

# 7. Combine ----

rolling_features <- merge(elo_features, rolling_team, by = "match_id", all.x = TRUE)
rolling_features <- merge(rolling_features, joint_played, by = "match_id", all.x = TRUE)

# 8. Add Elo for Upcoming Fixtures ----

upcoming <- fixture_results[fixture_results$match_status != "Played", ]
if (nrow(upcoming) > 0) {
  message(sprintf("\n  Looking up Elo for %d upcoming fixtures...", nrow(upcoming)))

  # Use compute_match_elos's final-state vector directly — previously this
  # block re-iterated all played matches without the NA guards in
  # compute_match_elos, which is what caused the 2026-05-28 NA cascade
  # (NA team_name in a friendly poisoned the elos[NA] entry, which then
  # cascaded to every team that played a poisoned opponent — France,
  # Germany, Brazil etc. all ended up with NA Elo, then 0 via step 04
  # NA-fill).
  #
  # For a team not in final_elos (debutant with NO matches anywhere in
  # the dataset), the Elo lookup returns NA — we surface that as NA
  # rather than silently fall back to ELO_INITIAL = 1500, because "no
  # data" should be visibly different from "average team". The step 03
  # assertion below counts how many WC2026 teams couldn't be resolved;
  # if it's anything > a small handful, that's a data-quality signal
  # worth investigating, not silently smoothing over.
  # id_rename_map (panna#204-sibling fix): non-empty only when a real
  # team-name collision was found (e.g. Arsenal EPL vs Arsenal Argentina) --
  # final_elos then carries the disambiguated name for every identity but
  # the most-established one, so a plain-name lookup here must resolve
  # through the same map before searching final_elos.
  id_rename_map <- elo_result$id_rename_map
  lookup_elo <- function(team_name, team_id) {
    if (length(id_rename_map) > 0 && !is.na(team_id) && nzchar(team_id) &&
        team_id %in% names(id_rename_map)) {
      team_name <- id_rename_map[[team_id]]
    }
    if (is.na(team_name) || !(team_name %in% names(final_elos))) {
      return(NA_real_)
    }
    unname(final_elos[team_name])
  }
  fixture_elos <- data.frame(
    match_id = upcoming$match_id,
    home_elo = mapply(lookup_elo, upcoming$home_team, upcoming$home_team_id),
    away_elo = mapply(lookup_elo, upcoming$away_team, upcoming$away_team_id),
    stringsAsFactors = FALSE
  )
  fixture_elos$elo_diff <- fixture_elos$home_elo - fixture_elos$away_elo

  n_unresolved <- sum(is.na(fixture_elos$home_elo) | is.na(fixture_elos$away_elo))
  if (n_unresolved > 0L) {
    unresolved_teams <- unique(c(
      upcoming$home_team[is.na(fixture_elos$home_elo)],
      upcoming$away_team[is.na(fixture_elos$away_elo)]
    ))
    unresolved_teams <- unresolved_teams[!is.na(unresolved_teams)]
    message(sprintf("  %d / %d upcoming fixtures have NA Elo (team not seen in played history)",
                    n_unresolved, nrow(fixture_elos)))
    if (length(unresolved_teams) > 0L) {
      message(sprintf("    unresolved teams: %s",
                      paste(unresolved_teams, collapse = ", ")))
    }
  }

  # Rolling form for fixtures: computed above (rolling_upcoming) from the same
  # lagged window as training rows, so it already carries the home_/away_
  # columns, the diff_* differentials and rest_diff.
  if (!is.null(rolling_upcoming)) {
    fixture_elos <- merge(fixture_elos, rolling_upcoming, by = "match_id", all.x = TRUE)
    n_form <- sum(!is.na(fixture_elos[["home_points_last_10"]]))
    message(sprintf("  Rolling form for %d/%d fixtures (%.0f%%)",
                    n_form, nrow(fixture_elos), 100 * n_form / nrow(fixture_elos)))
  }
  if (!is.null(joint_upcoming)) {
    fixture_elos <- merge(fixture_elos, joint_upcoming, by = "match_id", all.x = TRUE)
    n_jt <- sum(!is.na(fixture_elos[["home_joint_pred_goals"]]))
    message(sprintf("  Joint team strength for %d/%d fixtures (%.0f%%)",
                    n_jt, nrow(fixture_elos), 100 * n_jt / nrow(fixture_elos)))
  }

  # Append fixture rows to rolling_features
  rolling_features <- data.table::rbindlist(
    list(rolling_features, fixture_elos),
    use.names = TRUE, fill = TRUE
  )
}

# 9. Save ----

data.table::setDF(rolling_features)
saveRDS(rolling_features, output_path)

# 10. Summary ----

message("\n========================================")
message("Rolling features complete!")
message("========================================")
message(sprintf("Total matches: %d", nrow(rolling_features)))
message(sprintf("Features: %d columns", ncol(rolling_features)))
message(sprintf("Saved to: %s", output_path))
