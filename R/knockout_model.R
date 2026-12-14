# Full-model knockout match probabilities
# ========================================
# The group stage predicts each known fixture with the full 170-feature
# XGBoost goals + outcome models. Knockout matchups are not known until the
# bracket fills in mid-simulation, so the simulator historically compressed
# every team into a single Bradley-Terry rating.
#
# But every feature the model uses is a TEAM-LEVEL property (squad panna/PSR/
# EPR aggregates, team Elo, rolling form) -- nothing is matchup-specific except
# the home/away diffs and the venue flags. So any matchup A-vs-B can be
# assembled from the two teams' feature vectors. There are only 48*47/2 = 1128
# possible knockout matchups: we predict them ALL once with the full model and
# store a lookup table. The simulator then gets full-fidelity knockout
# probabilities at hash-lookup speed -- no BT compression.


#' @keywords internal
.ko_predict <- function(X, goals_models, outcome_result, augmented_features) {
  # KEEP THIS. It is not a lazy fallback -- it is train/serve parity. The
  # goals and outcome models are trained on zero-imputed matrices
  # (data-raw/match-predictions-opta/05_fit_goals_model.R:68 and
  # 06_fit_outcome_model.R:55,95 both do `X[is.na(X)] <- 0` before fitting),
  # so XGBoost never sees a missing value in training and has no learned
  # default direction to fall back on. Every serving path imputes the same
  # way: 07_predict_fixtures.R (X_fix, X, X_mir) and 08_evaluate_model.R:42.
  # Removing it here would make the knockout path the ONLY one feeding raw
  # NAs to models that were never trained on them. It matters: in the step-04
  # match dataset the WC rows this function predicts carry NAs across most
  # feature-shaped columns, reaching 35% for away_xg (measured 2026-08-12 on
  # cache-predictions-opta/04_*.rds). If you want native NA handling, drop the
  # imputation in 05 and 06 and retrain -- changing it on the serving side
  # alone is a bug.
  X[is.na(X)] <- 0
  d <- xgboost::xgb.DMatrix(data = X)
  hg <- stats::predict(goals_models$home$model, d)
  ag <- stats::predict(goals_models$away$model, d)
  gf <- cbind(pred_home_goals = hg, pred_away_goals = ag,
              pred_goal_diff = hg - ag, pred_total_goals = hg + ag)
  Xo <- cbind(X, gf)
  # `augmented_features` is defined as feature_cols + the four goal columns
  # (06_fit_outcome_model.R:39), and Xo carries exactly those, so this set is
  # structurally empty. A non-empty one means the goals and outcome models
  # were fitted from different vintages of feature_cols. Zero-filling the gap
  # used to hide that: predictions stayed plausible while N features silently
  # read as 0. Fail instead -- the fix is to refit, not to pad.
  miss <- setdiff(augmented_features, colnames(Xo))
  if (length(miss)) {
    cli::cli_abort(c(
      "Goals and outcome models disagree on the feature set.",
      "x" = "{length(miss)} of {length(augmented_features)} outcome-model feature{?s} absent from the goals-model matrix.",
      "i" = "Missing: {.field {utils::head(miss, 10)}}{if (length(miss) > 10) ' ...' else ''}",
      "i" = "Refit steps 05 and 06 from the same match dataset."
    ))
  }
  Xo <- Xo[, augmented_features, drop = FALSE]
  pr <- softprob_matrix(
    stats::predict(outcome_result$model$model, xgboost::xgb.DMatrix(data = Xo)),
    nrow(Xo)
  )
  list(hg = hg, ag = ag, pH = pr[, 1], pD = pr[, 2], pA = pr[, 3])
}


#' Build the full-model knockout matchup lookup
#'
#' Predicts every possible pairwise knockout matchup with the full goals +
#' outcome models, so the World Cup simulator can use full-fidelity
#' probabilities for knockout ties instead of a compressed Bradley-Terry
#' rating.
#'
#' Each matchup row is assembled from the two teams' feature vectors (extracted
#' from the WC2026 rows of the match dataset), with the home/away diff columns
#' recomputed and a host-aware \code{home_field}. Predictions are symmetrized
#' (both orientations averaged) so they do not depend on listing order.
#'
#' @param match_dataset The step-04 match dataset (has every team's WC2026
#'   feature rows).
#' @param goals_models Step-05 goals models -- with \code{$feature_cols}
#'   top-level and \code{$pooled} / \code{$international} sub-objects each
#'   holding \code{$home} / \code{$away}.
#' @param outcome_result Step-06 outcome models -- with
#'   \code{$augmented_features} top-level and \code{$pooled} /
#'   \code{$international} sub-objects each holding \code{$model}.
#' @param season WC season string used to locate the team rows.
#' @param hosts Host nations that get \code{home_field} advantage.
#' @param verbose Print progress.
#' @details World Cup matchups are international, so each matchup is predicted
#'   as a blend of the pooled and international-specialist models
#'   (\code{MATCH_INTL_BLEND_WEIGHT} on the specialist).
#'
#' @return A list:
#'   \describe{
#'     \item{probs}{data.table keyed by \code{key = "t1||t2"} (t1 < t2
#'       alphabetically) with \code{p_t1}, \code{p_draw}, \code{p_t2},
#'       \code{lambda_t1}, \code{lambda_t2}.}
#'     \item{lookup}{environment hash: \code{lookup[[key]]} ->
#'       \code{c(p_t1, p_draw, p_t2, lambda_t1, lambda_t2)} for O(1) access.}
#'     \item{team_elo}{named numeric vector of each team's pre-tournament Elo.}
#'   }
#' @family world cup simulation
#' @export
build_knockout_lookup <- function(match_dataset, goals_models, outcome_result,
                                    season = "2026 Canada-Mexico-USA",
                                    hosts = c("United States", "Canada", "Mexico"),
                                    verbose = TRUE) {
  dt <- as.data.frame(match_dataset, stringsAsFactors = FALSE)
  feature_cols       <- goals_models$feature_cols
  augmented_features <- outcome_result$augmented_features
  # WC matchups are international: blend the pooled and international models.
  gm_p <- goals_models$pooled;        om_p <- outcome_result$pooled
  gm_i <- goals_models$international;  om_i <- outcome_result$international
  if (is.null(gm_p) || is.null(gm_i) || is.null(om_p) || is.null(om_i)) {
    cli::cli_abort("build_knockout_lookup: expected $pooled and $international sub-models")
  }
  w_blend <- MATCH_INTL_BLEND_WEIGHT
  blend_ko <- function(p, i) list(
    hg = (1 - w_blend) * p$hg + w_blend * i$hg,
    ag = (1 - w_blend) * p$ag + w_blend * i$ag,
    pH = (1 - w_blend) * p$pH + w_blend * i$pH,
    pD = (1 - w_blend) * p$pD + w_blend * i$pD,
    pA = (1 - w_blend) * p$pA + w_blend * i$pA)

  wc <- dt[dt$league == "WC" & dt$season == season &
             dt$home_team != "" & dt$away_team != "", ]
  if (nrow(wc) == 0) cli::cli_abort("build_knockout_lookup: no WC rows for season {season}")
  teams <- sort(unique(c(wc$home_team, wc$away_team)))

  # Paired home_/away_ columns only (these are team properties). home_field
  # has no away_ partner -- it is a match-level feature, handled separately.
  home_cols <- grep("^home_", feature_cols, value = TRUE)
  home_cols <- home_cols[paste0("away_", sub("^home_", "", home_cols)) %in%
                           feature_cols]
  bases     <- sub("^home_", "", home_cols)

  # --- per-team feature block (base-named) -------------------------------
  # A team's home_X value equals its away_X value (both are the team's own
  # aggregate). Extract from a home row; fall back to an away row.
  # The "equals" above is an invariant, not a guarantee: we take row [1] of
  # however many rows the team has, so if a team's aggregates ever varied
  # across its own WC fixtures, this would silently pin the team to whichever
  # row happened to sort first. Check it rather than trusting the comment.
  first_row_block <- function(rows, cols, tm, side) {
    blk <- vapply(cols, function(col) as.numeric(rows[[col]][1]), numeric(1))
    if (nrow(rows) > 1L) {
      varying <- cols[vapply(cols, function(col) {
        v <- as.numeric(rows[[col]])
        length(unique(v[!is.na(v)])) > 1L
      }, logical(1))]
      if (length(varying) > 0L) {
        cli::cli_abort(c(
          "Team {.val {tm}} has differing {side} feature values across its WC rows.",
          "x" = "Varying: {.field {utils::head(varying, 8)}}{if (length(varying) > 8) ' ...' else ''}",
          "i" = "The knockout lookup assumes a team's aggregates are constant across
                 its own fixtures, so row order would decide the rating."
        ))
      }
    }
    blk
  }

  team_block <- list()
  for (tm in teams) {
    hr <- wc[wc$home_team == tm, ]
    blk <- if (nrow(hr) > 0) {
      first_row_block(hr, home_cols, tm, "home")
    } else {
      first_row_block(wc[wc$away_team == tm, ], paste0("away_", bases), tm, "away")
    }
    names(blk) <- bases
    team_block[[tm]] <- blk
  }
  team_elo <- vapply(teams, function(tm) unname(team_block[[tm]]["elo"]),
                     numeric(1))
  names(team_elo) <- teams

  # --- diff-column -> team-feature-base mapping --------------------------
  # Every *_diff / diff_* column is home_<base> - away_<base> (see the diff
  # construction in R/match_prediction.R). The `diff_*` rolling differentials
  # follow a generic rule; the `*_diff` summary differentials use an explicit
  # map. (Empirical discovery is unreliable here because internationals have
  # constant-fill rolling features, making many home-away gaps degenerate.)
  suffix_base <- c(
    panna_diff = "sum_panna",     offense_diff = "sum_offense",
    defense_diff = "sum_defense", spm_diff = "sum_spm",
    epr_diff = "sum_epr",         epr_off_diff = "sum_epr_off",
    epr_def_diff = "sum_epr_def", psr_diff = "sum_psr",
    osr_diff = "sum_osr",         dsr_diff = "sum_dsr",
    elo_diff = "elo",             rest_diff = "days_since_last",
    wpa_diff = "sum_wpa",         psv_diff = "sum_psv",
    centrality_diff = "avg_centrality",
    sk_att_diff = "sk_att_composite", sk_def_diff = "sk_def_composite",
    next_cup4_diff = "next_cup4", rest_days_diff = "rest_days",
    short_rest_diff = "short_rest", m14_diff = "m14",
    fin_luck_diff = "fin_luck",   gk_luck_diff = "gk_luck",
    promoted_diff = "promoted",   stakes_diff = "stakes",
    dead_diff = "dead",           rel_fight_diff = "rel_fight")
  diff_cols <- grep("(_diff$|^diff_)", feature_cols, value = TRUE)
  diff_base <- character(0)
  for (dcol in diff_cols) {
    # Single-bracket, NOT [[. `suffix_base` is a named character vector, so
    # suffix_base[["unmapped_diff"]] throws "subscript out of bounds" before
    # the guard below can run -- which is exactly the case the guard exists
    # for (someone adds a *_diff feature and forgets the map entry). Single
    # bracket yields NA instead, so the diagnostic actually fires.
    dbase <- if (startsWith(dcol, "diff_")) {
      sub("^diff_", "", dcol)
    } else {
      unname(suffix_base[dcol])
    }
    if (is.na(dbase) || !dbase %in% bases) {
      cli::cli_abort(c(
        "build_knockout_lookup: cannot resolve diff column {.field {dcol}}",
        "i" = "resolved base {.val {dbase}} is not a team feature",
        "i" = "Add {.field {dcol}} to the suffix_base map in R/knockout_model.R."))
    }
    diff_base[dcol] <- dbase
  }

  # --- assemble all 1128 matchup rows (t1 = alphabetically first) --------
  pairs <- t(utils::combn(teams, 2))
  np <- nrow(pairs)
  X <- matrix(0, nrow = np, ncol = length(feature_cols),
              dimnames = list(NULL, feature_cols))
  # Match-level features (league dummies, is_early_season, ...) from a real
  # WC row template; only venue + month vary per knockout matchup.
  for (cn in feature_cols) X[, cn] <- as.numeric(wc[[cn]][1])

  hf <- integer(np)
  for (i in seq_len(np)) {
    b1 <- team_block[[pairs[i, 1]]]
    b2 <- team_block[[pairs[i, 2]]]
    X[i, home_cols]              <- b1[bases]
    X[i, paste0("away_", bases)] <- b2[bases]
    for (d in diff_cols) X[i, d] <- b1[diff_base[d]] - b2[diff_base[d]]
    t1h <- pairs[i, 1] %in% hosts
    t2h <- pairs[i, 2] %in% hosts
    hf[i] <- if (t1h && !t2h) 1L else if (t2h && !t1h) -1L else 0L
  }
  if ("home_field" %in% feature_cols)       X[, "home_field"] <- hf
  if ("is_neutral_venue" %in% feature_cols) X[, "is_neutral_venue"] <- as.integer(hf == 0L)
  if ("match_month" %in% feature_cols)      X[, "match_month"] <- 7   # knockouts: July

  # --- predict both orientations, average (orientation-invariant) --------
  orig <- blend_ko(.ko_predict(X, gm_p, om_p, augmented_features),
                   .ko_predict(X, gm_i, om_i, augmented_features))
  Xm <- X
  for (bs in bases) {
    h <- paste0("home_", bs); a <- paste0("away_", bs)
    tmp <- Xm[, h]; Xm[, h] <- Xm[, a]; Xm[, a] <- tmp
  }
  for (d in diff_cols) Xm[, d] <- -Xm[, d]
  if ("home_field" %in% feature_cols) Xm[, "home_field"] <- -Xm[, "home_field"]
  mir <- blend_ko(.ko_predict(Xm, gm_p, om_p, augmented_features),
                  .ko_predict(Xm, gm_i, om_i, augmented_features))

  probs <- data.table::data.table(
    t1        = pairs[, 1],
    t2        = pairs[, 2],
    p_t1      = (orig$pH + mir$pA) / 2,
    p_draw    = (orig$pD + mir$pD) / 2,
    p_t2      = (orig$pA + mir$pH) / 2,
    lambda_t1 = (orig$hg + mir$ag) / 2,
    lambda_t2 = (orig$ag + mir$hg) / 2
  )
  probs[, key := paste(t1, t2, sep = "||")]

  # Environment hash for O(1) lookup inside the sim loop.
  lookup <- new.env(parent = emptyenv())
  for (i in seq_len(nrow(probs))) {
    lookup[[probs$key[i]]] <- c(probs$p_t1[i], probs$p_draw[i], probs$p_t2[i],
                                 probs$lambda_t1[i], probs$lambda_t2[i])
  }

  if (isTRUE(verbose)) {
    cli::cli_alert_success(
      "Knockout lookup: {np} matchups predicted with the full model ({length(feature_cols)} features)")
  }
  list(probs = probs, lookup = lookup, team_elo = team_elo)
}


#' How many WC 2026 matches are still unplayed?
#'
#' Liveness test for the World Cup pipeline branch (steps 11/12/12b/12c in
#' `run_predictions_opta.R`). Those steps simulate a tournament in progress;
#' once the final is played there is nothing to simulate and
#' [build_knockout_lookup()] aborts, because its constant-aggregates invariant
#' only holds while every WC row is an unplayed fixture carrying a single
#' as-of snapshot. Played rows carry per-match aggregates.
#'
#' Reads step 07's prediction cache rather than the step 04 match dataset:
#' same answer, ~53k x 15 instead of ~47MB, in a pipeline with a history of
#' memory cliffs (panna#128).
#'
#' @param cache_dir Predictions cache directory (holds `07_predictions.rds`).
#' @return Integer count of WC 2026 rows still marked `"fixture"` and carrying
#'   both team names, or `NA_integer_`
#'   when the cache file is absent or lacks the columns to answer. `NA` means
#'   "cannot tell" and callers should leave their configuration alone rather
#'   than treating it as zero.
#' @keywords internal
.wc2026_fixtures_remaining <- function(cache_dir) {
  preds_path <- file.path(cache_dir, "07_predictions.rds")
  if (!file.exists(preds_path)) return(NA_integer_)
  p <- readRDS(preds_path)
  need <- c("league", "season", "status", "home_team", "away_team")
  if (!all(need %in% names(p))) return(NA_integer_)
  # Blank team names are TBD placeholders -- the 32 WC2026 knockout slots
  # carry them, with status "fixture", while the bracket is unresolved
  # (01_build_fixture_results.R:753-777). They must NOT count as fixtures
  # remaining: 11_simulate_wc2026.R drops them from the set it simulates, so
  # counting them here would leave the WC steps enabled on a day step 11 has
  # nothing to run and aborts. Both sides of the gate ask the same question.
  wc <- which(p$league == WC2026_LEAGUE & p$season == WC2026_SEASON_LABEL &
                !is.na(p$home_team) & nzchar(p$home_team) &
                !is.na(p$away_team) & nzchar(p$away_team))
  # Zero WC rows is a real answer, not a gap: it is what both a finished and a
  # not-yet-scheduled tournament look like, and neither has anything to
  # simulate. But WC rows whose `status` is entirely NA is a corrupt column,
  # and `sum(na.rm = TRUE)` would report that as 0 -- i.e. as "tournament
  # over" -- disabling the WC steps with a tidy log and no symptom. Same shape
  # as every other vacuous-count bug in this repo. Say "cannot tell" instead.
  if (length(wc) > 0L && all(is.na(p$status[wc]))) return(NA_integer_)
  sum(p$status[wc] == "fixture", na.rm = TRUE)
}

#' Group letter for a WC 2026 fixture, or `NA` for a knockout tie
#'
#' A group-stage match pairs two teams from the same group, dated on or before
#' `WC2026_GROUP_STAGE_END`. A knockout tie pairs teams from different groups,
#' so the same-group test does the separating. The date window stops a
#' same-group pairing played later from being labelled.
#'
#' @param home_team,away_team Character vectors of team names.
#' @param match_date Date, or a character/POSIXct vector whose first 10
#'   characters are the UTC date (`"2026-06-11Z"`).
#' @param team_group Named character vector: team name to group letter.
#' @return Character vector, the group letter for group-stage rows and `NA`
#'   otherwise.
#' @keywords internal
.wc2026_group_label <- function(home_team, away_team, match_date, team_group) {
  home_grp <- unname(team_group[home_team])
  away_grp <- unname(team_group[away_team])
  day <- as.Date(substr(as.character(match_date), 1, 10))
  in_group <- !is.na(home_grp) & !is.na(away_grp) & home_grp == away_grp &
    !is.na(day) & day <= WC2026_GROUP_STAGE_END
  ifelse(in_group, home_grp, NA_character_)
}

