# Career-trait Panna: decay-weighted multi-season xRAPM.
# See CLAUDE_TODO_CAREER_PANNA.md. Panna is the impact TRAIT (career, recency-
# weighted) — parallel to EPR/PSR — vs season `xrapm` (one season's contribution).

#' Abort if a career_panna(_asof).parquet table isn't sign-tagged as expected
#'
#' Every reader of `panna_defense` (`02_player_ratings_to_team.R`'s career-Panna
#' override, `09_export_ratings.R`, `12d_export_domestic_team_strength.R`,
#' `12_export_wc2026_blog.R`, and any future caller) must call this right after
#' loading either file, so a file built before the `sign_convention` column
#' existed -- or a stale release asset predating the 2026-09-04 sign-convention
#' flip -- aborts loudly instead of silently reading an inverted `panna_defense`
#' (see panna#F1, 2026-09-07/11).
#'
#' @param cp The career_panna(_asof) data.frame/data.table, already loaded.
#' @param source_desc Short string naming the caller, for the error message.
#' @keywords internal
.assert_career_panna_sign_convention <- function(cp, source_desc) {
  if (!"sign_convention" %in% names(cp)) {
    cli::cli_abort(c(
      "{source_desc}: career_panna file has no {.field sign_convention} column.",
      "i" = "It predates the sign-convention tagging (panna#F1, 2026-09-11).",
      "x" = "Regenerate it with {.path data-raw/estimated-skills/09_career_panna.R} (or 09b for the as-of file)."
    ))
  }
  got <- unique(cp$sign_convention)
  if (!identical(got, CAREER_PANNA_SIGN_CONVENTION)) {
    cli::cli_abort(c(
      "{source_desc}: career_panna file is tagged {.val {got}}, expected {.val {CAREER_PANNA_SIGN_CONVENTION}}.",
      "x" = "Reading panna_defense under the wrong sign convention silently inverts it.",
      "i" = "Regenerate it with {.path data-raw/estimated-skills/09_career_panna.R} (or 09b for the as-of file)."
    ))
  }
  invisible(TRUE)
}

#' Compute each player's most recent match date from splints and fixtures
#'
#' Used by \code{\link{fit_career_rapm}} and \code{\link{optimize_panna_decay}}
#' to decay frozen skill-SPM priors over elapsed inactivity relative to
#' \code{reference_date}.
#'
#' @param splint_data Splint list with \code{splints} and (optionally) \code{players}.
#' @param match_dates data.frame/data.table with \code{match_id} and \code{match_date}.
#' @param reference_date Optional Date cap; matches after \code{reference_date}
#'   are ignored so future fixtures cannot mask inactivity.
#' @param skill_spm Optional skill-SPM object used as a fallback source of
#'   \code{last_date} / \code{date} / \code{season_end_year} for any player not
#'   present in \code{splint_data$players}.
#' @param all_lineups Optional cross-league lineups data.frame/data.table
#'   (e.g. \code{opta_lineups}) with \code{player_id}, \code{match_date}, and
#'   optionally \code{minutes_played}. When supplied, each player's last match
#'   date is taken as the max across splints and \code{all_lineups} (capped at
#'   \code{reference_date}) so cross-league transfers never masquerade as
#'   inactivity gaps.
#' @return Named \code{Date} vector keyed by \code{player_id}.
#' @keywords internal
.compute_player_last_match_date <- function(splint_data, match_dates,
                                            reference_date = NULL,
                                            skill_spm = NULL,
                                            all_lineups = NULL) {
  md <- data.table::as.data.table(match_dates)
  md <- unique(md[, .(match_id, match_date = as.Date(match_date))][!is.na(match_date)],
               by = "match_id")
  if (!is.null(reference_date)) {
    md <- md[match_date <= as.Date(reference_date)]
  }

  last_dt <- data.table::data.table(player_id = character(0),
                                    last_match_date = as.Date(character(0)))
  if (!is.null(splint_data$players) && nrow(splint_data$players) > 0L) {
    pl <- data.table::as.data.table(splint_data$players)
    if ("match_id" %in% names(pl)) {
      pl <- pl[, .(player_id = as.character(player_id), match_id)]
      pl[md, match_date := i.match_date, on = "match_id"]
    } else if ("splint_id" %in% names(pl) && !is.null(splint_data$splints)) {
      sp <- data.table::as.data.table(splint_data$splints)[, .(splint_id, match_id)]
      sp[md, match_date := i.match_date, on = "match_id"]
      pl <- pl[, .(player_id = as.character(player_id), splint_id)]
      pl[sp, match_date := i.match_date, on = "splint_id"]
    } else {
      pl[, match_date := as.Date(NA)]
    }
    last_dt <- pl[!is.na(match_date), .(last_match_date = max(match_date)), by = player_id]
  }

  # Fallback from skill_spm metadata (last_date / date / season_end_year) for any
  # player not observed in splint_data$players.
  if (!is.null(skill_spm)) {
    fb_src <- NULL
    if (!is.null(skill_spm$offense_spm_ratings) &&
        any(c("last_date", "date", "season_end_year") %in% names(skill_spm$offense_spm_ratings))) {
      fb_src <- data.table::as.data.table(skill_spm$offense_spm_ratings)
    } else if (!is.null(skill_spm$player_stats) &&
               any(c("last_date", "date", "season_end_year") %in% names(skill_spm$player_stats))) {
      fb_src <- data.table::as.data.table(skill_spm$player_stats)
    }
    if (!is.null(fb_src) && "player_id" %in% names(fb_src)) {
      fb_date <- if ("last_date" %in% names(fb_src)) {
        as.Date(fb_src$last_date)
      } else if ("date" %in% names(fb_src)) {
        as.Date(fb_src$date)
      } else {
        as.Date(paste0(as.integer(fb_src$season_end_year), "-06-30"))
      }
      fb <- data.table::data.table(player_id = as.character(fb_src$player_id),
                                   last_match_date = fb_date)[!is.na(last_match_date)]
      fb <- fb[, .(last_match_date = max(last_match_date)), by = player_id]
      if (!is.null(reference_date)) {
        fb <- fb[last_match_date <= as.Date(reference_date)]
      }
      missing_fb <- fb[!player_id %in% last_dt$player_id]
      if (nrow(missing_fb) > 0L) {
        last_dt <- data.table::rbindlist(list(last_dt, missing_fb), use.names = TRUE)
      }
    }
  }

  # Cross-league lineups (e.g. opta_lineups across all competitions) tighten
  # last_match_date so cross-league transfers are never misclassified as
  # inactivity gaps (77.6% of apparent >=180d single-league gaps are transfers).
  if (!is.null(all_lineups) && nrow(all_lineups) > 0L) {
    lu <- data.table::as.data.table(all_lineups)
    if (all(c("player_id", "match_date") %in% names(lu))) {
      lu_sub <- lu[, .(
        player_id = as.character(player_id),
        match_date = as.Date(substr(as.character(match_date), 1L, 10L)),
        mins = if ("minutes_played" %in% names(lu)) as.numeric(minutes_played) else 1
      )]
      lu_sub <- lu_sub[!is.na(match_date) & !is.na(mins) & mins > 0]
      if (!is.null(reference_date)) {
        lu_sub <- lu_sub[match_date <= as.Date(reference_date)]
      }
      if (nrow(lu_sub) > 0L) {
        lu_last <- lu_sub[, .(last_match_date = max(match_date)), by = player_id]
        last_dt <- data.table::rbindlist(list(last_dt, lu_last), use.names = TRUE)[
          , .(last_match_date = max(last_match_date)), by = player_id
        ]
      }
    }
  }

  stats::setNames(last_dt$last_match_date, last_dt$player_id)
}


#' Decay a named prior vector toward 0 over elapsed player inactivity
#'
#' Skill-SPM priors are fitted from each player's most recent active season
#' snapshot (`slice_max(season_end_year, n = 1)`). Without inactivity decay,
#' `fit_rapm_with_prior()` pulls retired players toward their frozen peak prior
#' as their match-weight decay goes to zero, leaving long-retired stars
#' permanently positive in `career_panna`.
#'
#' Applies `factor = 0.5 ^ (pmax(0, days_since - grace_days) / halflife_days)`:
#' active players and normal offseasons (`days_since <= grace_days`, default
#' 180d) are untouched (`factor = 1`), while multi-year inactive players decay
#' smoothly toward replacement level (`0`).
#'
#' @param prior Named numeric vector keyed by `player_id`.
#' @param last_dates Named `Date` vector keyed by `player_id`, or a data.frame
#'   with columns `player_id` and `last_match_date`.
#' @param reference_date As-of `Date` from which inactivity is measured.
#' @param halflife_days Half-life in days after `grace_days` (default `365`).
#'   Set `NULL` or `Inf` to disable decay and return `prior` unchanged.
#' @param grace_days Inactivity grace period in days before decay begins
#'   (default `180`, covering normal offseasons and short injuries).
#' @return Named numeric vector of the same length and names as `prior`.
#' @keywords internal
decay_prior_by_inactivity <- function(prior, last_dates, reference_date,
                                      halflife_days = 365, grace_days = 180) {
  if (is.null(prior) || length(prior) == 0L) return(prior)
  if (is.null(halflife_days) || !is.finite(halflife_days)) return(prior)
  stopifnot(is.numeric(halflife_days), length(halflife_days) == 1L, halflife_days > 0)
  stopifnot(is.numeric(grace_days), length(grace_days) == 1L, grace_days >= 0)

  ref_date <- as.Date(reference_date)
  if (is.data.frame(last_dates)) {
    ld_dt <- data.table::as.data.table(last_dates)
    stopifnot(all(c("player_id", "last_match_date") %in% names(ld_dt)))
    ld_vec <- stats::setNames(as.Date(ld_dt$last_match_date), as.character(ld_dt$player_id))
  } else {
    ld_vec <- as.Date(last_dates)
    names(ld_vec) <- names(last_dates)
  }

  matched_dates <- ld_vec[match(names(prior), names(ld_vec))]
  days_since <- as.numeric(ref_date - matched_dates)
  fac <- ifelse(is.na(days_since), 1,
                0.5 ^ (pmax(0, days_since - grace_days) / halflife_days))
  out <- prior * fac
  names(out) <- names(prior)
  out
}


#' Apply empirical post-32 football age drift to player ratings
#'
#' Opt-in helper calibrated on walk-forward OOS next-season RAPM prediction
#' (seasons 2018-2026, `n = 34,377` player-seasons with DOB in
#' `opta_players.parquet`): regressing next-season RAPM on SPMR +
#' `pmax(0, age - 32)` yields a highly significant post-32 decline of
#' `-0.00266` xG/90 per year (`t = -12.76`, `p = 3.3e-37`; offense `-0.00177`,
#' defense `-0.00070`), cutting OOS RMSE on age-32+ players by 1.82%
#' (`0.04820 -> 0.04733`) while barely nudging active 34-37 stars (`-0.005` to
#' `-0.013`).
#'
#' Kept opt-in rather than enabled by default in production pipelines while
#' `opta_players.parquet` DOB coverage is partial (~58% of `career_panna`), so
#' players with known DOBs are not penalized relative to missing-DOB veterans.
#' Players with `NA` DOB or `age <= age_onset` are left strictly untouched.
#'
#' @param ratings data.frame/data.table containing `player_id` and rating
#'   columns (and optionally `dob`).
#' @param dob Optional DOB lookup: named `Date` vector keyed by `player_id`, or
#'   a data.frame with `player_id` and `dob`. Ignored if `NULL` and `ratings`
#'   already has a `dob` column.
#' @param reference_date `Date` at which age is computed (default `Sys.Date()`).
#' @param age_onset Age (years) above which linear drift begins (default `32`).
#' @param annual_drift Annual additive drift applied per year above `age_onset`
#'   when adjusting `rating_cols` directly (default `-0.00266` xG/90/yr).
#' @param rating_cols Optional character vector of rating columns to adjust by
#'   `annual_drift`. When `NULL` (default), auto-detects `(panna, panna_offense,
#'   panna_defense)` or `(spmr, ospmr, dspmr)` and applies `offense_drift` /
#'   `defense_drift` so total = offense + defense stays exact.
#' @param offense_drift Annual offensive drift per year above `age_onset`
#'   (default `-0.00177`).
#' @param defense_drift Annual defensive drift per year above `age_onset`
#'   (default `-0.00070`).
#' @return A copy of `ratings` (as `data.table`) with adjusted rating columns.
#' @keywords internal
apply_age_drift <- function(ratings, dob = NULL, reference_date = Sys.Date(),
                            age_onset = 32, annual_drift = -0.00266,
                            rating_cols = NULL,
                            offense_drift = -0.00177,
                            defense_drift = -0.00070) {
  dt <- data.table::copy(data.table::as.data.table(ratings))
  if (!nrow(dt)) return(dt)

  ref_date <- as.Date(reference_date)
  dob_vec <- if (!is.null(dob)) {
    if (is.data.frame(dob)) {
      d_dt <- data.table::as.data.table(dob)
      stopifnot(all(c("player_id", "dob") %in% names(d_dt)))
      d_map <- stats::setNames(as.Date(d_dt$dob), as.character(d_dt$player_id))
      d_map[match(as.character(dt$player_id), names(d_map))]
    } else {
      d_map <- as.Date(dob)
      names(d_map) <- names(dob)
      d_map[match(as.character(dt$player_id), names(d_map))]
    }
  } else if ("dob" %in% names(dt)) {
    as.Date(dt$dob)
  } else {
    cli::cli_abort("Provide {.arg dob} or include a {.field dob} column in {.arg ratings}.")
  }

  age <- as.numeric(ref_date - dob_vec) / 365.25
  over <- ifelse(is.na(age), 0, pmax(0, age - age_onset))

  if (!is.null(rating_cols)) {
    miss <- setdiff(rating_cols, names(dt))
    if (length(miss)) cli::cli_abort("{.arg ratings} is missing {.val {miss}}.")
    for (cc in rating_cols) {
      data.table::set(dt, j = cc, value = dt[[cc]] + annual_drift * over)
    }
  } else if (all(c("panna", "panna_offense", "panna_defense") %in% names(dt))) {
    dt[, panna_offense := panna_offense + offense_drift * over]
    dt[, panna_defense := panna_defense + defense_drift * over]
    dt[, panna := panna_offense + panna_defense]
  } else if (all(c("spmr", "ospmr", "dspmr") %in% names(dt))) {
    dt[, ospmr := ospmr + offense_drift * over]
    dt[, dspmr := dspmr + defense_drift * over]
    dt[, spmr := ospmr + dspmr]
  } else if ("panna" %in% names(dt)) {
    dt[, panna := panna + annual_drift * over]
  } else if ("spmr" %in% names(dt)) {
    dt[, spmr := spmr + annual_drift * over]
  } else {
    cli::cli_abort("Could not infer rating columns; supply {.arg rating_cols} explicitly.")
  }

  dt[]
}


#' Football longitudinal concave age curve
#'
#' Evaluates the C1-smooth piecewise-quadratic concave age curve fitted strictly
#' leak-free within-player on 2013-2023 football data (`piero_univ_p90`) and
#' validated OOS on 2024-2026:
#' \deqn{\mu_{\text{age}}(a) = -c_{\text{young}} \max(0, a_{\text{peak}} - a)^2
#'   - c_{\text{old}} \max(0, a - a_{\text{peak}})^2}
#'
#' Only differences \code{mu_age(a_now) - mu_age(a_last)} enter rating
#' projections (see \code{\link{football_age_delta}}), so any additive constant
#' cancels identically.
#'
#' @param age Numeric vector of player ages in years.
#' @param a_peak Peak age in years (default \code{FOOTBALL_AGE_PEAK} = 25.6).
#' @param c_young Pre-peak quadratic curvature (default \code{FOOTBALL_AGE_C_YOUNG}).
#' @param c_old Post-peak quadratic curvature (default \code{FOOTBALL_AGE_C_OLD}).
#' @return Numeric vector of curve values (`NA_real_` where `age` is non-finite).
#' @keywords internal
football_age_curve <- function(age,
                               a_peak = FOOTBALL_AGE_PEAK,
                               c_young = FOOTBALL_AGE_C_YOUNG,
                               c_old = FOOTBALL_AGE_C_OLD) {
  a <- as.numeric(age)
  out <- -c_young * pmax(0, a_peak - a)^2 - c_old * pmax(0, a - a_peak)^2
  out[!is.finite(a)] <- NA_real_
  out
}


#' Additive football longitudinal age-curve delta
#'
#' Computes \code{football_age_curve(age_now) - football_age_curve(age_last)},
#' returning \code{0} gracefully whenever either age is missing or non-finite.
#'
#' Applied strictly as an additive delta on top of Bayesian sample-weight decay
#' (\code{M7b_BayesPrior_Age}); never detrend observations inside Bayesian
#' shrinkage, which double-penalizes veterans.
#'
#' @param age_now Numeric vector of target/as-of ages (years).
#' @param age_last Numeric vector of ages at the player's last match (years).
#' @inheritParams football_age_curve
#' @return Numeric vector of additive age deltas (0 where age is missing).
#' @keywords internal
football_age_delta <- function(age_now,
                               age_last,
                               a_peak = FOOTBALL_AGE_PEAK,
                               c_young = FOOTBALL_AGE_C_YOUNG,
                               c_old = FOOTBALL_AGE_C_OLD) {
  an <- as.numeric(age_now)
  al <- as.numeric(age_last)
  delta <- football_age_curve(an, a_peak = a_peak, c_young = c_young, c_old = c_old) -
    football_age_curve(al, a_peak = a_peak, c_young = c_young, c_old = c_old)
  delta[!is.finite(delta)] <- 0
  delta
}


#' Resolve a player-keyed Date lookup from a vector, data.frame, or table column
#' @keywords internal
#' @noRd
.resolve_player_date_vec <- function(dt, lookup = NULL, col_candidates = character(0),
                                     id_col = "player_id") {
  n <- nrow(dt)
  if (!is.null(lookup)) {
    if (is.data.frame(lookup)) {
      l_dt <- data.table::as.data.table(lookup)
      val_col <- intersect(col_candidates, names(l_dt))[1L]
      if (!id_col %in% names(l_dt) || is.na(val_col)) {
        cli::cli_abort("Lookup data.frame must contain {.field {id_col}} and one of {.field {col_candidates}}.")
      }
      d_map <- stats::setNames(as.Date(substr(as.character(l_dt[[val_col]]), 1L, 10L)),
                               as.character(l_dt[[id_col]]))
      return(unname(d_map[match(as.character(dt[[id_col]]), names(d_map))]))
    }
    d_map <- as.Date(lookup)
    names(d_map) <- names(lookup)
    return(unname(d_map[match(as.character(dt[[id_col]]), names(d_map))]))
  }
  present <- intersect(col_candidates, names(dt))[1L]
  if (!is.na(present)) {
    return(as.Date(substr(as.character(dt[[present]]), 1L, 10L)))
  }
  rep(as.Date(NA), n)
}


#' Resolve a player-keyed numeric lookup from a vector, data.frame, or table column
#' @keywords internal
#' @noRd
.resolve_player_numeric_vec <- function(dt, lookup = NULL, col_candidates = character(0),
                                        id_col = "player_id") {
  n <- nrow(dt)
  if (!is.null(lookup)) {
    if (is.data.frame(lookup)) {
      l_dt <- data.table::as.data.table(lookup)
      val_col <- intersect(col_candidates, names(l_dt))[1L]
      if (!id_col %in% names(l_dt) || is.na(val_col)) {
        cli::cli_abort("Lookup data.frame must contain {.field {id_col}} and one of {.field {col_candidates}}.")
      }
      v_map <- stats::setNames(as.numeric(l_dt[[val_col]]), as.character(l_dt[[id_col]]))
      return(unname(v_map[match(as.character(dt[[id_col]]), names(v_map))]))
    }
    v_map <- as.numeric(lookup)
    names(v_map) <- names(lookup)
    return(unname(v_map[match(as.character(dt[[id_col]]), names(v_map))]))
  }
  present <- intersect(col_candidates, names(dt))[1L]
  if (!is.na(present)) {
    return(as.numeric(dt[[present]]))
  }
  rep(NA_real_, n)
}


#' Compute exponentially-weighted mean age-curve value per player (Unbiased EMA-Lag)
#'
#' Computes each player's exponentially-weighted mean longitudinal age-curve value
#' \deqn{\bar{\mu}_{\text{age,EMA}} = \frac{\sum_i w_i \, \mu_{\text{age}}(a_i)}{\sum_i w_i}}
#' and weighted mean age \eqn{\bar{a}_{\text{EMA}}} across historical appearances
#' in \code{match_history} (e.g. \code{game_logs}, \code{all_lineups}, or splint
#' appearances). Because \eqn{\mathbb{E}[\sum w_i y_i / \sum w_i] = \alpha_p +
#' \bar{\mu}_{\text{age,EMA}}}, the exact unbiased projection shift to target age
#' \eqn{a_{\text{now}}} is \eqn{\mu_{\text{age}}(a_{\text{now}}) -
#' \bar{\mu}_{\text{age,EMA}}} — accounting for both the historical EMA lag of
#' active players and any elapsed inactivity gap without distorting Bayesian
#' shrinkage toward \code{mu_repl}.
#'
#' @param match_history data.frame/data.table with \code{player_id},
#'   \code{match_date}, and optionally a weight column (\code{weight_col}) or
#'   minutes column (\code{total_minutes}, \code{minutes_played},
#'   \code{overlap_minutes}).
#' @param dob DOB lookup: named \code{Date} vector keyed by \code{player_id}, or
#'   data.frame with \code{player_id} and \code{dob}/\code{date_of_birth}. If
#'   \code{NULL} and \code{match_history} has a \code{dob} column, uses that.
#' @param reference_date As-of \code{Date}; appearances after (or on/after when
#'   \code{strict_before = TRUE}) this date are ignored.
#' @param decay_days Exponential time-constant in days for
#'   \code{exp(-days / decay_days)} (default \code{FOOTBALL_M7B_DECAY_DAYS}).
#'   Ignored when \code{weight_col} is supplied.
#' @inheritParams football_age_curve
#' @param weight_col Optional pre-computed observation weight column name in
#'   \code{match_history}. When supplied, uses those exact weights instead of
#'   recomputing \code{mins_wt * exp(-days / decay_days)}.
#' @param min_match_minutes Minimum minutes filter when using a minutes column
#'   (default \code{0}, keeping rows with \code{minutes > 0}).
#' @param strict_before Logical; if \code{TRUE} (default), keeps only matches
#'   strictly before \code{reference_date} (\code{match_date < reference_date});
#'   if \code{FALSE}, keeps \code{match_date <= reference_date}.
#' @return A \code{data.table} with columns \code{player_id},
#'   \code{mu_age_ema}, \code{age_bar_ema}, and \code{last_match_date}.
#' @keywords internal
compute_player_mu_age_ema <- function(match_history,
                                      dob = NULL,
                                      reference_date = Sys.Date(),
                                      decay_days = FOOTBALL_M7B_DECAY_DAYS,
                                      a_peak = FOOTBALL_AGE_PEAK,
                                      c_young = FOOTBALL_AGE_C_YOUNG,
                                      c_old = FOOTBALL_AGE_C_OLD,
                                      weight_col = NULL,
                                      min_match_minutes = 0,
                                      strict_before = TRUE) {
  empty <- data.table::data.table(
    player_id = character(0),
    mu_age_ema = numeric(0),
    age_bar_ema = numeric(0),
    last_match_date = as.Date(character(0))
  )
  if (is.null(match_history) || nrow(match_history) == 0L) return(empty)
  stopifnot(is.numeric(decay_days), length(decay_days) == 1L, decay_days > 0)

  mh <- data.table::as.data.table(match_history)
  if (!all(c("player_id", "match_date") %in% names(mh))) {
    cli::cli_abort("{.arg match_history} must contain {.field player_id} and {.field match_date}.")
  }

  ref_date <- as.Date(reference_date)
  work <- data.table::data.table(
    player_id = as.character(mh$player_id),
    match_date = as.Date(substr(as.character(mh$match_date), 1L, 10L))
  )
  if ("dob" %in% names(mh)) work[, dob := mh$dob]
  if ("date_of_birth" %in% names(mh)) work[, date_of_birth := mh$date_of_birth]

  if (!is.null(weight_col)) {
    if (!weight_col %in% names(mh)) {
      cli::cli_abort("{.arg match_history} is missing {.field {weight_col}}.")
    }
    work[, .w_obs := as.numeric(mh[[weight_col]])]
    use_precomputed <- TRUE
  } else {
    min_col <- intersect(c("total_minutes", "minutes_played", "overlap_minutes"), names(mh))[1L]
    if (!is.na(min_col)) {
      work[, .mins := as.numeric(mh[[min_col]])]
      work[, .m_wt := pmin(pmax(.mins / 90, 0.15), 1.40)]
    } else {
      work[, .mins := 90]
      work[, .m_wt := 1]
    }
    use_precomputed <- FALSE
  }

  if (isTRUE(strict_before)) {
    work <- work[!is.na(match_date) & match_date < ref_date]
  } else {
    work <- work[!is.na(match_date) & match_date <= ref_date]
  }
  if (use_precomputed) {
    work <- work[is.finite(.w_obs) & .w_obs > 0]
  } else {
    work <- work[is.finite(.mins) & .mins > 0 & .mins >= min_match_minutes]
  }
  if (!nrow(work)) return(empty)

  dob_vec <- .resolve_player_date_vec(work, dob, col_candidates = c("dob", "date_of_birth"))
  work[, .age_i := as.numeric(match_date - dob_vec) / 365.25]
  work[, .mu_i := football_age_curve(.age_i, a_peak = a_peak, c_young = c_young, c_old = c_old)]

  if (use_precomputed) {
    work[, .w_i := .w_obs]
  } else {
    work[, .last_p := max(match_date), by = player_id]
    # Anchoring decay at each player's last match date cancels identically in
    # sum(w_i * mu_i) / sum(w_i) and prevents numeric underflow for long careers.
    work[, .w_i := .m_wt * exp(-as.numeric(.last_p - match_date) / decay_days)]
  }

  work[, .(
    mu_age_ema = {
      ok <- is.finite(.mu_i) & is.finite(.w_i) & .w_i > 0
      if (any(ok)) sum(.w_i[ok] * .mu_i[ok]) / sum(.w_i[ok]) else NA_real_
    },
    age_bar_ema = {
      ok <- is.finite(.age_i) & is.finite(.w_i) & .w_i > 0
      if (any(ok)) sum(.w_i[ok] * .age_i[ok]) / sum(.w_i[ok]) else NA_real_
    },
    last_match_date = max(match_date)
  ), by = player_id][]
}


#' Apply additive football longitudinal concave age delta to player ratings
#'
#' Implements the additive age-curve component of \code{M7b_EMALag_PooledAge}
#' (with graceful fallback to gap-only \code{M7b_BayesPrior_Age}):
#' \itemize{
#'   \item \strong{Unbiased EMA-Lag (preferred):} when \code{mu_age_ema} is
#'     provided (or present on \code{ratings}, or computed from
#'     \code{match_history}), adds
#'     \code{mu_age(a_now) - mu_age_bar_ema}, where
#'     \code{mu_age_bar_ema = sum(w_i * mu_age(a_i)) / sum(w_i)}. This corrects
#'     both active-player EMA age lag and inactivity gaps without distorting
#'     Bayesian prior shrinkage.
#'   \item \strong{Gap-only fallback:} when only \code{last_dates} (or a
#'     \code{last_match_date} column) is available for a player, falls back to
#'     \code{mu_age(a_now) - mu_age(a_last)}.
#'   \item \strong{Missing DOB fallback:} players with missing \code{dob} (or
#'     neither \code{mu_age_ema} nor \code{last_dates}) gracefully receive a
#'     delta of \code{0}.
#' }
#'
#' @param ratings data.frame/data.table containing \code{player_id} and rating
#'   columns (and optionally \code{dob}, \code{mu_age_ema}, and/or
#'   \code{last_match_date}).
#' @param dob Optional DOB lookup: named \code{Date} vector keyed by
#'   \code{player_id}, or data.frame with \code{player_id} and \code{dob}.
#' @param last_dates Optional last-match-date lookup (ideally cross-league across
#'   all competitions): named \code{Date} vector keyed by \code{player_id}, or
#'   data.frame with \code{player_id} and \code{last_match_date}/\code{last_date}.
#'   Used as fallback when \code{mu_age_ema} is unavailable for a player.
#' @param reference_date As-of \code{Date} (default \code{Sys.Date()}).
#' @inheritParams football_age_curve
#' @param rating_cols Optional character vector of rating columns to shift by
#'   the full delta. When \code{NULL} (default), auto-detects
#'   \code{(panna, panna_offense, panna_defense)},
#'   \code{(spmr, ospmr, dspmr)}, \code{(epr, epr_offensive, epr_defensive)}, or
#'   single-column \code{panna} / \code{spmr} / \code{epr} / \code{rating}.
#' @param offense_share Share of total delta allocated to the offensive
#'   component when adjusting an offense+defense pair (default \code{0.65};
#'   defense receives \code{1 - offense_share} so total = off + def stays exact).
#' @param add_delta_col Logical; if \code{TRUE}, attaches an \code{age_delta}
#'   column to the returned table (default \code{FALSE}).
#' @param mu_age_ema Optional pre-computed Unbiased EMA-Lag reference: named
#'   numeric vector keyed by \code{player_id}, or data.frame with
#'   \code{player_id} and \code{mu_age_ema} (e.g. from
#'   \code{\link{compute_player_mu_age_ema}}).
#' @param match_history Optional match history table (\code{player_id},
#'   \code{match_date}, and optional minutes/weights such as \code{game_logs} or
#'   \code{all_lineups}). When supplied, computes \code{mu_age_ema} for any
#'   player lacking an explicit \code{mu_age_ema}.
#' @param decay_days Exponential time-constant in days used when computing
#'   \code{mu_age_ema} from \code{match_history} (default
#'   \code{FOOTBALL_M7B_DECAY_DAYS}).
#' @return A copy of \code{ratings} (as \code{data.table}) with additive age
#'   deltas applied.
#' @keywords internal
apply_concave_age_delta <- function(ratings, dob = NULL, last_dates = NULL,
                                    reference_date = Sys.Date(),
                                    a_peak = FOOTBALL_AGE_PEAK,
                                    c_young = FOOTBALL_AGE_C_YOUNG,
                                    c_old = FOOTBALL_AGE_C_OLD,
                                    rating_cols = NULL,
                                    offense_share = 0.65,
                                    add_delta_col = FALSE,
                                    mu_age_ema = NULL,
                                    match_history = NULL,
                                    decay_days = FOOTBALL_M7B_DECAY_DAYS) {
  dt <- data.table::copy(data.table::as.data.table(ratings))
  if (!nrow(dt)) return(dt)

  ref_date <- as.Date(reference_date)
  dob_vec <- .resolve_player_date_vec(dt, dob, col_candidates = c("dob", "date_of_birth"))
  age_now <- as.numeric(ref_date - dob_vec) / 365.25
  mu_now <- football_age_curve(age_now, a_peak = a_peak, c_young = c_young, c_old = c_old)

  # 1. Resolve Unbiased EMA-Lag mu_age_ema (explicit lookup or column on ratings)
  mu_ema_vec <- .resolve_player_numeric_vec(dt, mu_age_ema, col_candidates = c("mu_age_ema"))

  # 2. If match_history is supplied, fill any missing mu_age_ema from it
  if (!is.null(match_history) && nrow(match_history) > 0L && any(!is.finite(mu_ema_vec))) {
    dob_for_mh <- if (!is.null(dob)) {
      dob
    } else if (any(!is.na(dob_vec))) {
      stats::setNames(dob_vec, as.character(dt$player_id))
    } else {
      NULL
    }
    ema_tbl <- compute_player_mu_age_ema(
      match_history,
      dob = dob_for_mh,
      reference_date = ref_date,
      decay_days = decay_days,
      a_peak = a_peak,
      c_young = c_young,
      c_old = c_old,
      strict_before = FALSE
    )
    if (nrow(ema_tbl) > 0L) {
      mh_mu <- ema_tbl$mu_age_ema[match(as.character(dt$player_id), ema_tbl$player_id)]
      fill_idx <- !is.finite(mu_ema_vec) & is.finite(mh_mu)
      mu_ema_vec[fill_idx] <- mh_mu[fill_idx]
    }
  }

  # 3. Graceful fallback to gap-only mu_age(a_now) - mu_age(a_last) where
  #    mu_age_ema is unavailable (100% backwards-compatible with last_dates API)
  last_vec <- .resolve_player_date_vec(dt, last_dates,
                                       col_candidates = c("last_match_date", "last_date"))
  # Never let a future last_match_date create a negative elapsed interval
  last_vec <- as.Date(pmin(as.numeric(last_vec), as.numeric(ref_date)), origin = "1970-01-01")
  age_last <- as.numeric(last_vec - dob_vec) / 365.25
  delta_gap <- football_age_delta(age_now, age_last,
                                  a_peak = a_peak, c_young = c_young, c_old = c_old)

  delta_lag <- mu_now - mu_ema_vec
  use_lag <- is.finite(delta_lag)
  delta <- ifelse(use_lag, delta_lag, delta_gap)
  delta[!is.finite(delta)] <- 0

  if (!is.null(rating_cols)) {
    miss <- setdiff(rating_cols, names(dt))
    if (length(miss)) cli::cli_abort("{.arg ratings} is missing {.val {miss}}.")
    for (cc in rating_cols) {
      data.table::set(dt, j = cc, value = dt[[cc]] + delta)
    }
  } else if (all(c("panna", "panna_offense", "panna_defense") %in% names(dt))) {
    dt[, panna_offense := panna_offense + offense_share * delta]
    dt[, panna_defense := panna_defense + (1 - offense_share) * delta]
    dt[, panna := panna_offense + panna_defense]
  } else if (all(c("spmr", "ospmr", "dspmr") %in% names(dt))) {
    dt[, ospmr := ospmr + offense_share * delta]
    dt[, dspmr := dspmr + (1 - offense_share) * delta]
    dt[, spmr := ospmr + dspmr]
  } else if (all(c("epr", "epr_offensive", "epr_defensive") %in% names(dt))) {
    dt[, epr_offensive := epr_offensive + offense_share * delta]
    dt[, epr_defensive := epr_defensive + (1 - offense_share) * delta]
    dt[, epr := epr_offensive + epr_defensive]
  } else if ("panna" %in% names(dt)) {
    dt[, panna := panna + delta]
  } else if ("spmr" %in% names(dt)) {
    dt[, spmr := spmr + delta]
  } else if ("epr" %in% names(dt)) {
    dt[, epr := epr + delta]
  } else if ("rating" %in% names(dt)) {
    dt[, rating := rating + delta]
  } else {
    cli::cli_abort("Could not infer rating columns; supply {.arg rating_cols} explicitly.")
  }

  if (isTRUE(add_delta_col)) {
    dt[, age_delta := delta]
  }

  dt[]
}


#' Project as-of football player ratings via M7b_EMALag_PooledAge
#'
#' Implements the OOS-validated \code{M7b_EMALag_PooledAge} projection from
#' per-match game logs:
#' \enumerate{
#'   \item Exponentially decay historical per-90 observations to each player's
#'     last observed game-log date (\code{S_last}, \code{W_last}).
#'   \item Measure true elapsed inactivity \code{days_inactive = max(0, as_of - last_match_date)},
#'     using cross-league \code{all_lineups} whenever supplied so cross-league
#'     transfers are never misclassified as injury layoffs.
#'   \item Apply Bayesian sample-weight decay across \code{days_inactive}:
#'     \code{rating_m1 = (S_eff + k * mu_repl) / (W_eff + k)} where
#'     \code{S_eff = S_last * exp(-days_inactive / decay_days)} and
#'     \code{W_eff = W_last * exp(-days_inactive / decay_days)}.
#'   \item Add the longitudinal concave age-curve delta (gracefully \code{0}
#'     when DOB is missing or \code{apply_age = FALSE}): by default
#'     (\code{age_mode = "ema_lag"}) the exact Unbiased EMA-Lag delta
#'     \code{mu_age(a_now) - mu_age_bar_ema}, where
#'     \code{mu_age_bar_ema = sum(w_i * mu_age(a_i)) / sum(w_i)} uses the exact
#'     EMA weights of the observed game logs; or gap-only
#'     \code{mu_age(a_now) - mu_age(a_last)} when \code{age_mode = "gap"}.
#' }
#'
#' @param game_logs Per-match data.frame/data.table with \code{player_id},
#'   \code{match_date}, \code{total_minutes} (or \code{minutes_played}), and
#'   either \code{value_col} or \code{piero_univ_p90} / \code{piero_value_p90}
#'   (optionally plus \code{psv_league_offset} / \code{league_offset}).
#' @param as_of Reference \code{Date}; only matches strictly before \code{as_of}
#'   are included.
#' @param value_col Optional name of the per-90 value column to project. When
#'   \code{NULL}, prefers \code{piero_univ_p90}, else \code{piero_value_p90 +
#'   league_offset} (if offset column present), else \code{piero_value_p90}.
#' @param dob Optional DOB lookup (named \code{Date} vector keyed by
#'   \code{player_id}, or data.frame with \code{player_id} and \code{dob}). If
#'   \code{NULL} and \code{game_logs} has a \code{dob} column, uses that.
#' @param all_lineups Optional cross-league lineups table (\code{player_id},
#'   \code{match_date}, \code{minutes_played}) used to compute true cross-league
#'   last match dates and eliminate fake transfer gaps.
#' @param decay_days Exponential decay time constant in days (default
#'   \code{FOOTBALL_M7B_DECAY_DAYS} = 663.1).
#' @param prior_games Bayesian prior strength in equivalent 90-minute games
#'   (default \code{FOOTBALL_M7B_PRIOR_GAMES} = 9.107).
#' @param mu_repl Replacement-level prior mean (default
#'   \code{FOOTBALL_M7B_MU_REPL} = -0.03787).
#' @inheritParams football_age_curve
#' @param apply_age Logical; if \code{TRUE} (default), adds the concave
#'   longitudinal age delta on top of \code{rating_m1}.
#' @param age_mode Character; \code{"ema_lag"} (default, OOS winner:
#'   \code{mu_age(a_now) - mu_age_bar_ema}) or \code{"gap"} (legacy gap-only:
#'   \code{mu_age(a_now) - mu_age(a_last)}).
#' @param min_match_minutes Minimum match minutes to include a game-log row
#'   (default \code{15}, matching the bake-off filter).
#' @return A \code{data.table} sorted by descending \code{rating} with columns:
#'   \code{player_id}, \code{player_name}, \code{rating}, \code{rating_m1},
#'   \code{rating_m0}, \code{age_delta}, \code{age_as_of}, \code{age_bar_ema},
#'   \code{last_match_date}, \code{days_inactive}, \code{wt_games},
#'   \code{n_games}.
#' @keywords internal
project_player_rating_asof <- function(game_logs,
                                       as_of = Sys.Date(),
                                       value_col = NULL,
                                       dob = NULL,
                                       all_lineups = NULL,
                                       decay_days = FOOTBALL_M7B_DECAY_DAYS,
                                       prior_games = FOOTBALL_M7B_PRIOR_GAMES,
                                       mu_repl = FOOTBALL_M7B_MU_REPL,
                                       a_peak = FOOTBALL_AGE_PEAK,
                                       c_young = FOOTBALL_AGE_C_YOUNG,
                                       c_old = FOOTBALL_AGE_C_OLD,
                                       apply_age = TRUE,
                                       age_mode = c("ema_lag", "gap"),
                                       min_match_minutes = 15) {
  stopifnot(is.numeric(decay_days), length(decay_days) == 1L, decay_days > 0)
  stopifnot(is.numeric(prior_games), length(prior_games) == 1L, prior_games >= 0)
  age_mode <- match.arg(age_mode)
  as_of <- as.Date(as_of)

  gl <- data.table::as.data.table(game_logs)
  if (!all(c("player_id", "match_date") %in% names(gl))) {
    cli::cli_abort("{.arg game_logs} must contain {.field player_id} and {.field match_date}.")
  }
  gl <- data.table::copy(gl)
  gl[, player_id := as.character(player_id)]
  gl[, match_date := as.Date(substr(as.character(match_date), 1L, 10L))]
  if (!"total_minutes" %in% names(gl) && "minutes_played" %in% names(gl)) {
    gl[, total_minutes := as.numeric(minutes_played)]
  } else if (!"total_minutes" %in% names(gl)) {
    gl[, total_minutes := 90]
  } else {
    gl[, total_minutes := as.numeric(total_minutes)]
  }

  # Resolve target per-90 value column
  if (!is.null(value_col)) {
    if (!value_col %in% names(gl)) {
      cli::cli_abort("{.arg game_logs} is missing {.field {value_col}}.")
    }
    gl[, .y_val := as.numeric(get(value_col))]
  } else if ("piero_univ_p90" %in% names(gl)) {
    gl[, .y_val := as.numeric(piero_univ_p90)]
  } else if ("piero_value_p90" %in% names(gl)) {
    off_col <- intersect(c("psv_league_offset", "league_offset"), names(gl))[1L]
    off_v <- if (!is.na(off_col)) data.table::fcoalesce(as.numeric(gl[[off_col]]), 0) else 0
    gl[, .y_val := as.numeric(piero_value_p90) + off_v]
  } else {
    cli::cli_abort("Supply {.arg value_col} or include {.field piero_univ_p90}/{.field piero_value_p90}.")
  }

  gl <- gl[!is.na(match_date) & match_date < as_of &
             is.finite(.y_val) & !is.na(total_minutes) & total_minutes >= min_match_minutes]
  if ("match_id" %in% names(gl)) {
    gl <- unique(gl, by = c("player_id", "match_id"))
  }

  if (!nrow(gl)) {
    return(data.table::data.table(
      player_id = character(0), player_name = character(0),
      rating = numeric(0), rating_m1 = numeric(0), rating_m0 = numeric(0),
      age_delta = numeric(0), age_as_of = numeric(0), age_bar_ema = numeric(0),
      last_match_date = as.Date(character(0)), days_inactive = numeric(0),
      wt_games = numeric(0), n_games = integer(0)
    ))
  }

  if (!"player_name" %in% names(gl)) gl[, player_name := player_id]
  gl[, .m_wt := pmin(pmax(total_minutes / 90, 0.15), 1.40)]
  gl[, .last_gl := max(match_date), by = player_id]
  gl[, .w_to_last := .m_wt * exp(-as.numeric(.last_gl - match_date) / decay_days)]

  # Resolve DOB on game_logs rows for exact EMA-weighted mu_age_ema & age_bar_ema
  if (is.null(dob) && any(c("dob", "date_of_birth") %in% names(gl))) {
    dob_c <- intersect(c("dob", "date_of_birth"), names(gl))[1L]
    dob <- gl[!is.na(get(dob_c)), .(dob = get(dob_c)[1L]), by = player_id]
  }
  gl_dob <- .resolve_player_date_vec(gl, dob, col_candidates = c("dob", "date_of_birth"))
  gl[, .age_i := as.numeric(match_date - gl_dob) / 365.25]
  gl[, .mu_i := football_age_curve(.age_i, a_peak = a_peak, c_young = c_young, c_old = c_old)]

  agg <- gl[, .(
    player_name = player_name[which.max(match_date)],
    S_last = sum(.w_to_last * .y_val),
    W_last = sum(.w_to_last),
    mu_age_ema = {
      ok <- is.finite(.mu_i) & .w_to_last > 0
      if (any(ok)) sum(.w_to_last[ok] * .mu_i[ok]) / sum(.w_to_last[ok]) else NA_real_
    },
    age_bar_ema = {
      ok <- is.finite(.age_i) & .w_to_last > 0
      if (any(ok)) sum(.w_to_last[ok] * .age_i[ok]) / sum(.w_to_last[ok]) else NA_real_
    },
    last_gl_date = max(match_date),
    n_games = .N
  ), by = player_id]

  # Cross-league last match date hygiene (eliminates 77.6% fake transfer gaps)
  agg[, last_match_date := last_gl_date]
  if (!is.null(all_lineups) && nrow(all_lineups) > 0L) {
    lu <- data.table::as.data.table(all_lineups)
    if (all(c("player_id", "match_date") %in% names(lu))) {
      lu_sub <- lu[, .(
        player_id = as.character(player_id),
        match_date = as.Date(substr(as.character(match_date), 1L, 10L)),
        mins = if ("minutes_played" %in% names(lu)) as.numeric(minutes_played) else 1
      )]
      lu_sub <- lu_sub[!is.na(match_date) & match_date < as_of & !is.na(mins) & mins > 0]
      if (nrow(lu_sub) > 0L) {
        lu_last <- lu_sub[, .(lu_date = max(match_date)), by = player_id]
        agg[lu_last, lu_date := i.lu_date, on = "player_id"]
        agg[!is.na(lu_date) & lu_date > last_match_date, last_match_date := lu_date]
        agg[, lu_date := NULL]
      }
    }
  }

  agg[, days_inactive := pmax(0, as.numeric(as_of - last_match_date))]
  agg[, .dec_eff := exp(-days_inactive / decay_days)]
  agg[, `:=`(
    S_eff = S_last * .dec_eff,
    W_eff = W_last * .dec_eff
  )]

  agg[, rating_m0 := (S_last + prior_games * mu_repl) / (W_last + prior_games)]
  agg[, rating_m1 := (S_eff + prior_games * mu_repl) / (W_eff + prior_games)]

  dob_vec <- .resolve_player_date_vec(agg, dob, col_candidates = c("dob", "date_of_birth"))
  agg[, age_as_of := as.numeric(as_of - dob_vec) / 365.25]
  age_last <- agg$age_as_of - agg$days_inactive / 365.25

  if (isTRUE(apply_age)) {
    if (identical(age_mode, "ema_lag")) {
      mu_now <- football_age_curve(agg$age_as_of, a_peak = a_peak, c_young = c_young, c_old = c_old)
      d_lag <- mu_now - agg$mu_age_ema
      d_lag[!is.finite(d_lag)] <- 0
      agg[, age_delta := d_lag]
    } else {
      agg[, age_delta := football_age_delta(age_as_of, age_last,
                                            a_peak = a_peak, c_young = c_young, c_old = c_old)]
    }
  } else {
    agg[, age_delta := 0]
  }
  agg[, rating := rating_m1 + age_delta]
  agg[, wt_games := W_eff]

  data.table::setorder(agg, -rating)
  agg[, .(player_id, player_name, rating, rating_m1, rating_m0,
          age_delta, age_as_of, age_bar_ema, last_match_date, days_inactive,
          wt_games, n_games)]
}


#' Identify goalkeeper player IDs strictly as-of \code{reference_date}
#'
#' Derives goalkeeper IDs from a lineups table (\code{player_id},
#' \code{position}, and optionally \code{match_date} / \code{minutes_played})
#' using only appearances on or before \code{reference_date} so as-of career
#' fits never leak future positional data.
#'
#' @param all_lineups Lineups data.frame/data.table.
#' @param reference_date Optional Date cap; rows with \code{match_date > reference_date}
#'   are ignored.
#' @param min_gk_share Minimum share of positive minutes played as Goalkeeper
#'   to classify a player as a GK (default \code{0.5}).
#' @return Character vector of goalkeeper \code{player_id}s.
#' @keywords internal
#' @noRd
.identify_gk_player_ids <- function(all_lineups, reference_date = NULL, min_gk_share = 0.5) {
  if (is.null(all_lineups) || nrow(all_lineups) == 0L) return(character(0))
  lu <- data.table::as.data.table(all_lineups)
  if (!all(c("player_id", "position") %in% names(lu))) return(character(0))
  keep <- rep(TRUE, nrow(lu))
  if (!is.null(reference_date) && "match_date" %in% names(lu)) {
    md <- if (inherits(lu$match_date, "Date")) {
      lu$match_date
    } else {
      as.Date(substr(as.character(lu$match_date), 1L, 10L))
    }
    keep <- !is.na(md) & md <= as.Date(reference_date)
  }
  pos_v <- as.character(lu$position[keep])
  u_pos <- unique(pos_v)
  gk_pos_set <- u_pos[!is.na(u_pos) & grepl("Goalkeeper|^GK$", u_pos, ignore.case = TRUE)]
  mins_v <- if ("minutes_played" %in% names(lu)) {
    as.numeric(lu$minutes_played[keep])
  } else if ("total_minutes" %in% names(lu)) {
    as.numeric(lu$total_minutes[keep])
  } else {
    rep(1, sum(keep))
  }
  sub <- data.table::data.table(
    player_id = as.character(lu$player_id[keep]),
    is_gk = pos_v %chin% gk_pos_set,
    mins = mins_v
  )
  sub <- sub[!is.na(player_id) & is.finite(mins) & mins > 0]
  if (nrow(sub) == 0L) return(character(0))
  agg <- sub[, .(gk_mins = sum(mins[is_gk]), tot_mins = sum(mins)), by = player_id]
  agg[tot_mins > 0 & (gk_mins / tot_mins) >= min_gk_share, player_id]
}


#' Compute strictly causal daily EMA calibration factor (< match_date)
#'
#' Computes a day-by-day exponentially weighted global ratio
#' \code{sum(num) / sum(den)} using only matches strictly prior to each date
#' (\code{< match_date}). Eliminates multi-era xG / xGOT calibration drift
#' (e.g. \code{goals_conceded / xgot_faced} shifting from ~0.95 in 2013-2019 to
#' ~0.74 in 2021-2026) without any future leakage.
#'
#' @param day_dt data.table with \code{match_date}, \code{num}, and \code{den}.
#' @param halflife_days Exponential decay half-life in days (default 365).
#' @param min_den Minimum accumulated denominator before switching from
#'   \code{default_val} to the empirical ratio (default 200).
#' @param default_val Fallback ratio during initial burn-in (default 1.0).
#' @return data.table with \code{match_date} and \code{alpha}.
#' @keywords internal
#' @noRd
.compute_causal_daily_alpha <- function(day_dt, halflife_days = 365,
                                        min_den = 200, default_val = 1.0) {
  if (is.null(day_dt) || nrow(day_dt) == 0L) {
    return(data.table::data.table(match_date = as.Date(character(0)), alpha = numeric(0)))
  }
  d <- data.table::as.data.table(day_dt)[order(match_date)]
  n <- nrow(d)
  ln2 <- log(2)
  days <- as.numeric(d$match_date)
  num_v <- as.numeric(d$num)
  den_v <- as.numeric(d$den)
  alpha <- numeric(n)
  s_num <- 0.0
  s_den <- 0.0
  prev_day <- days[1L]
  for (i in seq_len(n)) {
    dd <- max(0, days[i] - prev_day)
    if (dd > 0 && is.finite(halflife_days)) {
      dec <- exp(-ln2 * dd / halflife_days)
      s_num <- s_num * dec
      s_den <- s_den * dec
    }
    alpha[i] <- if (s_den >= min_den && s_num > 0) s_num / s_den else default_val
    s_num <- s_num + num_v[i]
    s_den <- s_den + den_v[i]
    prev_day <- days[i]
  }
  data.table::data.table(match_date = d$match_date, alpha = alpha)
}


#' Compute strictly causal as-of EB Finishing and GK Shot-Stopping per 90
#'
#' Computes the two exact post-shot components of the football goal-margin
#' telescoping identity strictly as-of \code{reference_date}
#' (\code{match_date <= reference_date}, zero future leakage):
#' \enumerate{
#'   \item \strong{\code{panna_finishing}} (outfielders only; \code{0} for GKs):
#'     Time-decayed Gamma-Poisson Empirical Bayes conversion skill
#'     (\code{npgoals} vs era-calibrated \code{npxg}, prior strength \code{k_fin},
#'     4-year half-life) multiplied by each player's 1-year recency-weighted
#'     expected non-penalty goals per 90 (\code{exp_npg_r / (m90_r + rate_prior_90s)}).
#'   \item \strong{\code{panna_gsaa}} (goalkeepers only; \code{0} for outfielders):
#'     Time-decayed Gamma-Poisson Empirical Bayes shot-stopping skill
#'     (\code{goals_conceded} vs era-calibrated \code{xgot_faced}, prior strength
#'     \code{k_gk} in calibrated expected goals conceded, 4-year half-life),
#'     evaluated at the league-average GK workload (\code{avg_gc_p90}) so keepers
#'     behind strong defenses are not penalized for facing fewer shots.
#' }
#'
#' Both components follow \code{panna}'s \strong{positive = good} sign convention
#' and decay smoothly toward \code{0} over elapsed cross-league inactivity via
#' \code{inactivity_halflife_days} / \code{inactivity_grace_days}.
#'
#' @param match_xmetrics Per-player-match xMetrics data.frame/data.table
#'   (\code{opta_xmetrics_bymatch.parquet}) with \code{player_id},
#'   \code{match_id}, \code{minutes}, \code{shots}, \code{npgoals}, \code{npxg},
#'   \code{xgot_faced}, \code{goals_conceded} (and optionally \code{match_date}).
#' @param match_dates Optional data.frame/data.table with \code{match_id} and
#'   \code{match_date} used when \code{match_xmetrics} lacks \code{match_date}.
#' @param reference_date As-of \code{Date}; rows with \code{match_date > reference_date}
#'   are strictly excluded. Defaults to \code{max(match_date)}.
#' @param all_lineups Optional cross-league lineups table used both to identify
#'   goalkeepers strictly \code{<= reference_date} (when \code{gk_player_ids} is
#'   \code{NULL}) and to avoid misclassifying cross-league transfers as inactivity.
#' @param gk_player_ids Optional character vector of goalkeeper \code{player_id}s.
#' @param k_fin Gamma-Poisson prior strength for outfielder finishing in
#'   calibrated expected non-penalty goals (default \code{CAREER_PANNA_FINISHING_K} = 50).
#' @param k_gk Gamma-Poisson prior strength for GK shot-stopping in calibrated
#'   expected goals conceded (default \code{CAREER_PANNA_GSAA_K} = 200).
#' @param half_life_days Exponential decay half-life in days for finishing &
#'   shot-stopping skill (default \code{CAREER_PANNA_FIN_GSAA_HALFLIFE_DAYS} = 1460).
#' @param rate_half_life_days Half-life in days for outfielder expected-xG rate
#'   per 90 (default \code{CAREER_PANNA_FIN_RATE_HALFLIFE_DAYS} = 365).
#' @param cal_half_life_days Half-life in days for strictly causal daily EMA
#'   era calibration (default \code{CAREER_PANNA_CAL_HALFLIFE_DAYS} = 365).
#' @param rate_prior_90s Prior 90-minute appearances shrinking cameo shot rates
#'   toward 0 (default \code{CAREER_PANNA_FIN_RATE_PRIOR_90S} = 3.0).
#' @param inactivity_halflife_days Inactivity decay half-life in days after
#'   \code{inactivity_grace_days} (default \code{365}; \code{NULL}/\code{Inf} disables).
#' @param inactivity_grace_days Grace period in days before inactivity decay
#'   begins (default \code{180}).
#' @return List with \code{ratings} (\code{data.table} with \code{player_id},
#'   \code{panna_finishing}, \code{panna_gsaa}) and \code{metadata}.
#' @keywords internal
compute_career_finishing_gsaa <- function(match_xmetrics,
                                          match_dates = NULL,
                                          reference_date = NULL,
                                          all_lineups = NULL,
                                          gk_player_ids = NULL,
                                          k_fin = CAREER_PANNA_FINISHING_K,
                                          k_gk = CAREER_PANNA_GSAA_K,
                                          half_life_days = CAREER_PANNA_FIN_GSAA_HALFLIFE_DAYS,
                                          rate_half_life_days = CAREER_PANNA_FIN_RATE_HALFLIFE_DAYS,
                                          cal_half_life_days = CAREER_PANNA_CAL_HALFLIFE_DAYS,
                                          rate_prior_90s = CAREER_PANNA_FIN_RATE_PRIOR_90S,
                                          inactivity_halflife_days = 365,
                                          inactivity_grace_days = 180) {
  empty_res <- list(
    ratings = data.table::data.table(
      player_id = character(0),
      panna_finishing = numeric(0),
      panna_gsaa = numeric(0)
    ),
    metadata = list(
      reference_date = if (is.null(reference_date)) as.Date(NA) else as.Date(reference_date),
      k_fin = k_fin, k_gk = k_gk, n_gk = 0L, avg_gc_p90 = NA_real_,
      r_sh = NA_real_, r_gk = NA_real_
    )
  )
  if (is.null(match_xmetrics) || nrow(match_xmetrics) == 0L) return(empty_res)

  stopifnot(is.numeric(k_fin), length(k_fin) == 1L, k_fin > 0)
  stopifnot(is.numeric(k_gk), length(k_gk) == 1L, k_gk > 0)
  stopifnot(is.numeric(half_life_days), length(half_life_days) == 1L, half_life_days > 0)
  stopifnot(is.numeric(rate_half_life_days), length(rate_half_life_days) == 1L, rate_half_life_days > 0)
  stopifnot(is.numeric(rate_prior_90s), length(rate_prior_90s) == 1L, rate_prior_90s >= 0)

  xm <- data.table::as.data.table(match_xmetrics)
  req_cols <- c("player_id", "match_id")
  miss <- setdiff(req_cols, names(xm))
  if (length(miss) > 0L) {
    cli::cli_abort("{.arg match_xmetrics} missing required column(s): {.val {miss}}.")
  }

  # Extract narrow working table (avoid mutating caller's data.table)
  n_raw <- nrow(xm)
  get_num <- function(col, default = NA_real_) {
    if (col %in% names(xm)) as.numeric(xm[[col]]) else rep(default, n_raw)
  }
  xsub <- data.table::data.table(
    player_id      = as.character(xm$player_id),
    match_id       = as.character(xm$match_id),
    minutes        = get_num("minutes", 90),
    shots          = get_num("shots", 0),
    npgoals        = get_num("npgoals", NA_real_),
    npxg           = get_num("npxg", NA_real_),
    xgot_faced     = get_num("xgot_faced", NA_real_),
    goals_conceded = get_num("goals_conceded", NA_real_)
  )

  if ("match_date" %in% names(xm)) {
    md_raw <- xm$match_date
    xsub[, match_date := if (inherits(md_raw, "Date")) md_raw else as.Date(substr(as.character(md_raw), 1L, 10L))]
  } else if (!is.null(match_dates)) {
    md <- data.table::as.data.table(match_dates)
    md_c <- if (inherits(md$match_date, "Date")) md$match_date else as.Date(substr(as.character(md$match_date), 1L, 10L))
    md_u <- unique(data.table::data.table(match_id = as.character(md$match_id), match_date = md_c)[!is.na(match_date)],
                   by = "match_id")
    xsub[md_u, match_date := i.match_date, on = "match_id"]
  } else {
    cli::cli_abort("Supply {.arg match_dates} or include a {.field match_date} column in {.arg match_xmetrics}.")
  }

  xsub <- xsub[!is.na(player_id) & !is.na(match_date)]
  if (nrow(xsub) == 0L) return(empty_res)

  if (is.null(reference_date)) {
    reference_date <- max(xsub$match_date, na.rm = TRUE)
  }
  reference_date <- as.Date(reference_date)
  xsub <- xsub[match_date <= reference_date]
  if (nrow(xsub) == 0L) return(empty_res)

  # Identify goalkeepers strictly <= reference_date
  if (is.null(gk_player_ids)) {
    if (!is.null(all_lineups) && nrow(all_lineups) > 0L) {
      gk_player_ids <- .identify_gk_player_ids(all_lineups, reference_date = reference_date)
    } else {
      gk_player_ids <- unique(xsub[!is.na(xgot_faced) & xgot_faced > 0, player_id])
    }
  } else {
    gk_player_ids <- unique(as.character(gk_player_ids))
  }

  ln2 <- log(2)

  # Strictly causal daily EMA calibration factors (< match_date)
  sh_daily <- xsub[!is.na(npxg) & npxg > 0 & !is.na(npgoals) & !is.na(shots) & shots > 0,
                   .(num = sum(npgoals), den = sum(npxg)), by = match_date]
  a_sh <- .compute_causal_daily_alpha(sh_daily, halflife_days = cal_half_life_days,
                                      min_den = 200, default_val = 1.0)
  gk_daily <- xsub[!is.na(xgot_faced) & xgot_faced > 0 & !is.na(goals_conceded),
                   .(num = sum(goals_conceded), den = sum(xgot_faced)), by = match_date]
  a_gk <- .compute_causal_daily_alpha(gk_daily, halflife_days = cal_half_life_days,
                                      min_den = 200, default_val = 0.90)

  xsub[a_sh, .a_sh_t := i.alpha, on = "match_date"]
  xsub[is.na(.a_sh_t), .a_sh_t := 1.0]
  xsub[a_gk, .a_gk_t := i.alpha, on = "match_date"]
  xsub[is.na(.a_gk_t), .a_gk_t := 0.90]

  # Precompute vectorized decay weights outside by = player_id
  age_d <- pmax(0, as.numeric(reference_date - xsub$match_date))
  xsub[, `:=`(
    .w_sk = if (is.finite(half_life_days)) exp(-ln2 * age_d / half_life_days) else 1.0,
    .w_rt = if (is.finite(rate_half_life_days)) exp(-ln2 * age_d / rate_half_life_days) else 1.0,
    .ok_sh = !is.na(npxg) & npxg > 0 & !is.na(npgoals) & !is.na(shots) & shots > 0
  )]

  # 1. Outfield EB Finishing per 90 (GKs strictly 0)
  fin_src <- xsub[!is.na(minutes) & is.finite(minutes) & minutes > 0]
  fin_agg <- data.table::data.table(
    player_id = character(0), panna_finishing = numeric(0), last_d = as.Date(character(0))
  )
  r_sh <- 1.0
  if (nrow(fin_src) > 0L) {
    fin_src[, `:=`(
      .wg     = data.table::fifelse(.ok_sh, .w_sk * npgoals, 0),
      .wexg   = data.table::fifelse(.ok_sh, .w_sk * npxg * .a_sh_t, 0),
      .wexg_r = data.table::fifelse(.ok_sh, .w_rt * npxg * .a_sh_t, 0),
      .wm_r   = .w_rt * (minutes / 90)
    )]
    fin_agg <- fin_src[, .(
      .g_d   = sum(.wg),
      .exg_d = sum(.wexg),
      .exg_r = sum(.wexg_r),
      .m90_r = sum(.wm_r),
      last_d = max(match_date)
    ), by = player_id]
    tot_exg <- sum(fin_agg$.exg_d)
    r_sh <- if (tot_exg > 100 && sum(fin_agg$.g_d) > 0) sum(fin_agg$.g_d) / tot_exg else 1.0
    fin_agg[, .skill_mult := ((k_fin * r_sh + .g_d) / (k_fin + .exg_d)) / r_sh]
    fin_agg[, panna_finishing := (.skill_mult - 1.0) * (.exg_r / (.m90_r + rate_prior_90s))]
    fin_agg[!is.finite(panna_finishing), panna_finishing := 0.0]
    if (length(gk_player_ids) > 0L) {
      fin_agg[player_id %chin% gk_player_ids, panna_finishing := 0.0]
    }
  }

  # 2. GK EB Shot-Stopping GSAA per 90 (outfielders strictly 0)
  gk_src <- if (length(gk_player_ids) > 0L) {
    xsub[player_id %chin% gk_player_ids & !is.na(xgot_faced) & !is.na(goals_conceded) &
           !is.na(minutes) & is.finite(minutes) & minutes > 0]
  } else {
    xsub[0L]
  }
  gk_agg <- data.table::data.table(
    player_id = character(0), panna_gsaa = numeric(0), last_d = as.Date(character(0))
  )
  r_gk <- 1.0
  avg_gc_p90 <- 1.35
  if (nrow(gk_src) > 0L) {
    tot_gk_90 <- sum(gk_src$minutes) / 90
    if (tot_gk_90 > 0) avg_gc_p90 <- sum(gk_src$goals_conceded) / tot_gk_90
    gk_src[, `:=`(
      .wgc  = .w_sk * goals_conceded,
      .wegc = .w_sk * xgot_faced * .a_gk_t
    )]
    gk_agg <- gk_src[, .(
      .gc_d  = sum(.wgc),
      .egc_d = sum(.wegc),
      last_d = max(match_date)
    ), by = player_id]
    tot_egc <- sum(gk_agg$.egc_d)
    r_gk <- if (tot_egc > 100 && sum(gk_agg$.gc_d) > 0) sum(gk_agg$.gc_d) / tot_egc else 1.0
    gk_agg[, .conc_mult := ((k_gk * r_gk + .gc_d) / (k_gk + .egc_d)) / r_gk]
    gk_agg[, panna_gsaa := (1.0 - .conc_mult) * avg_gc_p90]
    gk_agg[!is.finite(panna_gsaa), panna_gsaa := 0.0]
  }

  # 3. Cross-league inactivity decay matching career_panna
  if (!is.null(inactivity_halflife_days) && is.finite(inactivity_halflife_days)) {
    lu_last <- NULL
    if (!is.null(all_lineups) && nrow(all_lineups) > 0L) {
      lu <- data.table::as.data.table(all_lineups)
      if (all(c("player_id", "match_date") %in% names(lu))) {
        md_lu <- if (inherits(lu$match_date, "Date")) lu$match_date else as.Date(substr(as.character(lu$match_date), 1L, 10L))
        mins_lu <- if ("minutes_played" %in% names(lu)) as.numeric(lu$minutes_played) else rep(1, nrow(lu))
        ok_lu <- !is.na(md_lu) & md_lu <= reference_date & is.finite(mins_lu) & mins_lu > 0
        if (any(ok_lu)) {
          lu_last <- data.table::data.table(
            player_id = as.character(lu$player_id[ok_lu]),
            .lu_last = md_lu[ok_lu]
          )[, .(.lu_last = max(.lu_last)), by = player_id]
        }
      }
    }
    if (nrow(fin_agg) > 0L) {
      if (!is.null(lu_last)) {
        fin_agg[lu_last, last_d := pmax(last_d, i..lu_last, na.rm = TRUE), on = "player_id"]
      }
      fin_agg[, .inact := 0.5 ^ (pmax(0, as.numeric(reference_date - last_d) - inactivity_grace_days) / inactivity_halflife_days)]
      fin_agg[, panna_finishing := panna_finishing * .inact]
    }
    if (nrow(gk_agg) > 0L) {
      if (!is.null(lu_last)) {
        gk_agg[lu_last, last_d := pmax(last_d, i..lu_last, na.rm = TRUE), on = "player_id"]
      }
      gk_agg[, .inact := 0.5 ^ (pmax(0, as.numeric(reference_date - last_d) - inactivity_grace_days) / inactivity_halflife_days)]
      gk_agg[, panna_gsaa := panna_gsaa * .inact]
    }
  }

  out <- merge(
    fin_agg[, .(player_id, panna_finishing)],
    gk_agg[, .(player_id, panna_gsaa)],
    by = "player_id", all = TRUE
  )
  out[is.na(panna_finishing), panna_finishing := 0.0]
  out[is.na(panna_gsaa), panna_gsaa := 0.0]

  list(
    ratings = out[],
    metadata = list(
      reference_date = reference_date,
      k_fin = k_fin,
      k_gk = k_gk,
      n_gk = length(gk_player_ids),
      avg_gc_p90 = avg_gc_p90,
      r_sh = r_sh,
      r_gk = r_gk
    )
  )
}


#' Fit career-trait Panna (decay-weighted multi-season xRAPM)
#'
#' Pools every splint across all seasons into one ridge plus-minus fit, weighting
#' each observation by exponential recency decay, and shrinks toward the
#' career-trait skill-SPM prior. Yields one rating per player as of
#' \code{reference_date} — the "how good is this player / next-game impact" trait
#' (parallel to EPR/PSR), distinct from the per-season \code{xrapm} contribution.
#'
#' @param splint_data Splint list (as in \code{cache-opta/03_splints.rds}); needs
#'   \code{splints} with \code{match_id}.
#' @param match_dates data.frame/data.table with \code{match_id} + \code{match_date}
#'   (e.g. from \code{opta_fixtures.parquet}); gives each splint its age for decay.
#' @param skill_spm Skills-pipeline SPM object (as in
#'   \code{cache-skills/03_skill_spm.rds}); its \code{offense_spm_ratings$offense_spm}
#'   and \code{defense_spm_ratings$defense_spm} (by \code{player_id}) are the prior.
#'   Ignored if \code{offense_prior}/\code{defense_prior} are supplied directly.
#' @param halflife_days Recency half-life in days: weight \code{= 0.5 ^ (age_days /
#'   halflife_days)}. Default 365 (~1 year) — tuned via \code{optimize_panna_decay}
#'   on held-out match prediction (365d was the best, monotone "shorter is better";
#'   the objective is near-flat, like EPR's, so the exact value is non-critical and
#'   365 matches the "best guess of next game" intent). 2026-06-09.
#' @param reference_date "As of" Date for ages; default = latest \code{match_date}.
#' @param min_minutes Minimum career minutes to be rated (else replacement pool).
#' @param nfolds CV folds for the ridge fit.
#' @param offense_prior,defense_prior Optional named (by \code{player_id}) prior
#'   vectors that override \code{skill_spm}.
#' @param fixed_lambda Optional single ridge lambda (skips \code{cv.glmnet}).
#'   Default \code{NULL} = cross-validated.
#' @param lambda_formula Optional \code{function(n_obs)} returning a lambda; used
#'   only when \code{fixed_lambda} is \code{NULL}. The as-of-date snapshot build
#'   passes the sample-size formula (\code{16.67 * n_obs^-0.58}) so each reference
#'   date gets a sample-appropriate lambda without re-running CV. \code{n_obs} is
#'   the count of valid (finite) splint observations actually fed to the fit (or
#'   Kish effective sample size when \code{use_neff_lambda = TRUE}).
#' @param prior_halflife_days Half-life (days) for decaying inactive players'
#'   priors toward `0` once `days_since_last > prior_grace_days`. Defaults to
#'   `halflife_days` (365d) so retired players' priors decay alongside their
#'   splint weights instead of freezing permanently at their last active season.
#'   Set `NULL` or `Inf` to disable prior inactivity decay.
#' @param prior_grace_days Inactivity grace period (days) before prior decay
#'   begins (default `180`, leaving active/offseason players untouched).
#' @param dob Optional DOB lookup (named \code{Date} vector keyed by
#'   \code{player_id}, or data.frame with \code{player_id} and \code{dob}). Used
#'   when \code{apply_age_curve = TRUE}.
#' @param apply_age_curve Logical; if \code{TRUE}, applies the OOS-validated
#'   additive longitudinal concave age-curve delta (\code{\link{apply_concave_age_delta}})
#'   using Unbiased EMA-Lag (\code{age_mode = "ema_lag"}, default) or gap-only
#'   (\code{age_mode = "gap"}). Default \code{FALSE} for backwards compatibility.
#'   Players missing DOB gracefully receive a \code{0} delta.
#' @param age_mode Character; \code{"ema_lag"} (default: \code{mu_age(a_now) -
#'   mu_age_bar_ema} weighted by each player's splint decay weights, with
#'   \code{all_lineups} and gap-only fallback) or \code{"gap"} (legacy gap-only
#'   \code{mu_age(a_now) - mu_age(a_last)}).
#' @param all_lineups Optional cross-league lineups table passed to
#'   \code{.compute_player_last_match_date()} (and used as EMA-lag fallback when
#'   \code{apply_age_curve = TRUE}, and to identify goalkeepers strictly
#'   \code{<= reference_date} when \code{gk_player_ids} is \code{NULL}).
#' @param def_penalty_mult,gk_player_ids,gk_off_penalty_mult,gk_def_penalty_mult
#'   Residual-variance lambda coupling parameters passed through to
#'   \code{\link{fit_rapm_with_prior}} (all default to \code{1.0} / \code{NULL}
#'   for backward compatibility; see \code{xrapm_coupled_config()}).
#' @param prior_scale_off,prior_scale_def,prior_scale_gk_off,prior_scale_gk_def
#'   Optional per-block prior de-attenuation multipliers passed through to
#'   \code{\link{fit_rapm_with_prior}} (default \code{1.0}).
#' @param use_neff_lambda Logical; when \code{TRUE} and \code{lambda_formula}
#'   is used without an explicit \code{fixed_lambda}, evaluates
#'   \code{lambda_neff_mult * lambda_formula(.n_obs_eff(rapm_data))} using Kish
#'   effective sample size instead of raw observation count (default \code{FALSE}).
#' @param lambda_neff_mult Positive multiplier applied when
#'   \code{use_neff_lambda = TRUE} (default \code{1.0}; OOS-validated value
#'   \code{XRAPM_LAMBDA_NEFF_MULT} = \code{2.0}).
#' @param match_xmetrics Optional per-player-match xMetrics table
#'   (\code{opta_xmetrics_bymatch.parquet}). When supplied and
#'   \code{include_finishing_gsaa = TRUE}, adds strictly as-of
#'   (\code{<= reference_date}) era-calibrated Gamma-Poisson EB Finishing
#'   (\code{panna_finishing}, outfielders) and GK Shot-Stopping
#'   (\code{panna_gsaa}, goalkeepers) via \code{\link{compute_career_finishing_gsaa}}
#'   so \code{panna = panna_xg + panna_finishing + panna_gsaa} captures total
#'   goal impact while preserving pre-shot \code{panna_xg},
#'   \code{panna_xg_offense}, and \code{panna_xg_defense}.
#' @param include_finishing_gsaa Logical; defaults to \code{!is.null(match_xmetrics)}.
#' @param k_fin,k_gk,fin_gsaa_halflife_days Parameters forwarded to
#'   \code{\link{compute_career_finishing_gsaa}}.
#'
#' @return List with \code{model} (the xRAPM fit), \code{ratings} (data.table:
#'   \code{player_id, player_name, panna, panna_offense, panna_defense,
#'   panna_xg, panna_xg_offense, panna_xg_defense, panna_finishing, panna_gsaa,
#'   total_minutes}), \code{halflife_days}, \code{reference_date}, and
#'   \code{finishing_gsaa_metadata}.
#' @keywords internal
fit_career_rapm <- function(splint_data, match_dates, skill_spm = NULL,
                            halflife_days = 365, reference_date = NULL,
                            min_minutes = 200, nfolds = 5,
                            offense_prior = NULL, defense_prior = NULL,
                            fixed_lambda = NULL, lambda_formula = NULL,
                            prior_halflife_days = halflife_days,
                            prior_grace_days = 180,
                            dob = NULL,
                            apply_age_curve = FALSE,
                            age_mode = c("ema_lag", "gap"),
                            all_lineups = NULL,
                            def_penalty_mult = 1.0,
                            gk_player_ids = NULL,
                            gk_off_penalty_mult = 1.0,
                            gk_def_penalty_mult = 1.0,
                            prior_scale_off = 1.0,
                            prior_scale_def = 1.0,
                            prior_scale_gk_off = prior_scale_off,
                            prior_scale_gk_def = prior_scale_def,
                            use_neff_lambda = FALSE,
                            lambda_neff_mult = 1.0,
                            match_xmetrics = NULL,
                            include_finishing_gsaa = !is.null(match_xmetrics),
                            k_fin = CAREER_PANNA_FINISHING_K,
                            k_gk = CAREER_PANNA_GSAA_K,
                            fin_gsaa_halflife_days = CAREER_PANNA_FIN_GSAA_HALFLIFE_DAYS) {
  stopifnot(is.list(splint_data), !is.null(splint_data$splints), halflife_days > 0)
  age_mode <- match.arg(age_mode)

  md <- data.table::as.data.table(match_dates)
  md <- unique(md[, .(match_id, match_date = as.Date(match_date))][!is.na(match_date)],
               by = "match_id")

  # 1. Pooled (all-season) design matrix — same builder as the per-season fit.
  rapm_data <- prepare_rapm_data(splint_data, min_minutes = min_minutes,
                                 include_covariates = TRUE)

  # 2. Per-observation recency decay, composed into the existing minutes weights.
  row_md <- data.table::data.table(match_id = rapm_data$row_data$match_id)
  row_md[md, match_date := i.match_date, on = "match_id"]
  if (is.null(reference_date)) reference_date <- max(row_md$match_date, na.rm = TRUE)
  reference_date <- as.Date(reference_date)
  age_days <- as.numeric(reference_date - row_md$match_date)
  n_missing <- sum(is.na(age_days))
  # Undated splints -> oldest observed age (heaviest decay) so they can't dominate.
  if (n_missing > 0) age_days[is.na(age_days)] <- max(age_days, na.rm = TRUE)
  decay <- 0.5 ^ (age_days / halflife_days)
  rapm_data$weights <- rapm_data$weights * decay
  cli::cli_alert_info(paste0(
    "Career decay: halflife {halflife_days}d | ref {as.character(reference_date)} | ",
    "age {round(min(age_days))}-{round(max(age_days))}d | ",
    "weight x{round(min(decay), 3)}-{round(max(decay), 3)} | undated rows: {n_missing}"))

  # 3. Career-trait prior from the skill-SPM (or caller-supplied vectors).
  if (is.null(offense_prior) || is.null(defense_prior)) {
    if (is.null(skill_spm)) {
      stop("Provide `skill_spm`, or both `offense_prior` and `defense_prior`.")
    }
    or <- data.table::as.data.table(skill_spm$offense_spm_ratings)
    dr <- data.table::as.data.table(skill_spm$defense_spm_ratings)
    offense_prior <- stats::setNames(or$offense_spm, or$player_id)
    # sign convention (Pete, 2026-09-04): defense_spm is positive=good
    # (trained on the flipped `defense` column, 05_spm.R), but
    # fit_rapm_with_prior()'s internal fitting math needs the raw scale
    # (bad=positive) -- negate here, same fix as build_prior_vector(negate=
    # TRUE) elsewhere. This path builds defense_prior manually rather than
    # via build_prior_vector(), so it needs its own negation.
    defense_prior <- -stats::setNames(dr$defense_spm, dr$player_id)
  }

  # 3b. Decay frozen priors toward 0 over elapsed player inactivity so retired
  #     players do not remain permanently pinned at their last-season skill-SPM.
  last_dates <- NULL
  if ((!is.null(prior_halflife_days) && is.finite(prior_halflife_days)) ||
      isTRUE(apply_age_curve)) {
    last_dates <- .compute_player_last_match_date(
      splint_data, md, reference_date = reference_date, skill_spm = skill_spm,
      all_lineups = all_lineups
    )
  }
  if (!is.null(prior_halflife_days) && is.finite(prior_halflife_days)) {
    if (length(last_dates) > 0L) {
      offense_prior <- decay_prior_by_inactivity(
        offense_prior, last_dates, reference_date,
        halflife_days = prior_halflife_days, grace_days = prior_grace_days
      )
      defense_prior <- decay_prior_by_inactivity(
        defense_prior, last_dates, reference_date,
        halflife_days = prior_halflife_days, grace_days = prior_grace_days
      )
      days_inactive <- as.numeric(reference_date - last_dates[names(offense_prior)])
      n_decayed <- sum(!is.na(days_inactive) & days_inactive > prior_grace_days)
      cli::cli_alert_info(paste0(
        "Prior inactivity decay: grace {prior_grace_days}d | halflife {prior_halflife_days}d | ",
        "decayed {n_decayed} of {length(offense_prior)} priors"))
    }
  }

  # Resolve leak-free GK IDs strictly <= reference_date when GK coupling or
  # GK-specific prior scaling is requested and gk_player_ids wasn't passed.
  needs_gk <- (gk_off_penalty_mult != 1.0) || (gk_def_penalty_mult != 1.0) ||
    (prior_scale_gk_off != prior_scale_off) || (prior_scale_gk_def != prior_scale_def)
  if (is.null(gk_player_ids) && needs_gk && !is.null(all_lineups)) {
    gk_player_ids <- .identify_gk_player_ids(all_lineups, reference_date = reference_date)
  }

  # 4. Fit career xRAPM = Panna. Derive lambda from the sample-size formula when
  #    requested (and no explicit fixed_lambda), using either raw n_obs or Kish
  #    effective sample size n_eff (when use_neff_lambda = TRUE).
  if (is.null(fixed_lambda) && !is.null(lambda_formula)) {
    if (isTRUE(use_neff_lambda)) {
      n_eff <- .n_obs_eff(rapm_data, use_weights = TRUE)
      fixed_lambda <- lambda_neff_mult * lambda_formula(n_eff)
      cli::cli_alert_info(
        "Fixed lambda from Kish n_eff: n_eff={round(n_eff)} (x{lambda_neff_mult}) -> lambda={round(fixed_lambda, 5)}")
    } else {
      n_obs <- sum(!is.na(rapm_data$y) & is.finite(rapm_data$y))
      fixed_lambda <- lambda_formula(n_obs)
      cli::cli_alert_info(
        "Fixed lambda from formula: n_obs={n_obs} -> lambda={round(fixed_lambda, 5)}")
    }
  }
  model <- fit_rapm_with_prior(
    rapm_data, offense_prior = offense_prior,
    defense_prior = defense_prior, alpha = 0,
    nfolds = nfolds, use_weights = TRUE,
    penalize_covariates = FALSE,
    fixed_lambda = fixed_lambda,
    def_penalty_mult = def_penalty_mult,
    gk_player_ids = gk_player_ids,
    gk_off_penalty_mult = gk_off_penalty_mult,
    gk_def_penalty_mult = gk_def_penalty_mult,
    prior_scale_off = prior_scale_off,
    prior_scale_def = prior_scale_def,
    prior_scale_gk_off = prior_scale_gk_off,
    prior_scale_gk_def = prior_scale_gk_def
  )

  ratings <- data.table::as.data.table(extract_xrapm_ratings(model))
  data.table::setnames(ratings, c("xrapm", "offense", "defense"),
                       c("panna", "panna_offense", "panna_defense"),
                       skip_absent = TRUE)

  if (isTRUE(apply_age_curve) && !is.null(dob)) {
    mu_ema_tbl <- NULL
    decay_tau <- halflife_days / log(2)
    if (identical(age_mode, "ema_lag") && !is.null(splint_data$players) && nrow(splint_data$players) > 0L) {
      pl_hist <- data.table::as.data.table(splint_data$players)
      if ("match_id" %in% names(pl_hist)) {
        pl_hist <- pl_hist[, .(
          player_id = as.character(player_id),
          match_id = match_id,
          overlap_minutes = if ("overlap_minutes" %in% names(pl_hist)) as.numeric(overlap_minutes) else 90
        )]
        pl_hist[md, match_date := i.match_date, on = "match_id"]
      } else if ("splint_id" %in% names(pl_hist)) {
        sp_m <- data.table::as.data.table(splint_data$splints)[, .(splint_id, match_id)]
        sp_m[md, match_date := i.match_date, on = "match_id"]
        pl_hist <- pl_hist[, .(
          player_id = as.character(player_id),
          splint_id = splint_id,
          overlap_minutes = if ("overlap_minutes" %in% names(pl_hist)) as.numeric(overlap_minutes) else 90
        )]
        pl_hist[sp_m, match_date := i.match_date, on = "splint_id"]
      }
      if ("match_date" %in% names(pl_hist)) {
        mu_ema_tbl <- compute_player_mu_age_ema(
          pl_hist, dob = dob, reference_date = reference_date,
          decay_days = decay_tau, strict_before = FALSE
        )
      }
    }
    ratings <- apply_concave_age_delta(
      ratings, dob = dob, last_dates = last_dates,
      reference_date = reference_date,
      mu_age_ema = mu_ema_tbl,
      match_history = if (identical(age_mode, "ema_lag")) all_lineups else NULL,
      decay_days = decay_tau
    )
  }

  # Snapshot pre-shot xG components before adding post-shot conversion terms.
  ratings[, `:=`(
    panna_xg = panna,
    panna_xg_offense = panna_offense,
    panna_xg_defense = panna_defense,
    panna_finishing = 0.0,
    panna_gsaa = 0.0
  )]

  fg_meta <- NULL
  if (isTRUE(include_finishing_gsaa) && !is.null(match_xmetrics)) {
    fg_res <- compute_career_finishing_gsaa(
      match_xmetrics = match_xmetrics,
      match_dates = md,
      reference_date = reference_date,
      all_lineups = all_lineups,
      gk_player_ids = gk_player_ids,
      k_fin = k_fin,
      k_gk = k_gk,
      half_life_days = fin_gsaa_halflife_days,
      inactivity_halflife_days = prior_halflife_days,
      inactivity_grace_days = prior_grace_days
    )
    fg_meta <- fg_res$metadata
    if (nrow(fg_res$ratings) > 0L) {
      ratings[fg_res$ratings, `:=`(
        panna_finishing = data.table::fcoalesce(i.panna_finishing, 0.0),
        panna_gsaa = data.table::fcoalesce(i.panna_gsaa, 0.0)
      ), on = "player_id"]
      # Keep synthetic replacement pool strictly pre-shot (0 finishing / 0 GSAA)
      ratings[player_id == "replacement", `:=`(panna_finishing = 0.0, panna_gsaa = 0.0)]
      # Exact telescoping goal-impact identity:
      #   panna = panna_xg + panna_finishing + panna_gsaa
      ratings[, `:=`(
        panna_offense = panna_xg_offense + panna_finishing,
        panna_defense = panna_xg_defense + panna_gsaa
      )]
      ratings[, panna := panna_offense + panna_defense]
      data.table::setorder(ratings, -panna)
    }
  }

  list(model = model, ratings = ratings[],
       halflife_days = halflife_days, reference_date = reference_date,
       finishing_gsaa_metadata = fg_meta)
}


#' Tune the career-Panna decay half-life on held-out match prediction
#'
#' Temporal hold-out (mirrors \code{optimize_epr_decay}): fit career-Panna on
#' splints before \code{train_end = ref_date - holdout_days}, then predict the
#' held-out splints' xG-difference target and pick the half-life that minimises
#' weighted hold-out MSE. One shared design matrix is built once and row-subset so
#' train/hold-out columns stay aligned (so \code{predict()} is valid).
#'
#' @param splint_data,match_dates,skill_spm As in \code{\link{fit_career_rapm}}.
#' @param halflife_grid Half-lives (days) to evaluate.
#' @param ref_date "Today" of the test (Date). Default = latest match_date.
#' @param holdout_days Width of the hold-out window (days back from ref_date).
#' @param min_minutes,nfolds As in \code{\link{fit_career_rapm}}.
#'
#' @return List: \code{results} (data.table halflife_days/holdout_wmse, sorted),
#'   \code{best_halflife}, \code{ref_date}, \code{train_end}, \code{n_train},
#'   \code{n_holdout}.
#' @keywords internal
optimize_panna_decay <- function(splint_data, match_dates, skill_spm,
                                 halflife_grid = c(180, 365, 545, 730, 1095, 1460),
                                 ref_date = NULL, holdout_days = 150L,
                                 min_minutes = 200, nfolds = 5) {
  md <- data.table::as.data.table(match_dates)
  md <- unique(md[, .(match_id, match_date = as.Date(match_date))][!is.na(match_date)],
               by = "match_id")

  rapm_data <- prepare_rapm_data(splint_data, min_minutes = min_minutes,
                                 include_covariates = TRUE)
  X <- if (!is.null(rapm_data$X_full)) rapm_data$X_full else rapm_data$X
  y <- rapm_data$y
  w0 <- rapm_data$weights

  row_dt <- data.table::data.table(match_id = rapm_data$row_data$match_id)
  row_dt[md, mdate := i.match_date, on = "match_id"]
  if (is.null(ref_date)) ref_date <- max(row_dt$mdate, na.rm = TRUE)
  ref_date <- as.Date(ref_date)
  train_end <- ref_date - as.integer(holdout_days)

  valid <- !is.na(y) & is.finite(y) & !is.na(row_dt$mdate)
  train_idx <- which(valid & row_dt$mdate < train_end)
  hold_idx  <- which(valid & row_dt$mdate >= train_end & row_dt$mdate < ref_date)
  cli::cli_alert_info(paste0("Decay tuning: ref {as.character(ref_date)} | train_end ",
    "{as.character(train_end)} | train {length(train_idx)} | holdout {length(hold_idx)} splints"))
  if (length(hold_idx) < 200L) cli::cli_warn("Hold-out has only {length(hold_idx)} splints")

  or <- data.table::as.data.table(skill_spm$offense_spm_ratings)
  dr <- data.table::as.data.table(skill_spm$defense_spm_ratings)
  offense_prior_raw <- stats::setNames(or$offense_spm, or$player_id)
  # sign convention (Pete, 2026-09-04): see fit_career_rapm() above -- same
  # negation, same reason (defense_spm is positive=good, fit_rapm_with_prior()
  # needs the raw scale).
  defense_prior_raw <- -stats::setNames(dr$defense_spm, dr$player_id)
  last_dates <- .compute_player_last_match_date(
    splint_data, md, reference_date = train_end, skill_spm = skill_spm
  )

  age_train <- as.numeric(train_end - row_dt$mdate[train_idx])  # decay anchored at train_end
  Xh <- X[hold_idx, , drop = FALSE]; yh <- y[hold_idx]; wh <- w0[hold_idx]

  res <- data.table::rbindlist(lapply(halflife_grid, function(hl) {
    off_p <- if (length(last_dates) > 0L) {
      decay_prior_by_inactivity(offense_prior_raw, last_dates, train_end, halflife_days = hl)
    } else offense_prior_raw
    def_p <- if (length(last_dates) > 0L) {
      decay_prior_by_inactivity(defense_prior_raw, last_dates, train_end, halflife_days = hl)
    } else defense_prior_raw
    sub <- list(X_full = X[train_idx, , drop = FALSE], y = y[train_idx],
                weights = w0[train_idx] * (0.5 ^ (age_train / hl)),
                player_ids = rapm_data$player_ids,
                covariate_names = rapm_data$covariate_names,
                n_players = rapm_data$n_players,
                player_mapping = rapm_data$player_mapping)
    fit <- fit_rapm_with_prior(sub, off_p, def_p, alpha = 0,
                               nfolds = nfolds, use_weights = TRUE,
                               penalize_covariates = FALSE)
    yhat <- as.vector(stats::predict(fit, newx = Xh, s = "lambda.min")) +
      as.vector(Xh %*% fit$panna_metadata$prior_vec)
    mse <- stats::weighted.mean((yh - yhat)^2, wh)
    cli::cli_alert_success("halflife {hl}d -> holdout wMSE {round(mse, 6)}")
    data.table::data.table(halflife_days = hl, holdout_wmse = mse)
  }))

  list(results = res[order(holdout_wmse)],
       best_halflife = res$halflife_days[which.min(res$holdout_wmse)],
       ref_date = ref_date, train_end = train_end,
       n_train = length(train_idx), n_holdout = length(hold_idx))
}
