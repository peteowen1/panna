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
#' @return Named \code{Date} vector keyed by \code{player_id}.
#' @keywords internal
.compute_player_last_match_date <- function(splint_data, match_dates,
                                            reference_date = NULL,
                                            skill_spm = NULL) {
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
#'   the count of valid (finite) splint observations actually fed to the fit.
#' @param prior_halflife_days Half-life (days) for decaying inactive players'
#'   priors toward `0` once `days_since_last > prior_grace_days`. Defaults to
#'   `halflife_days` (365d) so retired players' priors decay alongside their
#'   splint weights instead of freezing permanently at their last active season.
#'   Set `NULL` or `Inf` to disable prior inactivity decay.
#' @param prior_grace_days Inactivity grace period (days) before prior decay
#'   begins (default `180`, leaving active/offseason players untouched).
#'
#' @return List with \code{model} (the xRAPM fit), \code{ratings} (data.table:
#'   \code{player_id, player_name, panna, panna_offense, panna_defense,
#'   total_minutes}), \code{halflife_days}, and \code{reference_date}.
#' @keywords internal
fit_career_rapm <- function(splint_data, match_dates, skill_spm = NULL,
                            halflife_days = 365, reference_date = NULL,
                            min_minutes = 200, nfolds = 5,
                            offense_prior = NULL, defense_prior = NULL,
                            fixed_lambda = NULL, lambda_formula = NULL,
                            prior_halflife_days = halflife_days,
                            prior_grace_days = 180) {
  stopifnot(is.list(splint_data), !is.null(splint_data$splints), halflife_days > 0)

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
  if (!is.null(prior_halflife_days) && is.finite(prior_halflife_days)) {
    last_dates <- .compute_player_last_match_date(
      splint_data, md, reference_date = reference_date, skill_spm = skill_spm
    )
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

  # 4. Fit career xRAPM = Panna. Derive lambda from the sample-size formula when
  #    requested (and no explicit fixed_lambda), using the actual valid-obs count.
  if (is.null(fixed_lambda) && !is.null(lambda_formula)) {
    n_obs <- sum(!is.na(rapm_data$y) & is.finite(rapm_data$y))
    fixed_lambda <- lambda_formula(n_obs)
    cli::cli_alert_info(
      "Fixed lambda from formula: n_obs={n_obs} -> lambda={round(fixed_lambda, 5)}")
  }
  model <- fit_rapm_with_prior(rapm_data, offense_prior = offense_prior,
                               defense_prior = defense_prior, alpha = 0,
                               nfolds = nfolds, use_weights = TRUE,
                               penalize_covariates = FALSE,
                               fixed_lambda = fixed_lambda)

  ratings <- data.table::as.data.table(extract_xrapm_ratings(model))
  data.table::setnames(ratings, c("xrapm", "offense", "defense"),
                       c("panna", "panna_offense", "panna_defense"),
                       skip_absent = TRUE)

  list(model = model, ratings = ratings[],
       halflife_days = halflife_days, reference_date = reference_date)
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
