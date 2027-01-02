# RAPM model fitting functions for panna package
#
# Fits Regularized Adjusted Plus-Minus models using ridge regression.

#' Ridge lambda for a RAPM fit from its sample size
#'
#' The panna#87 closed-form formula \code{16.67 * n^-0.58} (constants
#' \code{RAPM_LAMBDA_COEF} / \code{RAPM_LAMBDA_EXPONENT} in constants.R). The
#' one copy every RAPM stage uses, either as the fixed lambda or as the
#' centre of a cross-validation grid.
#'
#' @param n Number of valid observations (see \code{.n_obs_valid()}).
#' @return Numeric lambda.
#' @keywords internal
#' @noRd
rapm_lambda_from_n <- function(n) RAPM_LAMBDA_COEF * n^RAPM_LAMBDA_EXPONENT

#' Count the valid (non-NA, finite) responses in RAPM data
#'
#' Matches the count \code{fit_rapm()} / \code{fit_rapm_with_prior()} use
#' internally, so it is the right \code{n} for \code{rapm_lambda_from_n()}.
#'
#' @param rd RAPM data list with a \code{y} element.
#' @return Integer count.
#' @keywords internal
#' @noRd
.n_obs_valid <- function(rd) sum(!is.na(rd$y) & is.finite(rd$y))

#' Kish effective sample size for weighted RAPM observations
#'
#' Under exponential recency decay (e.g. 365-day half-life over 8 seasons), raw
#' \code{n_obs} dramatically overstates effective information because old
#' splints carry tiny weights. Kish's effective sample size
#' \eqn{n_{\text{eff}} = (\sum w_i)^2 / \sum w_i^2} over valid finite
#' observations matches the true variance scale for Ridge lambda coupling.
#'
#' @param rd RAPM data list with \code{y} and optional \code{weights}.
#' @param use_weights Logical; if \code{TRUE} (default) and \code{rd$weights}
#'   is present, computes weighted Kish \eqn{n_{\text{eff}}}; otherwise returns
#'   \code{.n_obs_valid(rd)}.
#' @return Numeric effective sample size.
#' @keywords internal
#' @noRd
.n_obs_eff <- function(rd, use_weights = TRUE) {
  valid <- !is.na(rd$y) & is.finite(rd$y)
  if (!isTRUE(use_weights) || is.null(rd$weights)) {
    return(as.numeric(sum(valid)))
  }
  w <- as.numeric(rd$weights[valid])
  w <- w[is.finite(w) & w > 0]
  if (length(w) == 0L) return(0)
  (sum(w)^2) / sum(w^2)
}

#' Sample-size Ridge lambda from Kish effective observations
#'
#' @param rd RAPM data list.
#' @param mult Positive multiplier applied to \code{rapm_lambda_from_n(n_eff)}
#'   (default \code{1.0}; use \code{XRAPM_LAMBDA_NEFF_MULT} = 2.0 for
#'   prior-residual xRAPM coupling).
#' @param use_weights Passed to \code{.n_obs_eff()}.
#' @return Numeric lambda.
#' @keywords internal
#' @noRd
rapm_lambda_from_neff <- function(rd, mult = 1.0, use_weights = TRUE) {
  stopifnot(is.numeric(mult), length(mult) == 1L, is.finite(mult), mult > 0)
  mult * rapm_lambda_from_n(.n_obs_eff(rd, use_weights = use_weights))
}

#' OOS-validated Residual-Variance Lambda Coupling configuration for xRAPM
#'
#' Returns the parameter bundle validated across 3 strict chronological OOS
#' seasons (2024, 2025, untouched 2026) for coupling block-specific Ridge
#' penalties (\code{offense}, \code{defense}, \code{GK offense},
#' \code{GK defense}) with de-attenuated Unified Unconstrained SPM priors.
#'
#' @return Named list of coupling and prior-scale parameters.
#' @keywords internal
#' @noRd
xrapm_coupled_config <- function() {
  list(
    def_penalty_mult = XRAPM_DEF_PENALTY_MULT,
    gk_off_penalty_mult = XRAPM_GK_OFF_PENALTY_MULT,
    gk_def_penalty_mult = XRAPM_GK_DEF_PENALTY_MULT,
    lambda_neff_mult = XRAPM_LAMBDA_NEFF_MULT,
    prior_scale_off = XRAPM_PRIOR_SCALE_OUTFIELD,
    prior_scale_def = XRAPM_PRIOR_SCALE_OUTFIELD,
    prior_scale_gk_off = XRAPM_PRIOR_SCALE_GK_OFF,
    prior_scale_gk_def = XRAPM_PRIOR_SCALE_GK_DEF
  )
}

#' Fit glmnet at a single pre-specified lambda (skips cross-validation)
#'
#' Used by the as-of-date career-Panna build, where the optimal lambda is
#' supplied by a sample-size formula (\code{lambda = 16.67 * n_obs^-0.58}) rather
#' than re-run via \code{cv.glmnet} for every reference date. Returns a
#' \code{glmnet} object augmented with \code{$lambda.min}/\code{$lambda.1se} set to
#' \code{fixed_lambda}, so downstream extractors (which read \code{model$lambda.min}
#' and \code{coef(model, s = lambda)}) work unchanged.
#'
#' A short decreasing lambda path is fit for warm-start numerical stability, then
#' coefficients are taken at \code{fixed_lambda} (which is in the path, so the
#' returned coefficients are the exact fitted point, not an interpolation).
#'
#' @keywords internal
#' @noRd
.glmnet_fixed_lambda <- function(x, y, weights, alpha, standardize,
                                 penalty_factor, fixed_lambda) {
  stopifnot(length(fixed_lambda) == 1, fixed_lambda > 0)
  lambda_path <- sort(unique(fixed_lambda * c(8, 4, 2, 1)), decreasing = TRUE)
  fit <- glmnet::glmnet(
    x = x, y = y, weights = weights, alpha = alpha,
    standardize = standardize, penalty.factor = penalty_factor,
    lambda = lambda_path
  )
  # Compatibility shim: downstream reads model$lambda.min / model$lambda.1se.
  fit$lambda.min <- fixed_lambda
  fit$lambda.1se <- fixed_lambda
  fit
}

#' Resolve covariate names and assert they occupy the LAST columns of X
#'
#' Both \code{fit_rapm()} and \code{fit_rapm_with_prior()} build their penalty
#' factor positionally as \code{c(rep(1, n_cols - n_cov), rep(0, n_cov))}. That
#' is only correct because \code{prepare_rapm_data()} cbinds player columns
#' first and covariates last (\code{rapm_matrix.R}, \code{do.call(cbind,
#' parts)}). Nothing enforced it, so a design-matrix column reorder would
#' silently penalize the covariates and leave player columns unpenalized --
#' distorting every rating with no error anywhere.
#'
#' Also unifies the field name. \code{fit_rapm()} read only
#' \code{$covariate_names} while \code{fit_rapm_with_prior()} fell back to
#' \code{$covariate_cols}, so the same test-shaped \code{rapm_data} had its
#' covariates penalized in one function and not the other.
#'
#' @param rapm_data The rapm_data list.
#' @param X The design matrix actually being fit (post NA-row filtering).
#' @return Character vector of covariate names (possibly empty).
#' @keywords internal
#' @noRd
.resolve_covariate_names <- function(rapm_data, X) {
  cov_names <- rapm_data$covariate_names %||% rapm_data$covariate_cols
  if (is.null(cov_names)) return(character(0))
  cov_names <- as.character(cov_names)
  n_cov <- length(cov_names)
  if (n_cov == 0) return(cov_names)

  n_cols <- ncol(X)
  if (n_cov > n_cols) {
    cli::cli_abort(c(
      "More covariates ({n_cov}) than design-matrix columns ({n_cols}).",
      "i" = "{.code rapm_data} is inconsistent with its own {.field X}/{.field X_full}."
    ))
  }
  tail_cols <- as.character(colnames(X)[seq.int(n_cols - n_cov + 1L, n_cols)])
  if (!identical(tail_cols, cov_names)) {
    cli::cli_abort(c(
      "Covariates must occupy the last {n_cov} column{?s} of the design matrix.",
      "x" = "Last column{?s} of {.field X}: {.field {tail_cols[seq_len(min(5L, n_cov))]}}.",
      "i" = "Declared covariates: {.field {cov_names[seq_len(min(5L, n_cov))]}}.",
      "i" = "The penalty factor is built positionally, so a reorder here would silently penalize the wrong columns."
    ))
  }
  cov_names
}


#' Fit RAPM model
#'
#' Fits ridge regression on the design matrix with:
#' - Target: xgf90 (xG FOR per 90) or gf90 (goals FOR per 90)
#' - Player columns: playerX_off, playerX_def
#' - Covariates: gd, gf, ga, avg_min, is_home
#'
#' The target type is determined by the rapm_data (set in prepare_rapm_data).
#'
#' @param rapm_data List from prepare_rapm_data
#' @param alpha Elastic net mixing parameter (0 = ridge, 1 = lasso)
#' @param nfolds Number of CV folds for lambda selection
#' @param use_weights Whether to use splint duration weights
#' @param standardize Whether to standardize predictors
#' @param penalize_covariates Whether to penalize covariate coefficients
#' @param parallel Whether to use parallel processing for CV folds
#' @param n_cores Number of cores (default: half of available)
#' @param fixed_lambda Optional single lambda value. When supplied, skips
#'   \code{cv.glmnet} and fits at this lambda directly (see
#'   \code{.glmnet_fixed_lambda}). Default \code{NULL} = cross-validated (current
#'   behaviour). Used by the as-of-date career-Panna build to avoid re-running CV
#'   for every reference date.
#' @param lambda_seq Optional explicit lambda sequence for \code{cv.glmnet}
#'   (its \code{lambda} argument). The panna#87 cloud path passes a short
#'   grid bracketing the closed-form lambda (e.g. \code{lam * 2^seq(3, -3,
#'   0.5)}) so lambda is chosen BY CV from the data — adapting to sample
#'   size, weights, and design — at a fraction of the default 100-lambda
#'   path's time/memory. Ignored when \code{fixed_lambda} is supplied.
#'
#' @return Fitted model with metadata
#' @family rapm
#' @export
fit_rapm <- function(rapm_data, alpha = 0, nfolds = 10,
                         use_weights = TRUE, standardize = FALSE,
                         penalize_covariates = FALSE,
                         parallel = TRUE, n_cores = NULL,
                         fixed_lambda = NULL, lambda_seq = NULL) {
  xy <- .rapm_prepare_xy(rapm_data, use_weights)
  X <- xy$X
  y <- xy$y
  weights <- xy$weights

  progress_msg(sprintf("Fitting RAPM: %d observations, %d columns",
                       length(y), ncol(X)))

  if (.rapm_register_parallel(parallel, fixed_lambda, n_cores)) {
    on.exit(doParallel::stopImplicitCluster(), add = TRUE)
  }

  # .resolve_covariate_names() ASSERTS covariates are the last columns, which
  # the positional penalty factor relies on.
  covariate_names <- .resolve_covariate_names(rapm_data, X)
  penalty_factor <- .rapm_penalty_factor(ncol(X), covariate_names,
                                         penalize_covariates)

  # Fit ridge regression: cross-validated, or at a single supplied lambda.
  cv_fit <- .rapm_glmnet(X, y, weights, alpha, standardize, nfolds, lambda_seq,
                         penalty_factor, parallel, fixed_lambda)

  # Add metadata
  target_type <- if (!is.null(rapm_data$target_type)) rapm_data$target_type else "xg"
  # FABLE-PRIOR-FIX-PLAN.md Step 5: mode carried through so extract_rapm_ratings()
  # can be mode-aware (mirrors fit_rapm_with_prior()'s panna_metadata$mode).
  # Defaults "od" for rapm_data built before the mode parameter existed.
  fit_mode <- if (!is.null(rapm_data$mode)) rapm_data$mode else "od"
  cv_fit$panna_metadata <- list(
    type = "rapm",
    target_type = target_type,
    mode = fit_mode,
    alpha = alpha,
    n_observations = length(y),
    # Count from player_ids, not n_players: player_ids includes the synthetic
    # "replacement" column (rapm_matrix.R) which n_players excludes, so the
    # old n_players-based count was off by 2 (od) / 1 (net).
    n_player_cols = length(rapm_data$player_ids) * (if (fit_mode == "net") 1L else 2L),
    n_covariates = length(covariate_names),
    lambda_min = cv_fit$lambda.min,
    lambda_1se = cv_fit$lambda.1se,
    player_mapping = rapm_data$player_mapping,
    player_ids = rapm_data$player_ids,
    covariate_names = covariate_names
  )

  target_desc <- if (target_type == "xg") "xG-based" else "Goals-based"
  if (is.null(fixed_lambda)) {
    # cvm is a weighted CV MSE when weights are used, so the R^2 denominator
    # must be the weighted variance of y -- unweighted var(y) understates the
    # denominator and overstates the printed fit quality.
    var_y <- if (!is.null(weights)) {
      mu_w <- stats::weighted.mean(y, weights)
      sum(weights * (y - mu_w)^2) / sum(weights)
    } else {
      stats::var(y)
    }
    progress_msg(sprintf("RAPM fit complete (%s). Lambda.min: %.4f, R^2: %.3f",
                         target_desc, cv_fit$lambda.min,
                         1 - cv_fit$cvm[cv_fit$lambda == cv_fit$lambda.min] /
                           var_y))
  } else {
    progress_msg(sprintf("RAPM fit complete (%s). Fixed lambda: %.4f (no CV)",
                         target_desc, fixed_lambda))
  }

  cv_fit
}


#' Extract RAPM ratings from fitted model
#'
#' Calculates player ratings as offense_coef - defense_coef (\code{mode = "od"},
#' default). Positive = good, negative = bad.
#'
#' Mode-aware (FABLE-PRIOR-FIX-PLAN.md Step 5, mirroring
#' \code{extract_xrapm_ratings()}'s F4 fix): a model fit against a \code{mode =
#' "net"} design (\code{\link{create_rapm_design_matrix}}/\code{\link{prepare_rapm_data}})
#' has only \verb{_net} coefficients -- there is no offense/defense split to
#' extract (D2: the target is zero-sum by construction, so an od-style split is
#' mechanically unidentified; confirmed empirically: fitting a true zero-sum
#' target in \code{mode = "od"} drives \code{cor(offense, defense)} to exactly
#' -1). In \code{mode = "net"}, \code{rapm} holds the single net coefficient and
#' \code{offense}/\code{defense} are \code{NA}. Detected via
#' \code{model$panna_metadata$mode} (defaults \code{"od"} for models fit before
#' this field existed).
#'
#' @param model Fitted RAPM model from fit_rapm
#' @param lambda Which lambda to use ("min" or "1se")
#'
#' @return Data frame with player ratings. In \code{mode = "net"},
#'   \code{offense}/\code{defense} are \code{NA} and \code{rapm} holds the net
#'   coefficient.
#' @family rapm
#' @export
extract_rapm_ratings <- function(model, lambda = "min") {
  all_coefs <- .rapm_coefs(model, lambda)

  # Separate player coefficients from covariates
  player_ids <- model$panna_metadata$player_ids
  covariate_names <- model$panna_metadata$covariate_names

  mode <- model$panna_metadata$mode
  if (is.null(mode)) mode <- "od"

  .rapm_check_cols(
    all_coefs, player_ids, mode, "extract_rapm_ratings",
    net_hint = "Was this model actually fit with a {.code mode = \"net\"} design matrix?"
  )

  if (mode == "net") {
    net_coefs <- all_coefs[paste0(player_ids, "_net")]
    ratings <- data.frame(
      player_id = player_ids,
      rapm = as.numeric(net_coefs),
      offense = NA_real_,
      defense = NA_real_
    )
  } else {
    off_cols <- paste0(player_ids, "_off")
    def_cols <- paste0(player_ids, "_def")
    off_coefs <- all_coefs[off_cols]
    def_coefs <- all_coefs[def_cols]

    # RAPM rating = offense - defense (raw coefficients; def_coefs is still
    # "opponent xG allowed while this player defends", unnegated)
    # Positive offense = creates more xG (good)
    # Positive def_coefs = allows more xG (bad), so we subtract here
    rapm <- off_coefs - def_coefs

    # sign convention (Pete, 2026-09-03): positive = good, everywhere.
    # def_coefs itself is "opponent xG allowed" (bad = positive), so the
    # PUBLISHED `defense` column is negated -- this is the one place that
    # conversion happens; `rapm` above is computed from the raw (unnegated)
    # coefficients and is unaffected.
    ratings <- data.frame(
      player_id = player_ids,
      rapm = as.numeric(rapm),
      offense = as.numeric(off_coefs),
      defense = as.numeric(-def_coefs)
    )
  }

  # Join with player mapping (guards against duplicate player_id row-multiplication)
  ratings <- .join_player_mapping(
    ratings, model$panna_metadata$player_mapping,
    cols = c("player_id", "player_name", "total_minutes")
  )

  # Add covariate effects if available
  if (length(covariate_names) > 0) {
    cov_coefs <- all_coefs[covariate_names]
    attr(ratings, "covariate_effects") <- cov_coefs
  }

  ratings <- ratings[order(-ratings$rapm), ]

  ratings
}


#' Get covariate effects from fitted model
#'
#' Extracts the coefficients for game state covariates.
#'
#' @param model Fitted RAPM model from fit_rapm
#' @param lambda Which lambda to use
#'
#' @return Named vector of covariate coefficients
#' @keywords internal
get_covariate_effects <- function(model, lambda = "min") {
  lambda_val <- if (lambda == "min") model$lambda.min else model$lambda.1se

  coef_mat <- stats::coef(model, s = lambda_val)
  all_coefs <- as.vector(coef_mat)[-1]
  col_names <- rownames(coef_mat)[-1]
  names(all_coefs) <- col_names

  covariate_names <- model$panna_metadata$covariate_names

  if (length(covariate_names) == 0) {
    return(NULL)
  }

  all_coefs[covariate_names]
}


#' Fill one suffix's slice of a RAPM prior vector, validating a supplied prior matched
#'
#' C4 shared helper (FABLE-PRIOR-FIX-PLAN.md): \code{fit_rapm_with_prior()}'s
#' net branch and the two halves of its od branch (offense/defense) each
#' fill one suffixed slice of \code{prior_vec} from a named \code{prior}
#' vector and abort if a SUPPLIED prior matched 0 players -- previously
#' duplicated three times (net/off/def), parametrized only by suffix, arg
#' name, and message prefix. Preserves the exact abort text callers (and
#' \code{test-rapm-tripwires.R}'s regex assertions) depend on.
#'
#' @param prior_vec The full prior vector being built (named by X column).
#' @param col_names Column names of the design matrix X (confirms the
#'   suffixed column actually exists before filling it).
#' @param prior Named vector of per-player prior values (by player_id), or
#'   \code{NULL} for an explicit no-prior request (not an error).
#' @param player_ids Character vector of player IDs in rapm_data order.
#' @param suffix Column suffix: \code{"_net"}, \code{"_off"}, or \code{"_def"}.
#' @param arg_label Argument name for the abort message (\code{"offense_prior"}
#'   or \code{"defense_prior"}).
#' @param msg_prefix \code{"xRAPM"} (od mode) or \code{"xRAPM (net)"} (net
#'   mode) -- matches the message text callers depended on before this
#'   helper existed.
#'
#' @return List with the updated \code{prior_vec} and the match count.
#' @keywords internal
#' @noRd
.fill_prior <- function(prior_vec, col_names, prior, player_ids, suffix,
                         arg_label, msg_prefix) {
  cols <- paste0(player_ids, suffix)
  match_idx <- match(player_ids, names(prior))
  valid <- !is.na(match_idx) & cols %in% col_names
  if (any(valid)) {
    vals <- prior[player_ids[valid]]
    # A non-finite prior poisons the WHOLE fit, not just its own player: the
    # caller forms y_adjusted <- y - X %*% prior_vec AFTER the NA-row filter,
    # so one NA propagates to every row and surfaces as an opaque glmnet
    # error about NA/NaN/Inf. Fail here, where we can name the players.
    if (any(!is.finite(vals))) {
      bad <- player_ids[valid][!is.finite(vals)]
      cli::cli_abort(c(
        "{msg_prefix}: {.arg {arg_label}} has {length(bad)} non-finite value{?s}.",
        "x" = "e.g. {.val {bad[seq_len(min(5L, length(bad)))]}}.",
        "i" = "The prior is subtracted from every row of the response, so a single NA/NaN/Inf makes the entire fit NA."
      ))
    }
    prior_vec[cols[valid]] <- vals
  }
  matched <- sum(valid)

  if (!is.null(prior) && matched == 0) {
    cli::cli_abort(c(
      "{msg_prefix}: {.arg {arg_label}} was supplied but matched 0 of {length(player_ids)} players.",
      "x" = "A supplied-but-unmatched prior is always a bug, never a valid zero-prior fallback.",
      "i" = "Pass {.code {arg_label} = NULL} for an explicit no-prior fit, or verify the prior vector is named by {.field player_id} (see {.fn build_prior_vector})."
    ))
  }

  list(prior_vec = prior_vec, matched = matched)
}


# Shared name-join for the extract_* functions: attaches player_name (and
# optionally total_minutes) from the stored player_mapping. Aborts on a
# duplicated player_id -- data.table's mapping[ratings] join would silently
# multiply rating rows, and every caller trusts the row count.
.join_player_mapping <- function(ratings, player_mapping,
                                 cols = c("player_id", "player_name")) {
  if (is.null(player_mapping)) {
    return(ratings)
  }
  dup_ids <- unique(player_mapping$player_id[duplicated(player_mapping$player_id)])
  if (length(dup_ids) > 0) {
    cli::cli_abort(c(
      "player_mapping has {length(dup_ids)} duplicated player_id{?s} (e.g. {.val {utils::head(dup_ids, 3)}}).",
      "x" = "A duplicate would silently multiply rating rows in the name join.",
      "i" = "Deduplicate the mapping upstream: one row per player_id."
    ))
  }
  mapping <- data.table::as.data.table(player_mapping[, cols])
  ratings <- mapping[data.table::as.data.table(ratings), on = "player_id"]
  data.table::setDF(ratings)
  ratings
}


#' Fit RAPM with SPM prior (xRAPM)
#'
#' Fits RAPM model shrinking toward SPM predictions instead of zero.
#' This helps separate players who always appear together by using
#' box score statistics as a Bayesian prior.
#'
#' For the O/D design matrix (\code{mode = "od"}, default):
#' - offense_prior: SPM-predicted offensive contribution
#' - defense_prior: SPM-predicted defensive contribution
#'
#' For the net design matrix (\code{mode = "net"}, FABLE-PRIOR-FIX-PLAN.md D2/D4
#' -- e.g. WPA, whose off/def split is mechanically unidentified because the
#' target is zero-sum): a single per-player column exists, so
#' \code{offense_prior} alone carries the net SPM prior and
#' \code{defense_prior} has no meaning and must be \code{NULL}.
#'
#' @param rapm_data List from prepare_rapm_data
#' @param offense_prior Named vector of offensive SPM predictions (by
#'   player_id). In \code{mode = "net"} this is the single net SPM prior.
#' @param defense_prior Named vector of defensive SPM predictions (by
#'   player_id). Must be \code{NULL} when \code{mode = "net"}.
#' @param alpha Elastic net mixing parameter (0 = ridge)
#' @param nfolds Number of CV folds
#' @param use_weights Whether to use splint duration weights
#' @param penalize_covariates Whether to penalize covariate coefficients
#' @param parallel Whether to parallelize the \code{cv.glmnet} fold loop
#'   (matching \code{\link{fit_rapm}}). Ignored when \code{fixed_lambda} is
#'   supplied (single fit, no CV).
#' @param n_cores Number of cores for parallel CV. Default \code{NULL} = half
#'   the detected cores (capped at 2 under \code{R CMD check}).
#' @param fixed_lambda Optional single lambda value. When supplied, skips
#'   \code{cv.glmnet} and fits at this lambda directly (see
#'   \code{.glmnet_fixed_lambda}). Default \code{NULL} = cross-validated (current
#'   behaviour). Used by the as-of-date career-Panna build.
#' @param lambda_seq Optional explicit lambda sequence for \code{cv.glmnet}
#'   (see \code{\link{fit_rapm}}); the panna#87 cloud path passes a short
#'   grid bracketing the closed-form lambda. Ignored when
#'   \code{fixed_lambda} is supplied.
#' @param mode Design matrix mode matching the \code{rapm_data} the caller
#'   built. \code{"od"} (default) expects \verb{_off}/\verb{_def} player
#'   columns. \code{"net"} expects the single-column-per-player
#'   (\verb{_net}) design from \code{create_rapm_design_matrix(mode = "net")}
#'   and requires \code{defense_prior = NULL} (FABLE-PRIOR-FIX-PLAN.md D2/D4).
#' @param def_penalty_mult Positive multiplier giving the Ridge penalty ratio
#'   \eqn{\lambda_{\text{def}} / \lambda_{\text{off}}} for \verb{_def} columns
#'   relative to \verb{_off} columns in \code{mode = "od"} (default \code{1.0}
#'   = shared penalty; set \code{XRAPM_DEF_PENALTY_MULT} = \code{1.5} for
#'   residual-variance coupling). Automatically preserves the exact effective
#'   outfield-offense penalty scale under \code{glmnet}'s internal
#'   \code{penalty.factor} normalization.
#' @param fixed_lambda_def Optional explicit defense Ridge lambda when
#'   \code{fixed_lambda} is supplied in \code{mode = "od"}. Overrides
#'   \code{def_penalty_mult} as \code{fixed_lambda_def / fixed_lambda}.
#' @param gk_player_ids Optional character vector of goalkeeper
#'   \code{player_id}s used to apply goalkeeper-specific penalty multipliers
#'   and/or prior scales.
#' @param gk_off_penalty_mult Positive Ridge penalty multiplier for goalkeeper
#'   \verb{_off} columns relative to outfield offense (default \code{1.0};
#'   OOS-validated value \code{XRAPM_GK_OFF_PENALTY_MULT} = \code{5.0}).
#' @param gk_def_penalty_mult Positive Ridge penalty multiplier for goalkeeper
#'   \verb{_def} columns relative to outfield defense (default \code{1.0};
#'   OOS-validated value \code{XRAPM_GK_DEF_PENALTY_MULT} = \code{2.0}).
#' @param prior_scale_off,prior_scale_def Non-negative multipliers applied to
#'   outfield offense/defense priors before subtracting \code{X \%*\% prior_vec}
#'   (default \code{1.0} = unchanged; OOS-validated value
#'   \code{XRAPM_PRIOR_SCALE_OUTFIELD} = \code{1.6} counteracts Stage-1 RAPM
#'   attenuation in doubly-shrunk SPM priors).
#' @param prior_scale_gk_off,prior_scale_gk_def Non-negative multipliers applied
#'   to goalkeeper offense/defense priors when \code{gk_player_ids} is supplied
#'   (default equal to \code{prior_scale_off} / \code{prior_scale_def};
#'   OOS-validated values \code{0.75} / \code{1.0}).
#'
#' @return Fitted model with prior adjustment metadata
#'
#' @family rapm
#' @export
fit_rapm_with_prior <- function(rapm_data, offense_prior, defense_prior,
                                 alpha = 0, nfolds = 10,
                                 use_weights = TRUE,
                                 penalize_covariates = FALSE,
                                 parallel = TRUE, n_cores = NULL,
                                 fixed_lambda = NULL, lambda_seq = NULL,
                                 mode = c("od", "net"),
                                 def_penalty_mult = 1.0,
                                 fixed_lambda_def = NULL,
                                 gk_player_ids = NULL,
                                 gk_off_penalty_mult = 1.0,
                                 gk_def_penalty_mult = 1.0,
                                 prior_scale_off = 1.0,
                                 prior_scale_def = 1.0,
                                 prior_scale_gk_off = prior_scale_off,
                                 prior_scale_gk_def = prior_scale_def) {
  mode <- match.arg(mode)

  # Validate separate-lambda / prior-scale arguments early (fail loud).
  if (!is.null(fixed_lambda_def)) {
    if (mode != "od") {
      cli::cli_abort("xRAPM: {.arg fixed_lambda_def} is only valid in {.code mode = \"od\"}.")
    }
    if (is.null(fixed_lambda)) {
      cli::cli_abort("xRAPM: {.arg fixed_lambda_def} requires {.arg fixed_lambda} to also be supplied.")
    }
    if (!is.numeric(fixed_lambda_def) || length(fixed_lambda_def) != 1L ||
        !is.finite(fixed_lambda_def) || fixed_lambda_def <= 0) {
      cli::cli_abort("xRAPM: {.arg fixed_lambda_def} must be a single positive finite number.")
    }
    def_penalty_mult <- fixed_lambda_def / fixed_lambda
  }
  for (nm in c("def_penalty_mult", "gk_off_penalty_mult", "gk_def_penalty_mult")) {
    val <- get(nm)
    if (!is.numeric(val) || length(val) != 1L || !is.finite(val) || val <= 0) {
      cli::cli_abort("xRAPM: {.arg {nm}} must be a single positive finite number.")
    }
  }
  for (nm in c("prior_scale_off", "prior_scale_def", "prior_scale_gk_off", "prior_scale_gk_def")) {
    val <- get(nm)
    if (!is.numeric(val) || length(val) != 1L || !is.finite(val) || val < 0) {
      cli::cli_abort("xRAPM: {.arg {nm}} must be a single non-negative finite number.")
    }
  }

  # D2/D4 (FABLE-PRIOR-FIX-PLAN.md): net mode has a single per-player prior
  # dimension -- offense_prior carries it, defense_prior has no meaning
  # against a design with no offense/defense split and must be absent. This
  # is a pure argument-shape check, independent of rapm_data.
  if (mode == "net" && !is.null(defense_prior)) {
    cli::cli_abort(c(
      "xRAPM (net): {.arg defense_prior} must be {.code NULL} when {.code mode = \"net\"}.",
      "x" = "Net mode fits a single signed per-player column (no offense/defense split); {.arg offense_prior} alone carries the net prior.",
      "i" = "See FABLE-PRIOR-FIX-PLAN.md D2/D4."
    ))
  }

  # Validate input structure, pick X_full or X, drop NA responses (shared
  # with fit_rapm()).
  xy <- .rapm_prepare_xy(rapm_data, use_weights)
  X <- xy$X
  y <- xy$y
  weights <- xy$weights

  # F5 (FABLE-PRIOR-FIX-PLAN.md review): a caller-supplied `mode` that
  # disagrees with the mode the design matrix was actually built with
  # (rapm_data$mode, set by create_rapm_design_matrix()) previously fit
  # silently with wrong metadata (e.g. calling mode = "net" priors against
  # an "od" design would fill "_net" columns that don't exist in X, matching
  # 0 players, and the D4 unmatched-prior guard above would catch a supplied
  # prior -- but an explicit NULL prior would sail through with a completely
  # mismatched panna_metadata$mode). Older rapm_data without a $mode element
  # (pre-mode-parameter fixtures) skip this check -- unchanged behavior.
  if (!is.null(rapm_data$mode) && rapm_data$mode != mode) {
    cli::cli_abort(c(
      "xRAPM: {.arg mode} ({.val {mode}}) does not match {.code rapm_data$mode} ({.val {rapm_data$mode}}).",
      "x" = "The design matrix mode and the {.fn fit_rapm_with_prior} {.arg mode} argument must agree.",
      "i" = "Pass {.code mode = \"{rapm_data$mode}\"} to match the design matrix, or rebuild {.arg rapm_data} with {.code mode = \"{mode}\"}."
    ))
  }

  # Get column names
  col_names <- colnames(X)
  player_ids <- rapm_data$player_ids
  # Supports both covariate_names (production) and covariate_cols (tests), and
  # asserts covariates really are the last columns -- the penalty factor below
  # is built positionally. Shared with fit_rapm(), which previously read only
  # $covariate_names and so penalized differently on the same input.
  covariate_names <- .resolve_covariate_names(rapm_data, X)

  # Build full prior vector (including covariates = 0)
  n_cols <- ncol(X)
  prior_vec <- rep(0, n_cols)
  names(prior_vec) <- col_names

  # D4 guard (FABLE-PRIOR-FIX-PLAN.md): a SUPPLIED prior that matches zero
  # players is always a bug -- e.g. an unnamed vector (the 06_xrapm.R
  # multi-target L3 bug: match(player_ids, names(offense_prior)) can only
  # succeed if offense_prior is named by player_id) -- never a legitimate
  # all-zero fallback. Distinguish that from an EXPLICIT no-prior request
  # (offense_prior/defense_prior passed as NULL), which is not an error: the
  # fit degrades gracefully to a zero prior, same as before this guard.
  # C4: fill + validate via the shared .fill_prior() helper (previously
  # duplicated three times: net/off/def).
  gk_set <- if (!is.null(gk_player_ids)) unique(as.character(gk_player_ids)) else character(0)

  if (mode == "net") {
    # Single per-player column, no offense/defense split (D2). offense_prior
    # carries the net prior; defense_prior is already guaranteed NULL above.
    net_res <- .fill_prior(prior_vec, col_names, offense_prior, player_ids,
                           suffix = "_net", arg_label = "offense_prior",
                           msg_prefix = "xRAPM (net)")
    prior_vec <- net_res$prior_vec
    if (prior_scale_off != 1.0) {
      net_cols <- intersect(paste0(player_ids, "_net"), col_names)
      prior_vec[net_cols] <- prior_vec[net_cols] * prior_scale_off
    }
    off_matched <- net_res$matched
    def_matched <- 0L

    progress_msg(sprintf("xRAPM (net): matched %d net priors", off_matched))
  } else {
    off_res <- .fill_prior(prior_vec, col_names, offense_prior, player_ids,
                           suffix = "_off", arg_label = "offense_prior",
                           msg_prefix = "xRAPM")
    prior_vec <- off_res$prior_vec
    off_matched <- off_res$matched

    def_res <- .fill_prior(prior_vec, col_names, defense_prior, player_ids,
                           suffix = "_def", arg_label = "defense_prior",
                           msg_prefix = "xRAPM")
    prior_vec <- def_res$prior_vec
    def_matched <- def_res$matched

    # Optional per-block prior de-attenuation (default 1.0 = exact no-op).
    if (prior_scale_off != 1.0 || prior_scale_gk_off != 1.0) {
      off_cols <- intersect(paste0(player_ids, "_off"), col_names)
      if (length(off_cols) > 0L) {
        off_pids <- sub("_off$", "", off_cols)
        sc_o <- ifelse(off_pids %in% gk_set, prior_scale_gk_off, prior_scale_off)
        prior_vec[off_cols] <- prior_vec[off_cols] * sc_o
      }
    }
    if (prior_scale_def != 1.0 || prior_scale_gk_def != 1.0) {
      def_cols <- intersect(paste0(player_ids, "_def"), col_names)
      if (length(def_cols) > 0L) {
        def_pids <- sub("_def$", "", def_cols)
        sc_d <- ifelse(def_pids %in% gk_set, prior_scale_gk_def, prior_scale_def)
        prior_vec[def_cols] <- prior_vec[def_cols] * sc_d
      }
    }

    progress_msg(sprintf("xRAPM: matched %d offense priors, %d defense priors",
                         off_matched, def_matched))
  }

  # Transform: shrink toward prior instead of zero
  # Original: min ||y - X*beta||^2 + lambda*||beta - prior||^2
  # Substitute: gamma = beta - prior
  # Becomes: min ||(y - X*prior) - X*gamma||^2 + lambda*||gamma||^2
  y_adjusted <- as.vector(y - X %*% prior_vec)

  progress_msg(sprintf("Fitting xRAPM: %d observations, %d columns",
                       length(y_adjusted), ncol(X)))

  # Parallel CV backend, shared with fit_rapm() -- this is the production
  # xRAPM path and previously ran the CV fold loop serially.
  if (.rapm_register_parallel(parallel, fixed_lambda, n_cores)) {
    on.exit(doParallel::stopImplicitCluster(), add = TRUE)
  }

  pf_res <- .rapm_block_penalty_factor(
    col_names = col_names,
    covariate_names = covariate_names,
    penalize_covariates = penalize_covariates,
    def_penalty_mult = def_penalty_mult,
    gk_player_ids = gk_set,
    gk_off_penalty_mult = gk_off_penalty_mult,
    gk_def_penalty_mult = gk_def_penalty_mult,
    mode = mode
  )
  penalty_factor <- pf_res$penalty_factor
  pf_scale <- pf_res$scale_factor

  # Preserve exact effective outfield-offense lambda under glmnet's internal
  # penalty.factor normalization (sum(vp) == ncol(X)). When all multipliers
  # are 1.0, pf_scale == 1.0 so fixed_lambda / lambda_seq are untouched.
  fixed_lambda_glmnet <- if (!is.null(fixed_lambda)) fixed_lambda * pf_scale else NULL
  lambda_seq_glmnet <- if (!is.null(lambda_seq)) lambda_seq * pf_scale else NULL

  # Fit ridge on adjusted response: cross-validated, or at a single supplied lambda.
  cv_fit <- .rapm_glmnet(X, y_adjusted, weights, alpha, standardize = FALSE,
                         nfolds, lambda_seq_glmnet, penalty_factor, parallel,
                         fixed_lambda_glmnet)

  lambda_off_eff <- cv_fit$lambda.min / pf_scale
  lambda_def_eff <- if (mode == "od") lambda_off_eff * def_penalty_mult else NA_real_

  # Store metadata including prior information and block coupling parameters
  cv_fit$panna_metadata <- list(
    type = if (mode == "net") "xrapm_net" else "xrapm",
    mode = mode,
    alpha = alpha,
    n_observations = length(y_adjusted),
    # See fit_rapm(): player_ids includes the synthetic "replacement" column,
    # n_players doesn't -- count columns from player_ids.
    n_player_cols = length(rapm_data$player_ids) * (if (mode == "net") 1L else 2L),
    n_covariates = length(covariate_names),
    lambda_min = cv_fit$lambda.min,
    lambda_1se = cv_fit$lambda.1se,
    lambda_off_eff = lambda_off_eff,
    lambda_def_eff = lambda_def_eff,
    penalty_scale_factor = pf_scale,
    def_penalty_mult = def_penalty_mult,
    gk_off_penalty_mult = gk_off_penalty_mult,
    gk_def_penalty_mult = gk_def_penalty_mult,
    n_gk_players = pf_res$n_gk_players,
    prior_scale_off = prior_scale_off,
    prior_scale_def = prior_scale_def,
    prior_scale_gk_off = prior_scale_gk_off,
    prior_scale_gk_def = prior_scale_gk_def,
    player_mapping = rapm_data$player_mapping,
    player_ids = rapm_data$player_ids,
    covariate_names = covariate_names,
    used_prior = TRUE,
    prior_vec = prior_vec,
    offense_prior = offense_prior,
    defense_prior = defense_prior
  )

  progress_msg(sprintf("xRAPM fit complete. Lambda.min: %.4f (eff off: %.4f, def: %.4f)",
                       cv_fit$lambda.min, lambda_off_eff,
                       if (is.finite(lambda_def_eff)) lambda_def_eff else lambda_off_eff))

  cv_fit
}


#' Extract xRAPM ratings (with prior)
#'
#' Extracts player ratings from a model fit with SPM prior.
#' The final coefficient is gamma + prior, where gamma is the deviation.
#'
#' F4 (FABLE-PRIOR-FIX-PLAN.md review): mode-aware via the model's stored
#' metadata (\code{model$panna_metadata$mode}, or \code{type == "xrapm_net"}
#' for older/hand-built metadata without a \code{mode} field). In
#' \code{mode = "od"} (default), \code{xrapm = offense - defense} as before.
#' In \code{mode = "net"}, there is no offense/defense split (D2) -- the
#' single \verb{_net} coefficient per player IS the rating, and
#' \code{offense}/\code{defense}/\code{off_deviation}/\code{def_deviation}/
#' \code{off_prior}/\code{def_prior} are set \code{NA} (they have no meaning
#' against a design with no offense/defense split). Aborts if the model's
#' coefficient names don't actually match the declared mode -- indexing only
#' \verb{_off}/\verb{_def} names on a net-mode fit previously returned
#' silently all-NA ratings with no error (the bug this fixes).
#'
#' @param model Fitted xRAPM model from fit_rapm_with_prior
#' @param lambda Which lambda to use ("min" or "1se")
#'
#' @return Data frame with player ratings including deviation from prior.
#'   In \code{mode = "net"}, \code{offense}/\code{defense}/deviation/prior
#'   columns are \code{NA} and \code{xrapm} holds the net coefficient.
#' @family panna ratings
#' @export
extract_xrapm_ratings <- function(model, lambda = "min") {
  # Extract gamma (deviation from prior)
  gamma <- .rapm_coefs(model, lambda)
  col_names <- names(gamma)

  # Get prior vector
  prior_vec <- model$panna_metadata$prior_vec

  # Final coefficients: beta = gamma + prior
  beta_final <- gamma + prior_vec[col_names]

  player_ids <- model$panna_metadata$player_ids
  mode <- model$panna_metadata$mode
  if (is.null(mode)) {
    mode <- if (identical(model$panna_metadata$type, "xrapm_net")) "net" else "od"
  }

  .rapm_check_cols(
    beta_final, player_ids, mode, "extract_xrapm_ratings",
    net_hint = "Was this model actually fit with {.code mode = \"net\"} via {.fn fit_rapm_with_prior}?"
  )

  if (mode == "net") {
    net_coefs <- beta_final[paste0(player_ids, "_net")]

    # Net mode has no offense/defense split (D2) -- the single _net
    # coefficient per player IS the rating. offense/defense (and their
    # deviation/prior) have no meaning here and are NA, per roxygen above.
    ratings <- data.frame(
      player_id = player_ids,
      xrapm = as.numeric(net_coefs),
      offense = NA_real_,
      defense = NA_real_,
      off_deviation = NA_real_,
      def_deviation = NA_real_,
      off_prior = NA_real_,
      def_prior = NA_real_
    )
  } else {
    off_cols <- paste0(player_ids, "_off")
    def_cols <- paste0(player_ids, "_def")
    off_coefs <- beta_final[off_cols]
    def_coefs <- beta_final[def_cols]
    off_gamma <- gamma[off_cols]
    def_gamma <- gamma[def_cols]
    off_prior <- prior_vec[off_cols]
    def_prior <- prior_vec[def_cols]

    # xRAPM rating = offense - defense (raw coefficients, unnegated)
    xrapm <- off_coefs - def_coefs

    # sign convention (Pete, 2026-09-03): positive = good, everywhere. All
    # three published _def fields are negated together so the additive
    # identity `defense == def_deviation + def_prior` still holds post-flip
    # (beta_final = gamma + prior, so -def_coefs == -def_gamma + -def_prior).
    # `xrapm` above uses the raw (unnegated) coefficients and is unaffected.
    ratings <- data.frame(
      player_id = player_ids,
      xrapm = as.numeric(xrapm),
      offense = as.numeric(off_coefs),
      defense = as.numeric(-def_coefs),
      off_deviation = as.numeric(off_gamma),
      def_deviation = as.numeric(-def_gamma),
      off_prior = as.numeric(off_prior),
      def_prior = as.numeric(-def_prior)
    )
  }

  # Join with player mapping (guards against duplicate player_id row-multiplication)
  ratings <- .join_player_mapping(
    ratings, model$panna_metadata$player_mapping,
    cols = c("player_id", "player_name", "total_minutes")
  )

  ratings <- ratings[order(-ratings$xrapm), ]

  ratings
}


#' Abort if a multi-target RAPM/xRAPM fit shows a known degenerate-output signature
#'
#' D5 write-time tripwire (FABLE-PRIOR-FIX-PLAN.md): guards go before every
#' \code{saveRDS()} of a multi-target (EPV/WPA/PSV) artifact, because the
#' panna#87 heartbeat upload globs \code{0*.rds} and would publish whatever
#' exists. Catches two signatures confirmed via live evidence sweep on the
#' current cache vintage: (1) all-shrunk-to-zero coefficients (EPV, measured
#' sd ~ 6e-6 -- the whole-match-proration bug means the target cannot vary
#' within a lineup) and (2) mechanically mirrored offense/defense coefficients
#' from a near-zero-sum target (WPA, measured cor ~ -0.949 -- the O/D split is
#' unidentified by construction). A breach aborts loudly rather than silently
#' writing a degenerate artifact; base/xG sections are unaffected because this
#' is only called from multi-target code paths.
#'
#' @param ratings Data frame with (at least) numeric \code{offense}/
#'   \code{defense} columns, as returned by \code{extract_rapm_ratings()} /
#'   \code{extract_xrapm_ratings()}. Net-mode ratings (D2: \code{offense}/
#'   \code{defense} entirely \code{NA} -- no O/D split exists) are also
#'   accepted; see the net-mode branch below.
#' @param target_label Character, used only in the abort message (e.g. \code{"epv"}).
#' @param sd_threshold Minimum sd() for offense/defense coefficients (default
#'   \code{1e-4}, per D5).
#' @param cor_threshold Maximum \code{abs(cor(offense, defense))} (default
#'   \code{0.9}, per D5).
#'
#' @return Invisibly \code{TRUE} if no tripwire fired.
#' @keywords internal
#' @noRd
.check_degenerate_multi_target <- function(ratings, target_label,
                                           sd_threshold = 1e-4,
                                           cor_threshold = 0.9) {
  if (!is.data.frame(ratings) || !all(c("offense", "defense") %in% names(ratings))) {
    cli::cli_abort(c(
      "Multi-target tripwire for {.val {target_label}}: {.arg ratings} must be a data frame with {.field offense}/{.field defense} columns.",
      "x" = "Got {.cls {class(ratings)}} with columns {.field {names(ratings)}}."
    ))
  }

  # D5 "or net equivalent" (FABLE-PRIOR-FIX-PLAN.md): net-mode ratings
  # (extract_xrapm_ratings()/extract_rapm_ratings() mode = "net", Step 5)
  # have offense/defense structurally NA -- there is no O/D split to check
  # for mirroring. Detect via all-NA offense/defense and check the spread of
  # the actual rating column instead (xrapm from a prior-fit, rapm from a
  # plain fit -- try both, plus the target-suffixed rename 04_rapm.R applies
  # before this function is ever called on its own multi-target results).
  is_net_mode <- nrow(ratings) > 0 && all(is.na(ratings$offense)) && all(is.na(ratings$defense))
  if (is_net_mode) {
    net_col_candidates <- c("xrapm", "rapm",
                            paste0("xrapm_", target_label), paste0("rapm_", target_label))
    net_col <- net_col_candidates[net_col_candidates %in% names(ratings)][1]
    if (is.na(net_col)) {
      cli::cli_abort(c(
        "Multi-target tripwire for {.val {target_label}}: net-mode {.arg ratings} (all-NA offense/defense) must have an {.field xrapm} or {.field rapm} column.",
        "x" = "Got columns {.field {names(ratings)}}."
      ))
    }

    sd_net <- stats::sd(ratings[[net_col]], na.rm = TRUE)
    if (!is.finite(sd_net) || sd_net <= sd_threshold) {
      cli::cli_abort(c(
        "Degenerate multi-target RAPM output for {.val {target_label}}: coefficients are all-shrunk.",
        "x" = "sd({net_col}) = {signif(sd_net, 3)} (threshold {sd_threshold}).",
        "i" = "See FABLE-PRIOR-FIX-PLAN.md D5/C1 -- this artifact will NOT be written."
      ))
    }

    return(invisible(TRUE))
  }

  sd_off <- stats::sd(ratings$offense, na.rm = TRUE)
  sd_def <- stats::sd(ratings$defense, na.rm = TRUE)
  if (!is.finite(sd_off) || sd_off <= sd_threshold ||
      !is.finite(sd_def) || sd_def <= sd_threshold) {
    cli::cli_abort(c(
      "Degenerate multi-target RAPM output for {.val {target_label}}: coefficients are all-shrunk.",
      "x" = "sd(offense) = {signif(sd_off, 3)}, sd(defense) = {signif(sd_def, 3)} (threshold {sd_threshold}).",
      "i" = "See FABLE-PRIOR-FIX-PLAN.md D5/C1 -- this artifact will NOT be written."
    ))
  }

  cor_od <- stats::cor(ratings$offense, ratings$defense, use = "complete.obs")
  if (is.finite(cor_od) && abs(cor_od) >= cor_threshold) {
    cli::cli_abort(c(
      "Degenerate multi-target RAPM output for {.val {target_label}}: offense/defense are mirrored.",
      "x" = "abs(cor(offense, defense)) = {signif(abs(cor_od), 3)} (threshold {cor_threshold}).",
      "i" = "See FABLE-PRIOR-FIX-PLAN.md D5/C1 -- this artifact will NOT be written."
    ))
  }

  invisible(TRUE)
}


#' Extract RAPM coefficients
#'
#' Gets player ratings from a fitted RAPM model.
#'
#' @param model Fitted RAPM model from fit_rapm
#' @param lambda Which lambda to use ("min" or "1se" or numeric)
#'
#' @return Data frame with player ratings
#' @keywords internal
extract_rapm_coefficients <- function(model, lambda = "min") {
  # Determine lambda value
  if (is.character(lambda)) {
    lambda_val <- if (lambda == "min") {
      model$lambda.min
    } else if (lambda == "1se") {
      model$lambda.1se
    } else {
      cli::cli_abort(c(
        "{.arg lambda} must be {.val min}, {.val 1se}, or numeric.",
        "x" = "Got {.val {lambda}} instead."
      ))
    }
  } else {
    lambda_val <- lambda
  }

  # Extract coefficients
  coefs <- as.vector(stats::coef(model, s = lambda_val))
  player_coefs <- coefs[-1]  # Remove intercept

  # Get player IDs from model
  player_ids <- rownames(stats::coef(model))[-1]

  # Create results data frame
  ratings <- data.frame(
    player_id = player_ids,
    rapm = player_coefs
  )

  # Join with player mapping if available (duplicate-guarded)
  ratings <- .join_player_mapping(ratings, model$panna_metadata$player_mapping)

  ratings <- ratings[order(-ratings$rapm), ]

  ratings
}


#' Extract offensive/defensive RAPM coefficients
#'
#' Gets separate O-RAPM and D-RAPM from a model fit on O/D matrix.
#'
#' @param model Fitted RAPM model with O/D separated matrix
#' @param lambda Which lambda to use
#'
#' @return Data frame with offensive and defensive ratings
#' @keywords internal
extract_od_rapm_coefficients <- function(model, lambda = "min") {
  # Get all coefficients
  all_coefs <- extract_rapm_coefficients(model, lambda)

  # Split into offensive and defensive
  off_mask <- grepl("_off$", all_coefs$player_id)
  def_mask <- grepl("_def$", all_coefs$player_id)

  off_ratings <- all_coefs[off_mask, ]
  off_ratings$player_id <- gsub("_off$", "", off_ratings$player_id)
  off_ratings$o_rapm <- off_ratings$rapm
  off_ratings <- off_ratings[, c("player_id", "o_rapm"), drop = FALSE]

  def_ratings <- all_coefs[def_mask, ]
  def_ratings$player_id <- gsub("_def$", "", def_ratings$player_id)
  def_ratings$d_rapm <- def_ratings$rapm
  def_ratings <- def_ratings[, c("player_id", "d_rapm"), drop = FALSE]

  # Combine
  ratings <- data.table::as.data.table(def_ratings)[data.table::as.data.table(off_ratings), on = "player_id"]
  data.table::setDF(ratings)
  ratings$rapm <- ratings$o_rapm - ratings$d_rapm
  ratings <- ratings[order(-ratings$rapm), ]

  # Join with player mapping if available (duplicate-guarded)
  ratings <- .join_player_mapping(ratings, model$panna_metadata$player_mapping)

  ratings
}


#' Aggregate RAPM by team
#'
#' Summarizes player ratings at team level.
#'
#' @param ratings Data frame of player ratings
#' @param player_data Data frame linking players to teams
#'
#' @return Data frame with team-level summaries
#' @keywords internal
aggregate_rapm_by_team <- function(ratings, player_data) {
  if (!"team" %in% names(player_data)) {
    cli::cli_warn("No {.field team} column in {.arg player_data}.")
    return(NULL)
  }

  merged <- data.table::as.data.table(player_data[, c("player_id", "team"), drop = FALSE])[data.table::as.data.table(ratings), on = "player_id"]
  result <- merged[, .(
    n_players = .N,
    mean_rapm = mean(rapm, na.rm = TRUE),
    total_rapm = sum(rapm, na.rm = TRUE),
    top_player_rapm = max(rapm, na.rm = TRUE)
  ), by = team]
  setorder(result, -mean_rapm)
  as.data.frame(result)
}


# ============================================================================
# Shared RAPM / xRAPM fitting and extraction steps
# ============================================================================

#' Validate rapm_data and return the fitting X, y and weights
#'
#' Shared by \code{fit_rapm()} and \code{fit_rapm_with_prior()}: checks the
#' list shape, takes \code{X_full} (production) or \code{X} (tests), and drops
#' rows whose response is NA or non-finite.
#' @return list(X, y, weights); weights is NULL when \code{use_weights} is FALSE.
#' @keywords internal
#' @noRd
.rapm_prepare_xy <- function(rapm_data, use_weights) {
  if (!is.list(rapm_data)) {
    cli::cli_abort(c(
      "{.arg rapm_data} must be a list.",
      "x" = "Got {.cls {class(rapm_data)}} instead.",
      "i" = "Use {.fn create_rapm_design_matrix} to generate valid rapm_data."
    ))
  }

  has_X <- "X" %in% names(rapm_data) || "X_full" %in% names(rapm_data)
  if (!has_X) {
    cli::cli_abort(c(
      "{.arg rapm_data} must contain 'X' or 'X_full' matrix.",
      "i" = "Use {.fn create_rapm_design_matrix} to generate valid rapm_data."
    ))
  }

  if (!"y" %in% names(rapm_data)) {
    cli::cli_abort(c(
      "{.arg rapm_data} must contain 'y' vector.",
      "i" = "Use {.fn create_rapm_design_matrix} to generate valid rapm_data."
    ))
  }

  # Support both X_full (production) and X (tests)
  X <- if (!is.null(rapm_data$X_full)) rapm_data$X_full else rapm_data$X
  y <- rapm_data$y
  weights <- if (use_weights) rapm_data$weights else NULL

  # Remove NA responses
  valid_idx <- !is.na(y) & is.finite(y)
  X <- X[valid_idx, , drop = FALSE]
  y <- y[valid_idx]
  if (!is.null(weights)) weights <- weights[valid_idx]

  if (length(y) == 0) {
    cli::cli_abort(c(
      "No valid observations after removing NA values.",
      "i" = "Check that {.arg rapm_data$y} contains non-NA values."
    ))
  }

  list(X = X, y = y, weights = weights)
}


#' Register the parallel backend for the cv.glmnet fold loop
#'
#' Does nothing (returns FALSE) unless \code{parallel} is TRUE and no
#' \code{fixed_lambda} is given -- the fixed-lambda path fits one model. When
#' it returns TRUE the caller must
#' \code{on.exit(doParallel::stopImplicitCluster(), add = TRUE)}.
#' @keywords internal
#' @noRd
.rapm_register_parallel <- function(parallel, fixed_lambda, n_cores) {
  if (!(parallel && is.null(fixed_lambda))) return(FALSE)
  .check_suggests("parallel", "Parallel RAPM fitting requires parallel.")
  .check_suggests("doParallel", "Parallel RAPM fitting requires doParallel.")
  if (is.null(n_cores)) {
    n_cores <- max(1, floor(parallel::detectCores() / 2))
  }
  # Respect R CMD check limits (typically 2 cores max)
  check_limit <- Sys.getenv("_R_CHECK_LIMIT_CORES_", "")
  if (nzchar(check_limit) && check_limit == "TRUE") {
    n_cores <- min(n_cores, 2L)
  }
  progress_msg(sprintf("Using %d cores for parallel CV", n_cores))
  doParallel::registerDoParallel(cores = n_cores)
  TRUE
}


#' glmnet penalty factor: covariates (the last columns) unpenalized unless asked
#' @keywords internal
#' @noRd
.rapm_penalty_factor <- function(n_cols, covariate_names, penalize_covariates) {
  n_cov <- length(covariate_names)
  if (!penalize_covariates && n_cov > 0) {
    c(rep(1, n_cols - n_cov), rep(0, n_cov))
  } else {
    rep(1, n_cols)
  }
}


#' Block-aware glmnet penalty factor for Offense/Defense and GK/Outfield coupling
#'
#' Builds per-column Ridge penalty factors while keeping trailing covariates
#' unpenalized (unless \code{penalize_covariates = TRUE}) and computes the
#' exact \code{scale_factor = sum(pf) / sum(base_pf)} needed so passing
#' \code{lambda * scale_factor} to \code{glmnet} preserves the exact effective
#' outfield-offense penalty \code{lambda} despite \code{glmnet}'s internal
#' \code{penalty.factor} normalization (\code{sum(vp) == n_cols}).
#'
#' @keywords internal
#' @noRd
.rapm_block_penalty_factor <- function(col_names, covariate_names,
                                       penalize_covariates,
                                       def_penalty_mult = 1.0,
                                       gk_player_ids = character(0),
                                       gk_off_penalty_mult = 1.0,
                                       gk_def_penalty_mult = 1.0,
                                       mode = "od") {
  n_cols <- length(col_names)
  n_cov <- length(covariate_names)
  base_pf <- .rapm_penalty_factor(n_cols, covariate_names, penalize_covariates)

  n_pcols <- n_cols - n_cov
  player_mask <- seq_len(n_cols) <= n_pcols
  gk_set <- if (length(gk_player_ids) > 0L) unique(as.character(gk_player_ids)) else character(0)

  if (mode != "od") {
    pf <- base_pf
    n_gk_players <- 0L
    if (length(gk_set) > 0L && gk_off_penalty_mult != 1.0) {
      net_mask <- player_mask & grepl("_net$", col_names)
      pid_col <- sub("_net$", "", col_names)
      is_gk <- net_mask & (pid_col %in% gk_set)
      pf[is_gk] <- gk_off_penalty_mult
      n_gk_players <- sum(is_gk)
    }
    denom <- sum(base_pf)
    scale_factor <- if (denom > 0) sum(pf) / denom else 1.0
    return(list(penalty_factor = pf, scale_factor = scale_factor,
                n_gk_players = as.integer(n_gk_players)))
  }

  is_off <- player_mask & grepl("_off$", col_names)
  is_def <- player_mask & grepl("_def$", col_names)
  pid_col <- sub("_(off|def)$", "", col_names)
  is_gk <- if (length(gk_set) > 0L) pid_col %in% gk_set else rep(FALSE, n_cols)
  n_gk_players <- length(unique(pid_col[is_gk & (is_off | is_def)]))

  pf <- base_pf
  if (def_penalty_mult != 1.0 || gk_off_penalty_mult != 1.0 || gk_def_penalty_mult != 1.0) {
    pf[is_off & !is_gk] <- 1.0
    pf[is_def & !is_gk] <- def_penalty_mult
    pf[is_off &  is_gk] <- gk_off_penalty_mult
    pf[is_def &  is_gk] <- def_penalty_mult * gk_def_penalty_mult
  }

  denom <- sum(base_pf)
  scale_factor <- if (denom > 0) sum(pf) / denom else 1.0
  list(penalty_factor = pf, scale_factor = scale_factor,
       n_gk_players = as.integer(n_gk_players))
}


#' Ridge fit: cross-validated, or at a single supplied lambda
#' @keywords internal
#' @noRd
.rapm_glmnet <- function(X, y, weights, alpha, standardize, nfolds, lambda_seq,
                         penalty_factor, parallel, fixed_lambda) {
  if (is.null(fixed_lambda)) {
    glmnet::cv.glmnet(
      x = X,
      y = y,
      weights = weights,
      alpha = alpha,
      standardize = standardize,
      nfolds = nfolds,
      lambda = lambda_seq,
      type.measure = "mse",
      penalty.factor = penalty_factor,
      trace.it = if (interactive()) 1 else 0,
      parallel = parallel
    )
  } else {
    .glmnet_fixed_lambda(X, y, weights, alpha, standardize,
                         penalty_factor, fixed_lambda)
  }
}


#' Named coefficient vector (intercept dropped) at "min", "1se" or a numeric lambda
#' @keywords internal
#' @noRd
.rapm_coefs <- function(model, lambda) {
  lambda_val <- if (lambda == "min") {
    model$lambda.min
  } else if (lambda == "1se") {
    model$lambda.1se
  } else {
    as.numeric(lambda)
  }

  coef_mat <- stats::coef(model, s = lambda_val)
  coefs <- as.vector(coef_mat)[-1]  # Remove intercept
  names(coefs) <- rownames(coef_mat)[-1]
  coefs
}


#' Abort unless the coefficients hold every player column the mode declares
#'
#' Net mode needs \verb{_net} columns, od mode \verb{_off} and \verb{_def}.
#' Indexing absent names would otherwise return silent all-NA ratings.
#' @param fn_name Function named in the abort message.
#' @param net_hint The "i" line of the net-mode abort.
#' @keywords internal
#' @noRd
.rapm_check_cols <- function(coefs, player_ids, mode, fn_name, net_hint) {
  if (mode == "net") {
    net_cols <- paste0(player_ids, "_net")
    if (!all(net_cols %in% names(coefs))) {
      missing_cols <- net_cols[!net_cols %in% names(coefs)]
      cli::cli_abort(c(
        "{fn_name}: model coefficients don't match the declared {.val net} mode.",
        "x" = "Missing {length(missing_cols)} {.field _net} column{?s} (e.g. {.val {head(missing_cols, 3)}}).",
        "i" = net_hint
      ))
    }
  } else {
    od_cols <- c(paste0(player_ids, "_off"), paste0(player_ids, "_def"))
    if (!all(od_cols %in% names(coefs))) {
      missing_cols <- od_cols[!od_cols %in% names(coefs)]
      cli::cli_abort(c(
        "{fn_name}: model coefficients don't match the declared {.val od} mode.",
        "x" = "Missing {length(missing_cols)} {.field _off}/{.field _def} column{?s} (e.g. {.val {head(missing_cols, 3)}}).",
        "i" = "Was this model actually fit with {.code mode = \"net\"}? Net-mode models have only {.field _net} columns."
      ))
    }
  }
  invisible(TRUE)
}
