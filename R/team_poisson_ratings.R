# Joint Opponent-Adjusted Poisson Team Strength Ratings
# =====================================================
# Fits exponential-time-decayed Poisson Ridge attack & defense ratings via
# sparse Newton-IRLS. Supports both:
#   - Match-level blended target (B_M0: 0.70*npxG + 0.30*npG + 0.50*(PENALTY_XG*pens)
#     when non-penalty + penalty columns are present, falling back row-by-row to
#     0.70*xG + 0.30*Goals or Goals) -- base B_M0 OOS-validated across 2024-2026
#     top-10 European leagues (-0.00218 PNLL / -0.00203 1X2 LL on top of all 248
#     existing features, p < 0.0001); clean penalty target adds a further
#     -0.000242 Euro-10 1X2 LL (p = 0.0037) / -0.000123 PNLL with 0 extra params
#     by eliminating binary penalty-conversion noise.
#   - Splint-level 11v11 red-card-adjusted target (B_M1: splint_mode = TRUE) --
#     adds net_players and abs_reds covariates so attack/defense parameters
#     represent pure 11v11 strength (strongest in the top-10% red-card tail).
#
# Sign convention (positive = good, matching panna/CLAUDE.md):
#   log(mu_ij) = log(dur/90) + mu0 + league_FE + att_i - def_j + beta_home*is_home
#   - att > 0 : stronger attack (scores more)
#   - def > 0 : stronger defense (concedes fewer)
#   - net = att + def : overall strength (positive = better team)


#' Fit Joint Opponent-Adjusted Poisson Team Strength Ratings
#'
#' Fits an exponential-time-decayed Poisson Ridge regression jointly estimating
#' team attack (\code{att}), team defense (\code{def}), league intercepts, and
#' home-field advantage (plus optional red-card man-advantage covariates in
#' \code{splint_mode = TRUE}) using exact sparse Newton-IRLS.
#'
#' Sign convention is strictly \strong{positive = good}:
#' \code{log(mu) = log(dur/90) + mu0 + league_FE + att[team] - def[opp] + ...},
#' so higher \code{att} means more goals scored, higher \code{def} means fewer
#' goals conceded, and \code{net = att + def} is overall team strength on the
#' log-goals-per-90 scale.
#'
#' @param data Data frame or data.table of played matches (or splints when
#'   \code{splint_mode = TRUE}). Required columns: \code{match_date},
#'   \code{league}, \code{home_team}, \code{away_team}, \code{home_goals},
#'   \code{away_goals}. Optional columns: \code{home_xg}, \code{away_xg},
#'   \code{home_npxg}, \code{away_npxg}, \code{home_pens}, \code{away_pens},
#'   \code{home_pen_goals}, \code{away_pen_goals}, \code{home_np_goals},
#'   \code{away_np_goals}, \code{is_neutral_venue}, \code{duration}. In
#'   \code{splint_mode = TRUE}, also uses
#'   \code{n_players_home}/\code{n_players_away} (or \code{n_home}/\code{n_away}).
#' @param ref_date Reference date for exponential time decay (defaults to
#'   \code{max(match_date) + 1}). Rows with \code{match_date > ref_date} are
#'   not filtered automatically unless \code{strict_before_ref = TRUE}.
#' @param target Response target: \code{"blend"} (default), \code{"goals"}, or
#'   \code{"xg"}. When \code{target = "blend"} and \code{prefer_npxg = TRUE}
#'   with non-penalty + penalty columns present (\code{home_npxg}/\code{away_npxg},
#'   \code{home_pens}/\code{away_pens}, and \code{home_pen_goals}/\code{away_pen_goals}
#'   or \code{home_np_goals}/\code{away_np_goals}), computes the clean penalty
#'   target \code{xg_weight * npxG + (1 - xg_weight) * np_goals + pen_weight * (pen_xg * pens)},
#'   falling back row-by-row to \code{xg_weight * xG + (1 - xg_weight) * goals}
#'   (or \code{goals} where xG is NA).
#' @param xg_weight Weight on xG in \code{target = "blend"} (default \code{0.70}).
#' @param pen_weight Weight on expected penalty value (\code{pen_xg * pens}) in
#'   the clean penalty \code{target = "blend"} formula (default \code{0.50}).
#'   Only applied on rows where non-penalty xG, non-penalty goals, and penalty
#'   counts are all finite.
#' @param pen_xg Expected goals per penalty kick used in the clean penalty
#'   target (default \code{\link{PENALTY_XG}} = \code{0.7694}).
#' @param prefer_npxg Logical; when \code{TRUE} (default), prefers
#'   \code{home_npxg}/\code{away_npxg} over \code{home_xg}/\code{away_xg} when
#'   present and non-NA, and enables the clean penalty target when penalty
#'   columns are provided.
#' @param halflife_days Exponential decay half-life in days (default \code{365}).
#' @param lambda_team Ridge penalty on team attack and defense parameters
#'   (default \code{10.0}).
#' @param lambda_fe Ridge penalty on league fixed effects (default \code{2.0}).
#' @param lambda_cov Ridge penalty on scalar covariates such as \code{is_home}
#'   and red-card terms (default \code{0.1}).
#' @param splint_mode Logical; if \code{TRUE}, includes \code{net_players}
#'   (\code{pmin(pmax(n_own - n_opp, -2), 2)}) and \code{abs_reds}
#'   (\code{pmin(pmax(reds_own + reds_opp, 0), 2)}) covariates so \code{att} and
#'   \code{def} represent 11v11 strength.
#' @param strict_before_ref Logical; if \code{TRUE}, filters to
#'   \code{match_date < ref_date} before fitting.
#' @param warm_start Optional previous \code{joint_team_strength} fit object to
#'   warm-start Newton-IRLS iterations (speeds up walk-forward refits 2-3x with
#'   identical converged solution).
#' @param max_iter Maximum Newton-IRLS iterations (default \code{15L}).
#' @param tol Convergence tolerance on max absolute parameter step (default
#'   \code{1e-6}).
#'
#' @return An S3 object of class \code{"joint_team_strength"} containing
#'   \code{mu0}, \code{fe}, \code{att}, \code{def}, \code{cov},
#'   \code{goal_scale}, \code{ratings} (data.frame with \code{team},
#'   \code{att}, \code{def}, \code{net}, \code{n_obs}, \code{wt_obs}),
#'   \code{sign_convention = "positive_is_good"}, and fit metadata.
#' @family match prediction
#' @export
fit_joint_team_strength <- function(data,
                                    ref_date = NULL,
                                    target = c("blend", "goals", "xg"),
                                    xg_weight = 0.70,
                                    pen_weight = 0.50,
                                    pen_xg = PENALTY_XG,
                                    prefer_npxg = TRUE,
                                    halflife_days = 365,
                                    lambda_team = 10.0,
                                    lambda_fe = 2.0,
                                    lambda_cov = 0.1,
                                    splint_mode = FALSE,
                                    strict_before_ref = FALSE,
                                    warm_start = NULL,
                                    max_iter = 15L,
                                    tol = 1e-6) {
  target <- match.arg(target)
  if (!requireNamespace("Matrix", quietly = TRUE)) {
    cli::cli_abort("Package {.pkg Matrix} is required for fit_joint_team_strength()")
  }

  req_cols <- c("match_date", "league", "home_team", "away_team",
                "home_goals", "away_goals")
  missing_cols <- setdiff(req_cols, names(data))
  if (length(missing_cols) > 0L) {
    cli::cli_abort("fit_joint_team_strength: missing required column{?s}: {.field {missing_cols}}")
  }

  dt <- data.table::as.data.table(data)
  if (!inherits(dt$match_date, "Date")) {
    dt[, match_date := as.Date(substr(as.character(match_date), 1L, 10L))]
  }

  if (is.null(ref_date)) {
    ref_date <- max(dt$match_date, na.rm = TRUE) + 1L
  } else {
    ref_date <- as.Date(ref_date)
  }

  if (isTRUE(strict_before_ref)) {
    dt <- dt[!is.na(match_date) & match_date < ref_date]
  } else {
    dt <- dt[!is.na(match_date)]
  }

  # Keep rows with valid teams, league, and non-negative goals
  dt <- dt[
    !is.na(home_team) & nzchar(trimws(as.character(home_team))) &
      !is.na(away_team) & nzchar(trimws(as.character(away_team))) &
      !is.na(league) & nzchar(trimws(as.character(league))) &
      !is.na(home_goals) & !is.na(away_goals) &
      is.finite(home_goals) & is.finite(away_goals) &
      home_goals >= 0 & away_goals >= 0
  ]

  if (nrow(dt) == 0L) {
    cli::cli_abort("fit_joint_team_strength: no valid rows available for fitting")
  }

  n_in <- nrow(dt)
  h_team <- as.character(dt$home_team)
  a_team <- as.character(dt$away_team)
  lg_vec <- as.character(dt$league)

  # Exposure duration in minutes (default 90 per match)
  dur <- if ("duration" %in% names(dt)) {
    d_raw <- as.numeric(dt$duration)
    ifelse(is.na(d_raw) | !is.finite(d_raw) | d_raw <= 0, 90, d_raw)
  } else {
    rep(90, n_in)
  }
  exp90 <- pmax(c(dur, dur) / 90, 1e-6)
  log_exp <- log(exp90)

  # Home advantage indicator (neutral venue -> 0.5 for both teams)
  neut <- if ("is_neutral_venue" %in% names(dt)) {
    nv <- as.numeric(dt$is_neutral_venue)
    ifelse(is.na(nv), 0, pmin(pmax(nv, 0), 1))
  } else {
    rep(0, n_in)
  }
  is_home_vec <- c(1 - 0.5 * neut, 0.5 * neut)

  # Build directed target y (home scoring, then away scoring)
  hg <- as.numeric(dt$home_goals)
  ag <- as.numeric(dt$away_goals)
  y_goals <- c(hg, ag)

  h_xg <- rep(NA_real_, n_in)
  a_xg <- rep(NA_real_, n_in)
  if (isTRUE(prefer_npxg) && all(c("home_npxg", "away_npxg") %in% names(dt))) {
    h_xg <- as.numeric(dt$home_npxg)
    a_xg <- as.numeric(dt$away_npxg)
  }
  if (all(c("home_xg", "away_xg") %in% names(dt))) {
    hx_fb <- as.numeric(dt$home_xg)
    ax_fb <- as.numeric(dt$away_xg)
    h_xg <- ifelse(is.na(h_xg) | !is.finite(h_xg), hx_fb, h_xg)
    a_xg <- ifelse(is.na(a_xg) | !is.finite(a_xg), ax_fb, a_xg)
  }
  y_xg <- pmax(c(h_xg, a_xg), 0)

  # Optional clean non-penalty + penalty inputs for B_M0 clean penalty target:
  #   y = xg_weight * npxG + (1 - xg_weight) * np_goals + pen_weight * (pen_xg * pens)
  y_npxg <- if (all(c("home_npxg", "away_npxg") %in% names(dt))) {
    pmax(c(as.numeric(dt$home_npxg), as.numeric(dt$away_npxg)), 0)
  } else {
    rep(NA_real_, 2L * n_in)
  }
  y_pens <- if (all(c("home_pens", "away_pens") %in% names(dt))) {
    pmax(c(as.numeric(dt$home_pens), as.numeric(dt$away_pens)), 0)
  } else {
    rep(NA_real_, 2L * n_in)
  }
  y_npg <- rep(NA_real_, 2L * n_in)
  if (all(c("home_np_goals", "away_np_goals") %in% names(dt))) {
    y_npg <- pmax(c(as.numeric(dt$home_np_goals), as.numeric(dt$away_np_goals)), 0)
  }
  if (all(c("home_pen_goals", "away_pen_goals") %in% names(dt))) {
    y_pg <- pmax(c(as.numeric(dt$home_pen_goals), as.numeric(dt$away_pen_goals)), 0)
    y_npg_fb <- pmax(y_goals - y_pg, 0)
    y_npg <- ifelse(is.na(y_npg) | !is.finite(y_npg), y_npg_fb, y_npg)
  }

  use_clean_pen <- rep(FALSE, 2L * n_in)
  y <- if (target == "goals") {
    y_goals
  } else if (target == "xg") {
    ifelse(is.na(y_xg) | !is.finite(y_xg), y_goals, y_xg)
  } else {
    # blend: clean penalty target when npxg + np_goals/pen_goals + pens are finite,
    # falling back row-by-row to 0.70*xG + 0.30*goals (or goals where xG is NA).
    y_blend_base <- ifelse(
      is.na(y_xg) | !is.finite(y_xg),
      y_goals,
      xg_weight * y_xg + (1 - xg_weight) * y_goals
    )
    if (isTRUE(prefer_npxg) &&
        length(pen_weight) == 1L && is.finite(pen_weight) &&
        length(pen_xg) == 1L && is.finite(pen_xg)) {
      use_clean_pen <- is.finite(y_npxg) & is.finite(y_npg) & is.finite(y_pens)
    }
    ifelse(
      use_clean_pen,
      pmax(xg_weight * y_npxg + (1 - xg_weight) * y_npg + pen_weight * (pen_xg * y_pens), 0),
      y_blend_base
    )
  }

  # Time-decay weights
  days_ago <- pmax(as.numeric(ref_date - dt$match_date), 0)
  w_row <- 0.5 ^ (days_ago / halflife_days)
  w <- c(w_row, w_row)

  # Directed team & league indices
  att_team <- c(h_team, a_team)
  def_team <- c(a_team, h_team)
  lg_dir   <- c(lg_vec, lg_vec)
  n_dir    <- length(y)

  teams   <- sort(unique(c(h_team, a_team)))
  leagues <- sort(unique(lg_vec))
  n_t     <- length(teams)
  n_lg    <- length(leagues)

  att_idx <- match(att_team, teams)
  def_idx <- match(def_team, teams)
  lg_idx  <- match(lg_dir, leagues)

  # Scalar covariates
  cov_mat <- list(is_home = is_home_vec)
  if (isTRUE(splint_mode)) {
    nh_col <- intersect(c("n_players_home", "n_home"), names(dt))[1L]
    na_col <- intersect(c("n_players_away", "n_away"), names(dt))[1L]
    nh <- if (!is.na(nh_col)) as.numeric(dt[[nh_col]]) else rep(11, n_in)
    na_v <- if (!is.na(na_col)) as.numeric(dt[[na_col]]) else rep(11, n_in)
    nh[is.na(nh)] <- 11
    na_v[is.na(na_v)] <- 11
    net_p <- pmin(pmax(c(nh - na_v, na_v - nh), -2), 2)
    rh <- pmax(11 - nh, 0)
    ra <- pmax(11 - na_v, 0)
    abs_r <- pmin(pmax(c(rh + ra, rh + ra), 0), 2)
    cov_mat$net_players <- net_p
    cov_mat$abs_reds    <- abs_r
  }
  cov_names <- names(cov_mat)
  n_cov <- length(cov_names)

  # Column offsets in parameter vector theta:
  # [1] intercept mu0
  # [2 .. 1+n_lg] league FE
  # [.. +n_t] team attack (+1)
  # [.. +n_t] team defense (-1, so def > 0 => fewer goals conceded = GOOD)
  # [.. +n_cov] covariates
  off_fe  <- 1L
  off_att <- off_fe + n_lg
  off_def <- off_att + n_t
  off_cov <- off_def + n_t
  p <- off_cov + n_cov

  row_seq <- seq_len(n_dir)
  i_list <- list(row_seq, row_seq, row_seq, row_seq)
  j_list <- list(rep.int(1L, n_dir), off_fe + lg_idx, off_att + att_idx, off_def + def_idx)
  x_list <- list(rep(1, n_dir), rep(1, n_dir), rep(1, n_dir), rep(-1, n_dir))

  for (k in seq_len(n_cov)) {
    cv <- cov_mat[[k]]
    nz <- which(cv != 0)
    if (length(nz) > 0L) {
      i_list[[length(i_list) + 1L]] <- nz
      j_list[[length(j_list) + 1L]] <- rep.int(off_cov + k, length(nz))
      x_list[[length(x_list) + 1L]] <- cv[nz]
    }
  }

  X <- Matrix::sparseMatrix(
    i = unlist(i_list, use.names = FALSE),
    j = unlist(j_list, use.names = FALSE),
    x = unlist(x_list, use.names = FALSE),
    dims = c(n_dir, p)
  )
  XT <- Matrix::t(X)

  pen <- numeric(p)
  pen[1L] <- 1e-6
  pen[(off_fe + 1L):off_att]  <- lambda_fe
  pen[(off_att + 1L):off_def] <- lambda_team
  pen[(off_def + 1L):off_cov] <- lambda_team
  if (n_cov > 0L) pen[(off_cov + 1L):p] <- lambda_cov
  P_diag <- Matrix::Diagonal(n = p, x = pen)

  # Initialize theta (optionally warm-started from prior walk-forward fit)
  theta <- numeric(p)
  base_rate <- max(sum(w * y) / max(sum(w * exp90), 1e-8), 1e-4)
  theta[1L] <- log(base_rate)

  if (!is.null(warm_start) && inherits(warm_start, "joint_team_strength")) {
    if (is.finite(warm_start$mu0)) theta[1L] <- warm_start$mu0
    fe_m <- match(leagues, names(warm_start$fe))
    ok_fe <- !is.na(fe_m)
    if (any(ok_fe)) theta[off_fe + which(ok_fe)] <- unname(warm_start$fe[fe_m[ok_fe]])
    at_m <- match(teams, names(warm_start$att))
    ok_at <- !is.na(at_m)
    if (any(ok_at)) theta[off_att + which(ok_at)] <- unname(warm_start$att[at_m[ok_at]])
    df_m <- match(teams, names(warm_start$def))
    ok_df <- !is.na(df_m)
    if (any(ok_df)) theta[off_def + which(ok_df)] <- unname(warm_start$def[df_m[ok_df]])
    cv_m <- match(cov_names, names(warm_start$cov))
    ok_cv <- !is.na(cv_m)
    if (any(ok_cv)) theta[off_cov + which(ok_cv)] <- unname(warm_start$cov[cv_m[ok_cv]])
  }

  wy <- w * y
  X_row_idx <- X@i + 1L
  X_vals <- X@x
  Xs <- X

  obj_fn <- function(th) {
    eta_v <- as.numeric(X %*% th) + log_exp
    eta_c <- pmin(pmax(eta_v, -12), 6)
    sum(w * exp(eta_c) - wy * eta_c) + 0.5 * sum(pen * th * th)
  }

  converged <- FALSE
  nit <- 0L
  cur_obj <- obj_fn(theta)

  for (it in seq_len(max_iter)) {
    nit <- it
    eta <- as.numeric(X %*% theta) + log_exp
    eta_c <- pmin(pmax(eta, -12), 6)
    mu <- exp(eta_c)
    wmu <- w * mu

    grad <- as.numeric(XT %*% (wmu - wy)) + pen * theta
    # Exact symmetric Hessian via sparse Cholesky (dsCMatrix):
    # X^T diag(wmu) X + diag(pen) = crossprod(sqrt(wmu) * X) + P
    Xs@x <- X_vals * sqrt(wmu[X_row_idx])
    H <- Matrix::crossprod(Xs) + P_diag

    step <- tryCatch(
      as.numeric(Matrix::solve(H, grad)),
      error = function(e) {
        as.numeric(Matrix::solve(H + Matrix::Diagonal(n = p, x = 1e-4), grad))
      }
    )

    # Backtracking line search (full Newton step almost always accepted)
    alpha_step <- 1.0
    theta_new <- theta - alpha_step * step
    new_obj <- obj_fn(theta_new)
    bt <- 0L
    while ((!is.finite(new_obj) || new_obj > cur_obj + 1e-8) && bt < 8L) {
      alpha_step <- alpha_step * 0.5
      theta_new <- theta - alpha_step * step
      new_obj <- obj_fn(theta_new)
      bt <- bt + 1L
    }

    max_step <- max(abs(alpha_step * step))
    theta <- theta_new
    cur_obj <- new_obj

    if (is.finite(max_step) && max_step < tol) {
      converged <- TRUE
      break
    }
  }

  # Compute causal goal-scale calibration factor so expected goals match true
  # goals scale even when target = "blend" or "xg" (e.g. npxG < total goals)
  eta_final <- pmin(pmax(as.numeric(X %*% theta) + log_exp, -12), 6)
  mu_final <- exp(eta_final)
  denom_mu <- sum(w * mu_final)
  goal_scale <- if (denom_mu > 0) sum(w * y_goals) / denom_mu else 1.0
  if (!is.finite(goal_scale) || goal_scale <= 0) goal_scale <- 1.0

  fe_vec  <- stats::setNames(theta[(off_fe + 1L):off_att], leagues)
  att_vec <- stats::setNames(theta[(off_att + 1L):off_def], teams)
  def_vec <- stats::setNames(theta[(off_def + 1L):off_cov], teams)
  cov_vec <- stats::setNames(theta[(off_cov + 1L):p], cov_names)

  # Per-team observation counts & decayed weights (1 match = 1 obs per team)
  obs_dt <- data.table::data.table(team = att_team, w_obs = w)
  obs_sum <- obs_dt[, .(n_obs = .N, wt_obs = sum(w_obs)), by = team]
  n_obs_vec  <- obs_sum$n_obs[match(teams, obs_sum$team)]
  wt_obs_vec <- obs_sum$wt_obs[match(teams, obs_sum$team)]

  ratings <- data.frame(
    team   = teams,
    att    = unname(att_vec),
    def    = unname(def_vec),
    net    = unname(att_vec + def_vec),
    n_obs  = as.integer(n_obs_vec),
    wt_obs = as.numeric(wt_obs_vec),
    stringsAsFactors = FALSE
  )
  ratings <- ratings[order(-ratings$net), , drop = FALSE]
  rownames(ratings) <- NULL
  attr(ratings, "sign_convention") <- "positive_is_good"

  out <- list(
    mu0             = unname(theta[1L]),
    fe              = fe_vec,
    att             = att_vec,
    def             = def_vec,
    cov             = cov_vec,
    goal_scale      = goal_scale,
    ratings         = ratings,
    ref_date        = ref_date,
    target          = target,
    xg_weight       = xg_weight,
    pen_weight      = pen_weight,
    pen_xg          = pen_xg,
    n_clean_pen_obs = as.integer(sum(use_clean_pen)),
    halflife_days   = halflife_days,
    lambda_team     = lambda_team,
    lambda_fe       = lambda_fe,
    lambda_cov      = lambda_cov,
    splint_mode     = isTRUE(splint_mode),
    n_rows          = n_in,
    n_teams         = n_t,
    n_leagues       = n_lg,
    nit             = nit,
    converged       = converged,
    sign_convention = "positive_is_good"
  )
  class(out) <- c("joint_team_strength", "list")
  out
}


#' Predict Expected Goals and Joint Team Strength Features
#'
#' Evaluates a fitted \code{joint_team_strength} model on one or more fixtures
#' and returns mirror-safe home/away attack, defense, expected goals, and
#' differential columns (\code{home_joint_*}, \code{away_joint_*},
#' \code{joint_*_diff}).
#'
#' @param fit A \code{joint_team_strength} object from
#'   \code{\link{fit_joint_team_strength}}.
#' @param home_team,away_team Character vectors of home and away team names.
#' @param league Character vector of league codes.
#' @param is_neutral Logical or numeric vector (\code{1}/\code{TRUE} for neutral
#'   venue; defaults to \code{FALSE}).
#' @param unseen_as_na Logical; if \code{TRUE} (default), returns \code{NA_real_}
#'   for attack/defense/expected goals of teams not seen in \code{fit}. If
#'   \code{FALSE}, unseen teams fall back to \code{0.0} (league average).
#'
#' @return Data frame with columns \code{home_joint_att}, \code{home_joint_def},
#'   \code{away_joint_att}, \code{away_joint_def}, \code{home_joint_pred_goals},
#'   \code{away_joint_pred_goals}, \code{joint_att_diff}, \code{joint_def_diff},
#'   \code{joint_net_diff}.
#' @family match prediction
#' @export
predict_joint_team_goals <- function(fit,
                                     home_team,
                                     away_team,
                                     league,
                                     is_neutral = FALSE,
                                     unseen_as_na = TRUE) {
  if (!inherits(fit, "joint_team_strength")) {
    cli::cli_abort("fit must be a {.cls joint_team_strength} object")
  }
  n <- length(home_team)
  if (length(away_team) != n) {
    cli::cli_abort("home_team and away_team must have the same length")
  }
  if (length(league) == 1L && n > 1L) league <- rep(league, n)
  if (length(is_neutral) == 1L && n > 1L) is_neutral <- rep(is_neutral, n)

  ht <- as.character(home_team)
  at <- as.character(away_team)
  lg <- as.character(league)
  neut <- as.numeric(is_neutral)
  neut[is.na(neut)] <- 0
  neut <- pmin(pmax(neut, 0), 1)

  h_att <- unname(fit$att[ht])
  h_def <- unname(fit$def[ht])
  a_att <- unname(fit$att[at])
  a_def <- unname(fit$def[at])

  if (!isTRUE(unseen_as_na)) {
    h_att[is.na(h_att)] <- 0
    h_def[is.na(h_def)] <- 0
    a_att[is.na(a_att)] <- 0
    a_def[is.na(a_def)] <- 0
  }

  fe_mean <- if (length(fit$fe) > 0L) mean(fit$fe) else 0
  fe_val <- unname(fit$fe[lg])
  fe_val[is.na(fe_val)] <- fe_mean

  b_home <- unname(fit$cov["is_home"])
  if (is.na(b_home)) b_home <- 0

  eta_h <- fit$mu0 + fe_val + h_att - a_def + b_home * (1 - 0.5 * neut)
  eta_a <- fit$mu0 + fe_val + a_att - h_def + b_home * (0.5 * neut)

  pred_h <- pmin(pmax(exp(pmin(pmax(eta_h, -12), 6)) * fit$goal_scale, 1e-4), 15)
  pred_a <- pmin(pmax(exp(pmin(pmax(eta_a, -12), 6)) * fit$goal_scale, 1e-4), 15)
  # Preserve NA when either team was unseen and unseen_as_na = TRUE
  pred_h[is.na(eta_h)] <- NA_real_
  pred_a[is.na(eta_a)] <- NA_real_

  data.frame(
    home_joint_att        = h_att,
    home_joint_def        = h_def,
    away_joint_att        = a_att,
    away_joint_def        = a_def,
    home_joint_pred_goals = pred_h,
    away_joint_pred_goals = pred_a,
    joint_att_diff        = h_att - a_att,
    joint_def_diff        = h_def - a_def,
    joint_net_diff        = (h_att + h_def) - (a_att + a_def),
    stringsAsFactors      = FALSE
  )
}


#' Compute Strictly Causal Walk-Forward Joint Team Strength Features
#'
#' Generates strictly pre-match joint opponent-adjusted Poisson team strength
#' features for every played match (and optional upcoming fixtures) using
#' expanding walk-forward refits spaced by \code{step_days}. For each window
#' \code{[d0, d0 + step_days)}, the model is fitted strictly on matches with
#' \code{match_date < d0} (zero lookahead) and warm-started from the prior
#' window for fast convergence.
#'
#' @param played Data frame of played matches with \code{match_id},
#'   \code{match_date}, \code{league}, \code{home_team}, \code{away_team},
#'   \code{home_goals}, \code{away_goals} (and optional \code{home_xg},
#'   \code{away_xg}, \code{home_npxg}, \code{away_npxg}, \code{home_pens},
#'   \code{away_pens}, \code{home_pen_goals}, \code{away_pen_goals},
#'   \code{home_np_goals}, \code{away_np_goals}, \code{is_neutral_venue}).
#' @param upcoming Optional data frame of upcoming fixtures with
#'   \code{match_id}, \code{league}, \code{home_team}, \code{away_team} (and
#'   optional \code{is_neutral_venue}), scored from \code{final_fit} fitted on
#'   all played matches.
#' @param step_days Integer days between walk-forward refits (default \code{30L}
#'   = monthly, matching the OOS validation schedule).
#' @param min_train_matches Minimum played matches required before emitting
#'   walk-forward predictions (default \code{200L}). Earlier matches receive
#'   \code{NA_real_}.
#' @param target,xg_weight,pen_weight,pen_xg,halflife_days,lambda_team,lambda_fe,lambda_cov
#'   Passed directly to \code{\link{fit_joint_team_strength}}.
#' @param verbose Logical; emit progress summary (default \code{FALSE}).
#'
#' @return A list with:
#'   \describe{
#'     \item{per_match}{Data frame keyed by \code{match_id} for all played
#'       matches with mirror-safe \code{home_joint_*}, \code{away_joint_*},
#'       and \code{joint_*_diff} columns.}
#'     \item{upcoming}{Data frame keyed by \code{match_id} for upcoming fixtures
#'       (or \code{NULL} if \code{upcoming} was not provided).}
#'     \item{final_fit}{The \code{joint_team_strength} fit on all played matches.}
#'   }
#' @family match prediction
#' @export
compute_walkforward_team_strength <- function(played,
                                              upcoming = NULL,
                                              step_days = 30L,
                                              min_train_matches = 200L,
                                              target = "blend",
                                              xg_weight = 0.70,
                                              pen_weight = 0.50,
                                              pen_xg = PENALTY_XG,
                                              halflife_days = 365,
                                              lambda_team = 10.0,
                                              lambda_fe = 2.0,
                                              lambda_cov = 0.1,
                                              verbose = FALSE) {
  req_cols <- c("match_id", "match_date", "league", "home_team", "away_team",
                "home_goals", "away_goals")
  missing_cols <- setdiff(req_cols, names(played))
  if (length(missing_cols) > 0L) {
    cli::cli_abort("compute_walkforward_team_strength: missing column{?s}: {.field {missing_cols}}")
  }

  pl <- data.table::as.data.table(played)
  if (!inherits(pl$match_date, "Date")) {
    pl[, match_date := as.Date(substr(as.character(match_date), 1L, 10L))]
  }

  # Keep original match_id order for output
  orig_ids <- pl$match_id
  n_pl <- nrow(pl)

  feat_cols <- c(
    "home_joint_att", "home_joint_def",
    "away_joint_att", "away_joint_def",
    "home_joint_pred_goals", "away_joint_pred_goals",
    "joint_att_diff", "joint_def_diff", "joint_net_diff"
  )

  # Pre-allocate NA output table
  out <- data.frame(match_id = orig_ids, stringsAsFactors = FALSE)
  for (fc in feat_cols) out[[fc]] <- NA_real_

  valid_mask <- !is.na(pl$match_date) & !is.na(pl$home_goals) & !is.na(pl$away_goals) &
    !is.na(pl$home_team) & nzchar(trimws(as.character(pl$home_team))) &
    !is.na(pl$away_team) & nzchar(trimws(as.character(pl$away_team))) &
    !is.na(pl$league) & nzchar(trimws(as.character(pl$league)))

  pl_valid <- pl[valid_mask]
  if (nrow(pl_valid) == 0L) {
    return(list(per_match = out, upcoming = NULL, final_fit = NULL))
  }
  data.table::setorder(pl_valid, match_date)

  # Determine first date after min_train_matches
  if (nrow(pl_valid) > min_train_matches) {
    first_eval_date <- pl_valid$match_date[min_train_matches + 1L]
    max_date <- max(pl_valid$match_date)
    cutoffs <- seq(first_eval_date, max_date + 1L, by = as.integer(step_days))
    if (length(cutoffs) == 0L || tail(cutoffs, 1L) <= max_date) {
      cutoffs <- c(cutoffs, max_date + 1L)
    }

    # Index lookup from match_id to row in out
    id_to_row <- match(pl$match_id, orig_ids)
    has_neut <- "is_neutral_venue" %in% names(pl)

    prev_fit <- NULL
    n_fits <- 0L
    t0 <- proc.time()[["elapsed"]]

    for (k in seq_len(length(cutoffs) - 1L)) {
      d0 <- cutoffs[k]
      d1 <- cutoffs[k + 1L]

      eval_idx <- which(!is.na(pl$match_date) & pl$match_date >= d0 & pl$match_date < d1)
      if (length(eval_idx) == 0L) next

      train_dt <- pl_valid[match_date < d0]
      if (nrow(train_dt) < min_train_matches) next

      fit_k <- fit_joint_team_strength(
        data              = train_dt,
        ref_date          = d0,
        target            = target,
        xg_weight         = xg_weight,
        pen_weight        = pen_weight,
        pen_xg            = pen_xg,
        halflife_days     = halflife_days,
        lambda_team       = lambda_team,
        lambda_fe         = lambda_fe,
        lambda_cov        = lambda_cov,
        splint_mode       = FALSE,
        strict_before_ref = FALSE,
        warm_start        = prev_fit
      )
      prev_fit <- fit_k
      n_fits <- n_fits + 1L

      preds <- predict_joint_team_goals(
        fit          = fit_k,
        home_team    = pl$home_team[eval_idx],
        away_team    = pl$away_team[eval_idx],
        league       = pl$league[eval_idx],
        is_neutral   = if (has_neut) pl$is_neutral_venue[eval_idx] else FALSE,
        unseen_as_na = TRUE
      )
      target_rows <- id_to_row[eval_idx]
      for (fc in feat_cols) out[[fc]][target_rows] <- preds[[fc]]
    }

    if (isTRUE(verbose)) {
      elapsed <- proc.time()[["elapsed"]] - t0
      n_scored <- sum(!is.na(out$home_joint_pred_goals))
      message(sprintf(
        "  Joint team strength walk-forward: %d refits in %.1fs (%d/%d played matches scored)",
        n_fits, elapsed, n_scored, n_pl
      ))
    }
  } else {
    prev_fit <- NULL
  }

  # Final fit on all played matches (for upcoming fixtures and snapshot export)
  final_ref <- max(pl_valid$match_date) + 1L
  final_fit <- fit_joint_team_strength(
    data              = pl_valid,
    ref_date          = final_ref,
    target            = target,
    xg_weight         = xg_weight,
    pen_weight        = pen_weight,
    pen_xg            = pen_xg,
    halflife_days     = halflife_days,
    lambda_team       = lambda_team,
    lambda_fe         = lambda_fe,
    lambda_cov        = lambda_cov,
    splint_mode       = FALSE,
    strict_before_ref = FALSE,
    warm_start        = prev_fit
  )

  up_out <- NULL
  if (!is.null(upcoming) && nrow(upcoming) > 0L) {
    up_preds <- predict_joint_team_goals(
      fit          = final_fit,
      home_team    = upcoming$home_team,
      away_team    = upcoming$away_team,
      league       = upcoming$league,
      is_neutral   = if ("is_neutral_venue" %in% names(upcoming)) upcoming$is_neutral_venue else FALSE,
      unseen_as_na = TRUE
    )
    up_out <- cbind(
      data.frame(match_id = upcoming$match_id, stringsAsFactors = FALSE),
      up_preds
    )
  }

  list(
    per_match = out,
    upcoming  = up_out,
    final_fit = final_fit
  )
}
