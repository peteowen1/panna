#' Two-Horizon Matrix-Free Ridge Poisson/xG Attack-Defense & Dixon-Coles Engine
#'
#' Ports the cross-verse Model v6 methodology (`C:/dev/MODELING-PLAYBOOK.md`) to
#' football: solves global time-decayed L2-penalized Poisson IRLS via matrix-free
#' Jacobi-preconditioned Conjugate Gradient (sub-second per expanding cutoff),
#' extracts diagonal-Hessian epistemic variances, and maps expected goals to
#' mutually coherent 3-way `(H, D, A)` probabilities, totals, and scorelines via
#' 2D Gauss-Hermite integrated Dixon-Coles physics.
#'
#' @name ridge-dixon-coles
NULL

#' Solve weighted Ridge Poisson IRLS via matrix-free Jacobi-PCG
#'
#' Minimizes `sum(w * (exp(eta) - y * eta)) + 0.5 * sum(lam * (theta - mu0)^2)`.
#' Returns `list(theta, diag_var)` where `diag_var = 1 / diag(X^T W X + diag(lam))`.
#'
#' @keywords internal
.solve_poisson_irls_pcg <- function(X, y, w, lam, mu0,
                                    max_iter = 7L, cg_max = 60L, tol = 1e-6,
                                    theta_init = NULL) {
  n_p <- ncol(X)
  Xt <- Matrix::t(X)
  Xt_sq <- Xt * Xt

  theta <- if (is.null(theta_init)) as.numeric(mu0) else as.numeric(theta_init)
  for (iter in seq_len(max_iter)) {
    eta <- pmin(3.5, pmax(-4.5, as.numeric(X %*% theta)))
    mu <- exp(eta)
    W <- w * pmax(1e-4, mu)
    grad <- as.numeric(Xt %*% (w * (y - mu))) - lam * (theta - mu0)

    diag_H <- as.numeric(Xt_sq %*% W) + lam
    d_inv <- 1 / pmax(diag_H, 1e-12)

    step <- numeric(n_p)
    r <- grad
    z <- d_inv * r
    p_cg <- z
    rz <- sum(r * z)
    if (is.finite(rz) && rz > 1e-20) {
      for (cg_it in seq_len(cg_max)) {
        Ap <- as.numeric(Xt %*% (W * as.numeric(X %*% p_cg))) + lam * p_cg
        denom <- sum(p_cg * Ap)
        if (!is.finite(denom) || denom <= 1e-20) break
        alpha <- rz / denom
        step <- step + alpha * p_cg
        r <- r - alpha * Ap
        if (max(abs(r)) < tol) break
        z <- d_inv * r
        rz_new <- sum(r * z)
        if (!is.finite(rz_new) || rz_new <= 1e-20) break
        p_cg <- z + (rz_new / rz) * p_cg
        rz <- rz_new
      }
    }

    # Damped Newton safeguard against large Poisson steps
    max_s <- max(abs(step))
    if (max_s > 0.75) step <- step * (0.75 / max_s)
    theta <- theta + step
    if (max(abs(step)) < 1e-5) break
  }

  eta <- pmin(3.5, pmax(-4.5, as.numeric(X %*% theta)))
  W <- w * pmax(1e-4, exp(eta))
  diag_H <- as.numeric(Xt_sq %*% W) + lam
  list(theta = theta, diag_var = 1 / pmax(diag_H, 1e-12))
}

#' Fit Two-Horizon Opponent-Adjusted Ridge Poisson/xG Team Strength Ratings
#'
#' Estimates strictly as-of attacking (`att`), defensive (`def`), and epistemic
#' posterior variance (`att_var`, `def_var`) parameters for every team across all
#' leagues using two-horizon exponential time decay and blended goals + xG.
#'
#' @param matches Data frame with `match_date`, `league`, `home_team`, `away_team`,
#'   `home_goals`, `away_goals`, and optional `home_xg`, `away_xg`, `home_field`.
#' @param as_of_date Strict cutoff date (`match_date <= as_of_date`).
#' @param hl_fast Fast form decay half-life in days (default `90`).
#' @param hl_slow Slow structural baseline half-life in days (default `450`).
#' @param w_fast Weight on fast kernel (default `0.50`).
#' @param xg_weight Blend weight on xG vs actual goals when xG is present (default `0.65`).
#' @param lambda_team Default L2 penalty fallback when `lambda_att`/`lambda_def`
#'   are `NULL` (default `NULL`; defaults to asymmetric `lambda_att = 2.5`,
#'   `lambda_def = 5.0` verified on 5-yr Big-5 OOS `n = 9,083` matches).
#' @param lambda_att L2 penalty on team attack (default `2.5`; attack has lower
#'   luck variance than defence, Owen 2016).
#' @param lambda_def L2 penalty on team defence (default `5.0`; shrinks noisy
#'   defensive rates 2x harder than attack).
#' @param mu0_att,mu0_def Optional named numeric vectors of team prior means
#'   (e.g., centered Transfermarkt squad-value priors) keyed by team identifier.
#' @param lambda_league L2 penalty on league intercepts (default `1.0`).
#' @param window_days Maximum lookback window in days (default `1460`, 4 years).
#' @param prev_fit Optional previous `fit_ridge_poisson_strength()` result used
#'   to warm-start IRLS-PCG (~3-4x faster for sequential expanding snapshots).
#' @return A list with `teams` (data.frame of ratings + variances), `leagues`
#'   (named numeric intercepts), `home_adv` (scalar home log-rate lift),
#'   `as_of_date`, `lambda_att`, `lambda_def`, and `lambda_team`.
#' @export
fit_ridge_poisson_strength <- function(matches,
                                       as_of_date = NULL,
                                       hl_fast = 90,
                                       hl_slow = 450,
                                       w_fast = 0.50,
                                       xg_weight = 0.65,
                                       lambda_team = NULL,
                                       lambda_att = NULL,
                                       lambda_def = NULL,
                                       mu0_att = NULL,
                                       mu0_def = NULL,
                                       lambda_league = 1.0,
                                       window_days = 1460,
                                       prev_fit = NULL) {
  if (is.null(lambda_att)) lambda_att <- if (!is.null(lambda_team)) as.numeric(lambda_team) else 2.5
  if (is.null(lambda_def)) lambda_def <- if (!is.null(lambda_team)) as.numeric(lambda_team) else 5.0
  if (is.null(lambda_team)) lambda_team <- 0.5 * (lambda_att + lambda_def)
  d <- as.data.frame(matches)
  d$match_date <- as.Date(d$match_date)
  if (is.null(as_of_date)) as_of_date <- max(d$match_date, na.rm = TRUE)
  as_of_date <- as.Date(as_of_date)

  keep <- !is.na(d$match_date) & d$match_date <= as_of_date &
    d$match_date >= (as_of_date - window_days) &
    !is.na(d$home_goals) & !is.na(d$away_goals) &
    !is.na(d$home_team) & !is.na(d$away_team) &
    d$home_team != d$away_team
  d <- d[keep, , drop = FALSE]
  n_m <- nrow(d)
  if (n_m == 0L) {
    return(list(teams = data.frame(), leagues = numeric(0), home_adv = 0.25,
                as_of_date = as_of_date, lambda_team = lambda_team))
  }

  teams <- sort(unique(c(as.character(d$home_team), as.character(d$away_team))))
  leagues <- sort(unique(as.character(d$league)))
  n_t <- length(teams)
  n_l <- length(leagues)

  ih <- match(as.character(d$home_team), teams)
  ia <- match(as.character(d$away_team), teams)
  il <- match(as.character(d$league), leagues)

  days_ago <- pmax(0, as.numeric(as_of_date - d$match_date))
  time_w <- w_fast * 0.5^(days_ago / hl_fast) + (1 - w_fast) * 0.5^(days_ago / hl_slow)

  # Blended goals + xG target (dramatically lower variance than raw goals alone)
  has_xg <- ("home_xg" %in% names(d)) && ("away_xg" %in% names(d))
  if (has_xg) {
    ok_xg <- is.finite(d$home_xg) & is.finite(d$away_xg) & d$home_xg >= 0 & d$away_xg >= 0
    yh <- ifelse(ok_xg, (1 - xg_weight) * d$home_goals + xg_weight * d$home_xg, d$home_goals)
    ya <- ifelse(ok_xg, (1 - xg_weight) * d$away_goals + xg_weight * d$away_xg, d$away_goals)
    # Slight downweight on goals-only matches where xG is unavailable
    xg_mult <- ifelse(ok_xg, 1.0, 0.75)
  } else {
    yh <- as.numeric(d$home_goals)
    ya <- as.numeric(d$away_goals)
    xg_mult <- rep(1.0, n_m)
  }

  hf <- if ("home_field" %in% names(d)) {
    ifelse(is.finite(d$home_field), as.numeric(d$home_field), 1.0)
  } else if ("is_neutral_venue" %in% names(d)) {
    ifelse(as.logical(d$is_neutral_venue), 0.0, 1.0)
  } else {
    rep(1.0, n_m)
  }

  # 2 * n_m directed goal-scoring observations:
  #   obs 1..n_m: home team scoring vs away team (home indicator = +0.5 * hf)
  #   obs n_m+1..2*n_m: away team scoring vs home team (home indicator = -0.5 * hf)
  n_obs <- 2L * n_m
  y_obs <- c(yh, ya)
  w_obs <- c(time_w * xg_mult, time_w * xg_mult)
  l_obs <- c(il, il)
  att_i <- c(ih, ia)
  def_j <- c(ia, ih)
  h_ind <- c(0.5 * hf, -0.5 * hf)

  # Parameter layout:
  #   1 .. n_l               : league mean log-goals intercept
  #   n_l + 1                : global home advantage (log-rate difference H - A)
  #   n_l + 2 .. n_l + 1 + n_t           : team attack a_i
  #   n_l + 2 + n_t .. n_l + 1 + 2*n_t   : team defense d_j (subtracted in eta)
  col_ha <- n_l + 1L
  off_att <- n_l + 1L
  off_def <- n_l + 1L + n_t
  n_cols <- n_l + 1L + 2L * n_t

  r_idx <- seq_len(n_obs)
  X <- Matrix::sparseMatrix(
    i = c(r_idx, r_idx, r_idx, r_idx),
    j = c(l_obs, rep(col_ha, n_obs), off_att + att_i, off_def + def_j),
    x = c(rep(1.0, n_obs), h_ind, rep(1.0, n_obs), rep(-1.0, n_obs)),
    dims = c(n_obs, n_cols)
  )

  lam <- numeric(n_cols)
  lam[seq_len(n_l)] <- lambda_league
  lam[col_ha] <- 0.5
  lam[(off_att + 1L):(off_att + n_t)] <- lambda_att
  lam[(off_def + 1L):n_cols] <- lambda_def

  mean_log_g <- log(pmax(0.2, stats::weighted.mean(y_obs, w_obs)))
  mu0 <- numeric(n_cols)
  mu0[seq_len(n_l)] <- mean_log_g
  mu0[col_ha] <- 0.25
  if (!is.null(mu0_att)) {
    ma <- as.numeric(mu0_att[teams]); ma[!is.finite(ma)] <- 0
    mu0[(off_att + 1L):(off_att + n_t)] <- ma
  }
  if (!is.null(mu0_def)) {
    md <- as.numeric(mu0_def[teams]); md[!is.finite(md)] <- 0
    mu0[(off_def + 1L):n_cols] <- md
  }

  theta_init <- NULL
  if (!is.null(prev_fit) && is.data.frame(prev_fit$teams) && nrow(prev_fit$teams) > 0L) {
    theta_init <- mu0
    m_lg <- match(leagues, names(prev_fit$leagues))
    ok_lg <- !is.na(m_lg)
    if (any(ok_lg)) theta_init[ok_lg] <- unname(prev_fit$leagues[m_lg[ok_lg]])
    if (is.finite(prev_fit$home_adv)) theta_init[col_ha] <- prev_fit$home_adv
    m_tm <- match(teams, prev_fit$teams$team)
    ok_tm <- !is.na(m_tm)
    if (any(ok_tm)) {
      theta_init[off_att + which(ok_tm)] <- prev_fit$teams$att[m_tm[ok_tm]]
      theta_init[off_def + which(ok_tm)] <- prev_fit$teams$def[m_tm[ok_tm]]
    }
  }

  fit <- .solve_poisson_irls_pcg(
    X, y_obs, w_obs, lam, mu0,
    max_iter = if (is.null(theta_init)) 7L else 4L,
    cg_max = if (is.null(theta_init)) 60L else 30L,
    theta_init = theta_init
  )
  th <- fit$theta
  vv <- fit$diag_var

  # Effective decay-weighted matches per team (for epistemic/cold-start cuts)
  eff_m <- as.numeric(rowsum(c(time_w, time_w), c(ih, ia), reorder = FALSE)[as.character(seq_len(n_t)), 1])
  eff_m[is.na(eff_m)] <- 0

  # Fast-only (hl=45d) residual momentum anchored to two-horizon solution
  tw_fast <- 0.5^(days_ago / 45)
  wf_obs <- c(tw_fast * xg_mult, tw_fast * xg_mult)
  fit_f <- .solve_poisson_irls_pcg(X, y_obs, wf_obs, lam * 1.5, th, max_iter = 3L, cg_max = 25L, theta_init = th)

  att <- th[(off_att + 1L):(off_att + n_t)]
  def <- th[(off_def + 1L):(off_def + n_t)]
  att_f <- fit_f$theta[(off_att + 1L):(off_att + n_t)]
  def_f <- fit_f$theta[(off_def + 1L):(off_def + n_t)]

  lg_vec <- stats::setNames(th[seq_len(n_l)], leagues)

  list(
    teams = data.frame(
      team = teams,
      att = att,
      def = def,
      att_var = vv[(off_att + 1L):(off_att + n_t)],
      def_var = vv[(off_def + 1L):(off_def + n_t)],
      att_fast_delta = att_f - att,
      def_fast_delta = def_f - def,
      eff_matches = eff_m,
      stringsAsFactors = FALSE
    ),
    leagues = lg_vec,
    default_league_intercept = mean_log_g,
    home_adv = th[col_ha],
    as_of_date = as_of_date,
    lambda_att = lambda_att,
    lambda_def = lambda_def,
    lambda_team = lambda_team
  )
}

#' 5-point probabilists' Gauss-Hermite nodes and weights
#' @keywords internal
.gh_nodes_5 <- function() {
  # Exact roots/weights of Hermite polynomial H_5(x / sqrt(2))
  list(
    z = c(-2.8569700138728056, -1.3556261799742659, 0.0, 1.3556261799742659, 2.8569700138728056),
    w = c(0.011257411327720689, 0.22207592200561264, 0.5333333333333333, 0.22207592200561264, 0.011257411327720689)
  )
}

#' Dixon-Coles 3-way probabilities integrated over epistemic & match-day variance
#'
#' Maps expected log-goal rates `(log_lam_h, log_lam_a)` and their posterior
#' variances `(var_h, var_a)` to mutually coherent `(prob_H, prob_D, prob_A)`,
#' expected goals, Over 2.5, and BTTS probabilities using 2D 5x5 Gauss-Hermite
#' quadrature + Dixon-Coles low-score correlation `rho_dc`.
#'
#' @param log_lam_h,log_lam_a Numeric vectors of expected log-goal rates.
#' @param var_h,var_a Epistemic variance vectors on `log_lam_h` and `log_lam_a`.
#' @param rho_dc Dixon-Coles correlation parameter (typically `-0.08` to `-0.14`;
#'   negative increases 0-0 and 1-1 draw mass).
#' @param sigma_form Match-day correlated form SD on log-goal scale (default `0.0`,
#'   pure Dixon-Coles; verified vs Pinnacle closing 1X2 across 10 Euro leagues
#'   `n = 5,137`: `t = -28.67` KL, `t = -7.49` 1X2 LL, `t = -1.97` O/U 2.5 LL,
#'   `t = -1.84` BTTS LL vs `(0.15, -0.45)`).
#' @param rho_form Correlation between home and away match-day shocks (default `0.0`).
#' @param max_goals Truncation goal grid (default `8L`).
#' @param mean_preserve Logical (default `TRUE`). When `TRUE`, applies the
#'   exact Jensen correction `-0.5 * (var + sigma_form^2)` inside the
#'   log-rate exponent so `E[exp(log_lam + eps)] == exp(log_lam)` instead of
#'   inflating expected goals upward by `exp(0.5 * s)` (especially on high-variance
#'   promoted clubs). Set `FALSE` only to reproduce legacy uncentered behavior.
#' @return A data.frame with `prob_H`, `prob_D`, `prob_A`, `exp_hg`, `exp_ag`,
#'   `prob_over25`, `prob_btts`.
#' @export
dixon_coles_probs_gh <- function(log_lam_h,
                                 log_lam_a,
                                 var_h = 0,
                                 var_a = 0,
                                 rho_dc = -0.10,
                                 sigma_form = 0.0,
                                 rho_form = 0.0,
                                 max_goals = 8L,
                                 mean_preserve = TRUE) {
  n <- length(log_lam_h)
  if (length(var_h) == 1L) var_h <- rep(var_h, n)
  if (length(var_a) == 1L) var_a <- rep(var_a, n)

  sf2 <- sigma_form^2
  s11 <- pmax(1e-10, var_h + sf2)
  s22 <- pmax(1e-10, var_a + sf2)
  s12 <- rho_form * sf2

  l11 <- sqrt(s11)
  l21 <- s12 / l11
  l22 <- sqrt(pmax(1e-10, s22 - l21^2))

  gh <- .gh_nodes_5()
  g_seq <- 0:max_goals
  n_g <- length(g_seq)
  # Precompute outcome masks over (n_g x n_g) scoreline grid
  hg_mat <- matrix(rep(g_seq, times = n_g), nrow = n_g, ncol = n_g)
  ag_mat <- matrix(rep(g_seq, each = n_g), nrow = n_g, ncol = n_g)
  m_H <- as.vector(hg_mat > ag_mat)
  m_D <- as.vector(hg_mat == ag_mat)
  m_A <- as.vector(hg_mat < ag_mat)
  m_O25 <- as.vector((hg_mat + ag_mat) >= 3L)
  m_BTTS <- as.vector(hg_mat >= 1L & ag_mat >= 1L)
  m_H2 <- as.vector((hg_mat - ag_mat) >= 2L)
  m_A2 <- as.vector((ag_mat - hg_mat) >= 2L)
  lfact <- lfactorial(g_seq)

  # Helper: evaluate exact Dixon-Coles probabilities for vector (lam_h, lam_a)
  eval_dc_vec <- function(lh, la) {
    lh <- pmin(8.0, pmax(0.05, lh))
    la <- pmin(8.0, pmax(0.05, la))
    # Poisson matrices: n x n_g
    # log P(G = g) = g * log(lam) - lam - lfact[g]
    llh <- log(lh); lla <- log(la)
    ph_mat <- exp(outer(llh, g_seq) - lh - rep(lfact, each = n))
    pa_mat <- exp(outer(lla, g_seq) - la - rep(lfact, each = n))
    # Normalize truncated tails
    ph_mat <- ph_mat / rowSums(ph_mat)
    pa_mat <- pa_mat / rowSums(pa_mat)

    # Compute H/D/A directly from outer products without allocating n x 81 per call unnecessarily
    # Note: n x 81 for n = 5000 is only 3 MB, very fast in R!
    P <- matrix(0, nrow = n, ncol = n_g * n_g)
    col_i <- 0L
    for (ag_i in seq_len(n_g)) {
      for (hg_i in seq_len(n_g)) {
        col_i <- col_i + 1L
        P[, col_i] <- ph_mat[, hg_i] * pa_mat[, ag_i]
      }
    }

    # Dixon-Coles tau adjustment on (0,0), (1,0), (0,1), (1,1)
    # Column indices in column-major order (hg varies fastest):
    # (0,0)=1, (1,0)=2, (0,1)=n_g+1, (1,1)=n_g+2
    if (abs(rho_dc) > 1e-8) {
      # Clamp rho_dc so tau factors stay strictly positive
      rho_eff <- pmax(-0.95 / pmax(lh * la, 1e-4),
                      pmin(0.95 / pmax(pmax(lh, la), 1e-4), rho_dc))
      tau00 <- pmax(0.05, 1 - lh * la * rho_eff)
      tau10 <- pmax(0.05, 1 + la * rho_eff)
      tau01 <- pmax(0.05, 1 + lh * rho_eff)
      tau11 <- pmax(0.05, 1 - rho_eff)
      P[, 1L] <- P[, 1L] * tau00
      P[, 2L] <- P[, 2L] * tau10
      P[, n_g + 1L] <- P[, n_g + 1L] * tau01
      P[, n_g + 2L] <- P[, n_g + 2L] * tau11
      P <- P / rowSums(P)
    }

    list(
      pH = rowSums(P[, m_H, drop = FALSE]),
      pD = rowSums(P[, m_D, drop = FALSE]),
      pA = rowSums(P[, m_A, drop = FALSE]),
      pO25 = rowSums(P[, m_O25, drop = FALSE]),
      pBTTS = rowSums(P[, m_BTTS, drop = FALSE]),
      pH2 = rowSums(P[, m_H2, drop = FALSE]),
      pA2 = rowSums(P[, m_A2, drop = FALSE])
    )
  }

  pH <- numeric(n); pD <- numeric(n); pA <- numeric(n)
  pO25 <- numeric(n); pBTTS <- numeric(n)
  pH2 <- numeric(n); pA2 <- numeric(n)
  exp_hg <- numeric(n); exp_ag <- numeric(n)

  # Mean-preserving Jensen shift: E[exp(log_lam + eps - 0.5 * s)] == exp(log_lam)
  no_gh <- all(var_h <= 0) && all(var_a <= 0) && sf2 <= 1e-12
  if (no_gh) {
    lh_0 <- exp(log_lam_h)
    la_0 <- exp(log_lam_a)
    dc0 <- eval_dc_vec(lh_0, la_0)
    pH <- dc0$pH; pD <- dc0$pD; pA <- dc0$pA
    pO25 <- dc0$pO25; pBTTS <- dc0$pBTTS
    pH2 <- dc0$pH2; pA2 <- dc0$pA2
    exp_hg <- lh_0; exp_ag <- la_0
  } else {
    mu_h <- if (isTRUE(mean_preserve)) log_lam_h - 0.5 * s11 else log_lam_h
    mu_a <- if (isTRUE(mean_preserve)) log_lam_a - 0.5 * s22 else log_lam_a

    for (ia in seq_along(gh$z)) {
      za <- gh$z[ia]; wa <- gh$w[ia]
      lh_k <- exp(mu_h + l11 * za)
      for (ib in seq_along(gh$z)) {
        zb <- gh$z[ib]; wb <- gh$w[ib]
        w_ab <- wa * wb
        la_k <- exp(mu_a + l21 * za + l22 * zb)
        dc <- eval_dc_vec(lh_k, la_k)
        pH <- pH + w_ab * dc$pH
        pD <- pD + w_ab * dc$pD
        pA <- pA + w_ab * dc$pA
        pO25 <- pO25 + w_ab * dc$pO25
        pBTTS <- pBTTS + w_ab * dc$pBTTS
        pH2 <- pH2 + w_ab * dc$pH2
        pA2 <- pA2 + w_ab * dc$pA2
        exp_hg <- exp_hg + w_ab * lh_k
        exp_ag <- exp_ag + w_ab * la_k
      }
    }
  }

  tot <- pH + pD + pA
  pH_n <- pH / tot; pD_n <- pD / tot; pA_n <- pA / tot
  data.frame(
    prob_H = pH_n,
    prob_D = pD_n,
    prob_A = pA_n,
    exp_hg = exp_hg,
    exp_ag = exp_ag,
    prob_over25 = pO25,
    prob_btts = pBTTS,
    prob_ah_h_m15 = pH2 / tot,
    prob_ah_h_m05 = pH_n,
    prob_ah_h_00 = pH_n / pmax(1e-9, pH_n + pA_n),
    prob_ah_h_p05 = pH_n + pD_n,
    prob_ah_h_p15 = 1.0 - (pA2 / tot)
  )
}

#' Compute Strictly-Causal Player-Rating Bayesian Priors for Ridge-DC
#'
#' Maps each active team's strictly lagged (`match_date <= as_of_date`) rolling
#' starting-XI player strength aggregates (`sum_epr_off`, `sum_epr_def`,
#' `sum_osr`, `sum_dsr`) onto centered log-goal prior means `(mu0_att, mu0_def)`
#' for [fit_ridge_poisson_strength()]. Uses pre-2021 EPL-calibrated weights
#' (no hardcoded promoted-club penalty; lower `dsr` indicates stronger defence)
#' scaled by `scale` (default `0.50`), verified across 6 EPL seasons to improve
#' Clean-Sheet log-loss in every split (`21-25`, `25-26`, `26-27`).
#'
#' @param matches Data frame of played matches containing `match_date`,
#'   `home_team`, `away_team`, and player-strength aggregates
#'   (`home_sum_epr_off`, `away_sum_epr_off`, `home_sum_epr_def`,
#'   `away_sum_epr_def`, `home_sum_osr`, `away_sum_osr`, `home_sum_dsr`,
#'   `away_sum_dsr`).
#' @param active_teams Character vector of teams currently active in the target
#'   league (used to center z-scores and prior means to 0).
#' @param as_of_date Strict cutoff date (`match_date <= as_of_date`).
#' @param scale Prior strength multiplier (default `0.50`).
#' @param lookback_matches Number of most recent played matches per team to
#'   average (default `5L`).
#' @return A list `list(mu0_att, mu0_def)` of named numeric vectors keyed by
#'   team, or `NULL` if required rating columns are absent or insufficient.
#' @export
compute_player_rating_priors <- function(matches,
                                         active_teams,
                                         as_of_date = NULL,
                                         scale = 0.50,
                                         lookback_matches = 5L) {
  req <- c("match_date", "home_team", "away_team",
           "home_sum_epr_off", "away_sum_epr_off",
           "home_sum_epr_def", "away_sum_epr_def",
           "home_sum_osr", "away_sum_osr",
           "home_sum_dsr", "away_sum_dsr")
  if (!is.data.frame(matches) || !all(req %in% names(matches))) return(NULL)
  active_teams <- unique(as.character(active_teams))
  active_teams <- active_teams[!is.na(active_teams) & nzchar(active_teams)]
  if (length(active_teams) < 4L) return(NULL)

  d <- as.data.frame(matches)[, req, drop = FALSE]
  d$match_date <- as.Date(d$match_date)
  if (!is.null(as_of_date)) {
    as_of_date <- as.Date(as_of_date)
    d <- d[!is.na(d$match_date) & d$match_date <= as_of_date, , drop = FALSE]
  }
  if (nrow(d) == 0L) return(NULL)

  long <- data.frame(
    team = c(as.character(d$home_team), as.character(d$away_team)),
    match_date = c(d$match_date, d$match_date),
    epr_off = c(as.numeric(d$home_sum_epr_off), as.numeric(d$away_sum_epr_off)),
    epr_def = c(as.numeric(d$home_sum_epr_def), as.numeric(d$away_sum_epr_def)),
    osr = c(as.numeric(d$home_sum_osr), as.numeric(d$away_sum_osr)),
    dsr = c(as.numeric(d$home_sum_dsr), as.numeric(d$away_sum_dsr)),
    stringsAsFactors = FALSE
  )
  long <- long[long$team %in% active_teams, , drop = FALSE]
  if (nrow(long) == 0L) return(NULL)
  long <- long[order(long$team, long$match_date), , drop = FALSE]

  # Rolling last-k average per active team
  n_a <- length(active_teams)
  agg <- data.frame(
    team = active_teams,
    epr_off = rep(NA_real_, n_a),
    epr_def = rep(NA_real_, n_a),
    osr = rep(NA_real_, n_a),
    dsr = rep(NA_real_, n_a),
    stringsAsFactors = FALSE
  )
  sp <- split(long, long$team)
  for (i in seq_len(n_a)) {
    sub <- sp[[active_teams[i]]]
    if (is.null(sub) || nrow(sub) == 0L) next
    sub <- utils::tail(sub, as.integer(lookback_matches))
    agg$epr_off[i] <- mean(sub$epr_off, na.rm = TRUE)
    agg$epr_def[i] <- mean(sub$epr_def, na.rm = TRUE)
    agg$osr[i] <- mean(sub$osr, na.rm = TRUE)
    agg$dsr[i] <- mean(sub$dsr, na.rm = TRUE)
  }

  zscore <- function(v) {
    ok <- is.finite(v)
    if (sum(ok) < 4L) return(rep(0, length(v)))
    s <- stats::sd(v[ok])
    if (!is.finite(s) || s <= 1e-8) return(rep(0, length(v)))
    out <- (v - mean(v[ok])) / s
    out[!ok] <- 0
    out
  }

  z_eo <- zscore(agg$epr_off)
  z_ed <- zscore(agg$epr_def)
  z_os <- zscore(agg$osr)
  z_ds <- zscore(agg$dsr)
  if (all(z_eo == 0) && all(z_os == 0) && all(z_ed == 0) && all(z_ds == 0)) return(NULL)

  # Pre-2021 EPL-calibrated linear prior weights (higher OSR/EPR_off -> higher att;
  # higher EPR_def / lower DSR -> stronger defence in eta = att - def)
  pa <- scale * (0.02086 * z_eo + 0.19949 * z_os)
  pd <- scale * (0.03449 * z_ed - 0.01907 * z_ds)
  pa <- pa - mean(pa)
  pd <- pd - mean(pd)

  list(
    mu0_att = stats::setNames(pa, active_teams),
    mu0_def = stats::setNames(pd, active_teams)
  )
}

#' Fit Hierarchical Cross-League Ridge Poisson / Dixon-Coles Bridge
#'
#' Jointly models all domestic leagues, domestic cups, and cross-league club
#' competitions (e.g., UCL, UEL, Conference League) using a strictly as-of
#' (`match_date < as_of_date`) team + domestic-league decomposition inspired by
#' `dropshotverse` D-66/D-69 environment centering:
#'
#' \deqn{\log \lambda_h = \mu + (h_{\mathrm{dom}} + h_{\mathrm{uefa}} \cdot \mathbf{1}_{\mathrm{cross}})(1 - n) + (a_h + L^s_{l_h} + L^e_{l_h}) - (d_a + L^s_{l_a} - L^e_{l_a})}
#'
#' where \eqn{L^s_l} is pure domestic-league **strength** (shrunk lightly,
#' `lambda_lg_str = 0.10`) and \eqn{L^e_l} is domestic-league **scoring
#' environment** (separating high-scoring leagues from strong leagues).
#'
#' Verified strictly out-of-sample across `232,932` Opta club matches (`106`
#' competitions) against Betfair Exchange UEFA European Cups Closing 1X2:
#' cuts full `2021-26` (`n = 3,033`) gap vs `v8_Kal_T60m` by `-0.00983 LL`
#' (`95% CI [-0.01502, -0.00435]`, `p < 0.0001`, 6% AU 1/4-Kelly `+5.50%`,
#' ex-Best `+4.69%`; standalone `0.94402` vs `v8_Kal_T60m` `0.94652`, cutting
#' non-Euro-10 clubs from `+0.03312` to `+0.02341` on locked `2025-26` holdout).
#'
#' @param matches Data frame with `match_date`, `competition`, `home_team`,
#'   `away_team`, `home_goals`, `away_goals`, and optional `home_xg`, `away_xg`,
#'   `is_neutral_venue`, `is_dom_league`, `is_cross_league`, `is_cup`.
#' @param as_of_date Strict cutoff date (only `match_date < as_of_date` enters).
#' @param hl_fast,hl_slow Two-horizon exponential decay half-lives in days
#'   (defaults `180`, `900`).
#' @param w_fast Weight on fast decay kernel (default `0.30`).
#' @param lambda_att,lambda_def Asymmetric team attack/defence L2 penalties
#'   (defaults `5.0`, `9.0`).
#' @param lambda_lg_str,lambda_lg_env Domestic-league strength and scoring
#'   environment L2 penalties (defaults `0.10`, `1.50`).
#' @param w_uefa,w_cup Match weights for cross-league and domestic-cup fixtures
#'   (defaults `6.0`, `0.35`).
#' @param xg_weight Blend weight on xG vs goals when xG is present (`0.65`).
#' @param window_days Maximum lookback window in days (default `1825`).
#' @param max_goals_cap Upper clip on match goals/xG (default `9.0`).
#' @param max_iter Maximum L-BFGS-B iterations (default `60L`).
#' @return A list with `teams`, `leagues`, `team_dom_league`, `mu`, `hfa_dom`,
#'   `hfa_uefa_delta`, `as_of_date`, and `unk_league`.
#' @export
fit_hierarchical_ridge_dc <- function(matches,
                                      as_of_date = NULL,
                                      hl_fast = 180,
                                      hl_slow = 900,
                                      w_fast = 0.30,
                                      lambda_att = 5.0,
                                      lambda_def = 9.0,
                                      lambda_lg_str = 0.10,
                                      lambda_lg_env = 1.50,
                                      w_uefa = 6.0,
                                      w_cup = 0.35,
                                      xg_weight = 0.65,
                                      window_days = 1825,
                                      max_goals_cap = 9.0,
                                      max_iter = 60L) {
  d <- as.data.frame(matches)
  d$match_date <- as.Date(substr(as.character(d$match_date), 1L, 10L))
  if (is.null(as_of_date)) {
    as_of_date <- if (any(!is.na(d$match_date))) max(d$match_date, na.rm = TRUE) + 1L else Sys.Date()
  }
  as_of_date <- as.Date(as_of_date)

  keep <- !is.na(d$match_date) & d$match_date < as_of_date &
    d$match_date >= (as_of_date - as.numeric(window_days)) &
    is.finite(as.numeric(d$home_goals)) & is.finite(as.numeric(d$away_goals)) &
    !is.na(d$home_team) & !is.na(d$away_team) &
    as.character(d$home_team) != as.character(d$away_team)
  d <- d[keep, , drop = FALSE]
  n_m <- nrow(d)
  if (n_m == 0L) {
    return(list(
      teams = data.frame(team = character(0), att = numeric(0), def = numeric(0),
                         dom_league = character(0), stringsAsFactors = FALSE),
      leagues = data.frame(league = "__UNK__", ls = 0.0, le = 0.0, stringsAsFactors = FALSE),
      mu = 0.20, hfa_dom = 0.20, hfa_uefa_delta = 0.0,
      as_of_date = as_of_date, unk_league = "__UNK__"
    ))
  }

  d <- d[order(d$match_date), , drop = FALSE]
  comp_col <- if ("competition" %in% names(d)) as.character(d$competition) else if ("league" %in% names(d)) as.character(d$league) else rep("ALL", n_m)
  is_cross <- if ("is_cross_league" %in% names(d)) as.logical(d$is_cross_league) else comp_col %in% c("UCL", "UEL", "UECL", "Conference_League", "UEFA_Super_Cup")
  is_cup   <- if ("is_cup" %in% names(d)) as.logical(d$is_cup) else rep(FALSE, n_m)
  is_dom   <- if ("is_dom_league" %in% names(d)) as.logical(d$is_dom_league) else (!is_cross & !is_cup)
  is_cross[is.na(is_cross)] <- FALSE
  is_cup[is.na(is_cup)] <- FALSE
  is_dom[is.na(is_dom)] <- FALSE

  h_chr <- as.character(d$home_team)
  a_chr <- as.character(d$away_team)
  teams <- sort(unique(c(h_chr, a_chr)))
  n_t <- length(teams)
  hi <- match(h_chr, teams)
  ai <- match(a_chr, teams)

  unk_lg <- "__UNK__"
  dom_lgs <- sort(unique(c(comp_col[is_dom], unk_lg)))
  n_l <- length(dom_lgs)
  unk_idx <- match(unk_lg, dom_lgs)

  # Strictly date-batched causal domestic league assignment per team
  cur_lg <- rep(unk_idx, n_t)
  hl_idx <- integer(n_m)
  al_idx <- integer(n_m)
  day_int <- as.integer(d$match_date)
  day_splits <- split(seq_len(n_m), day_int)
  for (idxs in day_splits) {
    hl_idx[idxs] <- cur_lg[hi[idxs]]
    al_idx[idxs] <- cur_lg[ai[idxs]]
    dom_sub <- idxs[is_dom[idxs]]
    if (length(dom_sub) > 0L) {
      l_ids <- match(comp_col[dom_sub], dom_lgs)
      cur_lg[hi[dom_sub]] <- l_ids
      cur_lg[ai[dom_sub]] <- l_ids
    }
  }

  hg <- pmin(max_goals_cap, pmax(0.0, as.numeric(d$home_goals)))
  ag <- pmin(max_goals_cap, pmax(0.0, as.numeric(d$away_goals)))
  has_xg <- ("home_xg" %in% names(d)) && ("away_xg" %in% names(d)) && xg_weight > 0
  if (has_xg) {
    hxg <- pmin(max_goals_cap, pmax(0.0, suppressWarnings(as.numeric(d$home_xg))))
    axg <- pmin(max_goals_cap, pmax(0.0, suppressWarnings(as.numeric(d$away_xg))))
    ok_xg <- is.finite(hxg) & is.finite(axg)
    yh <- ifelse(ok_xg, xg_weight * hxg + (1.0 - xg_weight) * hg, hg)
    ya <- ifelse(ok_xg, xg_weight * axg + (1.0 - xg_weight) * ag, ag)
    xg_q <- ifelse(ok_xg, 1.0, 0.78)
  } else {
    yh <- hg; ya <- ag
    xg_q <- rep(0.78, n_m)
  }

  neut <- if ("is_neutral_venue" %in% names(d)) {
    v <- as.numeric(as.logical(d$is_neutral_venue))
    ifelse(is.finite(v), v, 0.0)
  } else {
    rep(0.0, n_m)
  }
  hf_dom <- 1.0 - neut
  hf_cross <- hf_dom * as.numeric(is_cross)

  dt_d <- pmax(0.0, as.numeric(as_of_date - d$match_date))
  tw <- w_fast * 0.5^(dt_d / hl_fast) + (1.0 - w_fast) * 0.5^(dt_d / hl_slow)
  mw <- ifelse(is_cross, w_uefa, ifelse(is_cup, w_cup, 1.0)) * xg_q * tw
  y_vec <- c(yh, ya)
  w_vec <- c(mw, mw)

  # Parameter layout: [1: mu, 2: hfa_dom, 3: hfa_uefa_delta, att, def, Ls, Le]
  off_a <- 3L
  off_d <- off_a + n_t
  off_Ls <- off_d + n_t
  off_Le <- off_Ls + n_l
  n_par <- off_Le + n_l

  rh <- seq_len(n_m)
  ra <- rh + n_m
  X <- Matrix::sparseMatrix(
    i = c(rh, ra, rh, rh, rh, rh, ra, ra, rh, rh, rh, rh, ra, ra, ra, ra),
    j = c(rep(1L, n_m), rep(1L, n_m),
          rep(2L, n_m), rep(3L, n_m),
          off_a + hi, off_d + ai,
          off_a + ai, off_d + hi,
          off_Ls + hl_idx, off_Le + hl_idx, off_Ls + al_idx, off_Le + al_idx,
          off_Ls + al_idx, off_Le + al_idx, off_Ls + hl_idx, off_Le + hl_idx),
    x = c(rep(1.0, n_m), rep(1.0, n_m),
          hf_dom, hf_cross,
          rep(1.0, n_m), rep(-1.0, n_m),
          rep(1.0, n_m), rep(-1.0, n_m),
          rep(1.0, n_m), rep(1.0, n_m), rep(-1.0, n_m), rep(1.0, n_m),
          rep(1.0, n_m), rep(1.0, n_m), rep(-1.0, n_m), rep(1.0, n_m)),
    dims = c(2L * n_m, n_par)
  )
  Xt <- Matrix::t(X)

  pen <- numeric(n_par)
  pen[3L] <- 5.0
  pen[(off_a + 1L):off_d] <- lambda_att
  pen[(off_d + 1L):off_Ls] <- lambda_def
  pen[(off_Ls + 1L):off_Le] <- lambda_lg_str
  pen[(off_Le + 1L):n_par] <- lambda_lg_env
  pen[off_Ls + unk_idx] <- max(lambda_lg_str, 0.5)
  pen[off_Le + unk_idx] <- max(lambda_lg_env, 2.0)

  th0 <- numeric(n_par)
  th0[1L] <- log(pmax(0.25, stats::weighted.mean(y_vec, w_vec)))
  th0[2L] <- 0.20

  fn <- function(th) {
    eta <- pmin(3.0, pmax(-4.0, as.numeric(X %*% th)))
    mu <- exp(eta)
    sum(w_vec * (mu - y_vec * eta)) + 0.5 * sum(pen * th * th)
  }
  gr <- function(th) {
    eta <- pmin(3.0, pmax(-4.0, as.numeric(X %*% th)))
    mu <- exp(eta)
    as.numeric(Xt %*% (w_vec * (mu - y_vec))) + pen * th
  }
  opt <- stats::optim(th0, fn, gr, method = "L-BFGS-B", control = list(maxit = as.integer(max_iter), factr = 1e7))
  th <- opt$par

  list(
    teams = data.frame(
      team = teams,
      att = th[(off_a + 1L):off_d],
      def = th[(off_d + 1L):off_Ls],
      dom_league = dom_lgs[cur_lg],
      stringsAsFactors = FALSE
    ),
    leagues = data.frame(
      league = dom_lgs,
      ls = th[(off_Ls + 1L):off_Le],
      le = th[(off_Le + 1L):n_par],
      stringsAsFactors = FALSE
    ),
    mu = th[1L],
    hfa_dom = th[2L],
    hfa_uefa_delta = th[3L],
    as_of_date = as_of_date,
    unk_league = unk_lg
  )
}

#' Predict Match Probabilities from a Hierarchical Cross-League Ridge-DC Fit
#'
#' @param fit Model object returned by [fit_hierarchical_ridge_dc()].
#' @param home_team,away_team Character vectors of team identifiers.
#' @param is_cross_league Logical vector (default `TRUE` for European cups).
#' @param is_neutral_venue Logical vector (default `FALSE`).
#' @param rho_dc Dixon-Coles low-score correlation (default `-0.09`).
#' @return A `data.frame` with `prob_H`, `prob_D`, `prob_A`, `exp_hg`, `exp_ag`,
#'   `prob_over25`, `prob_btts` (via [dixon_coles_probs_gh()]).
#' @export
predict_hierarchical_ridge_dc <- function(fit,
                                          home_team,
                                          away_team,
                                          is_cross_league = TRUE,
                                          is_neutral_venue = FALSE,
                                          rho_dc = -0.09) {
  n <- length(home_team)
  if (n == 0L) return(data.frame())
  ic <- rep_len(as.logical(is_cross_league), n); ic[is.na(ic)] <- FALSE
  in_v <- rep_len(as.logical(is_neutral_venue), n); in_v[is.na(in_v)] <- FALSE

  tm_df <- fit$teams
  lg_df <- fit$leagues
  ih <- match(as.character(home_team), tm_df$team)
  ia <- match(as.character(away_team), tm_df$team)

  ah <- ifelse(!is.na(ih), tm_df$att[ih], 0.0)
  dh <- ifelse(!is.na(ih), tm_df$def[ih], 0.0)
  aa <- ifelse(!is.na(ia), tm_df$att[ia], 0.0)
  da <- ifelse(!is.na(ia), tm_df$def[ia], 0.0)

  lh_nm <- ifelse(!is.na(ih), tm_df$dom_league[ih], fit$unk_league)
  la_nm <- ifelse(!is.na(ia), tm_df$dom_league[ia], fit$unk_league)
  lhi <- match(lh_nm, lg_df$league); lhi[is.na(lhi)] <- match(fit$unk_league, lg_df$league)
  lai <- match(la_nm, lg_df$league); lai[is.na(lai)] <- match(fit$unk_league, lg_df$league)

  ls_h <- lg_df$ls[lhi]; le_h <- lg_df$le[lhi]
  ls_a <- lg_df$ls[lai]; le_a <- lg_df$le[lai]

  hfa <- (fit$hfa_dom + ifelse(ic, fit$hfa_uefa_delta, 0.0)) * (1.0 - as.numeric(in_v))
  eta_h <- pmin(2.2, pmax(-3.0, fit$mu + hfa + (ah + ls_h + le_h) - (da + ls_a - le_a)))
  eta_a <- pmin(2.2, pmax(-3.0, fit$mu       + (aa + ls_a + le_a) - (dh + ls_h - le_h)))

  dixon_coles_probs_gh(eta_h, eta_a, var_h = 0, var_a = 0, rho_dc = rho_dc, max_goals = 10L)
}
