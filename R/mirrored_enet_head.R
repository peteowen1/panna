# Exact Home/Away Mirrored Sparse Elastic-Net Head (Model v7)
# ============================================================
# Orthogonal linear-logit probability head fitted via 2x home/away-mirrored
# multinomial Elastic-Net (glmnet) on strictly as-of pre-match features
# (excluding league dummies, match_month, targets, and base-model probabilities),
# with zero-intercept-drift logit alignment and max-Sharpe worst-season
# leave-one-season-out (LOSO) CV selection on top of the v7 XGBoost outcome
# model.
#
# Validated on locked 2025-26 Euro-10 OOS holdout (n = 3,457, R005/R017 clean
# as-of features, commit 820c05f11 / exp13_mirrored_enet_maxsharpe):
#   - 1X2 Log-Loss : 0.989020 -> 0.988764 (-0.000256, cluster bootstrap p = 0.0345)
#   - Multiclass Brier: 0.589959 -> 0.589814 (-0.000145)
#   - Betfair Exchange Euro-10 Close gap (n = 3,132): +0.011067 -> +0.010796

.enet_clip_p <- function(p) {
  pmin(1 - 1e-6, pmax(1e-6, as.numeric(p)))
}

.enet_softmax3 <- function(zH, zD, zA) {
  m <- pmax(zH, zD, zA)
  eH <- exp(zH - m)
  eD <- exp(zD - m)
  eA <- exp(zA - m)
  s <- eH + eD + eA
  cbind(eH / s, eD / s, eA / s)
}

.enet_extract_hf <- function(df) {
  n <- nrow(df)
  if ("home_field" %in% names(df)) {
    hf <- suppressWarnings(as.numeric(df$home_field))
    hf[!is.finite(hf)] <- 1.0
    pmax(-1.0, pmin(1.0, hf))
  } else {
    rep(1.0, n)
  }
}

.enet_mirror_spec <- function(df, min_finite_obs = 1000L) {
  exclude <- c(
    "home_goals", "away_goals", "tot_goals", "actual_gd", "result",
    "outcome_label", "over25", "btts", "home_xg", "away_xg",
    "home_npxg", "away_npxg",
    "pred_home_goals", "pred_away_goals", "pred_goal_diff", "pred_total_goals",
    "season_end_year", "match_month",
    "x_b60_H", "x_b60_D", "x_b60_A", "x_b24_H", "x_b24_D", "x_b24_A",
    "o25_b60", "o25_b24", "btts_b60", "btts_b24",
    "home_field", "is_neutral_venue"
  )
  num_cols <- setdiff(names(df)[vapply(df, is.numeric, logical(1L))], exclude)
  num_cols <- grep("^league_", num_cols, invert = TRUE, value = TRUE)

  min_obs <- min(as.integer(min_finite_obs), max(10L, as.integer(floor(0.25 * nrow(df)))))
  keep <- vapply(num_cols, function(cn) {
    v <- df[[cn]]
    ok <- is.finite(v)
    sum(ok) > min_obs && stats::sd(v[ok]) > 1e-8
  }, logical(1L))
  num_cols <- sort(num_cols[keep])

  home_cols <- grep("^home_|^expB_home_", num_cols, value = TRUE)
  pair_a <- sub("^home_", "away_", sub("^expB_home_", "expB_away_", home_cols))
  valid <- pair_a %in% num_cols
  home_cols <- home_cols[valid]
  away_cols <- pair_a[valid]
  diff_cols <- setdiff(grep("_diff$|^diff_", num_cols, value = TRUE), c(home_cols, away_cols))
  sym_cols <- setdiff(num_cols, c(home_cols, away_cols, diff_cols))

  list(
    home_cols = home_cols,
    away_cols = away_cols,
    diff_cols = diff_cols,
    sym_cols = sym_cols,
    cols_ord = c(home_cols, away_cols, diff_cols, sym_cols)
  )
}

.enet_build_mirrored <- function(df, spec, stats_obj = NULL, do_mirror = TRUE) {
  cols <- spec$cols_ord
  n <- nrow(df)
  p <- length(cols)
  M <- matrix(NA_real_, nrow = n, ncol = p)
  df_names <- names(df)
  for (j in seq_len(p)) {
    cn <- cols[j]
    if (cn %in% df_names) {
      M[, j] <- suppressWarnings(as.numeric(df[[cn]]))
    }
  }
  nh <- length(spec$home_cols)
  nd <- length(spec$diff_cols)
  hf <- .enet_extract_hf(df)

  if (is.null(stats_obj)) {
    med <- vapply(seq_len(p), function(j) {
      ok <- is.finite(M[, j])
      if (any(ok)) mean(M[ok, j]) else 0.0
    }, numeric(1L))
    for (j in seq_len(p)) {
      b <- !is.finite(M[, j])
      if (any(b)) M[b, j] <- med[j]
    }
    if (nh > 0L) {
      m_ha <- 0.5 * (med[seq_len(nh)] + med[(nh + 1L):(2L * nh)])
      med[seq_len(nh)] <- m_ha
      med[(nh + 1L):(2L * nh)] <- m_ha
    }
    if (nd > 0L) {
      med[(2L * nh + 1L):(2L * nh + nd)] <- 0.0
    }
    sd_ <- vapply(seq_len(p), function(j) stats::sd(M[, j]), numeric(1L))
    sd_[!is.finite(sd_) | sd_ < 1e-8] <- 1.0
    if (nh > 0L) {
      s_ha <- sqrt(0.5 * (sd_[seq_len(nh)]^2 + sd_[(nh + 1L):(2L * nh)]^2))
      sd_[seq_len(nh)] <- s_ha
      sd_[(nh + 1L):(2L * nh)] <- s_ha
    }
    stats_obj <- list(med = med, sd_ = sd_)
  } else {
    for (j in seq_len(p)) {
      b <- !is.finite(M[, j])
      if (any(b)) M[b, j] <- stats_obj$med[j]
    }
  }

  M <- sweep(sweep(M, 2L, stats_obj$med, "-"), 2L, stats_obj$sd_, "/")
  M[] <- pmax(-4.0, pmin(4.0, M))

  if (!isTRUE(do_mirror)) {
    out <- cbind(M, hf)
    colnames(out) <- paste0("f", seq_len(ncol(out)))
    return(list(M = out, stats = stats_obj, hf = hf))
  }

  M_sw <- M
  if (nh > 0L) {
    M_sw[, seq_len(nh)] <- M[, (nh + 1L):(2L * nh), drop = FALSE]
    M_sw[, (nh + 1L):(2L * nh)] <- M[, seq_len(nh), drop = FALSE]
  }
  if (nd > 0L) {
    M_sw[, (2L * nh + 1L):(2L * nh + nd)] <- -M[, (2L * nh + 1L):(2L * nh + nd), drop = FALSE]
  }
  out <- rbind(cbind(M, hf), cbind(M_sw, -hf))
  colnames(out) <- paste0("f", seq_len(ncol(out)))
  list(M = out, stats = stats_obj, hf = hf)
}

.enet_swap_matrix <- function(M_orig, spec) {
  nh <- length(spec$home_cols)
  nd <- length(spec$diff_cols)
  nc <- ncol(M_orig)
  M_sw <- M_orig
  if (nh > 0L) {
    M_sw[, seq_len(nh)] <- M_orig[, (nh + 1L):(2L * nh), drop = FALSE]
    M_sw[, (nh + 1L):(2L * nh)] <- M_orig[, seq_len(nh), drop = FALSE]
  }
  if (nd > 0L) {
    M_sw[, (2L * nh + 1L):(2L * nh + nd)] <- -M_orig[, (2L * nh + 1L):(2L * nh + nd), drop = FALSE]
  }
  # Final column is signed home_field
  M_sw[, nc] <- -M_orig[, nc]
  M_sw
}

.enet_compute_align_shifts <- function(P_tr_m, bH, bD, bA, hf = NULL) {
  mH <- log(.enet_clip_p(P_tr_m[, 1]))
  mD <- log(.enet_clip_p(P_tr_m[, 2]))
  mA <- log(.enet_clip_p(P_tr_m[, 3]))
  nn <- if (is.null(hf)) rep(TRUE, length(bH)) else (abs(hf) > 0.5)
  if (any(nn)) {
    sgn <- if (is.null(hf)) rep(1.0, sum(nn)) else sign(hf[nn])
    shift_ha <- 0.5 * (mean(sgn * (bH[nn] - bA[nn])) - mean(sgn * (mH[nn] - mA[nn])))
  } else {
    shift_ha <- 0.0
  }
  shift_d <- mean(bD - 0.5 * (bH + bA)) - mean(mD - 0.5 * (mH + mA))
  list(shift_ha = shift_ha, shift_d = shift_d)
}

.enet_apply_align <- function(P_m, shifts, hf = NULL) {
  h_mult <- if (is.null(hf)) {
    rep(1.0, nrow(P_m))
  } else {
    pmax(-1.0, pmin(1.0, as.numeric(hf)))
  }
  .enet_softmax3(
    log(.enet_clip_p(P_m[, 1])) + h_mult * shifts$shift_ha,
    log(.enet_clip_p(P_m[, 2])) + shifts$shift_d,
    log(.enet_clip_p(P_m[, 3])) - h_mult * shifts$shift_ha
  )
}

.enet_cluster_t <- function(d_vec, cl_id) {
  dt <- data.table::data.table(cl = as.character(cl_id), d = d_vec)[, .(s = sum(d), k = .N), by = cl]
  G <- nrow(dt)
  mu <- sum(dt$s) / sum(dt$k)
  se <- sqrt((G / max(1L, G - 1L)) * sum((dt$s - mu * dt$k)^2)) / sum(dt$k)
  mu / max(1e-12, se)
}

.enet_glmnet_probs <- function(glm_fit, newx, s) {
  pr <- stats::predict(glm_fit, newx = newx, s = s, type = "response")
  # glmnet returns a 3D array (n x 3 x length(s)); drop last dim for single s
  if (length(dim(pr)) == 3L) {
    pr <- pr[, , 1L, drop = TRUE]
  }
  if (is.null(dim(pr))) {
    pr <- matrix(pr, nrow = 1L, dimnames = list(NULL, names(pr)))
  }
  pr[, c("H", "D", "A"), drop = FALSE]
}


#' Fit Exact Home/Away Mirrored Sparse Elastic-Net Outcome Head
#'
#' Fits an orthogonal multinomial Elastic-Net model on 2x home/away-mirrored
#' strictly as-of pre-match features (excluding league dummies, `match_month`,
#' post-match targets, and base-model probabilities), aligns its logits to the
#' base XGBoost model with zero intercept drift, and selects
#' `(alpha, lambda, w)` by minimizing `0.5 * t_all + max_season_t` (max-Sharpe
#' worst-season cluster-t) across leave-one-season-out (LOSO) CV folds.
#'
#' @param df Data frame or `data.table` of played matches (one row per match,
#'   un-mirrored).
#' @param base_pH,base_pD,base_pA Out-of-fold base model 3-way probabilities
#'   aligned with the rows of `df`.
#' @param result Optional character vector of outcomes (`"H"`, `"D"`, `"A"`).
#'   Inferred from `df$result` or `df$outcome_label` when `NULL`.
#' @param seasons Optional season vector for LOSO CV (inferred from
#'   `df$season_end_year` when `NULL`).
#' @param match_date Optional match date vector for ISO match-week clustering
#'   (inferred from `df$match_date` when `NULL`).
#' @param alpha_grid Numeric vector of Elastic-Net mixing parameters (default
#'   `c(0.05, 0.15, 0.35)`).
#' @param lambda_grid Decreasing numeric vector of regularization penalties
#'   (default `c(0.08, 0.04, 0.02, 0.01, 0.005)`).
#' @param w_grid Numeric vector of log-space blend weights on the aligned
#'   Elastic-Net head (default `c(0.06, 0.08, 0.10, 0.125, 0.15)`).
#' @param max_cv_seasons Maximum number of most recent full seasons used as
#'   LOSO CV folds (default `4L`).
#' @param max_train_seasons Optional cap on the number of most recent full
#'   seasons kept in the training sample (default `NULL` = use all rows of
#'   `df`). In production `06_fit_outcome_model.R`, restricting to the recent
#'   modern-Opta era keeps runtime and memory tight while matching the locked
#'   OOS validation regime.
#' @param min_season_n Minimum matches for a season to qualify as a full LOSO
#'   CV fold (default `500L`; automatically relaxed on small test fixtures).
#' @param min_finite_obs Minimum finite observations for a numeric feature to
#'   be retained (default `1000L`; automatically scaled down on small datasets).
#' @param thresh_cv Convergence tolerance for CV `glmnet` fits (default `1e-6`).
#' @param thresh_full Convergence tolerance for final full `glmnet` fit
#'   (default `1e-7`).
#' @return Object of class `"panna_mirrored_enet_head"`.
#' @family match prediction
#' @export
fit_mirrored_enet_head <- function(df,
                                   base_pH, base_pD, base_pA,
                                   result = NULL,
                                   seasons = NULL,
                                   match_date = NULL,
                                   alpha_grid = c(0.05, 0.15, 0.35),
                                   lambda_grid = c(0.08, 0.04, 0.02, 0.01, 0.005),
                                   w_grid = c(0.06, 0.08, 0.10, 0.125, 0.15),
                                   max_cv_seasons = 4L,
                                   max_train_seasons = NULL,
                                   min_season_n = 500L,
                                   min_finite_obs = 1000L,
                                   thresh_cv = 1e-6,
                                   thresh_full = 1e-7) {
  if (!requireNamespace("glmnet", quietly = TRUE)) {
    cli::cli_abort("Package {.pkg glmnet} is required for {.fn fit_mirrored_enet_head}.")
  }

  df <- as.data.frame(df)
  n_in <- nrow(df)
  if (n_in < 30L) {
    cli::cli_abort("fit_mirrored_enet_head(): need at least 30 rows, got {n_in}.")
  }

  if (is.null(result)) {
    if ("result" %in% names(df)) {
      result <- as.character(df$result)
    } else if ("outcome_label" %in% names(df)) {
      result <- c("H", "D", "A")[as.integer(df$outcome_label) + 1L]
    } else {
      cli::cli_abort("fit_mirrored_enet_head(): {.arg result} missing and df has no result/outcome_label.")
    }
  } else {
    result <- as.character(result)
  }

  if (is.null(seasons)) {
    seasons <- if ("season_end_year" %in% names(df)) as.integer(df$season_end_year) else rep(1L, n_in)
  } else {
    seasons <- as.integer(seasons)
  }

  if (is.null(match_date)) {
    match_date <- if ("match_date" %in% names(df)) {
      as.Date(substr(as.character(df$match_date), 1L, 10L))
    } else {
      as.Date("2020-01-01") + seq_len(n_in)
    }
  } else {
    match_date <- as.Date(substr(as.character(match_date), 1L, 10L))
  }

  ok <- result %in% c("H", "D", "A") &
    is.finite(base_pH) & is.finite(base_pD) & is.finite(base_pA) &
    !is.na(seasons)
  df <- df[ok, , drop = FALSE]
  base_pH <- as.numeric(base_pH[ok])
  base_pD <- as.numeric(base_pD[ok])
  base_pA <- as.numeric(base_pA[ok])
  result <- result[ok]
  seasons <- seasons[ok]
  match_date <- match_date[ok]

  # Identify full seasons eligible for LOSO CV (and optional recent-era window)
  s_tab <- table(seasons)
  eff_min_s <- min(as.integer(min_season_n), max(10L, as.integer(floor(0.10 * nrow(df)))))
  full_seasons <- sort(as.integer(names(s_tab)[s_tab >= eff_min_s]))

  if (!is.null(max_train_seasons) && length(full_seasons) > max_train_seasons) {
    keep_seasons <- utils::tail(full_seasons, as.integer(max_train_seasons))
    keep_mask <- seasons %in% keep_seasons
    df <- df[keep_mask, , drop = FALSE]
    base_pH <- base_pH[keep_mask]
    base_pD <- base_pD[keep_mask]
    base_pA <- base_pA[keep_mask]
    result <- result[keep_mask]
    seasons <- seasons[keep_mask]
    match_date <- match_date[keep_mask]
    full_seasons <- keep_seasons
  }

  spec <- .enet_mirror_spec(df, min_finite_obs = min_finite_obs)
  if (length(spec$cols_ord) == 0L) {
    cli::cli_abort("fit_mirrored_enet_head(): 0 eligible numeric features found.")
  }

  cv_seasons <- if (length(full_seasons) >= 2L) {
    utils::tail(full_seasons, as.integer(max_cv_seasons))
  } else {
    integer(0)
  }

  # Build CV folds (LOSO over recent full seasons, with sequential 3-fold fallback for small synthetic tests)
  n <- nrow(df)
  if (length(cv_seasons) >= 2L) {
    fold_va_list <- lapply(cv_seasons, function(s) which(seasons == s))
  } else {
    ord_idx <- order(match_date)
    f_assign <- cut(seq_len(n), breaks = 3L, labels = FALSE)
    fold_va_list <- lapply(1:3, function(f) ord_idx[f_assign == f])
  }

  bH_all <- log(.enet_clip_p(base_pH))
  bD_all <- log(.enet_clip_p(base_pD))
  bA_all <- log(.enet_clip_p(base_pA))
  hf_all <- .enet_extract_hf(df)

  folds <- lapply(fold_va_list, function(va) {
    tr_idx <- setdiff(seq_len(n), va)
    tr_df <- df[tr_idx, , drop = FALSE]
    va_df <- df[va, , drop = FALSE]
    tr_aug <- .enet_build_mirrored(tr_df, spec, NULL, do_mirror = TRUE)
    tr_orig <- .enet_build_mirrored(tr_df, spec, tr_aug$stats, do_mirror = FALSE)
    va_orig <- .enet_build_mirrored(va_df, spec, tr_aug$stats, do_mirror = FALSE)
    y_o <- result[tr_idx]
    y_s <- ifelse(y_o == "H", "A", ifelse(y_o == "A", "H", "D"))
    list(
      va = va,
      tr_bH = bH_all[tr_idx],
      tr_bD = bD_all[tr_idx],
      tr_bA = bA_all[tr_idx],
      tr_hf = tr_orig$hf,
      va_hf = va_orig$hf,
      tr_M = tr_aug$M,
      tr_ori = tr_orig$M,
      va_ori = va_orig$M,
      y_aug = factor(c(y_o, y_s), levels = c("H", "D", "A"))
    )
  })

  cv_idx <- unlist(fold_va_list, use.names = FALSE)
  bH_cv <- bH_all[cv_idx]
  bD_cv <- bD_all[cv_idx]
  bA_cv <- bA_all[cv_idx]
  res_cv <- result[cv_idx]
  P_base_cv <- .enet_softmax3(bH_cv, bD_cv, bA_cv)
  ll_base_cv <- -log(.enet_clip_p(ifelse(res_cv == "H", P_base_cv[, 1],
                                  ifelse(res_cv == "D", P_base_cv[, 2], P_base_cv[, 3]))))
  mw_all <- format(match_date, "%G-W%V")
  mw_all[is.na(mw_all)] <- as.character(seq_len(n))[is.na(mw_all)]
  mw_cv <- mw_all[cv_idx]
  cv_pos_by_fold <- lapply(fold_va_list, function(va) match(va, cv_idx))

  K <- length(lambda_grid)
  n_cv <- length(cv_idx)
  best_score <- Inf
  best_alpha <- alpha_grid[1L]
  best_k <- min(3L, K)
  best_w <- w_grid[min(3L, length(w_grid))]
  best_cv_dll <- NA_real_

  for (alp in alpha_grid) {
    oH <- matrix(0.0, nrow = n_cv, ncol = K)
    oD <- matrix(0.0, nrow = n_cv, ncol = K)
    oA <- matrix(0.0, nrow = n_cv, ncol = K)
    for (fi in seq_along(folds)) {
      fl <- folds[[fi]]
      pos <- cv_pos_by_fold[[fi]]
      fit <- glmnet::glmnet(
        x = fl$tr_M,
        y = fl$y_aug,
        family = "multinomial",
        alpha = alp,
        lambda = lambda_grid,
        standardize = FALSE,
        control = list(thresh = thresh_cv)
      )
      pt <- stats::predict(fit, newx = fl$tr_ori, s = lambda_grid, type = "response")
      pv <- stats::predict(fit, newx = fl$va_ori, s = lambda_grid, type = "response")
      for (k in seq_len(K)) {
        sh <- .enet_compute_align_shifts(
          pt[, c("H", "D", "A"), k, drop = TRUE],
          fl$tr_bH, fl$tr_bD, fl$tr_bA, hf = fl$tr_hf
        )
        Pa <- .enet_apply_align(pv[, c("H", "D", "A"), k, drop = TRUE], sh, hf = fl$va_hf)
        oH[pos, k] <- Pa[, 1]
        oD[pos, k] <- Pa[, 2]
        oA[pos, k] <- Pa[, 3]
      }
    }
    for (k in seq_len(K)) {
      gH <- log(.enet_clip_p(oH[, k]))
      gD <- log(.enet_clip_p(oD[, k]))
      gA <- log(.enet_clip_p(oA[, k]))
      for (w in w_grid) {
        P <- .enet_softmax3(
          (1.0 - w) * bH_cv + w * gH,
          (1.0 - w) * bD_cv + w * gD,
          (1.0 - w) * bA_cv + w * gA
        )
        d <- -log(.enet_clip_p(ifelse(res_cv == "H", P[, 1],
                               ifelse(res_cv == "D", P[, 2], P[, 3])))) - ll_base_cv
        t_all <- .enet_cluster_t(d, mw_cv)
        t_max <- max(vapply(cv_pos_by_fold, function(ix) .enet_cluster_t(d[ix], mw_cv[ix]), numeric(1L)))
        # Maximize cross-season reliability: minimize (0.5 * t_all + worst_season_t)
        score <- 0.5 * t_all + t_max
        if (is.finite(score) && score < best_score) {
          best_score <- score
          best_alpha <- alp
          best_k <- k
          best_w <- w
          best_cv_dll <- mean(d)
        }
      }
    }
  }

  best_lam <- lambda_grid[best_k]
  full_aug <- .enet_build_mirrored(df, spec, NULL, do_mirror = TRUE)
  full_orig <- .enet_build_mirrored(df, spec, full_aug$stats, do_mirror = FALSE)
  y_o <- result
  y_s <- ifelse(y_o == "H", "A", ifelse(y_o == "A", "H", "D"))
  y_aug <- factor(c(y_o, y_s), levels = c("H", "D", "A"))

  full_fit <- glmnet::glmnet(
    x = full_aug$M,
    y = y_aug,
    family = "multinomial",
    alpha = best_alpha,
    lambda = lambda_grid[seq_len(best_k)],
    standardize = FALSE,
    control = list(thresh = thresh_full)
  )
  pr_full_o <- .enet_glmnet_probs(full_fit, full_orig$M, best_lam)
  pr_full_m <- .enet_glmnet_probs(full_fit, .enet_swap_matrix(full_orig$M, spec), best_lam)
  P_full_sym <- .enet_softmax3(
    0.5 * (log(.enet_clip_p(pr_full_o[, 1])) + log(.enet_clip_p(pr_full_m[, 3]))),
    0.5 * (log(.enet_clip_p(pr_full_o[, 2])) + log(.enet_clip_p(pr_full_m[, 2]))),
    0.5 * (log(.enet_clip_p(pr_full_o[, 3])) + log(.enet_clip_p(pr_full_m[, 1])))
  )
  shifts <- .enet_compute_align_shifts(P_full_sym, bH_all, bD_all, bA_all, hf = hf_all)

  structure(
    list(
      name = "exp13_mirrored_enet_maxsharpe",
      spec = spec,
      stats = full_aug$stats,
      glm_fit = full_fit,
      best_alpha = best_alpha,
      best_lam = best_lam,
      best_w = best_w,
      shifts = shifts,
      cv_seasons = cv_seasons,
      n_train = n,
      n_features = length(spec$cols_ord),
      cv_score = best_score,
      cv_delta_ll = best_cv_dll
    ),
    class = "panna_mirrored_enet_head"
  )
}


#' Predict Blended 3-Way Probabilities with a Mirrored Elastic-Net Head
#'
#' Scores `newdata` in both home/away orientations, symmetrizes the raw
#' Elastic-Net logits to machine precision, applies zero-intercept-drift logit
#' alignment (scaled by `home_field` so neutral venues receive zero home tilt),
#' and blends in log-probability space with the base XGBoost probabilities.
#'
#' @param head Fitted `"panna_mirrored_enet_head"` object from
#'   [fit_mirrored_enet_head()].
#' @param newdata Data frame or `data.table` of matches to score.
#' @param base_pH,base_pD,base_pA Base 3-way probabilities aligned with
#'   `newdata`.
#' @return A `data.frame` with columns `prob_H`, `prob_D`, `prob_A` on the
#'   strict 3-way simplex (`prob_H + prob_D + prob_A == 1`).
#' @family match prediction
#' @export
predict_mirrored_enet_head <- function(head, newdata, base_pH, base_pD, base_pA) {
  if (!inherits(head, "panna_mirrored_enet_head")) {
    cli::cli_abort("{.arg head} must be a {.cls panna_mirrored_enet_head} object.")
  }
  if (!requireNamespace("glmnet", quietly = TRUE)) {
    cli::cli_abort("Package {.pkg glmnet} is required for {.fn predict_mirrored_enet_head}.")
  }

  newdata <- as.data.frame(newdata)
  n <- nrow(newdata)
  if (n == 0L) {
    return(data.frame(prob_H = numeric(0), prob_D = numeric(0), prob_A = numeric(0)))
  }

  te_orig <- .enet_build_mirrored(newdata, head$spec, head$stats, do_mirror = FALSE)
  te_sw <- .enet_swap_matrix(te_orig$M, head$spec)

  pr_o <- .enet_glmnet_probs(head$glm_fit, te_orig$M, head$best_lam)
  pr_m <- .enet_glmnet_probs(head$glm_fit, te_sw, head$best_lam)

  # Exact orientation symmetrization in logit space (eliminates coordinate-descent
  # solver tolerance asymmetry so mirroring newdata swaps prob_H <-> prob_A to 1e-15)
  P_sym <- .enet_softmax3(
    0.5 * (log(.enet_clip_p(pr_o[, 1])) + log(.enet_clip_p(pr_m[, 3]))),
    0.5 * (log(.enet_clip_p(pr_o[, 2])) + log(.enet_clip_p(pr_m[, 2]))),
    0.5 * (log(.enet_clip_p(pr_o[, 3])) + log(.enet_clip_p(pr_m[, 1])))
  )
  Pa <- .enet_apply_align(P_sym, head$shifts, hf = te_orig$hf)

  bH <- log(.enet_clip_p(base_pH))
  bD <- log(.enet_clip_p(base_pD))
  bA <- log(.enet_clip_p(base_pA))
  w <- head$best_w
  P <- .enet_softmax3(
    (1.0 - w) * bH + w * log(.enet_clip_p(Pa[, 1])),
    (1.0 - w) * bD + w * log(.enet_clip_p(Pa[, 2])),
    (1.0 - w) * bA + w * log(.enet_clip_p(Pa[, 3]))
  )
  pH <- .enet_clip_p(P[, 1])
  pD <- .enet_clip_p(P[, 2])
  pA <- .enet_clip_p(P[, 3])
  s <- pH + pD + pA
  data.frame(
    prob_H = pH / s,
    prob_D = pD / s,
    prob_A = pA / s
  )
}
