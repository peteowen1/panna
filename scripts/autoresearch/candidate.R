# ==============================================================================
# candidate.R (EDITABLE during overnight autoresearch)
#
# Move-37 #4 (exp13_mirrored_enet_maxsharpe):
#   Exact Home/Away Mirrored Sparse Elastic-Net Multinomial Logistic Regression
#   (glmnet alpha in {0.05, 0.15, 0.35} on 276 strictly as-of pre-match features,
#   excl. league_*, match_month, and baseline probs) with zero-intercept-drift
#   logit alignment to x_b60_* and max-Sharpe / worst-season cluster-t selection
#   strictly via 4-season LOSO CV on train_df (<= 2025).
# ==============================================================================

.clip_p <- function(p) pmin(1 - 1e-6, pmax(1e-6, as.numeric(p)))

.softmax3 <- function(zH, zD, zA) {
  m <- pmax(zH, zD, zA)
  eH <- exp(zH - m); eD <- exp(zD - m); eA <- exp(zA - m)
  s <- eH + eD + eA
  cbind(eH / s, eD / s, eA / s)
}

.get_mirror_spec <- function(df) {
  exclude <- c(
    "home_goals", "away_goals", "tot_goals", "actual_gd", "result",
    "over25", "btts", "season_end_year", "match_month",
    "x_b60_H", "x_b60_D", "x_b60_A", "x_b24_H", "x_b24_D", "x_b24_A",
    "o25_b60", "o25_b24", "btts_b60", "btts_b24",
    "home_field", "is_neutral_venue"
  )
  num_cols <- setdiff(names(df)[vapply(df, is.numeric, logical(1L))], exclude)
  num_cols <- grep("^league_", num_cols, invert = TRUE, value = TRUE)
  keep <- vapply(num_cols, function(cn) {
    v <- df[[cn]]; ok <- is.finite(v)
    sum(ok) > 1000L && stats::sd(v[ok]) > 1e-8
  }, logical(1L))
  num_cols <- sort(num_cols[keep])

  home_cols <- grep("^home_|^expB_home_", num_cols, value = TRUE)
  pair_a <- sub("^home_", "away_", sub("^expB_home_", "expB_away_", home_cols))
  valid <- pair_a %in% num_cols
  home_cols <- home_cols[valid]
  away_cols <- pair_a[valid]
  diff_cols <- setdiff(grep("_diff$|^diff_", num_cols, value = TRUE), c(home_cols, away_cols))
  sym_cols  <- setdiff(num_cols, c(home_cols, away_cols, diff_cols))

  list(home_cols = home_cols, away_cols = away_cols,
       diff_cols = diff_cols, sym_cols = sym_cols,
       cols_ord  = c(home_cols, away_cols, diff_cols, sym_cols))
}

.build_mirrored <- function(df, spec, stats_obj = NULL, do_mirror = TRUE) {
  cols <- spec$cols_ord
  n <- nrow(df); p <- length(cols)
  M <- matrix(0.0, nrow = n, ncol = p)
  for (j in seq_len(p)) M[, j] <- as.numeric(df[[cols[j]]])
  nh <- length(spec$home_cols); nd <- length(spec$diff_cols)

  if (is.null(stats_obj)) {
    med <- vapply(seq_len(p), function(j) {
      ok <- is.finite(M[, j]); if (any(ok)) mean(M[ok, j]) else 0.0
    }, numeric(1L))
    for (j in seq_len(p)) { b <- !is.finite(M[, j]); if (any(b)) M[b, j] <- med[j] }
    if (nh > 0L) {
      m_ha <- 0.5 * (med[1:nh] + med[(nh + 1L):(2L * nh)])
      med[1:nh] <- m_ha; med[(nh + 1L):(2L * nh)] <- m_ha
    }
    if (nd > 0L) med[(2L * nh + 1L):(2L * nh + nd)] <- 0.0
    sd_ <- vapply(seq_len(p), function(j) stats::sd(M[, j]), numeric(1L))
    sd_[!is.finite(sd_) | sd_ < 1e-8] <- 1.0
    if (nh > 0L) {
      s_ha <- sqrt(0.5 * (sd_[1:nh]^2 + sd_[(nh + 1L):(2L * nh)]^2))
      sd_[1:nh] <- s_ha; sd_[(nh + 1L):(2L * nh)] <- s_ha
    }
    stats_obj <- list(med = med, sd_ = sd_)
  } else {
    for (j in seq_len(p)) { b <- !is.finite(M[, j]); if (any(b)) M[b, j] <- stats_obj$med[j] }
  }

  M <- sweep(sweep(M, 2L, stats_obj$med, "-"), 2L, stats_obj$sd_, "/")
  M[] <- pmax(-4.0, pmin(4.0, M))
  if (!do_mirror) {
    out <- cbind(M, 1.0)
    colnames(out) <- paste0("f", seq_len(ncol(out)))
    return(list(M = out, stats = stats_obj))
  }

  M_sw <- M
  if (nh > 0L) {
    M_sw[, 1:nh] <- M[, (nh + 1L):(2L * nh)]
    M_sw[, (nh + 1L):(2L * nh)] <- M[, 1:nh]
  }
  if (nd > 0L) M_sw[, (2L * nh + 1L):(2L * nh + nd)] <- -M[, (2L * nh + 1L):(2L * nh + nd)]
  out <- rbind(cbind(M, 1.0), cbind(M_sw, -1.0))
  colnames(out) <- paste0("f", seq_len(ncol(out)))
  list(M = out, stats = stats_obj)
}

.compute_align_shifts <- function(P_tr_m, df_tr) {
  bH <- log(.clip_p(df_tr$x_b60_H))
  bD <- log(.clip_p(df_tr$x_b60_D))
  bA <- log(.clip_p(df_tr$x_b60_A))
  mH <- log(.clip_p(P_tr_m[, 1]))
  mD <- log(.clip_p(P_tr_m[, 2]))
  mA <- log(.clip_p(P_tr_m[, 3]))
  list(
    shift_ha = 0.5 * (mean(bH - bA) - mean(mH - mA)),
    shift_d  = mean(bD - 0.5 * (bH + bA)) - mean(mD - 0.5 * (mH + mA))
  )
}

.apply_align <- function(P_m, shifts) {
  .softmax3(
    log(.clip_p(P_m[, 1])) + shifts$shift_ha,
    log(.clip_p(P_m[, 2])) + shifts$shift_d,
    log(.clip_p(P_m[, 3])) - shifts$shift_ha
  )
}

.cluster_t <- function(d_vec, cl_id) {
  dt <- data.table::data.table(cl = as.character(cl_id), d = d_vec)[, .(s = sum(d), k = .N), by = cl]
  G <- nrow(dt)
  mu <- sum(dt$s) / sum(dt$k)
  se <- sqrt((G / max(1L, G - 1L)) * sum((dt$s - mu * dt$k)^2)) / sum(dt$k)
  mu / max(1e-12, se)
}

fit_candidate <- function(train_df) {
  spec <- .get_mirror_spec(train_df)
  seasons <- sort(unique(train_df$season_end_year))
  alpha_grid <- c(0.05, 0.15, 0.35)
  lam_grid   <- c(0.08, 0.04, 0.02, 0.01, 0.005)
  w_grid     <- c(0.06, 0.08, 0.10, 0.125, 0.15)
  K <- length(lam_grid)
  n <- nrow(train_df)

  folds <- lapply(seasons, function(s) {
    va <- which(train_df$season_end_year == s)
    tr_df <- train_df[-va]; va_df <- train_df[va]
    tr_aug  <- .build_mirrored(tr_df, spec, NULL, do_mirror = TRUE)
    tr_orig <- .build_mirrored(tr_df, spec, tr_aug$stats, do_mirror = FALSE)
    va_orig <- .build_mirrored(va_df, spec, tr_aug$stats, do_mirror = FALSE)
    y_o <- tr_df$result
    y_s <- ifelse(y_o == "H", "A", ifelse(y_o == "A", "H", "D"))
    list(va = va, tr_df = tr_df, tr_M = tr_aug$M, tr_ori = tr_orig$M, va_ori = va_orig$M,
         y_aug = factor(c(y_o, y_s), levels = c("H", "D", "A")))
  })

  bH <- log(.clip_p(train_df$x_b60_H))
  bD <- log(.clip_p(train_df$x_b60_D))
  bA <- log(.clip_p(train_df$x_b60_A))
  res <- train_df$result
  P_base <- .softmax3(bH, bD, bA)
  ll_base <- -log(.clip_p(ifelse(res == "H", P_base[, 1], ifelse(res == "D", P_base[, 2], P_base[, 3]))))
  mw <- format(as.Date(train_df$match_date), "%G-W%V")
  s_idx_list <- lapply(seasons, function(s) which(train_df$season_end_year == s))

  best_score <- Inf
  best_alpha <- 0.05; best_k <- 3L; best_w <- 0.10
  best_oof_H <- NULL; best_oof_D <- NULL; best_oof_A <- NULL

  for (alp in alpha_grid) {
    oH <- matrix(0.0, nrow = n, ncol = K)
    oD <- matrix(0.0, nrow = n, ncol = K)
    oA <- matrix(0.0, nrow = n, ncol = K)
    for (fl in folds) {
      fit <- glmnet::glmnet(
        x = fl$tr_M, y = fl$y_aug, family = "multinomial", alpha = alp,
        lambda = lam_grid, standardize = FALSE, control = list(thresh = 1e-6)
      )
      pt <- stats::predict(fit, newx = fl$tr_ori, s = lam_grid, type = "response")
      pv <- stats::predict(fit, newx = fl$va_ori, s = lam_grid, type = "response")
      for (k in seq_len(K)) {
        sh <- .compute_align_shifts(pt[, c("H", "D", "A"), k], fl$tr_df)
        Pa <- .apply_align(pv[, c("H", "D", "A"), k], sh)
        oH[fl$va, k] <- Pa[, 1]; oD[fl$va, k] <- Pa[, 2]; oA[fl$va, k] <- Pa[, 3]
      }
    }
    for (k in seq_len(K)) {
      gH <- log(.clip_p(oH[, k])); gD <- log(.clip_p(oD[, k])); gA <- log(.clip_p(oA[, k]))
      for (w in w_grid) {
        P <- .softmax3((1.0 - w) * bH + w * gH, (1.0 - w) * bD + w * gD, (1.0 - w) * bA + w * gA)
        d <- -log(.clip_p(ifelse(res == "H", P[, 1], ifelse(res == "D", P[, 2], P[, 3])))) - ll_base
        t_all <- .cluster_t(d, mw)
        t_max <- max(vapply(s_idx_list, function(ix) .cluster_t(d[ix], mw[ix]), numeric(1L)))
        # Maximize cross-season reliability: minimize (0.5 * t_all + worst_season_t)
        score <- 0.5 * t_all + t_max
        if (score < best_score) {
          best_score <- score
          best_alpha <- alp; best_k <- k; best_w <- w
          best_oof_H <- oH[, k]; best_oof_D <- oD[, k]; best_oof_A <- oA[, k]
        }
      }
    }
  }

  best_lam <- lam_grid[best_k]
  full_aug  <- .build_mirrored(train_df, spec, NULL, do_mirror = TRUE)
  full_orig <- .build_mirrored(train_df, spec, full_aug$stats, do_mirror = FALSE)
  y_o <- train_df$result
  y_s <- ifelse(y_o == "H", "A", ifelse(y_o == "A", "H", "D"))
  y_aug <- factor(c(y_o, y_s), levels = c("H", "D", "A"))

  full_fit <- glmnet::glmnet(
    x = full_aug$M, y = y_aug, family = "multinomial", alpha = best_alpha,
    lambda = lam_grid[seq_len(best_k)], standardize = FALSE, control = list(thresh = 1e-7)
  )
  pr_full <- stats::predict(full_fit, newx = full_orig$M, s = best_lam, type = "response")[, , 1][, c("H", "D", "A")]
  shifts <- .compute_align_shifts(pr_full, train_df)

  P_oof <- .softmax3(
    (1.0 - best_w) * bH + best_w * log(.clip_p(best_oof_H)),
    (1.0 - best_w) * bD + best_w * log(.clip_p(best_oof_D)),
    (1.0 - best_w) * bA + best_w * log(.clip_p(best_oof_A))
  )
  d_prob <- P_oof[, 1] - P_oof[, 3]
  gd_fit <- stats::lm(actual_gd ~ d_prob,
                      data = data.frame(actual_gd = train_df$actual_gd, d_prob = d_prob))
  gd_c <- stats::coef(gd_fit)

  list(
    name       = "exp13_mirrored_enet_maxsharpe",
    spec       = spec,
    stats      = full_aug$stats,
    glm_fit    = full_fit,
    best_alpha = best_alpha,
    best_lam   = best_lam,
    best_w     = best_w,
    shifts     = shifts,
    gd_int     = unname(gd_c[1]),
    gd_slope   = unname(gd_c[2])
  )
}

predict_candidate <- function(model, test_x) {
  te_orig <- .build_mirrored(test_x, model$spec, model$stats, do_mirror = FALSE)
  pr <- stats::predict(model$glm_fit, newx = te_orig$M, s = model$best_lam, type = "response")[, , 1]
  if (is.null(dim(pr))) {
    pr <- matrix(pr, nrow = 1L, dimnames = list(NULL, names(pr)))
  }
  Pa <- .apply_align(pr[, c("H", "D", "A"), drop = FALSE], model$shifts)

  bH <- log(.clip_p(test_x$x_b60_H))
  bD <- log(.clip_p(test_x$x_b60_D))
  bA <- log(.clip_p(test_x$x_b60_A))
  w  <- model$best_w
  P  <- .softmax3(
    (1.0 - w) * bH + w * log(.clip_p(Pa[, 1])),
    (1.0 - w) * bD + w * log(.clip_p(Pa[, 2])),
    (1.0 - w) * bA + w * log(.clip_p(Pa[, 3]))
  )
  pH <- .clip_p(P[, 1]); pD <- .clip_p(P[, 2]); pA <- .clip_p(P[, 3])
  s <- pH + pD + pA
  pH <- pH / s; pD <- pD / s; pA <- pA / s
  pred_gd <- model$gd_int + model$gd_slope * (pH - pA)

  data.table::data.table(
    match_id = as.character(test_x$match_id),
    pH       = pH,
    pD       = pD,
    pA       = pA,
    pred_gd  = as.numeric(pred_gd)
  )
}
