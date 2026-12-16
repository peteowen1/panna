# ==============================================================================
# candidate.R (EDITABLE during Football Corners autoresearch)
#
# H5 (h5_dual_head_sym_tot_enet_residual):
#   Dual-Head Exact H/A Mirrored Sparse Elastic-Net on top of Corners v2:
#     Head 1 (Team Corners): H4 exact H/A mirrored sparse Elastic-Net Poisson
#       GLM on 2*N pooled team-match observations (Kalman + Opta + EPR + S2C).
#     Head 2 (Total Corners Residual): Strictly symmetric total-corners sparse
#       Elastic-Net Poisson GLM with offset = log(mu_base_tot), combining
#       symmetric averages 0.5*(Mh + Ma) plus trailing-favorite mismatch &
#       wing-cross/box-touch style-clash terms (epr^2, elo^2, cross*clr,
#       box*blk, epr_fav*clr, epr_fav*blk).
#   All hyperparameters & blend weights (w_team, w_sym) selected strictly via
#   4-season LOSO CV max-Sharpe / worst-season cluster-t on train_df (<= 2025).
# ==============================================================================

.c_fit_nb_glm <- function(X, y, off, r_fixed, l2) {
  xm <- colMeans(X)
  xs <- apply(X, 2L, stats::sd)
  xs[!is.finite(xs) | xs < 1e-6] <- 1.0
  Xs <- sweep(sweep(X, 2L, xm, "-"), 2L, xs, "/")
  k <- ncol(Xs)
  fn <- function(par) {
    eta <- pmin(4.0, pmax(-2.0, off + par[1L] + as.vector(Xs %*% par[-1L])))
    mu  <- exp(eta)
    sum((y + r_fixed) * log(r_fixed + mu) - y * eta) + 0.5 * l2 * sum(par[-1L]^2)
  }
  gr <- function(par) {
    eta <- pmin(4.0, pmax(-2.0, off + par[1L] + as.vector(Xs %*% par[-1L])))
    mu  <- exp(eta)
    d_eta <- r_fixed * (mu - y) / (r_fixed + mu)
    c(sum(d_eta), as.vector(crossprod(Xs, d_eta)) + l2 * par[-1L])
  }
  opt <- stats::optim(rep(0.0, k + 1L), fn, gr, method = "BFGS")
  list(xm = xm, xs = xs, b0 = opt$par[1L], w = opt$par[-1L])
}

.c_pred_nb_glm <- function(m, X, off) {
  Xs <- sweep(sweep(X, 2L, m$xm, "-"), 2L, m$xs, "/")
  exp(pmin(4.0, pmax(-2.0, off + m$b0 + as.vector(Xs %*% m$w))))
}

.c_fit_mle_r <- function(y, mu) {
  m <- pmax(0.5, mu)
  opt <- stats::optimize(function(lr) {
    rv <- exp(lr)
    -mean(stats::dnbinom(as.integer(round(y)), size = rv, mu = m, log = TRUE))
  }, interval = c(log(10.0), log(300.0)))
  exp(opt$minimum)
}

.c_cluster_t <- function(d_vec, cl_id) {
  dt <- data.table::data.table(cl = as.character(cl_id), d = d_vec)[, .(s = sum(d), k = .N), by = cl]
  G <- nrow(dt)
  mu <- sum(dt$s) / sum(dt$k)
  se <- sqrt((G / max(1L, G - 1L)) * sum((dt$s - mu * dt$k)^2)) / sum(dt$k)
  mu / max(1e-12, se)
}

.c_build_team_pair_mats <- function(df, stats_obj = NULL) {
  sv <- function(cn) if (cn %in% names(df)) as.numeric(df[[cn]]) else rep(NA_real_, nrow(df))
  epr <- sv("epr_diff")
  elo <- sv("elo_diff")
  Mh <- cbind(
    c_att     = sv("c_h_att"),
    c_def     = sv("c_a_def"),
    c_opp_att = sv("c_a_att"),
    c_own_def = sv("c_h_def"),
    off_att   = sv("off_h_att"),
    off_def   = sv("off_a_def"),
    sot_att   = sv("sot_h_att"),
    sot_def   = sv("sot_a_def"),
    foul_att  = sv("foul_h_att"),
    foul_def  = sv("foul_a_def"),
    ktot_c    = sv("ktot_c_sum"),
    ktot_s    = sv("ktot_s_sum"),
    elo_for   = elo,
    abs_elo   = abs(elo),
    s2c_att   = sv("h_s2c_eb"),
    s2c_opp   = sv("a_s2c_eb"),
    sk_cross  = sv("home_sk_att_crosses"),
    sk_box    = sv("home_sk_att_touches_opp_box"),
    sk_shots  = sv("home_sk_att_shots"),
    sk_sot    = sv("home_sk_att_shots_on_target"),
    sk_att_c  = sv("home_sk_att_composite"),
    opp_blk   = sv("away_sk_def_blocks"),
    opp_clr   = sv("away_sk_def_clearances"),
    opp_aer   = sv("away_sk_def_aerial_won"),
    opp_def_c = sv("away_sk_def_composite"),
    op_xg_for = sv("home_roll_op_xg_for"),
    op_xg_ag  = sv("away_roll_op_xg_ag"),
    epr_for   = epr,
    abs_epr   = abs(epr),
    epr_fav   = pmax(0.0, epr),
    epr_dog   = pmax(0.0, -epr),
    pan_for   = sv("panna_diff"),
    att_epr   = sv("home_sum_epr"),
    def_epr   = sv("away_sum_epr"),
    high_line = sv("sum_high_line"),
    tot_opxg  = sv("tot_op_xg_matchup"),
    is_home   = 1.0
  )
  Ma <- cbind(
    c_att     = sv("c_a_att"),
    c_def     = sv("c_h_def"),
    c_opp_att = sv("c_h_att"),
    c_own_def = sv("c_a_def"),
    off_att   = sv("off_a_att"),
    off_def   = sv("off_h_def"),
    sot_att   = sv("sot_a_att"),
    sot_def   = sv("sot_h_def"),
    foul_att  = sv("foul_a_att"),
    foul_def  = sv("foul_h_def"),
    ktot_c    = sv("ktot_c_sum"),
    ktot_s    = sv("ktot_s_sum"),
    elo_for   = -elo,
    abs_elo   = abs(elo),
    s2c_att   = sv("a_s2c_eb"),
    s2c_opp   = sv("h_s2c_eb"),
    sk_cross  = sv("away_sk_att_crosses"),
    sk_box    = sv("away_sk_att_touches_opp_box"),
    sk_shots  = sv("away_sk_att_shots"),
    sk_sot    = sv("away_sk_att_shots_on_target"),
    sk_att_c  = sv("away_sk_att_composite"),
    opp_blk   = sv("home_sk_def_blocks"),
    opp_clr   = sv("home_sk_def_clearances"),
    opp_aer   = sv("home_sk_def_aerial_won"),
    opp_def_c = sv("home_sk_def_composite"),
    op_xg_for = sv("away_roll_op_xg_for"),
    op_xg_ag  = sv("home_roll_op_xg_ag"),
    epr_for   = -epr,
    abs_epr   = abs(epr),
    epr_fav   = pmax(0.0, -epr),
    epr_dog   = pmax(0.0, epr),
    pan_for   = -sv("panna_diff"),
    att_epr   = sv("away_sum_epr"),
    def_epr   = sv("home_sum_epr"),
    high_line = sv("sum_high_line"),
    tot_opxg  = sv("tot_op_xg_matchup"),
    is_home   = -1.0
  )
  p <- ncol(Mh)
  if (is.null(stats_obj)) {
    Mb <- rbind(Mh, Ma)
    med <- vapply(seq_len(p), function(j) { ok <- is.finite(Mb[, j]); if (any(ok)) mean(Mb[ok, j]) else 0.0 }, numeric(1L))
    for (j in seq_len(p)) {
      bh <- !is.finite(Mh[, j]); if (any(bh)) Mh[bh, j] <- med[j]
      ba <- !is.finite(Ma[, j]); if (any(ba)) Ma[ba, j] <- med[j]
    }
    Mb <- rbind(Mh, Ma)
    sd_ <- vapply(seq_len(p), function(j) stats::sd(Mb[, j]), numeric(1L))
    sd_[!is.finite(sd_) | sd_ < 1e-6] <- 1.0
    stats_obj <- list(med = med, sd_ = sd_)
  } else {
    for (j in seq_len(p)) {
      bh <- !is.finite(Mh[, j]); if (any(bh)) Mh[bh, j] <- stats_obj$med[j]
      ba <- !is.finite(Ma[, j]); if (any(ba)) Ma[ba, j] <- stats_obj$med[j]
    }
  }
  Mh <- sweep(sweep(Mh, 2L, stats_obj$med, "-"), 2L, stats_obj$sd_, "/")
  Ma <- sweep(sweep(Ma, 2L, stats_obj$med, "-"), 2L, stats_obj$sd_, "/")
  Mh[] <- pmax(-4.0, pmin(4.0, Mh))
  Ma[] <- pmax(-4.0, pmin(4.0, Ma))
  list(Mh = Mh, Ma = Ma, stats = stats_obj)
}

.c_build_sym_tot_mat <- function(df, tm, sym_stats = NULL) {
  sv <- function(cn) if (cn %in% names(df)) as.numeric(df[[cn]]) else rep(NA_real_, nrow(df))
  epr <- sv("epr_diff")
  elo <- sv("elo_diff")
  S_base <- 0.5 * (tm$Mh + tm$Ma)
  extra <- cbind(
    epr_sq        = epr^2,
    elo_sq        = elo^2,
    cross_x_clr   = sv("home_sk_att_crosses") * sv("away_sk_def_clearances") +
                    sv("away_sk_att_crosses") * sv("home_sk_def_clearances"),
    box_x_blk     = sv("home_sk_att_touches_opp_box") * sv("away_sk_def_blocks") +
                    sv("away_sk_att_touches_opp_box") * sv("home_sk_def_blocks"),
    epr_fav_x_clr = pmax(0.0, epr) * sv("away_sk_def_clearances") +
                    pmax(0.0, -epr) * sv("home_sk_def_clearances"),
    epr_fav_x_blk = pmax(0.0, epr) * sv("away_sk_def_blocks") +
                    pmax(0.0, -epr) * sv("home_sk_def_blocks")
  )
  pe <- ncol(extra)
  if (is.null(sym_stats)) {
    keep <- apply(S_base, 2L, stats::sd) > 1e-4
    med <- vapply(seq_len(pe), function(j) { ok <- is.finite(extra[, j]); if (any(ok)) mean(extra[ok, j]) else 0.0 }, numeric(1L))
    for (j in seq_len(pe)) { b <- !is.finite(extra[, j]); if (any(b)) extra[b, j] <- med[j] }
    sd_ <- vapply(seq_len(pe), function(j) stats::sd(extra[, j]), numeric(1L))
    sd_[!is.finite(sd_) | sd_ < 1e-6] <- 1.0
    sym_stats <- list(keep = keep, med = med, sd_ = sd_)
  } else {
    for (j in seq_len(pe)) { b <- !is.finite(extra[, j]); if (any(b)) extra[b, j] <- sym_stats$med[j] }
  }
  extra <- sweep(sweep(extra, 2L, sym_stats$med, "-"), 2L, sym_stats$sd_, "/")
  extra[] <- pmax(-4.0, pmin(4.0, extra))
  X <- cbind(S_base[, sym_stats$keep, drop = FALSE], extra)
  list(X = X, stats = sym_stats)
}

.c_fit_base <- function(tr) {
  f_tot <- c("c_h_att", "c_a_def", "c_a_att", "c_h_def",
             "off_h_att", "off_a_def", "off_a_att", "off_h_def",
             "sot_h_att", "sot_a_def", "sot_a_att", "sot_h_def",
             "elo_diff", "abs_elo_diff", "ktot_c_sum", "ktot_s_sum")
  f_h <- c("c_h_att", "c_a_def", "off_h_att", "off_a_def",
           "sot_h_att", "sot_a_def", "elo_diff", "abs_elo_diff",
           "ktot_c_sum", "ktot_s_sum")
  f_a <- c("c_a_att", "c_h_def", "off_a_att", "off_h_def",
           "sot_a_att", "sot_h_def", "neg_elo_diff", "abs_elo_diff",
           "ktot_c_sum", "ktot_s_sum")
  mat <- function(d, cols) { M <- as.matrix(d[, cols, with = FALSE]); M[!is.finite(M)] <- 0.0; M }
  ot <- log(pmax(1.0, tr$lg_ewma)); oh <- log(pmax(0.5, tr$bh_c)); oa <- log(pmax(0.5, tr$ba_c))
  mt <- .c_fit_nb_glm(mat(tr, f_tot), tr$tot_corners, ot, 55.0, 250.0)
  mh <- .c_fit_nb_glm(mat(tr, f_h),   tr$HC,          oh, 10.5, 150.0)
  ma <- .c_fit_nb_glm(mat(tr, f_a),   tr$AC,          oa, 10.5, 150.0)
  list(mt = mt, mh = mh, ma = ma, f_tot = f_tot, f_h = f_h, f_a = f_a)
}

.c_pred_base <- function(bm, df) {
  mat <- function(d, cols) { M <- as.matrix(d[, cols, with = FALSE]); M[!is.finite(M)] <- 0.0; M }
  ot <- log(pmax(1.0, df$lg_ewma)); oh <- log(pmax(0.5, df$bh_c)); oa <- log(pmax(0.5, df$ba_c))
  mu_t <- .c_pred_nb_glm(bm$mt, mat(df, bm$f_tot), ot)
  mu_h <- .c_pred_nb_glm(bm$mh, mat(df, bm$f_h),   oh)
  mu_a <- .c_pred_nb_glm(bm$ma, mat(df, bm$f_a),   oa)
  list(mu_tot = 0.5 * (mu_t + mu_h + mu_a), mu_h = mu_h, mu_a = mu_a)
}

fit_candidate <- function(train_df) {
  tr <- train_df[min_n_c >= 8]
  seasons <- sort(unique(tr$season_end_year))
  alpha_grid   <- c(0.05, 0.15, 0.35)
  lam_grid     <- c(0.08, 0.04, 0.02, 0.01, 0.005)
  sym_alp_grid <- c(0.25, 0.50)
  sym_lam_grid <- c(0.20, 0.12, 0.08, 0.05)
  w_team_grid  <- c(0.15, 0.25, 0.35)
  w_sym_grid   <- c(0.00, 0.25, 0.40, 0.55)

  K <- length(lam_grid)
  Ks <- length(sym_lam_grid)
  n <- nrow(tr)
  y_int <- as.integer(round(tr$tot_corners))
  mw <- format(as.Date(tr$match_date), "%G-W%V")
  s_idx_list <- lapply(seasons, function(s) which(tr$season_end_year == s))

  folds <- lapply(seasons, function(s) {
    va <- which(tr$season_end_year == s)
    tr_f <- tr[-va]; va_f <- tr[va]
    bm_f <- .c_fit_base(tr_f)
    pb_tr <- .c_pred_base(bm_f, tr_f)$mu_tot
    pb_va <- .c_pred_base(bm_f, va_f)$mu_tot
    tm_tr <- .c_build_team_pair_mats(tr_f, NULL)
    tm_va <- .c_build_team_pair_mats(va_f, tm_tr$stats)
    sm_tr <- .c_build_sym_tot_mat(tr_f, tm_tr, NULL)
    sm_va <- .c_build_sym_tot_mat(va_f, tm_va, sm_tr$stats)
    list(
      va = va, pb_tr = pb_tr, pb_va = pb_va,
      X_pool = rbind(tm_tr$Mh, tm_tr$Ma),
      y_pool = c(tr_f$HC, tr_f$AC),
      o_pool = c(log(pmax(0.5, tr_f$bh_c)), log(pmax(0.5, tr_f$ba_c))),
      Mh_va  = tm_va$Mh, Ma_va = tm_va$Ma,
      oh_va  = log(pmax(0.5, va_f$bh_c)), oa_va = log(pmax(0.5, va_f$ba_c)),
      Xs_tr  = sm_tr$X, y_tot_tr = tr_f$tot_corners,
      Xs_va  = sm_va$X
    )
  })

  oof_base <- numeric(n)
  for (fl in folds) oof_base[fl$va] <- fl$pb_va
  r_cv <- .c_fit_mle_r(y_int, oof_base)
  ll_base <- -stats::dnbinom(y_int, size = r_cv, mu = oof_base, log = TRUE)

  # Stage 1: Select Head 1 (Mirrored Team-Corner Elastic-Net) exactly as H4
  best_t_score <- Inf
  best_alpha <- 0.35; best_k <- 2L; oof_team_best <- oof_base
  for (alp in alpha_grid) {
    oof_m <- matrix(0.0, nrow = n, ncol = K)
    for (fl in folds) {
      gf <- glmnet::glmnet(
        x = fl$X_pool, y = fl$y_pool, offset = fl$o_pool,
        family = "poisson", alpha = alp, lambda = lam_grid, standardize = FALSE
      )
      ph <- stats::predict(gf, newx = fl$Mh_va, newoffset = fl$oh_va, s = lam_grid, type = "response")
      pa <- stats::predict(gf, newx = fl$Ma_va, newoffset = fl$oa_va, s = lam_grid, type = "response")
      oof_m[fl$va, ] <- ph + pa
    }
    for (k in seq_len(K)) {
      for (w in c(0.15, 0.25, 0.35, 0.50, 0.65)) {
        mu_b <- (1.0 - w) * oof_base + w * oof_m[, k]
        d <- -stats::dnbinom(y_int, size = r_cv, mu = mu_b, log = TRUE) - ll_base
        t_all <- .c_cluster_t(d, mw)
        t_max <- max(vapply(s_idx_list, function(ix) .c_cluster_t(d[ix], mw[ix]), numeric(1L)))
        sc <- 0.5 * t_all + t_max
        if (sc < best_t_score) {
          best_t_score <- sc
          best_alpha <- alp; best_k <- k; oof_team_best <- oof_m[, k]
        }
      }
    }
  }

  # Stage 2: Fit Head 2 (Symmetric Total-Corners Residual Elastic-Net) & jointly pick blend
  best_score <- Inf
  best_sym_alp <- 0.25; best_sym_k <- 2L; best_wt <- 0.15; best_ws <- 0.40; best_oof <- oof_base
  for (salp in sym_alp_grid) {
    oof_s <- matrix(0.0, nrow = n, ncol = Ks)
    for (fl in folds) {
      gs <- glmnet::glmnet(
        x = fl$Xs_tr, y = fl$y_tot_tr, offset = log(pmax(1.0, fl$pb_tr)),
        family = "poisson", alpha = salp, lambda = sym_lam_grid, standardize = FALSE
      )
      oof_s[fl$va, ] <- stats::predict(gs, newx = fl$Xs_va, newoffset = log(pmax(1.0, fl$pb_va)),
                                       s = sym_lam_grid, type = "response")
    }
    for (ks in seq_len(Ks)) {
      for (wt in w_team_grid) {
        for (ws in w_sym_grid) {
          wb <- 1.0 - wt - ws
          if (wb < 0.10) next
          mu_b <- wb * oof_base + wt * oof_team_best + ws * oof_s[, ks]
          d <- -stats::dnbinom(y_int, size = r_cv, mu = mu_b, log = TRUE) - ll_base
          t_all <- .c_cluster_t(d, mw)
          t_max <- max(vapply(s_idx_list, function(ix) .c_cluster_t(d[ix], mw[ix]), numeric(1L)))
          sc <- 0.5 * t_all + t_max
          if (sc < best_score) {
            best_score <- sc
            best_sym_alp <- salp; best_sym_k <- ks
            best_wt <- wt; best_ws <- ws; best_oof <- mu_b
          }
        }
      }
    }
  }

  best_lam     <- lam_grid[best_k]
  best_sym_lam <- sym_lam_grid[best_sym_k]

  bm_full <- .c_fit_base(tr)
  pb_full <- .c_pred_base(bm_full, tr)$mu_tot
  tm_full <- .c_build_team_pair_mats(tr, NULL)
  sm_full <- .c_build_sym_tot_mat(tr, tm_full, NULL)

  full_fit <- glmnet::glmnet(
    x = rbind(tm_full$Mh, tm_full$Ma),
    y = c(tr$HC, tr$AC),
    offset = c(log(pmax(0.5, tr$bh_c)), log(pmax(0.5, tr$ba_c))),
    family = "poisson", alpha = best_alpha, lambda = lam_grid[seq_len(best_k)], standardize = FALSE
  )
  sym_fit <- glmnet::glmnet(
    x = sm_full$X,
    y = tr$tot_corners,
    offset = log(pmax(1.0, pb_full)),
    family = "poisson", alpha = best_sym_alp, lambda = sym_lam_grid[seq_len(best_sym_k)], standardize = FALSE
  )
  r_tot <- .c_fit_mle_r(y_int, best_oof)

  list(
    name         = "h5_dual_head_sym_tot_enet_residual",
    bm_full      = bm_full,
    tm_stats     = tm_full$stats,
    sym_stats    = sm_full$stats,
    glm_fit      = full_fit,
    sym_fit      = sym_fit,
    best_alpha   = best_alpha,
    best_lam     = best_lam,
    best_sym_alp = best_sym_alp,
    best_sym_lam = best_sym_lam,
    best_wt      = best_wt,
    best_ws      = best_ws,
    r_tot        = r_tot
  )
}

predict_candidate <- function(model, test_x) {
  pb <- .c_pred_base(model$bm_full, test_x)
  tm <- .c_build_team_pair_mats(test_x, model$tm_stats)
  sm <- .c_build_sym_tot_mat(test_x, tm, model$sym_stats)
  oh <- log(pmax(0.5, test_x$bh_c))
  oa <- log(pmax(0.5, test_x$ba_c))
  mh_m <- as.numeric(stats::predict(model$glm_fit, newx = tm$Mh, newoffset = oh, s = model$best_lam, type = "response"))
  ma_m <- as.numeric(stats::predict(model$glm_fit, newx = tm$Ma, newoffset = oa, s = model$best_lam, type = "response"))
  mt_s <- as.numeric(stats::predict(model$sym_fit, newx = sm$X,  newoffset = log(pmax(1.0, pb$mu_tot)),
                                    s = model$best_sym_lam, type = "response"))

  wt <- model$best_wt
  ws <- model$best_ws
  wb <- 1.0 - wt - ws

  mu_tot <- wb * pb$mu_tot + wt * (mh_m + ma_m) + ws * mt_s
  # Scale team corners cleanly so mu_h + mu_a preserves the symmetric total adjustment
  mh_raw <- (1.0 - wt) * pb$mu_h + wt * mh_m
  ma_raw <- (1.0 - wt) * pb$mu_a + wt * ma_m
  sc     <- mu_tot / pmax(0.5, mh_raw + ma_raw)
  mu_h   <- mh_raw * sc
  mu_a   <- ma_raw * sc
  r_tot  <- rep(model$r_tot, nrow(test_x))

  data.table::data.table(
    match_id   = as.character(test_x$match_id),
    mu_tot     = mu_tot,
    r_tot      = r_tot,
    mu_h       = mu_h,
    mu_a       = mu_a,
    p_over_95  = 1.0 - stats::pnbinom(9L,  size = r_tot, mu = mu_tot),
    p_over_105 = 1.0 - stats::pnbinom(10L, size = r_tot, mu = mu_tot)
  )
}
