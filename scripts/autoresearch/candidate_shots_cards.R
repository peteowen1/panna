# ==============================================================================
# candidate_shots_cards.R (EDITABLE during Shots / SOT / Cards autoresearch)
#
# Target dispatch:
#   - cards : cards_h1_referee_bayesian_eb (Individual Referee Bayesian card rates
#             + 2-horizon team yellows + team CPF on NB-Kalman base via 4-season LOSO CV)
#   - shots : baseline_v0 (pending Target B)
#   - sot   : baseline_v0 (pending Target B)
# ==============================================================================

.sc_fit_nb_glm <- function(X, y, off, r_fixed, l2) {
  xm <- colMeans(X)
  xs <- apply(X, 2L, stats::sd)
  xs[!is.finite(xs) | xs < 1e-6] <- 1.0
  Xs <- sweep(sweep(X, 2L, xm, "-"), 2L, xs, "/")
  k <- ncol(Xs)
  fn <- function(par) {
    eta <- pmin(4.5, pmax(-2.5, off + par[1L] + as.vector(Xs %*% par[-1L])))
    mu  <- exp(eta)
    sum((y + r_fixed) * log(r_fixed + mu) - y * eta) + 0.5 * l2 * sum(par[-1L]^2)
  }
  gr <- function(par) {
    eta <- pmin(4.5, pmax(-2.5, off + par[1L] + as.vector(Xs %*% par[-1L])))
    mu  <- exp(eta)
    d_eta <- r_fixed * (mu - y) / (r_fixed + mu)
    c(sum(d_eta), as.vector(crossprod(Xs, d_eta)) + l2 * par[-1L])
  }
  opt <- stats::optim(rep(0.0, k + 1L), fn, gr, method = "BFGS")
  list(xm = xm, xs = xs, b0 = opt$par[1L], w = opt$par[-1L])
}

.sc_pred_nb_glm <- function(m, X, off) {
  Xs <- sweep(sweep(X, 2L, m$xm, "-"), 2L, m$xs, "/")
  exp(pmin(4.5, pmax(-2.5, off + m$b0 + as.vector(Xs %*% m$w))))
}

.sc_fit_mle_r <- function(y, mu, lo = 4.0, hi = 400.0) {
  m <- pmax(0.3, mu)
  yi <- as.integer(round(y))
  opt <- stats::optimize(function(lr) {
    rv <- exp(lr)
    -mean(stats::dnbinom(yi, size = rv, mu = m, log = TRUE))
  }, interval = c(log(lo), log(hi)))
  exp(opt$minimum)
}

.sc_cluster_t <- function(d_vec, cl_id) {
  dt <- data.table::data.table(cl = as.character(cl_id), d = d_vec)[, .(s = sum(d), k = .N), by = cl]
  G <- nrow(dt)
  mu <- sum(dt$s) / sum(dt$k)
  se <- sqrt((G / max(1L, G - 1L)) * sum((dt$s - mu * dt$k)^2)) / sum(dt$k)
  mu / max(1e-12, se)
}

.sc_mat <- function(d, cols) {
  M <- matrix(0.0, nrow = nrow(d), ncol = length(cols))
  colnames(M) <- cols
  for (j in seq_along(cols)) {
    cn <- cols[j]
    if (cn %in% names(d)) {
      v <- as.numeric(d[[cn]])
      v[!is.finite(v)] <- 0.0
      M[, j] <- v
    }
  }
  M
}

# ---- TARGET A: CARDS (H3: Dual-Head Mirrored Elastic-Net + Opta Skills on H2) ---
.sc_cards_h2_mats <- function(df) {
  sv <- function(cn, def = 0.0) {
    if (cn %in% names(df)) { v <- as.numeric(df[[cn]]); v[!is.finite(v)] <- def; v } else rep(def, nrow(df))
  }
  stakes_sum <- sv("home_stakes") + sv("away_stakes")
  dead_sum   <- sv("home_dead") + sv("away_dead")
  szn_p      <- sv("szn_prog")
  releg_6pt  <- as.numeric(sv("h_rank_pct", 0.5) >= 0.65 & sv("a_rank_pct", 0.5) >= 0.65 & szn_p >= 0.45)
  title_6pt  <- as.numeric(sv("h_rank_pct", 0.5) <= 0.25 & sv("a_rank_pct", 0.5) <= 0.25 & szn_p >= 0.45)
  close_hi   <- exp(-sv("abs_elo_diff")) * (0.5 + szn_p)

  X_tot <- cbind(
    .sc_mat(df, c(
      "card_h_att", "card_a_def", "card_a_att", "card_h_def",
      "foul_h_att", "foul_a_def", "foul_a_att", "foul_h_def",
      "ktot_cards", "ktot_fouls", "elo_diff", "abs_elo_diff", "elo_sum",
      "y10_sum", "y40_sum", "h_yag10", "a_yag10", "h_yag40", "a_yag40",
      "h_cpf_eb", "a_cpf_eb",
      "ref_eb_slow", "ref_eb_fast", "ref_szn_eb", "ref_y_eb", "ref_r_eb", "ref_f_eb", "ref_cpf_eb",
      "h2h_cards_eb", "h2h_fouls_eb",
      "lg_szn_cards_delta", "szn_prog",
      "table_ppg_gap", "table_rank_gap", "table_rank_min", "table_rank_max"
    )),
    stakes_sum = stakes_sum, dead_sum = dead_sum,
    releg_6pt = releg_6pt, title_6pt = title_6pt, close_hi = close_hi
  )
  X_h <- cbind(
    .sc_mat(df, c(
      "card_h_att", "card_a_def", "foul_h_att", "foul_a_def",
      "ktot_cards", "ktot_fouls", "elo_diff", "abs_elo_diff", "elo_sum",
      "h_y10", "h_y40", "a_yag10", "a_yag40", "h_cpf_eb",
      "ref_eb_slow", "ref_eb_fast", "ref_szn_eb", "ref_y_eb", "ref_cpf_eb",
      "h2h_cards_eb", "lg_szn_cards_delta", "szn_prog",
      "table_ppg_gap", "table_rank_gap"
    )),
    stakes_sum = stakes_sum, dead_sum = dead_sum
  )
  X_a <- cbind(
    .sc_mat(df, c(
      "card_a_att", "card_h_def", "foul_a_att", "foul_h_def",
      "ktot_cards", "ktot_fouls", "neg_elo_diff", "abs_elo_diff", "elo_sum",
      "a_y10", "a_y40", "h_yag10", "h_yag40", "a_cpf_eb",
      "ref_eb_slow", "ref_eb_fast", "ref_szn_eb", "ref_y_eb", "ref_cpf_eb",
      "h2h_cards_eb", "lg_szn_cards_delta", "szn_prog",
      "table_ppg_gap", "table_rank_gap"
    )),
    stakes_sum = stakes_sum, dead_sum = dead_sum
  )
  list(X_tot = X_tot, X_h = X_h, X_a = X_a)
}

.sc_cards_fit_h2_base <- function(tr_f, l2 = 500.0, w = 0.50) {
  m <- .sc_cards_h2_mats(tr_f)
  # H5: Direct seasonal drift offset + scaled team baselines
  sc_lg <- pmax(0.5, tr_f$lg_szn_cards_ewma) / pmax(0.5, tr_f$lg_cards_ewma)
  ot <- log(pmax(0.5, tr_f$lg_szn_cards_ewma))
  oh <- log(pmax(0.3, tr_f$bh_card * sc_lg))
  oa <- log(pmax(0.3, tr_f$ba_card * sc_lg))
  mt <- .sc_fit_nb_glm(m$X_tot, tr_f$tot_cards, ot, 33.0, l2)
  mh <- .sc_fit_nb_glm(m$X_h,   tr_f$hc_cards,  oh, 16.0, l2 * 0.75)
  ma <- .sc_fit_nb_glm(m$X_a,   tr_f$ac_cards,  oa, 16.0, l2 * 0.75)
  list(mt = mt, mh = mh, ma = ma, w = w)
}

.sc_cards_pred_h2_base <- function(bm, df) {
  m <- .sc_cards_h2_mats(df)
  sc_lg <- pmax(0.5, df$lg_szn_cards_ewma) / pmax(0.5, df$lg_cards_ewma)
  ot <- log(pmax(0.5, df$lg_szn_cards_ewma))
  oh <- log(pmax(0.3, df$bh_card * sc_lg))
  oa <- log(pmax(0.3, df$ba_card * sc_lg))
  mu_t <- .sc_pred_nb_glm(bm$mt, m$X_tot, ot)
  mu_h <- .sc_pred_nb_glm(bm$mh, m$X_h,   oh)
  mu_a <- .sc_pred_nb_glm(bm$ma, m$X_a,   oa)
  list(mu_tot = bm$w * mu_t + (1.0 - bm$w) * (mu_h + mu_a), mu_h = mu_h, mu_a = mu_a)
}

.sc_cards_team_pair_mats <- function(df, stats_obj = NULL) {
  sv <- function(cn) if (cn %in% names(df)) as.numeric(df[[cn]]) else rep(NA_real_, nrow(df))
  epr <- sv("epr_diff"); elo <- sv("elo_diff")
  Mh <- cbind(
    card_att = sv("card_h_att"), card_def = sv("card_a_def"),
    card_opp_att = sv("card_a_att"), card_own_def = sv("card_h_def"),
    foul_att = sv("foul_h_att"), foul_def = sv("foul_a_def"),
    ktot_c = sv("ktot_cards"), ktot_f = sv("ktot_fouls"),
    y10_for = sv("h_y10"), y40_for = sv("h_y40"),
    y10_ag  = sv("a_yag10"), y40_ag = sv("a_yag40"),
    cpf_for = sv("h_cpf_eb"), cpf_opp = sv("a_cpf_eb"),
    red_for = sv("h_red_eb"),
    ref_slow = sv("ref_eb_slow"), ref_fast = sv("ref_eb_fast"),
    ref_szn  = sv("ref_szn_eb"), ref_y = sv("ref_y_eb"),
    ref_r    = sv("ref_r_eb"), ref_f = sv("ref_f_eb"), ref_cpf = sv("ref_cpf_eb"),
    h2h_c    = sv("h2h_cards_eb"), h2h_f = sv("h2h_fouls_eb"),
    lg_drift = sv("lg_szn_cards_delta"), szn_prog = sv("szn_prog"),
    elo_for  = elo, abs_elo = abs(elo), elo_sum = sv("elo_sum"),
    tbl_ppg_gap = sv("table_ppg_gap"), tbl_rk_gap = sv("table_rank_gap"),
    tbl_rk_own = sv("h_rank_pct"), tbl_rk_opp = sv("a_rank_pct"),
    stakes_own = sv("home_stakes"), stakes_opp = sv("away_stakes"),
    dead_own = sv("home_dead"), dead_opp = sv("away_dead"),
    sk_tkl = sv("home_sk_def_tackles_won"), sk_int = sv("home_sk_def_interceptions"),
    sk_aer = sv("home_sk_def_aerial_won"), sk_rec = sv("home_sk_def_ball_recovery"),
    sk_def = sv("home_sk_def_composite"),
    opp_box = sv("away_sk_att_touches_opp_box"), opp_att = sv("away_sk_att_composite"),
    epr_for = epr, abs_epr = abs(epr), epr_fav = pmax(0.0, epr), epr_dog = pmax(0.0, -epr),
    high_line = sv("sum_high_line"),
    rest_own = sv("home_rest_days"), cup_own = sv("home_next_cup4"),
    prom_own = sv("home_promoted"),
    is_home = 1.0
  )
  Ma <- cbind(
    card_att = sv("card_a_att"), card_def = sv("card_h_def"),
    card_opp_att = sv("card_h_att"), card_own_def = sv("card_a_def"),
    foul_att = sv("foul_a_att"), foul_def = sv("foul_h_def"),
    ktot_c = sv("ktot_cards"), ktot_f = sv("ktot_fouls"),
    y10_for = sv("a_y10"), y40_for = sv("a_y40"),
    y10_ag  = sv("h_yag10"), y40_ag = sv("h_yag40"),
    cpf_for = sv("a_cpf_eb"), cpf_opp = sv("h_cpf_eb"),
    red_for = sv("a_red_eb"),
    ref_slow = sv("ref_eb_slow"), ref_fast = sv("ref_eb_fast"),
    ref_szn  = sv("ref_szn_eb"), ref_y = sv("ref_y_eb"),
    ref_r    = sv("ref_r_eb"), ref_f = sv("ref_f_eb"), ref_cpf = sv("ref_cpf_eb"),
    h2h_c    = sv("h2h_cards_eb"), h2h_f = sv("h2h_fouls_eb"),
    lg_drift = sv("lg_szn_cards_delta"), szn_prog = sv("szn_prog"),
    elo_for  = -elo, abs_elo = abs(elo), elo_sum = sv("elo_sum"),
    tbl_ppg_gap = sv("table_ppg_gap"), tbl_rk_gap = sv("table_rank_gap"),
    tbl_rk_own = sv("a_rank_pct"), tbl_rk_opp = sv("h_rank_pct"),
    stakes_own = sv("away_stakes"), stakes_opp = sv("home_stakes"),
    dead_own = sv("away_dead"), dead_opp = sv("home_dead"),
    sk_tkl = sv("away_sk_def_tackles_won"), sk_int = sv("away_sk_def_interceptions"),
    sk_aer = sv("away_sk_def_aerial_won"), sk_rec = sv("away_sk_def_ball_recovery"),
    sk_def = sv("away_sk_def_composite"),
    opp_box = sv("home_sk_att_touches_opp_box"), opp_att = sv("home_sk_att_composite"),
    epr_for = -epr, abs_epr = abs(epr), epr_fav = pmax(0.0, -epr), epr_dog = pmax(0.0, epr),
    high_line = sv("sum_high_line"),
    rest_own = sv("away_rest_days"), cup_own = sv("away_next_cup4"),
    prom_own = sv("away_promoted"),
    is_home = -1.0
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

.sc_cards_sym_mat <- function(df, tm, sym_stats = NULL) {
  sv <- function(cn, def = 0.0) {
    if (cn %in% names(df)) { v <- as.numeric(df[[cn]]); v[!is.finite(v)] <- def; v } else rep(def, nrow(df))
  }
  S_base <- 0.5 * (tm$Mh + tm$Ma)
  elo <- sv("elo_diff"); epr <- sv("epr_diff")
  close_m <- exp(-abs(elo))
  extra <- cbind(
    epr_sq         = epr^2,
    elo_sq         = elo^2,
    ref_x_fouls    = sv("ref_eb_slow") * sv("ktot_fouls"),
    ref_cpf_x_fl   = sv("ref_cpf_eb") * sv("ktot_fouls"),
    ref_x_derby    = sv("ref_eb_slow") * sv("h2h_cards_eb"),
    ref_x_close    = sv("ref_eb_slow") * close_m,
    stakes_x_close = (sv("home_stakes") + sv("away_stakes")) * close_m,
    tkl_x_box      = sv("home_sk_def_tackles_won") * sv("away_sk_att_touches_opp_box") +
                     sv("away_sk_def_tackles_won") * sv("home_sk_att_touches_opp_box")
  )
  pe <- ncol(extra)
  if (is.null(sym_stats)) {
    keep <- apply(S_base, 2L, stats::sd) > 1e-4
    med <- vapply(seq_len(pe), function(j) mean(extra[, j]), numeric(1L))
    sd_ <- vapply(seq_len(pe), function(j) stats::sd(extra[, j]), numeric(1L))
    sd_[!is.finite(sd_) | sd_ < 1e-6] <- 1.0
    sym_stats <- list(keep = keep, med = med, sd_ = sd_)
  }
  extra <- sweep(sweep(extra, 2L, sym_stats$med, "-"), 2L, sym_stats$sd_, "/")
  extra[] <- pmax(-4.0, pmin(4.0, extra))
  list(X = cbind(S_base[, sym_stats$keep, drop = FALSE], extra), stats = sym_stats)
}

.fit_cards <- function(train_df) {
  tr <- train_df[min_n_card >= 8]
  seasons <- sort(unique(tr$season_end_year))
  alpha_grid   <- c(0.10, 0.25, 0.50)
  lam_grid     <- c(0.08, 0.04, 0.02, 0.01, 0.005)
  sym_alp_grid <- c(0.25, 0.50)
  sym_lam_grid <- c(0.15, 0.08, 0.04, 0.02)
  w_team_grid  <- c(0.00, 0.20, 0.35, 0.50)
  w_sym_grid   <- c(0.00, 0.25, 0.45, 0.65)

  K <- length(lam_grid); Ks <- length(sym_lam_grid)
  n <- nrow(tr)
  y_int <- as.integer(round(tr$tot_cards))
  mw <- format(as.Date(tr$match_date), "%G-W%V")
  s_idx_list <- lapply(seasons, function(s) which(tr$season_end_year == s))

  folds <- lapply(seasons, function(s) {
    va <- which(tr$season_end_year == s)
    tr_f <- tr[-va]; va_f <- tr[va]
    bm_f <- .sc_cards_fit_h2_base(tr_f, l2 = 800.0, w = 0.50)
    pb_tr <- .sc_cards_pred_h2_base(bm_f, tr_f)$mu_tot
    pb_va <- .sc_cards_pred_h2_base(bm_f, va_f)$mu_tot
    tm_tr <- .sc_cards_team_pair_mats(tr_f, NULL)
    tm_va <- .sc_cards_team_pair_mats(va_f, tm_tr$stats)
    sm_tr <- .sc_cards_sym_mat(tr_f, tm_tr, NULL)
    sm_va <- .sc_cards_sym_mat(va_f, tm_va, sm_tr$stats)
    list(
      va = va, pb_tr = pb_tr, pb_va = pb_va,
      X_pool = rbind(tm_tr$Mh, tm_tr$Ma),
      y_pool = c(tr_f$hc_cards, tr_f$ac_cards),
      o_pool = c(log(pmax(0.3, tr_f$bh_card)), log(pmax(0.3, tr_f$ba_card))),
      Mh_va  = tm_va$Mh, Ma_va = tm_va$Ma,
      oh_va  = log(pmax(0.3, va_f$bh_card)), oa_va = log(pmax(0.3, va_f$ba_card)),
      Xs_tr  = sm_tr$X, y_tot_tr = tr_f$tot_cards, Xs_va = sm_va$X
    )
  })

  oof_base <- numeric(n)
  for (fl in folds) oof_base[fl$va] <- fl$pb_va
  r_cv <- .sc_fit_mle_r(y_int, oof_base)
  ll_base <- -stats::dnbinom(y_int, size = r_cv, mu = oof_base, log = TRUE)

  # Stage 1: Head 1 (Mirrored Team Cards Elastic-Net)
  best_t_score <- Inf
  best_alpha <- 0.25; best_k <- 2L; oof_team_best <- oof_base
  for (alp in alpha_grid) {
    oof_m <- matrix(0.0, nrow = n, ncol = K)
    for (fl in folds) {
      gf <- glmnet::glmnet(x = fl$X_pool, y = fl$y_pool, offset = fl$o_pool,
                           family = "poisson", alpha = alp, lambda = lam_grid, standardize = FALSE)
      ph <- stats::predict(gf, newx = fl$Mh_va, newoffset = fl$oh_va, s = lam_grid, type = "response")
      pa <- stats::predict(gf, newx = fl$Ma_va, newoffset = fl$oa_va, s = lam_grid, type = "response")
      oof_m[fl$va, ] <- ph + pa
    }
    for (k in seq_len(K)) {
      for (w in c(0.15, 0.30, 0.50, 0.70)) {
        mu_b <- (1.0 - w) * oof_base + w * oof_m[, k]
        d <- -stats::dnbinom(y_int, size = r_cv, mu = mu_b, log = TRUE) - ll_base
        t_all <- .sc_cluster_t(d, mw)
        t_max <- max(vapply(s_idx_list, function(ix) .sc_cluster_t(d[ix], mw[ix]), numeric(1L)))
        sc <- 0.5 * t_all + t_max
        if (sc < best_t_score) {
          best_t_score <- sc; best_alpha <- alp; best_k <- k; oof_team_best <- oof_m[, k]
        }
      }
    }
  }

  # Stage 2: Head 2 (Symmetric Total-Cards Residual Elastic-Net) & joint blend
  best_score <- Inf
  best_sym_alp <- 0.25; best_sym_k <- 2L; best_wt <- 0.20; best_ws <- 0.45; best_oof <- oof_base
  for (salp in sym_alp_grid) {
    oof_s <- matrix(0.0, nrow = n, ncol = Ks)
    for (fl in folds) {
      gs <- glmnet::glmnet(x = fl$Xs_tr, y = fl$y_tot_tr, offset = log(pmax(0.5, fl$pb_tr)),
                           family = "poisson", alpha = salp, lambda = sym_lam_grid, standardize = FALSE)
      oof_s[fl$va, ] <- stats::predict(gs, newx = fl$Xs_va, newoffset = log(pmax(0.5, fl$pb_va)),
                                       s = sym_lam_grid, type = "response")
    }
    for (ks in seq_len(Ks)) {
      for (wt in w_team_grid) {
        for (ws in w_sym_grid) {
          wb <- 1.0 - wt - ws
          if (wb < 0.05) next
          mu_b <- wb * oof_base + wt * oof_team_best + ws * oof_s[, ks]
          d <- -stats::dnbinom(y_int, size = r_cv, mu = mu_b, log = TRUE) - ll_base
          t_all <- .sc_cluster_t(d, mw)
          t_max <- max(vapply(s_idx_list, function(ix) .sc_cluster_t(d[ix], mw[ix]), numeric(1L)))
          sc <- 0.5 * t_all + t_max
          if (sc < best_score) {
            best_score <- sc; best_sym_alp <- salp; best_sym_k <- ks
            best_wt <- wt; best_ws <- ws; best_oof <- mu_b
          }
        }
      }
    }
  }

  best_lam <- lam_grid[best_k]; best_sym_lam <- sym_lam_grid[best_sym_k]
  bm_full <- .sc_cards_fit_h2_base(tr, l2 = 800.0, w = 0.50)
  pb_full <- .sc_cards_pred_h2_base(bm_full, tr)$mu_tot
  tm_full <- .sc_cards_team_pair_mats(tr, NULL)
  sm_full <- .sc_cards_sym_mat(tr, tm_full, NULL)

  full_fit <- glmnet::glmnet(
    x = rbind(tm_full$Mh, tm_full$Ma), y = c(tr$hc_cards, tr$ac_cards),
    offset = c(log(pmax(0.3, tr$bh_card)), log(pmax(0.3, tr$ba_card))),
    family = "poisson", alpha = best_alpha, lambda = lam_grid[seq_len(best_k)], standardize = FALSE
  )
  sym_fit <- glmnet::glmnet(
    x = sm_full$X, y = tr$tot_cards, offset = log(pmax(0.5, pb_full)),
    family = "poisson", alpha = best_sym_alp, lambda = sym_lam_grid[seq_len(best_sym_k)], standardize = FALSE
  )
  # H4: Heteroscedastic NB overdispersion log(r_tot) = g0 + X_disp %*% g via LOSO CV
  .build_disp_x <- function(df, mu_v, d_stats = NULL) {
    sv <- function(cn, def = 0.0) {
      if (cn %in% names(df)) { v <- as.numeric(df[[cn]]); v[!is.finite(v)] <- def; v } else rep(def, nrow(df))
    }
    M <- cbind(
      log_mu    = log(pmax(0.5, mu_v)),
      tm_disp   = sv("h_card_disp", 5.0) + sv("a_card_disp", 5.0),
      ref_disp  = sv("ref_disp_eb", 5.0),
      abs_elo   = sv("abs_elo_diff", 0.0),
      red_prop  = sv("h_red_eb", 0.11) + sv("a_red_eb", 0.11) + sv("ref_r_eb", 0.0),
      stakes_sm = sv("home_stakes", 0.0) + sv("away_stakes", 0.0)
    )
    if (is.null(d_stats)) {
      cm <- colMeans(M); cs <- apply(M, 2L, stats::sd); cs[!is.finite(cs) | cs < 1e-6] <- 1.0
      d_stats <- list(cm = cm, cs = cs)
    }
    Ms <- sweep(sweep(M, 2L, d_stats$cm, "-"), 2L, d_stats$cs, "/")
    Ms[] <- pmax(-4.0, pmin(4.0, Ms))
    list(X = Ms, stats = d_stats)
  }
  .fit_disp_nb <- function(X, y_i, mu_v, r0, l2_d) {
    k <- ncol(X)
    fn <- function(par) {
      lr <- pmin(log(400.0), pmax(log(5.0), par[1L] + as.vector(X %*% par[-1L])))
      rv <- exp(lr)
      -sum(stats::dnbinom(y_i, size = rv, mu = pmax(0.3, mu_v), log = TRUE)) + 0.5 * l2_d * sum(par[-1L]^2)
    }
    opt <- stats::optim(c(log(r0), rep(0.0, k)), fn, method = "BFGS")
    opt$par
  }

  r_const <- .sc_fit_mle_r(y_int, best_oof)
  l2_d_grid <- c(25.0, 100.0, 300.0, 1000.0)
  best_dl2 <- 1000.0; best_dll <- -mean(stats::dnbinom(y_int, size = r_const, mu = best_oof, log = TRUE))
  for (l2_d in l2_d_grid) {
    oof_r <- numeric(n)
    for (s in seasons) {
      va <- which(tr$season_end_year == s)
      d_tr <- .build_disp_x(tr[-va], best_oof[-va], NULL)
      d_va <- .build_disp_x(tr[va],  best_oof[va],  d_tr$stats)
      par_f <- .fit_disp_nb(d_tr$X, y_int[-va], best_oof[-va], r_const, l2_d)
      oof_r[va] <- exp(pmin(log(400.0), pmax(log(5.0), par_f[1L] + as.vector(d_va$X %*% par_f[-1L]))))
    }
    ll_d <- -mean(stats::dnbinom(y_int, size = oof_r, mu = best_oof, log = TRUE))
    if (ll_d < best_dll) { best_dll <- ll_d; best_dl2 <- l2_d }
  }
  d_full <- .build_disp_x(tr, best_oof, NULL)
  disp_par <- .fit_disp_nb(d_full$X, y_int, best_oof, r_const, best_dl2)

  list(
    name = "cards_h5_direct_szn_drift_offset",
    bm_full = bm_full, tm_stats = tm_full$stats, sym_stats = sm_full$stats,
    glm_fit = full_fit, sym_fit = sym_fit,
    best_alpha = best_alpha, best_lam = best_lam,
    best_sym_alp = best_sym_alp, best_sym_lam = best_sym_lam,
    best_wt = best_wt, best_ws = best_ws, r_tot = r_const,
    disp_stats = d_full$stats, disp_par = disp_par
  )
}

.pred_cards <- function(model, test_x) {
  pb <- .sc_cards_pred_h2_base(model$bm_full, test_x)
  tm <- .sc_cards_team_pair_mats(test_x, model$tm_stats)
  sm <- .sc_cards_sym_mat(test_x, tm, model$sym_stats)
  oh <- log(pmax(0.3, test_x$bh_card)); oa <- log(pmax(0.3, test_x$ba_card))
  mh_m <- as.numeric(stats::predict(model$glm_fit, newx = tm$Mh, newoffset = oh, s = model$best_lam, type = "response"))
  ma_m <- as.numeric(stats::predict(model$glm_fit, newx = tm$Ma, newoffset = oa, s = model$best_lam, type = "response"))
  mt_s <- as.numeric(stats::predict(model$sym_fit, newx = sm$X,  newoffset = log(pmax(0.5, pb$mu_tot)),
                                    s = model$best_sym_lam, type = "response"))
  wt <- model$best_wt; ws <- model$best_ws; wb <- 1.0 - wt - ws
  mu_tot <- wb * pb$mu_tot + wt * (mh_m + ma_m) + ws * mt_s
  mh_raw <- (1.0 - wt) * pb$mu_h + wt * mh_m
  ma_raw <- (1.0 - wt) * pb$mu_a + wt * ma_m
  sc <- mu_tot / pmax(0.3, mh_raw + ma_raw)

  sv <- function(cn, def = 0.0) {
    if (cn %in% names(test_x)) { v <- as.numeric(test_x[[cn]]); v[!is.finite(v)] <- def; v } else rep(def, nrow(test_x))
  }
  Md <- cbind(
    log_mu    = log(pmax(0.5, mu_tot)),
    tm_disp   = sv("h_card_disp", 5.0) + sv("a_card_disp", 5.0),
    ref_disp  = sv("ref_disp_eb", 5.0),
    abs_elo   = sv("abs_elo_diff", 0.0),
    red_prop  = sv("h_red_eb", 0.11) + sv("a_red_eb", 0.11) + sv("ref_r_eb", 0.0),
    stakes_sm = sv("home_stakes", 0.0) + sv("away_stakes", 0.0)
  )
  Mds <- sweep(sweep(Md, 2L, model$disp_stats$cm, "-"), 2L, model$disp_stats$cs, "/")
  Mds[] <- pmax(-4.0, pmin(4.0, Mds))
  r_vec <- exp(pmin(log(400.0), pmax(log(5.0), model$disp_par[1L] + as.vector(Mds %*% model$disp_par[-1L]))))

  data.table::data.table(
    match_id = as.character(test_x$match_id),
    mu_tot   = mu_tot,
    r_tot    = r_vec,
    mu_h     = mh_raw * sc,
    mu_a     = ma_raw * sc
  )
}

# ---- TARGET B1: SHOTS (H2: Dual-Head Exact H/A Mirrored Sparse Elastic-Net) ---
.sc_shots_fit_base <- function(tr) {
  f_tot <- c("s_h_att", "s_a_def", "s_a_att", "s_h_def", "c_h_att", "c_a_def", "c_a_att", "c_h_def",
             "sot_h_att", "sot_a_def", "sot_a_att", "sot_h_def", "elo_diff", "abs_elo_diff", "ktot_s_sum", "ktot_c_sum")
  f_h   <- c("s_h_att", "s_a_def", "c_h_att", "c_a_def", "sot_h_att", "sot_a_def", "elo_diff", "abs_elo_diff", "ktot_s_sum", "ktot_c_sum")
  f_a   <- c("s_a_att", "s_h_def", "c_a_att", "c_h_def", "sot_a_att", "sot_h_def", "neg_elo_diff", "abs_elo_diff", "ktot_s_sum", "ktot_c_sum")
  ot <- log(pmax(1.0, tr$lg_s_ewma)); oh <- log(pmax(0.5, tr$bh_s)); oa <- log(pmax(0.5, tr$ba_s))
  mt <- .sc_fit_nb_glm(.sc_mat(tr, f_tot), tr$tot_shots, ot, 35.0, 250.0)
  mh <- .sc_fit_nb_glm(.sc_mat(tr, f_h),   tr$HS,        oh, 20.0, 150.0)
  ma <- .sc_fit_nb_glm(.sc_mat(tr, f_a),   tr$AS,        oa, 20.0, 150.0)
  list(mt = mt, mh = mh, ma = ma, f_tot = f_tot, f_h = f_h, f_a = f_a)
}

.sc_shots_pred_base <- function(bm, df) {
  ot <- log(pmax(1.0, df$lg_s_ewma)); oh <- log(pmax(0.5, df$bh_s)); oa <- log(pmax(0.5, df$ba_s))
  mu_t <- .sc_pred_nb_glm(bm$mt, .sc_mat(df, bm$f_tot), ot)
  mu_h <- .sc_pred_nb_glm(bm$mh, .sc_mat(df, bm$f_h),   oh)
  mu_a <- .sc_pred_nb_glm(bm$ma, .sc_mat(df, bm$f_a),   oa)
  list(mu_tot = 0.5 * (mu_t + mu_h + mu_a), mu_h = mu_h, mu_a = mu_a)
}

.sc_shots_team_pair_mats <- function(df, stats_obj = NULL) {
  sv <- function(cn) if (cn %in% names(df)) as.numeric(df[[cn]]) else rep(NA_real_, nrow(df))
  epr <- sv("epr_diff"); elo <- sv("elo_diff")
  Mh <- cbind(
    s_att     = sv("s_h_att"),     s_def     = sv("s_a_def"),
    s_opp_att = sv("s_a_att"),     s_own_def = sv("s_h_def"),
    sot_att   = sv("sot_h_att"),   sot_def   = sv("sot_a_def"),
    off_att   = sv("off_h_att"),   off_def   = sv("off_a_def"),
    c_att     = sv("c_h_att"),     c_def     = sv("c_a_def"),
    g_att     = sv("g_h_att"),     g_def     = sv("g_a_def"),
    foul_att  = sv("foul_h_att"),  foul_def  = sv("foul_a_def"),
    ktot_s    = sv("ktot_s_sum"),  ktot_sot  = sv("ktot_sot_sum"), ktot_c = sv("ktot_c_sum"),
    elo_for   = elo,               abs_elo   = abs(elo),           elo_sum = sv("elo_sum"),
    sot_rat   = sv("h_sot_rat"),   sot_ag_r  = sv("a_sot_ag_rat"),
    sk_shots  = sv("home_sk_att_shots"),
    sk_sot    = sv("home_sk_att_shots_on_target"),
    sk_box    = sv("home_sk_att_touches_opp_box"),
    sk_cross  = sv("home_sk_att_crosses"),
    sk_kp     = sv("home_sk_att_key_passes"),
    sk_bc     = sv("home_sk_att_big_chance_created"),
    sk_att_c  = sv("home_sk_att_composite"),
    opp_blk   = sv("away_sk_def_blocks"),
    opp_clr   = sv("away_sk_def_clearances"),
    opp_def_c = sv("away_sk_def_composite"),
    opp_gk    = sv("away_gk_epr_def"),
    op_xg_for = sv("home_roll_op_xg_for"),
    op_xg_ag  = sv("away_roll_op_xg_ag"),
    xg10_for  = sv("home_xg_for_last_10"),
    xg10_ag   = sv("away_xg_against_last_10"),
    epr_for   = epr, abs_epr = abs(epr), epr_fav = pmax(0.0, epr), epr_dog = pmax(0.0, -epr),
    pan_for   = sv("panna_diff"),
    att_epr   = sv("home_sum_epr"), def_epr = sv("away_sum_epr"),
    high_line = sv("sum_high_line"), tot_opxg = sv("tot_op_xg_matchup"),
    is_home   = 1.0
  )
  Ma <- cbind(
    s_att     = sv("s_a_att"),     s_def     = sv("s_h_def"),
    s_opp_att = sv("s_h_att"),     s_own_def = sv("s_a_def"),
    sot_att   = sv("sot_a_att"),   sot_def   = sv("sot_h_def"),
    off_att   = sv("off_a_att"),   off_def   = sv("off_h_def"),
    c_att     = sv("c_a_att"),     c_def     = sv("c_h_def"),
    g_att     = sv("g_a_att"),     g_def     = sv("g_h_def"),
    foul_att  = sv("foul_a_att"),  foul_def  = sv("foul_h_def"),
    ktot_s    = sv("ktot_s_sum"),  ktot_sot  = sv("ktot_sot_sum"), ktot_c = sv("ktot_c_sum"),
    elo_for   = -elo,              abs_elo   = abs(elo),           elo_sum = sv("elo_sum"),
    sot_rat   = sv("a_sot_rat"),   sot_ag_r  = sv("h_sot_ag_rat"),
    sk_shots  = sv("away_sk_att_shots"),
    sk_sot    = sv("away_sk_att_shots_on_target"),
    sk_box    = sv("away_sk_att_touches_opp_box"),
    sk_cross  = sv("away_sk_att_crosses"),
    sk_kp     = sv("away_sk_att_key_passes"),
    sk_bc     = sv("away_sk_att_big_chance_created"),
    sk_att_c  = sv("away_sk_att_composite"),
    opp_blk   = sv("home_sk_def_blocks"),
    opp_clr   = sv("home_sk_def_clearances"),
    opp_def_c = sv("home_sk_def_composite"),
    opp_gk    = sv("home_gk_epr_def"),
    op_xg_for = sv("away_roll_op_xg_for"),
    op_xg_ag  = sv("home_roll_op_xg_ag"),
    xg10_for  = sv("away_xg_for_last_10"),
    xg10_ag   = sv("home_xg_against_last_10"),
    epr_for   = -epr, abs_epr = abs(epr), epr_fav = pmax(0.0, -epr), epr_dog = pmax(0.0, epr),
    pan_for   = -sv("panna_diff"),
    att_epr   = sv("away_sum_epr"), def_epr = sv("home_sum_epr"),
    high_line = sv("sum_high_line"), tot_opxg = sv("tot_op_xg_matchup"),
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

.sc_shots_sym_mat <- function(df, tm, sym_stats = NULL) {
  sv <- function(cn, def = 0.0) {
    if (cn %in% names(df)) { v <- as.numeric(df[[cn]]); v[!is.finite(v)] <- def; v } else rep(def, nrow(df))
  }
  S_base <- 0.5 * (tm$Mh + tm$Ma)
  epr <- sv("epr_diff"); elo <- sv("elo_diff")
  extra <- cbind(
    epr_sq        = epr^2,
    elo_sq        = elo^2,
    shots_x_blk   = sv("home_sk_att_shots") * sv("away_sk_def_blocks") +
                    sv("away_sk_att_shots") * sv("home_sk_def_blocks"),
    box_x_clr     = sv("home_sk_att_touches_opp_box") * sv("away_sk_def_clearances") +
                    sv("away_sk_att_touches_opp_box") * sv("home_sk_def_clearances"),
    opxg_x_hl     = sv("tot_op_xg_matchup") * sv("sum_high_line"),
    epr_fav_x_blk = pmax(0.0, epr) * sv("away_sk_def_blocks") +
                    pmax(0.0, -epr) * sv("home_sk_def_blocks"),
    xg_sum_10     = sv("home_xg_for_last_10") + sv("away_xg_for_last_10") +
                    sv("home_xg_against_last_10") + sv("away_xg_against_last_10")
  )
  pe <- ncol(extra)
  if (is.null(sym_stats)) {
    keep <- apply(S_base, 2L, stats::sd) > 1e-4
    med <- vapply(seq_len(pe), function(j) mean(extra[, j]), numeric(1L))
    sd_ <- vapply(seq_len(pe), function(j) stats::sd(extra[, j]), numeric(1L))
    sd_[!is.finite(sd_) | sd_ < 1e-6] <- 1.0
    sym_stats <- list(keep = keep, med = med, sd_ = sd_)
  }
  extra <- sweep(sweep(extra, 2L, sym_stats$med, "-"), 2L, sym_stats$sd_, "/")
  extra[] <- pmax(-4.0, pmin(4.0, extra))
  list(X = cbind(S_base[, sym_stats$keep, drop = FALSE], extra), stats = sym_stats)
}

.fit_shots <- function(train_df) {
  tr <- train_df[min_n_s >= 8]
  seasons <- sort(unique(tr$season_end_year))
  alpha_grid   <- c(0.10, 0.25, 0.50)
  lam_grid     <- c(0.20, 0.10, 0.05, 0.025, 0.01)
  sym_alp_grid <- c(0.25, 0.50)
  sym_lam_grid <- c(0.30, 0.15, 0.08, 0.04)
  w_team_grid  <- c(0.00, 0.15, 0.25, 0.35, 0.50)
  w_sym_grid   <- c(0.00, 0.20, 0.35, 0.50)

  K <- length(lam_grid); Ks <- length(sym_lam_grid)
  n <- nrow(tr)
  y_int <- as.integer(round(tr$tot_shots))
  mw <- format(as.Date(tr$match_date), "%G-W%V")
  s_idx_list <- lapply(seasons, function(s) which(tr$season_end_year == s))

  folds <- lapply(seasons, function(s) {
    va <- which(tr$season_end_year == s)
    tr_f <- tr[-va]; va_f <- tr[va]
    bm_f <- .sc_shots_fit_base(tr_f)
    pb_tr <- .sc_shots_pred_base(bm_f, tr_f)$mu_tot
    pb_va <- .sc_shots_pred_base(bm_f, va_f)$mu_tot
    tm_tr <- .sc_shots_team_pair_mats(tr_f, NULL)
    tm_va <- .sc_shots_team_pair_mats(va_f, tm_tr$stats)
    sm_tr <- .sc_shots_sym_mat(tr_f, tm_tr, NULL)
    sm_va <- .sc_shots_sym_mat(va_f, tm_va, sm_tr$stats)
    list(
      va = va, pb_tr = pb_tr, pb_va = pb_va,
      X_pool = rbind(tm_tr$Mh, tm_tr$Ma),
      y_pool = c(tr_f$HS, tr_f$AS),
      o_pool = c(log(pmax(0.5, tr_f$bh_s)), log(pmax(0.5, tr_f$ba_s))),
      Mh_va  = tm_va$Mh, Ma_va = tm_va$Ma,
      oh_va  = log(pmax(0.5, va_f$bh_s)), oa_va = log(pmax(0.5, va_f$ba_s)),
      Xs_tr  = sm_tr$X, y_tot_tr = tr_f$tot_shots, Xs_va = sm_va$X
    )
  })

  oof_base <- numeric(n)
  for (fl in folds) oof_base[fl$va] <- fl$pb_va
  r_cv <- .sc_fit_mle_r(y_int, oof_base)
  ll_base <- -stats::dnbinom(y_int, size = r_cv, mu = oof_base, log = TRUE)

  best_t_score <- Inf
  best_alpha <- 0.25; best_k <- 2L; oof_team_best <- oof_base
  for (alp in alpha_grid) {
    oof_m <- matrix(0.0, nrow = n, ncol = K)
    for (fl in folds) {
      gf <- glmnet::glmnet(x = fl$X_pool, y = fl$y_pool, offset = fl$o_pool,
                           family = "poisson", alpha = alp, lambda = lam_grid, standardize = FALSE)
      ph <- stats::predict(gf, newx = fl$Mh_va, newoffset = fl$oh_va, s = lam_grid, type = "response")
      pa <- stats::predict(gf, newx = fl$Ma_va, newoffset = fl$oa_va, s = lam_grid, type = "response")
      oof_m[fl$va, ] <- ph + pa
    }
    for (k in seq_len(K)) {
      for (w in c(0.15, 0.25, 0.40, 0.55)) {
        mu_b <- (1.0 - w) * oof_base + w * oof_m[, k]
        d <- -stats::dnbinom(y_int, size = r_cv, mu = mu_b, log = TRUE) - ll_base
        t_all <- .sc_cluster_t(d, mw)
        t_max <- max(vapply(s_idx_list, function(ix) .sc_cluster_t(d[ix], mw[ix]), numeric(1L)))
        sc <- 0.5 * t_all + t_max
        if (sc < best_t_score) {
          best_t_score <- sc; best_alpha <- alp; best_k <- k; oof_team_best <- oof_m[, k]
        }
      }
    }
  }

  best_score <- Inf
  best_sym_alp <- 0.25; best_sym_k <- 2L; best_wt <- 0.25; best_ws <- 0.35; best_oof <- oof_base
  for (salp in sym_alp_grid) {
    oof_s <- matrix(0.0, nrow = n, ncol = Ks)
    for (fl in folds) {
      gs <- glmnet::glmnet(x = fl$Xs_tr, y = fl$y_tot_tr, offset = log(pmax(1.0, fl$pb_tr)),
                           family = "poisson", alpha = salp, lambda = sym_lam_grid, standardize = FALSE)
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
          t_all <- .sc_cluster_t(d, mw)
          t_max <- max(vapply(s_idx_list, function(ix) .sc_cluster_t(d[ix], mw[ix]), numeric(1L)))
          sc <- 0.5 * t_all + t_max
          if (sc < best_score) {
            best_score <- sc; best_sym_alp <- salp; best_sym_k <- ks
            best_wt <- wt; best_ws <- ws; best_oof <- mu_b
          }
        }
      }
    }
  }

  best_lam <- lam_grid[best_k]; best_sym_lam <- sym_lam_grid[best_sym_k]
  bm_full <- .sc_shots_fit_base(tr)
  pb_full <- .sc_shots_pred_base(bm_full, tr)$mu_tot
  tm_full <- .sc_shots_team_pair_mats(tr, NULL)
  sm_full <- .sc_shots_sym_mat(tr, tm_full, NULL)

  full_fit <- glmnet::glmnet(
    x = rbind(tm_full$Mh, tm_full$Ma), y = c(tr$HS, tr$AS),
    offset = c(log(pmax(0.5, tr$bh_s)), log(pmax(0.5, tr$ba_s))),
    family = "poisson", alpha = best_alpha, lambda = lam_grid[seq_len(best_k)], standardize = FALSE
  )
  sym_fit <- glmnet::glmnet(
    x = sm_full$X, y = tr$tot_shots, offset = log(pmax(1.0, pb_full)),
    family = "poisson", alpha = best_sym_alp, lambda = sym_lam_grid[seq_len(best_sym_k)], standardize = FALSE
  )
  r_tot <- .sc_fit_mle_r(y_int, best_oof)

  list(
    name = "shots_h2_dual_head_mirrored_enet",
    bm_full = bm_full, tm_stats = tm_full$stats, sym_stats = sm_full$stats,
    glm_fit = full_fit, sym_fit = sym_fit,
    best_alpha = best_alpha, best_lam = best_lam,
    best_sym_alp = best_sym_alp, best_sym_lam = best_sym_lam,
    best_wt = best_wt, best_ws = best_ws, r_tot = r_tot
  )
}

.pred_shots <- function(model, test_x) {
  pb <- .sc_shots_pred_base(model$bm_full, test_x)
  tm <- .sc_shots_team_pair_mats(test_x, model$tm_stats)
  sm <- .sc_shots_sym_mat(test_x, tm, model$sym_stats)
  oh <- log(pmax(0.5, test_x$bh_s)); oa <- log(pmax(0.5, test_x$ba_s))
  mh_m <- as.numeric(stats::predict(model$glm_fit, newx = tm$Mh, newoffset = oh, s = model$best_lam, type = "response"))
  ma_m <- as.numeric(stats::predict(model$glm_fit, newx = tm$Ma, newoffset = oa, s = model$best_lam, type = "response"))
  mt_s <- as.numeric(stats::predict(model$sym_fit, newx = sm$X,  newoffset = log(pmax(1.0, pb$mu_tot)),
                                    s = model$best_sym_lam, type = "response"))
  wt <- model$best_wt; ws <- model$best_ws; wb <- 1.0 - wt - ws
  mu_tot <- wb * pb$mu_tot + wt * (mh_m + ma_m) + ws * mt_s
  mh_raw <- (1.0 - wt) * pb$mu_h + wt * mh_m
  ma_raw <- (1.0 - wt) * pb$mu_a + wt * ma_m
  sc <- mu_tot / pmax(1.0, mh_raw + ma_raw)
  data.table::data.table(match_id = as.character(test_x$match_id), mu_tot = mu_tot,
                         r_tot = rep(model$r_tot, nrow(test_x)), mu_h = mh_raw * sc, mu_a = ma_raw * sc)
}

# ---- TARGET B2: SOT (H1: Dual-Head Exact H/A Mirrored Sparse Elastic-Net) ----
.sc_sot_fit_base <- function(tr) {
  f_tot <- c("sot_h_att", "sot_a_def", "sot_a_att", "sot_h_def",
             "off_h_att", "off_a_def", "off_a_att", "off_h_def",
             "c_h_att", "c_a_def", "c_a_att", "c_h_def",
             "elo_diff", "abs_elo_diff", "ktot_sot_sum", "ktot_s_sum")
  f_h   <- c("sot_h_att", "sot_a_def", "off_h_att", "off_a_def", "c_h_att", "c_a_def",
             "elo_diff", "abs_elo_diff", "ktot_sot_sum", "ktot_s_sum")
  f_a   <- c("sot_a_att", "sot_h_def", "off_a_att", "off_h_def", "c_a_att", "c_h_def",
             "neg_elo_diff", "abs_elo_diff", "ktot_sot_sum", "ktot_s_sum")
  ot <- log(pmax(0.5, tr$lg_sot_ewma)); oh <- log(pmax(0.3, tr$bh_sot)); oa <- log(pmax(0.3, tr$ba_sot))
  mt <- .sc_fit_nb_glm(.sc_mat(tr, f_tot), tr$tot_sot, ot, 20.0, 250.0)
  mh <- .sc_fit_nb_glm(.sc_mat(tr, f_h),   tr$HST,     oh, 10.0, 150.0)
  ma <- .sc_fit_nb_glm(.sc_mat(tr, f_a),   tr$AST,     oa, 10.0, 150.0)
  list(mt = mt, mh = mh, ma = ma, f_tot = f_tot, f_h = f_h, f_a = f_a)
}

.sc_sot_pred_base <- function(bm, df) {
  ot <- log(pmax(0.5, df$lg_sot_ewma)); oh <- log(pmax(0.3, df$bh_sot)); oa <- log(pmax(0.3, df$ba_sot))
  mu_t <- .sc_pred_nb_glm(bm$mt, .sc_mat(df, bm$f_tot), ot)
  mu_h <- .sc_pred_nb_glm(bm$mh, .sc_mat(df, bm$f_h),   oh)
  mu_a <- .sc_pred_nb_glm(bm$ma, .sc_mat(df, bm$f_a),   oa)
  list(mu_tot = 0.5 * (mu_t + mu_h + mu_a), mu_h = mu_h, mu_a = mu_a)
}

.sc_sot_sym_mat <- function(df, tm, sym_stats = NULL) {
  sv <- function(cn, def = 0.0) {
    if (cn %in% names(df)) { v <- as.numeric(df[[cn]]); v[!is.finite(v)] <- def; v } else rep(def, nrow(df))
  }
  S_base <- 0.5 * (tm$Mh + tm$Ma)
  epr <- sv("epr_diff"); elo <- sv("elo_diff")
  extra <- cbind(
    epr_sq      = epr^2,
    elo_sq      = elo^2,
    sot_x_blk   = sv("home_sk_att_shots_on_target") * sv("away_sk_def_blocks") +
                  sv("away_sk_att_shots_on_target") * sv("home_sk_def_blocks"),
    bc_x_gk     = sv("home_sk_att_big_chance_created") * sv("away_gk_epr_def") +
                  sv("away_sk_att_big_chance_created") * sv("home_gk_epr_def"),
    opxg_x_hl   = sv("tot_op_xg_matchup") * sv("sum_high_line"),
    sot_acc_sum = sv("h_sot_rat", 0.345) + sv("a_sot_rat", 0.345) +
                  sv("h_sot_ag_rat", 0.345) + sv("a_sot_ag_rat", 0.345),
    xg_sum_10   = sv("home_xg_for_last_10") + sv("away_xg_for_last_10") +
                  sv("home_xg_against_last_10") + sv("away_xg_against_last_10")
  )
  pe <- ncol(extra)
  if (is.null(sym_stats)) {
    keep <- apply(S_base, 2L, stats::sd) > 1e-4
    med <- vapply(seq_len(pe), function(j) mean(extra[, j]), numeric(1L))
    sd_ <- vapply(seq_len(pe), function(j) stats::sd(extra[, j]), numeric(1L))
    sd_[!is.finite(sd_) | sd_ < 1e-6] <- 1.0
    sym_stats <- list(keep = keep, med = med, sd_ = sd_)
  }
  extra <- sweep(sweep(extra, 2L, sym_stats$med, "-"), 2L, sym_stats$sd_, "/")
  extra[] <- pmax(-4.0, pmin(4.0, extra))
  list(X = cbind(S_base[, sym_stats$keep, drop = FALSE], extra), stats = sym_stats)
}

.fit_sot <- function(train_df) {
  tr <- train_df[min_n_sot >= 8]
  seasons <- sort(unique(tr$season_end_year))
  alpha_grid   <- c(0.10, 0.25, 0.50)
  lam_grid     <- c(0.15, 0.08, 0.04, 0.02, 0.01)
  sym_alp_grid <- c(0.25, 0.50)
  sym_lam_grid <- c(0.20, 0.10, 0.05, 0.025)
  w_team_grid  <- c(0.00, 0.15, 0.25, 0.35, 0.50)
  w_sym_grid   <- c(0.00, 0.20, 0.35, 0.50)

  K <- length(lam_grid); Ks <- length(sym_lam_grid)
  n <- nrow(tr)
  y_int <- as.integer(round(tr$tot_sot))
  mw <- format(as.Date(tr$match_date), "%G-W%V")
  s_idx_list <- lapply(seasons, function(s) which(tr$season_end_year == s))

  folds <- lapply(seasons, function(s) {
    va <- which(tr$season_end_year == s)
    tr_f <- tr[-va]; va_f <- tr[va]
    bm_f <- .sc_sot_fit_base(tr_f)
    pb_tr <- .sc_sot_pred_base(bm_f, tr_f)$mu_tot
    pb_va <- .sc_sot_pred_base(bm_f, va_f)$mu_tot
    tm_tr <- .sc_shots_team_pair_mats(tr_f, NULL)
    tm_va <- .sc_shots_team_pair_mats(va_f, tm_tr$stats)
    sm_tr <- .sc_sot_sym_mat(tr_f, tm_tr, NULL)
    sm_va <- .sc_sot_sym_mat(va_f, tm_va, sm_tr$stats)
    list(
      va = va, pb_tr = pb_tr, pb_va = pb_va,
      X_pool = rbind(tm_tr$Mh, tm_tr$Ma),
      y_pool = c(tr_f$HST, tr_f$AST),
      o_pool = c(log(pmax(0.3, tr_f$bh_sot)), log(pmax(0.3, tr_f$ba_sot))),
      Mh_va  = tm_va$Mh, Ma_va = tm_va$Ma,
      oh_va  = log(pmax(0.3, va_f$bh_sot)), oa_va = log(pmax(0.3, va_f$ba_sot)),
      Xs_tr  = sm_tr$X, y_tot_tr = tr_f$tot_sot, Xs_va = sm_va$X
    )
  })

  oof_base <- numeric(n)
  for (fl in folds) oof_base[fl$va] <- fl$pb_va
  r_cv <- .sc_fit_mle_r(y_int, oof_base)
  ll_base <- -stats::dnbinom(y_int, size = r_cv, mu = oof_base, log = TRUE)

  best_t_score <- Inf
  best_alpha <- 0.25; best_k <- 2L; oof_team_best <- oof_base
  for (alp in alpha_grid) {
    oof_m <- matrix(0.0, nrow = n, ncol = K)
    for (fl in folds) {
      gf <- glmnet::glmnet(x = fl$X_pool, y = fl$y_pool, offset = fl$o_pool,
                           family = "poisson", alpha = alp, lambda = lam_grid, standardize = FALSE)
      ph <- stats::predict(gf, newx = fl$Mh_va, newoffset = fl$oh_va, s = lam_grid, type = "response")
      pa <- stats::predict(gf, newx = fl$Ma_va, newoffset = fl$oa_va, s = lam_grid, type = "response")
      oof_m[fl$va, ] <- ph + pa
    }
    for (k in seq_len(K)) {
      for (w in c(0.15, 0.25, 0.40, 0.55)) {
        mu_b <- (1.0 - w) * oof_base + w * oof_m[, k]
        d <- -stats::dnbinom(y_int, size = r_cv, mu = mu_b, log = TRUE) - ll_base
        t_all <- .sc_cluster_t(d, mw)
        t_max <- max(vapply(s_idx_list, function(ix) .sc_cluster_t(d[ix], mw[ix]), numeric(1L)))
        sc <- 0.5 * t_all + t_max
        if (sc < best_t_score) {
          best_t_score <- sc; best_alpha <- alp; best_k <- k; oof_team_best <- oof_m[, k]
        }
      }
    }
  }

  best_score <- Inf
  best_sym_alp <- 0.25; best_sym_k <- 2L; best_wt <- 0.25; best_ws <- 0.35; best_oof <- oof_base
  for (salp in sym_alp_grid) {
    oof_s <- matrix(0.0, nrow = n, ncol = Ks)
    for (fl in folds) {
      gs <- glmnet::glmnet(x = fl$Xs_tr, y = fl$y_tot_tr, offset = log(pmax(0.5, fl$pb_tr)),
                           family = "poisson", alpha = salp, lambda = sym_lam_grid, standardize = FALSE)
      oof_s[fl$va, ] <- stats::predict(gs, newx = fl$Xs_va, newoffset = log(pmax(0.5, fl$pb_va)),
                                       s = sym_lam_grid, type = "response")
    }
    for (ks in seq_len(Ks)) {
      for (wt in w_team_grid) {
        for (ws in w_sym_grid) {
          wb <- 1.0 - wt - ws
          if (wb < 0.10) next
          mu_b <- wb * oof_base + wt * oof_team_best + ws * oof_s[, ks]
          d <- -stats::dnbinom(y_int, size = r_cv, mu = mu_b, log = TRUE) - ll_base
          t_all <- .sc_cluster_t(d, mw)
          t_max <- max(vapply(s_idx_list, function(ix) .sc_cluster_t(d[ix], mw[ix]), numeric(1L)))
          sc <- 0.5 * t_all + t_max
          if (sc < best_score) {
            best_score <- sc; best_sym_alp <- salp; best_sym_k <- ks
            best_wt <- wt; best_ws <- ws; best_oof <- mu_b
          }
        }
      }
    }
  }

  best_lam <- lam_grid[best_k]; best_sym_lam <- sym_lam_grid[best_sym_k]
  bm_full <- .sc_sot_fit_base(tr)
  pb_full <- .sc_sot_pred_base(bm_full, tr)$mu_tot
  tm_full <- .sc_shots_team_pair_mats(tr, NULL)
  sm_full <- .sc_sot_sym_mat(tr, tm_full, NULL)

  full_fit <- glmnet::glmnet(
    x = rbind(tm_full$Mh, tm_full$Ma), y = c(tr$HST, tr$AST),
    offset = c(log(pmax(0.3, tr$bh_sot)), log(pmax(0.3, tr$ba_sot))),
    family = "poisson", alpha = best_alpha, lambda = lam_grid[seq_len(best_k)], standardize = FALSE
  )
  sym_fit <- glmnet::glmnet(
    x = sm_full$X, y = tr$tot_sot, offset = log(pmax(0.5, pb_full)),
    family = "poisson", alpha = best_sym_alp, lambda = sym_lam_grid[seq_len(best_sym_k)], standardize = FALSE
  )
  r_const <- .sc_fit_mle_r(y_int, best_oof)
  .build_sotdisp_x <- function(df, mu_v, d_stats = NULL) {
    sv <- function(cn, def = 0.0) {
      if (cn %in% names(df)) { v <- as.numeric(df[[cn]]); v[!is.finite(v)] <- def; v } else rep(def, nrow(df))
    }
    M <- cbind(
      log_mu   = log(pmax(0.5, mu_v)),
      abs_elo  = sv("abs_elo_diff", 0.0),
      abs_epr  = abs(sv("epr_diff", 0.0)),
      tm_disp  = sv("h_sot_disp", 9.5) + sv("a_sot_disp", 9.5),
      tot_opxg = sv("tot_op_xg_matchup", 2.5),
      gk_sum   = sv("home_gk_epr_def", 0.0) + sv("away_gk_epr_def", 0.0)
    )
    if (is.null(d_stats)) {
      cm <- colMeans(M); cs <- apply(M, 2L, stats::sd); cs[!is.finite(cs) | cs < 1e-6] <- 1.0
      d_stats <- list(cm = cm, cs = cs)
    }
    Ms <- sweep(sweep(M, 2L, d_stats$cm, "-"), 2L, d_stats$cs, "/")
    Ms[] <- pmax(-4.0, pmin(4.0, Ms))
    list(X = Ms, stats = d_stats)
  }
  .fit_sotdisp_nb <- function(X, y_i, mu_v, r0, l2_d) {
    k <- ncol(X)
    fn <- function(par) {
      lr <- pmin(log(400.0), pmax(log(4.0), par[1L] + as.vector(X %*% par[-1L])))
      -sum(stats::dnbinom(y_i, size = exp(lr), mu = pmax(0.5, mu_v), log = TRUE)) + 0.5 * l2_d * sum(par[-1L]^2)
    }
    stats::optim(c(log(r0), rep(0.0, k)), fn, method = "BFGS")$par
  }
  l2_d_grid <- c(25.0, 100.0, 300.0, 1000.0)
  best_dl2 <- 1000.0; best_dll <- -mean(stats::dnbinom(y_int, size = r_const, mu = best_oof, log = TRUE))
  for (l2_d in l2_d_grid) {
    oof_r <- numeric(n)
    for (s in seasons) {
      va <- which(tr$season_end_year == s)
      d_tr <- .build_sotdisp_x(tr[-va], best_oof[-va], NULL)
      d_va <- .build_sotdisp_x(tr[va],  best_oof[va],  d_tr$stats)
      par_f <- .fit_sotdisp_nb(d_tr$X, y_int[-va], best_oof[-va], r_const, l2_d)
      oof_r[va] <- exp(pmin(log(400.0), pmax(log(4.0), par_f[1L] + as.vector(d_va$X %*% par_f[-1L]))))
    }
    ll_d <- -mean(stats::dnbinom(y_int, size = oof_r, mu = best_oof, log = TRUE))
    if (ll_d < best_dll) { best_dll <- ll_d; best_dl2 <- l2_d }
  }
  d_full <- .build_sotdisp_x(tr, best_oof, NULL)
  disp_par <- .fit_sotdisp_nb(d_full$X, y_int, best_oof, r_const, best_dl2)

  list(
    name = "sot_h2_gamestate_hetero_nb_disp",
    bm_full = bm_full, tm_stats = tm_full$stats, sym_stats = sm_full$stats,
    glm_fit = full_fit, sym_fit = sym_fit,
    best_alpha = best_alpha, best_lam = best_lam,
    best_sym_alp = best_sym_alp, best_sym_lam = best_sym_lam,
    best_wt = best_wt, best_ws = best_ws, r_tot = r_const,
    disp_stats = d_full$stats, disp_par = disp_par
  )
}

.pred_sot <- function(model, test_x) {
  pb <- .sc_sot_pred_base(model$bm_full, test_x)
  tm <- .sc_shots_team_pair_mats(test_x, model$tm_stats)
  sm <- .sc_sot_sym_mat(test_x, tm, model$sym_stats)
  oh <- log(pmax(0.3, test_x$bh_sot)); oa <- log(pmax(0.3, test_x$ba_sot))
  mh_m <- as.numeric(stats::predict(model$glm_fit, newx = tm$Mh, newoffset = oh, s = model$best_lam, type = "response"))
  ma_m <- as.numeric(stats::predict(model$glm_fit, newx = tm$Ma, newoffset = oa, s = model$best_lam, type = "response"))
  mt_s <- as.numeric(stats::predict(model$sym_fit, newx = sm$X,  newoffset = log(pmax(0.5, pb$mu_tot)),
                                    s = model$best_sym_lam, type = "response"))
  wt <- model$best_wt; ws <- model$best_ws; wb <- 1.0 - wt - ws
  mu_tot <- wb * pb$mu_tot + wt * (mh_m + ma_m) + ws * mt_s
  mh_raw <- (1.0 - wt) * pb$mu_h + wt * mh_m
  ma_raw <- (1.0 - wt) * pb$mu_a + wt * ma_m
  sc <- mu_tot / pmax(0.5, mh_raw + ma_raw)

  sv <- function(cn, def = 0.0) {
    if (cn %in% names(test_x)) { v <- as.numeric(test_x[[cn]]); v[!is.finite(v)] <- def; v } else rep(def, nrow(test_x))
  }
  Md <- cbind(
    log_mu   = log(pmax(0.5, mu_tot)),
    abs_elo  = sv("abs_elo_diff", 0.0),
    abs_epr  = abs(sv("epr_diff", 0.0)),
    tm_disp  = sv("h_sot_disp", 9.5) + sv("a_sot_disp", 9.5),
    tot_opxg = sv("tot_op_xg_matchup", 2.5),
    gk_sum   = sv("home_gk_epr_def", 0.0) + sv("away_gk_epr_def", 0.0)
  )
  Mds <- sweep(sweep(Md, 2L, model$disp_stats$cm, "-"), 2L, model$disp_stats$cs, "/")
  Mds[] <- pmax(-4.0, pmin(4.0, Mds))
  r_vec <- exp(pmin(log(400.0), pmax(log(4.0), model$disp_par[1L] + as.vector(Mds %*% model$disp_par[-1L]))))

  data.table::data.table(match_id = as.character(test_x$match_id), mu_tot = mu_tot,
                         r_tot = r_vec, mu_h = mh_raw * sc, mu_a = ma_raw * sc)
}

fit_candidate <- function(train_df, target = "cards") {
  if (target == "cards") .fit_cards(train_df)
  else if (target == "shots") .fit_shots(train_df)
  else .fit_sot(train_df)
}

predict_candidate <- function(model, test_x, target = "cards") {
  if (target == "cards") .pred_cards(model, test_x)
  else if (target == "shots") .pred_shots(model, test_x)
  else .pred_sot(model, test_x)
}
