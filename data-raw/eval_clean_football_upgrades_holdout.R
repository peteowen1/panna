# ==============================================================================
# eval_clean_football_upgrades_holdout.R
# Strictly Leak-Free Tune (< 2025-07-01) vs Untouched Holdout (>= 2025-07-01)
# Evaluation of 3 Football Modeling Upgrades on Clean R005/R017 As-Of Dataset
# across 1X2, O/U 2.5 Goals, and BTTS vs Betfair Exchange & Pinnacle/Bet365.
#
# STRICT ANTI-LEAKAGE GUARANTEES:
#   1. Hard-loads ONLY C:/dev/local_odds_cache/panna_clean_asof/04_match_dataset.rds
#      and asserts R005/R017 provenance stamp + 4-decimal audit check
#      (2024-08-16 Man Utd vs Fulham: home_sum_epr == 0.3626, never 0.4004).
#   2. Every engineered feature (Kalman, Tempo Ridge, Lag-1 Predicted-XI,
#      Schedule Fatigue / Midweek Euro Cup 72h-96h / Away Euro Travel,
#      League-Table Stakes / Dead-Rubber / Relegation Fight, Weather) is
#      strictly < match_date (date-batched so same-day games never interact).
#   3. Base models train strictly expanding season-by-season (SEY < yr).
#   4. ALL upgrade weights, L2 penalties, calibrators, and Market-Anchored
#      Residual parameters are tuned STRICTLY on Tune (match_date < 2025-07-01)
#      and evaluated ONE-SHOT on Untouched Holdout (match_date >= 2025-07-01).
#   5. Timing integrity:
#        - Opening benchmarks restrict standalone & live-opening arms to
#          strictly T-24h Lag-1 Predicted-XI.
#        - T-60m Confirmed-XI is benchmarked strictly against Closing, AND
#          T-55m Confirmed-XI Delta (logit(p_t60m) - logit(p_t24h)) is
#          explicitly quantified both for Closing lift & Opening->Closing steam.
#
# Usage:
#   Rscript C:/dev/pannaverse/panna/data-raw/eval_clean_football_upgrades_holdout.R [--recompute]
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(arrow)
  library(xgboost)
  library(Matrix)
})

t_all <- proc.time()[[3]]
args <- commandArgs(trailingOnly = TRUE)
recompute <- "--recompute" %in% args

pkg_root <- if (file.exists("DESCRIPTION")) "." else "C:/dev/pannaverse/panna"
devtools::load_all(pkg_root, quiet = TRUE)

clean_dir <- "C:/dev/local_odds_cache/panna_clean_asof"
oos_cache_path <- file.path(clean_dir, "eval_clean_upgrades_oos_v1.rds")
summary_json_path <- file.path(clean_dir, "eval_clean_upgrades_holdout_summary.json")

HOLDOUT_START <- as.Date("2025-07-01")
EURO10 <- c("ENG", "ENG2", "ESP", "GER", "ITA", "FRA", "NED", "POR", "SCO", "TUR")
BIG5   <- c("ENG", "ESP", "GER", "ITA", "FRA")
EURO_CUPS <- c("UCL", "UEL", "UECL")
NON_DOM <- c("UCL", "UEL", "UECL", "WC", "EURO", "COPA", "AFCON", "ACUP",
             "GOLD", "GULF", "NL", "INTL_FR", "WCQ_UEFA", "WCQ_CAF",
             "WCQ_AFC", "WCQ_CONMEBOL", "EUROQ", "AFCONQ", "ACUPQ")

# ------------------------------------------------------------------------------
# 0. Math, Scoring & Bootstrap Statistical Helpers ----
# ------------------------------------------------------------------------------
lgt <- function(p) qlogis(pmin(1 - 1e-6, pmax(1e-6, p)))
clip_p <- function(p) pmin(1 - 1e-6, pmax(1e-6, p))

ll_bin <- function(y, p) {
  p <- clip_p(p)
  -(y * log(p) + (1 - y) * log(1 - p))
}

ll3 <- function(res, h, d, a) {
  p <- fifelse(res == "H", h, fifelse(res == "D", d, a))
  -log(clip_p(p))
}

dc_probs <- function(lh, la, rho = -0.10) {
  lh <- pmin(5.0, pmax(0.15, lh))
  la <- pmin(5.0, pmax(0.15, la))
  e <- exp(-(lh + la))
  p00 <- e * pmax(0, 1 - lh * la * rho)
  p10 <- e * lh * pmax(0, 1 + la * rho)
  p01 <- e * la * pmax(0, 1 + lh * rho)
  p11 <- e * lh * la * pmax(0, 1 - rho)
  p_u25  <- p00 + p10 + p01 + p11 + e * (0.5 * lh^2 + 0.5 * la^2)
  p_btts <- 1.0 - exp(-lh) - exp(-la) + p00
  list(o25  = pmin(0.98, pmax(0.02, 1.0 - p_u25)),
       btts = pmin(0.98, pmax(0.02, p_btts)))
}

# Paired bootstrap scorecard for binary markets (O/U 2.5, BTTS)
eval_bin_arm <- function(y, pm, pk, od1 = NULL, od0 = NULL, comm = 0.02,
                         max_odds = 8.0, B = 2000L, seed = 42L) {
  ok <- is.finite(y) & is.finite(pm) & is.finite(pk)
  y <- y[ok]; pm <- clip_p(pm[ok]); pk <- clip_p(pk[ok])
  n <- length(y)
  if (n < 15L) return(list(n = n, verdict = "INSUFFICIENT"))
  lm <- ll_bin(y, pm); lk <- ll_bin(y, pk)
  dl <- lm - lk

  has_od <- !is.null(od1) && !is.null(od0)
  if (has_od) {
    o1 <- od1[ok]; o0 <- od0[ok]
    net1 <- 1.0 + (1.0 - comm) * (o1 - 1.0)
    net0 <- 1.0 + (1.0 - comm) * (o0 - 1.0)
    calc_roi_vec <- function(thr) {
      b1 <- (pm - pk >= thr) & is.finite(o1) & o1 > 1.01 & o1 <= max_odds
      b0 <- ((1 - pm) - (1 - pk) >= thr) & is.finite(o0) & o0 > 1.01 & o0 <= max_odds
      nb_v  <- as.integer(b1) + as.integer(b0)
      pnl_v <- ifelse(b1, ifelse(y == 1L, net1 - 1.0, -1.0), 0.0) +
               ifelse(b0, ifelse(y == 0L, net0 - 1.0, -1.0), 0.0)
      list(nb_v = nb_v, pnl_v = pnl_v, nb = sum(nb_v), pnl = sum(pnl_v),
           roi = if (sum(nb_v) > 0L) 100.0 * sum(pnl_v) / sum(nb_v) else NA_real_)
    }
    r1 <- calc_roi_vec(0.01)
    r2 <- calc_roi_vec(0.02)
    r3 <- calc_roi_vec(0.03)
  } else {
    r1 <- r2 <- r3 <- list(nb_v = rep(0L, n), pnl_v = rep(0.0, n), nb = 0L, pnl = 0.0, roi = NA_real_)
  }

  set.seed(seed)
  idx <- matrix(sample.int(n, n * B, replace = TRUE), nrow = n, ncol = B)
  b_dll <- colMeans(matrix(dl[idx], nrow = n, ncol = B))
  ci_dll <- as.numeric(quantile(b_dll, c(0.025, 0.975), na.rm = TRUE))
  p_boot <- min(1.0, 2.0 * min(mean(b_dll <= 0), mean(b_dll >= 0)))
  p_t <- if (sd(dl) > 1e-12) stats::t.test(dl)$p.value else 1.0

  b_nb3  <- colSums(matrix(r3$nb_v[idx], nrow = n, ncol = B))
  b_pnl3 <- colSums(matrix(r3$pnl_v[idx], nrow = n, ncol = B))
  b_roi3 <- ifelse(b_nb3 > 0L, 100.0 * b_pnl3 / b_nb3, NA_real_)
  ci_roi3 <- as.numeric(quantile(b_roi3, c(0.025, 0.975), na.rm = TRUE))

  b_nb2  <- colSums(matrix(r2$nb_v[idx], nrow = n, ncol = B))
  b_pnl2 <- colSums(matrix(r2$pnl_v[idx], nrow = n, ncol = B))
  b_roi2 <- ifelse(b_nb2 > 0L, 100.0 * b_pnl2 / b_nb2, NA_real_)
  ci_roi2 <- as.numeric(quantile(b_roi2, c(0.025, 0.975), na.rm = TRUE))

  b_nb1  <- colSums(matrix(r1$nb_v[idx], nrow = n, ncol = B))
  b_pnl1 <- colSums(matrix(r1$pnl_v[idx], nrow = n, ncol = B))
  b_roi1 <- ifelse(b_nb1 > 0L, 100.0 * b_pnl1 / b_nb1, NA_real_)
  ci_roi1 <- as.numeric(quantile(b_roi1, c(0.025, 0.975), na.rm = TRUE))

  mdll <- mean(dl)
  verdict <- if (mdll < 0 && ci_dll[2] < 0 && p_boot < 0.05) {
    "BEATS REF"
  } else if (mdll > 0 && ci_dll[1] > 0 && p_boot < 0.05) {
    "REF BETTER"
  } else {
    "WITHIN NOISE"
  }

  list(
    n = n, model_ll = mean(lm), market_ll = mean(lk), delta_ll = mdll,
    ci_lo = ci_dll[1], ci_hi = ci_dll[2], p_boot = p_boot, p_t = p_t,
    nb_1pp = r1$nb, roi_1pp = r1$roi, ci_roi1 = ci_roi1,
    nb_2pp = r2$nb, roi_2pp = r2$roi, ci_roi2 = ci_roi2,
    nb_3pp = r3$nb, roi_3pp = r3$roi, ci_roi3 = ci_roi3,
    verdict = verdict
  )
}

# Paired bootstrap scorecard for 3-way 1X2 markets
eval_1x2_arm <- function(res, pH, pD, pA, mH, mD, mA, oH = NULL, oD = NULL, oA = NULL,
                         comm = 0.02, max_odds = 8.0, B = 2000L, seed = 42L) {
  ok <- !is.na(res) & is.finite(pH) & is.finite(pD) & is.finite(pA) &
        is.finite(mH) & is.finite(mD) & is.finite(mA)
  res <- res[ok]
  pH <- clip_p(pH[ok]); pD <- clip_p(pD[ok]); pA <- clip_p(pA[ok])
  sM <- pH + pD + pA; pH <- pH / sM; pD <- pD / sM; pA <- pA / sM
  mH <- clip_p(mH[ok]); mD <- clip_p(mD[ok]); mA <- clip_p(mA[ok])
  sK <- mH + mD + mA; mH <- mH / sK; mD <- mD / sK; mA <- mA / sK
  n <- length(res)
  if (n < 15L) return(list(n = n, verdict = "INSUFFICIENT"))

  lm <- ll3(res, pH, pD, pA)
  lk <- ll3(res, mH, mD, mA)
  dl <- lm - lk

  has_od <- !is.null(oH) && !is.null(oD) && !is.null(oA)
  if (has_od) {
    pM <- cbind(pH, pD, pA)
    pK <- cbind(mH, mD, mA)
    od <- cbind(oH[ok], oD[ok], oA[ok])
    yy <- cbind(res == "H", res == "D", res == "A")
    calc_roi_vec <- function(thr) {
      bm <- (pM - pK >= thr) & is.finite(od) & od > 1.01 & od <= max_odds
      pm_mat <- ifelse(bm, ifelse(yy, (od - 1.0) * (1.0 - comm), -1.0), 0.0)
      nb_v <- rowSums(bm); pnl_v <- rowSums(pm_mat)
      list(nb_v = nb_v, pnl_v = pnl_v, nb = sum(nb_v), pnl = sum(pnl_v),
           roi = if (sum(nb_v) > 0L) 100.0 * sum(pnl_v) / sum(nb_v) else NA_real_)
    }
    r1 <- calc_roi_vec(0.01)
    r2 <- calc_roi_vec(0.02)
    r3 <- calc_roi_vec(0.03)
  } else {
    r1 <- r2 <- r3 <- list(nb_v = rep(0L, n), pnl_v = rep(0.0, n), nb = 0L, pnl = 0.0, roi = NA_real_)
  }

  set.seed(seed)
  idx <- matrix(sample.int(n, n * B, replace = TRUE), nrow = n, ncol = B)
  b_dll <- colMeans(matrix(dl[idx], nrow = n, ncol = B))
  ci_dll <- as.numeric(quantile(b_dll, c(0.025, 0.975), na.rm = TRUE))
  p_boot <- min(1.0, 2.0 * min(mean(b_dll <= 0), mean(b_dll >= 0)))
  p_t <- if (sd(dl) > 1e-12) stats::t.test(dl)$p.value else 1.0

  b_nb3  <- colSums(matrix(r3$nb_v[idx], nrow = n, ncol = B))
  b_pnl3 <- colSums(matrix(r3$pnl_v[idx], nrow = n, ncol = B))
  ci_roi3 <- as.numeric(quantile(ifelse(b_nb3 > 0L, 100.0 * b_pnl3 / b_nb3, NA_real_), c(0.025, 0.975), na.rm = TRUE))

  b_nb2  <- colSums(matrix(r2$nb_v[idx], nrow = n, ncol = B))
  b_pnl2 <- colSums(matrix(r2$pnl_v[idx], nrow = n, ncol = B))
  ci_roi2 <- as.numeric(quantile(ifelse(b_nb2 > 0L, 100.0 * b_pnl2 / b_nb2, NA_real_), c(0.025, 0.975), na.rm = TRUE))

  b_nb1  <- colSums(matrix(r1$nb_v[idx], nrow = n, ncol = B))
  b_pnl1 <- colSums(matrix(r1$pnl_v[idx], nrow = n, ncol = B))
  ci_roi1 <- as.numeric(quantile(ifelse(b_nb1 > 0L, 100.0 * b_pnl1 / b_nb1, NA_real_), c(0.025, 0.975), na.rm = TRUE))

  mdll <- mean(dl)
  verdict <- if (mdll < 0 && ci_dll[2] < 0 && p_boot < 0.05) {
    "BEATS REF"
  } else if (mdll > 0 && ci_dll[1] > 0 && p_boot < 0.05) {
    "REF BETTER"
  } else {
    "WITHIN NOISE"
  }

  list(
    n = n, model_ll = mean(lm), market_ll = mean(lk), delta_ll = mdll,
    ci_lo = ci_dll[1], ci_hi = ci_dll[2], p_boot = p_boot, p_t = p_t,
    nb_1pp = r1$nb, roi_1pp = r1$roi, ci_roi1 = ci_roi1,
    nb_2pp = r2$nb, roi_2pp = r2$roi, ci_roi2 = ci_roi2,
    nb_3pp = r3$nb, roi_3pp = r3$roi, ci_roi3 = ci_roi3,
    verdict = verdict
  )
}

fmt_arm_line <- function(label, r, show_1pp = FALSE) {
  if (is.null(r) || r$n < 15L) {
    return(sprintf("  %-34s | n=%4d | INSUFFICIENT", label, ifelse(is.null(r), 0L, r$n)))
  }
  r3_s <- if (r$nb_3pp > 0L) sprintf("%4db %+6.2f%%", r$nb_3pp, r$roi_3pp) else "   0b     NA "
  r2_s <- if (r$nb_2pp > 0L) sprintf("%4db %+6.2f%%", r$nb_2pp, r$roi_2pp) else "   0b     NA "
  r1_s <- if (r$nb_1pp > 0L) sprintf("%4db %+6.2f%%", r$nb_1pp, r$roi_1pp) else "   0b     NA "
  if (show_1pp) {
    sprintf("  %-34s | %4d | %.5f | %.5f | %+.5f | [%+.5f, %+.5f] | %.4f | >=1:%s | >=2:%s | >=3:%s | %s",
            label, r$n, r$model_ll, r$market_ll, r$delta_ll, r$ci_lo, r$ci_hi, r$p_boot,
            r1_s, r2_s, r3_s, r$verdict)
  } else {
    sprintf("  %-34s | %4d | %.5f | %.5f | %+.5f | [%+.5f, %+.5f] | %.4f | >=2:%s | >=3:%s | %s",
            label, r$n, r$model_ll, r$market_ll, r$delta_ll, r$ci_lo, r$ci_hi, r$p_boot,
            r2_s, r3_s, r$verdict)
  }
}

# L2-regularized offset logistic regression: plogis(offset + b0 + X %*% b)
fit_offset_l2_bin <- function(y, offset_tr, X_tr, offset_te, X_te,
                              lams = c(5, 20, 60, 200, 600),
                              folds = NULL, fit_intercept = TRUE) {
  X_tr <- as.matrix(X_tr); X_te <- as.matrix(X_te)
  p <- ncol(X_tr)
  mu <- numeric(p); sdv <- numeric(p)
  for (j in seq_len(p)) {
    v <- X_tr[, j]
    m <- mean(v[is.finite(v)])
    if (!is.finite(m)) m <- 0.0
    s <- sd(v[is.finite(v)])
    if (!is.finite(s) || s < 1e-6) s <- 1.0
    mu[j] <- m; sdv[j] <- s
    X_tr[, j] <- (ifelse(is.finite(X_tr[, j]), X_tr[, j], m) - m) / s
    X_te[, j] <- (ifelse(is.finite(X_te[, j]), X_te[, j], m) - m) / s
  }

  solve_one <- function(yy, off, Xm, lam) {
    nr <- length(yy)
    X1 <- if (fit_intercept) cbind(1.0, Xm) else Xm
    pen_mask <- if (fit_intercept) c(0.0, rep(1.0, ncol(Xm))) else rep(1.0, ncol(Xm))
    obj <- function(b) {
      eta <- pmin(15, pmax(-15, off + as.numeric(X1 %*% b)))
      pr <- plogis(eta)
      -mean(yy * log(pmax(1e-7, pr)) + (1 - yy) * log(pmax(1e-7, 1 - pr))) +
        0.5 * (lam / nr) * sum(pen_mask * b^2)
    }
    gr <- function(b) {
      eta <- pmin(15, pmax(-15, off + as.numeric(X1 %*% b)))
      pr <- plogis(eta)
      as.numeric(crossprod(X1, pr - yy)) / nr + (lam / nr) * (pen_mask * b)
    }
    optim(rep(0, ncol(X1)), obj, gr, method = "BFGS")$par
  }

  # Strict internal CV inside Tune ONLY to select lambda
  best_lam <- lams[1L]
  if (length(lams) > 1L) {
    if (is.null(folds)) {
      # 4 contiguous chronological blocks
      nr <- length(y)
      folds <- pmin(4L, as.integer(floor((seq_len(nr) - 1L) * 4L / nr)) + 1L)
    }
    uf <- unique(folds)
    best_cv <- Inf
    for (lam in lams) {
      cv_ll <- numeric(0)
      for (fk in uf) {
        iv <- which(folds == fk); it <- which(folds != fk)
        if (length(it) < 30L || length(iv) < 10L) next
        bk <- solve_one(y[it], offset_tr[it], X_tr[it, , drop = FALSE], lam)
        Xv <- if (fit_intercept) cbind(1.0, X_tr[iv, , drop = FALSE]) else X_tr[iv, , drop = FALSE]
        pv <- plogis(pmin(15, pmax(-15, offset_tr[iv] + as.numeric(Xv %*% bk))))
        cv_ll <- c(cv_ll, ll_bin(y[iv], pv))
      }
      mcv <- mean(cv_ll)
      if (is.finite(mcv) && mcv < best_cv) {
        best_cv <- mcv; best_lam <- lam
      }
    }
  }

  b_hat <- solve_one(y, offset_tr, X_tr, best_lam)
  Xte1 <- if (fit_intercept) cbind(1.0, X_te) else X_te
  p_te <- plogis(pmin(15, pmax(-15, offset_te + as.numeric(Xte1 %*% b_hat))))
  Xtr1 <- if (fit_intercept) cbind(1.0, X_tr) else X_tr
  p_tr <- plogis(pmin(15, pmax(-15, offset_tr + as.numeric(Xtr1 %*% b_hat))))
  list(p_te = p_te, p_tr = p_tr, beta = b_hat, lam = best_lam, mu = mu, sd = sdv)
}

# L2-regularized offset 3-way softmax for 1X2:
#   log_p_new = log(p_anchor) + [bH0 + X %*% bH, 0, bA0 + X %*% bA]
# Optional antisymmetric mode: bA = -bH (half the DOF, orientation-symmetric!)
fit_offset_l2_1x2 <- function(res_tr, pH_tr, pD_tr, pA_tr, X_tr,
                              pH_te, pD_te, pA_te, X_te,
                              lams = c(10, 50, 150, 500, 1500),
                              folds = NULL, antisym = FALSE) {
  X_tr <- as.matrix(X_tr); X_te <- as.matrix(X_te)
  p <- ncol(X_tr)
  for (j in seq_len(p)) {
    v <- X_tr[, j]
    m <- mean(v[is.finite(v)]); if (!is.finite(m)) m <- 0.0
    s <- sd(v[is.finite(v)]); if (!is.finite(s) || s < 1e-6) s <- 1.0
    if (antisym) m <- 0.0
    X_tr[, j] <- (ifelse(is.finite(X_tr[, j]), X_tr[, j], m) - m) / s
    X_te[, j] <- (ifelse(is.finite(X_te[, j]), X_te[, j], m) - m) / s
  }
  lH_tr <- log(clip_p(pH_tr)); lD_tr <- log(clip_p(pD_tr)); lA_tr <- log(clip_p(pA_tr))
  lH_te <- log(clip_p(pH_te)); lD_te <- log(clip_p(pD_te)); lA_te <- log(clip_p(pA_te))
  yH <- as.numeric(res_tr == "H"); yD <- as.numeric(res_tr == "D"); yA <- as.numeric(res_tr == "A")

  pred_par <- function(par, lH, lD, lA, Xm) {
    if (antisym) {
      eta <- as.numeric(Xm %*% par)
      eH <- lH + eta; eD <- lD; eA <- lA - eta
    } else {
      k <- ncol(Xm) + 1L
      X1 <- cbind(1.0, Xm)
      eH <- lH + as.numeric(X1 %*% par[1:k])
      eD <- lD
      eA <- lA + as.numeric(X1 %*% par[(k + 1L):(2L * k)])
    }
    mx <- pmax(eH, eD, eA)
    eh <- exp(eH - mx); ed <- exp(eD - mx); ea <- exp(eA - mx)
    s <- eh + ed + ea
    cbind(H = eh / s, D = ed / s, A = ea / s)
  }

  solve_one <- function(idx_s, lam) {
    nr <- length(idx_s)
    Xm <- X_tr[idx_s, , drop = FALSE]
    lh <- lH_tr[idx_s]; ld <- lD_tr[idx_s]; la <- lA_tr[idx_s]
    yh <- yH[idx_s]; yd <- yD[idx_s]; ya <- yA[idx_s]
    if (antisym) {
      npar <- ncol(Xm)
      pen <- rep(1.0, npar)
    } else {
      k <- ncol(Xm) + 1L
      npar <- 2L * k
      pen <- c(0.0, rep(1.0, ncol(Xm)), 0.0, rep(1.0, ncol(Xm)))
    }
    obj <- function(par) {
      P <- pred_par(par, lh, ld, la, Xm)
      -mean(yh * log(clip_p(P[, 1])) + yd * log(clip_p(P[, 2])) + ya * log(clip_p(P[, 3]))) +
        0.5 * (lam / nr) * sum(pen * par^2)
    }
    optim(rep(0, npar), obj, method = "BFGS")$par
  }

  best_lam <- lams[1L]
  if (length(lams) > 1L) {
    nr <- length(res_tr)
    if (is.null(folds)) folds <- pmin(4L, as.integer(floor((seq_len(nr) - 1L) * 4L / nr)) + 1L)
    uf <- unique(folds)
    best_cv <- Inf
    for (lam in lams) {
      cv_ll <- numeric(0)
      for (fk in uf) {
        iv <- which(folds == fk); it <- which(folds != fk)
        if (length(it) < 50L || length(iv) < 20L) next
        par_k <- solve_one(it, lam)
        Pv <- pred_par(par_k, lH_tr[iv], lD_tr[iv], lA_tr[iv], X_tr[iv, , drop = FALSE])
        cv_ll <- c(cv_ll, ll3(res_tr[iv], Pv[, 1], Pv[, 2], Pv[, 3]))
      }
      mcv <- mean(cv_ll)
      if (is.finite(mcv) && mcv < best_cv) { best_cv <- mcv; best_lam <- lam }
    }
  }

  par_hat <- solve_one(seq_len(length(res_tr)), best_lam)
  P_te <- pred_par(par_hat, lH_te, lD_te, lA_te, X_te)
  list(pH = P_te[, 1], pD = P_te[, 2], pA = P_te[, 3], par = par_hat, lam = best_lam)
}

# ------------------------------------------------------------------------------
# 1. Hard-Verify & Load Clean Strictly As-Of Dataset (NEVER Stale Cache!) ----
# ------------------------------------------------------------------------------
tr_path <- file.path(clean_dir, "02_team_ratings.rds")
md_path <- file.path(clean_dir, "04_match_dataset.rds")
if (!file.exists(tr_path) || !file.exists(md_path)) {
  stop("Clean R005/R017 dataset missing in ", clean_dir, call. = FALSE)
}
tr_obj <- readRDS(tr_path)
stamp <- attr(tr_obj, "asof_ratings_version")
rm(tr_obj); gc(verbose = FALSE)
if (!identical(stamp, "r005_asof_epr_psr_prev_spm_career_panna")) {
  stop("ANTI-LEAKAGE HARD FAIL: unexpected asof_ratings_version stamp: ", paste(stamp, collapse = ","), call. = FALSE)
}

md <- as.data.table(readRDS(md_path))
md[, match_date := as.Date(substr(as.character(match_date), 1L, 10L))]
chk <- md[match_id == "9x16f7izg27mw8l6rxtehfitw"]
if (nrow(chk) != 1L || !is.finite(chk$home_sum_epr) || abs(chk$home_sum_epr - 0.3626231) > 0.002) {
  stop("ANTI-LEAKAGE HARD FAIL: 2024-08-16 Man Utd vs Fulham home_sum_epr != 0.3626!", call. = FALSE)
}
message(sprintf("[LEAK GUARD PASS] Stamp=%s | 9x16f7izg27mw8l6rxtehfitw home_sum_epr=%.4f (clean=0.3626)",
                stamp, chk$home_sum_epr))

played <- md[match_status == "Played" & !is.na(home_goals) & !is.na(away_goals) & !is.na(outcome_label)]
played[, `:=`(
  result    = fifelse(home_goals > away_goals, "H", fifelse(home_goals < away_goals, "A", "D")),
  tot_goals = as.numeric(home_goals) + as.numeric(away_goals),
  over25    = as.integer(as.numeric(home_goals) + as.numeric(away_goals) > 2.5),
  btts      = as.integer(as.numeric(home_goals) >= 1 & as.numeric(away_goals) >= 1)
)]
setorder(played, match_date, match_id)
message(sprintf("Loaded %d played matches (%s to %s | Tune <2025-07-01: %d | Holdout >=2025-07-01: %d)",
                nrow(played), min(played$match_date), max(played$match_date),
                sum(played$match_date < HOLDOUT_START), sum(played$match_date >= HOLDOUT_START)))

# ------------------------------------------------------------------------------
# 2. Strictly < match_date Feature Engineering (Exp B + Kalman + Tempo + Pred-XI) ----
# ------------------------------------------------------------------------------
# 2a. Strictly < match_date Schedule Fatigue, Midweek Euro Cup 72h/96h & Travel
compute_expB_fatigue_and_stakes <- function(dt) {
  # Part 1: Cross-competition rest, congestion & midweek Euro Cup travel (strictly < match_date)
  tm_long <- rbindlist(list(
    dt[, .(match_id, match_date, league, team = as.character(home_team), is_home = 1L)],
    dt[, .(match_id, match_date, league, team = as.character(away_team), is_home = 0L)]
  ))
  setorder(tm_long, team, match_date, match_id)

  calc_team_sched <- function(dates, lgs, ih) {
    d <- as.integer(dates)
    is_eu <- lgs %in% EURO_CUPS
    is_eu_away <- is_eu & (ih == 0L)
    n <- length(d)
    days_rest <- rep(NA_real_, n)
    m14 <- integer(n)
    eu72 <- integer(n)
    eu96 <- integer(n)
    eu_away96 <- integer(n)

    # Strictly date-batched: only prior entries with d[j] < d[i] count!
    last_day <- NA_integer_
    for (i in seq_len(n)) {
      di <- d[i]
      # Find latest strictly prior day
      k <- i - 1L
      while (k >= 1L && d[k] >= di) k <- k - 1L
      if (k >= 1L) {
        days_rest[i] <- min(21.0, max(1.0, as.numeric(di - d[k])))
      }
      # Scan backwards up to 14 days strictly before di
      c14 <- 0L; c72 <- 0L; c96 <- 0L; c_eua <- 0L
      j <- k
      while (j >= 1L && (di - d[j]) <= 14L) {
        gap <- di - d[j]
        c14 <- c14 + 1L
        if (is_eu[j]) {
          if (gap <= 3L) c72 <- 1L
          if (gap <= 4L) c96 <- 1L
          if (gap <= 4L && is_eu_away[j]) c_eua <- 1L
        }
        j <- j - 1L
      }
      m14[i] <- c14; eu72[i] <- c72; eu96[i] <- c96; eu_away96[i] <- c_eua
    }
    list(days_rest = days_rest, m14 = as.numeric(m14),
         euro_72h = as.numeric(eu72), euro_96h = as.numeric(eu96),
         euro_away_96h = as.numeric(eu_away96))
  }

  tm_long[, c("days_rest", "m14", "euro_72h", "euro_96h", "euro_away_96h") :=
            calc_team_sched(match_date, league, is_home), by = team]
  tm_long[, short_rest := as.numeric(is.finite(days_rest) & days_rest <= 3.5)]

  fh <- tm_long[is_home == 1L, .(
    match_id,
    expB_home_days_rest = days_rest, expB_home_short_rest = short_rest,
    expB_home_m14 = m14, expB_home_euro_72h = euro_72h,
    expB_home_euro_96h = euro_96h, expB_home_euro_away_96h = euro_away_96h
  )]
  fa <- tm_long[is_home == 0L, .(
    match_id,
    expB_away_days_rest = days_rest, expB_away_short_rest = short_rest,
    expB_away_m14 = m14, expB_away_euro_72h = euro_72h,
    expB_away_euro_96h = euro_96h, expB_away_euro_away_96h = euro_away_96h
  )]
  sched <- merge(fh, fa, by = "match_id")
  sched[, `:=`(
    expB_days_rest_diff     = expB_home_days_rest - expB_away_days_rest,
    expB_sum_days_rest      = expB_home_days_rest + expB_away_days_rest,
    expB_short_rest_diff    = expB_home_short_rest - expB_away_short_rest,
    expB_sum_short_rest     = expB_home_short_rest + expB_away_short_rest,
    expB_m14_diff           = expB_home_m14 - expB_away_m14,
    expB_sum_m14            = expB_home_m14 + expB_away_m14,
    expB_euro_72h_diff      = expB_home_euro_72h - expB_away_euro_72h,
    expB_sum_euro_72h       = expB_home_euro_72h + expB_away_euro_72h,
    expB_euro_96h_diff      = expB_home_euro_96h - expB_away_euro_96h,
    expB_sum_euro_96h       = expB_home_euro_96h + expB_away_euro_96h,
    expB_euro_away_96h_diff = expB_home_euro_away_96h - expB_away_euro_away_96h,
    expB_sum_euro_away_96h  = expB_home_euro_away_96h + expB_away_euro_away_96h
  )]

  # Part 2: Strictly < match_date League-Table Stakes, Season Progress & Dead-Rubber Context
  work <- dt[, .(
    match_id = as.character(match_id), match_date, league = as.character(league),
    season = as.character(season), home_team = as.character(home_team),
    away_team = as.character(away_team), hg = as.numeric(home_goals), ag = as.numeric(away_goals)
  )]
  lg_rows <- rbindlist(list(
    work[, .(match_id, league, season, match_date, team = home_team, is_home = 1L,
             pts = fifelse(hg > ag, 3L, fifelse(hg == ag, 1L, 0L)), gd = as.integer(hg - ag))],
    work[, .(match_id, league, season, match_date, team = away_team, is_home = 0L,
             pts = fifelse(ag > hg, 3L, fifelse(hg == ag, 1L, 0L)), gd = as.integer(ag - hg))]
  ))
  setorder(lg_rows, league, season, match_date, match_id)

  # Known domestic league team counts (double round-robin = 2*(nt-1), known before kickoff)
  meta_ls <- lg_rows[!(league %in% NON_DOM), .(n_teams = uniqueN(team)), by = .(league, season)]
  meta_ls[, tot_g := fifelse(league == "SCO", 38L, 2L * (n_teams - 1L))]
  valid_ls <- meta_ls[n_teams >= 10L & tot_g >= 18L]

  st_parts <- vector("list", nrow(valid_ls))
  for (idx_ls in seq_len(nrow(valid_ls))) {
    lg <- valid_ls$league[idx_ls]; ss <- valid_ls$season[idx_ls]
    nt <- valid_ls$n_teams[idx_ls]; tot_g <- valid_ls$tot_g[idx_ls]
    s_dt <- lg_rows[league == lg & season == ss]
    if (nrow(s_dt) == 0L) next
    rel_pos <- max(nt - 3L, 1L)
    eur_pos <- min(4L, nt)
    dts <- sort(unique(s_dt$match_date))
    teams_u <- sort(unique(s_dt$team))
    cur_pts <- setNames(rep(0L, length(teams_u)), teams_u)
    cur_gd  <- setNames(rep(0L, length(teams_u)), teams_u)
    cur_gp  <- setNames(rep(0L, length(teams_u)), teams_u)

    day_out <- vector("list", length(dts))
    for (i in seq_along(dts)) {
      d <- dts[i]
      tod <- s_dt[match_date == d]
      ord <- order(-cur_pts, -cur_gd)
      p_sorted <- cur_pts[ord]
      pts_1st  <- p_sorted[1L]
      pts_eur  <- p_sorted[eur_pos]
      pts_rel  <- p_sorted[rel_pos]
      pts_drop <- p_sorted[min(rel_pos + 1L, nt)]

      tms <- unique(tod$team)
      gp_v <- cur_gp[tms]; pts_v <- cur_pts[tms]
      g_rem <- pmax(0L, tot_g - gp_v)
      frac_done <- pmin(1.0, gp_v / max(tot_g, 1L))
      max_rem <- pmax(3.0, 3.0 * g_rem)
      d_title <- pmax(0.0, pts_1st - pts_v) / max_rem
      d_eur   <- abs(pts_v - pts_eur) / max_rem
      d_rel   <- abs(pts_v - 0.5 * (pts_rel + pts_drop)) / max_rem
      min_dist <- pmin(d_title, d_eur, d_rel)
      late_w  <- pmax(0.0, (frac_done - 0.65) / 0.35)
      urgency <- late_w * exp(-2.5 * min_dist)
      is_dead <- as.numeric(frac_done >= 0.75 & min_dist >= 0.55)
      is_rel_fight <- as.numeric(frac_done >= 0.70 & d_rel <= 0.35)
      is_title <- as.numeric(frac_done >= 0.70 & (pts_1st - pts_v) <= 6L)
      is_cl    <- as.numeric(frac_done >= 0.70 & abs(pts_v - pts_eur) <= 6L)

      day_out[[i]] <- data.table(
        league = lg, season = ss, match_date = d, team = tms,
        frac_done = frac_done, late_w = late_w,
        stakes = urgency, dead = is_dead, rel_fight = is_rel_fight,
        title_race = is_title, cl_race = is_cl
      )
      # Update strictly AFTER emitting pre-match standings for date d
      for (r in seq_len(nrow(tod))) {
        tk <- tod$team[r]
        cur_pts[tk] <- cur_pts[tk] + tod$pts[r]
        cur_gd[tk]  <- cur_gd[tk]  + tod$gd[r]
        cur_gp[tk]  <- cur_gp[tk]  + 1L
      }
    }
    st_parts[[idx_ls]] <- rbindlist(day_out)
  }
  st_all <- rbindlist(st_parts)

  mk <- work[, .(match_id, league, season, match_date, home_team, away_team)]
  mk <- merge(mk, st_all[, .(league, season, match_date, home_team = team,
                             expB_home_frac = frac_done, expB_home_late = late_w,
                             expB_home_stakes = stakes, expB_home_dead = dead,
                             expB_home_rel_fight = rel_fight, expB_home_title = title_race,
                             expB_home_cl = cl_race)],
              by = c("league", "season", "match_date", "home_team"), all.x = TRUE, sort = FALSE)
  mk <- merge(mk, st_all[, .(league, season, match_date, away_team = team,
                             expB_away_frac = frac_done, expB_away_late = late_w,
                             expB_away_stakes = stakes, expB_away_dead = dead,
                             expB_away_rel_fight = rel_fight, expB_away_title = title_race,
                             expB_away_cl = cl_race)],
              by = c("league", "season", "match_date", "away_team"), all.x = TRUE, sort = FALSE)
  st_cols <- grep("^expB_", names(mk), value = TRUE)
  for (cc in st_cols) mk[is.na(get(cc)), (cc) := 0.0]

  mk[, `:=`(
    expB_season_progress_late = 0.5 * (expB_home_late + expB_away_late),
    expB_season_frac          = 0.5 * (expB_home_frac + expB_away_frac),
    expB_stakes_diff          = expB_home_stakes - expB_away_stakes,
    expB_sum_stakes           = expB_home_stakes + expB_away_stakes,
    expB_dead_diff            = expB_home_dead - expB_away_dead,
    expB_sum_dead             = expB_home_dead + expB_away_dead,
    expB_both_dead            = as.numeric(expB_home_dead > 0.5 & expB_away_dead > 0.5),
    expB_rel_fight_diff       = expB_home_rel_fight - expB_away_rel_fight,
    expB_sum_rel_fight        = expB_home_rel_fight + expB_away_rel_fight,
    expB_either_rel_fight     = as.numeric(expB_home_rel_fight > 0.5 | expB_away_rel_fight > 0.5),
    expB_title_diff           = expB_home_title - expB_away_title,
    expB_cl_diff              = expB_home_cl - expB_away_cl
  )]
  out <- merge(sched, mk[, c("match_id", grep("^expB_", names(mk), value = TRUE)), with = FALSE], by = "match_id")
  out
}

# ------------------------------------------------------------------------------
# 3. Build or Load Clean Expanding Season-by-Season Base + ExpB OOS Predictions ----
# ------------------------------------------------------------------------------
if (!file.exists(oos_cache_path) || recompute) {
  message("\n=== Step 1: Computing Strictly Date-Batched Exp B Fatigue/Stakes + Kalman + Tempo Ridge ===")
  expB_dt <- compute_expB_fatigue_and_stakes(played)
  played <- merge(played, expB_dt, by = "match_id", all.x = TRUE)
  setorder(played, match_date, match_id)

  # Ensure creative features (fin_luck / gk_luck / promoted) exist strictly causally
  if (!("fin_luck_diff" %in% names(played))) {
    played <- as.data.table(add_match_creative_features(as.data.frame(played)))
    setorder(played, match_date, match_id)
  }

  # Date-batched Online Adaptive Kalman (zero same-day leak)
  compute_kalman_datebatched <- function(dt,
                                         R_g = 0.25, R_xg = 0.09,
                                         q_day = 0.000008, q_match = 0.00008,
                                         q_season = 0.0045, q_promo = 0.015,
                                         p0 = 0.08, szn_decay = 0.06,
                                         kappa_cusum = 2.5, kappa_nis = 0.6,
                                         alpha_cusum = 0.22, alpha_nis = 0.20) {
    n <- nrow(dt)
    h_key <- fifelse(!is.na(dt$home_team_id) & nzchar(as.character(dt$home_team_id)),
                     as.character(dt$home_team_id), as.character(dt$home_team))
    a_key <- fifelse(!is.na(dt$away_team_id) & nzchar(as.character(dt$away_team_id)),
                     as.character(dt$away_team_id), as.character(dt$away_team))
    tms <- unique(c(h_key, a_key)); nt <- length(tms)
    hi <- match(h_key, tms); ai <- match(a_key, tms)
    lgs <- unique(dt$league); nl <- length(lgs); li <- match(dt$league, lgs)
    is_dom <- !(dt$league %in% NON_DOM)
    days <- as.integer(dt$match_date)
    szn  <- as.integer(dt$season_end_year)
    neut <- as.integer(fifelse(is.na(dt$is_neutral_venue), 0L, as.integer(dt$is_neutral_venue)))

    yg_h <- log1p(as.numeric(dt$home_goals)); yg_a <- log1p(as.numeric(dt$away_goals))
    yx_h <- ifelse(is.finite(dt$home_xg), log1p(pmax(0, as.numeric(dt$home_xg))), NA_real_)
    yx_a <- ifelse(is.finite(dt$away_xg), log1p(pmax(0, as.numeric(dt$away_xg))), NA_real_)
    has_xg <- is.finite(yx_h) & is.finite(yx_a)

    att_f <- numeric(nt); def_f <- numeric(nt); Pa_f <- rep(p0, nt); Pd_f <- rep(p0, nt)
    cusum_a <- numeric(nt); cusum_d <- numeric(nt)
    nis_a   <- numeric(nt); nis_d   <- numeric(nt)
    last_day <- rep(NA_integer_, nt); last_szn <- rep(NA_integer_, nt); last_dom_lg <- rep(NA_integer_, nt)

    # Causal league baselines for totals/BTTS + global baseline for 1X2
    lg_yh <- numeric(nl); lg_ya <- numeric(nl); lg_n <- numeric(nl)
    prior_yh <- log1p(1.48); prior_ya <- log1p(1.16); w0_lg <- 20.0

    o_ha <- numeric(n); o_aa <- numeric(n); o_hd <- numeric(n); o_ad <- numeric(n)
    o_yh <- numeric(n); o_ya <- numeric(n); o_unc <- numeric(n); o_surp <- numeric(n)

    u_days <- unique(days)
    idx_by_day <- split(seq_len(n), days)

    for (dk in as.character(u_days)) {
      idxs <- idx_by_day[[dk]]
      di <- days[idxs[1L]]
      for (i in idxs) {
        h <- hi[i]; a <- ai[i]; l <- li[i]; si <- szn[i]; dom_i <- is_dom[i]
        hf <- 1.0 - neut[i]
        get_p <- function(tm) {
          ld <- last_day[tm]
          at <- att_f[tm]; df <- def_f[tm]; pa <- Pa_f[tm]; pd <- Pd_f[tm]
          if (!is.na(ld)) {
            dt_d <- max(0L, min(180L, di - ld))
            new_szn <- (!is.na(last_szn[tm]) && si != last_szn[tm]) || (dt_d >= 45L)
            new_lg  <- dom_i && !is.na(last_dom_lg[tm]) && (l != last_dom_lg[tm])
            ma <- min(6.0, 1.0 + kappa_cusum * (cusum_a[tm]^2) + kappa_nis * nis_a[tm])
            md <- min(6.0, 1.0 + kappa_cusum * (cusum_d[tm]^2) + kappa_nis * nis_d[tm])
            if (new_szn) { at <- at * (1.0 - szn_decay); df <- df * (1.0 - szn_decay) }
            pa <- min(0.30, pa + (q_day * dt_d + q_match) * ma + (if (new_szn) q_season else 0.0) + (if (new_lg) q_promo else 0.0))
            pd <- min(0.30, pd + (q_day * dt_d + q_match) * md + (if (new_szn) q_season else 0.0) + (if (new_lg) q_promo else 0.0))
          }
          c(at, df, pa, pd)
        }
        ph <- get_p(h); pa <- get_p(a)
        mu_h <- (lg_yh[l] + w0_lg * prior_yh) / (lg_n[l] + w0_lg)
        mu_a <- (lg_ya[l] + w0_lg * prior_ya) / (lg_n[l] + w0_lg)
        if (hf == 0.0) { m_avg <- 0.5 * (mu_h + mu_a); mu_h <- m_avg; mu_a <- m_avg }
        o_ha[i] <- ph[1]; o_hd[i] <- ph[2]; o_aa[i] <- pa[1]; o_ad[i] <- pa[2]
        o_yh[i] <- mu_h + ph[1] - pa[2]
        o_ya[i] <- mu_a + pa[1] - ph[2]
        o_unc[i] <- sqrt(ph[3] + ph[4] + pa[3] + pa[4])
        o_surp[i] <- abs(cusum_a[h]) + abs(cusum_d[h]) + abs(cusum_a[a]) + abs(cusum_d[a])
      }
      for (i in idxs) {
        h <- hi[i]; a <- ai[i]; l <- li[i]; si <- szn[i]; dom_i <- is_dom[i]
        hf <- 1.0 - neut[i]
        for (tm in c(h, a)) {
          ld <- last_day[tm]
          if (!is.na(ld)) {
            dt_d <- max(0L, min(180L, di - ld))
            new_szn <- (!is.na(last_szn[tm]) && si != last_szn[tm]) || (dt_d >= 45L)
            new_lg  <- dom_i && !is.na(last_dom_lg[tm]) && (l != last_dom_lg[tm])
            ma <- min(6.0, 1.0 + kappa_cusum * (cusum_a[tm]^2) + kappa_nis * nis_a[tm])
            md <- min(6.0, 1.0 + kappa_cusum * (cusum_d[tm]^2) + kappa_nis * nis_d[tm])
            if (new_szn) {
              att_f[tm] <- att_f[tm] * (1.0 - szn_decay); def_f[tm] <- def_f[tm] * (1.0 - szn_decay)
              cusum_a[tm] <- cusum_a[tm] * 0.5; cusum_d[tm] <- cusum_d[tm] * 0.5
            }
            Pa_f[tm] <- min(0.30, Pa_f[tm] + (q_day * dt_d + q_match) * ma + (if (new_szn) q_season else 0.0) + (if (new_lg) q_promo else 0.0))
            Pd_f[tm] <- min(0.30, Pd_f[tm] + (q_day * dt_d + q_match) * md + (if (new_szn) q_season else 0.0) + (if (new_lg) q_promo else 0.0))
          }
        }
        mu_h <- (lg_yh[l] + w0_lg * prior_yh) / (lg_n[l] + w0_lg)
        mu_a <- (lg_ya[l] + w0_lg * prior_ya) / (lg_n[l] + w0_lg)
        if (hf == 0.0) { m_avg <- 0.5 * (mu_h + mu_a); mu_h <- m_avg; mu_a <- m_avg }
        if (has_xg[i]) {
          yf_h <- 0.72 * yx_h[i] + 0.28 * yg_h[i]; yf_a <- 0.72 * yx_a[i] + 0.28 * yg_a[i]; Rf_use <- R_xg * 1.05
        } else {
          yf_h <- yg_h[i]; yf_a <- yg_a[i]; Rf_use <- R_g
        }
        vh <- (yf_h - mu_h) - (att_f[h] - def_f[a]); Sh <- Pa_f[h] + Pd_f[a] + Rf_use
        Kah <- Pa_f[h] / Sh; Kda <- Pd_f[a] / Sh
        att_f[h] <- att_f[h] + Kah * vh; def_f[a] <- def_f[a] - Kda * vh
        Pa_f[h] <- (1.0 - Kah) * Pa_f[h]; Pd_f[a] <- (1.0 - Kda) * Pd_f[a]

        va <- (yf_a - mu_a) - (att_f[a] - def_f[h]); Sa <- Pa_f[a] + Pd_f[h] + Rf_use
        Kaa <- Pa_f[a] / Sa; Kdh <- Pd_f[h] / Sa
        att_f[a] <- att_f[a] + Kaa * va; def_f[h] <- def_f[h] - Kdh * va
        Pa_f[a] <- (1.0 - Kaa) * Pa_f[a]; Pd_f[h] <- (1.0 - Kdh) * Pd_f[h]

        zh <- max(-3.5, min(3.5, vh / sqrt(Sh))); za <- max(-3.5, min(3.5, va / sqrt(Sa)))
        cusum_a[h] <- (1 - alpha_cusum) * cusum_a[h] + alpha_cusum * zh
        cusum_d[a] <- (1 - alpha_cusum) * cusum_d[a] - alpha_cusum * zh
        cusum_a[a] <- (1 - alpha_cusum) * cusum_a[a] + alpha_cusum * za
        cusum_d[h] <- (1 - alpha_cusum) * cusum_d[h] - alpha_cusum * za
        nis_a[h] <- (1 - alpha_nis) * nis_a[h] + alpha_nis * max(0, zh^2 - 1.0)
        nis_d[a] <- (1 - alpha_nis) * nis_d[a] + alpha_nis * max(0, zh^2 - 1.0)
        nis_a[a] <- (1 - alpha_nis) * nis_a[a] + alpha_nis * max(0, za^2 - 1.0)
        nis_d[h] <- (1 - alpha_nis) * nis_d[h] + alpha_nis * max(0, za^2 - 1.0)

        if (hf == 1.0) { lg_yh[l] <- lg_yh[l] + yf_h; lg_ya[l] <- lg_ya[l] + yf_a; lg_n[l] <- lg_n[l] + 1.0 }
        last_day[h] <- di; last_day[a] <- di; last_szn[h] <- si; last_szn[a] <- si
        if (dom_i) { last_dom_lg[h] <- l; last_dom_lg[a] <- l }
      }
    }
    kal_lh <- pmin(5.0, pmax(0.15, expm1(pmax(0.05, o_yh))))
    kal_la <- pmin(5.0, pmax(0.15, expm1(pmax(0.05, o_ya))))
    dc_k <- dc_probs(kal_lh, kal_la, rho = -0.10)
    data.table(
      match_id = dt$match_id,
      home_kal_att = o_ha, home_kal_def = o_hd, away_kal_att = o_aa, away_kal_def = o_ad,
      kal_att_diff = o_ha - o_aa, kal_def_diff = o_hd - o_ad,
      kal_net_diff = (o_ha + o_hd) - (o_aa + o_ad),
      kal_lh = kal_lh, kal_la = kal_la,
      kal_tot_f = kal_lh + kal_la, kal_prod_f = kal_lh * kal_la,
      kal_min_lam = pmin(kal_lh, kal_la), kal_absd_f = abs(kal_lh - kal_la),
      kal_att_sum = o_ha + o_aa, kal_def_sum = o_hd + o_ad,
      kal_dc_o25 = dc_k$o25, kal_dc_btts = dc_k$btts,
      kal_dc_o25_lgt = lgt(dc_k$o25), kal_dc_btts_lgt = lgt(dc_k$btts),
      kal_uncert = o_unc, kal_surp_sum = o_surp
    )
  }

  kal_dt <- compute_kalman_datebatched(played)
  played <- merge(played, kal_dt, by = "match_id", all.x = TRUE)
  setorder(played, match_date, match_id)

  # Build True T-24h Lag-1 Predicted-XI across ALL played matches (strictly < match_date!)
  xi_pat <- "panna|offense|defense|spm|epr|psr|osr|dsr|rated_players|_sk_|^sk_|_gk_|_def_|_mid_|_fwd_|lineup|striker|u23"
  h_xi_all <- grep("^home_", names(played), value = TRUE)
  h_xi_all <- h_xi_all[grepl(xi_pat, h_xi_all, ignore.case = TRUE)]
  xi_stems <- sub("^home_", "", h_xi_all)
  xi_stems <- xi_stems[paste0("away_", xi_stems) %in% names(played) &
                       vapply(paste0("home_", xi_stems), function(cn) is.numeric(played[[cn]]), logical(1L))]

  h_tl <- played[, c("match_id", "match_date", "home_team", paste0("home_", xi_stems)), with = FALSE]
  setnames(h_tl, c("home_team", paste0("home_", xi_stems)), c("team", xi_stems))
  h_tl[, is_home := 1L]
  a_tl <- played[, c("match_id", "match_date", "away_team", paste0("away_", xi_stems)), with = FALSE]
  setnames(a_tl, c("away_team", paste0("away_", xi_stems)), c("team", xi_stems))
  a_tl[, is_home := 0L]
  tl_xi <- rbind(h_tl, a_tl)
  setorder(tl_xi, team, match_date, match_id)
  for (st in xi_stems) tl_xi[, (st) := shift(get(st), n = 1L, type = "lag"), by = team]

  pxi_h <- tl_xi[is_home == 1L, c("match_id", xi_stems), with = FALSE]
  setnames(pxi_h, xi_stems, paste0("pxi_home_", xi_stems))
  pxi_a <- tl_xi[is_home == 0L, c("match_id", xi_stems), with = FALSE]
  setnames(pxi_a, xi_stems, paste0("pxi_away_", xi_stems))
  pxi_dt <- merge(pxi_h, pxi_a, by = "match_id")
  for (st in xi_stems) {
    pxi_dt[, (paste0("pxi_diff_", st)) := get(paste0("pxi_home_", st)) - get(paste0("pxi_away_", st))]
    pxi_dt[, (paste0("pxi_sum_", st))  := get(paste0("pxi_home_", st)) + get(paste0("pxi_away_", st))]
    pxi_dt[, (paste0("pxi_absd_", st)) := abs(get(paste0("pxi_home_", st)) - get(paste0("pxi_away_", st)))]
  }
  played <- merge(played, pxi_dt, by = "match_id", all.x = TRUE)
  setorder(played, match_date, match_id)

  # Focus on Euro-10 club leagues (season_end_year >= 2019 for training history)
  de <- copy(played[league %in% EURO10 & season_end_year >= 2019L])
  setorder(de, match_date, match_id)

  # Symmetric features for Totals/BTTS
  h_cols <- grep("^home_", names(de), value = TRUE)
  sym_cols <- character(0)
  for (hc in h_cols) {
    ac <- sub("^home_", "away_", hc)
    if (!(ac %in% names(de))) next
    if (!is.numeric(de[[hc]]) || !is.numeric(de[[ac]])) next
    if (hc %in% c("home_goals", "home_xg", "home_team_id")) next
    if (grepl("^home_kal_", hc)) next
    stem <- sub("^home_", "", hc)
    sc <- paste0("sum_", stem); ad <- paste0("absd_", stem)
    de[, (sc) := get(hc) + get(ac)]
    de[, (ad) := abs(get(hc) - get(ac))]
    sym_cols <- c(sym_cols, sc, ad)
  }

  for (w in c("5", "10", "20")) {
    gs_h <- paste0("home_goals_scored_last_", w); gc_h <- paste0("home_goals_conceded_last_", w)
    xf_h <- paste0("home_xg_for_last_", w);       xa_h <- paste0("home_xg_against_last_", w)
    gs_a <- paste0("away_goals_scored_last_", w); gc_a <- paste0("away_goals_conceded_last_", w)
    xf_a <- paste0("away_xg_for_last_", w);       xa_a <- paste0("away_xg_against_last_", w)
    if (all(c(gs_h, gc_h, xf_h, xa_h, gs_a, gc_a, xf_a, xa_a) %in% names(de))) {
      xh_m <- 0.5 * (de[[xf_h]] + de[[xa_a]]); xa_m <- 0.5 * (de[[xf_a]] + de[[xa_h]])
      de[, (paste0("tot_fin_luck_", w))   := (get(gs_h) + get(gc_h) - get(xf_h) - get(xa_h)) + (get(gs_a) + get(gc_a) - get(xf_a) - get(xa_a))]
      de[, (paste0("tot_xg_matchup_", w)) := xh_m + xa_m]
      de[, (paste0("tot_xg_prod_", w))    := xh_m * xa_m]
      de[, (paste0("tot_xg_absd_", w))    := abs(xh_m - xa_m)]
      de[, (paste0("tot_xg_min_", w))     := pmin(xh_m, xa_m)]
      sym_cols <- c(sym_cols, paste0("tot_fin_luck_", w), paste0("tot_xg_matchup_", w),
                    paste0("tot_xg_prod_", w), paste0("tot_xg_absd_", w), paste0("tot_xg_min_", w))
    }
  }

  # Causal league priors (strictly < match_date via shift)
  de[, lg_idx := seq_len(.N), by = league]
  de[, lg_prior_o25  := (cumsum(shift(over25, 1L, fill = 0)) + 20 * 0.52) / (lg_idx - 1L + 20)]
  de[, lg_prior_tg   := (cumsum(shift(tot_goals, 1L, fill = 0)) + 20 * 2.70) / (lg_idx - 1L + 20)]
  de[, lg_prior_btts := (cumsum(shift(btts, 1L, fill = 0)) + 20 * 0.52) / (lg_idx - 1L + 20)]
  de[, lg_idx := NULL]
  de[, `:=`(
    month_num   = as.integer(format(match_date, "%m")),
    is_late_szn = as.numeric(as.integer(format(match_date, "%m")) %in% c(4L, 5L)),
    xg_tot = fifelse(is.finite(home_xg) & is.finite(away_xg), as.numeric(home_xg) + as.numeric(away_xg), tot_goals),
    xg_h_u = fifelse(is.finite(home_xg), as.numeric(home_xg), as.numeric(home_goals)),
    xg_a_u = fifelse(is.finite(away_xg), as.numeric(away_xg), as.numeric(away_goals)),
    ht_k   = paste(league, home_team, sep = "__"),
    at_k   = paste(league, away_team, sep = "__")
  )]

  # Strictly Causal Two-Horizon Tempo Ridge (35-day cadence, match_date < d0)
  solve_ridge_sparse <- function(X, y, w, lam) {
    W <- Diagonal(x = w)
    XtWX <- crossprod(X, W %*% X)
    diag(XtWX) <- diag(XtWX) + lam
    as.numeric(solve(XtWX, crossprod(X, w * y)))
  }
  cutoffs <- seq(as.Date("2021-07-01"), max(de$match_date), by = "35 days")
  r_parts <- vector("list", length(cutoffs))
  for (ci in seq_along(cutoffs)) {
    d0 <- cutoffs[ci]
    d1 <- if (ci < length(cutoffs)) cutoffs[ci + 1L] else max(de$match_date) + 1L
    sub <- de[match_date >= d0 & match_date < d1]
    if (nrow(sub) == 0L) next
    hist <- de[match_date < d0 & match_date >= d0 - 900L]
    if (nrow(hist) < 300L) next
    tms <- sort(unique(c(hist$ht_k, hist$at_k))); lgs <- sort(unique(hist$league))
    nt <- length(tms); nl <- length(lgs); n <- nrow(hist)
    hi <- match(hist$ht_k, tms); ai <- match(hist$at_k, tms); li <- match(hist$league, lgs)
    age <- pmax(0, as.numeric(d0 - hist$match_date))
    wf <- 0.5^(age / 110.0); ws <- 0.5^(age / 365.0)

    r_ad <- seq_len(2L * n)
    X_ad <- sparseMatrix(i = c(r_ad, r_ad, r_ad, seq_len(n)),
                         j = c(c(hi, ai), nt + c(ai, hi), 2L * nt + c(li, li), rep(2L * nt + nl + 1L, n)),
                         x = 1.0, dims = c(2L * n, 2L * nt + nl + 1L))
    y_ad <- log1p(c(0.80 * hist$xg_h_u + 0.20 * hist$home_goals, 0.80 * hist$xg_a_u + 0.20 * hist$away_goals))
    bf_ad <- solve_ridge_sparse(X_ad, y_ad, c(wf, wf), lam = 10.0)
    bs_ad <- solve_ridge_sparse(X_ad, y_ad, c(ws, ws), lam = 16.0)

    r_t <- seq_len(n)
    X_t <- sparseMatrix(i = c(r_t, r_t, r_t), j = c(hi, ai, nt + li), x = 1.0, dims = c(n, nt + nl))
    y_t <- log1p(0.80 * hist$xg_tot + 0.20 * hist$tot_goals)
    bf_t <- solve_ridge_sparse(X_t, y_t, wf, lam = 12.0)
    bs_t <- solve_ridge_sparse(X_t, y_t, ws, lam = 18.0)

    m_h <- match(sub$ht_k, tms); m_a <- match(sub$at_k, tms); m_l <- match(sub$league, lgs)
    g0 <- function(v, idx) ifelse(is.na(idx), 0.0, v[idx])
    lg_mu_s <- g0(bs_ad[(2L * nt + 1L):(2L * nt + nl)], m_l); h_adv_s <- bs_ad[2L * nt + nl + 1L]
    lh_s <- expm1(pmax(0.1, lg_mu_s + h_adv_s + g0(bs_ad[1:nt], m_h) + g0(bs_ad[(nt + 1L):(2L * nt)], m_a)))
    la_s <- expm1(pmax(0.1, lg_mu_s           + g0(bs_ad[1:nt], m_a) + g0(bs_ad[(nt + 1L):(2L * nt)], m_h)))
    lg_mu_f <- g0(bf_ad[(2L * nt + 1L):(2L * nt + nl)], m_l); h_adv_f <- bf_ad[2L * nt + nl + 1L]
    lh_f <- expm1(pmax(0.1, lg_mu_f + h_adv_f + g0(bf_ad[1:nt], m_h) + g0(bf_ad[(nt + 1L):(2L * nt)], m_a)))
    la_f <- expm1(pmax(0.1, lg_mu_f           + g0(bf_ad[1:nt], m_a) + g0(bf_ad[(nt + 1L):(2L * nt)], m_h)))

    dcs <- dc_probs(lh_s, la_s); dcf <- dc_probs(lh_f, la_f)
    r_parts[[ci]] <- data.table(
      match_id = sub$match_id,
      r_lh_s = lh_s, r_la_s = la_s, r_sum_s = lh_s + la_s, r_prod_s = lh_s * la_s,
      r_absd_s = abs(lh_s - la_s), r_min_lam_s = pmin(lh_s, la_s),
      r_lh_f = lh_f, r_la_f = la_f, r_sum_f = lh_f + la_f, r_min_lam_f = pmin(lh_f, la_f),
      r_tempo_f = g0(bf_t[1:nt], m_h) + g0(bf_t[1:nt], m_a),
      r_tempo_s = g0(bs_t[1:nt], m_h) + g0(bs_t[1:nt], m_a),
      r_dc_o25_s = dcs$o25, r_dc_o25_f = dcf$o25,
      r_dc_btts_s = dcs$btts, r_dc_btts_f = dcf$btts
    )
  }
  de <- merge(de, rbindlist(r_parts), by = "match_id", all.x = TRUE)
  de[, `:=`(
    r_dc_lgt      = lgt(fifelse(is.finite(r_dc_o25_s), r_dc_o25_s, lg_prior_o25)),
    r_dc_btts_lgt = lgt(fifelse(is.finite(r_dc_btts_s), r_dc_btts_s, lg_prior_btts))
  )]

  # Define clean feature groups (Base vs +ExpB, T-60m Confirmed-XI vs T-24h Lag-1 Predicted-XI)
  excl <- c("match_id", "match_date", "season", "season_end_year", "match_status",
            "home_team", "away_team", "home_team_id", "away_team_id", "league", "ht_k", "at_k",
            "home_goals", "away_goals", "home_xg", "away_xg", "tot_goals", "over25", "btts",
            "xg_tot", "xg_h_u", "xg_a_u", "outcome_label", "result", "goal_diff", "split",
            "competition", "home_npxg", "away_npxg")
  all_num <- setdiff(names(de)[vapply(de, is.numeric, logical(1L))], excl)
  all_num <- all_num[!grepl("^(actual_|post_|outcome|result|target|y_)", all_num)]

  expB_all_cols <- grep("^expB_", all_num, value = TRUE)
  expB_sym_cols <- grep("^expB_(sum_|both_|either_|season_)", expB_all_cols, value = TRUE)
  pxi_all_cols  <- grep("^pxi_", all_num, value = TRUE)
  pxi_sym_cols  <- grep("^pxi_(sum_|absd_)", all_num, value = TRUE)
  kal_all_cols  <- setdiff(names(kal_dt), "match_id")

  # --- Totals/BTTS feature sets ---
  sym_base_t60 <- unique(intersect(c(
    sym_cols,
    "r_sum_s", "r_prod_s", "r_absd_s", "r_sum_f", "r_min_lam_s", "r_min_lam_f",
    "r_tempo_f", "r_tempo_s", "r_dc_o25_s", "r_dc_o25_f", "r_dc_lgt",
    "r_dc_btts_s", "r_dc_btts_f", "r_dc_btts_lgt",
    "kal_tot_f", "kal_prod_f", "kal_min_lam", "kal_absd_f", "kal_att_sum", "kal_def_sum",
    "kal_dc_o25", "kal_dc_o25_lgt", "kal_dc_btts", "kal_dc_btts_lgt", "kal_uncert", "kal_surp_sum",
    "lg_prior_o25", "lg_prior_tg", "lg_prior_btts", "month_num", "is_late_szn"
  ), names(de)))
  sym_base_t60 <- setdiff(sym_base_t60, c(expB_all_cols, pxi_all_cols))
  sym_noxi     <- sym_base_t60[!grepl(xi_pat, sym_base_t60, ignore.case = TRUE)]
  sym_base_t24 <- unique(c(sym_noxi, pxi_sym_cols))
  sym_expB_t60 <- unique(c(sym_base_t60, expB_sym_cols))
  sym_expB_t24 <- unique(c(sym_base_t24, expB_sym_cols))

  dir_base_t60 <- setdiff(all_num, c(expB_all_cols, pxi_all_cols))
  dir_noxi     <- dir_base_t60[!grepl(xi_pat, dir_base_t60, ignore.case = TRUE)]
  dir_base_t24 <- unique(c(dir_noxi, pxi_all_cols))
  dir_expB_t60 <- unique(c(dir_base_t60, expB_all_cols))
  dir_expB_t24 <- unique(c(dir_base_t24, expB_all_cols))

  xi_sum_cols <- grep("^sum_.*(epv|xg|att|def|gk|rating|elo|squad|lineup|value|panna|psr|osr|dsr|spm)", names(de), value = TRUE, ignore.case = TRUE)
  pxi_sum_lin <- grep("^pxi_sum_.*(epv|xg|att|def|gk|rating|elo|squad|lineup|value|panna|psr|osr|dsr|spm)", names(de), value = TRUE, ignore.case = TRUE)
  lin_core <- intersect(c(
    "r_dc_btts_lgt", "r_dc_lgt", "r_sum_s", "r_sum_f", "r_prod_s", "r_absd_s", "r_min_lam_s",
    "r_tempo_f", "r_tempo_s", "lg_prior_o25", "lg_prior_btts", "lg_prior_tg",
    "tot_xg_matchup_10", "tot_xg_matchup_20", "tot_xg_min_10", "tot_xg_min_20",
    "tot_fin_luck_10", "tot_fin_luck_20", "is_late_szn",
    "kal_dc_o25_lgt", "kal_dc_btts_lgt", "kal_min_lam", "kal_tot_f", "kal_prod_f", "kal_uncert"
  ), names(de))
  lin_base_t60 <- unique(c(lin_core, xi_sum_cols[1:min(18L, length(xi_sum_cols))]))
  lin_base_t24 <- unique(c(lin_core, pxi_sum_lin[1:min(18L, length(pxi_sum_lin))]))
  lin_expB_t60 <- unique(c(lin_base_t60, expB_sym_cols))
  lin_expB_t24 <- unique(c(lin_base_t24, expB_sym_cols))

  # --- 1X2 feature sets (clean mirror-safe table for T-24h and T-60m) ---
  base_1x2_all <- setdiff(all_num, c(expB_all_cols, pxi_all_cols, grep("^(sum_|absd_|tot_xg_|tot_fin_|r_|lg_prior_)", all_num, value = TRUE)))
  # Build mirror-compatible T-24h table (renaming pxi_home_* -> home_* etc. for mirror_match_rows!)
  xi_cols_1x2 <- grep(xi_pat, base_1x2_all, value = TRUE, ignore.case = TRUE)
  team_only_1x2 <- setdiff(base_1x2_all, xi_cols_1x2)

  # Mirror-safe Exp B columns (home_*, away_*, *_diff)
  de_1x2_t60 <- copy(de)
  de_1x2_t24 <- copy(de[, c("match_id", "match_date", "league", "season", "season_end_year",
                            "home_team", "away_team", "outcome_label", "result",
                            team_only_1x2, expB_all_cols), with = FALSE])
  # Attach Lag-1 XI under canonical home_/away_/*_diff names so mirror_match_rows() works identically!
  for (st in xi_stems) {
    de_1x2_t24[, (paste0("home_", st)) := de[[paste0("pxi_home_", st)]]]
    de_1x2_t24[, (paste0("away_", st)) := de[[paste0("pxi_away_", st)]]]
    de_1x2_t24[, (paste0(st, "_diff")) := de[[paste0("pxi_diff_", st)]]]
  }
  f1x2_t60_base <- unique(intersect(base_1x2_all, names(de_1x2_t60)))
  f1x2_t24_base <- unique(intersect(c(team_only_1x2, paste0("home_", xi_stems), paste0("away_", xi_stems), paste0(xi_stems, "_diff")), names(de_1x2_t24)))
  # Exp B columns for 1X2 (rename expB_home_ -> home_expB_, expB_away_ -> away_expB_ so mirror_match_rows flips them!)
  expB_pairs <- c("days_rest", "short_rest", "m14", "euro_72h", "euro_96h", "euro_away_96h",
                  "stakes", "dead", "rel_fight", "title", "cl", "frac", "late")
  expB_1x2_cols <- character(0)
  for (ep in expB_pairs) {
    hc <- paste0("expB_home_", ep); ac <- paste0("expB_away_", ep)
    if (hc %in% names(de) && ac %in% names(de)) {
      nh <- paste0("home_eb_", ep); na <- paste0("away_eb_", ep); nd <- paste0("eb_", ep, "_diff")
      de_1x2_t60[, (nh) := de[[hc]]]; de_1x2_t60[, (na) := de[[ac]]]; de_1x2_t60[, (nd) := de[[hc]] - de[[ac]]]
      de_1x2_t24[, (nh) := de[[hc]]]; de_1x2_t24[, (na) := de[[ac]]]; de_1x2_t24[, (nd) := de[[hc]] - de[[ac]]]
      expB_1x2_cols <- c(expB_1x2_cols, nh, na, nd)
    }
  }
  de_1x2_t60[, eb_season_late := de$expB_season_progress_late]
  de_1x2_t24[, eb_season_late := de$expB_season_progress_late]
  expB_1x2_cols <- c(expB_1x2_cols, "eb_season_late")

  f1x2_t60_expB <- unique(c(f1x2_t60_base, expB_1x2_cols))
  f1x2_t24_expB <- unique(c(f1x2_t24_base, expB_1x2_cols))

  message(sprintf("Feature counts | 1X2 base(T60=%d, T24=%d) +ExpB(T60=%d, T24=%d) | Tot/BTTS sym(T60=%d, T24=%d) dir(T60=%d, T24=%d)",
                  length(f1x2_t60_base), length(f1x2_t24_base), length(f1x2_t60_expB), length(f1x2_t24_expB),
                  length(sym_base_t60), length(sym_base_t24), length(dir_base_t60), length(dir_base_t24)))

  fit_l2_logit_simple <- function(Xtr_m, y_tr, w_tr, Xte_m, lam = 30.0) {
    for (j in seq_len(ncol(Xtr_m))) {
      mv <- mean(Xtr_m[, j], na.rm = TRUE); sv <- sd(Xtr_m[, j], na.rm = TRUE)
      if (!is.finite(mv)) mv <- 0.0
      if (!is.finite(sv) || sv < 1e-6) sv <- 1.0
      Xtr_m[, j] <- (ifelse(is.finite(Xtr_m[, j]), Xtr_m[, j], mv) - mv) / sv
      Xte_m[, j] <- (ifelse(is.finite(Xte_m[, j]), Xte_m[, j], mv) - mv) / sv
    }
    X1 <- cbind(1.0, Xtr_m); X2 <- cbind(1.0, Xte_m); ws <- sum(w_tr); nr <- nrow(Xtr_m)
    obj <- function(b) {
      p <- plogis(pmin(15, pmax(-15, as.numeric(X1 %*% b))))
      -sum(w_tr * (y_tr * log(pmax(1e-7, p)) + (1 - y_tr) * log(pmax(1e-7, 1 - p)))) / ws + 0.5 * (lam / nr) * sum(b[-1]^2)
    }
    gr <- function(b) {
      p <- plogis(pmin(15, pmax(-15, as.numeric(X1 %*% b))))
      g <- as.numeric(crossprod(X1, w_tr * (p - y_tr))) / ws; g[-1] <- g[-1] + (lam / nr) * b[-1]; g
    }
    opt <- optim(rep(0, ncol(X1)), obj, gr, method = "BFGS")
    plogis(as.numeric(X2 %*% opt$par))
  }

  run_1x2_xgb <- function(tr_s, te_s, fcols, d_cut, seeds = c(42L, 101L, 777L)) {
    tr_m <- rbind(as.data.frame(tr_s), mirror_match_rows(as.data.frame(tr_s)))
    X_tr <- as.matrix(tr_m[, fcols, drop = FALSE])
    X_te <- as.matrix(as.data.frame(te_s)[, fcols, drop = FALSE])
    X_te_m <- as.matrix(mirror_match_rows(as.data.frame(te_s))[, fcols, drop = FALSE])
    age_y <- pmax(0, as.numeric(d_cut - tr_m$match_date) / 365.25)
    w_tr <- 0.5^(age_y / 4.0)
    dtr <- xgb.DMatrix(X_tr, label = tr_m$outcome_label, weight = w_tr)
    dte1 <- xgb.DMatrix(X_te); dte2 <- xgb.DMatrix(X_te_m)
    pH <- pD <- pA <- numeric(nrow(te_s))
    for (sd_i in seeds) {
      m <- xgb.train(list(objective = "multi:softprob", num_class = 3L, eval_metric = "mlogloss",
                          tree_method = "hist", max_depth = 4L, eta = 0.03, subsample = 0.8,
                          colsample_bytree = 0.7, min_child_weight = 25, lambda = 4.0, alpha = 0.5,
                          nthread = 8L, seed = sd_i), dtr, nrounds = 260L, verbose = 0L)
      p1 <- softprob_matrix(predict(m, dte1), nrow(te_s))
      p2 <- softprob_matrix(predict(m, dte2), nrow(te_s))
      pH <- pH + 0.5 * (p1[, 1] + p2[, 3]) / length(seeds)
      pD <- pD + 0.5 * (p1[, 2] + p2[, 2]) / length(seeds)
      pA <- pA + 0.5 * (p1[, 3] + p2[, 1]) / length(seeds)
    }
    list(H = pH, D = pD, A = pA)
  }

  run_tot_btts_arm <- function(tr, te, sym_c, dir_c, lin_c, w_tr, y_h_sm, y_a_sm) {
    dte_s <- xgb.DMatrix(as.matrix(te[, ..sym_c]))
    dtr_o <- xgb.DMatrix(as.matrix(tr[, ..sym_c]), label = tr$over25, weight = w_tr)
    dtr_b <- xgb.DMatrix(as.matrix(tr[, ..sym_c]), label = tr$btts,   weight = w_tr)
    p_bin_o <- numeric(nrow(te)); p_bin_b <- numeric(nrow(te))
    for (sd_i in c(42L, 101L, 777L)) {
      p_bin_o <- p_bin_o + predict(xgb.train(list(
        objective="binary:logistic", tree_method="hist", max_depth=3L, eta=0.025,
        subsample=0.75, colsample_bytree=0.60, min_child_weight=50, lambda=10.0, alpha=1.0,
        nthread=8L, seed=sd_i), dtr_o, nrounds=240L, verbose=0L), dte_s) / 3.0
      p_bin_b <- p_bin_b + predict(xgb.train(list(
        objective="binary:logistic", tree_method="hist", max_depth=3L, eta=0.025,
        subsample=0.75, colsample_bytree=0.60, min_child_weight=50, lambda=10.0, alpha=1.0,
        nthread=8L, seed=sd_i), dtr_b, nrounds=220L, verbose=0L), dte_s) / 3.0
    }
    Xtr_d <- as.matrix(tr[, ..dir_c]); dte_d <- xgb.DMatrix(as.matrix(te[, ..dir_c]))
    lh <- numeric(nrow(te)); la <- numeric(nrow(te))
    for (sd_i in c(42L, 101L)) {
      mh <- xgb.train(list(objective="count:poisson", tree_method="hist", max_depth=3L, eta=0.025,
                           subsample=0.75, colsample_bytree=0.50, min_child_weight=50, lambda=10.0, alpha=1.0,
                           nthread=8L, seed=sd_i), xgb.DMatrix(Xtr_d, label=y_h_sm, weight=w_tr), nrounds=260L, verbose=0L)
      ma <- xgb.train(list(objective="count:poisson", tree_method="hist", max_depth=3L, eta=0.025,
                           subsample=0.75, colsample_bytree=0.50, min_child_weight=50, lambda=10.0, alpha=1.0,
                           nthread=8L, seed=sd_i), xgb.DMatrix(Xtr_d, label=y_a_sm, weight=w_tr), nrounds=260L, verbose=0L)
      lh <- lh + predict(mh, dte_d) / 2.0
      la <- la + predict(ma, dte_d) / 2.0
    }
    dc <- dc_probs(lh, la, rho = -0.10)
    p_lin_o <- fit_l2_logit_simple(as.matrix(tr[, ..lin_c]), tr$over25, w_tr, as.matrix(te[, ..lin_c]), lam = 30.0)
    p_lin_b <- fit_l2_logit_simple(as.matrix(tr[, ..lin_c]), tr$btts,   w_tr, as.matrix(te[, ..lin_c]), lam = 30.0)
    list(
      o25  = plogis(0.50 * lgt(dc$o25)  + 0.30 * lgt(p_bin_o) + 0.20 * lgt(p_lin_o)),
      btts = plogis(0.50 * lgt(dc$btts) + 0.30 * lgt(p_bin_b) + 0.20 * lgt(p_lin_b)),
      lh = lh, la = la
    )
  }

  message("=== Step 2: Expanding Season-by-Season OOS Training (SEY 2022..2027) ===")
  oos_list <- list()
  for (yr in 2022:2027) {
    t_yr <- proc.time()[[3]]
    te_idx <- which(de$season_end_year == yr)
    if (length(te_idx) == 0L) next
    d_cut <- min(de$match_date[te_idx]) - 1L
    tr <- de[match_date <= d_cut]
    te <- de[te_idx]
    if (nrow(tr) < 1500L) next

    age_y <- pmax(0, as.numeric(d_cut - tr$match_date) / 365.25)
    w_tr <- 0.5^(age_y / 3.5)
    y_h_sm <- 0.65 * tr$xg_h_u + 0.35 * as.numeric(tr$home_goals)
    y_a_sm <- 0.65 * tr$xg_a_u + 0.35 * as.numeric(tr$away_goals)

    # 1X2 arms (4 arms: base T60m, base T24h, +ExpB T60m, +ExpB T24h)
    tr60 <- de_1x2_t60[match_date <= d_cut]; te60 <- de_1x2_t60[season_end_year == yr]
    tr24 <- de_1x2_t24[match_date <= d_cut]; te24 <- de_1x2_t24[season_end_year == yr]
    p1_b60 <- run_1x2_xgb(tr60, te60, f1x2_t60_base, d_cut)
    p1_b24 <- run_1x2_xgb(tr24, te24, f1x2_t24_base, d_cut)
    p1_e60 <- run_1x2_xgb(tr60, te60, f1x2_t60_expB, d_cut)
    p1_e24 <- run_1x2_xgb(tr24, te24, f1x2_t24_expB, d_cut)

    # O/U 2.5 + BTTS arms (4 arms: base T60m, base T24h, +ExpB T60m, +ExpB T24h)
    tb_b60 <- run_tot_btts_arm(tr, te, sym_base_t60, dir_base_t60, lin_base_t60, w_tr, y_h_sm, y_a_sm)
    tb_b24 <- run_tot_btts_arm(tr, te, sym_base_t24, dir_base_t24, lin_base_t24, w_tr, y_h_sm, y_a_sm)
    tb_e60 <- run_tot_btts_arm(tr, te, sym_expB_t60, dir_expB_t60, lin_expB_t60, w_tr, y_h_sm, y_a_sm)
    tb_e24 <- run_tot_btts_arm(tr, te, sym_expB_t24, dir_expB_t24, lin_expB_t24, w_tr, y_h_sm, y_a_sm)

    eb_keep <- intersect(expB_all_cols, names(te))
    out_yr <- cbind(
      te[, .(match_id, match_date, league, season, season_end_year,
             home_team, away_team, home_goals, away_goals, result, tot_goals, over25, btts)],
      te[, ..eb_keep],
      data.table(
        # 1X2
        x_b60_H = p1_b60$H, x_b60_D = p1_b60$D, x_b60_A = p1_b60$A,
        x_b24_H = p1_b24$H, x_b24_D = p1_b24$D, x_b24_A = p1_b24$A,
        x_e60_H = p1_e60$H, x_e60_D = p1_e60$D, x_e60_A = p1_e60$A,
        x_e24_H = p1_e24$H, x_e24_D = p1_e24$D, x_e24_A = p1_e24$A,
        # O/U 2.5
        o25_b60 = tb_b60$o25, o25_b24 = tb_b24$o25, o25_e60 = tb_e60$o25, o25_e24 = tb_e24$o25,
        # BTTS
        btts_b60 = tb_b60$btts, btts_b24 = tb_b24$btts, btts_e60 = tb_e60$btts, btts_e24 = tb_e24$btts
      )
    )
    oos_list[[as.character(yr)]] <- out_yr
    message(sprintf("  SEY=%d (n=%4d, %.1fs) | 1X2: b60=%.5f b24=%.5f e60=%.5f | O2.5: b60=%.5f b24=%.5f | BTTS: b60=%.5f b24=%.5f",
                    yr, nrow(te), proc.time()[[3]] - t_yr,
                    mean(ll3(te$result, p1_b60$H, p1_b60$D, p1_b60$A)),
                    mean(ll3(te$result, p1_b24$H, p1_b24$D, p1_b24$A)),
                    mean(ll3(te$result, p1_e60$H, p1_e60$D, p1_e60$A)),
                    mean(ll_bin(te$over25, tb_b60$o25)), mean(ll_bin(te$over25, tb_b24$o25)),
                    mean(ll_bin(te$btts, tb_b60$btts)),  mean(ll_bin(te$btts, tb_b24$btts))))
  }
  oos <- rbindlist(oos_list)
  saveRDS(oos, oos_cache_path)
  message(sprintf("Saved clean OOS predictions (%d rows) -> %s (%.1fs)",
                  nrow(oos), oos_cache_path, proc.time()[[3]] - t_all))
} else {
  oos <- as.data.table(readRDS(oos_cache_path))
  message(sprintf("Loaded cached clean OOS predictions (%d rows, %s to %s)",
                  nrow(oos), min(oos$match_date), max(oos$match_date)))
}

oos[, is_holdout := match_date >= HOLDOUT_START]
oos[, `:=`(
  # Confirmed-XI delta features (T-60m minus T-24h Pred-XI)
  dxi_o25  = lgt(o25_b60) - lgt(o25_b24),
  dxi_btts = lgt(btts_b60) - lgt(btts_b24),
  dxi_1x2_H = log(clip_p(x_b60_H)) - log(clip_p(x_b24_H)),
  dxi_1x2_D = log(clip_p(x_b60_D)) - log(clip_p(x_b24_D)),
  dxi_1x2_A = log(clip_p(x_b60_A)) - log(clip_p(x_b24_A))
)]
oos[, dxi_1x2_HA := (dxi_1x2_H - dxi_1x2_A)]
oos[, dxi_1x2_HD := (dxi_1x2_H - dxi_1x2_D)]
oos[, dxi_1x2_AD := (dxi_1x2_A - dxi_1x2_D)]

# ------------------------------------------------------------------------------
# 4. Attach Locally Cached SportWeather (Zero Network Calls!) ----
# ------------------------------------------------------------------------------
message("\n=== Step 3: Loading Locally Cached SportWeather Parquets (Zero Network) ===")
library(sportweather)
sw_dir <- sw_cache_dir(FALSE)
v_all <- sw_venues()

# Map cached stations to (1) Exact 15 cached football stadiums AND (2) <=25km metro-matched open clubs
wx_exact_map <- data.table(
  home_team = c("Manchester United", "Liverpool", "Arsenal", "Chelsea", "Manchester City",
                "Tottenham Hotspur", "Newcastle United", "Aston Villa", "Real Madrid",
                "Barcelona", "Bayern München", "Borussia Dortmund", "Internazionale",
                "Milan", "Juventus", "Paris Saint-Germain"),
  sw_venue  = c("Old Trafford", "Anfield", "Emirates Stadium", "Stamford Bridge", "Etihad Stadium",
                "Tottenham Hotspur Stadium", "St. James' Park", "Villa Park", "Santiago Bernabeu",
                "Camp Nou", "Allianz Arena", "Signal Iduna Park", "San Siro",
                "San Siro", "Allianz Stadium", "Parc des Princes"),
  roof_type = c("open", "open", "open", "open", "open",
                "open", "open", "open", "retractable",
                "open", "open", "open", "open",
                "open", "open", "open"),
  exact_stadium = TRUE
)

wx_metro_extra <- data.table(
  home_team = c(
    # London (<=15km of cached Emirates/Stamford Bridge/Tottenham/Oval/Lord's)
    "West Ham United", "Crystal Palace", "Fulham", "Brentford", "Queens Park Rangers",
    "Millwall", "Watford", "Charlton Athletic", "AFC Wimbledon",
    # Liverpool / Manchester (<=15km of Anfield / Old Trafford)
    "Everton", "Wigan Athletic", "Bolton Wanderers",
    # West Midlands (<=25km of Villa Park / Edgbaston)
    "Wolverhampton Wanderers", "West Bromwich Albion", "Birmingham City", "Coventry City",
    # North East (<=20km of St. James' Park / Riverside Ground)
    "Sunderland", "Middlesbrough",
    # Leeds / Nottingham / Brighton / Southampton / Cardiff (cached county cricket grounds!)
    "Leeds United", "Nottingham Forest", "Derby County", "Brighton & Hove Albion",
    "Southampton", "Cardiff City",
    # Madrid / Barcelona / Milan / Turin / Paris / Ruhr (<=20km of cached Big-5 stadiums!)
    "Atlético de Madrid", "Rayo Vallecano", "Getafe", "Leganés",
    "Espanyol", "Monza", "Torino", "Paris FC", "Bochum"
  ),
  sw_venue = c(
    "Emirates Stadium", "The Oval", "Stamford Bridge", "Stamford Bridge", "Stamford Bridge",
    "The Oval", "Lord's", "The Oval", "Stamford Bridge",
    "Anfield", "Old Trafford", "Old Trafford",
    "Villa Park", "Villa Park", "Edgbaston", "Edgbaston",
    "Riverside Ground", "Riverside Ground",
    "Headingley", "Trent Bridge", "Trent Bridge", "County Ground, Hove",
    "The Rose Bowl", "Sophia Gardens",
    "Santiago Bernabeu", "Santiago Bernabeu", "Santiago Bernabeu", "Santiago Bernabeu",
    "Camp Nou", "San Siro", "Allianz Stadium", "Parc des Princes", "Signal Iduna Park"
  ),
  roof_type = "open",
  exact_stadium = FALSE
)
wx_map <- rbind(wx_exact_map, wx_metro_extra)
wx_map <- unique(wx_map, by = "home_team")

# Load ONLY cached parquet files for needed venues
need_venues <- unique(wx_map$sw_venue)
wx_list <- list()
for (vn in need_venues) {
  vr <- v_all[venue == vn]
  if (nrow(vr) == 0L) next
  # Prefer football row if multiple sports share name (e.g. Old Trafford)
  if (nrow(vr) > 1L && any(grepl("football", vr$sport))) vr <- vr[grepl("football", sport)][1L] else vr <- vr[1L]
  key <- sprintf("archive_%.3f_%.3f_20220101_20261130.parquet", vr$lat, vr$lon)
  fp <- file.path(sw_dir, key)
  if (file.exists(fp)) {
    wt <- as.data.table(read_parquet(fp))
    wt[, `:=`(sw_venue = vn, match_date = as.Date(date))]
    wx_list[[length(wx_list) + 1L]] <- wt
  }
}
wx_raw <- rbindlist(wx_list, fill = TRUE)
rain_c <- intersect(c("rain_mm", "precipitation_sum", "rain_sum"), names(wx_raw))[1L]
wind_c <- intersect(c("wind_max_kmh", "wind_speed_10m_max"), names(wx_raw))[1L]
gust_c <- intersect(c("wind_gust_max_kmh", "wind_gusts_10m_max"), names(wx_raw))[1L]
temp_c <- intersect(c("temp_mean_c", "temperature_2m_mean", "temp_max_c"), names(wx_raw))[1L]

wx_clean <- wx_raw[, .(
  sw_venue, match_date,
  raw_rain_mm = pmax(0, as.numeric(get(rain_c))),
  raw_wind_kmh = pmax(0, as.numeric(get(wind_c))),
  raw_gust_kmh = if (!is.na(gust_c)) pmax(0, as.numeric(get(gust_c))) else pmax(0, as.numeric(get(wind_c))),
  temp_c = as.numeric(get(temp_c))
)]

oos <- merge(oos, wx_map, by = "home_team", all.x = TRUE, sort = FALSE)
oos <- merge(oos, wx_clean, by = c("sw_venue", "match_date"), all.x = TRUE, sort = FALSE)
oos[, `:=`(
  has_wx_metro = !is.na(raw_rain_mm) & !is.na(raw_wind_kmh),
  has_wx_exact = isTRUE(exact_stadium) | (!is.na(exact_stadium) & exact_stadium == TRUE & !is.na(raw_rain_mm) & !is.na(raw_wind_kmh))
)]
oos[, has_wx_exact := !is.na(exact_stadium) & exact_stadium == TRUE & has_wx_metro]
oos[, `:=`(
  rain_mm = fifelse(roof_type == "retractable", 0.0, raw_rain_mm),
  wind_kmh = fifelse(roof_type == "retractable", 0.0, raw_wind_kmh),
  gust_kmh = fifelse(roof_type == "retractable", 0.0, raw_gust_kmh)
)]
oos[, `:=`(
  log_rain = log1p(rain_mm),
  wind_ex20 = pmax(0.0, wind_kmh - 20.0),
  heavy_wind_rain = as.numeric(wind_kmh >= 30.0 | rain_mm >= 10.0),
  mod_wind_rain   = as.numeric(wind_kmh >= 25.0 | rain_mm >= 5.0)
)]
setorder(oos, match_date, match_id)
message(sprintf("Weather matched | Exact 15 stadiums: Tune=%d, Holdout=%d | Metro <=25km (%d clubs): Tune=%d, Holdout=%d",
                sum(oos$has_wx_exact & !oos$is_holdout), sum(oos$has_wx_exact & oos$is_holdout),
                uniqueN(oos[has_wx_metro == TRUE, home_team]),
                sum(oos$has_wx_metro & !oos$is_holdout), sum(oos$has_wx_metro & oos$is_holdout)))

# ------------------------------------------------------------------------------
# 5. Match All 4 Market Benchmarks (100% Settlement-Verified!) ----
# ------------------------------------------------------------------------------
message("\n=== Step 4: Matching Football-Data & Betfair Exchange (1X2, O/U 2.5, BTTS) ===")

norm_tm <- function(x) {
  s <- tolower(trimws(as.character(x)))
  s2 <- iconv(s, from = "UTF-8", to = "ASCII//TRANSLIT")
  s[!is.na(s2)] <- s2[!is.na(s2)]
  s <- gsub("[^a-z0-9 ]", " ", s)
  s <- trimws(gsub("\\s+", " ", s))
  reps <- c(
    "\\bmunchen\\b"="munich", "\\bmuenchen\\b"="munich",
    "\\bmonchengladbach\\b"="mgladbach", "\\bm gladbach\\b"="mgladbach", "\\bgladbach\\b"="mgladbach",
    "\\bborussia mgladbach\\b"="mgladbach", "\\bborussia dortmund\\b"="dortmund",
    "\\bbayer leverkusen\\b"="leverkusen", "\\beintracht frankfurt\\b"="frankfurt",
    "\\bwerder bremen\\b"="bremen", "\\bmainz 05\\b"="mainz",
    "\\bkoln\\b"="cologne", "\\bkoeln\\b"="cologne", "\\bsankt pauli\\b"="st pauli",
    "\\butd\\b"="united", "\\bsheff\\b"="sheffield", "\\bnottm\\b"="nottingham",
    "\\bman\\b"="manchester", "\\bwolves\\b"="wolverhampton", "\\bwest brom\\b"="west bromwich",
    "\\bqpr\\b"="queens park rangers", "\\bspurs\\b"="tottenham",
    "\\bforest\\b"="nottingham forest", "\\bpalace\\b"="crystal palace",
    "\\bnewcastle\\b"="newcastle united", "\\bwest ham\\b"="west ham united",
    "\\bleeds\\b"="leeds united", "\\bheart of midlothian\\b"="hearts",
    "\\bglasgow rangers\\b"="rangers", "\\bst\\b"="saint",
    "\\bpsg\\b"="paris saint germain", "\\bparis st g\\b"="paris saint germain",
    "\\bparis sg\\b"="paris saint germain", "\\bstade brestois\\b"="brest",
    "\\bstade rennais\\b"="rennes", "\\bstade de reims\\b"="reims",
    "\\bolympique lyonnais\\b"="lyon", "\\bolympique marseille\\b"="marseille",
    "\\bolympique de marseille\\b"="marseille", "\\blille osc\\b"="lille",
    "\\bfc nantes\\b"="nantes", "\\bogc nice\\b"="nice", "\\bas monaco\\b"="monaco",
    "\\batl\\b"="atletico", "\\batletico de madrid\\b"="atletico madrid",
    "\\binternazionale\\b"="inter", "\\binter milan\\b"="inter",
    "\\bac milan\\b"="milan", "\\bhellas verona\\b"="verona",
    "\\bathletic bilbao\\b"="athletic club", "\\bcelta de vigo\\b"="celta",
    "\\bcelta vigo\\b"="celta", "\\breal betis\\b"="betis", "\\brayo vallecano\\b"="vallecano",
    "\\bdep alaves\\b"="alaves", "\\bdeportivo alaves\\b"="alaves",
    "\\breal sociedad\\b"="sociedad", "\\breal valladolid\\b"="valladolid",
    "\\breal mallorca\\b"="mallorca", "\\breal oviedo\\b"="oviedo",
    "\\bpsv eindhoven\\b"="psv", "\\baz alkmaar\\b"="az", "\\bfc twente\\b"="twente",
    "\\bfc utrecht\\b"="utrecht", "\\bfc groningen\\b"="groningen",
    "\\bnec nijmegen\\b"="nec", "\\bnac breda\\b"="nac", "\\brkc waalwijk\\b"="waalwijk",
    "\\bpec zwolle\\b"="zwolle", "\\bsc heerenveen\\b"="heerenveen",
    "\\bheracles almelo\\b"="heracles", "\\bsparta rotterdam\\b"="sparta",
    "\\bfortuna sittard\\b"="sittard", "\\bajax amsterdam\\b"="ajax",
    "\\bsporting cp\\b"="sporting", "\\bsporting lisbon\\b"="sporting",
    "\\bsl benfica\\b"="benfica", "\\bfc porto\\b"="porto", "\\bsc braga\\b"="braga",
    "\\bsporting braga\\b"="braga", "\\bvitoria guimaraes\\b"="guimaraes",
    "\\bvitoria de guimaraes\\b"="guimaraes", "\\bvitoria sc\\b"="guimaraes",
    "\\bestrela da amadora\\b"="estrela", "\\bestrela amadora\\b"="estrela",
    "\\bistanbul basaksehir\\b"="basaksehir", "\\bcaykur rizespor\\b"="rizespor",
    "\\bgaziantep fk\\b"="gaziantep", "\\bfatih karagumruk\\b"="karagumruk",
    "\\b1 fc\\b"="","\\bfc\\b"="","\\bcf\\b"="","\\bsc\\b"="","\\bsv\\b"="",
    "\\bac\\b"="","\\bas\\b"="","\\bus\\b"="","\\bud\\b"="","\\bcd\\b"="","\\brc\\b"="",
    "\\bsd\\b"="","\\brcd\\b"="","\\bscf\\b"="","\\btsv\\b"="","\\bvfb\\b"="","\\bvfl\\b"="",
    "\\bssc\\b"="","\\bogc\\b"="","\\baj\\b"="","\\bosc\\b"="","\\bsco\\b"="","\\bfk\\b"="",
    "\\bsk\\b"="","\\bsl\\b"="","\\bcp\\b"="","\\bgd\\b"="",
    "\\balbion\\b"="","\\bhotspur\\b"="","\\bwanderers\\b"="","\\brovers\\b"="",
    "\\bathletic\\b"="","\\btown\\b"="","\\bcity\\b"="","\\bcalcio\\b"="",
    "\\bde\\b"="","\\bd\\b"="","\\b04\\b"="","\\b1899\\b"="","\\b1\\b"=""
  )
  for (p in names(reps)) s <- gsub(p, reps[[p]], s, perl = TRUE)
  trimws(gsub("\\s+", " ", s))
}

sim_n <- function(a, b) {
  if (!nzchar(a) || !nzchar(b)) return(0.0)
  if (a == b || grepl(a, b, fixed = TRUE) || grepl(b, a, fixed = TRUE)) return(1.0)
  ta <- unique(strsplit(a, " ", fixed = TRUE)[[1]])
  tb <- unique(strsplit(b, " ", fixed = TRUE)[[1]])
  jac <- length(intersect(ta, tb)) / max(1L, length(union(ta, tb)))
  d <- as.numeric(utils::adist(a, b)) / max(nchar(a), nchar(b))
  max(jac, 1.0 - d)
}

LG_CC <- c(ENG="GB", ENG2="GB", SCO="GB", ESP="ES", GER="DE", ITA="IT", FRA="FR", NED="NL", POR="PT", TUR="TR")
oos[, `:=`(cc = unname(LG_CC[league]), nh = norm_tm(home_team), na = norm_tm(away_team))]

# --- 5a. Football-Data (Euro-10: Pinnacle Open/Close, Bet365 Open, BFE Open/Close) ---
FD_MAP <- c(E0="ENG", E1="ENG2", SP1="ESP", D1="GER", I1="ITA", F1="FRA", N1="NED", P1="POR", SC0="SCO", T1="TUR")
fd_files <- list.files("C:/dev/local_odds_cache/football-data", pattern = "\\.csv$", recursive = TRUE, full.names = TRUE)
fd_raw <- rbindlist(lapply(fd_files, function(fp) {
  x <- tryCatch(fread(fp, fill = TRUE, showProgress = FALSE), error = function(e) NULL)
  if (is.null(x) || !all(c("Date", "HomeTeam", "AwayTeam", "FTHG", "FTAG") %in% names(x))) return(NULL)
  lg <- unname(FD_MAP[sub("_.*$", "", basename(fp))])
  if (is.na(lg)) return(NULL)
  dt_p <- suppressWarnings(as.Date(x$Date, format = "%d/%m/%Y"))
  na_i <- is.na(dt_p); if (any(na_i)) dt_p[na_i] <- suppressWarnings(as.Date(x$Date[na_i], format = "%d/%m/%y"))
  num <- function(cn) if (cn %in% names(x)) suppressWarnings(as.numeric(x[[cn]])) else rep(NA_real_, nrow(x))
  data.table(
    league = lg, fd_date = dt_p, fd_h = norm_tm(x$HomeTeam), fd_a = norm_tm(x$AwayTeam),
    fd_hg = num("FTHG"), fd_ag = num("FTAG"),
    # 1X2
    ps_oH = num("PSH"), ps_oD = num("PSD"), ps_oA = num("PSA"),
    ps_cH = num("PSCH"), ps_cD = num("PSCD"), ps_cA = num("PSCA"),
    b365_oH = num("B365H"), b365_oD = num("B365D"), b365_oA = num("B365A"),
    bfe_oH = num("BFEH"), bfe_oD = num("BFED"), bfe_oA = num("BFEA"),
    bfe_cH = num("BFECH"), bfe_cD = num("BFECD"), bfe_cA = num("BFECA"),
    # O/U 2.5
    ps_o_ov = num("P>2.5"), ps_o_un = num("P<2.5"),
    ps_c_ov = num("PC>2.5"), ps_c_un = num("PC<2.5"),
    b365_o_ov = num("B365>2.5"), b365_o_un = num("B365<2.5"),
    bfe_o_ov = num("BFE>2.5"), bfe_o_un = num("BFE<2.5"),
    bfe_c_ov = num("BFEC>2.5"), bfe_c_un = num("BFEC<2.5")
  )
}), fill = TRUE)[!is.na(fd_date) & is.finite(fd_hg) & is.finite(fd_ag)]

fd_cands <- rbindlist(lapply(-1:1, function(sh) {
  merge(oos[, .(match_id, league, match_date, home_goals, away_goals, nh, na)],
        copy(fd_raw)[, match_date := fd_date + sh], by = c("league", "match_date"), allow.cartesian = TRUE)
}))
fd_cands <- fd_cands[home_goals == fd_hg & away_goals == fd_ag]
uph <- unique(fd_cands[, .(nh, fd_h)]); uph[, sh := mapply(sim_n, nh, fd_h)]
upa <- unique(fd_cands[, .(na, fd_a)]); upa[, sa := mapply(sim_n, na, fd_a)]
fd_cands <- merge(fd_cands, uph, by = c("nh", "fd_h"))
fd_cands <- merge(fd_cands, upa, by = c("na", "fd_a"))
fd_cands[, `:=`(min_sim = pmin(sh, sa), mean_sim = 0.5 * (sh + sa), dgap = abs(as.integer(match_date - fd_date)))]
fd_m <- fd_cands[min_sim >= 0.45 & mean_sim >= 0.60]
setorder(fd_m, -mean_sim, dgap)
fd_m <- unique(fd_m, by = "match_id")

# Normalize fair probabilities
norm3 <- function(oH, oD, oA) {
  ok <- is.finite(oH) & is.finite(oD) & is.finite(oA) & oH > 1.01 & oD > 1.01 & oA > 1.01
  s <- ifelse(ok, 1/oH + 1/oD + 1/oA, NA_real_)
  list(H = ifelse(ok, (1/oH)/s, NA_real_), D = ifelse(ok, (1/oD)/s, NA_real_), A = ifelse(ok, (1/oA)/s, NA_real_))
}
norm2 <- function(o1, o0) {
  ok <- is.finite(o1) & is.finite(o0) & o1 > 1.01 & o0 > 1.01
  ifelse(ok, (1/o1) / (1/o1 + 1/o0), NA_real_)
}

p_pso <- norm3(fd_m$ps_oH, fd_m$ps_oD, fd_m$ps_oA)
p_psc <- norm3(fd_m$ps_cH, fd_m$ps_cD, fd_m$ps_cA)
p_b3o <- norm3(fd_m$b365_oH, fd_m$b365_oD, fd_m$b365_oA)
p_bfo <- norm3(fd_m$bfe_oH, fd_m$bfe_oD, fd_m$bfe_oA)
p_bfc <- norm3(fd_m$bfe_cH, fd_m$bfe_cD, fd_m$bfe_cA)

fd_m[, `:=`(
  p_ps_oH = p_pso$H, p_ps_oD = p_pso$D, p_ps_oA = p_pso$A,
  p_ps_cH = p_psc$H, p_ps_cD = p_psc$D, p_ps_cA = p_psc$A,
  p_b3_oH = p_b3o$H, p_b3_oD = p_b3o$D, p_b3_oA = p_b3o$A,
  p_bfe_oH = p_bfo$H, p_bfe_oD = p_bfo$D, p_bfe_oA = p_bfo$A,
  p_bfe_cH = p_bfc$H, p_bfe_cD = p_bfc$D, p_bfe_cA = p_bfc$A,
  p_ps_o_o25 = norm2(ps_o_ov, ps_o_un), p_ps_c_o25 = norm2(ps_c_ov, ps_c_un),
  p_b3_o_o25 = norm2(b365_o_ov, b365_o_un),
  p_bfe_o_o25 = norm2(bfe_o_ov, bfe_o_un), p_bfe_c_o25 = norm2(bfe_c_ov, bfe_c_un)
)]
fd_keep <- c("match_id", grep("^(ps_|b365_|bfe_|p_ps_|p_b3_|p_bfe_)", names(fd_m), value = TRUE))
oos <- merge(oos, fd_m[, ..fd_keep], by = "match_id", all.x = TRUE, sort = FALSE)
message(sprintf("Football-Data matched: Tune=%d | Holdout=%d (PS_close=%d, B365_open=%d, BFE_close=%d)",
                sum(!is.na(oos$p_b3_oH) & !oos$is_holdout), sum(!is.na(oos$p_b3_oH) & oos$is_holdout),
                sum(!is.na(oos$p_ps_cH) & oos$is_holdout), sum(!is.na(oos$p_b3_oH) & oos$is_holdout),
                sum(!is.na(oos$p_bfe_cH) & oos$is_holdout)))

# --- 5b. Betfair Big-5 1X2 Closing + Opening (betfair_soccer_big5_closing.parquet) ---
bf1_raw <- as.data.table(read_parquet("C:/dev/local_odds_cache/betfair/betfair_soccer_big5_closing.parquet"))
bf1_raw <- bf1_raw[market_type == "MATCH_ODDS" & is.finite(closing_ltp) & closing_ltp > 1.01]
bf1_raw[, bf_date := as.Date(substr(as.character(market_time), 1L, 10L))]
bf1_raw <- bf1_raw[!is.na(bf_date) & bf_date >= as.Date("2021-07-01") & bf_date <= as.Date("2026-10-01")]
m_ok <- bf1_raw[, .(nr = .N, nw = sum(status == "WINNER", na.rm = TRUE),
                    nd = sum(tolower(trimws(runner_name)) %in% c("the draw", "draw"))), by = market_id][nr == 3L & nw == 1L & nd == 1L]
bf1_raw <- bf1_raw[market_id %in% m_ok$market_id]
bf1_raw[, is_draw := tolower(trimws(runner_name)) %in% c("the draw", "draw")]
ev1 <- tstrsplit(as.character(bf1_raw$event_name), " v ", fixed = TRUE)
bf1_raw[, `:=`(ev_home = trimws(ev1[[1]]), ev_away = trimws(ev1[[2]]))]
bf1_raw <- bf1_raw[!is.na(ev_home) & !is.na(ev_away)]
bf1_raw[, side := fifelse(is_draw, "D",
                  fifelse(tolower(trimws(runner_name)) == tolower(ev_home), "H",
                  fifelse(tolower(trimws(runner_name)) == tolower(ev_away), "A", NA_character_)))]
s_ok <- bf1_raw[!is.na(side), .(ns = uniqueN(side)), by = market_id][ns == 3L]
bf1_raw <- bf1_raw[market_id %in% s_ok$market_id]
bf1_w <- dcast(bf1_raw, market_id + bf_date + country_code + ev_home + ev_away + overround ~ side,
               value.var = c("closing_ltp", "closing_fair_p", "opening_ltp", "n_updates"), fun.aggregate = function(x) x[1L])
bf1_w <- merge(bf1_w, bf1_raw[status == "WINNER", .(market_id, bf_res = side)], by = "market_id")
bf1_w[, `:=`(
  bf_tot_upd = n_updates_H + n_updates_D + n_updates_A,
  bh = norm_tm(ev_home), ba = norm_tm(ev_away),
  bf_open_ov = fifelse(is.finite(opening_ltp_H) & is.finite(opening_ltp_D) & is.finite(opening_ltp_A) &
                       opening_ltp_H > 1.01 & opening_ltp_D > 1.01 & opening_ltp_A > 1.01,
                       1/opening_ltp_H + 1/opening_ltp_D + 1/opening_ltp_A, NA_real_)
)]
bf1_w <- bf1_w[is.finite(closing_fair_p_H) & overround >= 0.96 & overround <= 1.12]
bf1_w[, `:=`(
  bf_oH = fifelse(is.finite(bf_open_ov) & bf_open_ov >= 0.95 & bf_open_ov <= 1.15, (1/opening_ltp_H)/bf_open_ov, NA_real_),
  bf_oD = fifelse(is.finite(bf_open_ov) & bf_open_ov >= 0.95 & bf_open_ov <= 1.15, (1/opening_ltp_D)/bf_open_ov, NA_real_),
  bf_oA = fifelse(is.finite(bf_open_ov) & bf_open_ov >= 0.95 & bf_open_ov <= 1.15, (1/opening_ltp_A)/bf_open_ov, NA_real_)
)]

c1 <- rbindlist(lapply(-1:1, function(sh) {
  merge(oos[league %in% c("ENG","ENG2","SCO","ESP","GER","ITA","FRA"), .(match_id, match_date, cc, nh, na, result)],
        copy(bf1_w)[, match_date := bf_date + sh], by.x = c("cc", "match_date"), by.y = c("country_code", "match_date"),
        allow.cartesian = TRUE)
}))
c1 <- c1[result == bf_res]
uph1 <- unique(c1[, .(nh, bh)]); uph1[, sh := mapply(sim_n, nh, bh)]
upa1 <- unique(c1[, .(na, ba)]); upa1[, sa := mapply(sim_n, na, ba)]
c1 <- merge(c1, uph1, by = c("nh", "bh"))
c1 <- merge(c1, upa1, by = c("na", "ba"))
c1[, `:=`(min_sim = pmin(sh, sa), mean_sim = 0.5 * (sh + sa), dgap = abs(as.integer(match_date - bf_date)))]
c1 <- c1[min_sim >= 0.45 & mean_sim >= 0.60]
setorder(c1, -mean_sim, dgap, -bf_tot_upd)
c1 <- unique(c1, by = "match_id"); c1 <- unique(c1, by = "market_id")

bf1_join <- c1[, .(
  match_id,
  bf_cH = closing_fair_p_H, bf_cD = closing_fair_p_D, bf_cA = closing_fair_p_A,
  bf_cod_H = closing_ltp_H, bf_cod_D = closing_ltp_D, bf_cod_A = closing_ltp_A,
  bf_oH, bf_oD, bf_oA,
  bf_ood_H = opening_ltp_H, bf_ood_D = opening_ltp_D, bf_ood_A = opening_ltp_A
)]
oos <- merge(oos, bf1_join, by = "match_id", all.x = TRUE, sort = FALSE)
message(sprintf("Betfair Big-5 1X2 matched: Tune=%d | Holdout=%d (Open valid Holdout=%d)",
                sum(!is.na(oos$bf_cH) & !oos$is_holdout), sum(!is.na(oos$bf_cH) & oos$is_holdout),
                sum(!is.na(oos$bf_oH) & oos$is_holdout)))

# --- 5c. Betfair Big-5 O/U 2.5 Closing + Opening (betfair_soccer_big5_derivs_closing.parquet) ---
bfd_raw <- as.data.table(read_parquet("C:/dev/local_odds_cache/betfair/betfair_soccer_big5_derivs_closing.parquet"))
bfd_raw <- bfd_raw[market_type == "OVER_UNDER_25" & is.finite(closing_ltp) & closing_ltp > 1.01]
bfd_raw[, bf_date := as.Date(substr(as.character(market_time), 1L, 10L))]
bfd_raw <- bfd_raw[!is.na(bf_date) & bf_date >= as.Date("2024-07-01") & bf_date <= as.Date("2026-10-01")]
bfd_raw[, side := fifelse(grepl("^over", tolower(trimws(runner_name))), "OV",
                  fifelse(grepl("^under", tolower(trimws(runner_name))), "UN", NA_character_))]
m_ok2 <- bfd_raw[!is.na(side), .(nr = .N, nw = sum(status == "WINNER", na.rm = TRUE), ns = uniqueN(side)),
                 by = market_id][nr == 2L & nw == 1L & ns == 2L]
bfd_raw <- bfd_raw[market_id %in% m_ok2$market_id]
ev2 <- tstrsplit(as.character(bfd_raw$event_name), " v ", fixed = TRUE)
bfd_raw[, `:=`(ev_home = trimws(ev2[[1]]), ev_away = trimws(ev2[[2]]))]
bfd_raw <- bfd_raw[!is.na(ev_home) & !is.na(ev_away)]
bfd_w <- dcast(bfd_raw, market_id + bf_date + country_code + ev_home + ev_away + overround ~ side,
               value.var = c("closing_ltp", "closing_fair_p", "opening_ltp", "n_updates"), fun.aggregate = function(x) x[1L])
bfd_w <- merge(bfd_w, bfd_raw[status == "WINNER", .(market_id, bf_o25 = as.integer(side == "OV"))], by = "market_id")
bfd_w[, `:=`(
  bf_tot_upd = n_updates_OV + n_updates_UN,
  bh = norm_tm(ev_home), ba = norm_tm(ev_away),
  open_ov = fifelse(is.finite(opening_ltp_OV) & is.finite(opening_ltp_UN) & opening_ltp_OV > 1.01 & opening_ltp_UN > 1.01,
                    1/opening_ltp_OV + 1/opening_ltp_UN, NA_real_)
)]
bfd_w <- bfd_w[is.finite(closing_fair_p_OV) & overround >= 0.96 & overround <= 1.12]
bfd_w[, bf_o_o25 := fifelse(is.finite(open_ov) & open_ov >= 0.95 & open_ov <= 1.15, (1/opening_ltp_OV)/open_ov, NA_real_)]

c2 <- rbindlist(lapply(-1:1, function(sh) {
  merge(oos[league %in% c("ENG","ENG2","SCO","ESP","GER","ITA","FRA"), .(match_id, match_date, cc, nh, na, over25)],
        copy(bfd_w)[, match_date := bf_date + sh], by.x = c("cc", "match_date"), by.y = c("country_code", "match_date"),
        allow.cartesian = TRUE)
}))
c2 <- c2[over25 == bf_o25]
uph2 <- unique(c2[, .(nh, bh)]); uph2[, sh := mapply(sim_n, nh, bh)]
upa2 <- unique(c2[, .(na, ba)]); upa2[, sa := mapply(sim_n, na, ba)]
c2 <- merge(c2, uph2, by = c("nh", "bh"))
c2 <- merge(c2, upa2, by = c("na", "ba"))
c2[, `:=`(min_sim = pmin(sh, sa), mean_sim = 0.5 * (sh + sa), dgap = abs(as.integer(match_date - bf_date)))]
c2 <- c2[min_sim >= 0.45 & mean_sim >= 0.60]
setorder(c2, -mean_sim, dgap, -bf_tot_upd)
c2 <- unique(c2, by = "match_id"); c2 <- unique(c2, by = "market_id")

bfd_join <- c2[, .(
  match_id,
  bf_c_o25 = closing_fair_p_OV, bf_cod_ov = closing_ltp_OV, bf_cod_un = closing_ltp_UN,
  bf_o_o25, bf_ood_ov = opening_ltp_OV, bf_ood_un = opening_ltp_UN
)]
oos <- merge(oos, bfd_join, by = "match_id", all.x = TRUE, sort = FALSE)
message(sprintf("Betfair Big-5 O/U 2.5 matched: Tune=%d | Holdout=%d (Open valid Holdout=%d)",
                sum(!is.na(oos$bf_c_o25) & !oos$is_holdout), sum(!is.na(oos$bf_c_o25) & oos$is_holdout),
                sum(!is.na(oos$bf_o_o25) & oos$is_holdout)))

# --- 5d. Betfair Euro-10 BTTS Closing + Opening (soccer_btts_parsed.parquet) ---
bfb <- as.data.table(read_parquet("C:/dev/local_odds_cache/betfair/soccer_btts_parsed.parquet"))
bfb[, bf_date := as.Date(bf_date)]
bfb <- bfb[!is.na(bf_date) & !is.na(won) & won %in% c(0, 1)]
bfb[, bf_y := as.integer(won)]
evb <- tstrsplit(as.character(bfb$event_name), " v ", fixed = TRUE)
bfb[, `:=`(ev_home = trimws(evb[[1]]), ev_away = trimws(evb[[2]]))]
bfb <- bfb[!is.na(ev_home) & !is.na(ev_away)]
bfb[, `:=`(cc = country_code, bh = norm_tm(ev_home), ba = norm_tm(ev_away))]

cb <- rbindlist(lapply(-1:1, function(sh) {
  merge(oos[, .(match_id, match_date, cc, nh, na, btts)],
        copy(bfb)[, match_date := bf_date + sh], by = c("cc", "match_date"), allow.cartesian = TRUE)
}))
cb <- cb[btts == bf_y]
uphb <- unique(cb[, .(nh, bh)]); uphb[, sh := mapply(sim_n, nh, bh)]
upab <- unique(cb[, .(na, ba)]); upab[, sa := mapply(sim_n, na, ba)]
cb <- merge(cb, uphb, by = c("nh", "bh"))
cb <- merge(cb, upab, by = c("na", "ba"))
cb[, `:=`(min_sim = pmin(sh, sa), mean_sim = 0.5 * (sh + sa), dgap = abs(as.integer(match_date - bf_date)))]
cb <- cb[min_sim >= 0.45 & mean_sim >= 0.60]
setorder(cb, -mean_sim, dgap, -n_pre_updates)
cb <- unique(cb, by = "match_id"); cb <- unique(cb, by = "market_id")

bfb_join <- cb[, .(
  match_id,
  bf_btts_c_ok = closing_bal_ok, bf_c_btts = fifelse(closing_bal_ok == TRUE, closing_fair_p_yes, NA_real_),
  bf_cod_btts_y = closing_ltp_yes, bf_cod_btts_n = closing_ltp_no,
  bf_btts_o_ok = open_bal_ok, bf_o_btts = fifelse(open_bal_ok == TRUE, open_bal_fair_p_yes, NA_real_),
  bf_ood_btts_y = open_bal_ltp_yes, bf_ood_btts_n = open_bal_ltp_no
)]
oos <- merge(oos, bfb_join, by = "match_id", all.x = TRUE, sort = FALSE)
setorder(oos, match_date, match_id)
message(sprintf("Betfair Euro-10 BTTS matched: Close(Tune=%d, Holdout=%d) | Open(Tune=%d, Holdout=%d)",
                sum(!is.na(oos$bf_c_btts) & !oos$is_holdout), sum(!is.na(oos$bf_c_btts) & oos$is_holdout),
                sum(!is.na(oos$bf_o_btts) & !oos$is_holdout), sum(!is.na(oos$bf_o_btts) & oos$is_holdout)))

# Split into strictly separated Tune and Untouched Holdout tables
TUNE <- oos[is_holdout == FALSE]
HOLD <- oos[is_holdout == TRUE]
cat(sprintf("\n==========================================================================================\n"))
cat(sprintf("STRICT SPLIT SUMMARY: TUNE (< %s, n=%d) | UNTOUCHED HOLDOUT (>= %s, n=%d, %s..%s)\n",
            HOLDOUT_START, nrow(TUNE), HOLDOUT_START, nrow(HOLD), min(HOLD$match_date), max(HOLD$match_date)))
cat(sprintf("==========================================================================================\n"))

# Collect structured results for clean JSON dump
ALL_RES <- list()
record_res <- function(exp_key, arm_key, r) {
  ALL_RES[[paste0(exp_key, "__", arm_key)]] <<- r
}

# ==============================================================================
# PART 0: CLEAN R005/R017 BASELINE & CONFIRMED-XI vs PREDICTED-XI AUDIT (HOLDOUT)
# ==============================================================================
cat("\n##########################################################################################\n")
cat("# PART 0: CLEAN R005/R017 AS-OF BASELINE & T-60m CONFIRMED-XI vs T-24h PRED-XI LIFT\n")
cat("##########################################################################################\n")

# 0a. 1X2 Holdout vs Betfair Close, Pinnacle Close, Bet365 Open, Pinnacle Open
cat("\n--- [1X2] Untouched Holdout (>= 2025-07-01) ---\n")
for (mkt in list(
  list("Betfair Big-5 Close (2% comm)", "bf_cH", "bf_cD", "bf_cA", "bf_cod_H", "bf_cod_D", "bf_cod_A", 0.02, FALSE),
  list("FD Betfair Close Euro-10 (2%)", "p_bfe_cH", "p_bfe_cD", "p_bfe_cA", "bfe_cH", "bfe_cD", "bfe_cA", 0.02, FALSE),
  list("Pinnacle Close Euro-10 (0%)",   "p_ps_cH", "p_ps_cD", "p_ps_cA", "ps_cH", "ps_cD", "ps_cA", 0.00, FALSE),
  list("Bet365 Open Euro-10 (0%)",      "p_b3_oH", "p_b3_oD", "p_b3_oA", "b365_oH", "b365_oD", "b365_oA", 0.00, TRUE),
  list("Pinnacle Open Euro-10 (0%)",    "p_ps_oH", "p_ps_oD", "p_ps_oA", "ps_oH", "ps_oD", "ps_oA", 0.00, TRUE),
  list("FD Betfair Open Euro-10 (2%)",  "p_bfe_oH", "p_bfe_oD", "p_bfe_oA", "bfe_oH", "bfe_oD", "bfe_oA", 0.02, TRUE)
)) {
  sub <- HOLD[is.finite(get(mkt[[2]])) & is.finite(get(mkt[[3]])) & is.finite(get(mkt[[4]]))]
  cat(sprintf("\n  Market: %s (n=%d)\n", mkt[[1]], nrow(sub)))
  r24 <- eval_1x2_arm(sub$result, sub$x_b24_H, sub$x_b24_D, sub$x_b24_A,
                      sub[[mkt[[2]]]], sub[[mkt[[3]]]], sub[[mkt[[4]]]],
                      sub[[mkt[[5]]]], sub[[mkt[[6]]]], sub[[mkt[[7]]]], comm = mkt[[8]])
  cat(fmt_arm_line("Base T-24h Lag-1 Pred-XI", r24), "\n")
  record_res("P0_1x2", paste0(mkt[[1]], "_T24h"), r24)
  if (!isTRUE(mkt[[9]])) {
    r60 <- eval_1x2_arm(sub$result, sub$x_b60_H, sub$x_b60_D, sub$x_b60_A,
                        sub[[mkt[[2]]]], sub[[mkt[[3]]]], sub[[mkt[[4]]]],
                        sub[[mkt[[5]]]], sub[[mkt[[6]]]], sub[[mkt[[7]]]], comm = mkt[[8]])
    cat(fmt_arm_line("Base T-60m Confirmed-XI", r60), "\n")
    record_res("P0_1x2", paste0(mkt[[1]], "_T60m"), r60)
    # Paired T-60m vs T-24h directly!
    r_xi <- eval_1x2_arm(sub$result, sub$x_b60_H, sub$x_b60_D, sub$x_b60_A,
                         sub$x_b24_H, sub$x_b24_D, sub$x_b24_A)
    cat(fmt_arm_line("Paired Lift (T-60m minus T-24h)", r_xi), "\n")
    record_res("P0_1x2", paste0(mkt[[1]], "_XILift"), r_xi)
  }
}

# 0b. O/U 2.5 Holdout vs Betfair Close, Pinnacle Close, Bet365 Open, Pinnacle Open
cat("\n--- [O/U 2.5 Goals] Untouched Holdout (>= 2025-07-01) ---\n")
for (mkt in list(
  list("Betfair Big-5 Close (2% comm)", "bf_c_o25", "bf_cod_ov", "bf_cod_un", 0.02, FALSE),
  list("FD Betfair Close Euro-10 (2%)", "p_bfe_c_o25", "bfe_c_ov", "bfe_c_un", 0.02, FALSE),
  list("Pinnacle Close Euro-10 (0%)",   "p_ps_c_o25", "ps_c_ov", "ps_c_un", 0.00, FALSE),
  list("Bet365 Open Euro-10 (0%)",      "p_b3_o_o25", "b365_o_ov", "b365_o_un", 0.00, TRUE),
  list("Pinnacle Open Euro-10 (0%)",    "p_ps_o_o25", "ps_o_ov", "ps_o_un", 0.00, TRUE),
  list("FD Betfair Open Euro-10 (2%)",  "p_bfe_o_o25", "bfe_o_ov", "bfe_o_un", 0.02, TRUE)
)) {
  sub <- HOLD[is.finite(get(mkt[[2]]))]
  cat(sprintf("\n  Market: %s (n=%d)\n", mkt[[1]], nrow(sub)))
  r24 <- eval_bin_arm(sub$over25, sub$o25_b24, sub[[mkt[[2]]]], sub[[mkt[[3]]]], sub[[mkt[[4]]]], comm = mkt[[5]])
  cat(fmt_arm_line("Base T-24h Lag-1 Pred-XI", r24), "\n")
  record_res("P0_ou25", paste0(mkt[[1]], "_T24h"), r24)
  if (!isTRUE(mkt[[6]])) {
    r60 <- eval_bin_arm(sub$over25, sub$o25_b60, sub[[mkt[[2]]]], sub[[mkt[[3]]]], sub[[mkt[[4]]]], comm = mkt[[5]])
    cat(fmt_arm_line("Base T-60m Confirmed-XI", r60), "\n")
    record_res("P0_ou25", paste0(mkt[[1]], "_T60m"), r60)
    r_xi <- eval_bin_arm(sub$over25, sub$o25_b60, sub$o25_b24)
    cat(fmt_arm_line("Paired Lift (T-60m minus T-24h)", r_xi), "\n")
    record_res("P0_ou25", paste0(mkt[[1]], "_XILift"), r_xi)
  }
}

# 0c. BTTS Holdout vs Betfair Close & Betfair Open
cat("\n--- [BTTS] Untouched Holdout (>= 2025-07-01) ---\n")
for (mkt in list(
  list("Betfair Euro-10 Close (2%)", "bf_c_btts", "bf_cod_btts_y", "bf_cod_btts_n", 0.02, FALSE),
  list("Betfair Euro-10 Open (2%)",  "bf_o_btts", "bf_ood_btts_y", "bf_ood_btts_n", 0.02, TRUE)
)) {
  sub <- HOLD[is.finite(get(mkt[[2]]))]
  cat(sprintf("\n  Market: %s (n=%d)\n", mkt[[1]], nrow(sub)))
  r24 <- eval_bin_arm(sub$btts, sub$btts_b24, sub[[mkt[[2]]]], sub[[mkt[[3]]]], sub[[mkt[[4]]]], comm = mkt[[5]])
  cat(fmt_arm_line("Base T-24h Lag-1 Pred-XI", r24), "\n")
  record_res("P0_btts", paste0(mkt[[1]], "_T24h"), r24)
  if (!isTRUE(mkt[[6]])) {
    r60 <- eval_bin_arm(sub$btts, sub$btts_b60, sub[[mkt[[2]]]], sub[[mkt[[3]]]], sub[[mkt[[4]]]], comm = mkt[[5]])
    cat(fmt_arm_line("Base T-60m Confirmed-XI", r60), "\n")
    record_res("P0_btts", paste0(mkt[[1]], "_T60m"), r60)
    r_xi <- eval_bin_arm(sub$btts, sub$btts_b60, sub$btts_b24)
    cat(fmt_arm_line("Paired Lift (T-60m minus T-24h)", r_xi), "\n")
    record_res("P0_btts", paste0(mkt[[1]], "_XILift"), r_xi)
  }
}

# Full-Euro10 Pure Outcome Confirmed-XI Lift (Tune vs Holdout)
cat("\n--- [Full Euro-10 Confirmed-XI vs Pred-XI Lift: Clean R005/R017 As-Of] ---\n")
for (sp_nm in c("Tune (<2025-07-01)", "Holdout (>=2025-07-01)")) {
  dt_s <- if (sp_nm == "Tune (<2025-07-01)") TUNE else HOLD
  r1 <- eval_1x2_arm(dt_s$result, dt_s$x_b60_H, dt_s$x_b60_D, dt_s$x_b60_A, dt_s$x_b24_H, dt_s$x_b24_D, dt_s$x_b24_A)
  ro <- eval_bin_arm(dt_s$over25, dt_s$o25_b60, dt_s$o25_b24)
  rb <- eval_bin_arm(dt_s$btts,   dt_s$btts_b60, dt_s$btts_b24)
  cat(sprintf("  %-22s (n=%5d) | 1X2 dLL=%+.5f (p=%.4f) | O2.5 dLL=%+.5f (p=%.4f) | BTTS dLL=%+.5f (p=%.4f)\n",
              sp_nm, nrow(dt_s), r1$delta_ll, r1$p_boot, ro$delta_ll, ro$p_boot, rb$delta_ll, rb$p_boot))
}

# ==============================================================================
# EXPERIMENT A: PRE-MATCH WEATHER (sportweather) ON O/U 2.5 GOALS & BTTS
# ==============================================================================
cat("\n##########################################################################################\n")
cat("# EXPERIMENT A: PRE-MATCH WEATHER (wind_kmh, rain_mm, temp_c, heavy_wind_rain)\n")
cat("# Tuned STRICTLY on Tune (< 2025-07-01) -> Evaluated ONE-SHOT on Holdout (>= 2025-07-01)\n")
cat("##########################################################################################\n")

wx_feats <- c("log_rain", "wind_ex20", "heavy_wind_rain", "temp_c")

run_expA_suite <- function(scope_lbl, flag_col) {
  tr_w <- TUNE[get(flag_col) == TRUE]
  ho_w <- HOLD[get(flag_col) == TRUE]
  cat(sprintf("\n================ WEATHER SCOPE: %s (Tune n=%d | Holdout n=%d) ================\n",
              scope_lbl, nrow(tr_w), nrow(ho_w)))

  # Diagnostic regime table on Tune vs Holdout
  for (sp in list(list("TUNE (<2025-07-01)", tr_w), list("HOLDOUT (>=2025-07-01)", ho_w))) {
    dw <- sp[[2]]
    cat(sprintf("  [%s] Raw scoring by weather regime:\n", sp[[1]]))
    print(dw[, .(
      n = .N, avg_goals = round(mean(tot_goals), 3),
      o25_act = round(mean(over25), 3), o25_mod = round(mean(o25_b60), 3),
      btts_act = round(mean(btts), 3),  btts_mod = round(mean(btts_b60), 3)
    ), by = .(regime = fifelse(heavy_wind_rain > 0.5, "Heavy(W>=30|R>=10)",
                      fifelse(mod_wind_rain > 0.5, "Mod(W>=25|R>=5)", "Calm/Dry")))])
  }

  # A1: Weather added on top of Panna Base Model (O/U 2.5 & BTTS, T-60m and T-24h)
  for (tgt in list(
    list("O/U 2.5", "over25", "o25_b60", "o25_b24",
         list(list("Pinnacle Close", "p_ps_c_o25", "ps_c_ov", "ps_c_un", 0.00, FALSE),
              list("FD Betfair Close", "p_bfe_c_o25", "bfe_c_ov", "bfe_c_un", 0.02, FALSE),
              list("Betfair Big-5 Close", "bf_c_o25", "bf_cod_ov", "bf_cod_un", 0.02, FALSE),
              list("Bet365 Open", "p_b3_o_o25", "b365_o_ov", "b365_o_un", 0.00, TRUE),
              list("Pinnacle Open", "p_ps_o_o25", "ps_o_ov", "ps_o_un", 0.00, TRUE))),
    list("BTTS", "btts", "btts_b60", "btts_b24",
         list(list("Betfair Close", "bf_c_btts", "bf_cod_btts_y", "bf_cod_btts_n", 0.02, FALSE),
              list("Betfair Open",  "bf_o_btts", "bf_ood_btts_y", "bf_ood_btts_n", 0.02, TRUE)))
  )) {
    tnm <- tgt[[1]]; ycol <- tgt[[2]]; m60 <- tgt[[3]]; m24 <- tgt[[4]]
    cat(sprintf("\n  --- Experiment A [%s | %s] ---\n", tnm, scope_lbl))
    # Fit weather adjustment strictly on Tune (<2025-07-01) on top of Panna model logit
    f_m60 <- fit_offset_l2_bin(tr_w[[ycol]], lgt(tr_w[[m60]]), tr_w[, ..wx_feats],
                               lgt(ho_w[[m60]]), ho_w[, ..wx_feats],
                               lams = c(10, 50, 200, 800), folds = tr_w$season_end_year, fit_intercept = FALSE)
    f_m24 <- fit_offset_l2_bin(tr_w[[ycol]], lgt(tr_w[[m24]]), tr_w[, ..wx_feats],
                               lgt(ho_w[[m24]]), ho_w[, ..wx_feats],
                               lams = c(10, 50, 200, 800), folds = tr_w$season_end_year, fit_intercept = FALSE)
    cat(sprintf("    Tune-fit Weather coefs on Model (lam=%g): log_rain=%+.4f wind_ex20=%+.4f heavy=%+.4f temp_c=%+.4f\n",
                f_m60$lam, f_m60$beta[1], f_m60$beta[2], f_m60$beta[3], f_m60$beta[4]))
    ho_w[, `:=`(p_wx_m60 = f_m60$p_te, p_wx_m24 = f_m24$p_te)]

    r_self60 <- eval_bin_arm(ho_w[[ycol]], ho_w$p_wx_m60, ho_w[[m60]])
    r_self24 <- eval_bin_arm(ho_w[[ycol]], ho_w$p_wx_m24, ho_w[[m24]])
    cat(fmt_arm_line("Model+Wx vs Base Model (T-60m)", r_self60), "\n")
    cat(fmt_arm_line("Model+Wx vs Base Model (T-24h)", r_self24), "\n")
    record_res(paste0("ExpA_", scope_lbl, "_", tnm), "ModelWx_vs_Base60", r_self60)
    record_res(paste0("ExpA_", scope_lbl, "_", tnm), "ModelWx_vs_Base24", r_self24)

    # Evaluate against each market reference (Model+Wx vs Market AND Market+Wx residual vs Market!)
    for (mk in tgt[[5]]) {
      m_lbl <- mk[[1]]; m_p <- mk[[2]]; o1 <- mk[[3]]; o0 <- mk[[4]]; cm <- mk[[5]]; is_op <- mk[[6]]
      tr_m <- tr_w[is.finite(get(m_p))]
      ho_m <- ho_w[is.finite(get(m_p))]
      if (nrow(ho_m) < 25L || nrow(tr_m) < 50L) next
      m_col <- if (is_op) "p_wx_m24" else "p_wx_m60"
      b_col <- if (is_op) m24 else m60

      r_base_mk <- eval_bin_arm(ho_m[[ycol]], ho_m[[b_col]], ho_m[[m_p]], ho_m[[o1]], ho_m[[o0]], comm = cm)
      r_modw_mk <- eval_bin_arm(ho_m[[ycol]], ho_m[[m_col]], ho_m[[m_p]], ho_m[[o1]], ho_m[[o0]], comm = cm)

      # Direct Market-Anchored Weather Residual: logit(p_mkt) + f_wx(wind, rain, temp)
      f_mkw <- fit_offset_l2_bin(tr_m[[ycol]], lgt(tr_m[[m_p]]), tr_m[, ..wx_feats],
                                 lgt(ho_m[[m_p]]), ho_m[, ..wx_feats],
                                 lams = c(10, 50, 200, 800), fit_intercept = FALSE)
      r_mkw <- eval_bin_arm(ho_m[[ycol]], f_mkw$p_te, ho_m[[m_p]], ho_m[[o1]], ho_m[[o0]], comm = cm)

      cat(sprintf("    vs %-20s (Tune=%d, Hold=%d):\n", m_lbl, nrow(tr_m), nrow(ho_m)))
      cat("  ", fmt_arm_line(paste0("Base (", ifelse(is_op,"T24","T60"), ") vs ", m_lbl), r_base_mk), "\n")
      cat("  ", fmt_arm_line(paste0("Model+Wx vs ", m_lbl), r_modw_mk), "\n")
      cat("  ", fmt_arm_line(paste0("Mkt+Wx Resid vs ", m_lbl), r_mkw, show_1pp = TRUE), "\n")
      record_res(paste0("ExpA_", scope_lbl, "_", tnm), paste0(m_lbl, "_Base"), r_base_mk)
      record_res(paste0("ExpA_", scope_lbl, "_", tnm), paste0(m_lbl, "_ModelWx"), r_modw_mk)
      record_res(paste0("ExpA_", scope_lbl, "_", tnm), paste0(m_lbl, "_MktWxResid"), r_mkw)

      # Heavy weather subset Under/BTTS-No flat ROI audit on Holdout
      sev <- ho_m[heavy_wind_rain > 0.5 & is.finite(get(o0)) & get(o0) > 1.01 & get(o0) <= 8.0]
      if (nrow(sev) >= 5L) {
        net0 <- 1.0 + (1.0 - cm) * (sev[[o0]] - 1.0)
        pnl0 <- ifelse(sev[[ycol]] == 0L, net0 - 1.0, -1.0)
        cat(sprintf("      [Heavy Wx Holdout Under/No n=%d]: Act=%.1f%% vs Mkt=%.1f%% | Flat ROI=%+.2f%% (%+.2fu)\n",
                    nrow(sev), 100 * mean(sev[[ycol]] == 0L), 100 * mean(1 - sev[[m_p]]), 100 * mean(pnl0), sum(pnl0)))
      }
    }
  }
}

run_expA_suite("Exact_15_Stadiums", "has_wx_exact")
run_expA_suite("Metro_25km_Clubs",  "has_wx_metro")

# ==============================================================================
# EXPERIMENT B: SCHEDULE FATIGUE (REST + MIDWEEK EURO CUP 72h/96h TRAVEL) &
#               LATE-SEASON MOTIVATION / DEAD-RUBBER CONTEXT (STRICTLY < date)
# ==============================================================================
cat("\n##########################################################################################\n")
cat("# EXPERIMENT B: SCHEDULE FATIGUE & LATE-SEASON STAKES / DEAD-RUBBER CONTEXT\n")
cat("# Strictly < match_date features | Tune (< 2025-07-01) -> Untouched Holdout (>= 2025-07-01)\n")
cat("##########################################################################################\n")

# Feature vectors for low-DOF post-hoc calibrator & Market-Anchored Residual
expB_1x2_cal_feats <- c("expB_days_rest_diff", "expB_short_rest_diff", "expB_euro_72h_diff",
                        "expB_euro_96h_diff", "expB_euro_away_96h_diff",
                        "expB_stakes_diff", "expB_dead_diff", "expB_rel_fight_diff")
expB_tot_cal_feats <- c("expB_sum_days_rest", "expB_sum_short_rest", "expB_sum_euro_72h",
                        "expB_sum_euro_96h", "expB_sum_euro_away_96h",
                        "expB_season_progress_late", "expB_sum_stakes", "expB_sum_dead",
                        "expB_both_dead", "expB_sum_rel_fight", "expB_either_rel_fight")

# --- B1: 1X2 ---
cat("\n================ EXPERIMENT B: 1X2 (Full Euro-10 Holdout n=", nrow(HOLD), ") ================\n", sep = "")
# Fit low-DOF antisymmetric calibrator on Tune Base T60m and T24h
cal1_60 <- fit_offset_l2_1x2(TUNE$result, TUNE$x_b60_H, TUNE$x_b60_D, TUNE$x_b60_A, TUNE[, ..expB_1x2_cal_feats],
                             HOLD$x_b60_H, HOLD$x_b60_D, HOLD$x_b60_A, HOLD[, ..expB_1x2_cal_feats],
                             lams = c(10, 50, 150, 500, 1500), folds = TUNE$season_end_year, antisym = TRUE)
cal1_24 <- fit_offset_l2_1x2(TUNE$result, TUNE$x_b24_H, TUNE$x_b24_D, TUNE$x_b24_A, TUNE[, ..expB_1x2_cal_feats],
                             HOLD$x_b24_H, HOLD$x_b24_D, HOLD$x_b24_A, HOLD[, ..expB_1x2_cal_feats],
                             lams = c(10, 50, 150, 500, 1500), folds = TUNE$season_end_year, antisym = TRUE)
cat(sprintf("  Tune-fit Antisym 1X2 ExpB Calibrator (lam=%g): %s\n",
            cal1_60$lam, paste(sprintf("%s=%+.4f", sub("^expB_", "", expB_1x2_cal_feats), cal1_60$par), collapse = ", ")))
HOLD[, `:=`(x_cal60_H = cal1_60$pH, x_cal60_D = cal1_60$pD, x_cal60_A = cal1_60$pA,
            x_cal24_H = cal1_24$pH, x_cal24_D = cal1_24$pD, x_cal24_A = cal1_24$pA)]

# Direct paired vs Base (Full Holdout + Late Season + Midweek Euro Cup subsets)
for (sl in list(
  list("Full Holdout (>=2025-07-01)", HOLD),
  list("Late Season (frac>=0.70)",     HOLD[expB_season_frac >= 0.70]),
  list("Midweek Euro Cup (96h)",       HOLD[expB_sum_euro_96h >= 1])
)) {
  ds <- sl[[2]]
  cat(sprintf("  [1X2 Paired vs Base | %s, n=%d]\n", sl[[1]], nrow(ds)))
  cat(fmt_arm_line("Tree+ExpB vs Base (T-60m)", eval_1x2_arm(ds$result, ds$x_e60_H, ds$x_e60_D, ds$x_e60_A, ds$x_b60_H, ds$x_b60_D, ds$x_b60_A)), "\n")
  cat(fmt_arm_line("Tree+ExpB vs Base (T-24h)", eval_1x2_arm(ds$result, ds$x_e24_H, ds$x_e24_D, ds$x_e24_A, ds$x_b24_H, ds$x_b24_D, ds$x_b24_A)), "\n")
  cat(fmt_arm_line("Cal+ExpB  vs Base (T-60m)", eval_1x2_arm(ds$result, ds$x_cal60_H, ds$x_cal60_D, ds$x_cal60_A, ds$x_b60_H, ds$x_b60_D, ds$x_b60_A)), "\n")
  cat(fmt_arm_line("Cal+ExpB  vs Base (T-24h)", eval_1x2_arm(ds$result, ds$x_cal24_H, ds$x_cal24_D, ds$x_cal24_A, ds$x_b24_H, ds$x_b24_D, ds$x_b24_A)), "\n")
}

# Exp B vs Markets (Betfair Close, Pinnacle Close, Bet365 Open, Pinnacle Open)
for (mk in list(
  list("Betfair Big-5 Close (2%)", "bf_cH", "bf_cD", "bf_cA", "bf_cod_H", "bf_cod_D", "bf_cod_A", 0.02, FALSE),
  list("FD Betfair Close (2%)",    "p_bfe_cH", "p_bfe_cD", "p_bfe_cA", "bfe_cH", "bfe_cD", "bfe_cA", 0.02, FALSE),
  list("Pinnacle Close (0%)",      "p_ps_cH", "p_ps_cD", "p_ps_cA", "ps_cH", "ps_cD", "ps_cA", 0.00, FALSE),
  list("Bet365 Open (0%)",         "p_b3_oH", "p_b3_oD", "p_b3_oA", "b365_oH", "b365_oD", "b365_oA", 0.00, TRUE),
  list("Pinnacle Open (0%)",       "p_ps_oH", "p_ps_oD", "p_ps_oA", "ps_oH", "ps_oD", "ps_oA", 0.00, TRUE)
)) {
  tr_m <- TUNE[is.finite(get(mk[[2]])) & is.finite(get(mk[[3]])) & is.finite(get(mk[[4]]))]
  ho_m <- HOLD[is.finite(get(mk[[2]])) & is.finite(get(mk[[3]])) & is.finite(get(mk[[4]]))]
  is_op <- mk[[9]]; cm <- mk[[8]]
  cat(sprintf("\n  [1X2 Exp B vs %s | Tune=%d, Holdout=%d]\n", mk[[1]], nrow(tr_m), nrow(ho_m)))
  bH <- if (is_op) ho_m$x_b24_H else ho_m$x_b60_H; bD <- if (is_op) ho_m$x_b24_D else ho_m$x_b60_D; bA <- if (is_op) ho_m$x_b24_A else ho_m$x_b60_A
  eH <- if (is_op) ho_m$x_e24_H else ho_m$x_e60_H; eD <- if (is_op) ho_m$x_e24_D else ho_m$x_e60_D; eA <- if (is_op) ho_m$x_e24_A else ho_m$x_e60_A
  cH <- if (is_op) ho_m$x_cal24_H else ho_m$x_cal60_H; cD <- if (is_op) ho_m$x_cal24_D else ho_m$x_cal60_D; cA <- if (is_op) ho_m$x_cal24_A else ho_m$x_cal60_A
  mH <- ho_m[[mk[[2]]]]; mD <- ho_m[[mk[[3]]]]; mA <- ho_m[[mk[[4]]]]
  oH <- ho_m[[mk[[5]]]]; oD <- ho_m[[mk[[6]]]]; oA <- ho_m[[mk[[7]]]]

  r_b <- eval_1x2_arm(ho_m$result, bH, bD, bA, mH, mD, mA, oH, oD, oA, comm = cm)
  r_e <- eval_1x2_arm(ho_m$result, eH, eD, eA, mH, mD, mA, oH, oD, oA, comm = cm)
  r_c <- eval_1x2_arm(ho_m$result, cH, cD, cA, mH, mD, mA, oH, oD, oA, comm = cm)

  # Market-Anchored ExpB Residual (strictly Tune -> Holdout!)
  mk_res <- fit_offset_l2_1x2(tr_m$result, tr_m[[mk[[2]]]], tr_m[[mk[[3]]]], tr_m[[mk[[4]]]], tr_m[, ..expB_1x2_cal_feats],
                              mH, mD, mA, ho_m[, ..expB_1x2_cal_feats],
                              lams = c(10, 50, 150, 500, 1500), folds = tr_m$season_end_year, antisym = TRUE)
  r_mr <- eval_1x2_arm(ho_m$result, mk_res$pH, mk_res$pD, mk_res$pA, mH, mD, mA, oH, oD, oA, comm = cm)

  cat(fmt_arm_line(paste0("Base (", ifelse(is_op,"T24","T60"), ")"), r_b), "\n")
  cat(fmt_arm_line(paste0("Tree+ExpB (", ifelse(is_op,"T24","T60"), ")"), r_e), "\n")
  cat(fmt_arm_line(paste0("Cal+ExpB (", ifelse(is_op,"T24","T60"), ")"), r_c), "\n")
  cat(fmt_arm_line("Mkt+ExpB Resid (Antisym)", r_mr, show_1pp = TRUE), "\n")
  record_res("ExpB_1x2", paste0(mk[[1]], "_Base"), r_b)
  record_res("ExpB_1x2", paste0(mk[[1]], "_TreeExpB"), r_e)
  record_res("ExpB_1x2", paste0(mk[[1]], "_CalExpB"), r_c)
  record_res("ExpB_1x2", paste0(mk[[1]], "_MktExpBResid"), r_mr)
}

# --- B2 & B3: O/U 2.5 and BTTS ---
for (tgt in list(
  list("O/U 2.5", "over25", "o25_b60", "o25_b24", "o25_e60", "o25_e24",
       list(list("Betfair Big-5 Close (2%)", "bf_c_o25", "bf_cod_ov", "bf_cod_un", 0.02, FALSE),
            list("FD Betfair Close (2%)",    "p_bfe_c_o25", "bfe_c_ov", "bfe_c_un", 0.02, FALSE),
            list("Pinnacle Close (0%)",      "p_ps_c_o25", "ps_c_ov", "ps_c_un", 0.00, FALSE),
            list("Bet365 Open (0%)",         "p_b3_o_o25", "b365_o_ov", "b365_o_un", 0.00, TRUE),
            list("Pinnacle Open (0%)",       "p_ps_o_o25", "ps_o_ov", "ps_o_un", 0.00, TRUE))),
  list("BTTS", "btts", "btts_b60", "btts_b24", "btts_e60", "btts_e24",
       list(list("Betfair Euro-10 Close (2%)", "bf_c_btts", "bf_cod_btts_y", "bf_cod_btts_n", 0.02, FALSE),
            list("Betfair Euro-10 Open (2%)",  "bf_o_btts", "bf_ood_btts_y", "bf_ood_btts_n", 0.02, TRUE)))
)) {
  tnm <- tgt[[1]]; yc <- tgt[[2]]; b60 <- tgt[[3]]; b24 <- tgt[[4]]; e60 <- tgt[[5]]; e24 <- tgt[[6]]
  cat(sprintf("\n================ EXPERIMENT B: %s (Full Euro-10 Holdout n=%d) ================\n", tnm, nrow(HOLD)))
  cal_60 <- fit_offset_l2_bin(TUNE[[yc]], lgt(TUNE[[b60]]), TUNE[, ..expB_tot_cal_feats],
                              lgt(HOLD[[b60]]), HOLD[, ..expB_tot_cal_feats],
                              lams = c(20, 100, 300, 1000, 3000), folds = TUNE$season_end_year, fit_intercept = FALSE)
  cal_24 <- fit_offset_l2_bin(TUNE[[yc]], lgt(TUNE[[b24]]), TUNE[, ..expB_tot_cal_feats],
                              lgt(HOLD[[b24]]), HOLD[, ..expB_tot_cal_feats],
                              lams = c(20, 100, 300, 1000, 3000), folds = TUNE$season_end_year, fit_intercept = FALSE)
  HOLD[, `:=`(tmp_cal60 = cal_60$p_te, tmp_cal24 = cal_24$p_te)]
  cat(sprintf("  Tune-fit %s ExpB Calibrator (lam=%g): %s\n", tnm, cal_60$lam,
              paste(sprintf("%s=%+.4f", sub("^expB_", "", expB_tot_cal_feats), cal_60$beta), collapse = ", ")))

  cat(fmt_arm_line("Tree+ExpB vs Base (T-60m, All)", eval_bin_arm(HOLD[[yc]], HOLD[[e60]], HOLD[[b60]])), "\n")
  cat(fmt_arm_line("Tree+ExpB vs Base (T-24h, All)", eval_bin_arm(HOLD[[yc]], HOLD[[e24]], HOLD[[b24]])), "\n")
  cat(fmt_arm_line("Cal+ExpB  vs Base (T-60m, All)", eval_bin_arm(HOLD[[yc]], HOLD$tmp_cal60, HOLD[[b60]])), "\n")
  cat(fmt_arm_line("Cal+ExpB  vs Base (T-24h, All)", eval_bin_arm(HOLD[[yc]], HOLD$tmp_cal24, HOLD[[b24]])), "\n")

  for (mk in tgt[[7]]) {
    tr_m <- TUNE[is.finite(get(mk[[2]]))]
    ho_m <- HOLD[is.finite(get(mk[[2]]))]
    if (nrow(ho_m) < 30L || nrow(tr_m) < 50L) next
    is_op <- mk[[6]]; cm <- mk[[5]]
    cat(sprintf("\n  [%s Exp B vs %s | Tune=%d, Holdout=%d]\n", tnm, mk[[1]], nrow(tr_m), nrow(ho_m)))
    p_b <- if (is_op) ho_m[[b24]] else ho_m[[b60]]
    p_e <- if (is_op) ho_m[[e24]] else ho_m[[e60]]
    p_c <- if (is_op) ho_m$tmp_cal24 else ho_m$tmp_cal60
    r_b <- eval_bin_arm(ho_m[[yc]], p_b, ho_m[[mk[[2]]]], ho_m[[mk[[3]]]], ho_m[[mk[[4]]]], comm = cm)
    r_e <- eval_bin_arm(ho_m[[yc]], p_e, ho_m[[mk[[2]]]], ho_m[[mk[[3]]]], ho_m[[mk[[4]]]], comm = cm)
    r_c <- eval_bin_arm(ho_m[[yc]], p_c, ho_m[[mk[[2]]]], ho_m[[mk[[3]]]], ho_m[[mk[[4]]]], comm = cm)

    f_mr <- fit_offset_l2_bin(tr_m[[yc]], lgt(tr_m[[mk[[2]]]]), tr_m[, ..expB_tot_cal_feats],
                              lgt(ho_m[[mk[[2]]]]), ho_m[, ..expB_tot_cal_feats],
                              lams = c(20, 100, 300, 1000, 3000), fit_intercept = FALSE)
    r_mr <- eval_bin_arm(ho_m[[yc]], f_mr$p_te, ho_m[[mk[[2]]]], ho_m[[mk[[3]]]], ho_m[[mk[[4]]]], comm = cm)

    cat(fmt_arm_line(paste0("Base (", ifelse(is_op,"T24","T60"), ")"), r_b), "\n")
    cat(fmt_arm_line(paste0("Tree+ExpB (", ifelse(is_op,"T24","T60"), ")"), r_e), "\n")
    cat(fmt_arm_line(paste0("Cal+ExpB (", ifelse(is_op,"T24","T60"), ")"), r_c), "\n")
    cat(fmt_arm_line("Mkt+ExpB Resid", r_mr, show_1pp = TRUE), "\n")
    record_res(paste0("ExpB_", tnm), paste0(mk[[1]], "_Base"), r_b)
    record_res(paste0("ExpB_", tnm), paste0(mk[[1]], "_TreeExpB"), r_e)
    record_res(paste0("ExpB_", tnm), paste0(mk[[1]], "_CalExpB"), r_c)
    record_res(paste0("ExpB_", tnm), paste0(mk[[1]], "_MktExpBResid"), r_mr)
  }
}

# ==============================================================================
# EXPERIMENT C: MARKET-ANCHORED RESIDUAL (logit(p_open) + f(x)) FOR OPENING LINES
#               & T-55m CONFIRMED-XI DELTA (logit(p_t60m) - logit(p_t24h))
# ==============================================================================
cat("\n##########################################################################################\n")
cat("# EXPERIMENT C: MARKET-ANCHORED RESIDUAL & T-55m CONFIRMED-XI DELTA\n")
cat("# Tuned STRICTLY on Tune (< 2025-07-01) -> Evaluated ONE-SHOT on Holdout (>= 2025-07-01)\n")
cat("##########################################################################################\n")

# --- C1: 1X2 Market-Anchored Residual (vs Opening & Closing) ---
cat("\n================ EXPERIMENT C: 1X2 MARKET-ANCHORED RESIDUAL ================\n")
for (mk in list(
  list("Bet365 Open (0%)",         "p_b3_oH", "p_b3_oD", "p_b3_oA", "b365_oH", "b365_oD", "b365_oA", 0.00, "OPEN"),
  list("Pinnacle Open (0%)",       "p_ps_oH", "p_ps_oD", "p_ps_oA", "ps_oH", "ps_oD", "ps_oA", 0.00, "OPEN"),
  list("FD Betfair Open (2%)",     "p_bfe_oH", "p_bfe_oD", "p_bfe_oA", "bfe_oH", "bfe_oD", "bfe_oA", 0.02, "OPEN"),
  list("Betfair Big-5 Open (2%)",  "bf_oH", "bf_oD", "bf_oA", "bf_ood_H", "bf_ood_D", "bf_ood_A", 0.02, "OPEN"),
  list("Pinnacle Close (0%)",      "p_ps_cH", "p_ps_cD", "p_ps_cA", "ps_cH", "ps_cD", "ps_cA", 0.00, "CLOSE"),
  list("FD Betfair Close (2%)",    "p_bfe_cH", "p_bfe_cD", "p_bfe_cA", "bfe_cH", "bfe_cD", "bfe_cA", 0.02, "CLOSE"),
  list("Betfair Big-5 Close (2%)", "bf_cH", "bf_cD", "bf_cA", "bf_cod_H", "bf_cod_D", "bf_cod_A", 0.02, "CLOSE")
)) {
  tr_m <- copy(TUNE[is.finite(get(mk[[2]])) & is.finite(get(mk[[3]])) & is.finite(get(mk[[4]]))])
  ho_m <- copy(HOLD[is.finite(get(mk[[2]])) & is.finite(get(mk[[3]])) & is.finite(get(mk[[4]]))])
  if (nrow(tr_m) < 100L || nrow(ho_m) < 30L) next
  cm <- mk[[8]]; kind <- mk[[9]]

  # Build strictly causal model-vs-market log-odds gap features
  add_1x2_gaps <- function(dt) {
    mH <- clip_p(dt[[mk[[2]]]]); mD <- clip_p(dt[[mk[[3]]]]); mA <- clip_p(dt[[mk[[4]]]])
    dt[, `:=`(
      gap24_HA = (log(clip_p(x_b24_H)) - log(clip_p(x_b24_A))) - (log(mH) - log(mA)),
      gap24_HD = (log(clip_p(x_b24_H)) - log(clip_p(x_b24_D))) - (log(mH) - log(mD)),
      gap24_AD = (log(clip_p(x_b24_A)) - log(clip_p(x_b24_D))) - (log(mA) - log(mD)),
      gap60_HA = (log(clip_p(x_b60_H)) - log(clip_p(x_b60_A))) - (log(mH) - log(mA)),
      gap60_HD = (log(clip_p(x_b60_H)) - log(clip_p(x_b60_D))) - (log(mH) - log(mD)),
      gap60_AD = (log(clip_p(x_b60_A)) - log(clip_p(x_b60_D))) - (log(mA) - log(mD))
    )]
  }
  add_1x2_gaps(tr_m); add_1x2_gaps(ho_m)
  mH_tr <- tr_m[[mk[[2]]]]; mD_tr <- tr_m[[mk[[3]]]]; mA_tr <- tr_m[[mk[[4]]]]
  mH_ho <- ho_m[[mk[[2]]]]; mD_ho <- ho_m[[mk[[3]]]]; mA_ho <- ho_m[[mk[[4]]]]
  oH_ho <- ho_m[[mk[[5]]]]; oD_ho <- ho_m[[mk[[6]]]]; oA_ho <- ho_m[[mk[[7]]]]

  cat(sprintf("\n  --- [1X2 %s] %s (Tune=%d, Holdout=%d) ---\n", kind, mk[[1]], nrow(tr_m), nrow(ho_m)))
  f_24_1dof <- fit_offset_l2_1x2(tr_m$result, mH_tr, mD_tr, mA_tr, tr_m[, .(gap24_HA)],
                                 mH_ho, mD_ho, mA_ho, ho_m[, .(gap24_HA)],
                                 lams = c(5, 25, 100, 400), folds = tr_m$season_end_year, antisym = TRUE)
  f_24_full <- fit_offset_l2_1x2(tr_m$result, mH_tr, mD_tr, mA_tr,
                                 tr_m[, c("gap24_HA", "expB_days_rest_diff", "expB_euro_96h_diff", "expB_stakes_diff", "expB_dead_diff", "expB_rel_fight_diff"), with = FALSE],
                                 mH_ho, mD_ho, mA_ho,
                                 ho_m[, c("gap24_HA", "expB_days_rest_diff", "expB_euro_96h_diff", "expB_stakes_diff", "expB_dead_diff", "expB_rel_fight_diff"), with = FALSE],
                                 lams = c(10, 50, 200, 800, 2000), folds = tr_m$season_end_year, antisym = TRUE)
  f_dxi_1dof <- fit_offset_l2_1x2(tr_m$result, mH_tr, mD_tr, mA_tr, tr_m[, .(dxi_1x2_HA)],
                                  mH_ho, mD_ho, mA_ho, ho_m[, .(dxi_1x2_HA)],
                                  lams = c(5, 25, 100, 400), folds = tr_m$season_end_year, antisym = TRUE)
  f_dxi_full <- fit_offset_l2_1x2(tr_m$result, mH_tr, mD_tr, mA_tr,
                                  tr_m[, c("dxi_1x2_HA", "gap24_HA", "expB_days_rest_diff", "expB_euro_96h_diff", "expB_stakes_diff", "expB_dead_diff", "expB_rel_fight_diff"), with = FALSE],
                                  mH_ho, mD_ho, mA_ho,
                                  ho_m[, c("dxi_1x2_HA", "gap24_HA", "expB_days_rest_diff", "expB_euro_96h_diff", "expB_stakes_diff", "expB_dead_diff", "expB_rel_fight_diff"), with = FALSE],
                                  lams = c(10, 50, 200, 800, 2000), folds = tr_m$season_end_year, antisym = TRUE)

  r_24_1 <- eval_1x2_arm(ho_m$result, f_24_1dof$pH, f_24_1dof$pD, f_24_1dof$pA, mH_ho, mD_ho, mA_ho, oH_ho, oD_ho, oA_ho, comm = cm)
  r_24_f <- eval_1x2_arm(ho_m$result, f_24_full$pH, f_24_full$pD, f_24_full$pA, mH_ho, mD_ho, mA_ho, oH_ho, oD_ho, oA_ho, comm = cm)
  r_dx_1 <- eval_1x2_arm(ho_m$result, f_dxi_1dof$pH, f_dxi_1dof$pD, f_dxi_1dof$pA, mH_ho, mD_ho, mA_ho, oH_ho, oD_ho, oA_ho, comm = cm)
  r_dx_f <- eval_1x2_arm(ho_m$result, f_dxi_full$pH, f_dxi_full$pD, f_dxi_full$pA, mH_ho, mD_ho, mA_ho, oH_ho, oD_ho, oA_ho, comm = cm)

  cat(fmt_arm_line("C1a: T24h 1-DOF Mkt-Anchored",     r_24_1, show_1pp = TRUE), "\n")
  cat(fmt_arm_line("C1b: T24h Full(+Rest/Stakes)",    r_24_f, show_1pp = TRUE), "\n")
  cat(fmt_arm_line("C2a: T55m Delta-XI 1-DOF",        r_dx_1, show_1pp = TRUE), "\n")
  cat(fmt_arm_line("C2b: T55m Delta-XI+T24h+ExpB",    r_dx_f, show_1pp = TRUE), "\n")
  record_res("ExpC_1x2", paste0(mk[[1]], "_C1a_T24h_1DOF"), r_24_1)
  record_res("ExpC_1x2", paste0(mk[[1]], "_C1b_T24h_Full"), r_24_f)
  record_res("ExpC_1x2", paste0(mk[[1]], "_C2a_dXI_1DOF"),  r_dx_1)
  record_res("ExpC_1x2", paste0(mk[[1]], "_C2b_dXI_Full"),  r_dx_f)
}

# --- C2 & C3: O/U 2.5 and BTTS Market-Anchored Residual ---
for (tgt in list(
  list("O/U 2.5", "over25", "o25_b24", "o25_b60", "dxi_o25",
       list(
         list("Bet365 Open (0%)",         "p_b3_o_o25",  "b365_o_ov", "b365_o_un", 0.00, "OPEN"),
         list("Pinnacle Open (0%)",       "p_ps_o_o25",  "ps_o_ov",   "ps_o_un",   0.00, "OPEN"),
         list("FD Betfair Open (2%)",     "p_bfe_o_o25", "bfe_o_ov",  "bfe_o_un",  0.02, "OPEN"),
         list("Betfair Big-5 Open (2%)",  "bf_o_o25",    "bf_ood_ov", "bf_ood_un", 0.02, "OPEN"),
         list("Pinnacle Close (0%)",      "p_ps_c_o25",  "ps_c_ov",   "ps_c_un",   0.00, "CLOSE"),
         list("FD Betfair Close (2%)",    "p_bfe_c_o25", "bfe_c_ov",  "bfe_c_un",  0.02, "CLOSE"),
         list("Betfair Big-5 Close (2%)", "bf_c_o25",    "bf_cod_ov", "bf_cod_un", 0.02, "CLOSE")
       )),
  list("BTTS", "btts", "btts_b24", "btts_b60", "dxi_btts",
       list(
         list("Betfair Euro-10 Open (2%)",  "bf_o_btts", "bf_ood_btts_y", "bf_ood_btts_n", 0.02, "OPEN"),
         list("Betfair Euro-10 Close (2%)", "bf_c_btts", "bf_cod_btts_y", "bf_cod_btts_n", 0.02, "CLOSE")
       ))
)) {
  tnm <- tgt[[1]]; yc <- tgt[[2]]; m24 <- tgt[[3]]; m60 <- tgt[[4]]; dxi_c <- tgt[[5]]
  cat(sprintf("\n================ EXPERIMENT C: %s MARKET-ANCHORED RESIDUAL ================\n", tnm))
  for (mk in tgt[[6]]) {
    tr_m <- copy(TUNE[is.finite(get(mk[[2]]))])
    ho_m <- copy(HOLD[is.finite(get(mk[[2]]))])
    if (nrow(tr_m) < 100L || nrow(ho_m) < 30L) next
    cm <- mk[[5]]; kind <- mk[[6]]
    tr_m[, `:=`(gap24 = lgt(get(m24)) - lgt(get(mk[[2]])), gap60 = lgt(get(m60)) - lgt(get(mk[[2]])),
                wx_rain = fifelse(has_wx_metro, log_rain, 0.0), wx_wind = fifelse(has_wx_metro, wind_ex20, 0.0))]
    ho_m[, `:=`(gap24 = lgt(get(m24)) - lgt(get(mk[[2]])), gap60 = lgt(get(m60)) - lgt(get(mk[[2]])),
                wx_rain = fifelse(has_wx_metro, log_rain, 0.0), wx_wind = fifelse(has_wx_metro, wind_ex20, 0.0))]

    cat(sprintf("\n  --- [%s %s] %s (Tune=%d, Holdout=%d) ---\n", tnm, kind, mk[[1]], nrow(tr_m), nrow(ho_m)))
    full24_cols <- c("gap24", "wx_rain", "wx_wind", "expB_sum_days_rest", "expB_sum_euro_96h",
                     "expB_season_progress_late", "expB_sum_dead", "expB_either_rel_fight")
    fullxi_cols <- c(dxi_c, full24_cols)

    f_24_1 <- fit_offset_l2_bin(tr_m[[yc]], lgt(tr_m[[mk[[2]]]]), tr_m[, .(gap24)],
                                lgt(ho_m[[mk[[2]]]]), ho_m[, .(gap24)],
                                lams = c(5, 25, 100, 400), fit_intercept = FALSE)
    f_24_f <- fit_offset_l2_bin(tr_m[[yc]], lgt(tr_m[[mk[[2]]]]), tr_m[, ..full24_cols],
                                lgt(ho_m[[mk[[2]]]]), ho_m[, ..full24_cols],
                                lams = c(10, 50, 200, 800, 2000), fit_intercept = FALSE)
    f_dx_1 <- fit_offset_l2_bin(tr_m[[yc]], lgt(tr_m[[mk[[2]]]]), tr_m[, c(dxi_c), with = FALSE],
                                lgt(ho_m[[mk[[2]]]]), ho_m[, c(dxi_c), with = FALSE],
                                lams = c(5, 25, 100, 400), fit_intercept = FALSE)
    f_dx_f <- fit_offset_l2_bin(tr_m[[yc]], lgt(tr_m[[mk[[2]]]]), tr_m[, ..fullxi_cols],
                                lgt(ho_m[[mk[[2]]]]), ho_m[, ..fullxi_cols],
                                lams = c(10, 50, 200, 800, 2000), fit_intercept = FALSE)

    r_24_1 <- eval_bin_arm(ho_m[[yc]], f_24_1$p_te, ho_m[[mk[[2]]]], ho_m[[mk[[3]]]], ho_m[[mk[[4]]]], comm = cm)
    r_24_f <- eval_bin_arm(ho_m[[yc]], f_24_f$p_te, ho_m[[mk[[2]]]], ho_m[[mk[[3]]]], ho_m[[mk[[4]]]], comm = cm)
    r_dx_1 <- eval_bin_arm(ho_m[[yc]], f_dx_1$p_te, ho_m[[mk[[2]]]], ho_m[[mk[[3]]]], ho_m[[mk[[4]]]], comm = cm)
    r_dx_f <- eval_bin_arm(ho_m[[yc]], f_dx_f$p_te, ho_m[[mk[[2]]]], ho_m[[mk[[3]]]], ho_m[[mk[[4]]]], comm = cm)

    cat(fmt_arm_line("C1a: T24h 1-DOF Mkt-Anchored",     r_24_1, show_1pp = TRUE), "\n")
    cat(fmt_arm_line("C1b: T24h Full(+Wx/Rest/Stakes)", r_24_f, show_1pp = TRUE), "\n")
    cat(fmt_arm_line("C2a: T55m Delta-XI 1-DOF",        r_dx_1, show_1pp = TRUE), "\n")
    cat(fmt_arm_line("C2b: T55m Delta-XI+T24h+Wx+ExpB", r_dx_f, show_1pp = TRUE), "\n")
    record_res(paste0("ExpC_", tnm), paste0(mk[[1]], "_C1a_T24h_1DOF"), r_24_1)
    record_res(paste0("ExpC_", tnm), paste0(mk[[1]], "_C1b_T24h_Full"), r_24_f)
    record_res(paste0("ExpC_", tnm), paste0(mk[[1]], "_C2a_dXI_1DOF"),  r_dx_1)
    record_res(paste0("ExpC_", tnm), paste0(mk[[1]], "_C2b_dXI_Full"),  r_dx_f)
  }
}

# --- C3: Lineup-Shock Steam Alignment Diagnostic on Untouched Holdout ---
cat("\n================ EXPERIMENT C3: DOES T-55m DELTA-XI PREDICT OPENING -> CLOSING STEAM? (HOLDOUT) ================\n")
# 1X2 Steam (Bet365 Open -> FD Betfair Close; Pinnacle Open -> Pinnacle Close; BF Open -> BF Close)
for (pair in list(
  list("1X2 (Pinnacle Open -> Pinnacle Close)", HOLD[is.finite(p_ps_oH) & is.finite(p_ps_cH)],
       function(d) (log(clip_p(d$p_ps_cH)) - log(clip_p(d$p_ps_cA))) - (log(clip_p(d$p_ps_oH)) - log(clip_p(d$p_ps_oA))),
       function(d) d$dxi_1x2_HA,
       function(d) (log(clip_p(d$x_b24_H)) - log(clip_p(d$x_b24_A))) - (log(clip_p(d$p_ps_oH)) - log(clip_p(d$p_ps_oA)))),
  list("1X2 (FD BFE Open -> FD BFE Close)", HOLD[is.finite(p_bfe_oH) & is.finite(p_bfe_cH)],
       function(d) (log(clip_p(d$p_bfe_cH)) - log(clip_p(d$p_bfe_cA))) - (log(clip_p(d$p_bfe_oH)) - log(clip_p(d$p_bfe_oA))),
       function(d) d$dxi_1x2_HA,
       function(d) (log(clip_p(d$x_b24_H)) - log(clip_p(d$x_b24_A))) - (log(clip_p(d$p_bfe_oH)) - log(clip_p(d$p_bfe_oA)))),
  list("1X2 (Bet365 Open -> FD BFE Close)", HOLD[is.finite(p_b3_oH) & is.finite(p_bfe_cH)],
       function(d) (log(clip_p(d$p_bfe_cH)) - log(clip_p(d$p_bfe_cA))) - (log(clip_p(d$p_b3_oH)) - log(clip_p(d$p_b3_oA))),
       function(d) d$dxi_1x2_HA,
       function(d) (log(clip_p(d$x_b24_H)) - log(clip_p(d$x_b24_A))) - (log(clip_p(d$p_b3_oH)) - log(clip_p(d$p_b3_oA)))),
  list("O/U 2.5 (Pinnacle Open -> Pinnacle Close)", HOLD[is.finite(p_ps_o_o25) & is.finite(p_ps_c_o25)],
       function(d) lgt(d$p_ps_c_o25) - lgt(d$p_ps_o_o25),
       function(d) d$dxi_o25,
       function(d) lgt(d$o25_b24) - lgt(d$p_ps_o_o25)),
  list("O/U 2.5 (FD BFE Open -> FD BFE Close)", HOLD[is.finite(p_bfe_o_o25) & is.finite(p_bfe_c_o25)],
       function(d) lgt(d$p_bfe_c_o25) - lgt(d$p_bfe_o_o25),
       function(d) d$dxi_o25,
       function(d) lgt(d$o25_b24) - lgt(d$p_bfe_o_o25)),
  list("BTTS (Betfair Open -> Betfair Close)", HOLD[is.finite(bf_o_btts) & is.finite(bf_c_btts)],
       function(d) lgt(d$bf_c_btts) - lgt(d$bf_o_btts),
       function(d) d$dxi_btts,
       function(d) lgt(d$btts_b24) - lgt(d$bf_o_btts))
)) {
  ds <- pair[[2]]
  if (nrow(ds) < 30L) next
  st <- pair[[3]](ds); dx <- pair[[4]](ds); g24 <- pair[[5]](ds)
  ct_dx <- cor.test(dx, st)
  ct_24 <- cor.test(g24, st)
  cat(sprintf("  %-42s (n=%4d) | cor(Delta-XI, Steam)=%+.4f (p=%.2e) | cor(T24h-Open, Steam)=%+.4f (p=%.2e)\n",
              pair[[1]], nrow(ds), ct_dx$estimate, ct_dx$p.value, ct_24$estimate, ct_24$p.value))
}

# --- C4: Complete-XI Sensitivity Audit (SEY=2026 ONLY: 0.0% NA XI vs SEY=2027 55.4% NA XI) ---
cat("\n================ EXPERIMENT C4: COMPLETE-XI AUDIT (SEY=2026 ONLY, 2025-08..2026-05, 0% NA XI) ================\n")
HOLD26 <- HOLD[season_end_year == 2026L]
cat(sprintf("  SEY=2026 Holdout n=%d (%s to %s) | Paired Confirmed-XI vs Pred-XI Lift:\n",
            nrow(HOLD26), min(HOLD26$match_date), max(HOLD26$match_date)))
r26_1x2  <- eval_1x2_arm(HOLD26$result, HOLD26$x_b60_H, HOLD26$x_b60_D, HOLD26$x_b60_A, HOLD26$x_b24_H, HOLD26$x_b24_D, HOLD26$x_b24_A)
r26_o25  <- eval_bin_arm(HOLD26$over25, HOLD26$o25_b60, HOLD26$o25_b24)
r26_btts <- eval_bin_arm(HOLD26$btts,   HOLD26$btts_b60, HOLD26$btts_b24)
cat(fmt_arm_line("SEY26 1X2  Lift (T60m - T24h)", r26_1x2), "\n")
cat(fmt_arm_line("SEY26 O2.5 Lift (T60m - T24h)", r26_o25), "\n")
cat(fmt_arm_line("SEY26 BTTS Lift (T60m - T24h)", r26_btts), "\n")
record_res("ExpC4_SEY26", "1X2_XILift",  r26_1x2)
record_res("ExpC4_SEY26", "OU25_XILift", r26_o25)
record_res("ExpC4_SEY26", "BTTS_XILift", r26_btts)

# Re-check Delta-XI 1-DOF Market-Anchored Residual strictly on SEY=2026 (0% NA XI!)
for (chk26 in list(
  list("O/U 2.5 vs Bet365 Open (0%)",       "over25", "dxi_o25",  "p_b3_o_o25",  "b365_o_ov",    "b365_o_un",    0.00),
  list("O/U 2.5 vs FD Betfair Open (2%)",   "over25", "dxi_o25",  "p_bfe_o_o25", "bfe_o_ov",     "bfe_o_un",     0.02),
  list("O/U 2.5 vs FD Betfair Close (2%)",  "over25", "dxi_o25",  "p_bfe_c_o25", "bfe_c_ov",     "bfe_c_un",     0.02),
  list("O/U 2.5 vs Betfair Big5 Open (2%)", "over25", "dxi_o25",  "bf_o_o25",    "bf_ood_ov",    "bf_ood_un",    0.02),
  list("BTTS vs Betfair Open (2%)",         "btts",   "dxi_btts", "bf_o_btts",   "bf_ood_btts_y","bf_ood_btts_n",0.02),
  list("BTTS vs Betfair Close (2%)",        "btts",   "dxi_btts", "bf_c_btts",   "bf_cod_btts_y","bf_cod_btts_n",0.02)
)) {
  tr_s <- TUNE[is.finite(get(chk26[[4]]))]
  h26  <- HOLD26[is.finite(get(chk26[[4]]))]
  if (nrow(tr_s) < 100L || nrow(h26) < 50L) next
  fit_d <- fit_offset_l2_bin(tr_s[[chk26[[2]]]], lgt(tr_s[[chk26[[4]]]]), tr_s[, c(chk26[[3]]), with = FALSE],
                             lgt(h26[[chk26[[4]]]]), h26[, c(chk26[[3]]), with = FALSE],
                             lams = c(5, 25, 100, 400), fit_intercept = FALSE)
  r_d <- eval_bin_arm(h26[[chk26[[2]]]], fit_d$p_te, h26[[chk26[[4]]]], h26[[chk26[[5]]]], h26[[chk26[[6]]]], comm = chk26[[7]])
  cat(fmt_arm_line(paste0("SEY26 dXI ", chk26[[1]]), r_d, show_1pp = TRUE),
      sprintf(" [beta=%+.3f, lam=%g]\n", fit_d$beta[1], fit_d$lam))
  record_res("ExpC4_SEY26", chk26[[1]], r_d)
}

jsonlite::write_json(ALL_RES, summary_json_path, auto_unbox = TRUE, pretty = TRUE)
message(sprintf("\nSaved full JSON scorecard -> %s (Total elapsed: %.1fs)",
                summary_json_path, proc.time()[[3]] - t_all))
