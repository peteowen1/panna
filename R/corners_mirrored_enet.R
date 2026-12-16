# Exact Home/Away Mirrored Dual-Head Sparse Elastic-Net Football Corners Model
# ============================================================================
# Production port of Football Corners Wave 3 champion
# (h5_dual_head_sym_tot_enet_residual):
#   - Base model: Corners v2 Pure-Fundamentals NB-GLM 50/50 ensemble
#     (direct total-corners NB-GLM + separate home/away corner NB-GLMs on
#     strictly causal date-batched unclipped NB-Kalman channels & causal Elo).
#   - Head 1 (Mirrored Team Corners): Exact 2x H/A mirrored sparse Elastic-Net
#     team-corner Poisson GLM (glmnet on 2*N pooled team-match observations
#     combining Kalman corners/shots/fouls, shot-to-corner EB, Confirmed-XI Opta
#     crosses/box touches/blocks/clearances/aerials, open-play xG, and EPR
#     dominance).
#   - Head 2 (Symmetric Total-Corners Residual): Strictly H/A mirror-invariant
#     total-corners sparse Elastic-Net Poisson GLM with offset = log(mu_base_tot),
#     combining 0.5*(Mh + Ma) plus trailing-favorite mismatch and wing-cross /
#     box-touch style-clash interactions (epr^2, elo^2, cross*clr, box*blk,
#     epr_fav*clr, epr_fav*blk).
#   - Selection: All Elastic-Net hyperparameters and dual-head blend weights
#     (w_team, w_sym) selected strictly via leave-one-season-out (LOSO) CV
#     minimizing 0.5 * t_all + max_season_t (max-Sharpe worst-season ISO
#     match-week cluster-t), with MLE Negative-Binomial dispersion r_tot.
#
# Locked 2025-26 Euro-10 OOS holdout (n = 3,450, R005/R017 clean as-of):
#   - NB Count LL : 2.61185 -> 2.61144 (-0.000418, cluster bootstrap p = 0.0460)
#   - Betfair Closing Corners O/U (8.5+10.5, n = 2,378): -0.00097 -> -0.00120
#   - Betfair Closing 3-Way Corners (<=9/10-12/>=13): -0.01158 -> -0.01214

.corners_base_cols <- function() {
  list(
    f_tot = c(
      "c_h_att", "c_a_def", "c_a_att", "c_h_def",
      "off_h_att", "off_a_def", "off_a_att", "off_h_def",
      "sot_h_att", "sot_a_def", "sot_a_att", "sot_h_def",
      "elo_diff", "abs_elo_diff", "ktot_c_sum", "ktot_s_sum"
    ),
    f_h = c(
      "c_h_att", "c_a_def", "off_h_att", "off_a_def",
      "sot_h_att", "sot_a_def", "elo_diff", "abs_elo_diff",
      "ktot_c_sum", "ktot_s_sum"
    ),
    f_a = c(
      "c_a_att", "c_h_def", "off_a_att", "off_h_def",
      "sot_a_att", "sot_h_def", "neg_elo_diff", "abs_elo_diff",
      "ktot_c_sum", "ktot_s_sum"
    )
  )
}

.corners_extract_hf <- function(df) {
  n <- nrow(df)
  if ("home_field" %in% names(df)) {
    hf <- suppressWarnings(as.numeric(df$home_field))
    hf[!is.finite(hf)] <- 1.0
    pmax(-1.0, pmin(1.0, hf))
  } else {
    rep(1.0, n)
  }
}

.corners_norm_team <- function(x) {
  s <- tolower(trimws(as.character(x)))
  s2 <- iconv(s, from = "UTF-8", to = "ASCII//TRANSLIT")
  s[!is.na(s2)] <- s2[!is.na(s2)]
  s <- gsub("[^a-z0-9 ]", " ", s)
  s <- trimws(gsub("\\s+", " ", s))
  reps <- c(
    "\\bmunchen\\b" = "munich", "\\bmuenchen\\b" = "munich",
    "\\bmonchengladbach\\b" = "mgladbach", "\\bm gladbach\\b" = "mgladbach", "\\bgladbach\\b" = "mgladbach",
    "\\bborussia mgladbach\\b" = "mgladbach", "\\bborussia dortmund\\b" = "dortmund",
    "\\bbayer leverkusen\\b" = "leverkusen",
    "\\beintracht frankfurt\\b" = "frankfurt", "\\bein frankfurt\\b" = "frankfurt",
    "\\bwerder bremen\\b" = "bremen", "\\bmainz 05\\b" = "mainz",
    "\\bkoln\\b" = "cologne", "\\bkoeln\\b" = "cologne", "\\bsankt pauli\\b" = "st pauli",
    "\\bhamburger sv\\b" = "hamburg", "\\bhamburger\\b" = "hamburg",
    "\\butd\\b" = "united", "\\bsheff\\b" = "sheffield",
    "\\bnott m forest\\b" = "nottingham forest", "\\bnottm forest\\b" = "nottingham forest",
    "\\bnottingham forest\\b" = "nottingham forest", "\\bnottm\\b" = "nottingham",
    "\\bman\\b" = "manchester", "\\bwolves\\b" = "wolverhampton", "\\bwest brom\\b" = "west bromwich",
    "\\bqpr\\b" = "queens park rangers", "\\bspurs\\b" = "tottenham",
    "\\bbrighton hove albion\\b" = "brighton", "\\bbrighton hove\\b" = "brighton",
    "\\bafc bournemouth\\b" = "bournemouth",
    "\\bderby county\\b" = "derby", "\\bpreston north end\\b" = "preston",
    "\\bnewcastle united\\b" = "newcastle", "\\bwest ham united\\b" = "west ham",
    "\\bleeds united\\b" = "leeds", "\\bcrystal palace\\b" = "crystal palace",
    "\\bheart of midlothian\\b" = "hearts",
    "\\bglasgow rangers\\b" = "rangers", "\\bst\\b" = "saint",
    "\\bpsg\\b" = "paris saint germain", "\\bparis st g\\b" = "paris saint germain",
    "\\bparis sg\\b" = "paris saint germain", "\\bstade brestois\\b" = "brest",
    "\\bstade rennais\\b" = "rennes", "\\bstade de reims\\b" = "reims",
    "\\bolympique lyonnais\\b" = "lyon", "\\bolympique marseille\\b" = "marseille",
    "\\bolympique de marseille\\b" = "marseille", "\\blille osc\\b" = "lille",
    "\\bfc nantes\\b" = "nantes", "\\bogc nice\\b" = "nice", "\\bas monaco\\b" = "monaco",
    "\\bathletic club\\b" = "athletic bilbao", "\\bathletic bilbao\\b" = "athletic bilbao",
    "\\bath bilbao\\b" = "athletic bilbao",
    "\\batletico de madrid\\b" = "atletico madrid", "\\bath madrid\\b" = "atletico madrid",
    "\\batl madrid\\b" = "atletico madrid", "\\batl\\b" = "atletico",
    "\\binternazionale\\b" = "inter", "\\binter milan\\b" = "inter",
    "\\bac milan\\b" = "milan", "\\bhellas verona\\b" = "verona",
    "\\bcelta de vigo\\b" = "celta", "\\bcelta vigo\\b" = "celta",
    "\\breal betis\\b" = "betis", "\\brayo vallecano\\b" = "vallecano",
    "\\bdep alaves\\b" = "alaves", "\\bdeportivo alaves\\b" = "alaves",
    "\\bdeportivo de la coruna\\b" = "la coruna", "\\bdeportivo la coruna\\b" = "la coruna",
    "\\bracing de santander\\b" = "santander", "\\bracing santander\\b" = "santander",
    "\\bespanyol\\b" = "espanol",
    "\\breal sociedad\\b" = "sociedad", "\\breal valladolid\\b" = "valladolid",
    "\\breal mallorca\\b" = "mallorca", "\\breal oviedo\\b" = "oviedo",
    "\\bpsv eindhoven\\b" = "psv", "\\baz alkmaar\\b" = "az", "\\bfc twente\\b" = "twente",
    "\\bfc utrecht\\b" = "utrecht", "\\bfc groningen\\b" = "groningen",
    "\\bnec nijmegen\\b" = "nec", "\\bnijmegen\\b" = "nec",
    "\\bado den haag\\b" = "den haag",
    "\\bnac breda\\b" = "nac", "\\brkc waalwijk\\b" = "waalwijk",
    "\\bpec zwolle\\b" = "zwolle", "\\bsc heerenveen\\b" = "heerenveen",
    "\\bheracles almelo\\b" = "heracles", "\\bsparta rotterdam\\b" = "sparta",
    "\\bfortuna sittard\\b" = "sittard", "\\bfor sittard\\b" = "sittard",
    "\\bajax amsterdam\\b" = "ajax",
    "\\bsporting cp\\b" = "sporting", "\\bsporting lisbon\\b" = "sporting", "\\bsp lisbon\\b" = "sporting",
    "\\bsl benfica\\b" = "benfica", "\\bfc porto\\b" = "porto",
    "\\bsc braga\\b" = "braga", "\\bsporting braga\\b" = "braga", "\\bsp braga\\b" = "braga",
    "\\bvitoria guimaraes\\b" = "guimaraes", "\\bvitoria de guimaraes\\b" = "guimaraes",
    "\\bvitoria sc\\b" = "guimaraes",
    "\\bestrela da amadora\\b" = "estrela", "\\bestrela amadora\\b" = "estrela",
    "\\bistanbul basaksehir\\b" = "basaksehir", "\\bbuyuksehyr\\b" = "basaksehir",
    "\\bcaykur rizespor\\b" = "rizespor", "\\bgoztepe\\b" = "goztep",
    "\\bamedspor\\b" = "amed",
    "\\bgaziantep fk\\b" = "gaziantep", "\\bfatih karagumruk\\b" = "karagumruk",
    "\\b1 fc\\b" = "", "\\bafc\\b" = "", "\\bfc\\b" = "", "\\bcf\\b" = "", "\\bsc\\b" = "", "\\bsv\\b" = "",
    "\\bac\\b" = "", "\\bas\\b" = "", "\\bus\\b" = "", "\\bud\\b" = "", "\\bcd\\b" = "", "\\brc\\b" = "",
    "\\bsd\\b" = "", "\\brcd\\b" = "", "\\bscf\\b" = "", "\\btsv\\b" = "", "\\bvfb\\b" = "", "\\bvfl\\b" = "",
    "\\bssc\\b" = "", "\\bogc\\b" = "", "\\baj\\b" = "", "\\bosc\\b" = "", "\\bsco\\b" = "", "\\bfk\\b" = "",
    "\\bsk\\b" = "", "\\bsl\\b" = "", "\\bcp\\b" = "", "\\bgd\\b" = "",
    "\\balbion\\b" = "", "\\bhotspur\\b" = "", "\\bwanderers\\b" = "", "\\brovers\\b" = "",
    "\\btown\\b" = "", "\\bcity\\b" = "", "\\bcalcio\\b" = "",
    "\\bde\\b" = "", "\\bd\\b" = "", "\\b04\\b" = "", "\\b1899\\b" = "", "\\b1\\b" = ""
  )
  for (p in names(reps)) s <- gsub(p, reps[[p]], s, perl = TRUE)
  trimws(gsub("\\s+", " ", s))
}

.corners_fit_nb_glm <- function(X, y, off, r_fixed, l2) {
  xm <- colMeans(X)
  xs <- apply(X, 2L, stats::sd)
  xs[!is.finite(xs) | xs < 1e-6] <- 1.0
  Xs <- sweep(sweep(X, 2L, xm, "-"), 2L, xs, "/")
  k <- ncol(Xs)
  fn <- function(par) {
    eta <- pmin(4.0, pmax(-2.0, off + par[1L] + as.vector(Xs %*% par[-1L])))
    mu <- exp(eta)
    sum((y + r_fixed) * log(r_fixed + mu) - y * eta) + 0.5 * l2 * sum(par[-1L]^2)
  }
  gr <- function(par) {
    eta <- pmin(4.0, pmax(-2.0, off + par[1L] + as.vector(Xs %*% par[-1L])))
    mu <- exp(eta)
    d_eta <- r_fixed * (mu - y) / (r_fixed + mu)
    c(sum(d_eta), as.vector(crossprod(Xs, d_eta)) + l2 * par[-1L])
  }
  opt <- stats::optim(rep(0.0, k + 1L), fn, gr, method = "BFGS")
  list(xm = xm, xs = xs, b0 = opt$par[1L], w = opt$par[-1L])
}

.corners_pred_nb_glm <- function(m, X, off) {
  Xs <- sweep(sweep(X, 2L, m$xm, "-"), 2L, m$xs, "/")
  exp(pmin(4.0, pmax(-2.0, off + m$b0 + as.vector(Xs %*% m$w))))
}

.corners_fit_mle_r <- function(y, mu) {
  m <- pmax(0.5, as.numeric(mu))
  yi <- as.integer(round(as.numeric(y)))
  ok <- is.finite(m) & is.finite(yi) & yi >= 0L
  if (sum(ok) < 10L) return(70.6)
  opt <- stats::optimize(function(lr) {
    rv <- exp(lr)
    -mean(stats::dnbinom(yi[ok], size = rv, mu = m[ok], log = TRUE))
  }, interval = c(log(10.0), log(300.0)))
  exp(opt$minimum)
}

.corners_cluster_t <- function(d_vec, cl_id) {
  cl <- as.character(cl_id)
  s <- rowsum(as.numeric(d_vec), group = cl, reorder = FALSE)[, 1L]
  k <- as.numeric(table(cl)[names(s)])
  G <- length(s)
  mu <- sum(s) / sum(k)
  se <- sqrt((G / max(1L, G - 1L)) * sum((s - mu * k)^2)) / sum(k)
  mu / max(1e-12, se)
}

.corners_prep_df <- function(df) {
  df <- as.data.frame(df)
  n <- nrow(df)
  if (n == 0L) return(df)
  nm <- names(df)

  if (!("bh_c" %in% nm)) {
    df$bh_c <- rep(5.4, n)
  } else {
    v <- suppressWarnings(as.numeric(df$bh_c))
    v[!is.finite(v) | v <= 0] <- 5.4
    df$bh_c <- v
  }
  if (!("ba_c" %in% nm)) {
    df$ba_c <- rep(4.4, n)
  } else {
    v <- suppressWarnings(as.numeric(df$ba_c))
    v[!is.finite(v) | v <= 0] <- 4.4
    df$ba_c <- v
  }
  if (!("lg_ewma" %in% nm)) {
    df$lg_ewma <- df$bh_c + df$ba_c
  } else {
    v <- suppressWarnings(as.numeric(df$lg_ewma))
    bad <- !is.finite(v) | v <= 0
    if (any(bad)) v[bad] <- df$bh_c[bad] + df$ba_c[bad]
    df$lg_ewma <- v
  }
  if (!("elo_diff" %in% nm)) {
    df$elo_diff <- rep(0.0, n)
  } else {
    df$elo_diff <- suppressWarnings(as.numeric(df$elo_diff))
  }
  if (!("neg_elo_diff" %in% nm)) {
    df$neg_elo_diff <- -df$elo_diff
  } else {
    v <- suppressWarnings(as.numeric(df$neg_elo_diff))
    bad <- !is.finite(v) & is.finite(df$elo_diff)
    if (any(bad)) v[bad] <- -df$elo_diff[bad]
    df$neg_elo_diff <- v
  }
  if (!("abs_elo_diff" %in% nm)) {
    df$abs_elo_diff <- abs(df$elo_diff)
  } else {
    v <- suppressWarnings(as.numeric(df$abs_elo_diff))
    bad <- !is.finite(v) & is.finite(df$elo_diff)
    if (any(bad)) v[bad] <- abs(df$elo_diff[bad])
    df$abs_elo_diff <- v
  }

  # Backfill derived Opta differentials when home/away values exist (e.g. Lag-1 Predicted-XI)
  if (all(c("home_sum_epr", "away_sum_epr") %in% nm)) {
    hs <- suppressWarnings(as.numeric(df$home_sum_epr))
    as_ <- suppressWarnings(as.numeric(df$away_sum_epr))
    if (!("epr_diff" %in% nm)) {
      df$epr_diff <- hs - as_
    } else {
      ed <- suppressWarnings(as.numeric(df$epr_diff))
      bad <- !is.finite(ed) & is.finite(hs) & is.finite(as_)
      if (any(bad)) ed[bad] <- hs[bad] - as_[bad]
      df$epr_diff <- ed
    }
  }
  if (all(c("home_sum_panna", "away_sum_panna") %in% nm)) {
    hp <- suppressWarnings(as.numeric(df$home_sum_panna))
    ap <- suppressWarnings(as.numeric(df$away_sum_panna))
    if (!("panna_diff" %in% nm)) {
      df$panna_diff <- hp - ap
    } else {
      pd <- suppressWarnings(as.numeric(df$panna_diff))
      bad <- !is.finite(pd) & is.finite(hp) & is.finite(ap)
      if (any(bad)) pd[bad] <- hp[bad] - ap[bad]
      df$panna_diff <- pd
    }
  }
  if (all(c("home_roll_offsides_provoked", "away_roll_offsides_provoked") %in% nm)) {
    ho <- suppressWarnings(as.numeric(df$home_roll_offsides_provoked))
    ao <- suppressWarnings(as.numeric(df$away_roll_offsides_provoked))
    if (!("sum_high_line" %in% nm)) {
      df$sum_high_line <- ho + ao
    } else {
      shl <- suppressWarnings(as.numeric(df$sum_high_line))
      bad <- !is.finite(shl) & is.finite(ho) & is.finite(ao)
      if (any(bad)) shl[bad] <- ho[bad] + ao[bad]
      df$sum_high_line <- shl
    }
  }
  if (all(c("home_roll_op_xg_for", "away_roll_op_xg_for",
            "home_roll_op_xg_ag", "away_roll_op_xg_ag") %in% nm)) {
    h_f <- suppressWarnings(as.numeric(df$home_roll_op_xg_for))
    a_f <- suppressWarnings(as.numeric(df$away_roll_op_xg_for))
    h_a <- suppressWarnings(as.numeric(df$home_roll_op_xg_ag))
    a_a <- suppressWarnings(as.numeric(df$away_roll_op_xg_ag))
    if (!("tot_op_xg_matchup" %in% nm)) {
      df$tot_op_xg_matchup <- 0.5 * (h_f + a_a) + 0.5 * (a_f + h_a)
    } else {
      tx <- suppressWarnings(as.numeric(df$tot_op_xg_matchup))
      bad <- !is.finite(tx) & is.finite(h_f) & is.finite(a_f) & is.finite(h_a) & is.finite(a_a)
      if (any(bad)) tx[bad] <- 0.5 * (h_f[bad] + a_a[bad]) + 0.5 * (a_f[bad] + h_a[bad])
      df$tot_op_xg_matchup <- tx
    }
  }
  df
}

.corners_extract_mat <- function(df, cols) {
  n <- nrow(df)
  M <- matrix(0.0, nrow = n, ncol = length(cols))
  colnames(M) <- cols
  nm <- names(df)
  for (j in seq_along(cols)) {
    cn <- cols[j]
    if (cn %in% nm) {
      v <- suppressWarnings(as.numeric(df[[cn]]))
      v[!is.finite(v)] <- 0.0
      M[, j] <- v
    }
  }
  M
}

.corners_build_team_pair_mats <- function(df, stats_obj = NULL) {
  n <- nrow(df)
  nm <- names(df)
  sv <- function(cn) {
    if (cn %in% nm) suppressWarnings(as.numeric(df[[cn]])) else rep(NA_real_, n)
  }
  epr <- sv("epr_diff")
  elo <- sv("elo_diff")
  pan <- sv("panna_diff")
  hf <- .corners_extract_hf(df)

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
    pan_for   = pan,
    att_epr   = sv("home_sum_epr"),
    def_epr   = sv("away_sum_epr"),
    high_line = sv("sum_high_line"),
    tot_opxg  = sv("tot_op_xg_matchup"),
    is_home   = hf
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
    pan_for   = -pan,
    att_epr   = sv("away_sum_epr"),
    def_epr   = sv("home_sum_epr"),
    high_line = sv("sum_high_line"),
    tot_opxg  = sv("tot_op_xg_matchup"),
    is_home   = -hf
  )

  p <- ncol(Mh)
  if (is.null(stats_obj)) {
    Mb <- rbind(Mh, Ma)
    med <- vapply(seq_len(p), function(j) {
      ok <- is.finite(Mb[, j])
      if (any(ok)) mean(Mb[ok, j]) else 0.0
    }, numeric(1L))
    for (j in seq_len(p)) {
      bh <- !is.finite(Mh[, j])
      if (any(bh)) Mh[bh, j] <- med[j]
      ba <- !is.finite(Ma[, j])
      if (any(ba)) Ma[ba, j] <- med[j]
    }
    Mb <- rbind(Mh, Ma)
    sd_ <- vapply(seq_len(p), function(j) stats::sd(Mb[, j]), numeric(1L))
    sd_[!is.finite(sd_) | sd_ < 1e-6] <- 1.0
    stats_obj <- list(med = med, sd_ = sd_, colnames = colnames(Mh))
  } else {
    for (j in seq_len(p)) {
      bh <- !is.finite(Mh[, j])
      if (any(bh)) Mh[bh, j] <- stats_obj$med[j]
      ba <- !is.finite(Ma[, j])
      if (any(ba)) Ma[ba, j] <- stats_obj$med[j]
    }
  }
  Mh <- sweep(sweep(Mh, 2L, stats_obj$med, "-"), 2L, stats_obj$sd_, "/")
  Ma <- sweep(sweep(Ma, 2L, stats_obj$med, "-"), 2L, stats_obj$sd_, "/")
  Mh[] <- pmax(-4.0, pmin(4.0, Mh))
  Ma[] <- pmax(-4.0, pmin(4.0, Ma))
  list(Mh = Mh, Ma = Ma, stats = stats_obj, hf = hf)
}

.corners_build_sym_tot_mat <- function(df, tm, sym_stats = NULL) {
  n <- nrow(df)
  nm <- names(df)
  sv <- function(cn) {
    if (cn %in% nm) suppressWarnings(as.numeric(df[[cn]])) else rep(NA_real_, n)
  }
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
    keep[!is.finite(keep)] <- FALSE
    med <- vapply(seq_len(pe), function(j) {
      ok <- is.finite(extra[, j])
      if (any(ok)) mean(extra[ok, j]) else 0.0
    }, numeric(1L))
    for (j in seq_len(pe)) {
      b <- !is.finite(extra[, j])
      if (any(b)) extra[b, j] <- med[j]
    }
    sd_ <- vapply(seq_len(pe), function(j) stats::sd(extra[, j]), numeric(1L))
    sd_[!is.finite(sd_) | sd_ < 1e-6] <- 1.0
    sym_stats <- list(
      keep = keep, med = med, sd_ = sd_,
      colnames = c(colnames(S_base)[keep], colnames(extra))
    )
  } else {
    for (j in seq_len(pe)) {
      b <- !is.finite(extra[, j])
      if (any(b)) extra[b, j] <- sym_stats$med[j]
    }
  }
  extra <- sweep(sweep(extra, 2L, sym_stats$med, "-"), 2L, sym_stats$sd_, "/")
  extra[] <- pmax(-4.0, pmin(4.0, extra))
  X <- cbind(S_base[, sym_stats$keep, drop = FALSE], extra)
  list(X = X, stats = sym_stats)
}

.corners_fit_base <- function(tr) {
  cols <- .corners_base_cols()
  ot <- log(pmax(1.0, tr$lg_ewma))
  oh <- log(pmax(0.5, tr$bh_c))
  oa <- log(pmax(0.5, tr$ba_c))
  mt <- .corners_fit_nb_glm(.corners_extract_mat(tr, cols$f_tot), tr$tot_corners, ot, 55.0, 250.0)
  mh <- .corners_fit_nb_glm(.corners_extract_mat(tr, cols$f_h), tr$HC, oh, 10.5, 150.0)
  ma <- .corners_fit_nb_glm(.corners_extract_mat(tr, cols$f_a), tr$AC, oa, 10.5, 150.0)
  list(mt = mt, mh = mh, ma = ma, f_tot = cols$f_tot, f_h = cols$f_h, f_a = cols$f_a)
}

.corners_pred_base_host <- function(bm, df) {
  ot <- log(pmax(1.0, df$lg_ewma))
  oh <- log(pmax(0.5, df$bh_c))
  oa <- log(pmax(0.5, df$ba_c))
  mu_t <- .corners_pred_nb_glm(bm$mt, .corners_extract_mat(df, bm$f_tot), ot)
  mu_h <- .corners_pred_nb_glm(bm$mh, .corners_extract_mat(df, bm$f_h), oh)
  mu_a <- .corners_pred_nb_glm(bm$ma, .corners_extract_mat(df, bm$f_a), oa)
  list(mu_tot = 0.5 * (mu_t + mu_h + mu_a), mu_h = mu_h, mu_a = mu_a)
}

.corners_pred_base <- function(bm, df) {
  hf <- .corners_extract_hf(df)
  if (all(abs(hf - 1.0) < 1e-12)) {
    return(.corners_pred_base_host(bm, df))
  }
  pb_o <- .corners_pred_base_host(bm, df)
  pb_m <- .corners_pred_base_host(bm, mirror_corners_rows(df))
  a <- 0.5 * (1.0 + hf)
  list(
    mu_tot = a * pb_o$mu_tot + (1.0 - a) * pb_m$mu_tot,
    mu_h   = a * pb_o$mu_h   + (1.0 - a) * pb_m$mu_a,
    mu_a   = a * pb_o$mu_a   + (1.0 - a) * pb_m$mu_h
  )
}


#' Mirror Football Corners Feature Rows (Exact Home/Away Perspective Swap)
#'
#' Swaps all paired home/away Kalman, shot-to-corner, and Opta lineup features
#' (`c_h_* <-> c_a_*`, `off_h_* <-> off_a_*`, `sot_h_* <-> sot_a_*`,
#' `foul_h_* <-> foul_a_*`, `h_s2c_eb <-> a_s2c_eb`, `home_* <-> away_*`),
#' negates signed differentials (`elo_diff`, `neg_elo_diff`, `epr_diff`,
#' `panna_diff`, `home_field`), and leaves symmetric match totals and league
#' baselines (`abs_elo_diff`, `ktot_c_sum`, `ktot_s_sum`, `bh_c`, `ba_c`,
#' `lg_ewma`, `sum_high_line`, `tot_op_xg_matchup`) unchanged.
#'
#' @param df A `data.frame` or `data.table` of corners feature rows.
#' @return A `data.frame` with identical columns in the mirrored orientation.
#' @family match prediction
#' @export
mirror_corners_rows <- function(df) {
  df <- as.data.frame(df)
  out <- df
  nm <- names(df)

  swap_pair <- function(a, b) {
    if (a %in% nm && b %in% nm) {
      out[[a]] <<- df[[b]]
      out[[b]] <<- df[[a]]
    }
  }

  # 1. Swap paired Kalman, S2C, and raw corner/shot/foul columns
  pairs <- list(
    c("c_h_att", "c_a_att"), c("c_h_def", "c_a_def"),
    c("c_h_att_v", "c_a_att_v"), c("c_h_def_v", "c_a_def_v"),
    c("off_h_att", "off_a_att"), c("off_h_def", "off_a_def"),
    c("sot_h_att", "sot_a_att"), c("sot_h_def", "sot_a_def"),
    c("foul_h_att", "foul_a_att"), c("foul_h_def", "foul_a_def"),
    c("h_s2c_eb", "a_s2c_eb"),
    c("h_c_disp_eb", "a_c_disp_eb"),
    c("h_yc_eb", "a_yc_eb"),
    c("HC", "AC"), c("HS", "AS"), c("HST", "AST"),
    c("HF", "AF"), c("HY", "AY"), c("FTHG", "FTAG"),
    c("H_OFF", "A_OFF")
  )
  for (pr in pairs) swap_pair(pr[1L], pr[2L])

  # 2. Swap every paired home_* <-> away_* column
  for (hc in grep("^home_", nm, value = TRUE)) {
    ac <- sub("^home_", "away_", hc)
    if (ac %in% nm) swap_pair(hc, ac)
  }

  # 3. Negate signed home-perspective differentials & home_field (keep abs_elo_diff positive!)
  signed_cols <- c("elo_diff", "neg_elo_diff", "epr_diff", "panna_diff", "offense_diff", "defense_diff")
  for (sc in signed_cols) {
    if (sc %in% nm && is.numeric(df[[sc]])) {
      out[[sc]] <- -df[[sc]]
    }
  }
  if ("home_field" %in% nm && is.numeric(df[["home_field"]])) {
    out[["home_field"]] <- -df[["home_field"]]
  } else {
    out[["home_field"]] <- rep(-1.0, nrow(df))
  }

  out
}


.corners_run_nb_kalman_channel <- function(dt, col_h, col_a, prior_h, prior_a, r_obs,
                                           phi, q_match, init_v, season_decay = 0.76,
                                           season_v_add = 0.005, v_cap = 0.020,
                                           lg_halflife = 250.0) {
  n <- nrow(dt)
  w0 <- 20.0
  lg_decay <- exp(-log(2.0) / lg_halflife)
  teams <- sort(unique(c(dt$ht_key, dt$at_key)))
  lgs <- sort(unique(dt$league))
  t_idx_h <- match(dt$ht_key, teams)
  t_idx_a <- match(dt$at_key, teams)
  l_idx <- match(dt$league, lgs)
  szn_v <- as.integer(dt$season_end_year)
  yh_v <- suppressWarnings(as.numeric(dt[[col_h]]))
  ya_v <- suppressWarnings(as.numeric(dt[[col_a]]))

  nt <- length(teams)
  nl <- length(lgs)
  att <- rep(0.0, nt); att_v <- rep(init_v, nt)
  def <- rep(0.0, nt); def_v <- rep(init_v, nt)
  cnt <- rep(0.0, nt); last_s <- rep(0L, nt)
  team_lg <- rep(NA_character_, nt)
  lg_sh <- rep(0.0, nl); lg_sa <- rep(0.0, nl); lg_w <- rep(0.0, nl)

  bh <- numeric(n); ba <- numeric(n)
  h_att <- numeric(n); a_def <- numeric(n)
  a_att <- numeric(n); h_def <- numeric(n)
  min_n <- numeric(n)

  day_groups <- split(seq_len(n), as.character(dt$match_date))
  for (idxs in day_groups) {
    for (i in idxs) {
      ih <- t_idx_h[i]; ia <- t_idx_a[i]; il <- l_idx[i]; sz <- szn_v[i]
      w <- lg_w[il]
      bh[i] <- (lg_sh[il] + w0 * prior_h) / (w + w0)
      ba[i] <- (lg_sa[il] + w0 * prior_a) / (w + w0)

      ha <- att[ih]; hd <- def[ih]
      if (last_s[ih] != 0L && last_s[ih] != sz) {
        ha <- ha * season_decay; hd <- hd * season_decay
      }
      aa <- att[ia]; ad <- def[ia]
      if (last_s[ia] != 0L && last_s[ia] != sz) {
        aa <- aa * season_decay; ad <- ad * season_decay
      }
      h_att[i] <- ha * phi; a_def[i] <- ad * phi
      a_att[i] <- aa * phi; h_def[i] <- hd * phi
      min_n[i] <- min(cnt[ih], cnt[ia])
    }
    for (i in idxs) {
      yh <- yh_v[i]; ya <- ya_v[i]
      if (!is.finite(yh) || !is.finite(ya)) next
      ih <- t_idx_h[i]; ia <- t_idx_a[i]; il <- l_idx[i]; sz <- szn_v[i]
      if (last_s[ih] == 0L) {
        last_s[ih] <- sz
      } else if (last_s[ih] != sz) {
        att[ih] <- att[ih] * season_decay; def[ih] <- def[ih] * season_decay
        att_v[ih] <- min(att_v[ih] + season_v_add, v_cap)
        def_v[ih] <- min(def_v[ih] + season_v_add, v_cap)
        last_s[ih] <- sz
      }
      if (last_s[ia] == 0L) {
        last_s[ia] <- sz
      } else if (last_s[ia] != sz) {
        att[ia] <- att[ia] * season_decay; def[ia] <- def[ia] * season_decay
        att_v[ia] <- min(att_v[ia] + season_v_add, v_cap)
        def_v[ia] <- min(def_v[ia] + season_v_add, v_cap)
        last_s[ia] <- sz
      }
      att[ih] <- att[ih] * phi; def[ia] <- def[ia] * phi
      att_v[ih] <- (phi^2) * att_v[ih] + q_match
      def_v[ia] <- (phi^2) * def_v[ia] + q_match
      mu_hp <- max(0.5, bh[i] * exp(max(-0.55, min(0.55, att[ih] + def[ia]))))
      in_h <- (yh - mu_hp) / mu_hp
      sh <- att_v[ih] + def_v[ia] + (1.0 / mu_hp) + (1.0 / r_obs)
      kh <- att_v[ih] / sh; ka <- def_v[ia] / sh
      att[ih] <- max(-0.50, min(0.50, att[ih] + kh * in_h))
      def[ia] <- max(-0.50, min(0.50, def[ia] + ka * in_h))
      att_v[ih] <- max(0.002, att_v[ih] * (1.0 - kh))
      def_v[ia] <- max(0.002, def_v[ia] * (1.0 - ka))

      att[ia] <- att[ia] * phi; def[ih] <- def[ih] * phi
      att_v[ia] <- (phi^2) * att_v[ia] + q_match
      def_v[ih] <- (phi^2) * def_v[ih] + q_match
      mu_ap <- max(0.5, ba[i] * exp(max(-0.55, min(0.55, att[ia] + def[ih]))))
      in_a <- (ya - mu_ap) / mu_ap
      sa <- att_v[ia] + def_v[ih] + (1.0 / mu_ap) + (1.0 / r_obs)
      kaa <- att_v[ia] / sa; khd <- def_v[ih] / sa
      att[ia] <- max(-0.50, min(0.50, att[ia] + kaa * in_a))
      def[ih] <- max(-0.50, min(0.50, def[ih] + khd * in_a))
      att_v[ia] <- max(0.002, att_v[ia] * (1.0 - kaa))
      def_v[ih] <- max(0.002, def_v[ih] * (1.0 - khd))

      cnt[ih] <- cnt[ih] + 1.0; cnt[ia] <- cnt[ia] + 1.0
      team_lg[ih] <- dt$league[i]; team_lg[ia] <- dt$league[i]
      lg_sh[il] <- lg_sh[il] * lg_decay + yh
      lg_sa[il] <- lg_sa[il] * lg_decay + ya
      lg_w[il] <- lg_w[il] * lg_decay + 1.0
    }
  }
  lg_bh <- stats::setNames((lg_sh + w0 * prior_h) / (lg_w + w0), lgs)
  lg_ba <- stats::setNames((lg_sa + w0 * prior_a) / (lg_w + w0), lgs)
  list(
    bh = bh, ba = ba, h_att = h_att, a_def = a_def,
    a_att = a_att, h_def = h_def, min_n = min_n,
    state = list(
      teams = teams, att = stats::setNames(att, teams),
      def = stats::setNames(def, teams), cnt = stats::setNames(cnt, teams),
      last_s = stats::setNames(last_s, teams), team_lg = stats::setNames(team_lg, teams),
      lg_bh = lg_bh, lg_ba = lg_ba,
      prior_h = prior_h, prior_a = prior_a, phi = phi, season_decay = season_decay
    )
  )
}

.corners_run_total_kalman_channel <- function(dt, col_tot, prior_tot, r_obs, phi, q_match,
                                              init_v, season_decay = 0.75, season_v_add = 0.004,
                                              v_cap = 0.015, lg_halflife = 250.0) {
  n <- nrow(dt)
  w0 <- 20.0
  lg_decay <- exp(-log(2.0) / lg_halflife)
  teams <- sort(unique(c(dt$ht_key, dt$at_key)))
  lgs <- sort(unique(dt$league))
  t_idx_h <- match(dt$ht_key, teams)
  t_idx_a <- match(dt$at_key, teams)
  l_idx <- match(dt$league, lgs)
  szn_v <- as.integer(dt$season_end_year)
  y_v <- suppressWarnings(as.numeric(dt[[col_tot]]))
  nt <- length(teams); nl <- length(lgs)
  rt <- rep(0.0, nt); vt <- rep(init_v, nt); last_s <- rep(0L, nt)
  lg_s <- rep(0.0, nl); lg_w <- rep(0.0, nl)
  tot_sum <- numeric(n); b_arr <- numeric(n)
  day_groups <- split(seq_len(n), as.character(dt$match_date))
  for (idxs in day_groups) {
    for (i in idxs) {
      ih <- t_idx_h[i]; ia <- t_idx_a[i]; il <- l_idx[i]; sz <- szn_v[i]
      b_arr[i] <- (lg_s[il] + w0 * prior_tot) / (lg_w[il] + w0)
      rh <- if (last_s[ih] != 0L && last_s[ih] != sz) rt[ih] * season_decay else rt[ih]
      ra <- if (last_s[ia] != 0L && last_s[ia] != sz) rt[ia] * season_decay else rt[ia]
      tot_sum[i] <- (rh + ra) * phi
    }
    for (i in idxs) {
      y <- y_v[i]
      if (!is.finite(y)) next
      ih <- t_idx_h[i]; ia <- t_idx_a[i]; il <- l_idx[i]; sz <- szn_v[i]
      if (last_s[ih] == 0L) {
        last_s[ih] <- sz
      } else if (last_s[ih] != sz) {
        rt[ih] <- rt[ih] * season_decay; vt[ih] <- min(vt[ih] + season_v_add, v_cap); last_s[ih] <- sz
      }
      if (last_s[ia] == 0L) {
        last_s[ia] <- sz
      } else if (last_s[ia] != sz) {
        rt[ia] <- rt[ia] * season_decay; vt[ia] <- min(vt[ia] + season_v_add, v_cap); last_s[ia] <- sz
      }
      rt[ih] <- rt[ih] * phi; rt[ia] <- rt[ia] * phi
      vt[ih] <- (phi^2) * vt[ih] + q_match; vt[ia] <- (phi^2) * vt[ia] + q_match
      mu_p <- max(1.0, b_arr[i] * exp(max(-0.45, min(0.45, rt[ih] + rt[ia]))))
      inn <- (y - mu_p) / mu_p
      s <- vt[ih] + vt[ia] + (1.0 / mu_p) + (1.0 / r_obs)
      kh <- vt[ih] / s; ka <- vt[ia] / s
      rt[ih] <- max(-0.35, min(0.35, rt[ih] + kh * inn))
      rt[ia] <- max(-0.35, min(0.35, rt[ia] + ka * inn))
      vt[ih] <- max(0.001, vt[ih] * (1.0 - kh))
      vt[ia] <- max(0.001, vt[ia] * (1.0 - ka))
      lg_s[il] <- lg_s[il] * lg_decay + y; lg_w[il] <- lg_w[il] * lg_decay + 1.0
    }
  }
  list(
    tot_sum = tot_sum,
    state = list(
      rt = stats::setNames(rt, teams), last_s = stats::setNames(last_s, teams),
      phi = phi, season_decay = season_decay
    )
  )
}

.corners_run_causal_elo <- function(dt) {
  n <- nrow(dt)
  teams <- sort(unique(c(dt$ht_key, dt$at_key)))
  t_idx_h <- match(dt$ht_key, teams)
  t_idx_a <- match(dt$at_key, teams)
  szn_v <- as.integer(dt$season_end_year)
  hg_v <- suppressWarnings(as.numeric(dt$FTHG))
  ag_v <- suppressWarnings(as.numeric(dt$FTAG))
  nt <- length(teams)
  elo <- rep(1500.0, nt); last_s <- rep(0L, nt)
  eh_out <- numeric(n); ea_out <- numeric(n)
  day_groups <- split(seq_len(n), as.character(dt$match_date))
  for (idxs in day_groups) {
    for (i in idxs) {
      ih <- t_idx_h[i]; ia <- t_idx_a[i]; sz <- szn_v[i]
      eh <- elo[ih]; ea <- elo[ia]
      if (last_s[ih] != 0L && last_s[ih] != sz) eh <- 1500.0 + 0.75 * (eh - 1500.0)
      if (last_s[ia] != 0L && last_s[ia] != sz) ea <- 1500.0 + 0.75 * (ea - 1500.0)
      eh_out[i] <- eh; ea_out[i] <- ea
    }
    for (i in idxs) {
      hg <- hg_v[i]; ag <- ag_v[i]
      if (!is.finite(hg) || !is.finite(ag)) next
      ih <- t_idx_h[i]; ia <- t_idx_a[i]; sz <- szn_v[i]
      eh <- eh_out[i]; ea <- ea_out[i]
      sh <- if (hg > ag) 1.0 else if (hg == ag) 0.5 else 0.0
      ex <- 1.0 / (1.0 + 10.0^(-(eh + 55.0 - ea) / 400.0))
      k <- 20.0 * (1.0 + 0.25 * min(abs(hg - ag), 4.0))
      elo[ih] <- eh + k * (sh - ex); elo[ia] <- ea - k * (sh - ex)
      last_s[ih] <- sz; last_s[ia] <- sz
    }
  }
  list(
    elo_diff = (eh_out - ea_out) / 200.0,
    state = list(elo = stats::setNames(elo, teams), last_s = stats::setNames(last_s, teams))
  )
}

.corners_run_s2c <- function(dt) {
  n <- nrow(dt)
  teams <- sort(unique(c(dt$ht_key, dt$at_key)))
  t_idx_h <- match(dt$ht_key, teams)
  t_idx_a <- match(dt$at_key, teams)
  nt <- length(teams)
  t_c_for <- rep(0.0, nt); t_s_for <- rep(0.0, nt)
  out_h <- numeric(n); out_a <- numeric(n)
  hc <- suppressWarnings(as.numeric(dt$HC))
  ac <- suppressWarnings(as.numeric(dt$AC))
  hs <- suppressWarnings(as.numeric(dt$HS))
  as_v <- suppressWarnings(as.numeric(dt$AS))
  day_groups <- split(seq_len(n), as.character(dt$match_date))
  for (idxs in day_groups) {
    for (i in idxs) {
      ih <- t_idx_h[i]; ia <- t_idx_a[i]
      out_h[i] <- (t_c_for[ih] + 100.0 * 0.39) / (t_s_for[ih] + 100.0)
      out_a[i] <- (t_c_for[ia] + 100.0 * 0.39) / (t_s_for[ia] + 100.0)
    }
    for (i in idxs) {
      ih <- t_idx_h[i]; ia <- t_idx_a[i]
      if (is.finite(hc[i]) && is.finite(hs[i]) && hs[i] > 0) {
        t_c_for[ih] <- 0.96 * t_c_for[ih] + hc[i]
        t_s_for[ih] <- 0.96 * t_s_for[ih] + hs[i]
      }
      if (is.finite(ac[i]) && is.finite(as_v[i]) && as_v[i] > 0) {
        t_c_for[ia] <- 0.96 * t_c_for[ia] + ac[i]
        t_s_for[ia] <- 0.96 * t_s_for[ia] + as_v[i]
      }
    }
  }
  s2c_final <- stats::setNames((t_c_for + 100.0 * 0.39) / (t_s_for + 100.0), teams)
  list(h_s2c_eb = out_h, a_s2c_eb = out_a, state = list(s2c = s2c_final))
}

.corners_preview_fixtures <- function(fixtures_df, state) {
  fx <- as.data.frame(fixtures_df)
  nf <- nrow(fx)
  if (nf == 0L) return(fx)

  ht <- if ("ht_key" %in% names(fx)) as.character(fx$ht_key) else .corners_norm_team(fx$home_team)
  at <- if ("at_key" %in% names(fx)) as.character(fx$at_key) else .corners_norm_team(fx$away_team)
  lg <- if ("league" %in% names(fx)) as.character(fx$league) else rep("ENG", nf)
  szn <- if ("season_end_year" %in% names(fx)) {
    suppressWarnings(as.integer(fx$season_end_year))
  } else {
    md <- suppressWarnings(as.Date(substr(as.character(fx$match_date), 1L, 10L)))
    yr <- as.integer(format(md, "%Y"))
    mo <- as.integer(format(md, "%m"))
    ifelse(is.na(yr), max(state$kc$last_s, na.rm = TRUE), ifelse(mo >= 7L, yr + 1L, yr))
  }

  prev_ch <- function(st, keys, szns, field) {
    v <- unname(st[[field]][keys])
    ls <- unname(st$last_s[keys])
    v[is.na(v)] <- 0.0
    roll <- !is.na(ls) & ls != 0L & !is.na(szns) & ls != szns
    v[roll] <- v[roll] * st$season_decay
    v * st$phi
  }

  # League baselines: domestic league EWMA when known; for UEFA cups / cross-league
  # fixtures, symmetrically average both clubs' domestic league baselines (else pooled mean).
  kc_st <- state$kc
  pool_bh <- mean(kc_st$lg_bh, na.rm = TRUE)
  pool_ba <- mean(kc_st$lg_ba, na.rm = TRUE)
  if (!is.finite(pool_bh)) pool_bh <- kc_st$prior_h
  if (!is.finite(pool_ba)) pool_ba <- kc_st$prior_a

  bh_v <- unname(kc_st$lg_bh[lg])
  ba_v <- unname(kc_st$lg_ba[lg])
  miss_lg <- !is.finite(bh_v) | !is.finite(ba_v)
  if (any(miss_lg)) {
    hl <- unname(kc_st$team_lg[ht[miss_lg]])
    al <- unname(kc_st$team_lg[at[miss_lg]])
    bh_h <- unname(kc_st$lg_bh[hl]); bh_a <- unname(kc_st$lg_bh[al])
    ba_h <- unname(kc_st$lg_ba[hl]); ba_a <- unname(kc_st$lg_ba[al])
    bh_h[!is.finite(bh_h)] <- pool_bh; bh_a[!is.finite(bh_a)] <- pool_bh
    ba_h[!is.finite(ba_h)] <- pool_ba; ba_a[!is.finite(ba_a)] <- pool_ba
    bh_v[miss_lg] <- 0.5 * (bh_h + bh_a)
    ba_v[miss_lg] <- 0.5 * (ba_h + ba_a)
  }

  h_cnt <- unname(kc_st$cnt[ht]); h_cnt[is.na(h_cnt)] <- 0.0
  a_cnt <- unname(kc_st$cnt[at]); a_cnt[is.na(a_cnt)] <- 0.0

  elo_st <- state$elo
  eh <- unname(elo_st$elo[ht]); eh[is.na(eh)] <- 1500.0
  ea <- unname(elo_st$elo[at]); ea[is.na(ea)] <- 1500.0
  lsh <- unname(elo_st$last_s[ht]); lsa <- unname(elo_st$last_s[at])
  rh_e <- !is.na(lsh) & lsh != 0L & !is.na(szn) & lsh != szn
  ra_e <- !is.na(lsa) & lsa != 0L & !is.na(szn) & lsa != szn
  eh[rh_e] <- 1500.0 + 0.75 * (eh[rh_e] - 1500.0)
  ea[ra_e] <- 1500.0 + 0.75 * (ea[ra_e] - 1500.0)
  elo_d <- (eh - ea) / 200.0

  s2c_h <- unname(state$s2c$s2c[ht]); s2c_h[!is.finite(s2c_h)] <- 0.39
  s2c_a <- unname(state$s2c$s2c[at]); s2c_a[!is.finite(s2c_a)] <- 0.39

  fx$ht_key <- ht
  fx$at_key <- at
  fx$bh_c <- bh_v
  fx$ba_c <- ba_v
  fx$lg_ewma <- bh_v + ba_v
  fx$min_n_c <- pmin(h_cnt, a_cnt)

  fx$c_h_att <- prev_ch(state$kc, ht, szn, "att")
  fx$c_a_def <- prev_ch(state$kc, at, szn, "def")
  fx$c_a_att <- prev_ch(state$kc, at, szn, "att")
  fx$c_h_def <- prev_ch(state$kc, ht, szn, "def")

  fx$off_h_att <- prev_ch(state$koff, ht, szn, "att")
  fx$off_a_def <- prev_ch(state$koff, at, szn, "def")
  fx$off_a_att <- prev_ch(state$koff, at, szn, "att")
  fx$off_h_def <- prev_ch(state$koff, ht, szn, "def")

  fx$sot_h_att <- prev_ch(state$ksot, ht, szn, "att")
  fx$sot_a_def <- prev_ch(state$ksot, at, szn, "def")
  fx$sot_a_att <- prev_ch(state$ksot, at, szn, "att")
  fx$sot_h_def <- prev_ch(state$ksot, ht, szn, "def")

  fx$foul_h_att <- prev_ch(state$kfoul, ht, szn, "att")
  fx$foul_a_def <- prev_ch(state$kfoul, at, szn, "def")
  fx$foul_a_att <- prev_ch(state$kfoul, at, szn, "att")
  fx$foul_h_def <- prev_ch(state$kfoul, ht, szn, "def")

  fx$ktot_c_sum <- prev_ch(state$ktot_c, ht, szn, "rt") + prev_ch(state$ktot_c, at, szn, "rt")
  fx$ktot_s_sum <- prev_ch(state$ktot_s, ht, szn, "rt") + prev_ch(state$ktot_s, at, szn, "rt")

  fx$elo_diff <- elo_d
  fx$neg_elo_diff <- -elo_d
  fx$abs_elo_diff <- abs(elo_d)
  fx$h_s2c_eb <- s2c_h
  fx$a_s2c_eb <- s2c_a
  fx
}


#' Build Strictly Causal Football Corners Kalman, Elo, and Shot-to-Corner Features
#'
#' Runs strictly date-batched (`< match_date`) unclipped Negative-Binomial
#' Kalman filters for corners (`HC`, `AC`), off-target/blocked shots
#' (`HS - HST`, `AS - AST`), shots on target (`HST`, `AST`), fouls (`HF`, `AF`),
#' direct match total corners, and direct match total shots, plus causal Elo
#' and empirical-Bayes shot-to-corner conversion rates. Optionally previews
#' upcoming fixture rows against the final post-history states.
#'
#' @param matches_df Data frame or `data.table` of historical played matches
#'   containing `match_date`, `season_end_year`, `league`, `home_team`,
#'   `away_team`, `HC`, `AC` (and optionally `HS`, `AS`, `HST`, `AST`, `HF`,
#'   `AF`, `FTHG`, `FTAG`).
#' @param fixtures_df Optional data frame of upcoming fixtures (`match_date`,
#'   `league`, `home_team`, `away_team`) to preview from the final causal
#'   states.
#' @return A list with elements `history` (augmented `matches_df`), `fixtures`
#'   (augmented `fixtures_df` or `NULL`), and `state` (final causal filter
#'   states).
#' @family match prediction
#' @export
build_corners_causal_features <- function(matches_df, fixtures_df = NULL) {
  dt <- as.data.frame(matches_df)
  req <- c("match_date", "league", "home_team", "away_team", "HC", "AC")
  miss <- setdiff(req, names(dt))
  if (length(miss) > 0L) {
    cli::cli_abort("build_corners_causal_features(): missing required column(s): {paste(miss, collapse = ', ')}.")
  }

  dt$match_date <- as.Date(substr(as.character(dt$match_date), 1L, 10L))
  dt$HC <- suppressWarnings(as.numeric(dt$HC))
  dt$AC <- suppressWarnings(as.numeric(dt$AC))
  dt <- dt[!is.na(dt$match_date) & is.finite(dt$HC) & is.finite(dt$AC), , drop = FALSE]
  if (nrow(dt) == 0L) {
    cli::cli_abort("build_corners_causal_features(): 0 valid historical matches with finite HC/AC.")
  }

  if (!("season_end_year" %in% names(dt))) {
    yr <- as.integer(format(dt$match_date, "%Y"))
    mo <- as.integer(format(dt$match_date, "%m"))
    dt$season_end_year <- ifelse(mo >= 7L, yr + 1L, yr)
  } else {
    dt$season_end_year <- as.integer(dt$season_end_year)
  }
  dt$ht_key <- if ("ht_key" %in% names(dt)) as.character(dt$ht_key) else .corners_norm_team(dt$home_team)
  dt$at_key <- if ("at_key" %in% names(dt)) as.character(dt$at_key) else .corners_norm_team(dt$away_team)
  dt$league <- as.character(dt$league)

  ord <- order(dt$match_date, dt$league, dt$ht_key, dt$at_key)
  dt <- dt[ord, , drop = FALSE]
  rownames(dt) <- NULL

  num_or_na <- function(cn) {
    if (cn %in% names(dt)) suppressWarnings(as.numeric(dt[[cn]])) else rep(NA_real_, nrow(dt))
  }
  dt$HS <- num_or_na("HS"); dt$AS <- num_or_na("AS")
  dt$HST <- num_or_na("HST"); dt$AST <- num_or_na("AST")
  dt$HF <- num_or_na("HF"); dt$AF <- num_or_na("AF")
  dt$FTHG <- num_or_na("FTHG"); dt$FTAG <- num_or_na("FTAG")
  dt$tot_corners <- dt$HC + dt$AC
  dt$H_OFF <- pmax(0.0, dt$HS - dt$HST)
  dt$A_OFF <- pmax(0.0, dt$AS - dt$AST)
  dt$tot_shots <- dt$HS + dt$AS

  kc <- .corners_run_nb_kalman_channel(dt, "HC", "AC", 5.4, 4.4, 10.5, 0.992, 0.00012, 0.009, 0.76, 0.005, 0.018, 250.0)
  koff <- .corners_run_nb_kalman_channel(dt, "H_OFF", "A_OFF", 8.8, 7.3, 14.0, 0.990, 0.00020, 0.012, 0.76, 0.006, 0.022, 250.0)
  ksot <- .corners_run_nb_kalman_channel(dt, "HST", "AST", 4.7, 3.9, 10.0, 0.990, 0.00020, 0.010, 0.76, 0.005, 0.020, 250.0)
  kfoul <- .corners_run_nb_kalman_channel(dt, "HF", "AF", 11.5, 11.8, 18.0, 0.990, 0.00015, 0.008, 0.76, 0.004, 0.016, 250.0)
  ktot_c <- .corners_run_total_kalman_channel(dt, "tot_corners", 9.8, 55.0, 0.992, 0.00012, 0.006, 0.75, 0.004, 0.015, 250.0)
  ktot_s <- .corners_run_total_kalman_channel(dt, "tot_shots", 24.7, 35.0, 0.990, 0.00015, 0.008, 0.75, 0.004, 0.015, 250.0)
  elo <- .corners_run_causal_elo(dt)
  s2c <- .corners_run_s2c(dt)

  dt$bh_c <- kc$bh; dt$ba_c <- kc$ba
  dt$lg_ewma <- kc$bh + kc$ba
  dt$min_n_c <- kc$min_n
  dt$c_h_att <- kc$h_att; dt$c_a_def <- kc$a_def
  dt$c_a_att <- kc$a_att; dt$c_h_def <- kc$h_def
  dt$off_h_att <- koff$h_att; dt$off_a_def <- koff$a_def
  dt$off_a_att <- koff$a_att; dt$off_h_def <- koff$h_def
  dt$sot_h_att <- ksot$h_att; dt$sot_a_def <- ksot$a_def
  dt$sot_a_att <- ksot$a_att; dt$sot_h_def <- ksot$h_def
  dt$foul_h_att <- kfoul$h_att; dt$foul_a_def <- kfoul$a_def
  dt$foul_a_att <- kfoul$a_att; dt$foul_h_def <- kfoul$h_def
  dt$ktot_c_sum <- ktot_c$tot_sum
  dt$ktot_s_sum <- ktot_s$tot_sum
  dt$elo_diff <- elo$elo_diff
  dt$neg_elo_diff <- -elo$elo_diff
  dt$abs_elo_diff <- abs(elo$elo_diff)
  dt$h_s2c_eb <- s2c$h_s2c_eb
  dt$a_s2c_eb <- s2c$a_s2c_eb

  state <- list(
    kc = kc$state, koff = koff$state, ksot = ksot$state,
    kfoul = kfoul$state, ktot_c = ktot_c$state, ktot_s = ktot_s$state,
    elo = elo$state, s2c = s2c$state
  )

  fx_out <- if (!is.null(fixtures_df)) .corners_preview_fixtures(fixtures_df, state) else NULL
  list(history = dt, fixtures = fx_out, state = state)
}


#' Fit Exact Home/Away Mirrored Dual-Head Sparse Elastic-Net Football Corners Model
#'
#' Fits the Wave 3 Football Corners model (`h5_dual_head_sym_tot_enet_residual`):
#' a Corners v2 Pure-Fundamentals NB-GLM 50/50 ensemble blended with two exact
#' home/away mirror-symmetric Elastic-Net heads:
#' (1) a 2x H/A-mirrored sparse Elastic-Net team-corner Poisson GLM combining
#' causal Kalman corners/shots/fouls, shot-to-corner EB, Confirmed-XI Opta
#' crosses/box touches/blocks/clearances/aerials, open-play xG, and EPR
#' dominance, and
#' (2) a strictly symmetric total-corners sparse Elastic-Net Poisson residual
#' GLM (`offset = log(mu_base_tot)`) combining `0.5 * (Mh + Ma)` plus
#' trailing-favorite mismatch and wing-cross/box-touch style-clash interactions.
#' Hyperparameters and blend weights `(w_team, w_sym)` are selected strictly via
#' leave-one-season-out (LOSO) CV minimizing `0.5 * t_all + max_season_t`
#' (max-Sharpe worst-season ISO match-week cluster-t). Falls back gracefully
#' to `corners_v2_kalman_nb` if `glmnet` is unavailable or `use_enet = FALSE`.
#'
#' @param train_df Data frame or `data.table` of historical played matches with
#'   `HC`, `AC`, causal Kalman/Elo features, and optional Opta lineup/skill
#'   features.
#' @param min_matches Minimum causal corner match count (`min_n_c`) to include
#'   a training row (default `8L`; ignored if `min_n_c` is absent).
#' @param alpha_grid Numeric vector of Head 1 Elastic-Net mixing values (default
#'   `c(0.05, 0.15, 0.35)`).
#' @param lambda_grid Decreasing numeric vector of Head 1 regularization penalties
#'   (default `c(0.08, 0.04, 0.02, 0.01, 0.005)`).
#' @param w_grid Numeric vector of Stage 1 candidate blend weights on the
#'   mirrored team-corner head (default `c(0.15, 0.25, 0.35, 0.50, 0.65)`).
#' @param sym_alpha_grid Numeric vector of Head 2 symmetric total-corners
#'   Elastic-Net mixing values (default `c(0.25, 0.50)`).
#' @param sym_lambda_grid Decreasing numeric vector of Head 2 regularization
#'   penalties (default `c(0.20, 0.12, 0.08, 0.05)`).
#' @param w_team_grid Numeric vector of Stage 2 blend weights on Head 1 team
#'   corners (default `c(0.15, 0.25, 0.35)` when `w_grid` is default, otherwise
#'   inherits `w_grid`).
#' @param w_sym_grid Numeric vector of Stage 2 blend weights on Head 2 symmetric
#'   total-corners residual (default `c(0.00, 0.25, 0.40, 0.55)`).
#' @param max_cv_seasons Maximum number of most recent full seasons used as
#'   LOSO CV folds (default `4L`).
#' @param min_season_n Minimum matches for a season to qualify as a full LOSO
#'   CV fold (default `200L`; automatically relaxed on small test fixtures).
#' @param use_enet Logical; if `FALSE` (or if `glmnet` is not installed), fits
#'   only the `corners_v2_kalman_nb` base ensemble with `best_w = 0`.
#' @return Object of class `"panna_corners_mirrored_enet"`.
#' @family match prediction
#' @export
fit_corners_mirrored_enet <- function(train_df,
                                      min_matches = 8L,
                                      alpha_grid = c(0.05, 0.15, 0.35),
                                      lambda_grid = c(0.08, 0.04, 0.02, 0.01, 0.005),
                                      w_grid = c(0.15, 0.25, 0.35, 0.50, 0.65),
                                      sym_alpha_grid = c(0.25, 0.50),
                                      sym_lambda_grid = c(0.20, 0.12, 0.08, 0.05),
                                      w_team_grid = NULL,
                                      w_sym_grid = c(0.00, 0.25, 0.40, 0.55),
                                      max_cv_seasons = 4L,
                                      min_season_n = 200L,
                                      use_enet = TRUE) {
  if (is.null(w_team_grid)) {
    w_team_grid <- if (missing(w_grid)) c(0.15, 0.25, 0.35) else w_grid
  }
  tr <- .corners_prep_df(train_df)
  if (!all(c("HC", "AC") %in% names(tr))) {
    cli::cli_abort("fit_corners_mirrored_enet(): train_df must contain numeric HC and AC columns.")
  }
  tr$HC <- suppressWarnings(as.numeric(tr$HC))
  tr$AC <- suppressWarnings(as.numeric(tr$AC))
  if (!("tot_corners" %in% names(tr))) {
    tr$tot_corners <- tr$HC + tr$AC
  } else {
    tr$tot_corners <- suppressWarnings(as.numeric(tr$tot_corners))
    bad_tc <- !is.finite(tr$tot_corners)
    if (any(bad_tc)) tr$tot_corners[bad_tc] <- tr$HC[bad_tc] + tr$AC[bad_tc]
  }

  ok <- is.finite(tr$HC) & is.finite(tr$AC) & is.finite(tr$tot_corners) &
    tr$HC >= 0 & tr$AC >= 0
  if ("min_n_c" %in% names(tr) && is.finite(min_matches) && min_matches > 0L) {
    mn <- suppressWarnings(as.numeric(tr$min_n_c))
    ok <- ok & is.finite(mn) & mn >= as.numeric(min_matches)
  }
  tr <- tr[ok, , drop = FALSE]
  n <- nrow(tr)
  if (n < 30L) {
    cli::cli_abort("fit_corners_mirrored_enet(): need at least 30 valid matches after filtering, got {n}.")
  }

  seasons <- if ("season_end_year" %in% names(tr)) {
    suppressWarnings(as.integer(tr$season_end_year))
  } else {
    rep(1L, n)
  }
  match_dates <- if ("match_date" %in% names(tr)) {
    suppressWarnings(as.Date(substr(as.character(tr$match_date), 1L, 10L)))
  } else {
    as.Date("2022-01-01") + seq_len(n)
  }
  mw <- format(match_dates, "%G-W%V")
  mw[is.na(mw)] <- as.character(seq_len(n))[is.na(mw)]
  y_int <- as.integer(round(tr$tot_corners))

  # Fit full Corners v2 baseline ensemble
  bm_full <- .corners_fit_base(tr)
  pb_in <- .corners_pred_base_host(bm_full, tr)
  r_base <- .corners_fit_mle_r(y_int, pb_in$mu_tot)

  can_enet <- isTRUE(use_enet) && requireNamespace("glmnet", quietly = TRUE)
  if (!can_enet) {
    if (isTRUE(use_enet)) {
      cli::cli_warn("Package {.pkg glmnet} unavailable; falling back to corners_v2_kalman_nb base ensemble.")
    }
    tm_full <- .corners_build_team_pair_mats(tr, NULL)
    return(structure(
      list(
        name = "corners_v2_kalman_nb",
        model_version = "corners_v2_kalman_nb",
        bm_full = bm_full,
        tm_stats = tm_full$stats,
        sym_stats = NULL,
        glm_fit = NULL,
        sym_fit = NULL,
        enet_active = FALSE,
        best_alpha = NA_real_,
        best_lam = NA_real_,
        best_sym_alp = NA_real_,
        best_sym_lam = NA_real_,
        best_w = 0.0,
        best_wt = 0.0,
        best_ws = 0.0,
        r_tot = r_base,
        r_base = r_base,
        cv_seasons = integer(0),
        cv_score = NA_real_,
        cv_delta_ll = 0.0,
        n_train = n,
        feature_names = tm_full$stats$colnames
      ),
      class = "panna_corners_mirrored_enet"
    ))
  }

  # Build LOSO CV folds across eligible recent full seasons (3-fold fallback for small fixtures)
  s_tab <- table(seasons[!is.na(seasons)])
  eff_min_s <- min(as.integer(min_season_n), max(10L, as.integer(floor(0.10 * n))))
  full_seasons <- sort(as.integer(names(s_tab)[s_tab >= eff_min_s]))
  cv_seasons <- if (length(full_seasons) >= 2L) {
    utils::tail(full_seasons, as.integer(max_cv_seasons))
  } else {
    integer(0)
  }

  if (length(cv_seasons) >= 2L) {
    fold_va_list <- lapply(cv_seasons, function(s) which(seasons == s))
  } else {
    ord_idx <- order(match_dates)
    f_assign <- cut(seq_len(n), breaks = 3L, labels = FALSE)
    fold_va_list <- lapply(1:3, function(f) ord_idx[f_assign == f])
  }

  folds <- lapply(fold_va_list, function(va) {
    tr_idx <- setdiff(seq_len(n), va)
    tr_f <- tr[tr_idx, , drop = FALSE]
    va_f <- tr[va, , drop = FALSE]
    bm_f <- .corners_fit_base(tr_f)
    pb_tr <- .corners_pred_base_host(bm_f, tr_f)$mu_tot
    pb_va <- .corners_pred_base_host(bm_f, va_f)$mu_tot
    tm_tr <- .corners_build_team_pair_mats(tr_f, NULL)
    tm_va <- .corners_build_team_pair_mats(va_f, tm_tr$stats)
    sm_tr <- .corners_build_sym_tot_mat(tr_f, tm_tr, NULL)
    sm_va <- .corners_build_sym_tot_mat(va_f, tm_va, sm_tr$stats)
    list(
      va = va,
      pb_tr = pb_tr,
      pb_va = pb_va,
      X_pool = rbind(tm_tr$Mh, tm_tr$Ma),
      y_pool = c(tr_f$HC, tr_f$AC),
      o_pool = c(log(pmax(0.5, tr_f$bh_c)), log(pmax(0.5, tr_f$ba_c))),
      Mh_va = tm_va$Mh,
      Ma_va = tm_va$Ma,
      oh_va = log(pmax(0.5, va_f$bh_c)),
      oa_va = log(pmax(0.5, va_f$ba_c)),
      Xs_tr = sm_tr$X,
      y_tot_tr = tr_f$tot_corners,
      Xs_va = sm_va$X
    )
  })

  cv_idx <- unlist(fold_va_list, use.names = FALSE)
  n_cv <- length(cv_idx)
  cv_pos_by_fold <- lapply(fold_va_list, function(va) match(va, cv_idx))
  y_cv <- y_int[cv_idx]
  mw_cv <- mw[cv_idx]

  oof_base <- numeric(n_cv)
  for (fi in seq_along(folds)) {
    oof_base[cv_pos_by_fold[[fi]]] <- folds[[fi]]$pb_va
  }
  r_cv <- .corners_fit_mle_r(y_cv, oof_base)
  ll_base <- -stats::dnbinom(y_cv, size = r_cv, mu = oof_base, log = TRUE)

  # Stage 1: Select Head 1 (Mirrored Team-Corner Elastic-Net)
  K <- length(lambda_grid)
  best_t_score <- Inf
  best_alpha <- alpha_grid[min(2L, length(alpha_grid))]
  best_k <- min(2L, K)
  oof_team_best <- oof_base

  for (alp in alpha_grid) {
    oof_m <- matrix(0.0, nrow = n_cv, ncol = K)
    for (fi in seq_along(folds)) {
      fl <- folds[[fi]]
      pos <- cv_pos_by_fold[[fi]]
      gf <- glmnet::glmnet(
        x = fl$X_pool, y = fl$y_pool, offset = fl$o_pool,
        family = "poisson", alpha = alp, lambda = lambda_grid,
        standardize = FALSE
      )
      ph <- stats::predict(gf, newx = fl$Mh_va, newoffset = fl$oh_va, s = lambda_grid, type = "response")
      pa <- stats::predict(gf, newx = fl$Ma_va, newoffset = fl$oa_va, s = lambda_grid, type = "response")
      oof_m[pos, ] <- ph + pa
    }
    for (k in seq_len(K)) {
      for (w in w_grid) {
        mu_b <- (1.0 - w) * oof_base + w * oof_m[, k]
        d <- -stats::dnbinom(y_cv, size = r_cv, mu = mu_b, log = TRUE) - ll_base
        t_all <- .corners_cluster_t(d, mw_cv)
        t_max <- max(vapply(cv_pos_by_fold, function(ix) .corners_cluster_t(d[ix], mw_cv[ix]), numeric(1L)))
        score <- 0.5 * t_all + t_max
        if (is.finite(score) && score < best_t_score) {
          best_t_score <- score
          best_alpha <- alp
          best_k <- k
          oof_team_best <- oof_m[, k]
        }
      }
    }
  }

  # Stage 2: Select Head 2 (Symmetric Total-Corners Residual Elastic-Net) & dual-head blend
  Ks <- length(sym_lambda_grid)
  best_score <- Inf
  best_sym_alp <- sym_alpha_grid[1L]
  best_sym_k <- min(2L, Ks)
  best_wt <- w_team_grid[1L]
  best_ws <- 0.0
  best_oof <- oof_base
  best_cv_dll <- 0.0

  for (salp in sym_alpha_grid) {
    oof_s <- matrix(0.0, nrow = n_cv, ncol = Ks)
    for (fi in seq_along(folds)) {
      fl <- folds[[fi]]
      pos <- cv_pos_by_fold[[fi]]
      gs <- glmnet::glmnet(
        x = fl$Xs_tr, y = fl$y_tot_tr, offset = log(pmax(1.0, fl$pb_tr)),
        family = "poisson", alpha = salp, lambda = sym_lambda_grid,
        standardize = FALSE
      )
      oof_s[pos, ] <- stats::predict(
        gs, newx = fl$Xs_va, newoffset = log(pmax(1.0, fl$pb_va)),
        s = sym_lambda_grid, type = "response"
      )
    }
    for (ks in seq_len(Ks)) {
      for (wt in w_team_grid) {
        for (ws in w_sym_grid) {
          wb <- 1.0 - wt - ws
          if (wb < 0.10 - 1e-9) next
          mu_b <- wb * oof_base + wt * oof_team_best + ws * oof_s[, ks]
          d <- -stats::dnbinom(y_cv, size = r_cv, mu = mu_b, log = TRUE) - ll_base
          t_all <- .corners_cluster_t(d, mw_cv)
          t_max <- max(vapply(cv_pos_by_fold, function(ix) .corners_cluster_t(d[ix], mw_cv[ix]), numeric(1L)))
          score <- 0.5 * t_all + t_max
          if (is.finite(score) && score < best_score) {
            best_score <- score
            best_sym_alp <- salp
            best_sym_k <- ks
            best_wt <- wt
            best_ws <- ws
            best_oof <- mu_b
            best_cv_dll <- mean(d)
          }
        }
      }
    }
  }

  best_lam <- lambda_grid[best_k]
  best_sym_lam <- sym_lambda_grid[best_sym_k]
  tm_full <- .corners_build_team_pair_mats(tr, NULL)
  sm_full <- .corners_build_sym_tot_mat(tr, tm_full, NULL)

  full_fit <- glmnet::glmnet(
    x = rbind(tm_full$Mh, tm_full$Ma),
    y = c(tr$HC, tr$AC),
    offset = c(log(pmax(0.5, tr$bh_c)), log(pmax(0.5, tr$ba_c))),
    family = "poisson", alpha = best_alpha,
    lambda = lambda_grid[seq_len(best_k)], standardize = FALSE
  )
  sym_fit <- glmnet::glmnet(
    x = sm_full$X,
    y = tr$tot_corners,
    offset = log(pmax(1.0, pb_in$mu_tot)),
    family = "poisson", alpha = best_sym_alp,
    lambda = sym_lambda_grid[seq_len(best_sym_k)], standardize = FALSE
  )
  r_tot <- .corners_fit_mle_r(y_cv, best_oof)

  structure(
    list(
      name = "h5_dual_head_sym_tot_enet_residual",
      model_version = "corners_v3_kalman_nb_dual_head_enet",
      bm_full = bm_full,
      tm_stats = tm_full$stats,
      sym_stats = sm_full$stats,
      glm_fit = full_fit,
      sym_fit = sym_fit,
      enet_active = TRUE,
      best_alpha = best_alpha,
      best_lam = best_lam,
      best_sym_alp = best_sym_alp,
      best_sym_lam = best_sym_lam,
      best_w = best_wt,
      best_wt = best_wt,
      best_ws = best_ws,
      r_tot = r_tot,
      r_base = r_base,
      cv_seasons = cv_seasons,
      cv_score = best_score,
      cv_delta_ll = best_cv_dll,
      n_train = n,
      feature_names = tm_full$stats$colnames,
      sym_feature_names = sm_full$stats$colnames
    ),
    class = "panna_corners_mirrored_enet"
  )
}


#' Predict Football Corners with the Mirrored Elastic-Net Team-Corner Model
#'
#' Scores upcoming or historical fixtures using a fitted
#' `"panna_corners_mirrored_enet"` object, returning expected home, away, and
#' total corners plus exact Negative-Binomial O/U (8.5, 9.5, 10.5, 11.5, 12.5)
#' and 3-way (`<=9`, `10-12`, `>=13`) probabilities. Preserves exact home/away
#' mirror symmetry (tolerance `< 1e-12`) across all `home_field` values
#' (`+1` home, `0` neutral, `-1` mirrored) and falls back cleanly to the
#' `corners_v2_kalman_nb` base ensemble when `glmnet` or Opta features are
#' absent.
#'
#' @param model Fitted `"panna_corners_mirrored_enet"` object from
#'   [fit_corners_mirrored_enet()].
#' @param newdata Data frame or `data.table` of matches to score.
#' @return A `data.frame` with columns `match_id`, `exp_home_corners`,
#'   `exp_away_corners`, `exp_total_corners`, `r_tot`, `prob_over_85`,
#'   `prob_over_95`, `prob_over_105`, `prob_over_115`, `prob_over_125`,
#'   `prob_3way_u10`, `prob_3way_10_12`, `prob_3way_o12`, `enet_applied`, and
#'   `model_version`.
#' @family match prediction
#' @export
predict_corners_mirrored_enet <- function(model, newdata) {
  if (!inherits(model, "panna_corners_mirrored_enet")) {
    cli::cli_abort("{.arg model} must be a {.cls panna_corners_mirrored_enet} object.")
  }

  df <- .corners_prep_df(newdata)
  n <- nrow(df)
  if (n == 0L) {
    return(data.frame(
      match_id = character(0),
      exp_home_corners = numeric(0),
      exp_away_corners = numeric(0),
      exp_total_corners = numeric(0),
      r_tot = numeric(0),
      prob_over_85 = numeric(0),
      prob_over_95 = numeric(0),
      prob_over_105 = numeric(0),
      prob_over_115 = numeric(0),
      prob_over_125 = numeric(0),
      prob_3way_u10 = numeric(0),
      prob_3way_10_12 = numeric(0),
      prob_3way_o12 = numeric(0),
      enet_applied = logical(0),
      model_version = character(0),
      stringsAsFactors = FALSE
    ))
  }

  pb <- .corners_pred_base(model$bm_full, df)
  hf <- .corners_extract_hf(df)

  enet_applied <- FALSE
  wt <- 0.0
  ws <- 0.0
  mh_m <- pb$mu_h
  ma_m <- pb$mu_a
  mt_s <- pb$mu_tot
  r_val <- model$r_base
  ver <- "corners_v2_kalman_nb"

  if (isTRUE(model$enet_active) && !is.null(model$glm_fit) &&
      requireNamespace("glmnet", quietly = TRUE)) {
    tm <- .corners_build_team_pair_mats(df, model$tm_stats)
    # Effective H/A baseline offsets obey exact mirror symmetry across hf in [-1, 1]:
    # hf = +1 -> (bh_c, ba_c), hf = -1 -> (ba_c, bh_c), hf = 0 -> (0.5*(bh_c+ba_c), 0.5*(bh_c+ba_c))
    b_mid <- 0.5 * (df$bh_c + df$ba_c)
    b_half <- 0.5 * (df$bh_c - df$ba_c)
    bh_eff <- pmax(0.5, b_mid + hf * b_half)
    ba_eff <- pmax(0.5, b_mid - hf * b_half)
    oh <- log(bh_eff)
    oa <- log(ba_eff)

    enet_res <- tryCatch({
      mh_pred <- as.numeric(stats::predict(model$glm_fit, newx = tm$Mh, newoffset = oh, s = model$best_lam, type = "response"))
      ma_pred <- as.numeric(stats::predict(model$glm_fit, newx = tm$Ma, newoffset = oa, s = model$best_lam, type = "response"))
      mt_pred <- pb$mu_tot
      has_sym <- !is.null(model$sym_fit) && !is.null(model$sym_stats) &&
        is.finite(model$best_ws) && model$best_ws > 0.0
      if (has_sym) {
        sm <- .corners_build_sym_tot_mat(df, tm, model$sym_stats)
        mt_pred <- as.numeric(stats::predict(
          model$sym_fit, newx = sm$X, newoffset = log(pmax(1.0, pb$mu_tot)),
          s = model$best_sym_lam, type = "response"
        ))
      }
      list(mh = mh_pred, ma = ma_pred, mt = mt_pred, has_sym = has_sym)
    }, error = function(e) {
      cli::cli_warn("Mirrored Elastic-Net corners head failed ({conditionMessage(e)}); falling back to corners_v2_kalman_nb.")
      NULL
    })

    if (!is.null(enet_res) && all(is.finite(enet_res$mh)) &&
        all(is.finite(enet_res$ma)) && all(is.finite(enet_res$mt))) {
      mh_m <- enet_res$mh
      ma_m <- enet_res$ma
      mt_s <- enet_res$mt
      wt <- if (!is.null(model$best_wt) && is.finite(model$best_wt)) model$best_wt else model$best_w
      ws <- if (isTRUE(enet_res$has_sym)) model$best_ws else 0.0
      r_val <- model$r_tot
      ver <- model$model_version
      enet_applied <- TRUE
    }
  }

  wb <- 1.0 - wt - ws
  mu_tot <- pmax(0.5, wb * pb$mu_tot + wt * (mh_m + ma_m) + ws * mt_s)
  mh_raw <- pmax(0.1, (1.0 - wt) * pb$mu_h + wt * mh_m)
  ma_raw <- pmax(0.1, (1.0 - wt) * pb$mu_a + wt * ma_m)
  if (ws > 0.0) {
    sc <- mu_tot / pmax(0.5, mh_raw + ma_raw)
    mu_h <- pmax(0.1, mh_raw * sc)
    mu_a <- pmax(0.1, ma_raw * sc)
  } else {
    mu_h <- mh_raw
    mu_a <- ma_raw
  }
  r_tot <- rep(as.numeric(r_val), n)

  p_le_8 <- stats::pnbinom(8L, size = r_tot, mu = mu_tot)
  p_le_9 <- stats::pnbinom(9L, size = r_tot, mu = mu_tot)
  p_le_10 <- stats::pnbinom(10L, size = r_tot, mu = mu_tot)
  p_le_11 <- stats::pnbinom(11L, size = r_tot, mu = mu_tot)
  p_le_12 <- stats::pnbinom(12L, size = r_tot, mu = mu_tot)

  mid_col <- if ("match_id" %in% names(df)) as.character(df$match_id) else as.character(seq_len(n))

  data.frame(
    match_id = mid_col,
    exp_home_corners = mu_h,
    exp_away_corners = mu_a,
    exp_total_corners = mu_tot,
    r_tot = r_tot,
    prob_over_85 = 1.0 - p_le_8,
    prob_over_95 = 1.0 - p_le_9,
    prob_over_105 = 1.0 - p_le_10,
    prob_over_115 = 1.0 - p_le_11,
    prob_over_125 = 1.0 - p_le_12,
    prob_3way_u10 = p_le_9,
    prob_3way_10_12 = pmax(0.0, p_le_12 - p_le_9),
    prob_3way_o12 = 1.0 - p_le_12,
    enet_applied = rep(enet_applied, n),
    model_version = rep(ver, n),
    stringsAsFactors = FALSE
  )
}
