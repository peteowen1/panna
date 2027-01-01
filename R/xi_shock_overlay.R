#' Strictly Causal T-60m Confirmed-XI Shock Features & 1X2 Overlay
#'
#' Production helpers for computing strictly leak-free (`< match_date`,
#' `is_starter == TRUE`, equal weight per starter) T-60m confirmed starting-XI
#' shock features and applying an exact Home<->Away symmetric multinomial-logit
#' overlay to pre-lineup 1X2 probabilities:
#' \enumerate{
#'   \item [compute_causal_xi_shock_features()]: attaches strictly prior
#'     (`snapshot_date < match_date`) weekly EPR, weekly PSR/OSR/DSR, and
#'     empirical-Bayes GK PSxG-GA (`gsaa`), computes team rolling EWMA expected
#'     XIs and lineup turnover, and outputs antisymmetric `diff_*` and symmetric
#'     `sum_*` shock features.
#'   \item [apply_xi_shock_1x2_overlay()]: applies the frozen Euro-10
#'     pre-holdout (`< 2025-07-01`) Home<->Away symmetric T-60m XI-shock overlay
#'     to `(prob_H, prob_D, prob_A)`. Validated on the locked `>= 2025-07-01`
#'     holdout (`-29.7 bps` 3-way LL vs T-24h pre-lineup baseline; `-32.6 bps`
#'     vs Betfair Open).
#' }
#'
#' @name xi-shock-overlay
NULL

# Frozen Euro-10 pre-holdout (< 2025-07-01, L2 = 30.0) T-60m Confirmed-XI
# 1X2 multinomial-logit overlay parameters.
# Diff features are centered at 0 to guarantee exact analytical Home<->Away
# antisymmetry (swap H<->A -> exact prob_H <-> prob_A, prob_D unchanged < 1e-12).
.PANNA_XI_SHOCK_1X2_PARAMS <- list(
  t24 = list(
    w_diff = c(
      diff_shk_xi_psr = 0.065261,
      diff_shk_xi_epr_def = 0.028836,
      diff_shk_xi_gk_gsaa = 0.037202,
      diff_xi_turnover = -0.017324
    ),
    w_sym = c(
      sum_xi_turnover = -0.001454
    ),
    xs_d = c(
      diff_shk_xi_psr = 0.168813,
      diff_shk_xi_epr_def = 0.005944,
      diff_shk_xi_gk_gsaa = 0.117964,
      diff_xi_turnover = 0.197844
    ),
    xm_s = c(sum_xi_turnover = 0.457782),
    xs_s = c(sum_xi_turnover = 0.230972)
  ),
  e2 = list(
    w_diff = c(
      diff_shk_xi_psr = 0.027150,
      diff_shk_xi_epr_def = 0.027628,
      diff_shk_xi_gk_gsaa = 0.036872,
      diff_xi_turnover = -0.017144
    ),
    w_sym = c(
      sum_xi_turnover = -0.000369
    ),
    xs_d = c(
      diff_shk_xi_psr = 0.168813,
      diff_shk_xi_epr_def = 0.005944,
      diff_shk_xi_gk_gsaa = 0.117964,
      diff_xi_turnover = 0.197844
    ),
    xm_s = c(sum_xi_turnover = 0.457782),
    xs_s = c(sum_xi_turnover = 0.230972)
  ),
  open_market = list(
    w_diff = c(
      diff_shk_xi_psr = 0.058305,
      diff_shk_xi_epr_def = 0.027080,
      diff_shk_xi_gk_gsaa = 0.028787,
      diff_xi_turnover = -0.004098
    ),
    w_sym = c(
      sum_xi_turnover = -0.011479
    ),
    xs_d = c(
      diff_shk_xi_psr = 0.168815,
      diff_shk_xi_epr_def = 0.005943,
      diff_shk_xi_gk_gsaa = 0.117972,
      diff_xi_turnover = 0.197836
    ),
    xm_s = c(sum_xi_turnover = 0.457770),
    xs_s = c(sum_xi_turnover = 0.230972)
  )
)

.XI_SHOCK_METRIC_COLS <- c(
  "xi_epr", "xi_epr_off", "xi_epr_def",
  "xi_psr", "xi_osr", "xi_dsr",
  "xi_max_epr", "xi_top3_epr",
  "xi_gk_epr", "xi_gk_gsaa"
)

.empty_xi_shock_table <- function() {
  shk_names <- c(paste0("shk_", .XI_SHOCK_METRIC_COLS), "xi_turnover")
  base_cols <- c(shk_names, "xi_prev_n", .XI_SHOCK_METRIC_COLS)
  out <- list(
    match_id = character(0L),
    match_date = as.Date(character(0L))
  )
  for (c_nm in base_cols) out[[paste0("h_", c_nm)]] <- numeric(0L)
  for (c_nm in base_cols) out[[paste0("a_", c_nm)]] <- numeric(0L)
  for (c_nm in shk_names) {
    out[[paste0("diff_", c_nm)]] <- numeric(0L)
    out[[paste0("sum_", c_nm)]] <- numeric(0L)
  }
  data.table::as.data.table(out)
}

#' Compute Strictly Causal T-60m Confirmed-XI Shock Features
#'
#' Builds leak-free confirmed-XI rating shocks directly from starter lineups
#' (`is_starter == TRUE`, equal weight per starter -- zero `mins_played` leakage),
#' attaching strictly prior (`snapshot_date < match_date`) weekly EPR, weekly
#' PSR/OSR/DSR, and empirical-Bayes goalkeeper shot-stopping (`gsaa`). For each
#' team, compares each match's confirmed XI against a strictly prior rolling
#' EWMA expected XI (`ewma_alpha = 0.18`) and measures starter turnover vs the
#' team's previous match.
#'
#' @param lineups Data frame or `data.table` with columns `match_id`,
#'   `match_date`, `team_id`, `team_position` (`"home"` / `"away"`),
#'   `player_id`, and optional `position` and `is_starter`.
#' @param epr_weekly Optional data frame of weekly EPR snapshots with
#'   `player_id`, `snapshot_date`, `epr`, `epr_offensive`, `epr_defensive`.
#'   Joined strictly causally (`snapshot_date < match_date`).
#' @param psr_weekly Optional data frame of weekly PSR snapshots with
#'   `player_id`, `snapshot_date`, `psr`, `osr`, `dsr`. Joined strictly causally
#'   (`snapshot_date < match_date`).
#' @param xmetrics_bymatch Optional data frame of match-level goalkeeper
#'   xMetrics with `player_id`, `match_id`, `gsaa`, and optional `xgot_faced`
#'   and `match_date`. Aggregated strictly causally (`< match_date`) into an
#'   empirical-Bayes per-match GK PSxG-GA prior `cum_gsaa / (cum_n + gk_eb_prior_n)`.
#' @param ewma_alpha Numeric EWMA smoothing factor in `(0, 1]` for team expected
#'   XI tracking (default `0.18`, ~5-match span).
#' @param gk_eb_prior_n Numeric positive prior pseudo-match count for GK PSxG-GA
#'   shrinkage toward `0` (default `25.0`).
#' @param min_starters Integer minimum starters per team-match required to emit
#'   an XI aggregate (default `10L`).
#' @return A `data.table` keyed by `match_id` with `match_date`, per-side
#'   `h_*`/`a_*` shock, turnover, raw XI, and prior-match-count (`h_xi_prev_n`,
#'   `a_xi_prev_n`) columns, plus antisymmetric `diff_*` (`h - a`, including
#'   `diff_shk_xi_psr`, `diff_shk_xi_epr_def`, `diff_shk_xi_gk_gsaa`,
#'   `diff_xi_turnover`) and symmetric `sum_*` (`h + a`, including
#'   `sum_shk_xi_osr`, `sum_shk_xi_gk_gsaa`, `sum_xi_turnover`) columns.
#' @export
compute_causal_xi_shock_features <- function(lineups,
                                             epr_weekly = NULL,
                                             psr_weekly = NULL,
                                             xmetrics_bymatch = NULL,
                                             ewma_alpha = 0.18,
                                             gk_eb_prior_n = 25.0,
                                             min_starters = 10L) {
  req_lu <- c("match_id", "match_date", "team_id", "team_position", "player_id")
  if (!is.data.frame(lineups) || !all(req_lu %in% names(lineups))) {
    cli::cli_abort(
      "`lineups` must be a data.frame containing columns {.val {req_lu}}."
    )
  }
  alpha <- as.numeric(ewma_alpha)
  if (!is.finite(alpha) || alpha <= 0 || alpha > 1) {
    cli::cli_abort("`ewma_alpha` must be finite and in (0, 1].")
  }
  gk_prior <- as.numeric(gk_eb_prior_n)
  if (!is.finite(gk_prior) || gk_prior <= 0) {
    cli::cli_abort("`gk_eb_prior_n` must be finite and > 0.")
  }
  min_st <- max(1L, as.integer(min_starters))

  lu <- data.table::as.data.table(data.table::copy(lineups))
  if ("is_starter" %in% names(lu)) {
    lu <- lu[!is.na(is_starter) & as.logical(is_starter)]
  }
  if (nrow(lu) == 0L) return(.empty_xi_shock_table())

  lu[, `:=`(
    match_id = as.character(match_id),
    match_date = as.Date(substr(as.character(match_date), 1L, 10L)),
    team_id = as.character(team_id),
    player_id = as.character(player_id),
    tp = tolower(trimws(as.character(team_position)))
  )]
  if ("position" %in% names(lu)) {
    lu[, is_gk := !is.na(position) & grepl("goal|^gk$", tolower(trimws(as.character(position))))]
  } else {
    lu[, is_gk := FALSE]
  }
  lu <- lu[!is.na(match_date) & tp %in% c("home", "away")]
  if (nrow(lu) == 0L) return(.empty_xi_shock_table())

  # Deduplicate accidental duplicate starter rows within (match_id, team_id, player_id)
  lu <- unique(lu, by = c("match_id", "team_id", "player_id"))
  lu[, .snap_cutoff := match_date - 1L]

  # Helper for strictly causal (< match_date) backward rolling join on weekly snapshots
  attach_weekly_causal <- function(target_dt, snap_df, cols) {
    for (cc in cols) target_dt[, (cc) := 0.0]
    if (is.null(snap_df) || !is.data.frame(snap_df) || nrow(snap_df) == 0L) {
      return(target_dt)
    }
    if (!all(c("player_id", "snapshot_date") %in% names(snap_df))) {
      cli::cli_abort("Snapshot table must contain `player_id` and `snapshot_date`.")
    }
    present_cols <- intersect(cols, names(snap_df))
    if (length(present_cols) == 0L) return(target_dt)

    sn <- data.table::as.data.table(snap_df)[, c("player_id", "snapshot_date", present_cols), with = FALSE]
    sn[, `:=`(
      player_id = as.character(player_id),
      snapshot_date = as.Date(substr(as.character(snapshot_date), 1L, 10L))
    )]
    sn <- sn[!is.na(snapshot_date) & player_id %in% unique(target_dt$player_id)]
    if (nrow(sn) == 0L) return(target_dt)
    for (cc in present_cols) {
      sn[, (cc) := suppressWarnings(as.numeric(get(cc)))]
    }
    data.table::setorder(sn, player_id, snapshot_date)
    sn <- unique(sn, by = c("player_id", "snapshot_date"), fromLast = TRUE)
    data.table::setkeyv(sn, c("player_id", "snapshot_date"))

    joined <- sn[target_dt[, .(player_id, .snap_cutoff)],
                 on = .(player_id, snapshot_date = .snap_cutoff),
                 roll = Inf]
    for (cc in present_cols) {
      vals <- joined[[cc]]
      vals[!is.finite(vals)] <- 0.0
      target_dt[, (cc) := vals]
    }
    target_dt
  }

  lu <- attach_weekly_causal(lu, epr_weekly, c("epr", "epr_offensive", "epr_defensive"))
  lu <- attach_weekly_causal(lu, psr_weekly, c("psr", "osr", "dsr"))

  # Strictly causal (< match_date) rolling per-GK PSxG-GA empirical-Bayes prior
  lu[, gk_gsaa_eb := NA_real_]
  if (!is.null(xmetrics_bymatch) && is.data.frame(xmetrics_bymatch) && nrow(xmetrics_bymatch) > 0L) {
    if (!all(c("player_id", "match_id", "gsaa") %in% names(xmetrics_bymatch))) {
      cli::cli_abort("`xmetrics_bymatch` must contain `player_id`, `match_id`, and `gsaa`.")
    }
    gk_pids <- unique(lu[is_gk == TRUE, player_id])
    if (length(gk_pids) > 0L) {
      xm <- data.table::as.data.table(data.table::copy(xmetrics_bymatch))
      xm[, `:=`(
        player_id = as.character(player_id),
        match_id = as.character(match_id),
        gsaa = suppressWarnings(as.numeric(gsaa))
      )]
      xm <- xm[player_id %in% gk_pids]
      if ("xgot_faced" %in% names(xm)) {
        xm[, xgot_faced := suppressWarnings(as.numeric(xgot_faced))]
        xm <- xm[is.finite(xgot_faced) & xgot_faced > 0]
      }
      if ("match_date" %in% names(xm)) {
        xm[, match_date := as.Date(substr(as.character(match_date), 1L, 10L))]
      } else {
        md_lu <- unique(lu[, .(match_id, match_date)], by = "match_id")
        xm <- merge(xm, md_lu, by = "match_id", all.x = TRUE, sort = FALSE)
      }
      xm <- xm[!is.na(match_date)]
      if (nrow(xm) > 0L) {
        xm[!is.finite(gsaa), gsaa := 0.0]
        data.table::setorder(xm, player_id, match_date, match_id)
        xm[, `:=`(
          .post_cum_gsaa = cumsum(gsaa),
          .post_cum_n = seq_len(.N)
        ), by = player_id]
        # Keep end-of-day cumulative state so snapshot_date <= match_date - 1L is strictly < match_date
        gk_sn <- unique(
          xm[, .(player_id, snapshot_date = match_date, .post_cum_gsaa, .post_cum_n)],
          by = c("player_id", "snapshot_date"),
          fromLast = TRUE
        )
        data.table::setkeyv(gk_sn, c("player_id", "snapshot_date"))

        gk_idx <- which(lu$is_gk)
        j_gk <- gk_sn[lu[gk_idx, .(player_id, .snap_cutoff)],
                      on = .(player_id, snapshot_date = .snap_cutoff),
                      roll = Inf]
        cg <- j_gk$.post_cum_gsaa
        cn <- j_gk$.post_cum_n
        eb <- ifelse(is.finite(cg) & is.finite(cn), cg / (cn + gk_prior), 0.0)
        lu[gk_idx, gk_gsaa_eb := eb]
      }
    }
  }

  # Aggregate starters to team-match Confirmed-XI metrics
  top3_sum <- function(x) {
    if (length(x) == 0L) return(0.0)
    sx <- sort(x, decreasing = TRUE)
    sum(sx[seq_len(min(3L, length(sx)))])
  }
  gk_mean <- function(vals, mask) {
    v <- vals[mask]
    v <- v[is.finite(v)]
    if (length(v) == 0L) 0.0 else mean(v)
  }

  tm_agg <- lu[, .(
    n_st = .N,
    xi_epr = sum(epr),
    xi_epr_off = sum(epr_offensive),
    xi_epr_def = sum(epr_defensive),
    xi_psr = sum(psr),
    xi_osr = sum(osr),
    xi_dsr = sum(dsr),
    xi_max_epr = max(epr),
    xi_top3_epr = top3_sum(epr),
    xi_gk_epr = gk_mean(epr, is_gk),
    xi_gk_gsaa = gk_mean(gk_gsaa_eb, is_gk),
    xi_pids = list(unique(player_id))
  ), by = .(match_id, match_date, team_id, tp)]

  tm_agg <- tm_agg[n_st >= min_st]
  if (nrow(tm_agg) == 0L) return(.empty_xi_shock_table())
  data.table::setorder(tm_agg, team_id, match_date, match_id)

  n_tm <- nrow(tm_agg)
  xi_cols <- .XI_SHOCK_METRIC_COLS
  shk_mat <- matrix(NA_real_, nrow = n_tm, ncol = length(xi_cols))
  colnames(shk_mat) <- paste0("shk_", xi_cols)
  xi_turnover <- rep(NA_real_, n_tm)
  xi_prev_n <- numeric(n_tm)

  # Pre-extract numeric matrix for speed
  val_mat <- as.matrix(tm_agg[, xi_cols, with = FALSE])
  pids_list <- tm_agg$xi_pids
  tids <- tm_agg$team_id
  mdates <- tm_agg$match_date

  # Strictly causal (< match_date) per-team rolling EWMA & starter turnover
  team_runs <- split(seq_len(n_tm), factor(tids, levels = unique(tids)))
  for (idxs in team_runs) {
    ew <- rep(NA_real_, length(xi_cols))
    prev_set <- NULL
    cnt <- 0L
    # Group by match_date so same-date matches never leak into each other
    u_dates <- unique(mdates[idxs])
    for (d_val in u_dates) {
      d_idxs <- idxs[mdates[idxs] == d_val]
      for (ii in d_idxs) {
        xi_prev_n[ii] <- as.numeric(cnt)
        if (cnt > 0L) {
          shk_mat[ii, ] <- val_mat[ii, ] - ew
          cur_set <- pids_list[[ii]]
          xi_turnover[ii] <- max(0.0, 1.0 - length(intersect(cur_set, prev_set)) / 11.0)
        }
      }
      # Update EWMA & previous XI after scoring all rows on date d_val
      for (ii in d_idxs) {
        v_row <- val_mat[ii, ]
        if (cnt == 0L) {
          ew <- v_row
        } else {
          ew <- (1.0 - alpha) * ew + alpha * v_row
        }
        prev_set <- pids_list[[ii]]
        cnt <- cnt + 1L
      }
    }
  }

  for (j in seq_along(xi_cols)) {
    tm_agg[, (colnames(shk_mat)[j]) := shk_mat[, j]]
  }
  tm_agg[, `:=`(
    xi_turnover = xi_turnover,
    xi_prev_n = xi_prev_n
  )]

  shk_names <- c(paste0("shk_", xi_cols), "xi_turnover")
  side_cols <- c(shk_names, "xi_prev_n", xi_cols)

  h_tm <- tm_agg[tp == "home", c("match_id", "match_date", side_cols), with = FALSE]
  a_tm <- tm_agg[tp == "away", c("match_id", side_cols), with = FALSE]
  data.table::setnames(h_tm, side_cols, paste0("h_", side_cols))
  data.table::setnames(a_tm, side_cols, paste0("a_", side_cols))

  m_shk <- merge(h_tm, a_tm, by = "match_id", all = FALSE, sort = FALSE)
  if (nrow(m_shk) == 0L) return(.empty_xi_shock_table())

  for (cc in shk_names) {
    hv <- m_shk[[paste0("h_", cc)]]
    av <- m_shk[[paste0("a_", cc)]]
    m_shk[, (paste0("diff_", cc)) := hv - av]
    m_shk[, (paste0("sum_", cc)) := hv + av]
  }
  data.table::setorder(m_shk, match_date, match_id)
  m_shk
}

#' Apply Exact Home<->Away Symmetric T-60m Confirmed-XI Shock Overlay to 1X2 Probabilities
#'
#' Applies a strictly Home<->Away symmetric multinomial-logit adjustment to
#' baseline 1X2 probabilities `(prob_H, prob_D, prob_A)` using confirmed-XI
#' shock features from [compute_causal_xi_shock_features()]:
#' \deqn{\eta_H = \log(p_H) + \delta_H, \quad \eta_D = \log(p_D) + \delta_D, \quad \eta_A = \log(p_A) - \delta_H}
#' where \eqn{\delta_H} is a linear combination of zero-centered antisymmetric
#' `diff_*` shocks (clipped to `[-z_clip, +z_clip]`) and \eqn{\delta_D} depends
#' solely on symmetric `sum_xi_turnover`. Swapping Home and Away negates
#' \eqn{\delta_H} and leaves \eqn{\delta_D} invariant, guaranteeing exact
#' Home<->Away symmetry (`< 1e-12`).
#'
#' Default parameters (`variant = "t24"`, `"e2"`, or `"open_market"`) are frozen
#' Euro-10 fits strictly on `< 2025-07-01` (`n = 14,094`, `L2 = 30.0`), cutting
#' locked `>= 2025-07-01` 1X2 log-loss by `-29.7 bps` vs T-24h pre-lineup
#' predictions and `-32.6 bps` vs Betfair Open.
#'
#' @param prob_H,prob_D,prob_A Numeric vectors of baseline Home, Draw, and Away
#'   win probabilities in `(0, 1)`.
#' @param diff_shk_xi_psr,diff_shk_xi_epr_def,diff_shk_xi_gk_gsaa,diff_xi_turnover
#'   Antisymmetric (`home - away`) confirmed-XI shock vectors (default `0.0`).
#' @param sum_xi_turnover Symmetric (`home + away`) starter turnover vector
#'   (default `NA_real_`, which contributes `0.0` to `delta_D`).
#' @param h_xi_prev_n,a_xi_prev_n Prior team match counts used to warm up the
#'   team EWMA (default `Inf`, i.e., active). Rows where either side has
#'   `< min_prev_n` leave probabilities untouched (`shock_applied = FALSE`).
#' @param min_prev_n Integer minimum prior matches per team required to activate
#'   the overlay (default `3L`).
#' @param variant Character frozen pre-holdout parameter set: `"t24"` (default,
#'   for pre-lineup T-24h base probabilities), `"e2"` (for T-60m `e2_v7` base),
#'   or `"open_market"` (for pre-lineup opening market probabilities).
#' @param params Optional custom parameter list with elements `w_diff`, `w_sym`,
#'   `xs_d`, `xm_s`, `xs_s` overriding `variant`.
#' @param z_clip Positive numeric standardized shock clipping bound (default `4.0`).
#' @return A `data.frame` with columns `prob_H`, `prob_D`, `prob_A`, `delta_H`,
#'   `delta_D`, and `shock_applied`.
#' @export
apply_xi_shock_1x2_overlay <- function(prob_H,
                                       prob_D,
                                       prob_A,
                                       diff_shk_xi_psr = 0.0,
                                       diff_shk_xi_epr_def = 0.0,
                                       diff_shk_xi_gk_gsaa = 0.0,
                                       diff_xi_turnover = 0.0,
                                       sum_xi_turnover = NA_real_,
                                       h_xi_prev_n = Inf,
                                       a_xi_prev_n = Inf,
                                       min_prev_n = 3L,
                                       variant = c("t24", "e2", "open_market"),
                                       params = NULL,
                                       z_clip = 4.0) {
  pH <- as.numeric(prob_H)
  pD <- as.numeric(prob_D)
  pA <- as.numeric(prob_A)
  n <- max(length(pH), length(pD), length(pA))
  if (n == 0L) {
    return(data.frame(
      prob_H = numeric(0L),
      prob_D = numeric(0L),
      prob_A = numeric(0L),
      delta_H = numeric(0L),
      delta_D = numeric(0L),
      shock_applied = logical(0L)
    ))
  }

  check_len <- function(x, nm) {
    lx <- length(x)
    if (lx != 1L && lx != n) {
      cli::cli_abort("`{nm}` has length {lx}, expected 1 or {n}.")
    }
    rep_len(as.numeric(x), n)
  }
  pH <- check_len(pH, "prob_H")
  pD <- check_len(pD, "prob_D")
  pA <- check_len(pA, "prob_A")

  par <- if (!is.null(params)) {
    params
  } else {
    variant <- match.arg(variant)
    .PANNA_XI_SHOCK_1X2_PARAMS[[variant]]
  }
  req_par <- c("w_diff", "w_sym", "xs_d", "xm_s", "xs_s")
  if (!is.list(par) || !all(req_par %in% names(par))) {
    cli::cli_abort("`params` must be a list containing {.val {req_par}}.")
  }

  zc <- abs(as.numeric(z_clip))
  if (!is.finite(zc) || zc <= 0) {
    cli::cli_abort("`z_clip` must be finite and > 0.")
  }
  min_n <- max(0L, as.integer(min_prev_n))

  rep_na <- function(x, nm) {
    if (is.null(x) || length(x) == 0L) return(rep(NA_real_, n))
    v <- check_len(x, nm)
    ifelse(is.finite(v), v, NA_real_)
  }
  rep_cnt <- function(x, nm) {
    if (is.null(x) || length(x) == 0L) return(rep(0.0, n))
    v <- check_len(x, nm)
    ifelse(is.na(v), 0.0, v)
  }

  d_psr <- rep_na(diff_shk_xi_psr, "diff_shk_xi_psr")
  d_edef <- rep_na(diff_shk_xi_epr_def, "diff_shk_xi_epr_def")
  d_gk <- rep_na(diff_shk_xi_gk_gsaa, "diff_shk_xi_gk_gsaa")
  d_turn <- rep_na(diff_xi_turnover, "diff_xi_turnover")
  s_turn <- rep_na(sum_xi_turnover, "sum_xi_turnover")
  h_n <- rep_cnt(h_xi_prev_n, "h_xi_prev_n")
  a_n <- rep_cnt(a_xi_prev_n, "a_xi_prev_n")

  hist_ok <- (h_n >= min_n) & (a_n >= min_n)
  any_shk <- !is.na(d_psr) | !is.na(d_edef) | !is.na(d_gk) | !is.na(d_turn) | !is.na(s_turn)
  base_ok <- is.finite(pH) & is.finite(pD) & is.finite(pA) & pH > 0 & pD > 0 & pA > 0
  applied <- hist_ok & any_shk & base_ok

  # Zero-centered antisymmetric scaling preserves exact H<->A antisymmetry
  scale_diff <- function(v, nm) {
    sd_val <- max(1e-6, as.numeric(par$xs_d[[nm]]))
    z <- ifelse(is.na(v), 0.0, v / sd_val)
    pmax(-zc, pmin(zc, z))
  }
  zd_psr <- scale_diff(d_psr, "diff_shk_xi_psr")
  zd_edef <- scale_diff(d_edef, "diff_shk_xi_epr_def")
  zd_gk <- scale_diff(d_gk, "diff_shk_xi_gk_gsaa")
  zd_turn <- scale_diff(d_turn, "diff_xi_turnover")

  xm_s <- as.numeric(par$xm_s[["sum_xi_turnover"]])
  xs_s <- max(1e-6, as.numeric(par$xs_s[["sum_xi_turnover"]]))
  zs_turn <- ifelse(is.na(s_turn), 0.0, pmax(-zc, pmin(zc, (s_turn - xm_s) / xs_s)))

  dh <- as.numeric(par$w_diff[["diff_shk_xi_psr"]]) * zd_psr +
    as.numeric(par$w_diff[["diff_shk_xi_epr_def"]]) * zd_edef +
    as.numeric(par$w_diff[["diff_shk_xi_gk_gsaa"]]) * zd_gk +
    as.numeric(par$w_diff[["diff_xi_turnover"]]) * zd_turn
  dd <- as.numeric(par$w_sym[["sum_xi_turnover"]]) * zs_turn

  dh <- ifelse(applied, dh, 0.0)
  dd <- ifelse(applied, dd, 0.0)

  qH <- rep(NA_real_, n)
  qD <- rep(NA_real_, n)
  qA <- rep(NA_real_, n)

  if (any(base_ok)) {
    pHc <- pmax(1e-6, pH[base_ok])
    pDc <- pmax(1e-6, pD[base_ok])
    pAc <- pmax(1e-6, pA[base_ok])

    etaH <- log(pHc) + dh[base_ok]
    etaD <- log(pDc) + dd[base_ok]
    etaA <- log(pAc) - dh[base_ok]

    m <- pmax(etaH, etaD, etaA)
    eH <- exp(etaH - m)
    eD <- exp(etaD - m)
    eA <- exp(etaA - m)
    # Commutative (eH + eA) + eD keeps Home<->Away swap bit-identical
    denom <- (eH + eA) + eD
    qH[base_ok] <- eH / denom
    qD[base_ok] <- eD / denom
    qA[base_ok] <- eA / denom
  }

  data.frame(
    prob_H = qH,
    prob_D = qD,
    prob_A = qA,
    delta_H = dh,
    delta_D = dd,
    shock_applied = applied
  )
}
