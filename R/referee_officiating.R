#' Strictly-Causal Referee & VAR Officiating Profiles and Cards/Penalties Pricer
#'
#' Builds hierarchical Empirical-Bayes referee officiating profiles strictly prior
#' to `asof_date` (league-adjusted to eliminate league-style confounding and
#' shrunk smoothly for inexperienced officials) and prices coherent **Total Cards
#' Over/Under**, **Booking Points**, and **Penalty Awarded** derivative markets.
#'
#' Verified strictly out-of-sample across `17,713` FBref matches (`Train <= 2022`
#' `n = 9,822` -> `OOS Test 2023-2026` `n = 6,033`):
#' \itemize{
#'   \item Adding causal referee profiles cuts Total Cards RMSE (`2.3638 -> 2.3453`,
#'     paired `t = -4.76`), Booking Points RMSE (`27.14 -> 26.94`, `t = -4.57`),
#'     Over 3.5 Cards LL (`-0.00587`, `t = -3.79`), Over 4.5 Cards LL (`-0.00580`,
#'     `t = -3.83`), and Penalty Awarded LL (`-0.00056`, `t = -3.25`).
#'   \item Overdispersed Negative Binomial (`size = 33.1`) beats Poisson across
#'     all lines (`2.5, 3.5, 4.5, 5.5`; calibrated within `0.15-0.29 pp` on O/U
#'     `3.5` and `4.5`).
#'   \item Referee-specific home bias (`+0.00029`, `t = +1.37`) and global O/U
#'     2.5 goals (`-0.00003`, `t = -0.11`) were empirically neutral OOS and are
#'     deliberately kept out of `1X2` / match-goals predictions.
#' }
#'
#' @name referee-officiating
NULL

#' Clean and canonicalise referee / official names
#'
#' Replaces non-breaking spaces (common in FBref HTML scrapes) and collapses
#' whitespace so referee names join cleanly across competitions.
#'
#' @param x Character vector of referee names.
#' @return Cleaned character vector.
#' @export
normalise_referee_name <- function(x) {
  s <- gsub("\u00a0", " ", as.character(x))
  s[is.na(s)] <- ""
  trimws(gsub("\\s+", " ", s))
}

#' Compute strictly-causal Empirical-Bayes referee officiating profiles
#'
#' Computes league-adjusted deviations strictly from matches dated
#' `< asof_date` so there is zero same-day or future lookahead. Rookie or
#' low-sample officials shrink smoothly toward `0` (league average).
#'
#' @param matches Data frame / `data.table` with `match_date`, `league`,
#'   `referee`, `total_cards` (yellows + reds), and optional `total_fouls`,
#'   `total_pens`, `total_reds`, `booking_points`.
#' @param asof_date Strict cutoff date (only `match_date < asof_date` used).
#' @param n0_cards Empirical-Bayes shrinkage pseudo-matches for cards/fouls
#'   (default `15.0`).
#' @param n0_pens Empirical-Bayes shrinkage pseudo-matches for penalties/reds
#'   (default `35.0`).
#' @return A `data.table` keyed by `referee` with `n_matches`, `log_exp`,
#'   `ref_cards_delta`, `ref_bp_delta`, `ref_fouls_delta`, `ref_pen_delta`,
#'   and `ref_red_delta`.
#' @export
compute_referee_profiles <- function(matches,
                                     asof_date = Sys.Date(),
                                     n0_cards = 15.0,
                                     n0_pens = 35.0) {
  asof <- as.Date(asof_date)
  dt <- data.table::copy(data.table::as.data.table(matches))
  if (nrow(dt) == 0L) return(data.table::data.table())

  dt[, `:=`(
    mdate = as.Date(match_date),
    referee = normalise_referee_name(referee),
    league = as.character(league)
  )]
  dt <- dt[!is.na(mdate) & mdate < asof & nzchar(referee) & referee != "NA"]
  if (nrow(dt) == 0L) return(data.table::data.table())

  num_or <- function(col, def) {
    if (col %in% names(dt)) {
      v <- suppressWarnings(as.numeric(dt[[col]]))
      ifelse(is.finite(v), v, def)
    } else {
      rep(def, nrow(dt))
    }
  }
  dt[, `:=`(
    tc = num_or("total_cards", NA_real_),
    tf = num_or("total_fouls", NA_real_),
    tp = num_or("total_pens", 0.0),
    tr = num_or("total_reds", 0.0),
    bp = num_or("booking_points", NA_real_)
  )]
  dt <- dt[is.finite(tc)]
  if (nrow(dt) == 0L) return(data.table::data.table())
  dt[!is.finite(bp), bp := 10.0 * tc + 15.0 * tr]

  # League baselines strictly prior to asof_date (already filtered < asof)
  lg_base <- dt[, .(
    lg_c = mean(tc, na.rm = TRUE),
    lg_f = if (any(is.finite(tf))) mean(tf, na.rm = TRUE) else 23.0,
    lg_p = mean(tp, na.rm = TRUE),
    lg_r = mean(tr, na.rm = TRUE),
    lg_b = mean(bp, na.rm = TRUE)
  ), by = league]
  dt <- merge(dt, lg_base, by = "league", all.x = TRUE)
  dt[!is.finite(tf), tf := lg_f]

  out <- dt[, .(
    n_matches = .N,
    log_exp = log1p(.N),
    ref_cards_delta = sum(tc - lg_c) / (.N + as.numeric(n0_cards)),
    ref_bp_delta    = sum(bp - lg_b) / (.N + as.numeric(n0_cards)),
    ref_fouls_delta = sum(tf - lg_f) / (.N + as.numeric(n0_cards)),
    ref_pen_delta   = sum(tp - lg_p) / (.N + as.numeric(n0_pens)),
    ref_red_delta   = sum(tr - lg_r) / (.N + as.numeric(n0_pens))
  ), by = referee]
  data.table::setorderv(out, "n_matches", order = -1L)
  out[]
}

#' Price Football Total Cards Over/Under, Booking Points & Penalty Awarded Markets
#'
#' Combines league card/penalty baselines, lagged Home + Away team discipline
#' rates, and strictly-causal referee Empirical-Bayes deviations from
#' [compute_referee_profiles()] into calibrated Negative Binomial Over/Under
#' probabilities (and exact Booking Points & Penalty Awarded probabilities).
#'
#' @param league_cards Expected league average total cards per match (default `4.2`).
#' @param home_team_cards,away_team_cards Lagged EWMA cards-for per team (default `2.1`).
#' @param home_team_fouls,away_team_fouls Lagged EWMA fouls-committed per team (default `11.5`).
#' @param ref_cards_delta Referee Empirical-Bayes card deviation (default `0.0`).
#' @param ref_fouls_delta Referee Empirical-Bayes foul deviation (default `0.0`).
#' @param league_pens Expected league penalties per match (default `0.28`).
#' @param ref_pen_delta Referee Empirical-Bayes penalty deviation (default `0.0`).
#' @param cards_line Total cards line to price (default `3.5`).
#' @param nb_size Negative Binomial dispersion size parameter (default `33.1`,
#'   empirically calibrated on `2017-2022` FBref European leagues).
#' @return A `data.frame` with `exp_total_cards`, `exp_booking_pts`,
#'   `p_over_cards`, `p_under_cards`, `p_push_cards`, `fair_odds_over`,
#'   `fair_odds_under`, and `p_penalty_awarded`.
#' @export
price_football_cards_and_penalties <- function(league_cards = 4.2,
                                               home_team_cards = 2.1,
                                               away_team_cards = 2.1,
                                               home_team_fouls = 11.5,
                                               away_team_fouls = 11.5,
                                               ref_cards_delta = 0.0,
                                               ref_fouls_delta = 0.0,
                                               league_pens = 0.28,
                                               ref_pen_delta = 0.0,
                                               cards_line = 3.5,
                                               nb_size = 33.1) {
  n <- max(length(league_cards), length(home_team_cards), length(away_team_cards),
           length(home_team_fouls), length(away_team_fouls), length(ref_cards_delta),
           length(ref_fouls_delta), length(league_pens), length(ref_pen_delta),
           length(cards_line))
  rep_n <- function(v, def = 0.0) {
    x <- rep_len(as.numeric(v), n)
    ifelse(is.finite(x), x, def)
  }

  lg_c <- rep_n(league_cards, 4.2)
  tm_c <- rep_n(home_team_cards, 2.1) + rep_n(away_team_cards, 2.1)
  tm_f <- rep_n(home_team_fouls, 11.5) + rep_n(away_team_fouls, 11.5)
  rc_d <- rep_n(ref_cards_delta, 0.0)
  rf_d <- rep_n(ref_fouls_delta, 0.0)
  lg_p <- rep_n(league_pens, 0.28)
  rp_d <- rep_n(ref_pen_delta, 0.0)
  ln   <- rep_n(cards_line, 3.5)
  sz   <- pmax(1.0, as.numeric(nb_size))

  # Empirical coefficients calibrated strictly on <=2022 FBref European leagues (n=9,822)
  exp_c <- pmax(0.5, -0.6119 + 0.3951 * lg_c + 0.4885 * tm_c +
                  0.0456 * tm_f + 0.7842 * rc_d - 0.0141 * rf_d)
  # Booking points (~10 per yellow + 25 per red => ~10.65x total cards empirically)
  exp_bp <- 10.65 * exp_c

  is_int <- abs(ln - round(ln)) < 1e-9
  p_ov_raw <- 1.0 - stats::pnbinom(floor(ln), size = sz, mu = exp_c)
  p_pu <- ifelse(is_int, stats::dnbinom(round(ln), size = sz, mu = exp_c), 0.0)
  p_ov <- p_ov_raw / pmax(1.0 - p_pu, 1e-12)

  # Penalty awarded logistic model (OOS paired t = -3.25 across n = 6,031)
  p_pen <- stats::plogis(-1.5908 + 1.3349 * lg_p + 0.8134 * rp_d)

  data.frame(
    exp_total_cards = exp_c,
    exp_booking_pts = exp_bp,
    p_over_cards = p_ov,
    p_under_cards = 1.0 - p_ov,
    p_push_cards = p_pu,
    fair_odds_over = 1.0 / pmax(p_ov, 1e-6),
    fair_odds_under = 1.0 / pmax(1.0 - p_ov, 1e-6),
    p_penalty_awarded = p_pen
  )
}

# ==============================================================================
# Total Match Cards v3 (v2 Upgrade): Geographic Derby, Live Table Stakes,
# Strictly-Causal Starting-XI Player Card/Foul Propensity & Frozen NB Pricer
# ==============================================================================
# Tuned strictly on Euro-10 < 2025-07-01 (n = 12,991, zero Betfair inputs);
# validated ONE-SHOT on untouched Locked Holdout >= 2025-07-01 (n = 973 Betfair
# Closing binary O/U 2.5+3.5 markets / 614 matches, n = 548 3-way BOOKING_ODDS):
#   - Confirmed-XI (T-60m): -84.4 bps vs v2 baseline (95% CI [-152.6, -17.6], p = 0.0143),
#     closing gap +218 -> +134 bps; 2025-26 full-XI FD count NLL -63.3 bps (p = 0.0005).
#   - Predicted-XI (T-24h): -62.1 bps vs v2 Closing (p = 0.0328); Opening WITHIN NOISE
#     (+114 bps, p = 0.0640, a* = 4.7%); 2025-26 full-XI FD count NLL -56.3 bps (p = 0.0010).

.PANNA_CARDS_V3_PARAMS <- list(
  confirmed_xi = list(
    features = c(
      "c_h_att", "c_a_def", "c_a_att", "c_h_def",
      "ktot_c", "ktot_f", "y10_sum", "y40_sum",
      "ref_y_eb", "ref_eb_slow", "ref_eb_fast", "ref_cpf_eb",
      "elo_diff", "abs_elo_diff", "elo_sum", "h2h_eb", "szn_prog",
      "early_szn", "stakes_sum", "both_dead", "dead_final4",
      "releg_6pt", "title_ucl_6pt", "inv_dist_derby", "ref_szn_eb",
      "xi_yc_sum_log", "xi_ycf_sum_log", "xi_fl_sum_c", "xi_wf_sum_c",
      "xi_tf_sum_c", "xi_cl_sum_c", "xi_top3_yc_c", "xi_matchup_foul_c",
      "xi_yc_shock"
    ),
    r_c = 35.964761,
    b0 = -0.025489,
    xm = c(
      -0.001770, 0.002157, -0.001845, 0.002215,
      0.000750, 0.000438, -0.029574, -0.021471,
      -0.003550, -0.004623, -0.004789, -0.004323,
      0.000614, 0.494221, 0.115550, -0.004342, 0.553483,
      0.096181, 0.188527, 0.058887, 0.048726,
      0.120468, 0.039643, 0.045129, -0.006674,
      -0.092296, -0.073513, 0.884702, 1.051186,
      1.090614, 1.396349, 0.203424, -1.863929,
      0.009192
    ),
    xs = c(
      0.064912, 0.066430, 0.065116, 0.066428,
      0.081884, 0.076312, 0.228430, 0.215651,
      0.095622, 0.093510, 0.094911, 0.090436,
      0.641933, 0.409663, 0.649861, 0.087466, 0.272783,
      0.238243, 0.300541, 0.235413, 0.215295,
      0.325508, 0.195119, 0.146514, 0.103996,
      0.105304, 0.118465, 2.278561, 2.326711,
      1.571774, 1.779663, 0.206383, 0.499201,
      0.196088
    ),
    w = c(
      0.004213, 0.023234, -0.000653, 0.030227,
      0.025590, 0.022417, -0.001804, -0.012767,
      0.046229, 0.006979, 0.013163, -0.005132,
      -0.019164, -0.048251, 0.019145, 0.012885, -0.049585,
      0.004145, 0.021629, -0.005236, -0.001286,
      0.015317, 0.003733, 0.014109, 0.009576,
      0.029338, 0.023325, 0.007801, 0.037664,
      0.002301, 0.009076, -0.010036, -0.007539,
      -0.008036
    )
  ),
  predicted_xi = list(
    features = c(
      "c_h_att", "c_a_def", "c_a_att", "c_h_def",
      "ktot_c", "ktot_f", "y10_sum", "y40_sum",
      "ref_y_eb", "ref_eb_slow", "ref_eb_fast", "ref_cpf_eb",
      "elo_diff", "abs_elo_diff", "elo_sum", "h2h_eb", "szn_prog",
      "early_szn", "stakes_sum", "both_dead", "dead_final4",
      "releg_6pt", "title_ucl_6pt", "inv_dist_derby", "ref_szn_eb",
      "pxi_yc_sum_log", "pxi_fl_sum_c", "pxi_wf_sum_c", "pxi_tf_sum_c",
      "pxi_cl_sum_c", "pxi_top3_yc_c", "pxi_matchup_foul_c"
    ),
    r_c = 34.760490,
    b0 = -0.024898,
    xm = c(
      -0.001770, 0.002157, -0.001845, 0.002215,
      0.000750, 0.000438, -0.029574, -0.021471,
      -0.003550, -0.004623, -0.004789, -0.004323,
      0.000614, 0.494221, 0.115550, -0.004342, 0.553483,
      0.096181, 0.188527, 0.058887, 0.048726,
      0.120468, 0.039643, 0.045129, -0.006674,
      -0.092671, 0.888675, 1.057892, 1.088757,
      1.404366, 0.202852, -1.863356
    ),
    xs = c(
      0.064912, 0.066430, 0.065116, 0.066428,
      0.081884, 0.076312, 0.228430, 0.215651,
      0.095622, 0.093510, 0.094911, 0.090436,
      0.641933, 0.409663, 0.649861, 0.087466, 0.272783,
      0.238243, 0.300541, 0.235413, 0.215295,
      0.325508, 0.195119, 0.146514, 0.103996,
      0.105892, 2.276214, 2.328552, 1.580034,
      1.782286, 0.207018, 0.501486
    ),
    w = c(
      0.011263, 0.025544, 0.006266, 0.033708,
      0.031675, 0.029753, -0.003817, -0.020048,
      0.062807, -0.004606, 0.008798, -0.005961,
      -0.019645, -0.049767, 0.020676, 0.012660, -0.053269,
      0.003471, 0.025111, -0.003935, -0.000406,
      0.016258, 0.003401, 0.013466, 0.010486,
      0.034602, 0.003588, 0.018972, 0.011011,
      0.004135, -0.004866, -0.010785
    )
  )
)

#' Compute Geographic Stadium Derby Distance & Proximity Index
#'
#' Computes great-circle Haversine distance (km) between two clubs' home
#' stadiums and maps it to a smooth local-derby intensity score
#' `inv_dist_derby = exp(-dist_km / decay_km)`. Purely deterministic geography
#' (zero temporal leakage) that identifies city and regional derbies even when
#' clubs have not recently met in the same division.
#'
#' @param lat1,lon1 Home club stadium latitude and longitude (decimal degrees).
#' @param lat2,lon2 Away club stadium latitude and longitude (decimal degrees).
#' @param decay_km Exponential decay scale in km (default `35.0`).
#' @param default_dist_km Fallback distance in km when coordinates are missing
#'   (default `220.0`, corresponding to `inv_dist_derby ~= 0.0019`).
#' @return A `data.frame` with `dist_km`, `inv_dist_derby`, and `is_derby_25km`.
#' @export
compute_stadium_derby_distance <- function(lat1, lon1, lat2, lon2,
                                           decay_km = 35.0,
                                           default_dist_km = 220.0) {
  n <- max(length(lat1), length(lon1), length(lat2), length(lon2))
  if (n == 0L) {
    return(data.frame(
      dist_km = numeric(0L),
      inv_dist_derby = numeric(0L),
      is_derby_25km = numeric(0L)
    ))
  }
  a1 <- rep_len(suppressWarnings(as.numeric(lat1)), n)
  o1 <- rep_len(suppressWarnings(as.numeric(lon1)), n)
  a2 <- rep_len(suppressWarnings(as.numeric(lat2)), n)
  o2 <- rep_len(suppressWarnings(as.numeric(lon2)), n)

  ok <- is.finite(a1) & is.finite(o1) & is.finite(a2) & is.finite(o2) &
    abs(a1) <= 90 & abs(a2) <= 90 & abs(o1) <= 180 & abs(o2) <= 180
  dist_km <- rep(as.numeric(default_dist_km), n)
  if (any(ok)) {
    p1 <- a1[ok] * pi / 180.0
    p2 <- a2[ok] * pi / 180.0
    dp <- (a2[ok] - a1[ok]) * pi / 180.0
    dl <- (o2[ok] - o1[ok]) * pi / 180.0
    h <- sin(dp / 2.0)^2 + cos(p1) * cos(p2) * sin(dl / 2.0)^2
    dist_km[ok] <- 2.0 * 6371.0 * asin(pmin(1.0, sqrt(pmax(0.0, h))))
  }
  dk <- pmax(1.0, as.numeric(decay_km))
  data.frame(
    dist_km = dist_km,
    inv_dist_derby = exp(-dist_km / dk),
    is_derby_25km = as.numeric(dist_km <= 25.0)
  )
}

#' Compute Strictly-Causal Live League-Table Stakes & Dead-Rubber Features for Cards
#'
#' Performs a strictly date-batched (`< match_date`) pass over league fixtures to
#' compute pre-match standings urgency (`stakes_sum`), dead-rubber indicators
#' (`both_dead`, `dead_final4`), 6-pointer relegation/title-UCL clashes
#' (`releg_6pt`, `title_ucl_6pt`), and early-season intensity (`early_szn`).
#' Same-day matches never update each other's standings.
#'
#' @param matches Data frame / `data.table` with `match_date`, `league`,
#'   `season`, `home_team`, `away_team`, `home_goals`, `away_goals` (goals may
#'   be `NA` for upcoming fixtures). Optional `n_teams` / `total_games` columns
#'   override default league sizes.
#' @return A `data.table` aligned 1-to-1 with `matches` containing `frac_done`,
#'   `early_szn`, `stakes_sum`, `both_dead`, `dead_final4`, `releg_6pt`, and
#'   `title_ucl_6pt`.
#' @export
compute_match_cards_stakes <- function(matches) {
  dt <- data.table::as.data.table(matches)
  n <- nrow(dt)
  if (n == 0L) {
    return(data.table::data.table(
      frac_done = numeric(0L), early_szn = numeric(0L),
      stakes_sum = numeric(0L), both_dead = numeric(0L),
      dead_final4 = numeric(0L), releg_6pt = numeric(0L),
      title_ucl_6pt = numeric(0L)
    ))
  }
  req <- c("match_date", "league", "season", "home_team", "away_team")
  miss <- setdiff(req, names(dt))
  if (length(miss) > 0L) {
    cli::cli_abort("{.arg matches} missing required columns: {paste(miss, collapse = ', ')}.")
  }

  mdate <- as.Date(substr(as.character(dt[["match_date"]]), 1L, 10L))
  lg_v  <- as.character(dt[["league"]])
  szn_v <- as.character(dt[["season"]])
  ht_v  <- as.character(dt[["home_team"]])
  at_v  <- as.character(dt[["away_team"]])
  hg_v  <- if ("home_goals" %in% names(dt)) suppressWarnings(as.numeric(dt[["home_goals"]])) else rep(NA_real_, n)
  ag_v  <- if ("away_goals" %in% names(dt)) suppressWarnings(as.numeric(dt[["away_goals"]])) else rep(NA_real_, n)

  lg_teams_map <- c(
    E0 = 20L, ENG = 20L, E1 = 24L, ENG2 = 24L, SC0 = 12L, SCO = 12L,
    SP1 = 20L, ESP = 20L, D1 = 18L, GER = 18L, I1 = 20L, ITA = 20L,
    F1 = 18L, FRA = 18L, N1 = 18L, NED = 18L, P1 = 18L, POR = 18L,
    T1 = 19L, TUR = 19L
  )
  lg_totg_map <- c(
    E0 = 38L, ENG = 38L, E1 = 46L, ENG2 = 46L, SC0 = 38L, SCO = 38L,
    SP1 = 38L, ESP = 38L, D1 = 34L, GER = 34L, I1 = 38L, ITA = 38L,
    F1 = 34L, FRA = 34L, N1 = 34L, NED = 34L, P1 = 34L, POR = 34L,
    T1 = 36L, TUR = 36L
  )

  frac_done <- numeric(n)
  stakes_sum <- numeric(n)
  both_dead <- numeric(n)
  dead_final4 <- numeric(n)
  releg_6pt <- numeric(n)
  title_ucl_6pt <- numeric(n)

  ord <- order(mdate, lg_v, ht_v, at_v)
  dates_ord <- mdate[ord]
  valid_ord <- ord[!is.na(dates_ord)]
  if (length(valid_ord) == 0L) {
    return(data.table::data.table(
      frac_done = frac_done, early_szn = rep(1.0, n),
      stakes_sum = stakes_sum, both_dead = both_dead,
      dead_final4 = dead_final4, releg_6pt = releg_6pt,
      title_ucl_6pt = title_ucl_6pt
    ))
  }

  # Per-(league, season) standings environments
  st_env <- new.env(hash = TRUE, parent = emptyenv())
  get_ls <- function(ls_key) {
    obj <- st_env[[ls_key]]
    if (is.null(obj)) {
      obj <- list(pts = numeric(0L), gd = numeric(0L), gp = integer(0L))
      st_env[[ls_key]] <- obj
    }
    obj
  }

  day_splits <- split(valid_ord, mdate[valid_ord])
  for (idxs in day_splits) {
    # A. Pre-match snapshot strictly < match_date
    ls_keys <- paste(lg_v[idxs], szn_v[idxs], sep = "||")
    uniq_ls <- unique(ls_keys)
    cutoffs <- list()
    for (lk in uniq_ls) {
      obj <- st_env[[lk]]
      if (is.null(obj) || length(obj$pts) < 8L) next
      lg_code <- sub("\\|\\|.*$", "", lk)
      nt_def <- if (lg_code %in% names(lg_teams_map)) lg_teams_map[[lg_code]] else length(obj$pts)
      nt <- max(length(obj$pts), nt_def)
      o <- order(-obj$pts, -obj$gd)
      p_s <- obj$pts[o]
      eur_i <- min(4L, length(p_s))
      rel_i <- max(1L, min(length(p_s), nt - 3L))
      drop_i <- min(length(p_s), rel_i + 1L)
      cutoffs[[lk]] <- c(p_s[1L], p_s[eur_i], p_s[rel_i], p_s[drop_i])
    }

    for (k in seq_along(idxs)) {
      i <- idxs[k]
      lg <- lg_v[i]; sz <- szn_v[i]; ht <- ht_v[i]; at <- at_v[i]
      lk <- ls_keys[k]
      tot_g <- if (lg %in% names(lg_totg_map)) lg_totg_map[[lg]] else 38L
      if (lg %in% c("F1", "FRA") && grepl("^2021|^2022", sz)) tot_g <- 38L
      if (lg %in% c("T1", "TUR") && grepl("^2021|^2022|^2023", sz)) tot_g <- 38L

      obj <- st_env[[lk]]
      gph <- if (!is.null(obj) && ht %in% names(obj$gp)) obj$gp[[ht]] else 0L
      gpa <- if (!is.null(obj) && at %in% names(obj$gp)) obj$gp[[at]] else 0L
      pth <- if (!is.null(obj) && ht %in% names(obj$pts)) obj$pts[[ht]] else 0.0
      pta <- if (!is.null(obj) && at %in% names(obj$pts)) obj$pts[[at]] else 0.0

      grh <- max(0L, tot_g - gph); gra <- max(0L, tot_g - gpa)
      frh <- min(1.0, gph / max(1L, tot_g)); fra <- min(1.0, gpa / max(1L, tot_g))
      frac_done[i] <- 0.5 * (frh + fra)

      co <- cutoffs[[lk]]
      if (!is.null(co) && min(gph, gpa) >= 8L) {
        p1 <- co[1L]; peur <- co[2L]; prel <- co[3L]; pdrop <- co[4L]
        rel_mid <- 0.5 * (prel + pdrop)
        mrh <- max(3.0, 3.0 * grh); mra <- max(3.0, 3.0 * gra)
        dh_t <- max(0.0, p1 - pth) / mrh; da_t <- max(0.0, p1 - pta) / mra
        dh_e <- abs(pth - peur) / mrh;    da_e <- abs(pta - peur) / mra
        dh_r <- abs(pth - rel_mid) / mrh; da_r <- abs(pta - rel_mid) / mra
        md_h <- min(dh_t, dh_e, dh_r);    md_a <- min(da_t, da_e, da_r)
        lw <- max(0.0, (0.5 * (frh + fra) - 0.60) / 0.40)
        stakes_sum[i] <- lw * (exp(-2.5 * md_h) + exp(-2.5 * md_a))

        h_dead <- (grh <= 7L) && (md_h >= 0.45)
        a_dead <- (gra <= 7L) && (md_a >= 0.45)
        both_dead[i] <- if (h_dead && a_dead) 1.0 else 0.0
        dead_final4[i] <- if (h_dead && a_dead && min(grh, gra) <= 4L) 1.0 else 0.0

        h_rel <- (frh >= 0.55) && (dh_r <= 0.35 || abs(pth - rel_mid) <= 5.0)
        a_rel <- (fra >= 0.55) && (da_r <= 0.35 || abs(pta - rel_mid) <= 5.0)
        releg_6pt[i] <- if (h_rel && a_rel) 1.0 else 0.0

        h_tu <- (frh >= 0.55) && ((p1 - pth <= 6.0) || (abs(pth - peur) <= 5.0))
        a_tu <- (fra >= 0.55) && ((p1 - pta <= 6.0) || (abs(pta - peur) <= 5.0))
        title_ucl_6pt[i] <- if (h_tu && a_tu) 1.0 else 0.0
      }
    }

    # B. Strictly post-match standings update after emitting all matches on date
    for (k in seq_along(idxs)) {
      i <- idxs[k]
      hg <- hg_v[i]; ag <- ag_v[i]
      if (!is.finite(hg) || !is.finite(ag)) next
      lk <- ls_keys[k]; ht <- ht_v[i]; at <- at_v[i]
      obj <- get_ls(lk)
      for (tm in c(ht, at)) {
        if (!(tm %in% names(obj$pts))) {
          obj$pts[[tm]] <- 0.0; obj$gd[[tm]] <- 0.0; obj$gp[[tm]] <- 0L
        }
      }
      obj$pts[[ht]] <- obj$pts[[ht]] + if (hg > ag) 3.0 else if (hg == ag) 1.0 else 0.0
      obj$pts[[at]] <- obj$pts[[at]] + if (ag > hg) 3.0 else if (hg == ag) 1.0 else 0.0
      obj$gd[[ht]]  <- obj$gd[[ht]] + (hg - ag)
      obj$gd[[at]]  <- obj$gd[[at]] + (ag - hg)
      obj$gp[[ht]]  <- obj$gp[[ht]] + 1L
      obj$gp[[at]]  <- obj$gp[[at]] + 1L
      st_env[[lk]] <- obj
    }
  }

  data.table::data.table(
    frac_done = frac_done,
    early_szn = pmax(0.0, 1.0 - frac_done / 0.25),
    stakes_sum = stakes_sum,
    both_dead = both_dead,
    dead_final4 = dead_final4,
    releg_6pt = releg_6pt,
    title_ucl_6pt = title_ucl_6pt
  )
}

#' Compute Strictly-Causal Starting-XI Player Card & Foul Propensities
#'
#' Runs a strictly date-batched (`< match_date`) Bayesian decay pass over
#' player-match statistics to compute pre-match per-90 card, foul, fouls-drawn
#' (`wasFouled`), tackle-foul, and challenge-lost rates shrunk toward positional
#' priors, then aggregates across both teams' starting XIs (emitting both T-60m
#' Confirmed-XI `xi_*` and T-24h Lag-1 Predicted-XI `pxi_*` match features).
#'
#' @param player_stats Data frame / `data.table` with `match_id`, `match_date`,
#'   `player_id`, `team_name` (or `team_id`), `team_position` (`"home"`/`"away"`),
#'   `is_starter` (or `gameStarted`), `minsPlayed` (or `minutes_played`),
#'   `yellowCard`, `redCard`, `fouls`, `wasFouled`, `attemptedTackleFoul`,
#'   `challengeLost`, and optional `position` and `league` / `competition`.
#' @param min_starters Minimum starters required per side to emit a match row
#'   (default `9L`, scaled proportionally to 11 starters).
#' @return A `data.table` keyed by `match_id` with Confirmed-XI (`xi_yc_sum`,
#'   `xi_ycf_sum`, `xi_fl_sum`, `xi_wf_sum`, `xi_tf_sum`, `xi_cl_sum`,
#'   `xi_top3_yc`, `xi_matchup_foul`, `xi_yc_shock`) and Lag-1 Predicted-XI
#'   (`pxi_yc_sum`, `pxi_fl_sum`, `pxi_wf_sum`, `pxi_tf_sum`, `pxi_cl_sum`,
#'   `pxi_top3_yc`, `pxi_matchup_foul`) columns.
#' @export
compute_xi_card_propensity <- function(player_stats, min_starters = 9L) {
  dt <- data.table::as.data.table(player_stats)
  if (nrow(dt) == 0L) return(data.table::data.table())

  req <- c("match_id", "match_date", "player_id", "team_position")
  miss <- setdiff(req, names(dt))
  if (length(miss) > 0L) {
    cli::cli_abort("{.arg player_stats} missing required columns: {paste(miss, collapse = ', ')}.")
  }

  get_num <- function(cands, def = 0.0) {
    hit <- intersect(cands, names(dt))
    if (length(hit) == 0L) return(rep(def, nrow(dt)))
    v <- suppressWarnings(as.numeric(dt[[hit[1L]]]))
    ifelse(is.finite(v), v, def)
  }
  get_chr <- function(cands, def = "") {
    hit <- intersect(cands, names(dt))
    if (length(hit) == 0L) return(rep(def, nrow(dt)))
    v <- as.character(dt[[hit[1L]]])
    v[is.na(v)] <- def
    v
  }

  mdate <- as.Date(substr(as.character(dt[["match_date"]]), 1L, 10L))
  mid_v <- as.character(dt[["match_id"]])
  pid_v <- as.character(dt[["player_id"]])
  tm_v  <- get_chr(c("team_name", "team_id"), "")
  lg_v  <- get_chr(c("league", "competition"), "ALL")
  tpos_v <- tolower(trimws(as.character(dt[["team_position"]])))
  pos_v <- get_chr(c("position"), "")

  st_hit <- intersect(c("is_starter", "gameStarted"), names(dt))
  gs_v <- if (length(st_hit) > 0L) {
    as.numeric(dt[[st_hit[1L]]] %in% c(TRUE, 1L, 1, "TRUE", "1"))
  } else {
    as.numeric(get_num(c("minsPlayed", "minutes_played", "total_minutes"), 0.0) >= 60.0)
  }
  mp_v <- get_num(c("minsPlayed", "minutes_played", "total_minutes"), 0.0)
  yc_v <- get_num(c("yellowCard", "yellow_cards"), 0.0)
  rc_v <- get_num(c("redCard", "red_cards"), 0.0)
  ac_v <- as.numeric((yc_v > 0.0) | (rc_v > 0.0))
  fl_v <- get_num(c("fouls"), 0.0)
  wf_v <- get_num(c("wasFouled", "was_fouled"), 0.0)
  tf_v <- get_num(c("attemptedTackleFoul", "tackle_fouls"), 0.0)
  cl_v <- get_num(c("challengeLost", "challenges_lost"), 0.0)

  pos_priors <- list(
    "Goalkeeper"           = c(0.06, 0.02, 0.05, 0.01, 0.04),
    "Defender"             = c(0.19, 0.92, 0.65, 0.48, 0.55),
    "Wing Back"            = c(0.18, 0.97, 0.95, 0.56, 0.89),
    "Defensive Midfielder" = c(0.23, 1.32, 1.05, 0.84, 1.04),
    "Midfielder"           = c(0.20, 1.19, 1.15, 0.72, 0.94),
    "Attacking Midfielder" = c(0.15, 1.11, 1.45, 0.63, 0.84),
    "Striker"              = c(0.14, 1.26, 1.35, 0.57, 0.52)
  )
  def_pr <- c(0.18, 1.05, 1.00, 0.55, 0.70)

  dec_slow <- exp(-log(2.0) / 80.0)
  dec_fast <- exp(-log(2.0) / 15.0)
  p_env <- new.env(hash = TRUE, parent = emptyenv())
  tm_last <- new.env(hash = TRUE, parent = emptyenv())
  tm_ew <- new.env(hash = TRUE, parent = emptyenv())

  ord <- order(mdate, mid_v, tpos_v, pid_v)
  valid_ord <- ord[!is.na(mdate[ord])]
  if (length(valid_ord) == 0L) return(data.table::data.table())

  day_splits <- split(valid_ord, mdate[valid_ord])
  out_rows <- list()
  out_i <- 0L
  min_st <- max(1L, as.integer(min_starters))

  for (d_idxs in day_splits) {
    m_splits <- split(d_idxs, mid_v[d_idxs])
    day_tm_updates <- list()
    day_u_i <- 0L

    for (mid in names(m_splits)) {
      idxs <- m_splits[[mid]]
      lg <- lg_v[idxs[1L]]
      h_tm <- ""; a_tm <- ""
      h_yc <- 0; h_ycf <- 0; h_fl <- 0; h_wf <- 0; h_tf <- 0; h_cl <- 0
      a_yc <- 0; a_ycf <- 0; a_fl <- 0; a_wf <- 0; a_tf <- 0; a_cl <- 0
      h_ycs <- numeric(0L); a_ycs <- numeric(0L)
      n_hs <- 0L; n_as <- 0L

      for (i in idxs) {
        is_h <- tpos_v[i] == "home"
        if (is_h && !nzchar(h_tm)) h_tm <- tm_v[i]
        if (!is_h && !nzchar(a_tm)) a_tm <- tm_v[i]
        if (gs_v[i] < 0.5) next

        pr <- pos_priors[[pos_v[i]]]
        if (is.null(pr)) pr <- def_pr
        st <- p_env[[pid_v[i]]]
        if (is.null(st)) {
          yc_r <- pr[1L]; fl_r <- pr[2L]; wf_r <- pr[3L]; tf_r <- pr[4L]; cl_r <- pr[5L]
          ycf_r <- yc_r
        } else {
          m90 <- st[1L]
          yc_r <- (st[2L] + 12.0 * pr[1L]) / (m90 + 12.0)
          fl_r <- (st[3L] + 8.0 * pr[2L]) / (m90 + 8.0)
          wf_r <- (st[4L] + 8.0 * pr[3L]) / (m90 + 8.0)
          tf_r <- (st[5L] + 8.0 * pr[4L]) / (m90 + 8.0)
          cl_r <- (st[6L] + 8.0 * pr[5L]) / (m90 + 8.0)
          ycf_r <- (st[8L] + 8.0 * yc_r) / (st[7L] + 8.0)
        }
        if (is_h) {
          h_yc <- h_yc + yc_r; h_ycf <- h_ycf + ycf_r
          h_fl <- h_fl + fl_r; h_wf <- h_wf + wf_r
          h_tf <- h_tf + tf_r; h_cl <- h_cl + cl_r
          h_ycs <- c(h_ycs, yc_r); n_hs <- n_hs + 1L
        } else {
          a_yc <- a_yc + yc_r; a_ycf <- a_ycf + ycf_r
          a_fl <- a_fl + fl_r; a_wf <- a_wf + wf_r
          a_tf <- a_tf + tf_r; a_cl <- a_cl + cl_r
          a_ycs <- c(a_ycs, yc_r); n_as <- n_as + 1L
        }
      }

      if (n_hs < min_st || n_as < min_st) next
      sh <- 11.0 / n_hs; sa <- 11.0 / n_as
      h_yc <- h_yc * sh; h_ycf <- h_ycf * sh; h_fl <- h_fl * sh
      h_wf <- h_wf * sh; h_tf <- h_tf * sh; h_cl <- h_cl * sh
      a_yc <- a_yc * sa; a_ycf <- a_ycf * sa; a_fl <- a_fl * sa
      a_wf <- a_wf * sa; a_tf <- a_tf * sa; a_cl <- a_cl * sa
      h_top3 <- sum(utils::head(sort(h_ycs, decreasing = TRUE), 3L))
      a_top3 <- sum(utils::head(sort(a_ycs, decreasing = TRUE), 3L))

      hk <- paste(lg, h_tm, sep = "||")
      ak <- paste(lg, a_tm, sep = "||")
      ph <- tm_last[[hk]]; if (is.null(ph)) ph <- c(2.0, 11.5, 11.0, 6.0, 7.5, 0.70)
      pa <- tm_last[[ak]]; if (is.null(pa)) pa <- c(2.0, 11.5, 11.0, 6.0, 7.5, 0.70)
      ew_h <- tm_ew[[hk]]
      ew_a <- tm_ew[[ak]]
      h_base <- if (!is.null(ew_h) && ew_h[2L] > 0.5) ew_h[1L] / ew_h[2L] else h_yc
      a_base <- if (!is.null(ew_a) && ew_a[2L] > 0.5) ew_a[1L] / ew_a[2L] else a_yc

      out_i <- out_i + 1L
      out_rows[[out_i]] <- list(
        match_id = mid,
        xi_yc_sum = h_yc + a_yc,
        xi_ycf_sum = h_ycf + a_ycf,
        xi_fl_sum = h_fl + a_fl,
        xi_wf_sum = h_wf + a_wf,
        xi_tf_sum = h_tf + a_tf,
        xi_cl_sum = h_cl + a_cl,
        xi_top3_yc = h_top3 + a_top3,
        xi_matchup_foul = (h_wf * a_tf + a_wf * h_tf) / 60.0,
        xi_yc_shock = (h_yc - h_base) + (a_yc - a_base),
        pxi_yc_sum = ph[1L] + pa[1L],
        pxi_fl_sum = ph[2L] + pa[2L],
        pxi_wf_sum = ph[3L] + pa[3L],
        pxi_tf_sum = ph[4L] + pa[4L],
        pxi_cl_sum = ph[5L] + pa[5L],
        pxi_top3_yc = ph[6L] + pa[6L],
        pxi_matchup_foul = (ph[3L] * pa[4L] + pa[3L] * ph[4L]) / 60.0
      )
      day_u_i <- day_u_i + 1L
      day_tm_updates[[day_u_i]] <- list(k = hk, v = c(h_yc, h_fl, h_wf, h_tf, h_cl, h_top3))
      day_u_i <- day_u_i + 1L
      day_tm_updates[[day_u_i]] <- list(k = ak, v = c(a_yc, a_fl, a_wf, a_tf, a_cl, a_top3))
    }

    # Strictly post-match updates after emitting all matches on date
    for (u in day_tm_updates) {
      tm_last[[u$k]] <- u$v
      ew <- tm_ew[[u$k]]
      if (is.null(ew)) {
        tm_ew[[u$k]] <- c(u$v[1L], 1.0)
      } else {
        tm_ew[[u$k]] <- c(ew[1L] * 0.85 + u$v[1L], ew[2L] * 0.85 + 1.0)
      }
    }
    for (i in d_idxs) {
      mp <- mp_v[i]
      if (!is.finite(mp) || mp <= 0.0) next
      m90_i <- mp / 90.0
      pid <- pid_v[i]
      st <- p_env[[pid]]
      if (is.null(st)) {
        p_env[[pid]] <- c(m90_i, ac_v[i], fl_v[i], wf_v[i], tf_v[i], cl_v[i], m90_i, ac_v[i])
      } else {
        p_env[[pid]] <- c(
          st[1L] * dec_slow + m90_i,
          st[2L] * dec_slow + ac_v[i],
          st[3L] * dec_slow + fl_v[i],
          st[4L] * dec_slow + wf_v[i],
          st[5L] * dec_slow + tf_v[i],
          st[6L] * dec_slow + cl_v[i],
          st[7L] * dec_fast + m90_i,
          st[8L] * dec_fast + ac_v[i]
        )
      }
    }
  }

  if (out_i == 0L) return(data.table::data.table())
  data.table::rbindlist(out_rows)
}

#' Price Football Total Match Cards Over/Under Using Frozen Total Cards v3 Model
#'
#' Applies the strictly-causal Total Match Cards v3 Negative-Binomial log-link
#' GLM (combining team NB-Kalman card/foul rates, team-adjusted Opta Referee EB,
#' geographic stadium derby proximity from [compute_stadium_derby_distance()],
#' live league-table stakes & dead rubbers from [compute_match_cards_stakes()],
#' and starting-XI player card/foul propensities from
#' [compute_xi_card_propensity()]).
#'
#' Parameters are frozen strictly on Euro-10 matches `< 2025-07-01` (`n = 12,991`,
#' zero Betfair odds in training) and validated one-shot on the untouched
#' `>= 2025-07-01` holdout against Betfair Closing (`-84.4 bps` vs v2,
#' `p = 0.0143` Confirmed-XI; `-62.1 bps`, `p = 0.0328` Predicted-XI). Any
#' missing optional feature column gracefully defaults to its training mean
#' (zero standardized shift).
#'
#' @param features Data frame / `data.table` containing `lg_ewma_v2` (causal
#'   league average total cards, default `4.1` if absent) and any subset of the
#'   v3 feature columns. Raw `xi_*` / `pxi_*` columns from
#'   [compute_xi_card_propensity()] are automatically transformed to `*_log` /
#'   `*_c` if the transformed columns are not already present.
#' @param mode `"confirmed_xi"` (T-60m Confirmed-XI, default) or
#'   `"predicted_xi"` (T-24h Lag-1 Predicted-XI, strictly pre-lineup).
#' @param cards_line Numeric vector of total cards lines to price (default `3.5`).
#' @param nb_size Optional override for Negative-Binomial dispersion `r`
#'   (default `NULL` uses the frozen MLE `r`: `35.965` Confirmed-XI,
#'   `34.760` Predicted-XI).
#' @return A `data.frame` with `exp_total_cards`, `exp_booking_pts`, `nb_size`,
#'   `p_over_cards`, `p_under_cards`, `p_push_cards`, `fair_odds_over`, and
#'   `fair_odds_under`.
#' @export
price_football_total_cards_v2 <- function(features,
                                          mode = c("confirmed_xi", "predicted_xi"),
                                          cards_line = 3.5,
                                          nb_size = NULL) {
  mode <- match.arg(mode)
  par <- .PANNA_CARDS_V3_PARAMS[[mode]]
  df <- as.data.frame(features)
  n <- nrow(df)
  if (n == 0L) {
    return(data.frame(
      exp_total_cards = numeric(0L), exp_booking_pts = numeric(0L),
      nb_size = numeric(0L), p_over_cards = numeric(0L),
      p_under_cards = numeric(0L), p_push_cards = numeric(0L),
      fair_odds_over = numeric(0L), fair_odds_under = numeric(0L)
    ))
  }

  lg_base <- if ("lg_ewma_v2" %in% names(df)) {
    v <- suppressWarnings(as.numeric(df[["lg_ewma_v2"]]))
    ifelse(is.finite(v) & v > 0.5, v, 4.1)
  } else if ("league_cards" %in% names(df)) {
    v <- suppressWarnings(as.numeric(df[["league_cards"]]))
    ifelse(is.finite(v) & v > 0.5, v, 4.1)
  } else {
    rep(4.1, n)
  }

  # Auto-derive transformed XI columns if raw xi_*/pxi_* sums were supplied
  derive_log <- function(raw_c, log_c) {
    if (!(log_c %in% names(df)) && (raw_c %in% names(df))) {
      rv <- suppressWarnings(as.numeric(df[[raw_c]]))
      df[[log_c]] <<- ifelse(is.finite(rv) & rv > 0.5, log(rv / lg_base), NA_real_)
    }
  }
  derive_c <- function(raw_c, c_col, ref_v) {
    if (!(c_col %in% names(df)) && (raw_c %in% names(df))) {
      rv <- suppressWarnings(as.numeric(df[[raw_c]]))
      df[[c_col]] <<- ifelse(is.finite(rv), rv - ref_v, NA_real_)
    }
  }
  derive_log("xi_yc_sum", "xi_yc_sum_log")
  derive_log("xi_ycf_sum", "xi_ycf_sum_log")
  derive_log("pxi_yc_sum", "pxi_yc_sum_log")
  derive_c("xi_fl_sum", "xi_fl_sum_c", 23.0)
  derive_c("xi_wf_sum", "xi_wf_sum_c", 22.0)
  derive_c("xi_tf_sum", "xi_tf_sum_c", 12.0)
  derive_c("xi_cl_sum", "xi_cl_sum_c", 15.0)
  derive_c("xi_top3_yc", "xi_top3_yc_c", 1.4)
  derive_c("xi_matchup_foul", "xi_matchup_foul_c", 4.4)
  derive_c("pxi_fl_sum", "pxi_fl_sum_c", 23.0)
  derive_c("pxi_wf_sum", "pxi_wf_sum_c", 22.0)
  derive_c("pxi_tf_sum", "pxi_tf_sum_c", 12.0)
  derive_c("pxi_cl_sum", "pxi_cl_sum_c", 15.0)
  derive_c("pxi_top3_yc", "pxi_top3_yc_c", 1.4)
  derive_c("pxi_matchup_foul", "pxi_matchup_foul_c", 4.4)

  eta <- log(pmax(0.5, lg_base)) + par$b0
  fnames <- par$features
  for (j in seq_along(fnames)) {
    fn <- fnames[j]
    if (fn %in% names(df)) {
      v <- suppressWarnings(as.numeric(df[[fn]]))
      # Missing values gracefully fall back to training mean (zero shift)
      v <- ifelse(is.finite(v), v, par$xm[j])
      eta <- eta + ((v - par$xm[j]) / par$xs[j]) * par$w[j]
    }
  }
  eta <- pmin(4.0, pmax(-3.5, eta))
  exp_c <- pmax(0.5, exp(eta))
  exp_bp <- 10.65 * exp_c

  ln <- rep_len(suppressWarnings(as.numeric(cards_line)), n)
  ln[!is.finite(ln)] <- 3.5
  sz <- if (is.null(nb_size)) par$r_c else pmax(1.0, as.numeric(nb_size))

  is_int <- abs(ln - round(ln)) < 1e-9
  p_ov_raw <- 1.0 - stats::pnbinom(floor(ln), size = sz, mu = exp_c)
  p_pu <- ifelse(is_int, stats::dnbinom(round(ln), size = sz, mu = exp_c), 0.0)
  p_ov <- pmin(1.0 - 1e-6, pmax(1e-6, p_ov_raw / pmax(1.0 - p_pu, 1e-12)))

  data.frame(
    exp_total_cards = exp_c,
    exp_booking_pts = exp_bp,
    nb_size = rep(sz, n),
    p_over_cards = p_ov,
    p_under_cards = 1.0 - p_ov,
    p_push_cards = p_pu,
    fair_odds_over = 1.0 / pmax(p_ov, 1e-6),
    fair_odds_under = 1.0 / pmax(1.0 - p_ov, 1e-6)
  )
}

# Frozen < 2025-07-01 heteroskedastic NB dispersion parameters for Total Match Cards v4
# (fitted strictly by MLE on Euro-10 < 2025-07-01, n = 12,991, zero Betfair odds in training).
# Verified on Tune CV (2023-24 + 2024-25, n = 6,762: CountNLL 2.16336 -> 2.16055) and
# locked 2025-26 Euro-10 holdout (n = 3,340: CountNLL 2.13192 -> 2.12929).
.PANNA_CARDS_V4_HETERO_DISP <- list(
  a0 = 3.671838,
  b_dead = -0.615453,
  b_ref = -0.317164,
  a_lg = c(
    D1  = -0.240093, E0  =  0.319039, E1  =  0.682979, F1  =  0.350579, I1  =  0.644013,
    N1  = -0.498554, P1  = -0.552726, SC0 =  0.667723, SP1 = -0.473793, T1  = -0.891258
  )
)

#' Compute Heteroskedastic Negative-Binomial Dispersion (`size`) for Total Cards v4
#'
#' Returns match-level NB dispersion `r_i = exp(a0 + a_lg[league] + b_dead * dead_final4 + b_ref * ref_disp_eb)`
#' capturing league-level heterogeneity (`SP1/P1/T1/N1` far more overdispersed
#' than `E0/E1/SC0`), dead-rubber variance expansion (`b_dead = -0.616`, ~1.85x
#' overdispersion in settled final-4 matches), and referee erraticism (`ref_disp_eb`).
#'
#' @param league Character vector of football-data league codes (`"E0"`, `"SP1"`, etc.).
#' @param dead_final4 Numeric/logical indicator (`1` when both clubs are dead in the
#'   final 4 rounds).
#' @param ref_disp_eb Numeric vector of strictly causal referee normalized squared-residual
#'   EB deviation (default `0.0`).
#' @return Numeric vector of positive NB `size` (`r`) values clipped to `[2.5, 200.0]`.
#' @export
compute_hetero_cards_nb_size <- function(league,
                                         dead_final4 = 0.0,
                                         ref_disp_eb = 0.0) {
  n <- length(league)
  if (n == 0L) return(numeric(0L))
  p <- .PANNA_CARDS_V4_HETERO_DISP
  lg_c <- as.character(league)
  a_lg <- unname(p$a_lg[lg_c])
  a_lg[!is.finite(a_lg)] <- 0.0

  dd <- rep_len(suppressWarnings(as.numeric(dead_final4)), n)
  dd[!is.finite(dd)] <- 0.0
  rd <- rep_len(suppressWarnings(as.numeric(ref_disp_eb)), n)
  rd[!is.finite(rd)] <- 0.0

  lr <- pmin(log(200.0), pmax(log(2.5), p$a0 + a_lg + p$b_dead * dd + p$b_ref * rd))
  exp(lr)
}
