#' Football Totals (O/U 2.5 Goals) Symmetric Features & T-60m Context Re-Pricer
#'
#' Production helpers for football totals and pre-kickoff T-60m adjustments:
#' \enumerate{
#'   \item [build_symmetric_totals_features()]: constructs orientation-invariant
#'     total-intensity and matchup features (`sum_*`, `absd_*`, `tot_xg_matchup`)
#'     matching the validated O/U 2.5 Totals v2 benchmark.
#'   \item [compute_lineup_striker_gk_deltas()]: quantifies T-60m confirmed-XI
#'     vs expected-XI starting striker and goalkeeper rating shocks.
#'   \item [adjust_football_totals_context()]: updates `(pred_home_goals,
#'     pred_away_goals)` for roof-aware `sportweather` wind/rain/heat conditions
#'     and T-60m striker/GK shocks, returning mutually coherent 1X2, O/U 2.5,
#'     BTTS, and Asian Handicap probabilities via [dixon_coles_probs_gh()].
#' }
#'
#' @name match-totals
NULL

#' Build Orientation-Invariant Symmetric Totals Features
#'
#' Computes symmetric sum and absolute-difference match intensity features from
#' paired `home_*` / `away_*` columns so O/U 2.5 and BTTS models are strictly
#' invariant to home/away orientation.
#'
#' @param df Data frame or `data.table` with paired `home_*` / `away_*` columns.
#' @param bases Character vector of feature base names to symmetrize (only pairs
#'   where both `home_<base>` and `away_<base>` exist are created).
#' @return A `data.table` with symmetric `sum_<base>` and `absd_<base>` columns
#'   (plus `tot_xg_matchup` and `tot_xg_prod` when rolling xG/xGA columns exist).
#' @export
build_symmetric_totals_features <- function(df,
                                            bases = c("sum_osr", "sum_dsr", "sum_epr_off", "sum_epr_def",
                                                      "max_fwd_osr", "gk_dsr", "gk_panna", "avg_fwd_osr",
                                                      "roll_xg_for", "roll_xg_ag",
                                                      "roll_op_xg_for", "roll_op_xg_ag",
                                                      "roll_offsides_provoked")) {
  dt <- data.table::as.data.table(data.table::copy(df))
  for (b in bases) {
    hc <- paste0("home_", b)
    ac <- paste0("away_", b)
    if (hc %in% names(dt) && ac %in% names(dt)) {
      hv <- suppressWarnings(as.numeric(dt[[hc]]))
      av <- suppressWarnings(as.numeric(dt[[ac]]))
      dt[[paste0("sum_", b)]] <- hv + av
      dt[[paste0("absd_", b)]] <- abs(hv - av)
    }
  }
  if (all(c("home_roll_xg_for", "away_roll_xg_for", "home_roll_xg_ag", "away_roll_xg_ag") %in% names(dt))) {
    h_att <- suppressWarnings(as.numeric(dt[["home_roll_xg_for"]]))
    a_att <- suppressWarnings(as.numeric(dt[["away_roll_xg_for"]]))
    h_def <- suppressWarnings(as.numeric(dt[["home_roll_xg_ag"]]))
    a_def <- suppressWarnings(as.numeric(dt[["away_roll_xg_ag"]]))
    dt[["tot_xg_matchup"]] <- 0.5 * (h_att + a_def) + 0.5 * (a_att + h_def)
    dt[["tot_xg_prod"]] <- sqrt(pmax(0, h_att * a_def)) + sqrt(pmax(0, a_att * h_def))
  }
  # Open-Play xG matchup (strips set-piece/penalty variance; exploratory tuning-sample feature)
  if (all(c("home_roll_op_xg_for", "away_roll_op_xg_for", "home_roll_op_xg_ag", "away_roll_op_xg_ag") %in% names(dt))) {
    h_op_att <- suppressWarnings(as.numeric(dt[["home_roll_op_xg_for"]]))
    a_op_att <- suppressWarnings(as.numeric(dt[["away_roll_op_xg_for"]]))
    h_op_def <- suppressWarnings(as.numeric(dt[["home_roll_op_xg_ag"]]))
    a_op_def <- suppressWarnings(as.numeric(dt[["away_roll_op_xg_ag"]]))
    dt[["tot_op_xg_matchup"]] <- 0.5 * (h_op_att + a_op_def) + 0.5 * (a_op_att + h_op_def)
  }
  # Defensive high-line intensity alias (offsides provoked per match; exploratory tuning-sample feature)
  if ("sum_roll_offsides_provoked" %in% names(dt)) {
    dt[["sum_high_line"]] <- dt[["sum_roll_offsides_provoked"]]
  }
  dt
}

#' Compute Strictly-Causal Rolling Open-Play xG & High-Line Tactical Features
#'
#' Computes lagged (`shift(1)`, zero future leakage) rolling team Open-Play xG
#' (`roll_op_xg_for`, `roll_op_xg_ag`) and defensive high-line intensity
#' (`roll_offsides_provoked`) per match from team-match Opta aggregates.
#' Tuning-sample deltas on 2022-2026 Euro-10 totals are small (within seasonal
#' noise; not validated on a frozen holdout).
#'
#' @param fixtures Data frame with `match_id`, `match_date`, `home_team_id`,
#'   `away_team_id`.
#' @param team_match_stats Data frame with `match_id`, `team_id`, `op_xg`
#'   (open-play xG for), and `offsides_provoked` (defensive offsides provoked).
#' @param window Integer rolling lookback window in matches (default `15L`).
#' @param min_matches Integer minimum prior matches required before emitting
#'   non-NA rolling means (default `5L`).
#' @return A `data.table` keyed by `match_id` with `home_roll_op_xg_for`,
#'   `home_roll_op_xg_ag`, `away_roll_op_xg_for`, `away_roll_op_xg_ag`,
#'   `home_roll_offsides_provoked`, `away_roll_offsides_provoked`, and
#'   `sum_high_line`.
#' @export
compute_opta_totals_tactics <- function(fixtures,
                                        team_match_stats,
                                        window = 15L,
                                        min_matches = 5L) {
  fx <- data.table::as.data.table(fixtures)[, .(
    match_id = as.character(match_id),
    match_date = as.Date(match_date),
    home_team_id = as.character(home_team_id),
    away_team_id = as.character(away_team_id)
  )]
  tm <- data.table::as.data.table(team_match_stats)[, .(
    match_id = as.character(match_id),
    team_id = as.character(team_id),
    op_xg = suppressWarnings(as.numeric(op_xg)),
    offsides_provoked = suppressWarnings(as.numeric(offsides_provoked))
  )]

  long_h <- fx[, .(match_id, match_date, team_id = home_team_id, opp_id = away_team_id, is_home = 1L)]
  long_a <- fx[, .(match_id, match_date, team_id = away_team_id, opp_id = home_team_id, is_home = 0L)]
  lg <- data.table::rbindlist(list(long_h, long_a), use.names = TRUE)
  lg <- merge(lg, tm, by = c("match_id", "team_id"), all.x = TRUE, sort = FALSE)
  opp_tm <- tm[, .(match_id, opp_id = team_id, op_xga = op_xg)]
  lg <- merge(lg, opp_tm, by = c("match_id", "opp_id"), all.x = TRUE, sort = FALSE)
  data.table::setorder(lg, team_id, match_date, match_id)

  w_n <- max(1L, as.integer(window))
  min_m <- max(1L, as.integer(min_matches))
  lag_roll_mean <- function(x) {
    n <- length(x)
    out <- rep(NA_real_, n)
    if (n <= min_m) return(out)
    for (i in (min_m + 1L):n) {
      lo <- max(1L, i - w_n)
      vals <- x[lo:(i - 1L)]
      vals <- vals[is.finite(vals)]
      if (length(vals) >= min_m) out[i] <- mean(vals)
    }
    out
  }

  lg[, `:=`(
    roll_op_xg_for = lag_roll_mean(op_xg),
    roll_op_xg_ag = lag_roll_mean(op_xga),
    roll_offsides_provoked = lag_roll_mean(offsides_provoked)
  ), by = team_id]

  hf <- lg[is_home == 1L, .(
    match_id,
    home_roll_op_xg_for = roll_op_xg_for,
    home_roll_op_xg_ag = roll_op_xg_ag,
    home_roll_offsides_provoked = roll_offsides_provoked
  )]
  af <- lg[is_home == 0L, .(
    match_id,
    away_roll_op_xg_for = roll_op_xg_for,
    away_roll_op_xg_ag = roll_op_xg_ag,
    away_roll_offsides_provoked = roll_offsides_provoked
  )]
  res <- merge(hf, af, by = "match_id", all = TRUE, sort = FALSE)
  res[, sum_high_line := home_roll_offsides_provoked + away_roll_offsides_provoked]
  res
}

#' Compute Starting XI Under-23 Starter Counts (`home_n_u23`, `away_n_u23`, `diff_u23`)
#'
#' Counts starting players strictly under `age_cutoff` years old (default `23.0`)
#' on each match date from lineup and player DOB tables. Uses confirmed match-day
#' starters (T-60m only). The 2022-2026 tuning-sample Home Win LL delta
#' (`-0.00014`) is within noise and is not validated on a frozen holdout.
#'
#' @param fixtures Data frame with `match_id`, `match_date`, `home_team_id`,
#'   `away_team_id`.
#' @param lineups Data frame with `match_id`, `team_id`, `player_id`, and
#'   optional `is_starter` logical column.
#' @param players Data frame with `player_id` and `dob`.
#' @param age_cutoff Numeric age threshold in years (default `23.0`).
#' @return A `data.table` keyed by `match_id` with `home_n_u23`, `away_n_u23`,
#'   and `diff_u23` (`home_n_u23 - away_n_u23`).
#' @export
compute_xi_u23_counts <- function(fixtures,
                                  lineups,
                                  players,
                                  age_cutoff = 23.0) {
  fx <- data.table::as.data.table(fixtures)[, .(
    match_id = as.character(match_id),
    match_date = as.Date(substr(as.character(match_date), 1, 10)),
    home_team_id = as.character(home_team_id),
    away_team_id = as.character(away_team_id)
  )]
  lu <- data.table::as.data.table(lineups)
  if ("is_starter" %in% names(lu)) {
    lu <- lu[is_starter == TRUE]
  }
  lu <- lu[, .(
    match_id = as.character(match_id),
    team_id = as.character(team_id),
    player_id = as.character(player_id)
  )]
  pl <- data.table::as.data.table(players)[, .(
    player_id = as.character(player_id),
    dob_dt = as.Date(dob)
  )]
  pl <- unique(pl[!is.na(dob_dt)], by = "player_id")
  lu <- merge(lu, pl, by = "player_id", all.x = TRUE, sort = FALSE)
  lu <- merge(lu, fx[, .(match_id, match_date)], by = "match_id", all.x = FALSE, sort = FALSE)
  lu[, age := as.numeric(match_date - dob_dt) / 365.25]
  u23 <- lu[, .(n_u23 = sum(!is.na(age) & age >= 14.0 & age < age_cutoff)), by = .(match_id, team_id)]

  res <- merge(fx[, .(match_id, home_team_id, away_team_id)],
               u23[, .(match_id, home_team_id = team_id, home_n_u23 = n_u23)],
               by = c("match_id", "home_team_id"), all.x = TRUE, sort = FALSE)
  res <- merge(res,
               u23[, .(match_id, away_team_id = team_id, away_n_u23 = n_u23)],
               by = c("match_id", "away_team_id"), all.x = TRUE, sort = FALSE)
  res[, diff_u23 := home_n_u23 - away_n_u23]
  res[, .(match_id, home_n_u23, away_n_u23, diff_u23)]
}

#' Compute T-60m Confirmed Starting Striker & Goalkeeper Rating Deltas
#'
#' Compares an announced starting XI against an expected (e.g. Lag-1) starting
#' XI to quantify changes in top-striker attacking quality (`striker_delta`)
#' and starting goalkeeper defensive quality (`gk_delta`).
#'
#' @param confirmed_xi Data frame with `id_col` and `pos_col` (`"gk"`, `"def"`,
#'   `"mid"`, `"fwd"`).
#' @param expected_xi Same structure for the expected starting XI.
#' @param player_ratings Data frame with `id_col`, `fwd_col`, and `gk_col`.
#' @param id_col Player ID column name (default `"player_id"`).
#' @param pos_col Position group column name (default `"pos_group"`).
#' @param fwd_col Forward attacking rating column (default `"osr"`).
#' @param gk_col Goalkeeper defensive rating column (default `"dsr"`).
#' @return Named list with `striker_delta`, `gk_delta`, `gk_changed`,
#'   `n_fwd_confirmed`, `n_fwd_expected`.
#' @export
compute_lineup_striker_gk_deltas <- function(confirmed_xi,
                                             expected_xi,
                                             player_ratings,
                                             id_col = "player_id",
                                             pos_col = "pos_group",
                                             fwd_col = "osr",
                                             gk_col = "dsr") {
  if (is.null(confirmed_xi) || is.null(expected_xi) || is.null(player_ratings) ||
      nrow(confirmed_xi) == 0L || nrow(expected_xi) == 0L || nrow(player_ratings) == 0L) {
    return(list(striker_delta = 0.0, gk_delta = 0.0, gk_changed = FALSE, n_fwd_confirmed = 0L, n_fwd_expected = 0L))
  }

  pr <- data.table::as.data.table(player_ratings)
  p_ids <- as.character(pr[[id_col]])
  fwd_map <- stats::setNames(suppressWarnings(as.numeric(pr[[fwd_col]])), p_ids)
  gk_map <- stats::setNames(suppressWarnings(as.numeric(pr[[gk_col]])), p_ids)

  eval_xi <- function(xi) {
    pos <- tolower(trimws(as.character(xi[[pos_col]])))
    ids <- as.character(xi[[id_col]])
    fwds <- ids[pos == "fwd"]
    gks <- ids[pos == "gk"]
    fv <- unname(fwd_map[fwds]); fv <- fv[is.finite(fv)]
    gv <- unname(gk_map[gks]); gv <- gv[is.finite(gv)]
    list(
      top_fwd = if (length(fv) > 0L) max(fv) else 0.0,
      gk_id = if (length(gks) > 0L) gks[1L] else NA_character_,
      gk_val = if (length(gv) > 0L) gv[1L] else 0.0,
      n_fwd = length(fwds)
    )
  }

  c_st <- eval_xi(confirmed_xi)
  e_st <- eval_xi(expected_xi)
  list(
    striker_delta = c_st$top_fwd - e_st$top_fwd,
    gk_delta = c_st$gk_val - e_st$gk_val,
    gk_changed = !is.na(c_st$gk_id) && !is.na(e_st$gk_id) && !identical(c_st$gk_id, e_st$gk_id),
    n_fwd_confirmed = c_st$n_fwd,
    n_fwd_expected = e_st$n_fwd
  )
}

#' Adjust Expected Football Goals & O/U 2.5 Probabilities for Weather and T-60m Lineups
#'
#' Applies roof-aware `sportweather` suppression (wind disruption, wet-ball
#' precipitation, heat stress; automatically zeroed when `roof_closed = TRUE`)
#' and T-60m confirmed starting striker / goalkeeper shocks on the log-goal-rate
#' scale, then re-prices mutually coherent `prob_H`, `prob_D`, `prob_A`,
#' `prob_over25`, `prob_btts`, and Asian handicaps via [dixon_coles_probs_gh()].
#'
#' @param pred_home_goals,pred_away_goals Baseline expected goals (> 0).
#' @param wind_disruption,wet_ball_index,heat_stress_c,carry_index Weather
#'   indices from [add_sportweather_football_features()] (default `0.0`).
#' @param roof_closed Logical; when `TRUE`, all outdoor weather adjustments are
#'   zeroed (default `FALSE`).
#' @param home_striker_delta,away_striker_delta Confirmed-minus-expected top
#'   striker attacking rating deltas (e.g. from [compute_lineup_striker_gk_deltas()]).
#' @param home_gk_delta,away_gk_delta Confirmed-minus-expected starting GK
#'   defensive rating deltas (positive = stronger keeper, suppressing opponent goals).
#' @param var_h,var_a Log-rate variance parameters passed to [dixon_coles_probs_gh()]
#'   (default `0.02`).
#' @param rho Dixon-Coles low-score dependence parameter (default `-0.10`).
#' @param wind_beta,wet_beta,heat_beta Log-goal-rate shifts per unit weather
#'   index. Exploratory tuning-sample fits on `n = 2,812` Euro-10 matches
#'   joined to observed Open-Meteo Archive stadium weather (`2021-2026`; live
#'   serving uses forecast weather): wind (`z = -2.16`, `dLL = -0.000835`,
#'   uncorrected across 3 weather tests and within noise), rain (`z = -0.07`),
#'   and heat (`z = +0.84`). Defaults (`-0.08`, `0.0`, `0.0`) are not
#'   validated on a frozen holdout.
#' @param striker_beta Log-goal-rate shift to own team per unit `striker_delta`
#'   (default `0.12`).
#' @param gk_beta Log-goal-rate shift to opponent per unit `gk_delta`
#'   (default `-0.10`).
#' @param high_line_sum Optional combined rolling offsides provoked per match
#'   (`home_roll_offsides_provoked + away_roll_offsides_provoked`; `NA` disables).
#'   Exploratory tuning-sample feature (not validated on a frozen holdout).
#' @param high_line_ref League baseline for `high_line_sum` (default `3.6`).
#' @param high_line_beta Symmetric log-goal-rate shift per unit excess
#'   `high_line_sum - high_line_ref` (default `0.015`, capped to `[-0.08, +0.08]`).
#' @return A `data.table` with adjusted `pred_home_goals`, `pred_away_goals`,
#'   `weather_log_shift`, `high_line_log_shift`, `home_lineup_log_shift`,
#'   `away_lineup_log_shift`, and all coherent probability columns from
#'   [dixon_coles_probs_gh()].
#' @export
adjust_football_totals_context <- function(pred_home_goals,
                                           pred_away_goals,
                                           wind_disruption = 0.0,
                                           wet_ball_index = 0.0,
                                           heat_stress_c = 0.0,
                                           carry_index = 0.0,
                                           roof_closed = FALSE,
                                           home_striker_delta = 0.0,
                                           away_striker_delta = 0.0,
                                           home_gk_delta = 0.0,
                                           away_gk_delta = 0.0,
                                           var_h = 0.02,
                                           var_a = 0.02,
                                           rho = -0.10,
                                           wind_beta = -0.08,
                                           wet_beta = 0.0,
                                           heat_beta = 0.0,
                                           striker_beta = 0.12,
                                           gk_beta = -0.10,
                                           high_line_sum = NA_real_,
                                           high_line_ref = 3.6,
                                           high_line_beta = 0.015) {
  n <- max(length(pred_home_goals), length(pred_away_goals))
  rep_num <- function(x) {
    v <- rep_len(suppressWarnings(as.numeric(x)), n)
    ifelse(is.finite(v), v, 0.0)
  }
  lh0 <- log(pmax(0.05, rep_num(pred_home_goals)))
  la0 <- log(pmax(0.05, rep_num(pred_away_goals)))
  rc <- as.logical(rep_len(roof_closed, n))
  rc[is.na(rc)] <- FALSE

  w_shift <- ifelse(
    rc,
    0.0,
    wind_beta * pmax(0.0, rep_num(wind_disruption)) +
      wet_beta * pmax(0.0, rep_num(wet_ball_index)) +
      heat_beta * pmax(0.0, rep_num(heat_stress_c)) +
      0.01 * rep_num(carry_index)
  )
  # Cap extreme weather shift to [-0.35, +0.10] log-rate (~ -30% to +10% goals)
  w_shift <- pmax(-0.35, pmin(0.10, w_shift))

  hl_raw <- rep_len(suppressWarnings(as.numeric(high_line_sum)), n)
  hl_shift <- ifelse(is.finite(hl_raw), high_line_beta * (hl_raw - high_line_ref), 0.0)
  hl_shift <- pmax(-0.08, pmin(0.08, hl_shift))

  h_lu <- pmax(-0.35, pmin(0.35, striker_beta * rep_num(home_striker_delta) + gk_beta * rep_num(away_gk_delta)))
  a_lu <- pmax(-0.35, pmin(0.35, striker_beta * rep_num(away_striker_delta) + gk_beta * rep_num(home_gk_delta)))

  lh <- lh0 + w_shift + hl_shift + h_lu
  la <- la0 + w_shift + hl_shift + a_lu

  dc <- dixon_coles_probs_gh(lh, la, var_h = var_h, var_a = var_a, rho_dc = rho)
  out <- data.table::as.data.table(dc)
  out[, `:=`(
    pred_home_goals = exp(lh),
    pred_away_goals = exp(la),
    weather_log_shift = w_shift,
    high_line_log_shift = hl_shift,
    home_lineup_log_shift = h_lu,
    away_lineup_log_shift = a_lu
  )]
  out
}

# Known European retractable-roof stadiums shielded during rain/high wind
.PANNA_RETRACTABLE_ROOF_RE <- paste(
  c(
    "santiago bernab", "bernabeu", "veltins[- ]arena", "arena aufschalke",
    "deutsche bank park", "waldstadion", "commerzbank",
    "pierre[- ]mauroy", "decathlon arena",
    "johan cruijff", "johan cruyff", "amsterdam arena", "gelredome"
  ),
  collapse = "|"
)

# Frozen Euro-10 Kickoff-Hour Weather O/U 2.5 Offset-Logistic Calibrator
# Fitted strictly on Tune < 2025-07-01 (n = 13,775, L2 lambda = 1000.0) in
# data-raw/eval_football_weather_ou25_oos.py; validated ONE-SHOT on untouched
# Holdout >= 2025-07-01 (n = 3,917): dLL = -0.000948, 95% CI [-0.001721, -0.000165],
# p = 0.0195 (MODEL BETTER), a* = 1.000 (T-24h); dLL = -0.000818, p = 0.039 (T-60m).
# Physics: wind -> Under, rain (match + pre-3h) & warm temp -> Over.
.PANNA_OU25_KICKOFF_WX_PARAMS <- list(
  mu = c(
    wind_ex15 = 2.338211,
    log_rain_2h = 0.116986,
    log_rain_pre3h = 0.174820,
    heavy_wind = 0.032523,
    heavy_rain = 0.016987,
    temp_c_centered = -0.930595
  ),
  sd = c(
    wind_ex15 = 4.563402,
    log_rain_2h = 0.315900,
    log_rain_pre3h = 0.398907,
    heavy_wind = 0.177384,
    heavy_rain = 0.129224,
    temp_c_centered = 6.629533
  ),
  beta_std = c(
    wind_ex15 = -0.006786,
    log_rain_2h = 0.029689,
    log_rain_pre3h = 0.016991,
    heavy_wind = -0.020020,
    heavy_rain = 0.005720,
    temp_c_centered = 0.026170
  )
)

#' Apply Validated Kickoff-Hour Weather Calibration to O/U 2.5 Probabilities
#'
#' Applies the frozen Euro-10 kickoff-hour weather offset-logistic calibrator
#' (`wind -> Under`, `rain & temperature -> Over`) on top of baseline Over 2.5
#' probabilities. Fitted strictly on `< 2025-07-01` (`n = 13,775`, `L2 = 1000`)
#' and validated one-shot on the untouched `>= 2025-07-01` holdout (`n = 3,917`,
#' `delta_ll = -0.000948`, `p = 0.0195` MODEL BETTER, `a* = 1.000`).
#'
#' Automatically shields known European retractable-roof stadiums when
#' `roof_closed = TRUE` or when `rain_mm >= 0.5` or `wind_kmh >= 25.0`. Any
#' missing (`NA`/non-finite) weather inputs gracefully fall back to zero shift
#' (preserving the exact baseline `prob_over25`).
#'
#' @param prob_over25 Numeric vector of baseline Over 2.5 probabilities in `(0, 1)`.
#' @param wind_kmh Kickoff 2-hour mean 10m wind speed in km/h (`NA` skips wind).
#' @param rain_mm Kickoff 2-hour cumulative rainfall in mm (`NA` skips match rain).
#' @param rain_pre3h_mm Pre-match 3-hour cumulative rainfall in mm (`NA` skips).
#' @param temp_c Kickoff ambient temperature in Celsius (`NA` skips temperature).
#' @param roof_closed Logical vector indicating closed stadium roof (default `FALSE`).
#' @param venue Optional character vector of stadium names for automatic
#'   retractable-roof shielding.
#' @param max_logit_shift Maximum absolute logit shift cap for safety (default `0.50`).
#' @return A `data.frame` with `prob_over25`, `weather_logit_shift`, `roof_closed`,
#'   and `weather_applied`.
#' @export
apply_kickoff_weather_ou25 <- function(prob_over25,
                                       wind_kmh = NA_real_,
                                       rain_mm = NA_real_,
                                       rain_pre3h_mm = NA_real_,
                                       temp_c = NA_real_,
                                       roof_closed = FALSE,
                                       venue = NULL,
                                       max_logit_shift = 0.50) {
  p0 <- as.numeric(prob_over25)
  n <- length(p0)
  if (n == 0L) {
    return(data.frame(
      prob_over25 = numeric(0L),
      weather_logit_shift = numeric(0L),
      roof_closed = logical(0L),
      weather_applied = logical(0L)
    ))
  }

  rep_num_na <- function(x) {
    if (is.null(x) || length(x) == 0L) return(rep(NA_real_, n))
    v <- rep_len(suppressWarnings(as.numeric(x)), n)
    ifelse(is.finite(v), v, NA_real_)
  }

  w <- rep_num_na(wind_kmh)
  r2 <- rep_num_na(rain_mm)
  r3 <- rep_num_na(rain_pre3h_mm)
  tc <- rep_num_na(temp_c)

  rc <- rep_len(as.logical(roof_closed), n)
  rc[is.na(rc)] <- FALSE

  if (!is.null(venue) && length(venue) > 0L) {
    vn <- tolower(trimws(rep_len(as.character(venue), n)))
    is_ret <- !is.na(vn) & grepl(.PANNA_RETRACTABLE_ROOF_RE, vn, perl = TRUE)
    bad_wx <- (!is.na(r2) & r2 >= 0.5) | (!is.na(w) & w >= 25.0)
    rc <- rc | (is_ret & bad_wx)
  }

  # Shield wind & rain when roof is closed (ambient temperature stays active)
  w_eff <- ifelse(rc & !is.na(w), 0.0, pmax(0.0, w))
  r2_eff <- ifelse(rc & !is.na(r2), 0.0, pmax(0.0, r2))
  r3_eff <- ifelse(rc & !is.na(r3), 0.0, pmax(0.0, r3))

  applied <- !is.na(w_eff) | !is.na(r2_eff) | !is.na(r3_eff) | !is.na(tc)

  par <- .PANNA_OU25_KICKOFF_WX_PARAMS
  contrib <- function(val, nm) {
    ifelse(is.na(val), 0.0, ((val - par$mu[[nm]]) / par$sd[[nm]]) * par$beta_std[[nm]])
  }

  shift <- contrib(pmax(0.0, w_eff - 15.0), "wind_ex15") +
    contrib(as.numeric(w_eff >= 30.0), "heavy_wind") +
    contrib(log1p(r2_eff), "log_rain_2h") +
    contrib(as.numeric(r2_eff >= 3.0), "heavy_rain") +
    contrib(log1p(r3_eff), "log_rain_pre3h") +
    contrib(tc - 14.0, "temp_c_centered")

  cap <- abs(as.numeric(max_logit_shift))
  shift <- ifelse(applied, pmax(-cap, pmin(cap, shift)), 0.0)

  p_out <- p0
  ok_p <- is.finite(p0) & applied
  if (any(ok_p)) {
    p_clip <- pmin(1.0 - 1e-6, pmax(1e-6, p0[ok_p]))
    p_out[ok_p] <- stats::plogis(stats::qlogis(p_clip) + shift[ok_p])
  }

  data.frame(
    prob_over25 = p_out,
    weather_logit_shift = shift,
    roof_closed = rc,
    weather_applied = applied
  )
}

#' Apply Kickoff-Hour Weather O/U 2.5 Calibration to a Predictions Data Frame
#'
#' Convenience wrapper around [apply_kickoff_weather_ou25()] for live prediction
#' pipelines (`07_predict_fixtures.R`). Auto-detects kickoff-hour weather columns
#' (`wind_kmh`/`wind_avg`, `rain_mm`/`precipitation_total`, `rain_pre3h_mm`,
#' `temp_c`/`temp_avg`, `roof_closed`, `venue`/`venue_name`) and gracefully falls
#' back to the unadjusted baseline when weather columns are absent or `NA`.
#'
#' @param df Data frame containing baseline Over 2.5 probabilities and optional
#'   weather columns.
#' @param prob_col Name of the Over 2.5 probability column (default `"prob_over25"`).
#' @return A `data.frame` from [apply_kickoff_weather_ou25()] aligned to `df`.
#' @export
apply_kickoff_weather_ou25_df <- function(df, prob_col = "prob_over25") {
  if (!is.data.frame(df) || !prob_col %in% names(df)) {
    cli::cli_abort("`df` must be a data.frame containing column {.val {prob_col}}.")
  }
  pick_col <- function(cands, default = NA_real_) {
    hit <- intersect(cands, names(df))
    if (length(hit) > 0L) df[[hit[1L]]] else default
  }
  apply_kickoff_weather_ou25(
    prob_over25 = df[[prob_col]],
    wind_kmh = pick_col(c("wind_kmh", "kickoff_wind_kmh", "wind_avg")),
    rain_mm = pick_col(c("rain_mm", "kickoff_rain_mm", "precipitation_total")),
    rain_pre3h_mm = pick_col(c("rain_pre3h_mm", "kickoff_rain_pre3h_mm")),
    temp_c = pick_col(c("temp_c", "kickoff_temp_c", "temp_avg")),
    roof_closed = pick_col(c("roof_closed"), default = FALSE),
    venue = pick_col(c("venue", "venue_name"), default = NULL)
  )
}

#' Fetch Live Open-Meteo Kickoff-Hour Weather Forecasts for Upcoming Fixtures
#'
#' Joins stadium coordinates (`venue_name`, `venue_latitude`, `venue_longitude`,
#' `local_date`, `local_time`) from `opta_fixtures.parquet` onto upcoming
#' fixtures within Open-Meteo's forecast horizon, queries the Open-Meteo hourly
#' Forecast API (`timezone = "auto"`) in deduplicated location batches, and
#' extracts exact 2-hour match-window `[kickoff_h, kickoff_h + 1]` and pre-3h
#' `[kickoff_h - 3, kickoff_h - 1]` weather features (`wind_kmh`, `rain_mm`,
#' `rain_pre3h_mm`, `temp_c`) matching the Euro-10 O/U 2.5 kickoff calibrator.
#'
#' Played matches and out-of-horizon fixtures remain `NA` so historical rows are
#' never altered and out-of-horizon fixtures fall back cleanly to baseline
#' Dixon-Coles `prob_over25`.
#'
#' @param fixtures Data frame with `match_id`, `match_date`, and optional `split`.
#' @param opta_fixtures_path Path to `opta_fixtures.parquet` (default:
#'   `file.path(opta_data_dir(), "opta_fixtures.parquet")`).
#' @param forecast_days Integer Open-Meteo forecast horizon in days (default `16L`,
#'   clamped to `1..16`).
#' @param batch_size Integer number of unique stadium coordinates per batch HTTP
#'   request (default `25L`).
#' @param timeout_sec Numeric HTTP timeout in seconds per batch (default `20`).
#' @return A copy of `fixtures` with `venue_name`, `wind_kmh`, `rain_mm`,
#'   `rain_pre3h_mm`, and `temp_c` populated for upcoming fixtures with live
#'   Open-Meteo forecasts (plus attribute `"kickoff_weather_meta"`).
#' @keywords internal
fetch_kickoff_weather_for_fixtures <- function(fixtures,
                                               opta_fixtures_path = NULL,
                                               forecast_days = 16L,
                                               batch_size = 25L,
                                               timeout_sec = 20) {
  out <- fixtures
  n <- nrow(out)
  if (n == 0L || !"match_id" %in% names(out)) return(out)

  ensure_num_col <- function(col) {
    if (!col %in% names(out)) out[[col]] <<- rep(NA_real_, n)
  }
  ensure_num_col("wind_kmh")
  ensure_num_col("rain_mm")
  ensure_num_col("rain_pre3h_mm")
  ensure_num_col("temp_c")
  if (!"venue_name" %in% names(out)) out$venue_name <- rep(NA_character_, n)

  if (is.null(opta_fixtures_path) || !nzchar(opta_fixtures_path)) {
    opta_fixtures_path <- file.path(opta_data_dir(), "opta_fixtures.parquet")
  }
  if (!file.exists(opta_fixtures_path) || !requireNamespace("arrow", quietly = TRUE) ||
      !requireNamespace("httr2", quietly = TRUE) || !requireNamespace("jsonlite", quietly = TRUE)) {
    attr(out, "kickoff_weather_meta") <- list(n_in_window = 0L, n_geocoded = 0L, n_fetched = 0L, n_locations = 0L)
    return(out)
  }

  # Restrict strictly to upcoming fixtures within the Open-Meteo forecast horizon
  is_up <- if ("split" %in% names(out)) out$split == "fixture" else rep(TRUE, n)
  md <- suppressWarnings(as.Date(substr(as.character(out$match_date), 1L, 10L)))
  today <- Sys.Date()
  horizon <- max(1L, min(16L, as.integer(forecast_days)))
  in_win <- which(is_up & !is.na(md) & md >= (today - 1L) & md <= (today + horizon - 1L))
  if (length(in_win) == 0L) {
    attr(out, "kickoff_weather_meta") <- list(n_in_window = 0L, n_geocoded = 0L, n_fetched = 0L, n_locations = 0L)
    return(out)
  }

  # Read only the required venue + local kickoff time columns from opta_fixtures.parquet
  pq_cols <- names(arrow::open_dataset(opta_fixtures_path)$schema)
  want_cols <- c("match_id", "venue_name", "venue_latitude", "venue_longitude", "local_date", "local_time")
  if (!all(c("match_id", "venue_latitude", "venue_longitude") %in% pq_cols)) {
    attr(out, "kickoff_weather_meta") <- list(n_in_window = length(in_win), n_geocoded = 0L, n_fetched = 0L, n_locations = 0L)
    return(out)
  }
  fx_meta <- as.data.frame(arrow::read_parquet(
    opta_fixtures_path,
    col_select = intersect(want_cols, pq_cols)
  ))
  fx_meta$match_id <- as.character(fx_meta$match_id)
  fx_meta <- fx_meta[!duplicated(fx_meta$match_id), , drop = FALSE]

  m_idx <- match(as.character(out$match_id[in_win]), fx_meta$match_id)
  matched <- !is.na(m_idx)
  if (!any(matched)) {
    attr(out, "kickoff_weather_meta") <- list(n_in_window = length(in_win), n_geocoded = 0L, n_fetched = 0L, n_locations = 0L)
    return(out)
  }

  sub_rows <- in_win[matched]
  sub_meta <- fx_meta[m_idx[matched], , drop = FALSE]

  # Populate venue_name where missing
  if ("venue_name" %in% names(sub_meta)) {
    vn <- as.character(sub_meta$venue_name)
    fill_vn <- is.na(out$venue_name[sub_rows]) & !is.na(vn) & nzchar(vn)
    out$venue_name[sub_rows[fill_vn]] <- vn[fill_vn]
  }

  lat <- suppressWarnings(as.numeric(sub_meta$venue_latitude))
  lon <- suppressWarnings(as.numeric(sub_meta$venue_longitude))
  ld <- if ("local_date" %in% names(sub_meta)) {
    s <- as.character(sub_meta$local_date)
    ifelse(!is.na(s) & nchar(s) >= 10L, substr(s, 1L, 10L), as.character(md[sub_rows]))
  } else {
    as.character(md[sub_rows])
  }
  lt <- if ("local_time" %in% names(sub_meta)) as.character(sub_meta$local_time) else rep(NA_character_, length(sub_rows))

  valid_geo <- is.finite(lat) & is.finite(lon) & abs(lat) <= 90 & abs(lon) <= 180 &
    !is.na(ld) & grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", ld)
  if (!any(valid_geo)) {
    attr(out, "kickoff_weather_meta") <- list(n_in_window = length(in_win), n_geocoded = 0L, n_fetched = 0L, n_locations = 0L)
    return(out)
  }

  geo_rows <- sub_rows[valid_geo]
  geo_lat <- round(lat[valid_geo], 3L)
  geo_lon <- round(lon[valid_geo], 3L)
  geo_ld <- ld[valid_geo]
  geo_lt <- lt[valid_geo]

  loc_key <- sprintf("%.3f,%.3f", geo_lat, geo_lon)
  uniq_keys <- unique(loc_key)
  u_idx <- match(uniq_keys, loc_key)
  u_lat <- geo_lat[u_idx]
  u_lon <- geo_lon[u_idx]

  # Fetch Open-Meteo hourly forecasts in deduplicated location batches
  hourly_by_loc <- new.env(hash = TRUE, parent = emptyenv())
  bs <- max(1L, as.integer(batch_size))
  n_loc <- length(uniq_keys)
  starts <- seq.int(1L, n_loc, by = bs)

  for (st in starts) {
    en <- min(n_loc, st + bs - 1L)
    idx_b <- st:en
    url <- paste0(
      "https://api.open-meteo.com/v1/forecast",
      "?latitude=", paste(sprintf("%.3f", u_lat[idx_b]), collapse = ","),
      "&longitude=", paste(sprintf("%.3f", u_lon[idx_b]), collapse = ","),
      "&hourly=temperature_2m,precipitation,wind_speed_10m",
      "&forecast_days=", horizon,
      "&timezone=auto"
    )
    js <- tryCatch({
      resp <- httr2::request(url) |>
        httr2::req_headers(`User-Agent` = "panna-r-package/0.2.0") |>
        httr2::req_timeout(timeout_sec) |>
        httr2::req_retry(max_tries = 3L, backoff = function(i) 2^i) |>
        httr2::req_perform()
      jsonlite::fromJSON(httr2::resp_body_string(resp), simplifyVector = FALSE)
    }, error = function(e) {
      NULL
    })
    if (is.null(js)) next

    # Single location returns an object with $hourly; multiple return a list of objects
    items <- if (!is.null(js$hourly)) list(js) else js
    if (length(items) != length(idx_b)) next

    for (j in seq_along(idx_b)) {
      h <- items[[j]]$hourly
      if (is.null(h) || is.null(h$time) || length(h$time) == 0L) next
      to_num <- function(lst) {
        vapply(lst, function(x) if (is.null(x)) NA_real_ else as.numeric(x), numeric(1L))
      }
      hourly_by_loc[[uniq_keys[idx_b[j]]]] <- list(
        time = as.character(unlist(h$time, use.names = FALSE)),
        temp = to_num(h$temperature_2m),
        rain = to_num(h$precipitation),
        wind = to_num(h$wind_speed_10m)
      )
    }
  }

  # Extract exact 2-hour match window [kickoff_h, kickoff_h+1] and pre-3h [kickoff_h-3, kickoff_h-1]
  n_fetched <- 0L
  for (k in seq_along(geo_rows)) {
    hdat <- hourly_by_loc[[loc_key[k]]]
    if (is.null(hdat)) next

    hr <- 15L
    t_str <- geo_lt[k]
    if (!is.na(t_str) && grepl("^[0-9]{2}", t_str)) {
      hr_parsed <- suppressWarnings(as.integer(substr(t_str, 1L, 2L)))
      if (is.finite(hr_parsed) && hr_parsed >= 0L && hr_parsed <= 23L) hr <- hr_parsed
    }
    t_key <- sprintf("%sT%02d:00", geo_ld[k], hr)
    pos <- match(t_key, hdat$time)
    if (is.na(pos) || (pos + 1L) > length(hdat$time)) next

    sl <- pos:(pos + 1L)
    w_mean <- mean(hdat$wind[sl], na.rm = TRUE)
    r_2h <- sum(hdat$rain[sl], na.rm = TRUE)
    r_pre <- if (pos > 1L) sum(hdat$rain[max(1L, pos - 3L):(pos - 1L)], na.rm = TRUE) else 0.0
    t_mean <- mean(hdat$temp[sl], na.rm = TRUE)

    if (!is.finite(w_mean) || !is.finite(r_2h) || !is.finite(t_mean)) next

    ri <- geo_rows[k]
    if (!is.finite(out$wind_kmh[ri])) out$wind_kmh[ri] <- w_mean
    if (!is.finite(out$rain_mm[ri])) out$rain_mm[ri] <- r_2h
    if (!is.finite(out$rain_pre3h_mm[ri])) out$rain_pre3h_mm[ri] <- r_pre
    if (!is.finite(out$temp_c[ri])) out$temp_c[ri] <- t_mean
    n_fetched <- n_fetched + 1L
  }

  attr(out, "kickoff_weather_meta") <- list(
    n_in_window = length(in_win),
    n_geocoded = length(geo_rows),
    n_fetched = n_fetched,
    n_locations = n_loc
  )
  out
}
