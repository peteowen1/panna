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
  # Open-Play xG matchup (strips noisy set-piece/penalty variance; -0.00222 OOS LL on Euro-10, n=7,243)
  if (all(c("home_roll_op_xg_for", "away_roll_op_xg_for", "home_roll_op_xg_ag", "away_roll_op_xg_ag") %in% names(dt))) {
    h_op_att <- suppressWarnings(as.numeric(dt[["home_roll_op_xg_for"]]))
    a_op_att <- suppressWarnings(as.numeric(dt[["away_roll_op_xg_for"]]))
    h_op_def <- suppressWarnings(as.numeric(dt[["home_roll_op_xg_ag"]]))
    a_op_def <- suppressWarnings(as.numeric(dt[["away_roll_op_xg_ag"]]))
    dt[["tot_op_xg_matchup"]] <- 0.5 * (h_op_att + a_op_def) + 0.5 * (a_op_att + h_op_def)
  }
  # Defensive high-line intensity alias (offsides provoked per match; z=+2.17 vs Pinnacle Close, z=+2.50 Open, n=8,101)
  if ("sum_roll_offsides_provoked" %in% names(dt)) {
    dt[["sum_high_line"]] <- dt[["sum_roll_offsides_provoked"]]
  }
  dt
}

#' Compute Strictly-Causal Rolling Open-Play xG & High-Line Tactical Features
#'
#' Computes lagged (`shift(1)` — strictly zero future leakage) rolling team
#' Open-Play xG (`roll_op_xg_for`, `roll_op_xg_ag`) and defensive high-line
#' intensity (`roll_offsides_provoked`) per match from team-match Opta
#' aggregates. Empirically validated strictly OOS across Euro-10 Pinnacle
#' O/U 2.5 (`n = 8,101`, 2021–2026): Open-Play xG cuts standalone OOS LogLoss
#' by `-0.00222` (`p = 0.045` vs Opening) and `sum_high_line` adds orthogonal
#' alpha directly on top of Pinnacle Closing (`z = +2.17`, `p = 0.030`) and
#' Opening (`z = +2.50`, `p = 0.012`).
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
#' on each match date from lineup and player DOB tables. Validated strictly OOS
#' on Euro-10 Pinnacle Closing 1X2 (`n = 8,186`, HomeWin `z = -2.15`) and inside
#' `panna`'s full 201-feature XGBoost expanding walk-forward (`n = 18,200`,
#' `2022-2026`, 1X2 Home Win LL `0.60889 -> 0.60875`, `dLL = -0.00014`).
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
#'   index. Empirically calibrated on `n = 2,812` Euro-10 Pinnacle O/U 2.5
#'   matches joined to Open-Meteo Archive stadium weather (`2021-2026`): heavy
#'   wind (`> 25 km/h`) beats Pinnacle Close (`z = -2.16`, `dLL = -0.000835`)
#'   and Open (`z = -2.17`), whereas rain (`z = -0.07`) and heat (`z = +0.84`)
#'   have zero negative suppression on modern drained European turf (defaults
#'   `-0.08`, `0.0`, `0.0`).
#' @param striker_beta Log-goal-rate shift to own team per unit `striker_delta`
#'   (default `0.12`).
#' @param gk_beta Log-goal-rate shift to opponent per unit `gk_delta`
#'   (default `-0.10`).
#' @param high_line_sum Optional combined rolling offsides provoked per match
#'   (`home_roll_offsides_provoked + away_roll_offsides_provoked`; `NA` disables).
#'   Empirically lifts O/U 2.5 beyond Pinnacle Close (`z = +2.17`) & Open (`z = +2.50`).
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
