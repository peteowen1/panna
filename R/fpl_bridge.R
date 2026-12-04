#' Cross-Verse `fplverse` Availability Bridge & Football Derivative Market Pricer
#'
#' Bridges daily FPL player availability snapshots (`bootstrap-static_*.json`
#' already archived in `fplverse/data/raw/fpl/`) into `panna`'s T-24h
#' pre-lineup pipeline, and prices coherent derivative football markets
#' (Over/Under, BTTS, Asian Handicaps, Clean Sheets) directly from `panna`'s
#' expected goals `(pred_home_goals, pred_away_goals)`.
#'
#' @name fpl-bridge
NULL

#' Load strictly-causal FPL player availability snapshot (`<= asof_date`)
#'
#' Reads the latest timestamped `bootstrap-static_YYYYMMDD-HHMM.json` on or
#' before `asof_date` from `fpl_dir` (defaulting to the sibling `fplverse`
#' raw snapshot directory) and returns per-player availability probabilities
#' plus team-level regular-starter absence summaries.
#'
#' @param fpl_dir Directory containing `bootstrap-static_*.json` files, or direct
#'   path to a single `bootstrap-static_*.json` file.
#' @param asof_date Optional `Date` cutoff for strictly causal historical replay
#'   (default `Sys.Date()`). Only snapshots dated `<= asof_date` are eligible.
#' @return A `data.table` with `team`, `player_name`, `web_name`, `position`,
#'   `status`, `play_prob`, `minutes`, `now_cost`, and `snapshot_date`.
#' @export
load_fpl_availability <- function(fpl_dir = "C:/dev/fplverse/data/raw/fpl",
                                  asof_date = Sys.Date()) {
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Package 'jsonlite' is required for load_fpl_availability().", call. = FALSE)
  }
  asof <- as.Date(asof_date)
  snap_file <- NULL
  snap_date <- asof

  if (file.exists(fpl_dir) && !dir.exists(fpl_dir)) {
    snap_file <- fpl_dir
    m <- regmatches(basename(snap_file), regexpr("[0-9]{8}", basename(snap_file)))
    if (length(m) == 1L && nzchar(m)) snap_date <- as.Date(m, format = "%Y%m%d")
  } else if (dir.exists(fpl_dir)) {
    cand <- list.files(fpl_dir, pattern = "^bootstrap-static_[0-9]{8}.*\\.json$", full.names = TRUE)
    if (length(cand) == 0L) return(data.table::data.table())
    ds <- as.Date(sub("^bootstrap-static_([0-9]{8}).*$", "\\1", basename(cand)), format = "%Y%m%d")
    ok <- !is.na(ds) & ds <= asof
    if (!any(ok)) return(data.table::data.table())
    cand <- cand[ok]; ds <- ds[ok]
    ord <- order(ds, basename(cand))
    snap_file <- cand[ord[length(ord)]]
    snap_date <- ds[ord[length(ord)]]
  } else {
    return(data.table::data.table())
  }

  raw <- jsonlite::fromJSON(snap_file, simplifyDataFrame = TRUE)
  teams <- raw$teams[, c("id", "name", "short_name"), drop = FALSE]
  els <- raw$elements
  pos_map <- c("1" = "GK", "2" = "DEF", "3" = "MID", "4" = "FWD")

  cop <- suppressWarnings(as.numeric(els$chance_of_playing_next_round))
  st <- as.character(els$status)
  play_prob <- ifelse(
    st == "a" & (is.na(cop) | cop >= 100), 1.0,
    ifelse(st %in% c("i", "s", "u", "n"), 0.0,
           ifelse(is.finite(cop), pmin(1.0, pmax(0.0, cop / 100.0)), 0.5))
  )
  tm_idx <- match(els$team, teams$id)
  data.table::data.table(
    team = as.character(teams$name[tm_idx]),
    team_short = as.character(teams$short_name[tm_idx]),
    player_name = trimws(paste(els$first_name, els$second_name)),
    web_name = as.character(els$web_name),
    position = unname(pos_map[as.character(els$element_type)]),
    status = st,
    play_prob = as.numeric(play_prob),
    minutes = as.numeric(els$minutes),
    now_cost = as.numeric(els$now_cost) / 10.0,
    snapshot_date = snap_date
  )
}

#' Summarise team-level missing starter burden from FPL availability
#'
#' Computes each club's expected unavailable share of regular-starter minutes
#' and squad cost (`missing_min_share`, `missing_cost_share`, `n_key_out`)
#' so T-24h pre-lineup football models know when key EPL starters are injured
#' or suspended before team sheets drop.
#'
#' @param avail `data.table` returned by [load_fpl_availability()].
#' @param min_starter_minutes Minimum season minutes to treat a player as a
#'   regular squad contributor (default `180`).
#' @return A `data.table` keyed by `team` with `missing_min_share`,
#'   `missing_cost_share`, and `n_key_out`.
#' @export
summarise_fpl_team_availability <- function(avail, min_starter_minutes = 180) {
  dt <- data.table::as.data.table(avail)
  if (nrow(dt) == 0L) {
    return(data.table::data.table(
      team = character(0L), missing_min_share = numeric(0L),
      missing_cost_share = numeric(0L), n_key_out = integer(0L)
    ))
  }
  dt[, `:=`(
    miss_w = 1.0 - pmin(1.0, pmax(0.0, as.numeric(play_prob))),
    reg = as.numeric(minutes) >= as.numeric(min_starter_minutes)
  )]
  dt[, .(
    missing_min_share = sum(miss_w * as.numeric(minutes), na.rm = TRUE) /
      pmax(1.0, sum(as.numeric(minutes), na.rm = TRUE)),
    missing_cost_share = sum(miss_w * as.numeric(now_cost) * as.numeric(reg), na.rm = TRUE) /
      pmax(1.0, sum(as.numeric(now_cost) * as.numeric(reg), na.rm = TRUE)),
    n_key_out = as.integer(sum(reg & play_prob <= 0.25, na.rm = TRUE))
  ), by = team]
}

#' Price coherent Football derivative markets from expected goals (Dixon-Coles)
#'
#' Computes exact, mutually coherent derivative market probabilities directly
#' from `panna`'s expected goals `(lambda_home, lambda_away)` with optional
#' Dixon-Coles low-score correlation `rho`: Over/Under `1.5`/`2.5`/`3.5`,
#' BTTS (`Yes`), Clean Sheets, and Asian Handicaps (`-1.5`, `-0.5`, `+0.5`, `+1.5`).
#'
#' @param lambda_home,lambda_away Positive numeric vectors of expected goals.
#' @param rho Dixon-Coles low-score dependence parameter (default `-0.05`).
#' @param max_goals Truncation grid size per team (default `10L`).
#' @return A `data.frame` of coherent derivative probabilities.
#' @export
price_football_derivatives <- function(lambda_home,
                                       lambda_away,
                                       rho = -0.05,
                                       max_goals = 10L) {
  lh <- pmax(1e-4, as.numeric(lambda_home))
  la <- pmax(1e-4, as.numeric(lambda_away))
  n <- length(lh)
  if (length(la) != n) stop("lambda_home and lambda_away must have equal length.", call. = FALSE)
  G <- as.integer(max_goals)
  g <- 0:G

  p_h <- numeric(n); p_d <- numeric(n); p_a <- numeric(n)
  p_o15 <- numeric(n); p_o25 <- numeric(n); p_o35 <- numeric(n)
  p_btts <- numeric(n); p_cs_h <- numeric(n); p_cs_a <- numeric(n)
  p_ah_hm15 <- numeric(n); p_ah_hp15 <- numeric(n)

  hg_mat <- outer(g, g, function(i, j) i)
  ag_mat <- outer(g, g, function(i, j) j)
  tot_mat <- hg_mat + ag_mat
  diff_mat <- hg_mat - ag_mat

  for (k in seq_len(n)) {
    ph <- stats::dpois(g, lh[k])
    pa <- stats::dpois(g, la[k])
    M <- outer(ph, pa)
    # Dixon-Coles tau adjustment on {0,1} x {0,1}
    if (is.finite(rho) && abs(rho) > 1e-12) {
      M[1L, 1L] <- M[1L, 1L] * pmax(0.0, 1.0 - lh[k] * la[k] * rho)
      M[1L, 2L] <- M[1L, 2L] * pmax(0.0, 1.0 + lh[k] * rho)
      M[2L, 1L] <- M[2L, 1L] * pmax(0.0, 1.0 + la[k] * rho)
      M[2L, 2L] <- M[2L, 2L] * pmax(0.0, 1.0 - rho)
    }
    M <- M / sum(M)
    p_h[k] <- sum(M[diff_mat > 0])
    p_d[k] <- sum(M[diff_mat == 0])
    p_a[k] <- sum(M[diff_mat < 0])
    p_o15[k] <- sum(M[tot_mat >= 2L])
    p_o25[k] <- sum(M[tot_mat >= 3L])
    p_o35[k] <- sum(M[tot_mat >= 4L])
    p_btts[k] <- sum(M[hg_mat >= 1L & ag_mat >= 1L])
    p_cs_h[k] <- sum(M[, 1L])
    p_cs_a[k] <- sum(M[1L, ])
    p_ah_hm15[k] <- sum(M[diff_mat >= 2L])
    p_ah_hp15[k] <- sum(M[diff_mat >= -1L])
  }

  data.frame(
    p_home = p_h, p_draw = p_d, p_away = p_a,
    p_over_1_5 = p_o15, p_over_2_5 = p_o25, p_over_3_5 = p_o35,
    p_btts_yes = p_btts,
    p_clean_sheet_home = p_cs_h, p_clean_sheet_away = p_cs_a,
    p_ah_home_m1_5 = p_ah_hm15, p_ah_home_p1_5 = p_ah_hp15
  )
}

#' Adjust T-24h expected goals using FPL availability gaps
#'
#' Applies a strictly-causal injury/availability multiplier from
#' [summarise_fpl_team_availability()] to pre-match expected goals
#' (`lambda_home`, `lambda_away`), attenuating a club's expected attack and
#' slightly raising its expected goals conceded when high-minute / high-value
#' starters are ruled out or doubtful.
#'
#' @param lambda_home,lambda_away Baseline expected goals vectors.
#' @param home_missing_min_share,away_missing_min_share Missing expected-minutes
#'   share (`[0, 1]`) for home and away teams.
#' @param home_missing_cost_share,away_missing_cost_share Optional missing
#'   squad-cost share (`[0, 1]`, defaults to `missing_min_share`).
#' @param atk_elasticity Fractional attack drop per unit weighted absence
#'   (default `0.35`, e.g., 20% key squad missing -> ~7% lower xG).
#' @param def_elasticity Fractional opponent xG rise per unit weighted absence
#'   (default `0.25`).
#' @return A `data.frame` with `adj_lambda_home`, `adj_lambda_away`,
#'   `home_avail_factor`, and `away_avail_factor`.
#' @export
apply_fpl_availability_adjustment <- function(lambda_home,
                                              lambda_away,
                                              home_missing_min_share = 0.0,
                                              away_missing_min_share = 0.0,
                                              home_missing_cost_share = home_missing_min_share,
                                              away_missing_cost_share = away_missing_min_share,
                                              atk_elasticity = 0.35,
                                              def_elasticity = 0.25) {
  lh <- pmax(0.05, as.numeric(lambda_home))
  la <- pmax(0.05, as.numeric(lambda_away))
  n <- max(length(lh), length(la))
  rep_c <- function(x) {
    v <- rep_len(as.numeric(x), n)
    pmin(1.0, pmax(0.0, ifelse(is.finite(v), v, 0.0)))
  }
  lh <- rep_len(lh, n); la <- rep_len(la, n)
  hm <- 0.5 * rep_c(home_missing_min_share) + 0.5 * rep_c(home_missing_cost_share)
  am <- 0.5 * rep_c(away_missing_min_share) + 0.5 * rep_c(away_missing_cost_share)

  h_atk <- exp(-atk_elasticity * hm)
  a_atk <- exp(-atk_elasticity * am)
  h_def_leak <- exp(def_elasticity * hm)
  a_def_leak <- exp(def_elasticity * am)

  data.frame(
    adj_lambda_home = lh * h_atk * a_def_leak,
    adj_lambda_away = la * a_atk * h_def_leak,
    home_avail_factor = h_atk / h_def_leak,
    away_avail_factor = a_atk / a_def_leak
  )
}

#' Strictly-causal Opta Matchup-Style Tensor Features (Set-Piece & Pressing)
#'
#' Computes strictly lagged (`< match_date`) EWMA team style profiles from
#' match-level tactical counts — **Set-Piece Threat vs Set-Piece Vulnerability**
#' (`sp_xg_for` / `sp_xg_against`) and **Directness / Transition vs High-Press**
#' (`direct_ratio`, `press_intensity`) — and produces symmetric matchup-interaction
#' differentials for `(home_team, away_team)`.
#'
#' @param team_matches Data frame / `data.table` with one row per `(match_id,
#'   match_date, team, is_home)` containing `sp_xg_for`, `sp_xg_against`, and
#'   optional `direct_ratio` and `press_intensity`.
#' @param alpha EWMA decay rate per match (default `0.15`).
#' @return A `data.table` keyed by `match_id` with `sp_matchup_diff`
#'   (`home_sp_threat * away_sp_vuln - away_sp_threat * home_sp_vuln`),
#'   `direct_press_diff`, and lagged team style ratings.
#' @export
compute_matchup_style_features <- function(team_matches, alpha = 0.15) {
  dt <- data.table::copy(data.table::as.data.table(team_matches))
  if (nrow(dt) == 0L) return(data.table::data.table())
  dt[, match_date := as.Date(match_date)]
  if (!"direct_ratio" %in% names(dt)) dt[, direct_ratio := 0.0]
  if (!"press_intensity" %in% names(dt)) dt[, press_intensity := 0.0]

  data.table::setorderv(dt, c("team", "match_date", "match_id"))
  lag_ewma <- function(x, a) {
    n <- length(x)
    out <- numeric(n)
    if (n <= 1L) return(out)
    cur <- 0.0
    for (i in seq_len(n)) {
      out[i] <- cur
      v <- if (is.finite(x[i])) as.numeric(x[i]) else cur
      cur <- (1.0 - a) * cur + a * v
    }
    out
  }

  dt[, `:=`(
    ew_sp_for = lag_ewma(sp_xg_for, alpha),
    ew_sp_agn = lag_ewma(sp_xg_against, alpha),
    ew_direct = lag_ewma(direct_ratio, alpha),
    ew_press  = lag_ewma(press_intensity, alpha)
  ), by = team]

  h <- dt[is_home == TRUE, .(
    match_id,
    h_sp_for = ew_sp_for, h_sp_agn = ew_sp_agn,
    h_direct = ew_direct, h_press  = ew_press
  )]
  a <- dt[is_home == FALSE, .(
    match_id,
    a_sp_for = ew_sp_for, a_sp_agn = ew_sp_agn,
    a_direct = ew_direct, a_press  = ew_press
  )]
  m <- merge(h, a, by = "match_id")
  m[, `:=`(
    sp_matchup_diff   = h_sp_for * a_sp_agn - a_sp_for * h_sp_agn,
    direct_press_diff = h_direct * a_press  - a_direct * h_press
  )]
  m[]
}
