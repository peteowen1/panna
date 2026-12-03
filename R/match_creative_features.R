#' Strictly-Causal Football Creative Match Features (Model v7)
#'
#' Computes four orthogonal, zero-leakage feature families proven in
#' `eval_v7_football_creative.R` (EPL Pinnacle closing LL `0.95110 -> 0.95043`,
#' OOS Pinnacle blend `w = 0.25`, capped `<= 8.0` Pinnacle ROI `+5.83%` at
#' `>= 3pp` / `+8.16%` at `>= 5pp`):
#' \enumerate{
#'   \item **Finishing-luck mean-reversion (`home_fin_luck`, `away_fin_luck`,
#'     `fin_luck_diff`)**: strictly lagged per-team EWMA of `goals_for - xg_for`.
#'   \item **Goalkeeper / defensive-luck mean-reversion (`home_gk_luck`,
#'     `away_gk_luck`, `gk_luck_diff`)**: strictly lagged per-team EWMA of
#'     `xg_against - goals_against`.
#'   \item **Cross-competition fixture congestion (`home_rest_days`,
#'     `away_rest_days`, `rest_days_diff`, `home_short_rest`, `away_short_rest`,
#'     `short_rest_diff`, `home_m14`, `away_m14`, `m14_diff`)**: exact days
#'     since prior match across all competitions, short-rest (`<= 3.5` days)
#'     flag, and matches played in the strictly preceding 14 days.
#'   \item **Newly-promoted / league-transition shock (`home_promoted`,
#'     `away_promoted`, `promoted_diff`)**: binary indicator for teams with
#'     fewer than `promoted_min_matches` (default `10`) matches in the same
#'     league over the preceding 400 days.
#' }
#'
#' All column names follow [mirror_match_rows()] conventions (`home_*` /
#' `away_*` pairs and `*_diff` signed columns) so orientation mirroring is
#' exact automatically.
#'
#' @param matches Data frame or `data.table` with at minimum `match_id`,
#'   `match_date`, `league`, `home_team`, `away_team`, `home_goals`,
#'   `away_goals`, and optionally `home_xg`, `away_xg`. May include upcoming
#'   unplayed fixtures (`home_goals = NA`); unplayed matches receive causal
#'   pre-match features from strictly earlier played matches without updating
#'   post-match state.
#' @param alpha EWMA smoothing factor for finishing & GK luck (default `0.16`).
#' @param min_xg_matches Minimum prior matches with finite xG before emitting
#'   non-`NA` finishing/GK luck (default `3L`).
#' @param short_rest_days Rest threshold in days defining midweek congestion
#'   (default `3.5`).
#' @param promoted_min_matches Minimum matches in the same league over the
#'   preceding 400 days to be considered established (default `10L`).
#' @return A `data.table` keyed by `match_id` containing the creative features
#'   ready to join onto `matches`, or `matches` augmented with those columns
#'   when `join = TRUE` (default).
#' @param join Logical; if `TRUE` (default), returns `matches` with the new
#'   columns attached (replacing any pre-existing copies).
#' @export
add_match_creative_features <- function(matches,
                                        alpha = 0.16,
                                        min_xg_matches = 3L,
                                        short_rest_days = 3.5,
                                        promoted_min_matches = 10L,
                                        join = TRUE) {
  dt <- data.table::as.data.table(matches)
  if (nrow(dt) == 0L) return(matches)

  req <- c("match_id", "match_date", "league", "home_team", "away_team")
  miss <- setdiff(req, names(dt))
  if (length(miss) > 0L) {
    stop("add_match_creative_features(): missing required columns: ",
         paste(miss, collapse = ", "), call. = FALSE)
  }

  has_goals <- all(c("home_goals", "away_goals") %in% names(dt))
  has_xg <- all(c("home_xg", "away_xg") %in% names(dt))

  hg <- if (has_goals) as.numeric(dt$home_goals) else rep(NA_real_, nrow(dt))
  ag <- if (has_goals) as.numeric(dt$away_goals) else rep(NA_real_, nrow(dt))
  hx <- if (has_xg) as.numeric(dt$home_xg) else rep(NA_real_, nrow(dt))
  ax <- if (has_xg) as.numeric(dt$away_xg) else rep(NA_real_, nrow(dt))
  md <- as.Date(dt$match_date)

  is_played <- is.finite(hg) & is.finite(ag)

  tm_long <- data.table::rbindlist(list(
    data.table::data.table(
      match_id = dt$match_id, match_date = md, league = as.character(dt$league),
      team = as.character(dt$home_team), is_home = 1L, played = is_played,
      gf = hg, ga = ag, xgf = hx, xga = ax
    ),
    data.table::data.table(
      match_id = dt$match_id, match_date = md, league = as.character(dt$league),
      team = as.character(dt$away_team), is_home = 0L, played = is_played,
      gf = ag, ga = hg, xgf = ax, xga = hx
    )
  ))
  data.table::setorderv(tm_long, c("team", "match_date", "match_id"))

  ewma_lag_played <- function(x, pl, a, min_n) {
    n <- length(x)
    out <- rep(NA_real_, n)
    acc <- 0.0
    cnt <- 0L
    for (k in seq_len(n)) {
      if (cnt >= min_n) out[k] <- acc
      if (pl[k] && is.finite(x[k])) {
        cnt <- cnt + 1L
        ae <- if (cnt < 6L) 1 / cnt else a
        acc <- if (cnt == 1L) x[k] else (1 - ae) * acc + ae * x[k]
      }
    }
    out
  }

  rest_and_recent <- function(dates, pl, win_days) {
    d <- as.integer(dates)
    n <- length(d)
    rest_out <- rep(NA_real_, n)
    cnt_out <- integer(n)
    last_played_day <- NA_integer_
    played_days <- integer(n)
    np <- 0L
    j <- 1L
    for (i in seq_len(n)) {
      di <- d[i]
      if (!is.na(last_played_day) && di > last_played_day) {
        rest_out[i] <- min(21.0, max(1.0, as.numeric(di - last_played_day)))
      }
      while (j <= np && (di - played_days[j]) > win_days) j <- j + 1L
      # Count strictly earlier played dates within win_days
      k <- np
      while (k >= j && played_days[k] >= di) k <- k - 1L
      cnt_out[i] <- max(0L, k - j + 1L)
      if (pl[i]) {
        last_played_day <- di
        np <- np + 1L
        played_days[np] <- di
      }
    }
    list(rest_days = rest_out, m_recent = cnt_out)
  }

  tm_long[, `:=`(
    fin_res = data.table::fifelse(played & is.finite(xgf) & is.finite(gf), gf - xgf, NA_real_),
    gk_res  = data.table::fifelse(played & is.finite(xga) & is.finite(ga), xga - ga, NA_real_)
  )]

  tm_long[, c("rest_days", "m14") := rest_and_recent(match_date, played, 14L), by = team]
  tm_long[, `:=`(
    fin_luck = ewma_lag_played(fin_res, played, alpha, min_xg_matches),
    gk_luck  = ewma_lag_played(gk_res, played, alpha, min_xg_matches)
  ), by = team]
  tm_long[, lg_m400 := rest_and_recent(match_date, played, 400L)$m_recent, by = .(team, league)]
  tm_long[, `:=`(
    short_rest = as.numeric(!is.na(rest_days) & rest_days <= short_rest_days),
    promoted   = as.numeric(lg_m400 < promoted_min_matches)
  )]

  h_cf <- tm_long[is_home == 1L, .(
    match_id,
    home_rest_days = rest_days, home_short_rest = short_rest, home_m14 = as.numeric(m14),
    home_fin_luck = fin_luck, home_gk_luck = gk_luck, home_promoted = promoted
  )]
  a_cf <- tm_long[is_home == 0L, .(
    match_id,
    away_rest_days = rest_days, away_short_rest = short_rest, away_m14 = as.numeric(m14),
    away_fin_luck = fin_luck, away_gk_luck = gk_luck, away_promoted = promoted
  )]

  feat <- merge(h_cf, a_cf, by = "match_id", all = TRUE, sort = FALSE)
  feat[, `:=`(
    rest_days_diff  = home_rest_days - away_rest_days,
    short_rest_diff = home_short_rest - away_short_rest,
    m14_diff        = home_m14 - away_m14,
    fin_luck_diff   = home_fin_luck - away_fin_luck,
    gk_luck_diff    = home_gk_luck - away_gk_luck,
    promoted_diff   = home_promoted - away_promoted
  )]

  if (!isTRUE(join)) return(feat)

  new_cols <- setdiff(names(feat), "match_id")
  out <- data.table::copy(dt)
  drop_existing <- intersect(new_cols, names(out))
  if (length(drop_existing) > 0L) out[, (drop_existing) := NULL]
  idx <- match(out$match_id, feat$match_id)
  for (cc in new_cols) out[[cc]] <- feat[[cc]][idx]
  if (!data.table::is.data.table(matches)) as.data.frame(out) else out
}
