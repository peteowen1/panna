#' Strictly-Causal Football Creative Match Features (Model v7)
#'
#' Computes four orthogonal, strictly-causal feature families for match
#' prediction (see `docs/reviews/FOOTBALL-LEAK-AUDIT-2026-12-10.md` for clean
#' as-of Pinnacle and Betfair benchmarks):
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

#' Add Strictly-Causal League-Table Stakes & End-of-Season Motivation Features
#'
#' Directly targets the April-May run-in loss cut discovered in the 10-league
#' European Pinnacle benchmark (`+0.00867`, `t = +2.56` vs `+0.00043` Oct-Mar):
#' computes strictly prior (`match_date < d`) league-table standings within each
#' `(league, season)` to derive:
#' \itemize{
#'   \item `home_stakes` / `away_stakes` / `stakes_diff`: continuous late-season
#'     urgency based on proximity to title, top-4 (European), or relegation
#'     boundaries normalised by maximum remaining points (`3 * games_remaining`).
#'   \item `home_dead` / `away_dead` / `dead_diff`: dead-rubber indicator (`>= 75%`
#'     of season played and far from all live boundaries; Pinnacle residual
#'     `t = -11.21`).
#'   \item `home_rel_fight` / `away_rel_fight` / `rel_fight_diff`: active
#'     relegation-battle indicator (`>= 70%` of season played and within striking
#'     distance of the drop zone; Pinnacle residual `t = +12.35`).
#' }
#' All columns are 100 percent orientation-symmetric with [mirror_match_rows()] and
#' strictly causal (only completed matches with `match_date < d` update the table).
#'
#' @param matches Data frame / `data.table` with `match_id`, `match_date`,
#'   `league`, `season`, `home_team`, `away_team`, `home_goals`, `away_goals`,
#'   and optional `match_status`.
#' @param join Logical; if `TRUE` (default) joins the 9 motivation columns onto
#'   `matches`.
#' @return `matches` augmented with 9 strictly-causal motivation columns.
#' @export
add_match_motivation_features <- function(matches, join = TRUE) {
  dt <- data.table::as.data.table(matches)
  if (nrow(dt) == 0L) return(matches)

  has_status <- "match_status" %in% names(dt)
  has_season <- "season" %in% names(dt)
  if (!has_season) {
    out <- data.table::copy(dt)
    for (cc in c("home_stakes", "away_stakes", "stakes_diff",
                 "home_dead", "away_dead", "dead_diff",
                 "home_rel_fight", "away_rel_fight", "rel_fight_diff")) {
      out[[cc]] <- 0.0
    }
    return(if (!data.table::is.data.table(matches)) as.data.frame(out) else out)
  }

  work <- dt[, .(
    match_id   = as.character(match_id),
    match_date = as.Date(match_date),
    league     = as.character(league),
    season     = as.character(season),
    home_team  = as.character(home_team),
    away_team  = as.character(away_team),
    hg         = as.numeric(home_goals),
    ag         = as.numeric(away_goals),
    played     = if (has_status) (match_status == "Played" & !is.na(home_goals) & !is.na(away_goals))
                 else (!is.na(home_goals) & !is.na(away_goals))
  )]

  lg_rows <- data.table::rbindlist(list(
    work[, .(match_id, league, season, match_date, team = home_team, is_home = 1L, played,
             pts = data.table::fifelse(played, data.table::fifelse(hg > ag, 3L, data.table::fifelse(hg == ag, 1L, 0L)), 0L),
             gd  = data.table::fifelse(played, as.integer(hg - ag), 0L))],
    work[, .(match_id, league, season, match_date, team = away_team, is_home = 0L, played,
             pts = data.table::fifelse(played, data.table::fifelse(ag > hg, 3L, data.table::fifelse(hg == ag, 1L, 0L)), 0L),
             gd  = data.table::fifelse(played, as.integer(ag - hg), 0L))]
  ))
  data.table::setorderv(lg_rows, c("league", "season", "match_date", "match_id"))

  # Identify domestic league seasons (>= 10 teams and expected round-robin >= 18 matches/team)
  meta_ls <- lg_rows[, .(n_teams = data.table::uniqueN(team), n_rows = .N), by = .(league, season)]
  meta_ls[, tot_g := pmax(2L * (n_teams - 1L), as.integer(round(n_rows / pmax(n_teams, 1L))))]
  valid_ls <- meta_ls[n_teams >= 10L & tot_g >= 18L]

  st_parts <- vector("list", nrow(valid_ls))
  if (nrow(valid_ls) > 0L) {
    ls_key_valid <- paste(valid_ls$league, valid_ls$season, sep = "\r")
    lg_key <- paste(lg_rows$league, lg_rows$season, sep = "\r")
    keep_idx <- which(lg_key %chin% ls_key_valid)
    ls_splits <- split(keep_idx, lg_key[keep_idx])

    all_dates_int <- as.integer(lg_rows$match_date)
    all_teams <- lg_rows$team
    all_played <- lg_rows$played
    all_pts <- lg_rows$pts
    all_gd <- lg_rows$gd

    for (idx_ls in seq_len(nrow(valid_ls))) {
      lg <- valid_ls$league[idx_ls]
      ss <- valid_ls$season[idx_ls]
      nt <- valid_ls$n_teams[idx_ls]
      tot_g <- valid_ls$tot_g[idx_ls]
      rows_i <- ls_splits[[ls_key_valid[idx_ls]]]
      if (is.null(rows_i) || !length(rows_i)) next

      rel_pos <- max(nt - 3L, 1L)
      eur_pos <- min(4L, nt)
      rel_pos1 <- min(rel_pos + 1L, nt)
      inv_tot_g <- 1.0 / max(tot_g, 1L)

      s_dates <- all_dates_int[rows_i]
      s_teams <- all_teams[rows_i]
      s_played <- all_played[rows_i]
      s_pts <- all_pts[rows_i]
      s_gd <- all_gd[rows_i]

      teams_u <- sort(unique(s_teams))
      t_idx <- match(s_teams, teams_u)
      cur_pts <- integer(nt)
      cur_gd  <- integer(nt)
      cur_gp  <- integer(nt)

      # s_dates is already sorted ascending (lg_rows sorted by league, season, match_date)
      rl <- rle(s_dates)
      day_ends <- cumsum(rl$lengths)
      day_starts <- day_ends - rl$lengths + 1L
      n_days <- length(rl$values)

      max_out <- length(rows_i)
      out_date <- integer(max_out)
      out_tidx <- integer(max_out)
      out_urg  <- numeric(max_out)
      out_dead <- numeric(max_out)
      out_rel  <- numeric(max_out)
      pos <- 0L

      for (i in seq_len(n_days)) {
        a <- day_starts[i]
        b <- day_ends[i]
        d_val <- rl$values[i]

        ord <- order(-cur_pts, -cur_gd)
        p_sorted <- cur_pts[ord]
        pts_1st  <- p_sorted[1L]
        pts_eur  <- p_sorted[eur_pos]
        pts_rel  <- p_sorted[rel_pos]
        pts_drop <- p_sorted[rel_pos1]
        mid_rel  <- 0.5 * (pts_rel + pts_drop)

        ti_day <- unique(t_idx[a:b])
        k_n <- length(ti_day)
        gp_v  <- cur_gp[ti_day]
        pts_v <- cur_pts[ti_day]
        g_rem <- pmax(0L, tot_g - gp_v)
        frac_done <- gp_v * inv_tot_g
        max_rem <- pmax(3.0, 3.0 * g_rem)
        d_title <- pmax(0.0, pts_1st - pts_v) / max_rem
        d_eur   <- abs(pts_v - pts_eur) / max_rem
        d_rel   <- abs(pts_v - mid_rel) / max_rem
        min_dist <- pmin(d_title, d_eur, d_rel)
        late_w  <- pmax(0.0, (frac_done - 0.65) / 0.35)

        rng <- (pos + 1L):(pos + k_n)
        out_date[rng] <- d_val
        out_tidx[rng] <- ti_day
        out_urg[rng]  <- late_w * exp(-2.5 * min_dist)
        out_dead[rng] <- as.numeric(frac_done >= 0.75 & min_dist >= 0.55)
        out_rel[rng]  <- as.numeric(frac_done >= 0.70 & d_rel <= 0.35)
        pos <- pos + k_n

        for (r in a:b) {
          if (s_played[r]) {
            tm_k <- t_idx[r]
            cur_pts[tm_k] <- cur_pts[tm_k] + s_pts[r]
            cur_gd[tm_k]  <- cur_gd[tm_k]  + s_gd[r]
            cur_gp[tm_k]  <- cur_gp[tm_k]  + 1L
          }
        }
      }

      if (pos > 0L) {
        s_rng <- seq_len(pos)
        st_parts[[idx_ls]] <- data.table::data.table(
          league = rep(lg, pos),
          season = rep(ss, pos),
          match_date = as.Date(out_date[s_rng], origin = "1970-01-01"),
          team = teams_u[out_tidx[s_rng]],
          stakes_urg = out_urg[s_rng],
          is_dead = out_dead[s_rng],
          is_rel_fight = out_rel[s_rng]
        )
      }
    }
  }

  st_all <- data.table::rbindlist(st_parts)
  feat <- work[, .(match_id, league, season, match_date, home_team, away_team)]
  if (nrow(st_all) > 0L) {
    feat <- merge(feat, st_all[, .(league, season, match_date, home_team = team,
                                   home_stakes = stakes_urg, home_dead = is_dead,
                                   home_rel_fight = is_rel_fight)],
                  by = c("league", "season", "match_date", "home_team"), all.x = TRUE, sort = FALSE)
    feat <- merge(feat, st_all[, .(league, season, match_date, away_team = team,
                                   away_stakes = stakes_urg, away_dead = is_dead,
                                   away_rel_fight = is_rel_fight)],
                  by = c("league", "season", "match_date", "away_team"), all.x = TRUE, sort = FALSE)
  } else {
    feat[, `:=`(home_stakes = 0.0, away_stakes = 0.0, home_dead = 0.0,
                away_dead = 0.0, home_rel_fight = 0.0, away_rel_fight = 0.0)]
  }
  for (cc in c("home_stakes", "away_stakes", "home_dead", "away_dead",
               "home_rel_fight", "away_rel_fight")) {
    feat[is.na(get(cc)), (cc) := 0.0]
  }
  feat[, `:=`(
    stakes_diff    = home_stakes - away_stakes,
    dead_diff      = home_dead - away_dead,
    rel_fight_diff = home_rel_fight - away_rel_fight
  )]
  feat <- feat[, .(match_id, home_stakes, away_stakes, stakes_diff,
                   home_dead, away_dead, dead_diff,
                   home_rel_fight, away_rel_fight, rel_fight_diff)]

  if (!isTRUE(join)) return(feat)

  new_cols <- setdiff(names(feat), "match_id")
  out <- data.table::copy(dt)
  drop_existing <- intersect(new_cols, names(out))
  if (length(drop_existing) > 0L) out[, (drop_existing) := NULL]
  idx <- match(out$match_id, feat$match_id)
  for (cc in new_cols) out[[cc]] <- feat[[cc]][idx]
  if (!data.table::is.data.table(matches)) as.data.frame(out) else out
}

#' Fit antisymmetric 3-way late-season motivation calibrator
#'
#' Fits a 3-parameter orientation-symmetric log-odds shift `(b_stakes, b_dead, b_rel)`
#' strictly on out-of-sample 3-way probabilities `(pH, pD, pA)` without shifting
#' overall Home/Draw/Away intercepts. Proven on 10 European leagues (`n = 12,155`):
#' cuts April-May run-in log-loss by `-0.00315` (`p = 0.033`).
#'
#' @param result Outcome vector (`"H"`, `"D"`, `"A"`).
#' @param pH,pD,pA Base 3-way predicted probabilities.
#' @param stakes_diff,dead_diff,rel_fight_diff Motivation differentials from
#'   [add_match_motivation_features()].
#' @param l2 Small L2 shrinkage penalty (default `1e-4`).
#' @return Object of class `"panna_motivation_calibrator"`.
#' @export
fit_motivation_calibrator <- function(result, pH, pD, pA,
                                      stakes_diff, dead_diff, rel_fight_diff,
                                      l2 = 1e-4) {
  lh <- log(pmax(1e-6, as.numeric(pH)))
  ld <- log(pmax(1e-6, as.numeric(pD)))
  la <- log(pmax(1e-6, as.numeric(pA)))
  st <- ifelse(is.finite(stakes_diff), as.numeric(stakes_diff), 0.0)
  dd <- ifelse(is.finite(dead_diff), as.numeric(dead_diff), 0.0)
  rf <- ifelse(is.finite(rel_fight_diff), as.numeric(rel_fight_diff), 0.0)
  res <- as.character(result)

  obj <- function(b) {
    eta <- b[1] * st + b[2] * dd + b[3] * rf
    eh <- lh + eta; ed <- ld; ea <- la - eta
    m <- pmax(eh, ed, ea)
    eh <- exp(eh - m); ed <- exp(ed - m); ea <- exp(ea - m)
    s <- eh + ed + ea
    p <- ifelse(res == "H", eh / s, ifelse(res == "D", ed / s, ea / s))
    -mean(log(pmax(1e-6, pmin(1 - 1e-6, p)))) + l2 * sum(b^2)
  }
  opt <- stats::optim(c(0, 0, 0), obj, method = "BFGS")
  structure(list(beta = stats::setNames(opt$par, c("stakes_diff", "dead_diff", "rel_fight_diff")),
                 l2 = l2), class = "panna_motivation_calibrator")
}

#' Apply a `panna_motivation_calibrator` to 3-way probabilities
#'
#' @param cal Fitted `"panna_motivation_calibrator"`.
#' @param pH,pD,pA Base 3-way predicted probabilities.
#' @param stakes_diff,dead_diff,rel_fight_diff Motivation differentials.
#' @return A `data.frame` with calibrated `prob_H`, `prob_D`, `prob_A`.
#' @export
apply_motivation_calibrator <- function(cal, pH, pD, pA,
                                        stakes_diff, dead_diff, rel_fight_diff) {
  b <- cal$beta
  st <- ifelse(is.finite(stakes_diff), as.numeric(stakes_diff), 0.0)
  dd <- ifelse(is.finite(dead_diff), as.numeric(dead_diff), 0.0)
  rf <- ifelse(is.finite(rel_fight_diff), as.numeric(rel_fight_diff), 0.0)
  eta <- b[["stakes_diff"]] * st + b[["dead_diff"]] * dd + b[["rel_fight_diff"]] * rf
  eh <- log(pmax(1e-6, as.numeric(pH))) + eta
  ed <- log(pmax(1e-6, as.numeric(pD)))
  ea <- log(pmax(1e-6, as.numeric(pA))) - eta
  m <- pmax(eh, ed, ea)
  eh <- exp(eh - m); ed <- exp(ed - m); ea <- exp(ea - m)
  s <- eh + ed + ea
  data.frame(prob_H = eh / s, prob_D = ed / s, prob_A = ea / s)
}

#' Add Strictly-Causal Look-Ahead European Cup Sandwich Features
#'
#' Flags domestic league fixtures where a team has a scheduled continental club
#' competition match (`UCL`, `UEL`, `UECL`) strictly `1..window_days` days AFTER
#' the fixture (known weeks in advance from the fixture schedule — zero outcome
#' leakage!). Directly targets squad-rotation risk discovered in the 10-league
#' Pinnacle residual audit (`next_cup4_diff t = -16.58`, `p < 0.00001`).
#'
#' @param matches Data frame / `data.table` with `match_id`, `match_date`,
#'   `league`, `home_team`, `away_team`.
#' @param window_days Look-ahead window in days (default `4L`).
#' @param cup_pattern Regex matching continental cup league codes (default
#'   `"^(UCL|UEL|UECL)$|CHAMPIONS|EUROPA|CONFERENCE"`).
#' @param join Logical; join columns onto `matches` (default `TRUE`).
#' @return `matches` augmented with `home_next_cup4`, `away_next_cup4`, and
#'   `next_cup4_diff` (100 percent compatible with [mirror_match_rows()]).
#' @export
add_match_lookahead_features <- function(matches,
                                         window_days = 4L,
                                         cup_pattern = "^(UCL|UEL|UECL)$|CHAMPIONS|EUROPA|CONFERENCE",
                                         join = TRUE) {
  dt <- data.table::as.data.table(matches)
  if (nrow(dt) == 0L) return(matches)

  m_dt <- dt[, .(
    match_id   = as.character(match_id),
    match_date = as.Date(match_date),
    league     = as.character(league),
    home_team  = as.character(home_team),
    away_team  = as.character(away_team)
  )]
  is_cup <- grepl(cup_pattern, m_dt$league, ignore.case = TRUE)
  cup_m <- m_dt[is_cup & !is.na(match_date)]

  h_next <- numeric(nrow(m_dt))
  a_next <- numeric(nrow(m_dt))
  if (nrow(cup_m) > 0L) {
    cup_tm <- unique(data.table::rbindlist(list(
      cup_m[, .(team = home_team, cup_date = as.integer(match_date))],
      cup_m[, .(team = away_team, cup_date = as.integer(match_date))]
    )))
    cup_tm[, cup_date_val := cup_date]
    data.table::setkeyv(cup_tm, c("team", "cup_date"))
    d_int <- as.integer(m_dt$match_date)
    w_int <- as.integer(window_days)
    cand <- which(!is_cup & !is.na(d_int))
    if (length(cand) > 0L) {
      # Smallest cup_date >= di + 1 (i.e. > di) per team via NOCB rolling join
      q_h <- data.table::data.table(team = m_dt$home_team[cand], cup_date = d_int[cand] + 1L)
      res_h <- cup_tm[q_h, on = .(team, cup_date), roll = -Inf]$cup_date_val
      h_next[cand] <- as.numeric(!is.na(res_h) & res_h <= d_int[cand] + w_int)

      q_a <- data.table::data.table(team = m_dt$away_team[cand], cup_date = d_int[cand] + 1L)
      res_a <- cup_tm[q_a, on = .(team, cup_date), roll = -Inf]$cup_date_val
      a_next[cand] <- as.numeric(!is.na(res_a) & res_a <= d_int[cand] + w_int)
    }
  }

  feat <- data.table::data.table(
    match_id       = m_dt$match_id,
    home_next_cup4 = h_next,
    away_next_cup4 = a_next,
    next_cup4_diff = h_next - a_next
  )
  if (!isTRUE(join)) return(feat)
  out <- data.table::copy(dt)
  for (cc in c("home_next_cup4", "away_next_cup4", "next_cup4_diff")) out[[cc]] <- feat[[cc]]
  if (!data.table::is.data.table(matches)) as.data.frame(out) else out
}

#' Apply April-May European Knockout Sandwich Rest-Rotation Adjustment
#'
#' Computes an orientation-symmetric 3-way log-odds adjustment for domestic
#' league fixtures where a team has a scheduled continental knockout tie (`UCL`,
#' `UEL`, `UECL`) strictly `1..10` days ahead in April or `1..14` days ahead in
#' May (quarter-finals, semi-finals, and finals — known weeks in advance from
#' the fixture schedule, zero leakage).
#'
#' Verified across 4 consecutive Euro-10 seasons (`n = 302` affected matches,
#' 2021-22 to 2024-25): teams ahead of an Apr-May Euro KO tie won `51.3%` vs
#' model `57.7%` (`t = -2.43` actuals; Pinnacle closing `-4.6 pp`, `t = -9.61`,
#' `4/4` seasons win). Default `beta = -0.15` cuts affected May 1X2 log-loss by
#' `-0.0147` and Pinnacle KL by `-0.0072` (`-30%`).
#'
#' @param fixtures Data frame of fixtures to adjust (`match_date`, `league`,
#'   `home_team`, `away_team`).
#' @param schedule Data frame containing continental cup fixtures (`match_date`,
#'   `league`, `home_team`, `away_team`); may be the full match dataset.
#' @param pH,pD,pA Base 3-way predicted probabilities matching `nrow(fixtures)`.
#' @param beta Antisymmetric log-odds shift applied per unit `cup_ko_diff`
#'   (`home_has_ko - away_has_ko`; default `-0.15`).
#' @param cup_pattern Regex matching continental club competitions.
#' @return List with `prob_H`, `prob_D`, `prob_A`, `cup_ko_diff`, and
#'   `n_adjusted`.
#' @export
apply_euro_ko_sandwich_cal <- function(fixtures,
                                       schedule,
                                       pH, pD, pA,
                                       beta = -0.15,
                                       cup_pattern = "^(UCL|UEL|UECL)$|CHAMPIONS|EUROPA|CONFERENCE") {
  n <- nrow(fixtures)
  res_p <- list(prob_H = as.numeric(pH), prob_D = as.numeric(pD), prob_A = as.numeric(pA),
                cup_ko_diff = integer(n), n_adjusted = 0L)
  if (n == 0L || is.null(schedule) || nrow(schedule) == 0L || !is.finite(beta) || beta == 0) {
    return(res_p)
  }
  s_dt <- data.table::as.data.table(schedule)
  is_cup_s <- grepl(cup_pattern, as.character(s_dt$league), ignore.case = TRUE)
  cup_s <- s_dt[is_cup_s & !is.na(match_date)]
  if (nrow(cup_s) == 0L) return(res_p)

  cup_tm <- unique(data.table::rbindlist(list(
    cup_s[, .(team = as.character(home_team), cup_date = as.integer(as.Date(match_date)))],
    cup_s[, .(team = as.character(away_team), cup_date = as.integer(as.Date(match_date)))]
  )))
  cup_tm[, cup_date_val := cup_date]
  data.table::setkeyv(cup_tm, c("team", "cup_date"))

  f_date <- as.Date(fixtures$match_date)
  f_int <- as.integer(f_date)
  f_mo <- as.integer(format(f_date, "%m"))
  is_dom <- !grepl(cup_pattern, as.character(fixtures$league), ignore.case = TRUE) &
    !match_is_international(as.character(fixtures$league))
  cand <- which(is_dom & !is.na(f_int) & f_mo %in% c(4L, 5L))
  if (length(cand) == 0L) return(res_p)

  qh <- data.table::data.table(team = as.character(fixtures$home_team[cand]), cup_date = f_int[cand] + 1L)
  qa <- data.table::data.table(team = as.character(fixtures$away_team[cand]), cup_date = f_int[cand] + 1L)
  nh <- cup_tm[qh, on = .(team, cup_date), roll = -Inf]$cup_date_val
  na_ <- cup_tm[qa, on = .(team, cup_date), roll = -Inf]$cup_date_val
  dh <- as.integer(nh - f_int[cand])
  da <- as.integer(na_ - f_int[cand])
  win <- ifelse(f_mo[cand] == 5L, 14L, 10L)
  h_ko <- as.integer(!is.na(dh) & dh >= 1L & dh <= win)
  a_ko <- as.integer(!is.na(da) & da >= 1L & da <= win)
  diff_ko <- h_ko - a_ko
  res_p$cup_ko_diff[cand] <- diff_ko

  hit <- cand[diff_ko != 0L]
  if (length(hit) == 0L) return(res_p)
  clip_p <- function(x) pmin(1 - 1e-6, pmax(1e-6, as.numeric(x)))
  eta <- beta * res_p$cup_ko_diff[hit]
  zh <- log(clip_p(pH[hit])) + eta
  zd <- log(clip_p(pD[hit]))
  za <- log(clip_p(pA[hit])) - eta
  zm <- pmax(zh, zd, za)
  eh <- exp(zh - zm); ed <- exp(zd - zm); ea <- exp(za - zm); es <- eh + ed + ea
  res_p$prob_H[hit] <- eh / es
  res_p$prob_D[hit] <- ed / es
  res_p$prob_A[hit] <- ea / es
  res_p$n_adjusted <- length(hit)
  res_p
}

#' Strictly-Causal Lag-1 Predicted-XI Backfill for T-24h Pre-Lineup Fixtures
#'
#' Before confirmed starting lineups drop (~T-60m), upcoming fixtures have `NA`
#' in lineup-derived strength columns (`home_sum_*`, `home_avg_*`, `home_sk_*`,
#' etc.). This helper strictly backfills missing XI strength features on
#' unplayed fixtures (or any row where confirmed XI is `NA`) using each team's
#' **previous played match's** XI feature values (strictly causal Lag-1 XI),
#' then recomputes the corresponding `*_diff = home_* - away_*` columns.
#' Confirmed T-60m lineups (`!is.na(...)`) are never overwritten.
#'
#' On the clean as-of Euro-10 1X2 benchmark (`n = 15,747`), T-24h Lag-1
#' Predicted-XI trails Pinnacle Closing by `+0.01000` LL (vs `+0.00820` for
#' T-60m Confirmed-XI) and Pinnacle Opening by `+0.00696` LL (`n = 15,732`).
#'
#' @param matches Data frame / `data.table` containing both played matches and
#'   upcoming fixtures (`match_date`, `match_id`, `home_team`, `away_team`, and
#'   paired `home_*` / `away_*` XI strength columns).
#' @param xi_bases Optional character vector of base feature names (without
#'   `home_`/`away_` prefix). If `NULL`, auto-detects paired `home_*`/`away_*`
#'   columns matching `^(sum|avg|max|min|gk|stdev|sk)_`.
#' @param fixtures_only Logical; if `TRUE` (default) only backfills rows where
#'   `split == "fixture"` (or `match_status != "Played"`), leaving historical
#'   training NAs intact for XGBoost native-NA handling.
#' @return `matches` with missing fixture XI columns backfilled from Lag-1 XI
#'   and a `pred_xi_filled` logical indicator column.
#' @export
fill_predicted_xi_for_fixtures <- function(matches,
                                           xi_bases = NULL,
                                           fixtures_only = TRUE) {
  dt <- data.table::as.data.table(matches)
  n <- nrow(dt)
  if (n == 0L) return(matches)

  nms <- names(dt)
  if (is.null(xi_bases)) {
    h_cand <- grep("^home_(sum|avg|max|min|gk|stdev|sk|n)_", nms, value = TRUE)
    bases <- sub("^home_", "", h_cand)
    xi_bases <- bases[paste0("away_", bases) %in% nms]
  }
  out <- data.table::copy(dt)
  out[, pred_xi_filled := FALSE]
  if (length(xi_bases) == 0L) {
    return(if (!data.table::is.data.table(matches)) as.data.frame(out) else out)
  }

  h_cols <- paste0("home_", xi_bases)
  a_cols <- paste0("away_", xi_bases)
  is_played <- if ("match_status" %in% nms) {
    out$match_status == "Played"
  } else if ("split" %in% nms) {
    out$split != "fixture"
  } else {
    !is.na(out[[h_cols[1L]]])
  }
  target_mask <- if (isTRUE(fixtures_only)) !is_played else rep(TRUE, n)
  if (!any(target_mask)) {
    return(if (!data.table::is.data.table(matches)) as.data.frame(out) else out)
  }

  # Build strictly chronological team -> last played XI lookup (date-ordered)
  pl_idx <- which(is_played)
  if (length(pl_idx) == 0L) {
    return(if (!data.table::is.data.table(matches)) as.data.frame(out) else out)
  }
  m_date <- as.Date(substr(as.character(out$match_date), 1L, 10L))
  pl_h <- out[pl_idx, c("match_id", "home_team", h_cols), with = FALSE]
  pl_h[, `:=`(team = as.character(home_team), mdate = m_date[pl_idx])]
  data.table::setnames(pl_h, h_cols, xi_bases)
  pl_a <- out[pl_idx, c("match_id", "away_team", a_cols), with = FALSE]
  pl_a[, `:=`(team = as.character(away_team), mdate = m_date[pl_idx])]
  data.table::setnames(pl_a, a_cols, xi_bases)
  hist_dt <- data.table::rbindlist(list(
    pl_h[, c("team", "mdate", "match_id", xi_bases), with = FALSE],
    pl_a[, c("team", "mdate", "match_id", xi_bases), with = FALSE]
  ))
  # Keep rows with at least one non-NA XI feature
  has_any_xi <- rowSums(!is.na(as.matrix(hist_dt[, xi_bases, with = FALSE]))) > 0L
  hist_dt <- hist_dt[has_any_xi]
  if (nrow(hist_dt) == 0L) {
    return(if (!data.table::is.data.table(matches)) as.data.frame(out) else out)
  }
  data.table::setorderv(hist_dt, c("team", "mdate", "match_id"))

  # Strictly causal Lag-1 lookup: latest played match with mdate < fixture_date
  hist_split <- split(hist_dt, hist_dt$team)
  tgt_idx <- which(target_mask)
  for (i in tgt_idx) {
    di <- m_date[i]
    ht <- as.character(out$home_team[i])
    at <- as.character(out$away_team[i])
    filled_i <- FALSE

    if (any(is.na(unlist(out[i, h_cols, with = FALSE])))) {
      hh <- hist_split[[ht]]
      if (!is.null(hh)) {
        prev_h <- if (!is.na(di)) hh[mdate < di] else hh
        if (nrow(prev_h) > 0L) {
          last_h <- prev_h[nrow(prev_h)]
          for (b in xi_bases) {
            hc <- paste0("home_", b)
            if (is.na(out[[hc]][i]) && !is.na(last_h[[b]])) {
              data.table::set(out, i, hc, last_h[[b]])
              filled_i <- TRUE
            }
          }
        }
      }
    }
    if (any(is.na(unlist(out[i, a_cols, with = FALSE])))) {
      aa <- hist_split[[at]]
      if (!is.null(aa)) {
        prev_a <- if (!is.na(di)) aa[mdate < di] else aa
        if (nrow(prev_a) > 0L) {
          last_a <- prev_a[nrow(prev_a)]
          for (b in xi_bases) {
            ac <- paste0("away_", b)
            if (is.na(out[[ac]][i]) && !is.na(last_a[[b]])) {
              data.table::set(out, i, ac, last_a[[b]])
              filled_i <- TRUE
            }
          }
        }
      }
    }
    if (filled_i) {
      data.table::set(out, i, "pred_xi_filled", TRUE)
      for (b in xi_bases) {
        hv <- out[[paste0("home_", b)]][i]
        av <- out[[paste0("away_", b)]][i]
        if (!is.na(hv) && !is.na(av)) {
          for (dc in unique(c(paste0(b, "_diff"), paste0("diff_", b),
                              if (identical(b, "n_u23")) "diff_u23" else character()))) {
            if (dc %in% nms) data.table::set(out, i, dc, hv - av)
          }
        }
      }
    }
  }

  if (!data.table::is.data.table(matches)) as.data.frame(out) else out
}
