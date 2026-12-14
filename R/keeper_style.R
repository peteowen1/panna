# Keeper distribution style: separate the club's habit from the keeper's own (panna#429).
#
# Why: a keeper's long-ball rate is mostly his club's instruction. Of 617 keepers
# who moved clubs between seasons (2026-11-08), the new club's previous keepers
# predicted his rate there with weight 0.66 against 0.19 for his own previous
# rate, so the raw stat in keeper PSR scored team tactics. Adjusting for the
# outfield players' passing in the same match did not help (team style explained
# 13% of keeper-match variation and the movers test barely moved), because
# keeper distribution is its own club instruction (goal kicks and restarts).
#
# Output columns are `<stat>_kadj` (see .keeper_style_col()).
#
# Model, per stat, on keeper-matches (minutes-weighted ridge):
#   value = league-season + club + club-season + keeper + noise
# The club term carries a club's lasting habit, the club-season term a
# one-season shift (a new coach), and the keeper term what follows a keeper
# between clubs. Without the lasting club term the ridge loads a club's
# multi-season habit onto its one-club keeper (Alisson -5.3 instead of -2.6 in
# the prototype), because a keeper dummy spans more seasons than a club-season
# dummy.
#
# As-of: the style that applies to season Y is fitted only on seasons before Y,
# so a pre-match rating never sees future team style.

#' Keeper distribution stats adjusted for club style by default
#' @keywords internal
#' @noRd
# touches_p90 added 2026-11-08: with only the four distribution stats adjusted,
# the step 07 keeper fit moved the club signal onto raw touches (beta*sd 0 ->
# +0.573, the largest keeper term), touches minus passes rebuilding "plays short".
.keeper_style_stats <- function() c("passes_p90", "passes_accurate_p90", "long_balls_p90", "keeper_throws_p90",
                                    "touches_p90")

#' Name of the club-adjusted column for a keeper stat ("long_balls_p90" -> "long_balls_p90_kadj")
#'
#' Deliberately NOT ending in `_p90`: SPM takes every `_p90` column as a
#' predictor, so a `_kadj_p90` name would quietly change SPM's inputs. The
#' skill estimator still estimates these because they are registered in
#' `.get_gk_skill_cols()` (same reason the territory columns end in `_terr`).
#' @keywords internal
#' @noRd
.keeper_style_col <- function(stat) paste0(stat, "_kadj")

#' Where the as-of keeper style table lives (written by 01c_keeper_style.R)
#' @keywords internal
#' @noRd
.keeper_style_path <- function() {
  getOption("panna.keeper_style_path", file.path("data-raw", "cache-skills", "keeper_style_asof.rds"))
}

#' Fit one as-of keeper-style model: club habits from seasons before `cutoff_year`
#'
#' @param k Keeper-match rows: player_id, team_id, league, season_end_year,
#'   total_minutes and the stat column.
#' @param stat Stat column name.
#' @param cutoff_year Fit on season_end_year < cutoff_year.
#' @param lambda Ridge penalty (glmnet scale, weights = 90s played).
#' @return list(club = data.table(team_id, club_style), keeper =
#'   data.table(player_id, keeper_eff), n = rows used), or NULL if too few rows.
#' @keywords internal
#' @noRd
.fit_keeper_style_once <- function(k, stat, cutoff_year, lambda) {
  d <- k[season_end_year < cutoff_year & is.finite(k[[stat]])]
  if (nrow(d) < 200L || data.table::uniqueN(d$team_id) < 5L) return(NULL)
  y <- d[[stat]]; w <- d$total_minutes / 90
  y <- y - stats::weighted.mean(y, w)
  f_ls <- factor(paste(d$league, d$season_end_year))
  f_cl <- factor(d$team_id)
  f_cs <- factor(paste(d$team_id, d$season_end_year))
  f_kp <- factor(d$player_id)
  # One indicator column per level. Built directly because
  # sparse.model.matrix() refuses a one-level factor, which an early cutoff
  # with a single league-season produces.
  ind <- function(f) Matrix::sparseMatrix(i = seq_along(f), j = as.integer(f), x = 1,
                                          dims = c(length(f), nlevels(f)))
  X <- cbind(ind(f_ls), ind(f_cl), ind(f_cs), ind(f_kp))
  # League-season gets a near-zero penalty: it is the level every club is
  # measured against, not a quantity to shrink.
  pf <- c(rep(0.01, nlevels(f_ls)), rep(1, nlevels(f_cl)), rep(1, nlevels(f_cs)), rep(1, nlevels(f_kp)))
  fit <- glmnet::glmnet(X, y, weights = w, alpha = 0, penalty.factor = pf,
                        lambda = lambda, standardize = FALSE, intercept = TRUE)
  b <- as.matrix(stats::coef(fit))[-1, 1]   # drop the intercept; columns are in X's order
  o <- cumsum(c(0L, nlevels(f_ls), nlevels(f_cl), nlevels(f_cs)))
  cl <- data.table::data.table(team_id = levels(f_cl), club_eff = unname(b[o[2] + seq_len(nlevels(f_cl))]))
  cs <- data.table::data.table(cs = levels(f_cs), cs_eff = unname(b[o[3] + seq_len(nlevels(f_cs))]))
  cs[, `:=`(team_id = sub(" [0-9]+$", "", cs), yr = as.integer(sub(".* ", "", cs)))]
  # A club's style going into season Y = its lasting habit + its most recent
  # club-season shift (a coach's change carries forward until seen otherwise).
  last <- cs[order(yr), .SD[.N], by = team_id][, .(team_id, last_cs = cs_eff)]
  cl <- merge(cl, last, by = "team_id", all.x = TRUE)
  cl[is.na(last_cs), last_cs := 0]
  cl[, club_style := club_eff + last_cs]
  list(club = cl[, .(team_id, club_style)],
       keeper = data.table::data.table(player_id = levels(f_kp), keeper_eff = unname(b[o[4] + seq_len(nlevels(f_kp))])),
       n = nrow(d))
}

#' Fit as-of club style for keeper distribution stats, one fit per season
#'
#' For every season Y present in `match_stats`, fits the keeper-style model on
#' seasons before Y and records each club's style going into Y. Season Y's
#' adjusted value then subtracts only past information.
#'
#' @param match_stats Match-level stats (all positions; keepers are selected with
#'   `.detect_gk_rows()`). Needs player_id, team_id, league (or competition),
#'   season_end_year (or season), total_minutes and the stat columns.
#' @param stats Keeper stats to model.
#' @param min_minutes Keeper-match rows below this are left out of the fit.
#' @param lambda Ridge penalty. 0.00127 was the grouped-CV minimum on 163,907
#'   keeper-matches (28 domestic leagues, folds by club-season) for long balls
#'   per 90 on 2026-11-08.
#' @param verbose Print one line per fit.
#' @return data.table(stat, season_end_year, team_id, club_style): the style to
#'   subtract from that club's keepers in that season.
#' @keywords internal
#' @noRd
fit_keeper_style_asof <- function(match_stats, stats = .keeper_style_stats(),
                                  min_minutes = 45, lambda = 0.00127, verbose = TRUE) {
  dt <- if (data.table::is.data.table(match_stats)) match_stats else data.table::as.data.table(match_stats)
  lg_col <- intersect(c("league", "competition"), names(dt))[1]
  if (is.na(lg_col)) cli::cli_abort("match_stats needs a {.field league} or {.field competition} column.")
  need <- c("player_id", "team_id", "total_minutes")
  miss <- setdiff(need, names(dt))
  if (length(miss)) cli::cli_abort("match_stats is missing {.field {miss}}.")
  stats <- intersect(stats, names(dt))
  if (!length(stats)) cli::cli_abort("None of the keeper style stats are in match_stats.")
  yr <- if ("season_end_year" %in% names(dt)) {
    as.integer(dt$season_end_year)
  } else {
    s_chr <- as.character(dt$season)
    u_s <- unique(s_chr)
    as.integer(extract_season_end_year(u_s))[match(s_chr, u_s)]
  }
  is_gk <- .detect_gk_rows(dt)
  keep <- is_gk & !is.na(yr) & as.numeric(dt$total_minutes) >= min_minutes
  k <- data.table::data.table(player_id = as.character(dt$player_id[keep]),
                              team_id = as.character(dt$team_id[keep]),
                              league = as.character(dt[[lg_col]][keep]),
                              season_end_year = yr[keep],
                              total_minutes = as.numeric(dt$total_minutes[keep]))
  for (s in stats) data.table::set(k, j = s, value = as.numeric(dt[[s]][keep]))
  if (!nrow(k)) cli::cli_abort("No keeper rows found (checked with .detect_gk_rows()).")
  years <- sort(unique(k$season_end_year))
  out <- list(); kout <- list()
  for (s in stats) for (y in years) {
    f <- .fit_keeper_style_once(k, s, y, lambda)
    if (is.null(f)) next
    out[[length(out) + 1L]] <- f$club[, .(stat = s, season_end_year = y, team_id, club_style)]
    kout[[length(kout) + 1L]] <- f$keeper[, .(stat = s, season_end_year = y, player_id, keeper_eff)]
    if (verbose) cli::cli_inform("keeper style {s} for {y}: {nrow(f$club)} clubs from {f$n} keeper-matches")
  }
  if (!length(out)) cli::cli_abort("No keeper-style fits had enough data.")
  res <- data.table::rbindlist(out)
  # Keeper effects from the same as-of fits (seasons before Y), used by the
  # in-season club term to tell a club's shift from a known keeper's own style.
  data.table::setattr(res, "keeper_effects", data.table::rbindlist(kout))
  res
}

#' Add club-adjusted keeper distribution columns
#'
#' Writes `<stat>_kadj` for each modelled stat: the raw value minus the
#' as-of club style for that keeper's club and season. ADDITIVE, like
#' `.add_territory_features()`: the raw columns are untouched. Outfield rows,
#' and keeper rows in the first season of the data (no fit), keep the raw
#' value, and the count is reported rather than silently guessed. A club new
#' to the data in a later season gets club style 0 plus the in-season shift.
#'
#' In-season club term (Pete chose it 2026-11-08, over the prior-seasons-only
#' version): the club's shift this season, from its keepers' matches on EARLIER
#' dates of the same season. Each earlier match contributes its raw value minus
#' the club's as-of style minus that keeper's own as-of effect (0 for a keeper
#' with no earlier seasons), so a new coach's change is caught while a known
#' keeper's personal style is not mistaken for it. The running mean is shrunk:
#' shift = sum(w * r) / (sum(w) + in_season_k), w = 90s played, so it starts
#' at 0 and needs about in_season_k nineties to count fully. Same-date matches
#' are excluded, so nothing from the match itself or later enters.
#'
#' @param dt Match-level stats with team_id, season_end_year (or season) and,
#'   for the in-season term, match_date and player_id.
#' @param style Output of `fit_keeper_style_asof()`.
#' @param is_gk Logical keeper flag per row (default `.detect_gk_rows(dt)`).
#' @param in_season_k Shrinkage of the in-season term in 90s; `Inf` turns it off.
#'   Default 20 (Pete, 2026-11-08). On 617 club movers the term lowered the new
#'   club's weight on a keeper's adjusted long-ball rate (0.336 off -> 0.299 at
#'   20) but also his own (0.399 -> 0.315), and stayer stability (0.62 -> 0.56):
#'   within a one-keeper club-season, the club's shift and the keeper's form look
#'   alike. Kept on so the step 07 retrain can judge it on prediction error.
#' @return dt by reference, with the `_kadj` columns added.
#' @keywords internal
#' @noRd
.add_keeper_style_features <- function(dt, style, is_gk = NULL, in_season_k = 20, verbose = TRUE) {
  parts <- .keeper_style_parts(dt, style, is_gk = is_gk, in_season_k = in_season_k)
  for (s in names(parts$stats)) {
    p <- parts$stats[[s]]
    out <- p$raw
    out[p$use] <- p$raw[p$use] - p$cstyle[p$use] - p$shift[p$use]
    out_col <- .keeper_style_col(s)
    data.table::set(dt, j = out_col, value = out)
    n_used <- sum(p$use); n_gk <- sum(parts$is_gk)
    n_na <- sum(parts$is_gk & !is.finite(p$raw)); n_nostyle <- n_gk - n_used - n_na
    n_new <- sum(p$new_club)
    if (verbose) cli::cli_inform("{out_col}: club style applied to {n_used} of {n_gk} keeper rows ({n_new} at clubs new to the data, style 0 + in-season shift); {n_nostyle} keep the raw value (no fit for that season), {n_na} have no value")
  }
  dt
}

#' In-season club shift per club-season and keeper match date
#'
#' The one place the in-season term is computed, shared by
#' `.add_keeper_style_features()` (scoring) and `build_keeper_style_table()`
#' (the published copy the site's live scorer reads, panna#452), so the two
#' cannot drift.
#'
#' @param ck Club-season key per keeper row ("team_id season_end_year").
#' @param md Match date as a number per row.
#' @param w 90s played per row.
#' @param r Residual per row: raw - club_style - keeper_eff.
#' @param in_season_k Shrinkage in 90s.
#' @return data.table(ck, md, wr, w, shift, shift_after): `shift` is the term
#'   for a match ON `md` (strictly earlier dates only), `shift_after` the term
#'   for any match AFTER `md` (this date included).
#' @keywords internal
#' @noRd
.keeper_style_shift <- function(ck, md, w, r, in_season_k) {
  day <- data.table::data.table(ck = ck, md = md, wr = w * r, w = w)
  day <- day[, .(wr = sum(wr), w = sum(w)), by = .(ck, md)]
  data.table::setorder(day, ck, md)
  # Totals over strictly EARLIER dates in the same club-season.
  day[, `:=`(wr_cum = cumsum(wr), w_cum = cumsum(w)), by = ck]
  day[, `:=`(shift = (wr_cum - wr) / (w_cum - w + in_season_k),
             shift_after = wr_cum / (w_cum + in_season_k))]
  day[, c("wr_cum", "w_cum") := NULL]
  day[]
}

#' Per-stat pieces of the keeper adjustment, aligned with the rows of dt
#'
#' @inheritParams .add_keeper_style_features
#' @return list(is_gk, yr, key, stats = named list per stat of
#'   list(raw, cstyle, use, shift, day)); `day` is the `.keeper_style_shift()`
#'   table (NULL when the in-season term is off or no row is used).
#' @keywords internal
#' @noRd
.keeper_style_parts <- function(dt, style, is_gk = NULL, in_season_k = 20) {
  # Without team_id every key misses and every keeper silently keeps his raw
  # value, so stop instead (review of the step 2 wiring, 2026-11-08).
  if (!"team_id" %in% names(dt)) cli::cli_abort("Keeper style needs a {.field team_id} column; pass keeper_style = FALSE where keepers are not scored.",
                                                class = "panna_keeper_style_error")
  if (!is.null(is_gk) && length(is_gk) != nrow(dt)) cli::cli_abort("{.arg is_gk} has {length(is_gk)} entries for {nrow(dt)} rows.",
                                                                    class = "panna_keeper_style_error")
  if (is.null(is_gk)) is_gk <- .detect_gk_rows(dt)
  n <- nrow(dt)
  gk_idx <- which(is_gk)
  n_gk <- length(gk_idx)

  # Only goalkeeper rows (~7% of match_stats) ever receive a style adjustment or
  # contribute to the in-season shift. Computing season years, dates, and string
  # keys on gk_idx alone avoids ~20M wasted paste()/as.Date() allocations on
  # outfield rows while producing identical per-row vectors.
  yr <- rep(NA_integer_, n)
  if (n_gk > 0L) {
    yr_gk <- if ("season_end_year" %in% names(dt)) {
      as.integer(dt$season_end_year[gk_idx])
    } else {
      s_gk <- as.character(dt$season[gk_idx])
      u_s <- unique(s_gk)
      as.integer(extract_season_end_year(u_s))[match(s_gk, u_s)]
    }
    yr[gk_idx] <- yr_gk
  } else {
    yr_gk <- integer(0)
  }

  kfx <- attr(style, "keeper_effects")
  do_season <- is.finite(in_season_k)
  if (do_season) {
    miss <- setdiff(c("match_date", "player_id", "total_minutes"), names(dt))
    if (length(miss)) cli::cli_abort("The in-season keeper-style term needs {.field {miss}}; pass in_season_k = Inf to skip it.", class = "panna_keeper_style_error")
    if (is.null(kfx)) cli::cli_abort("style has no keeper effects; refit it with fit_keeper_style_asof().", class = "panna_keeper_style_error")
    if (n_gk > 0L) {
      md_raw <- dt$match_date[gk_idx]
      md_gk <- if (inherits(md_raw, "Date")) {
        as.numeric(md_raw)
      } else {
        u_d <- unique(md_raw)
        as.numeric(as.Date(u_d))[match(md_raw, u_d)]
      }
      w_gk <- as.numeric(dt$total_minutes[gk_idx]) / 90
      w_gk[!is.finite(w_gk)] <- 0
      pkey_gk <- paste(dt$player_id[gk_idx], yr_gk)
    } else {
      md_gk <- numeric(0); w_gk <- numeric(0); pkey_gk <- character(0)
    }
  }
  tid_gk <- if (n_gk > 0L) dt$team_id[gk_idx] else character(0)
  key_gk <- if (n_gk > 0L) paste(tid_gk, yr_gk) else character(0)
  ck_md_gk <- if (do_season && n_gk > 0L) paste(key_gk, md_gk) else character(0)

  out <- list()
  for (s in intersect(unique(style$stat), names(dt))) {
    st <- style[stat == s]
    raw <- as.numeric(dt[[s]])
    cstyle <- rep(NA_real_, n)
    new_club <- rep(FALSE, n)
    use <- rep(FALSE, n)
    shift <- numeric(n)
    day <- NULL
    if (n_gk > 0L) {
      raw_gk <- raw[gk_idx]
      cstyle_gk <- st$club_style[match(key_gk, paste(st$team_id, st$season_end_year))]
      # A club new to the data (promoted from a tier we don't cover, or a cup
      # side) has no as-of style: it counts as an average club (0) so the
      # in-season term can still learn its habit from this season's matches
      # (Pete, 2026-11-10; before, its keepers stayed raw all season). Only in
      # seasons that have a fit: the first season in the data stays raw.
      # A missing team_id is not a new club: paste() would pool every such row
      # into one pseudo-club "NA <year>" (review, 2026-11-10).
      new_club_gk <- is.na(cstyle_gk) & is.finite(raw_gk) & !is.na(tid_gk) & !is.na(yr_gk) &
        yr_gk %in% st$season_end_year
      cstyle_gk[new_club_gk] <- 0
      use_gk <- is.finite(cstyle_gk) & is.finite(raw_gk)
      if (do_season && anyNA(md_gk[use_gk])) {
        cli::cli_abort("{sum(is.na(md_gk[use_gk]))} keeper rows have no match_date; the in-season term would count them as earlier than every match.", class = "panna_keeper_style_error")
      }
      cstyle[gk_idx] <- cstyle_gk
      new_club[gk_idx] <- new_club_gk
      use[gk_idx] <- use_gk
      if (do_season && any(use_gk)) {
        kf <- kfx[stat == s]
        keff_gk <- kf$keeper_eff[match(pkey_gk[use_gk], paste(kf$player_id, kf$season_end_year))]
        keff_gk[!is.finite(keff_gk)] <- 0
        r_use <- raw_gk[use_gk] - cstyle_gk[use_gk] - keff_gk
        day <- .keeper_style_shift(key_gk[use_gk], md_gk[use_gk], w_gk[use_gk], r_use, in_season_k)
        hit <- match(ck_md_gk[use_gk], paste(day$ck, day$md))
        shift[gk_idx[use_gk]] <- day$shift[hit]
      }
    }
    out[[s]] <- list(raw = raw, cstyle = cstyle, use = use, new_club = new_club, shift = shift, day = day)
  }
  list(is_gk = is_gk, yr = yr, stats = out)
}

#' Keeper style table for the site's live PSV scorer (panna#452)
#'
#' The site scores live matches in JavaScript and cannot fit the keeper-style
#' model, so this publishes the two pieces it subtracts: each club's as-of
#' style for the season and the in-season shift. For a keeper row,
#' `<stat>_kadj = raw - club_style - shift`, where `shift` comes from the
#' club-season's row with the LATEST `after_date` strictly before the match
#' date. The first row of every club-season has `after_date` 1900-01-01 and
#' `shift` 0 (no earlier match). Clubs new to the data appear with
#' `club_style` 0. A club-season with no row keeps raw values, as do outfield
#' players. Built from `.keeper_style_parts()`, the code
#' `.add_keeper_style_features()` uses, so the lookup reproduces the
#' pipeline's `_kadj` columns exactly (tested).
#'
#' Call it on the full population, like `.apply_keeper_style()`: the shift sums
#' a club's matches across every competition.
#'
#' @inheritParams .add_keeper_style_features
#' @param seasons season_end_year values to publish; default the seasons with
#'   a keeper match in the 400 days before the latest match date.
#' @return data.table(team_id, season_end_year, stat, after_date, club_style,
#'   shift, n90_before), one row per club-season x stat x step of the shift.
#' @keywords internal
#' @noRd
build_keeper_style_table <- function(dt, style, is_gk = NULL, in_season_k = 20, seasons = NULL) {
  if (!is.finite(in_season_k)) cli::cli_abort("The published table carries the in-season shift; in_season_k must be finite.",
                                             class = "panna_keeper_style_error")
  parts <- .keeper_style_parts(dt, style, is_gk = is_gk, in_season_k = in_season_k)
  if (is.null(seasons)) {
    gk_idx <- which(parts$is_gk)
    md_raw <- dt$match_date[gk_idx]
    md_gk <- if (inherits(md_raw, "Date")) md_raw else {
      u_d <- unique(md_raw)
      as.Date(u_d)[match(md_raw, u_d)]
    }
    recent_gk <- !is.na(md_gk) & md_gk > max(md_gk, na.rm = TRUE) - 400
    seasons <- sort(unique(parts$yr[gk_idx[recent_gk]]))
  }
  seasons <- as.integer(seasons)
  start <- as.Date("1900-01-01")
  out <- list()
  for (s in names(parts$stats)) {
    p <- parts$stats[[s]]
    st <- style[stat == s & season_end_year %in% seasons]
    if (!nrow(st)) next
    # Clubs new to the data get style 0 in .keeper_style_parts(); publish them too.
    nk <- unique(data.table::data.table(team_id = as.character(dt$team_id[p$new_club]), season_end_year = parts$yr[p$new_club]))
    nk <- nk[season_end_year %in% seasons]
    base <- data.table::rbindlist(list(
      st[, .(team_id = as.character(team_id), season_end_year = as.integer(season_end_year), club_style)],
      nk[, .(team_id, season_end_year, club_style = 0)]))
    base <- base[, .(team_id, season_end_year, stat = s, after_date = start, club_style, shift = 0, n90_before = 0)]
    rows <- list(base)
    if (!is.null(p$day) && nrow(p$day)) {
      d <- data.table::copy(p$day)
      d[, `:=`(team_id = sub(" -?[0-9]+$", "", ck), season_end_year = as.integer(sub(".* ", "", ck)))]
      d <- d[season_end_year %in% seasons]
      d[, n90_before := cumsum(w), by = ck]
      d <- merge(d, base[, .(team_id, season_end_year, club_style)], by = c("team_id", "season_end_year"))
      rows[[2]] <- d[, .(team_id, season_end_year, stat = s, after_date = as.Date(md, origin = "1970-01-01"),
                         club_style, shift = shift_after, n90_before)]
    }
    out[[s]] <- data.table::rbindlist(rows)
  }
  if (!length(out)) cli::cli_abort("No keeper style rows for seasons {seasons}.", class = "panna_keeper_style_error")
  res <- data.table::rbindlist(out)
  data.table::setorder(res, stat, team_id, season_end_year, after_date)
  res[]
}

#' Read the as-of keeper style table and add the `_kadj` columns
#'
#' The one entry point for scoring sites. Stops (condition class
#' `panna_keeper_style_error`, so a per-league `tryCatch` can re-raise it
#' instead of turning it into a warning) when the table is missing.
#'
#' Call it on the FULL population, before any per-league, per-player or
#' per-fixture filter: the in-season term sums a club's earlier matches in the
#' season across every competition, and `is_gk` should be the same router the
#' rows are scored with. A slice gives different values (review, 2026-11-09).
#' @param dt Match stats with team_id, season or season_end_year, match_date,
#'   player_id, total_minutes and the keeper stats.
#' @param is_gk Optional per-row logical; default `.detect_gk_rows(dt)`.
#' @param verbose Print the per-stat coverage line.
#' @return dt by reference, with the `_kadj` columns added.
#' @keywords internal
#' @noRd
.apply_keeper_style <- function(dt, is_gk = NULL, verbose = TRUE) {
  ks_path <- .keeper_style_path()
  if (!file.exists(ks_path)) {
    cli::cli_abort(c(
      "Keeper style table not found at {.path {ks_path}}.",
      "i" = "Keeper PSR is trained on the club-adjusted {.field _kadj} columns (panna#429), so scoring without them is wrong.",
      "i" = "Build it with {.file data-raw/estimated-skills/01c_keeper_style.R}, download it with the other skills caches, or pass {.code keeper_style = FALSE} where keepers are not scored."),
      class = "panna_keeper_style_error")
  }
  .add_keeper_style_features(dt, readRDS(ks_path), is_gk = is_gk, verbose = verbose)
}
