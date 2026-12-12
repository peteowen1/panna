# League quality offsets vs UCL group stage
# ===========================================
# For cross-league rating fairness: a player's per-90 EPV in the Eredivisie is
# not directly comparable to their per-90 EPV in the Champions League -- top
# domestic leagues have weaker average opponents so the same player produces
# more per-90 EPV there. To put all leagues on a single "UCL-equivalent" scale
# we estimate, for each league L, an empirical offset:
#
#     offset_L = mean(anchor_y - league_y)         [anchor = UCL group stage]
#
# averaged over players who appear in both league_L and the anchor (and
# recency-weighted toward recent seasons).
#
# Three estimators are used in cascade, picking the best-supported per league:
#
#   1. same-season   -- same player, same season, both leagues  (cleanest, no
#                      career-stage confound; needs European competition matches)
#   2. career-direct -- same player across career, both leagues (broader sample
#                      but contaminated by career stage -- younger in tier-2,
#                      peak in tier-1)
#   3. chained       -- for leagues with no direct anchor bridge (e.g., BRA, ENG2)
#                      chain via an intermediate league L' that has both a
#                      bridge to L and to the anchor: offset_L = (L' - L) + (anchor - L')
#
# Applied in calculate_epr_regression() by subtracting offset from each row's
# y_off / y_def before fitting, so beta_player is a single, globally comparable
# "UCL-equivalent per-90 EPV" number.


#' Estimate per-league strength from the full same-season co-occurrence network
#'
#' A connected, all-bridges league-strength estimator.
#' Instead of bridging every league only to a single anchor (UCL), it uses
#' \strong{every} same-season pairing a player straddles — domestic league,
#' continental cup (UCL/UEL), and international tournament (WC/Euro/Copa) — and
#' solves the whole graph at once via a player-season fixed effect.
#'
#' Concretely it regresses each player-season-league per-90 \code{value_col} on
#' league dummies plus a player-season fixed effect (implemented as a
#' within-player-season demeaning). The fixed effect absorbs each player's
#' overall level, so the league coefficient is the \emph{within-player-season}
#' league effect — i.e. how much more value a player generates in that league
#' than in their other competitions that season ("league ease"). The returned
#' \code{offset} is the negation (the amount to ADD to a player's value to put
#' them on a league-neutral, Big-5-equivalent scale).
#'
#' Versus the older single-anchor estimator (removed) this (a) multiplies the effective bridge
#' count (UCL goes from a lone anchor to thousands of bridges), (b) connects
#' isolated leagues through the international web (an A-League player who played
#' the World Cup links A-League into the graph without ever touching UCL), and
#' (c) is metric-agnostic — run it on \code{psv} to league-adjust PSR, on
#' \code{epv_total} for EPR, etc. Each metric gets its own table on its own scale.
#'
#' @param game_logs Per-game data.frame/data.table with \code{player_id},
#'   \code{league}, \code{total_minutes}, the \code{value_col}, and either
#'   \code{season} ("YYYY-YYYY"/"YYYY") or \code{season_end_year}.
#' @param value_col Per-game value column to league-adjust (e.g. \code{"psv"},
#'   \code{"epv_total"}). Default \code{"psv"}.
#' @param big5 League codes whose mean is the zero anchor. Default the five
#'   major European leagues (game-log 3-letter codes).
#' @param min_mins Minimum minutes in a (player, season, league) cell for it to
#'   count as a bridge endpoint. Default 270 (≈3 full games).
#' @param shrink_k Small-sample shrinkage: each league's offset is multiplied by
#'   \code{n_bridge / (n_bridge + shrink_k)} so a thin-N league can't over-swing.
#'   Default 3 (gentle — only meaningfully damps n < ~10). Set 0 to disable.
#' @param bucket_years Bridge window in years. \code{1} (default) connects only
#'   leagues a player straddles within the \emph{same} season_end_year (the
#'   original same-season network). \code{2}+ groups seasons into fixed N-year
#'   buckets so leagues straddled across adjacent seasons (e.g. a mid-career
#'   transfer) also bridge — this multiplies the bridge count for leagues with
#'   little same-season co-occurrence (no UCL: Argentina/Saudi/MLS) and widens
#'   their offsets, while well-connected leagues are ~unchanged. Fixed bins, so
#'   a transfer crossing a bin boundary isn't bridged.
#' @param verbose Print the table. Default TRUE.
#'
#' @return A data.table: \code{league}, \code{strength} (raw league-ease
#'   coefficient), \code{offset} (\code{= -strength * shrink}, add to value to
#'   neutralize), \code{n_bridge} (multi-league player-seasons touching it).
#'
#' @seealso \code{\link{compute_psr_league_offsets}}
#' @family league offsets
#' @export
build_league_network <- function(game_logs, value_col = "psv",
                                 big5 = c("ENG", "ESP", "GER", "ITA", "FRA"),
                                 min_mins = 270, shrink_k = 3, bucket_years = 1L,
                                 verbose = TRUE) {
  dt <- data.table::as.data.table(game_logs)
  if (!value_col %in% names(dt)) {
    cli::cli_abort("build_league_network: value column {.field {value_col}} not found")
  }
  if (!"season_end_year" %in% names(dt)) {
    if ("season" %in% names(dt)) {
      # extract_season_end_year handles all three label formats incl. tournament
      # "YYYY Country" — a plain sub("-") regex turns "2026 Canada-Mexico-USA"
      # into NA, which would collapse every tournament into one NA season and
      # break the international bridges (WC etc.) this estimator relies on.
      dt[, season_end_year := vapply(as.character(season),
                                     extract_season_end_year, numeric(1))]
    } else if ("match_date" %in% names(dt)) {
      d <- as.Date(sub("Z$", "", as.character(dt$match_date)))
      dt[, season_end_year := data.table::fifelse(
        data.table::month(d) >= 7L, data.table::year(d) + 1L, data.table::year(d))]
    } else {
      cli::cli_abort("build_league_network: need season / season_end_year / match_date")
    }
  }
  v <- dt[[value_col]]
  pc <- dt[!is.na(v) & !is.na(league),
           .(val = sum(.SD[[1]], na.rm = TRUE) / pmax(sum(total_minutes, na.rm = TRUE) / 90, 1),
             mins = sum(total_minutes, na.rm = TRUE)),
           by = .(player_id, season_end_year, league), .SDcols = value_col]
  pc <- pc[mins >= min_mins]
  # Bridge window. bucket_years=1 keys on the exact season_end_year (same-season
  # straddlers only — the original network). bucket_years>1 groups into fixed
  # N-year bins so adjacent-season league pairs also bridge. nlg counts DISTINCT
  # leagues (not rows) so a player who stays in one league across the bucket
  # isn't miscounted as a bridge; with bucket_years=1 this equals the prior .N.
  if (bucket_years <= 1L) {
    pc[, bkt := season_end_year]
  } else {
    pc[, bkt := (season_end_year %/% bucket_years) * bucket_years]
  }
  pc[, ps := paste(player_id, bkt)]
  pc[, nlg := data.table::uniqueN(league), by = ps]
  multi <- pc[nlg >= 2L]                       # player-buckets spanning >=2 leagues
  if (nrow(multi) < 10L) {
    cli::cli_warn("build_league_network: too few multi-league player-seasons; returning zero offsets.")
    lvls <- sort(unique(pc$league))
    return(data.table::data.table(league = lvls, strength = 0, offset = 0, n_bridge = 0L))
  }
  multi[, w := mins]
  multi[, val_dm := val - stats::weighted.mean(val, w), by = ps]   # FE: demean value
  lvls <- sort(unique(multi$league))
  X <- vapply(lvls, function(L) as.numeric(multi$league == L), numeric(nrow(multi)))
  Xdm <- X
  for (j in seq_along(lvls)) {                  # FE: demean each league-incidence column
    multi[, .xj := X[, j]]
    multi[, .xjdm := .xj - stats::weighted.mean(.xj, w), by = ps]
    Xdm[, j] <- multi$.xjdm
  }
  fit <- stats::lm.wfit(Xdm, multi$val_dm, multi$w)
  beta <- fit$coefficients
  names(beta) <- lvls
  beta[is.na(beta)] <- 0
  anchor <- mean(beta[intersect(big5, lvls)], na.rm = TRUE)        # anchor: Big-5 mean = 0
  if (!is.finite(anchor)) {                                        # no Big-5 in the bridges
    cli::cli_warn("build_league_network: no Big-5 anchor league among the bridges; leaving offsets unanchored.")
    anchor <- 0
  }
  beta <- beta - anchor
  nL <- multi[, .(n_bridge = .N), by = league]
  out <- data.table::data.table(league = lvls, strength = as.numeric(beta))
  out <- merge(out, nL, by = "league", all.x = TRUE)
  out[is.na(n_bridge), n_bridge := 0L]
  out[, offset := -strength * (n_bridge / (n_bridge + shrink_k))]  # discount, small-N shrunk
  data.table::setorder(out, offset)
  if (isTRUE(verbose)) {
    cat(sprintf("\n== League network strength on '%s' (Big-5=0; %d bridges, shrink_k=%g, bucket_years=%d) ==\n",
                value_col, nrow(multi), shrink_k, bucket_years))
    cat("offset = add to a player's value to neutralize league (negative = weaker league).\n")
    print(out[, .(league, n_bridge, offset = round(offset, 3))])
  }
  out[]
}
