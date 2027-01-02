# EPR: Expected Possession Rating from EPV
# ======================================
# Bayesian-shrinkage rating that smooths per-game EPV values with exponential
# decay weighting to predict next-match EPV contribution.
#
# Soccer version: 2 components (offensive + defensive) vs AFL's 4.
# Follows torpverse R/player_ratings.R calculate_epr() / calculate_epr_stats().


# League tier partition for player x tier interaction in
# calculate_epr_regression(). Tier 1 = top-5 domestic + UCL + top international
# tournaments. Tier 2 = everything else. The interaction lets the model give
# players two coefficients (one per tier) so cross-league standouts like
# Tavernier (huge in SCO, modest in UCL) get correctly differentiated.
EPR_LEAGUE_TIERS <- list(
  # 3-letter codes (game_logs `league` column) -- top-5 + UCL + top intl tournaments
  tier_1 = c("ENG", "ESP", "GER", "ITA", "FRA",   # EPL, La Liga, Bundesliga, Serie A, Ligue 1
              "UCL",                                 # Champions League
              "WC", "EURO"),                          # World Cup, UEFA Euros
  # Also accept full competition names (in case `competition` column is used instead)
  tier_1_full = c("EPL", "La_Liga", "Bundesliga", "Serie_A", "Ligue_1",
                    "UCL", "UEFA_Euros", "World_Cup")
)


#' Classify a league into EPR tier
#'
#' Accepts either 3-letter league codes (\code{ENG}, \code{ESP}, ...) or
#' full competition names (\code{EPL}, \code{La_Liga}, ...). Tier 1 = top-5
#' domestic + UCL + top international tournaments; tier 2 = everything else.
#' @keywords internal
.epr_league_tier <- function(league) {
  data.table::fifelse(
    league %in% EPR_LEAGUE_TIERS$tier_1 |
      league %in% EPR_LEAGUE_TIERS$tier_1_full,
    "t1",
    "t2"
  )
}


# ============================================================================
# Core EPR calculation
# ============================================================================

#' Calculate EPR (Expected Possession Rating) from per-game EPV
#'
#' For each player, applies exponential time-decay to their per-game EPV
#' values and computes a Bayesian-shrunk rating estimate. Players with
#' little data are shrunk toward the prior rate (slightly below zero for
#' offense, zero for defense).
#'
#' @param player_game_epv Per-game EPV data from
#'   \code{\link{aggregate_player_game_epv}}. Must contain: \code{player_id},
#'   \code{match_id}, \code{match_date}, \code{minutes_played},
#'   \code{epv_offensive}, \code{epv_defensive}.
#' @param ref_date Date to estimate ratings at. Only matches before this date
#'   are used. If NULL, uses the latest match date in data.
#' @param decay_offensive Decay rate in days for offensive EPV (default
#'   \code{EPR_DECAY_OFFENSIVE}).
#' @param decay_defensive Decay rate in days for defensive EPV (default
#'   \code{EPR_DECAY_DEFENSIVE}).
#' @param prior_games Prior strength in equivalent full games (default
#'   \code{EPR_PRIOR_GAMES}).
#' @param prior_rate_off Prior rate for offensive component (default
#'   \code{EPR_PRIOR_RATE_OFF}).
#' @param prior_rate_def Prior rate for defensive component (default
#'   \code{EPR_PRIOR_RATE_DEF}).
#' @param loading Loading factor applied to observed data (default
#'   \code{EPR_LOADING}).
#'
#' @return A data.table with one row per player:
#'   \describe{
#'     \item{player_id, player_name}{Identifiers}
#'     \item{epr}{Total EPR = epr_offensive + epr_defensive}
#'     \item{epr_offensive}{Offensive EPV rating (passing, shooting, dribbling)}
#'     \item{epr_defensive}{Defensive EPV rating (defending, duel blame)}
#'     \item{wt_games}{Weighted games (effective sample size)}
#'     \item{n_games}{Raw number of games played}
#'   }
#'
#' @param league_baseline Logical. If TRUE (default) and the input has a
#'   \code{league} column, per-(league, season) baseline EPV credit is
#'   subtracted from each row's per-90 credit before the decay-weighted
#'   aggregation. This makes EPR cross-league comparable: a player dominating
#'   in a weaker league is judged relative to that league's baseline rather
#'   than the global one. Set to FALSE to restore pre-baseline behaviour.
#' @param dob Optional DOB lookup (named \code{Date} vector keyed by
#'   \code{player_id}, or data.frame with \code{player_id} and \code{dob}) used
#'   when \code{apply_age = TRUE}. If \code{NULL} and \code{player_game_epv}
#'   already has a \code{dob} column, uses that.
#' @param apply_age Logical. If \code{TRUE}, applies the OOS-validated additive
#'   longitudinal concave age-curve delta (\code{\link{apply_concave_age_delta}},
#'   \code{peak = 25.6}) on top of Bayesian-shrunk EPR: Unbiased EMA-Lag
#'   (\code{age_mode = "ema_lag"}, default: \code{mu_age(a_now) - mu_age_bar_ema})
#'   or gap-only (\code{age_mode = "gap"}: \code{mu_age(a_now) - mu_age(a_last)}).
#'   Players with missing DOB gracefully receive a \code{0} delta. Default
#'   \code{FALSE} for backwards compatibility.
#' @param age_mode Character; \code{"ema_lag"} (default, Unbiased EMA-Lag using
#'   exact EPR decay weights) or \code{"gap"} (legacy gap-only delta).
#' @param all_lineups Optional cross-league lineups table (\code{player_id},
#'   \code{match_date}, \code{minutes_played}) used to determine each player's
#'   true cross-league last match date before \code{ref_date} so cross-league
#'   transfers are never penalized as fake inactivity gaps.
#'
#' @family epr
#' @export
calculate_epr <- function(player_game_epv, ref_date = NULL,
                           decay_offensive = EPR_DECAY_OFFENSIVE,
                           decay_defensive = EPR_DECAY_DEFENSIVE,
                           prior_games = EPR_PRIOR_GAMES,
                           prior_rate_off = EPR_PRIOR_RATE_OFF,
                           prior_rate_def = EPR_PRIOR_RATE_DEF,
                           loading = EPR_LOADING,
                           league_baseline = TRUE,
                           dob = NULL,
                           apply_age = FALSE,
                           age_mode = c("ema_lag", "gap"),
                           all_lineups = NULL) {
  age_mode <- match.arg(age_mode)
  dt <- data.table::as.data.table(player_game_epv)

  if (!inherits(dt$match_date, "Date")) {
    dt[, match_date := as.Date(match_date)]
  }

  if (is.null(ref_date)) {
    ref_date <- max(dt$match_date, na.rm = TRUE)
  } else {
    ref_date <- as.Date(ref_date)
  }

  # Filter to matches before ref_date
  dt <- dt[match_date < ref_date]
  if (nrow(dt) == 0) {
    cli::cli_warn("No matches before {ref_date}")
    return(data.table::data.table(
      player_id = character(0), player_name = character(0),
      epr = numeric(0), epr_offensive = numeric(0), epr_defensive = numeric(0),
      wt_games = numeric(0), n_games = integer(0)))
  }

  # Days since match (tightened by cross-league all_lineups when supplied so
  # cross-league transfers are not penalized as fake inactivity gaps)
  dt[, days_since := as.numeric(ref_date - match_date)]
  dt[, .last_epv := max(match_date), by = player_id]
  dt[, .last_true := .last_epv]
  if (!is.null(all_lineups) && nrow(all_lineups) > 0L) {
    lu <- data.table::as.data.table(all_lineups)
    if (all(c("player_id", "match_date") %in% names(lu))) {
      lu_sub <- lu[, .(
        player_id = as.character(player_id),
        match_date = as.Date(substr(as.character(match_date), 1L, 10L)),
        mins = if ("minutes_played" %in% names(lu)) as.numeric(minutes_played) else 1
      )]
      lu_sub <- lu_sub[!is.na(match_date) & match_date < ref_date & !is.na(mins) & mins > 0]
      if (nrow(lu_sub) > 0L) {
        lu_last <- lu_sub[, .(lu_date = max(match_date)), by = player_id]
        dt[, .pid_chr := as.character(player_id)]
        dt[lu_last, .lu_date := i.lu_date, on = c(".pid_chr" = "player_id")]
        dt[!is.na(.lu_date) & .lu_date > .last_true, .last_true := .lu_date]
        dt[, c(".pid_chr", ".lu_date") := NULL]
      }
    }
  }
  dt[, .days_eff := as.numeric(.last_epv - match_date) + pmax(0, as.numeric(ref_date - .last_true))]

  # Minutes fraction (per-game adjustment: divide by 90)
  dt[, mins_frac := pmax(as.numeric(minutes_played), 1) / 90]

  # Decay weights per component
  dt[, w_off := exp(-.days_eff / decay_offensive) * mins_frac]
  dt[, w_def := exp(-.days_eff / decay_defensive) * mins_frac]

  # Ensure EPV columns exist
  if (!"epv_offensive" %in% names(dt)) dt[, epv_offensive := 0]
  if (!"epv_defensive" %in% names(dt)) dt[, epv_defensive := 0]

  # Per-90 EPV values (undo the minutes effect so we rate per-90 contribution)
  dt[, epv_off_p90 := epv_offensive / mins_frac]
  dt[, epv_def_p90 := epv_defensive / mins_frac]

  # Per-(league, season) baseline correction. EPV credits in stronger
  # leagues tend to differ from weaker leagues in absolute level (different
  # defensive intensity, attack rates, etc.). Without correction, a player
  # dominating Super_Lig accumulates a larger EPR than a player generating
  # the same per-90 RELATIVE contribution in EPL.
  #
  # We compute one baseline per (league, season_end_year) from the same
  # filtered data (no leakage -- only matches before ref_date), then subtract
  # from each row's per-90 credit. Aggregation then sums "above-baseline"
  # contributions, which is league-neutral by construction.
  if (isTRUE(league_baseline) && "league" %in% names(dt) && !all(is.na(dt$league))) {
    if (!"season_end_year" %in% names(dt)) {
      dt[, season_end_year := data.table::fifelse(
        data.table::month(match_date) >= 7L,
        data.table::year(match_date) + 1L,
        data.table::year(match_date)
      )]
    }
    # Minute-weighted league-season baseline: weights each player-game by
    # minutes_played so substitutes don't drag the mean down. This represents
    # "what's the per-90 EPV credit of an average full-starter in this league".
    baseline <- dt[, .(
      base_off = stats::weighted.mean(epv_off_p90, w = minutes_played, na.rm = TRUE),
      base_def = stats::weighted.mean(epv_def_p90, w = minutes_played, na.rm = TRUE),
      total_mins = sum(minutes_played, na.rm = TRUE)
    ), by = .(league, season_end_year)]
    # Fall back to 0 baseline for thinly-sampled league-seasons (< 5000 mins)
    baseline[total_mins < 5000L, `:=`(base_off = 0, base_def = 0)]
    dt <- merge(dt, baseline[, .(league, season_end_year, base_off, base_def)],
                 by = c("league", "season_end_year"), all.x = TRUE)
    dt[is.na(base_off), base_off := 0]
    dt[is.na(base_def), base_def := 0]
    dt[, epv_off_p90 := epv_off_p90 - base_off]
    dt[, epv_def_p90 := epv_def_p90 - base_def]
  }

  # Aggregate per player
  agg <- dt[, .(
    sum_off  = sum(w_off * epv_off_p90, na.rm = TRUE),
    sum_def  = sum(w_def * epv_def_p90, na.rm = TRUE),
    wt_off   = sum(w_off, na.rm = TRUE),
    wt_def   = sum(w_def, na.rm = TRUE),
    wt_games = sum(w_off, na.rm = TRUE),  # use offensive weights as "games"
    n_games  = .N,
    player_name = player_name[1],
    .last_match_date = max(.last_true)
  ), by = player_id]

  # Bayesian shrinkage: (loading * sum + prior_games * prior_rate) / (wt + prior_games)
  agg[, epr_offensive := (loading * sum_off + prior_games * prior_rate_off) /
                          (wt_off + prior_games)]
  agg[, epr_defensive := (loading * sum_def + prior_games * prior_rate_def) /
                          (wt_def + prior_games)]
  agg[, epr := epr_offensive + epr_defensive]

  # Optional additive longitudinal concave age-curve delta (Unbiased EMA-Lag or gap)
  if (isTRUE(apply_age)) {
    if (is.null(dob) && any(c("dob", "date_of_birth") %in% names(dt))) {
      dob_c <- intersect(c("dob", "date_of_birth"), names(dt))[1L]
      dob <- dt[!is.na(get(dob_c)), .(dob = get(dob_c)[1L]), by = player_id]
    }
    last_vec <- stats::setNames(agg$.last_match_date, as.character(agg$player_id))
    mu_ema_tbl <- NULL
    if (identical(age_mode, "ema_lag")) {
      dt[, .w_age := 0.5 * (w_off + w_def)]
      mu_ema_tbl <- compute_player_mu_age_ema(
        dt, dob = dob, reference_date = ref_date,
        weight_col = ".w_age", strict_before = TRUE
      )
      dt[, .w_age := NULL]
    }
    agg <- apply_concave_age_delta(
      agg, dob = dob, last_dates = last_vec, reference_date = ref_date,
      mu_age_ema = mu_ema_tbl
    )
  }

  # Clean up
  agg[, c("sum_off", "sum_def", "wt_off", "wt_def", ".last_match_date") := NULL]

  data.table::setorder(agg, -epr)
  agg[]
}


#' Calculate EPR at multiple dates (batch version)
#'
#' Efficiently computes EPR ratings at multiple reference dates using the
#' cumsum trick for O(N + D * players) instead of O(N * D) complexity.
#'
#' @param player_game_epv Per-game EPV data.
#' @param ref_dates Character or Date vector of reference dates.
#' @param ... Additional parameters passed to \code{\link{calculate_epr}}.
#'
#' @return A data.table with columns from \code{calculate_epr} plus
#'   \code{ref_date}.
#'
#' @family epr
#' @export
calculate_epr_batch <- function(player_game_epv, ref_dates, ...) {
  ref_dates <- sort(as.Date(ref_dates))

  results <- vector("list", length(ref_dates))
  for (i in seq_along(ref_dates)) {
    result <- calculate_epr(player_game_epv, ref_date = ref_dates[i], ...)
    if (nrow(result) > 0) {
      result[, ref_date := ref_dates[i]]
      results[[i]] <- result
    }
  }

  data.table::rbindlist(results, fill = TRUE)
}


# =============================================================================
# Regression-based EPR (Option A in the EPR layer)
# =============================================================================
#
# Reformulates EPR as a weighted ridge regression on per-game per-90 EPV:
#
#   y_player_game = beta_player + alpha_league_season + gamma * opp_def_rating + epsilon
#
# with weights w = exp(-Deltat/decay) * mins_frac. beta_player IS the EPR.
#
# League-season FE and opponent-strength controls let the regression
# disentangle player skill from league baseline and opponent quality.
# beta_player coefficients are penalized (ridge shrinkage = Bayesian prior);
# league and opponent terms are unpenalized (true fixed effects).
#
# This generalizes the Bayesian-mean calculate_epr() -- when alpha_league and gamma
# are zero, beta_player ~= (decay-weighted mean - global mean of y) shrunk to 0.


#' Calculate EPR via weighted ridge regression with league/opponent FE
#'
#' Per-(player, game) regression that simultaneously estimates per-player
#' skill (beta_player, returned as EPR) and league/opponent context effects.
#' Uses exponential time-decay weighting on observations.
#'
#' @param player_game_epv Per-game EPV data. Required columns:
#'   \code{player_id}, \code{player_name}, \code{match_date},
#'   \code{minutes_played}, \code{epv_offensive}, \code{epv_defensive}.
#'   Recommended additional columns: \code{league} (or \code{competition}),
#'   \code{season_end_year}, \code{opp_def_rating} (continuous opponent
#'   defensive strength, e.g., from RAPM-derived team ratings).
#' @param ref_date Snapshot date (only matches strictly before this are used).
#' @param decay Exponential time-constant in days for `exp(-days_since / decay)`.
#'   Note that the true half-life is `decay * log(2)` (e.g. `decay = 433` gives
#'   a 300-day half-life; legacy `decay = 900` gives a 623.8-day half-life).
#' @param alpha glmnet mixing parameter (0 = pure ridge, recommended).
#' @param lambda Optional lambda. If NULL, uses the median of a 30-lambda
#'   path (good for ridge with sensible default shrinkage).
#' @param prior_strength Equivalent-games prior for shrinking small-sample
#'   players toward 0. Implemented by adding "phantom" zero-y rows weighted
#'   by \code{prior_strength} for each player. Set to 0 to disable.
#' @param use_net_goals Logical. If \code{TRUE}, read \code{ng_offensive} and
#'   \code{ng_defensive} (when present), resolve each player's modal
#'   non-Substitute position strictly before \code{ref_date}, and position-centre
#'   via \code{\link{ng_adjust_for_rating}} before fitting the ridge regression.
#'   Retires the inflated legacy EPV credit where \code{epr_defensive} and
#'   goalkeeper EPR were inverted. Default \code{FALSE} for backwards
#'   compatibility.
#' @param verbose If TRUE, print step timings.
#' @return A data.table with one row per player: \code{player_id},
#'   \code{player_name}, \code{epr}, \code{epr_offensive}, \code{epr_defensive},
#'   \code{n_games}, \code{wt_games}.
#' @param tier_interaction If TRUE, fit player * league-tier
#'   interaction -- i.e. each player gets up to two beta coefficients, one for
#'   tier-1 (top-5 + UCL + WC/EURO) and one for tier-2 (everything else).
#'   This fixes cross-league standouts (Tavernier at Rangers, Veerman at
#'   PSV) whose single-beta was a compromise between their elite domestic
#'   per-90 and their modest UCL/UEL per-90. Default FALSE ("one beta per
#'   player"), which is what the published EPR uses: every production caller
#'   passes FALSE. \strong{Ignored when
#'   \code{league_offsets} is supplied}, since offsets supersede the
#'   coarse two-tier split with continuous per-league calibration.
#' @param league_offsets Optional data.table of per-league EPV calibration
#'   offsets. Must have columns
#'   \code{league}, \code{offset_off}, \code{offset_def}. When supplied,
#'   the per-row response is shifted to a UCL-equivalent scale via
#'   \code{y_off <- y_off + offset_off[league]} (and likewise for defence)
#'   before the regression runs, so \code{beta_player} is directly comparable
#'   across leagues. Leagues not present in the table are treated with a
#'   zero offset and a single warning is issued.
#' @param control_man_adv Logical; if \code{TRUE} (default), includes
#'   unpenalized man-advantage exposure controls when \code{share_up} /
#'   \code{share_dn} (or \code{man_adv_share}) columns are present on
#'   \code{player_game_epv}. Strips the residual 11v10/10v11 volume surplus
#'   (+0.06 to +0.14 per 90 for attackers) from player EPR ratings while
#'   acting as a zero-overhead no-op when those columns are absent.
#' @family epr
#' @export
calculate_epr_regression <- function(player_game_epv,
                                       ref_date = NULL,
                                       decay = 400,
                                       alpha = 0,
                                       lambda = NULL,
                                       prior_strength = 5,
                                       tier_interaction = FALSE,
                                       league_offsets = NULL,
                                       use_net_goals = FALSE,
                                       control_man_adv = TRUE,
                                       verbose = FALSE) {
  if (!requireNamespace("glmnet", quietly = TRUE)) {
    cli::cli_abort("Package {.pkg glmnet} required for calculate_epr_regression()")
  }
  if (!requireNamespace("Matrix", quietly = TRUE)) {
    cli::cli_abort("Package {.pkg Matrix} required for calculate_epr_regression()")
  }
  t_log <- function(msg) {
    if (isTRUE(verbose)) {
      cat(sprintf("    [%s] %s\n", format(Sys.time(), "%H:%M:%S"), msg))
    }
  }

  dt <- data.table::as.data.table(player_game_epv)
  if (!"minutes_played" %in% names(dt) && "total_minutes" %in% names(dt)) {
    dt[, minutes_played := total_minutes]
  }
  if (!inherits(dt$match_date, "Date")) {
    dt[, match_date := as.Date(match_date)]
  }
  if (is.null(ref_date)) {
    ref_date <- max(dt$match_date, na.rm = TRUE)
  } else {
    ref_date <- as.Date(ref_date)
  }
  dt <- dt[match_date < ref_date]
  if (nrow(dt) == 0) {
    cli::cli_warn("No matches before {ref_date}")
    return(data.table::data.table(
      player_id = character(0), player_name = character(0),
      epr = numeric(0), epr_offensive = numeric(0), epr_defensive = numeric(0),
      n_games = integer(0), wt_games = numeric(0)))
  }

  if (isTRUE(use_net_goals)) {
    if (all(c("ng_offensive", "ng_defensive") %in% names(dt))) {
      dt <- dt[!is.na(ng_offensive) & !is.na(ng_defensive)]
      dt[, `:=`(epv_offensive = as.numeric(ng_offensive),
                epv_defensive = as.numeric(ng_defensive))]
    } else if (!all(c("epv_offensive", "epv_defensive") %in% names(dt))) {
      cli::cli_abort("use_net_goals = TRUE requires ng_offensive/ng_defensive (or epv_offensive/epv_defensive).")
    }
    if (nrow(dt) == 0) {
      cli::cli_warn("No non-NA net_goals matches before {ref_date}")
      return(data.table::data.table(
        player_id = character(0), player_name = character(0),
        epr = numeric(0), epr_offensive = numeric(0), epr_defensive = numeric(0),
        n_games = integer(0), wt_games = numeric(0)))
    }
    if ("position" %in% names(dt)) {
      pm <- dt[!is.na(position) & !position %in% c("Substitute", ""),
               .(n = .N), by = .(player_id, position)]
      data.table::setorder(pm, player_id, -n, position)
      posmap <- pm[, .SD[1L], by = player_id][, .(player_id, position)]
      dt[, position := NULL]
      dt <- data.table::as.data.table(
        ng_adjust_for_rating(dt, posmap, by_season = "season" %in% names(dt), verbose = FALSE)
      )
    }
  }

  # Ensure season_end_year exists
  if (!"season_end_year" %in% names(dt)) {
    dt[, season_end_year := data.table::fifelse(
      data.table::month(match_date) >= 7L,
      data.table::year(match_date) + 1L,
      data.table::year(match_date))]
  }
  # Pick league column name
  league_col <- intersect(c("league","competition"), names(dt))[1]
  has_league <- !is.na(league_col)
  has_opp    <- "opp_def_rating" %in% names(dt)
  # NOTE: also tried opp_elo_n (cross-league opponent Elo) as a control
  # alongside opp_def_rating. It barely moved Eredivisie/Scottish stars
  # (Veerman, Tavernier) because their opponents are nearly all same-league
  # (similar Elos -> near-zero opp_elo_n contribution), but it disproportion-
  # ately hurt UCL-heavy players like Haaland whose games span a wide Elo
  # range. Reverted; opp_def_rating alone is the principled best.
  has_opp_elo <- FALSE

  # Weights + per-90 targets
  dt[, days_since := as.numeric(ref_date - match_date)]
  dt[, mins_frac  := pmax(as.numeric(minutes_played), 1) / 90]
  dt[, w          := exp(-days_since / decay) * mins_frac]
  if (!"epv_offensive" %in% names(dt)) dt[, epv_offensive := 0]
  if (!"epv_defensive" %in% names(dt)) dt[, epv_defensive := 0]
  dt[, y_off := epv_offensive / mins_frac]
  dt[, y_def := epv_defensive / mins_frac]

  # ---- League-offset calibration to a UCL-equivalent scale ---------------
  # When league_offsets is supplied, shift each row's per-90 EPV to a
  # cross-league-comparable scale: y' = y + offset[league], where
  # offset[league] = mean(UCL_y - league_y) over bridging players. After this
  # shift, beta_player is a UCL-equivalent rate, so the player-coefficient axis
  # is the same across all leagues -- replacing the coarse two-tier split.
  if (!is.null(league_offsets)) {
    if (!has_league) {
      cli::cli_abort("league_offsets supplied but {.field league}/{.field competition} column missing from input")
    }
    lo <- data.table::as.data.table(league_offsets)
    needed_lo <- c("league","offset_off","offset_def")
    miss_lo <- setdiff(needed_lo, names(lo))
    if (length(miss_lo)) {
      cli::cli_abort("league_offsets missing required columns: {.field {miss_lo}}")
    }
    leagues_present <- unique(dt[[league_col]])
    missing_leagues <- setdiff(leagues_present, lo$league)
    if (length(missing_leagues)) {
      cli::cli_warn(c(
        "{length(missing_leagues)} league(s) in data have no offset row; treating as 0:",
        "i" = "{paste(missing_leagues, collapse = ', ')}"))
    }
    # Join offsets on the league column actually present
    lo_join <- lo[, .(.lg = league,
                       .off_adj = offset_off,
                       .def_adj = offset_def)]
    dt <- merge(dt, lo_join, by.x = league_col, by.y = ".lg", all.x = TRUE)
    dt[is.na(.off_adj), .off_adj := 0]
    dt[is.na(.def_adj), .def_adj := 0]
    dt[, y_off := y_off + .off_adj]
    dt[, y_def := y_def + .def_adj]
    dt[, c(".off_adj", ".def_adj") := NULL]
    if (isTRUE(tier_interaction)) {
      if (isTRUE(verbose)) t_log("league_offsets supplied -- disabling tier_interaction (offsets supersede)")
      tier_interaction <- FALSE
    }
  }

  # Build factor levels
  players <- sort(unique(dt$player_id))
  n_obs <- nrow(dt)
  n_players <- length(players)
  t_log(sprintf("rows=%d, players=%d, ref=%s, decay=%.1f",
                n_obs, n_players, ref_date, decay))

  # ---- Player tier classification (for player * tier interaction) ----
  # Each row gets a tier label ("t1" / "t2") based on its league. The
  # player-dummy block becomes player * tier instead of just player.
  if (isTRUE(tier_interaction)) {
    if (!has_league) {
      cli::cli_warn("tier_interaction=TRUE but no `league` column -- disabling")
      tier_interaction <- FALSE
    } else {
      dt[, tier := .epr_league_tier(.SD[[league_col]])]
    }
  }

  # ---- Sparse design matrix: [players | league-seasons | opp_def] ----
  t0 <- Sys.time()
  if (isTRUE(tier_interaction)) {
    # Player * tier interaction. Only build columns for (player, tier)
    # combinations that actually appear, so players with no tier-1 games
    # don't get a phantom-anchored tier-1 estimate.
    pt_levels <- unique(dt[, .(player_id, tier)])
    data.table::setorder(pt_levels, player_id, tier)
    pt_levels[, pt_key := paste0(player_id, "__", tier)]
    pt_levels[, j_idx := seq_len(.N)]
    n_pt <- nrow(pt_levels)
    dt[, pt_key := paste0(player_id, "__", tier)]
    dt[, pt_j := pt_levels$j_idx[match(pt_key, pt_levels$pt_key)]]
    X_p <- Matrix::sparseMatrix(i = seq_len(n_obs), j = dt$pt_j, x = 1,
                                  dims = c(n_obs, n_pt),
                                  dimnames = list(NULL, pt_levels$pt_key))
    n_player_cols <- n_pt
    t_log(sprintf("tier interaction: %d (player, tier) coefs (vs %d players alone)",
                  n_pt, n_players))
  } else {
    p_idx <- match(dt$player_id, players)
    X_p <- Matrix::sparseMatrix(i = seq_len(n_obs), j = p_idx, x = 1,
                                  dims = c(n_obs, n_players),
                                  dimnames = list(NULL, players))
    n_player_cols <- n_players
  }
  X_list <- list(X_p)
  pf <- rep(1, n_player_cols)        # players penalized (shrinkage)

  # Fixed-effects block.
  # Without league_offsets: per-(league, season) FE absorbs each league-season's
  #   raw EPV baseline; beta_player is "above league-season mean".
  # With league_offsets:    we've already shifted y to a UCL-equivalent scale,
  #   so per-league FE would re-absorb the shift and cancel it. We therefore
  #   replace it with a season-only FE (captures annual EPV-rate drift across
  #   all leagues but does NOT re-absorb cross-league differences). The result
  #   is beta_player on a single, globally comparable UCL-equivalent scale.
  if (has_league && is.null(league_offsets)) {
    ls_keys <- sort(unique(paste0(dt[[league_col]], "_", dt$season_end_year)))
    ls_idx  <- match(paste0(dt[[league_col]], "_", dt$season_end_year), ls_keys)
    X_ls <- Matrix::sparseMatrix(i = seq_len(n_obs), j = ls_idx, x = 1,
                                  dims = c(n_obs, length(ls_keys)),
                                  dimnames = list(NULL, paste0("ls_", ls_keys)))
    X_list <- c(X_list, list(X_ls))
    pf <- c(pf, rep(0, length(ls_keys)))   # league-season FE unpenalized
  } else if (!is.null(league_offsets)) {
    s_keys <- sort(unique(dt$season_end_year))
    s_idx  <- match(dt$season_end_year, s_keys)
    X_s <- Matrix::sparseMatrix(i = seq_len(n_obs), j = s_idx, x = 1,
                                 dims = c(n_obs, length(s_keys)),
                                 dimnames = list(NULL, paste0("s_", s_keys)))
    X_list <- c(X_list, list(X_s))
    pf <- c(pf, rep(0, length(s_keys)))    # season-only FE unpenalized
    ls_keys <- as.character(s_keys)        # for downstream coef-extraction count
    if (isTRUE(verbose)) t_log(sprintf("offsets supplied: using season-only FE (%d seasons)",
                                          length(s_keys)))
  } else {
    ls_keys <- character(0)
  }

  if (has_opp) {
    X_opp <- Matrix::Matrix(dt$opp_def_rating, ncol = 1, sparse = TRUE,
                              dimnames = list(NULL, "opp_def_rating"))
    X_list <- c(X_list, list(X_opp))
    pf <- c(pf, 0)                          # opponent control unpenalized
  }
  if (has_opp_elo) {
    X_oe <- Matrix::Matrix(dt$opp_elo_n, ncol = 1, sparse = TRUE,
                             dimnames = list(NULL, "opp_elo_n"))
    X_list <- c(X_list, list(X_oe))
    pf <- c(pf, 0)                          # opponent-elo control unpenalized
  }

  # Optional man-advantage exposure controls (share_up / share_dn or man_adv_share)
  man_adv_cols <- character(0)
  if (isTRUE(control_man_adv)) {
    if (all(c("share_up", "share_dn") %in% names(dt))) {
      man_adv_cols <- c("share_up", "share_dn")
    } else if ("man_adv_share" %in% names(dt)) {
      man_adv_cols <- "man_adv_share"
    }
    if (length(man_adv_cols) > 0L) {
      ma_mat <- vapply(man_adv_cols, function(col) {
        v <- as.numeric(dt[[col]])
        v[!is.finite(v)] <- 0
        v
      }, numeric(n_obs))
      if (is.null(dim(ma_mat))) ma_mat <- matrix(ma_mat, ncol = 1L)
      colnames(ma_mat) <- man_adv_cols
      X_ma <- Matrix::Matrix(ma_mat, sparse = TRUE)
      X_list <- c(X_list, list(X_ma))
      pf <- c(pf, rep(0, length(man_adv_cols)))  # man-adv exposure unpenalized
      t_log(sprintf("man-advantage controls added: %s", paste(man_adv_cols, collapse = ", ")))
    }
  }
  X <- do.call(cbind, X_list)

  # ---- Optional Bayesian prior via "phantom" zero-y rows ----
  # One phantom row per player-coef column. With tier interaction enabled,
  # this is one phantom row per (player, tier) combination that actually
  # appears in the data -- so players without tier-1 data don't get a
  # phantom-anchored tier-1 estimate.
  if (prior_strength > 0) {
    X_prior <- Matrix::sparseMatrix(i = seq_len(n_player_cols), j = seq_len(n_player_cols),
                                      x = 1,
                                      dims = c(n_player_cols, ncol(X)))
    X_full <- rbind(X, X_prior)
    y_off_full <- c(dt$y_off, rep(0, n_player_cols))
    y_def_full <- c(dt$y_def, rep(0, n_player_cols))
    w_full     <- c(dt$w,     rep(prior_strength, n_player_cols))
  } else {
    X_full <- X
    y_off_full <- dt$y_off
    y_def_full <- dt$y_def
    w_full     <- dt$w
  }
  t_log(sprintf("design matrix %dx%d sparse (%.1f MB), nnz=%d, fit prep in %.1fs",
                nrow(X_full), ncol(X_full),
                as.numeric(utils::object.size(X_full))/1e6,
                length(X_full@x),
                as.numeric(Sys.time() - t0, units = "secs")))

  # ---- Fit ----
  # Use a small explicit lambda -- just enough to make the design matrix
  # numerically stable. The phantom-row prior (prior_strength) does the
  # actual Bayesian shrinkage. Stacking heavy ridge on top of that double-
  # shrinks and compresses beta_player ~10x below the raw EPV-p90 scale that
  # users (and the inthegame blog) expect.
  if (is.null(lambda)) lambda <- 1e-4
  t0 <- Sys.time()
  fit_off <- glmnet::glmnet(X_full, y_off_full, weights = w_full,
                              alpha = alpha, penalty.factor = pf,
                              standardize = FALSE, lambda = lambda,
                              intercept = TRUE)
  fit_def <- glmnet::glmnet(X_full, y_def_full, weights = w_full,
                              alpha = alpha, penalty.factor = pf,
                              standardize = FALSE, lambda = lambda,
                              intercept = TRUE)
  beta_off <- as.numeric(coef(fit_off, s = lambda))
  beta_def <- as.numeric(coef(fit_def, s = lambda))
  t_log(sprintf("glmnet fits (2x) at lambda=%.4f in %.1fs",
                lambda, as.numeric(Sys.time() - t0, units = "secs")))

  # Player betas = positions 2..(n_player_cols+1) (after intercept)
  player_beta_off <- beta_off[2:(n_player_cols + 1L)]
  player_beta_def <- beta_def[2:(n_player_cols + 1L)]

  # Extract unpenalized man-advantage covariate estimates (if included)
  man_adv_coefs <- NULL
  if (length(man_adv_cols) > 0L) {
    ma_pos <- seq.int(length(beta_off) - length(man_adv_cols) + 1L, length(beta_off))
    man_adv_coefs <- list(
      off = stats::setNames(beta_off[ma_pos], man_adv_cols),
      def = stats::setNames(beta_def[ma_pos], man_adv_cols)
    )
  }

  # Resolve player_name -> first occurrence
  name_lookup <- dt[, .(player_name = player_name[1]), by = player_id]

  if (isTRUE(tier_interaction)) {
    # ---- Tier-stratified output ----
    # Compute per-(player, tier) decay-weighted games + minutes
    wt_pt <- dt[, .(wt_games_tier = sum(w, na.rm = TRUE),
                     n_games_tier  = .N),
                  by = .(player_id, tier)]

    pt_out <- data.table::data.table(
      player_id     = pt_levels$player_id,
      tier          = pt_levels$tier,
      epr_offensive = player_beta_off,
      epr_defensive = player_beta_def
    )
    pt_out[, epr := epr_offensive + epr_defensive]
    pt_out <- merge(pt_out, wt_pt, by = c("player_id","tier"), all.x = TRUE)

    # Cast to one row per player with tier columns
    out_wide <- data.table::dcast(
      pt_out, player_id ~ tier,
      value.var = c("epr","epr_offensive","epr_defensive",
                     "wt_games_tier","n_games_tier"),
      fill = NA
    )
    # Ensure both tier columns exist even if data only has one tier
    for (suf in c("_t1","_t2")) {
      for (m in c("epr","epr_offensive","epr_defensive",
                   "wt_games_tier","n_games_tier")) {
        col <- paste0(m, suf)
        if (!col %in% names(out_wide)) out_wide[, (col) := NA_real_]
      }
    }
    # Combined EPR weighted by tier playing time (NA if tier missing)
    out_wide[, epr := {
      w1 <- ifelse(is.na(wt_games_tier_t1), 0, wt_games_tier_t1)
      w2 <- ifelse(is.na(wt_games_tier_t2), 0, wt_games_tier_t2)
      e1 <- ifelse(is.na(epr_t1), 0, epr_t1)
      e2 <- ifelse(is.na(epr_t2), 0, epr_t2)
      ifelse(w1 + w2 > 0, (e1 * w1 + e2 * w2) / (w1 + w2), NA_real_)
    }]
    out_wide[, epr_offensive := {
      w1 <- ifelse(is.na(wt_games_tier_t1), 0, wt_games_tier_t1)
      w2 <- ifelse(is.na(wt_games_tier_t2), 0, wt_games_tier_t2)
      e1 <- ifelse(is.na(epr_offensive_t1), 0, epr_offensive_t1)
      e2 <- ifelse(is.na(epr_offensive_t2), 0, epr_offensive_t2)
      ifelse(w1 + w2 > 0, (e1 * w1 + e2 * w2) / (w1 + w2), NA_real_)
    }]
    out_wide[, epr_defensive := {
      w1 <- ifelse(is.na(wt_games_tier_t1), 0, wt_games_tier_t1)
      w2 <- ifelse(is.na(wt_games_tier_t2), 0, wt_games_tier_t2)
      e1 <- ifelse(is.na(epr_defensive_t1), 0, epr_defensive_t1)
      e2 <- ifelse(is.na(epr_defensive_t2), 0, epr_defensive_t2)
      ifelse(w1 + w2 > 0, (e1 * w1 + e2 * w2) / (w1 + w2), NA_real_)
    }]
    # Total games
    out_wide[, wt_games := rowSums(out_wide[, .(wt_games_tier_t1, wt_games_tier_t2)],
                                     na.rm = TRUE)]
    out_wide[, n_games  := rowSums(out_wide[, .(n_games_tier_t1, n_games_tier_t2)],
                                     na.rm = TRUE)]

    out_wide <- merge(out_wide, name_lookup, by = "player_id", all.x = TRUE)
    data.table::setorder(out_wide, -epr)
    res_final <- out_wide[, .(player_id, player_name,
                  epr, epr_offensive, epr_defensive,
                  epr_t1, epr_offensive_t1, epr_defensive_t1, wt_games_tier_t1, n_games_tier_t1,
                  epr_t2, epr_offensive_t2, epr_defensive_t2, wt_games_tier_t2, n_games_tier_t2,
                  n_games, wt_games)]
    if (!is.null(man_adv_coefs)) attr(res_final, "man_adv_coefs") <- man_adv_coefs
    res_final
  } else {
    # ---- Legacy single-beta output ----
    wt_by_player <- dt[, .(wt_games = sum(w, na.rm = TRUE),
                            n_games  = .N),
                         by = player_id]
    out <- data.table::data.table(
      player_id     = players,
      epr_offensive = player_beta_off,
      epr_defensive = player_beta_def
    )
    out[, epr := epr_offensive + epr_defensive]
    out <- merge(out, name_lookup, by = "player_id", all.x = TRUE)
    out <- merge(out, wt_by_player, by = "player_id", all.x = TRUE)
    data.table::setorder(out, -epr)
    res_final <- out[, .(player_id, player_name, epr, epr_offensive, epr_defensive,
             n_games, wt_games)]
    if (!is.null(man_adv_coefs)) attr(res_final, "man_adv_coefs") <- man_adv_coefs
    res_final
  }
}


#' Compute Per-Player Match Man-Advantage Exposure Shares
#'
#' Calculates the exact fraction of each player's match minutes played with a
#' man advantage (\code{share_up}, e.g., 11v10) and man disadvantage
#' (\code{share_dn}, e.g., 10v11) from per-player match intervals and clean
#' on-pitch red-card times. Output columns join directly onto
#' \code{player_game_epv} for \code{\link{calculate_epr_regression}(...,
#' control_man_adv = TRUE)}.
#'
#' @param game_logs Data frame or data.table with \code{match_id},
#'   \code{player_id}, \code{team_id}, and either \code{on_minute} +
#'   \code{off_minute} or \code{minutes_played} (in which case starters are
#'   approximated as \code{[0, minutes_played]}).
#' @param red_cards Data frame or data.table of clean on-pitch red cards with
#'   \code{match_id}, \code{team_id} (the dismissed player's team), and
#'   \code{red_minute} (or \code{minute}). Multiple dismissals in the same match
#'   (including 10v10 reversals and 11v9) are handled exactly by interval
#'   integration. May be \code{NULL} when \code{man_intervals} is supplied.
#' @param default_match_end Fallback match end minute when \code{off_minute} is
#'   not provided (default \code{90}).
#' @param man_intervals Optional interval table from
#'   \code{\link{extract_man_count_intervals}} (with \code{match_id},
#'   \code{team_id}, \code{start_time_seconds}, \code{end_time_seconds}, and
#'   optionally \code{player_id}). When supplied, integrates exact
#'   piecewise-constant exposure across permanent red cards, \code{type_id == 20}
#'   retirements, and finite-duration \code{type_id == 90 -> 91} treatment
#'   spells with per-player deduplication.
#'
#' @return A data.table with columns \code{match_id}, \code{player_id},
#'   \code{mins_up}, \code{mins_dn}, \code{share_up}, \code{share_dn}, and
#'   \code{man_adv_share} (\code{share_up - share_dn}).
#' @family epr
#' @export
compute_player_man_adv_share <- function(game_logs,
                                         red_cards = NULL,
                                         default_match_end = 90,
                                         man_intervals = NULL) {
  gl <- data.table::as.data.table(game_logs)
  req_gl <- c("match_id", "player_id", "team_id")
  miss_gl <- setdiff(req_gl, names(gl))
  if (length(miss_gl) > 0L) {
    cli::cli_abort("compute_player_man_adv_share: game_logs missing {.field {miss_gl}}")
  }

  out <- gl[, .(
    match_id = as.character(match_id),
    player_id = as.character(player_id),
    team_id = as.character(team_id)
  )]
  if (all(c("on_minute", "off_minute") %in% names(gl))) {
    out[, `:=`(
      .on  = as.numeric(gl$on_minute),
      .off = as.numeric(gl$off_minute)
    )]
  } else {
    min_col <- intersect(c("minutes_played", "minutes", "total_minutes"), names(gl))[1L]
    if (is.na(min_col)) {
      cli::cli_abort("compute_player_man_adv_share: game_logs needs on_minute/off_minute or minutes_played")
    }
    m_val <- pmax(as.numeric(gl[[min_col]]), 0)
    out[, `:=`(.on = 0, .off = pmin(m_val, default_match_end))]
  }
  out[!is.finite(.on), .on := 0]
  out[!is.finite(.off), .off := default_match_end]
  out[, .dur := pmax(.off - .on, 0)]
  out[, `:=`(mins_up = 0, mins_dn = 0)]

  if (!is.null(man_intervals) && nrow(man_intervals) > 0L) {
    iv <- data.table::as.data.table(man_intervals)
    req_iv <- c("match_id", "team_id", "start_time_seconds", "end_time_seconds")
    miss_iv <- setdiff(req_iv, names(iv))
    if (length(miss_iv) > 0L) {
      cli::cli_abort("compute_player_man_adv_share: man_intervals missing {.field {miss_iv}}")
    }
    iv_clean <- iv[!is.na(match_id) & !is.na(team_id) & is.finite(as.numeric(start_time_seconds)),
                   .(match_id = as.character(match_id),
                     iv_team  = as.character(team_id),
                     iv_pid   = if ("player_id" %in% names(iv)) as.character(player_id) else NA_character_,
                     s_min    = as.numeric(start_time_seconds) / 60,
                     e_min    = as.numeric(end_time_seconds) / 60)]
    iv_matches <- unique(iv_clean$match_id)
    idx_iv_rows <- which(out$match_id %chin% iv_matches & out$.dur > 0)

    if (length(idx_iv_rows) > 0L) {
      iv_split <- split(iv_clean, iv_clean$match_id)
      row_split <- split(idx_iv_rows, out$match_id[idx_iv_rows])

      for (mid in names(row_split)) {
        iv_m <- iv_split[[mid]]
        if (is.null(iv_m) || nrow(iv_m) == 0L) next
        rows_m <- row_split[[mid]]

        max_off <- max(out$.off[rows_m], default_match_end, na.rm = TRUE)
        s_vec <- pmax(0, pmin(iv_m$s_min, max_off))
        e_vec <- ifelse(is.finite(iv_m$e_min), pmax(s_vec, pmin(iv_m$e_min, max_off)), max_off)
        keep_iv <- e_vec > s_vec + 1e-9
        if (!any(keep_iv)) next
        s_vec <- s_vec[keep_iv]
        e_vec <- e_vec[keep_iv]
        iv_t  <- iv_m$iv_team[keep_iv]
        iv_p  <- iv_m$iv_pid[keep_iv]
        iv_pk <- ifelse(!is.na(iv_p) & nzchar(iv_p),
                        paste0(iv_t, "|", iv_p),
                        paste0(iv_t, "|#", seq_along(iv_t)))

        cuts <- sort(unique(c(0, s_vec, e_vec, max_off)))
        if (length(cuts) < 2L) next

        n_int <- length(cuts) - 1L
        int_s <- cuts[seq_len(n_int)]
        int_e <- cuts[seq_len(n_int) + 1L]
        int_mid <- 0.5 * (int_s + int_e)

        p_on  <- out$.on[rows_m]
        p_off <- out$.off[rows_m]
        p_tm  <- out$team_id[rows_m]

        m_up <- numeric(length(rows_m))
        m_dn <- numeric(length(rows_m))

        for (k in seq_len(n_int)) {
          active <- which(s_vec <= int_mid[k] & e_vec >= int_mid[k])
          if (length(active) == 0L) next
          ov <- pmax(0, pmin(p_off, int_e[k]) - pmax(p_on, int_s[k]))
          if (!any(ov > 0)) next
          u_keep <- !duplicated(iv_pk[active])
          act_teams <- iv_t[active[u_keep]]
          n_tot <- length(act_teams)
          own_r <- vapply(p_tm, function(tm) sum(act_teams == tm), integer(1L))
          opp_r <- n_tot - own_r
          diff_r <- opp_r - own_r
          m_up <- m_up + ifelse(diff_r > 0L, ov, 0)
          m_dn <- m_dn + ifelse(diff_r < 0L, ov, 0)
        }
        out$mins_up[rows_m] <- m_up
        out$mins_dn[rows_m] <- m_dn
      }
    }
  } else if (!is.null(red_cards) && nrow(red_cards) > 0L) {
    rc <- data.table::as.data.table(red_cards)
    min_rc <- intersect(c("red_minute", "minute"), names(rc))[1L]
    if (!all(c("match_id", "team_id") %in% names(rc)) || is.na(min_rc)) {
      cli::cli_abort("compute_player_man_adv_share: red_cards needs match_id, team_id, and red_minute (or minute)")
    }
    rc_clean <- rc[!is.na(match_id) & !is.na(team_id) & is.finite(as.numeric(get(min_rc))),
                   .(match_id = as.character(match_id),
                     rc_team  = as.character(team_id),
                     rc_min   = as.numeric(get(min_rc)))]
    rc_matches <- unique(rc_clean$match_id)
    idx_rc_rows <- which(out$match_id %chin% rc_matches & out$.dur > 0)

    if (length(idx_rc_rows) > 0L) {
      # Group red cards by match_id for exact piecewise-constant integration
      rc_split <- split(rc_clean, rc_clean$match_id)
      row_split <- split(idx_rc_rows, out$match_id[idx_rc_rows])

      for (mid in names(row_split)) {
        r_m <- rc_split[[mid]]
        if (is.null(r_m) || nrow(r_m) == 0L) next
        rows_m <- row_split[[mid]]

        max_off <- max(out$.off[rows_m], default_match_end, na.rm = TRUE)
        cuts <- sort(unique(c(0, r_m$rc_min[r_m$rc_min >= 0 & r_m$rc_min < max_off], max_off)))
        if (length(cuts) < 2L) next

        # Precompute red-card counts per team on each interval [cuts[k], cuts[k+1]]
        n_int <- length(cuts) - 1L
        int_s <- cuts[seq_len(n_int)]
        int_e <- cuts[seq_len(n_int) + 1L]

        # Count dismissals strictly at or before int_s[k] for each team
        rc_t <- r_m$rc_team
        rc_m <- r_m$rc_min
        p_on  <- out$.on[rows_m]
        p_off <- out$.off[rows_m]
        p_tm  <- out$team_id[rows_m]

        m_up <- numeric(length(rows_m))
        m_dn <- numeric(length(rows_m))

        for (k in seq_len(n_int)) {
          active <- which(rc_m <= int_s[k] + 1e-9)
          if (length(active) == 0L) next
          ov <- pmax(0, pmin(p_off, int_e[k]) - pmax(p_on, int_s[k]))
          if (!any(ov > 0)) next
          act_teams <- rc_t[active]
          n_tot <- length(act_teams)
          # For each player in rows_m, own_reds vs opp_reds
          own_r <- vapply(p_tm, function(tm) sum(act_teams == tm), integer(1L))
          opp_r <- n_tot - own_r
          diff_r <- opp_r - own_r
          m_up <- m_up + ifelse(diff_r > 0L, ov, 0)
          m_dn <- m_dn + ifelse(diff_r < 0L, ov, 0)
        }
        out$mins_up[rows_m] <- m_up
        out$mins_dn[rows_m] <- m_dn
      }
    }
  }

  out[, `:=`(
    share_up = data.table::fifelse(.dur > 0, pmin(mins_up / .dur, 1), 0),
    share_dn = data.table::fifelse(.dur > 0, pmin(mins_dn / .dur, 1), 0)
  )]
  out[, man_adv_share := share_up - share_dn]
  out[, .(match_id, player_id, mins_up, mins_dn, share_up, share_dn, man_adv_share)]
}


#' Build EPR from centered net goals
#'
#' Convenience entry point for the \code{net_goals}-based EPR path. Filters to
#' matches strictly before \code{ref_date}, position-centres \code{ng_offensive}
#' and \code{ng_defensive} via \code{\link{ng_adjust_for_rating}} (using each
#' player's modal non-Substitute position computed strictly before
#' \code{ref_date}), and fits \code{\link{calculate_epr_regression}} with an
#' exponential time-weight whose true half-life is \code{half_life} days
#' (\code{decay = half_life / log(2)}).
#'
#' Unlike legacy EPV credit (where \code{epr_defensive} and goalkeeper EPR were
#' inverted), centered conserving \code{net_goals} gives positive-slope
#' defensive and goalkeeper ratings.
#'
#' @param game_logs Per-game logs containing \code{player_id}, \code{match_id},
#'   \code{match_date}, \code{minutes_played} (or \code{total_minutes}),
#'   \code{ng_offensive}, \code{ng_defensive}, and ideally \code{position},
#'   \code{league}, \code{season}, and \code{opp_def_rating}.
#' @param ref_date Snapshot date (only matches strictly before this are used).
#' @param half_life True exponential half-life in days (default 600 days,
#'   corresponding to \code{decay = 600 / log(2) = 865.6} days in
#'   \code{exp(-days / decay)}). Empirically outperformed 300 days on Big-5 OOS.
#' @param prior_strength Equivalent-games ridge prior (default 5).
#' @param league_offsets Cross-league calibration offsets:
#'   \itemize{
#'     \item \code{NULL} (default): no cross-league shift (within-league-season
#'       FE only).
#'     \item \code{"psr"}: compute PSR-anchored league offsets strictly before
#'       \code{ref_date} via \code{\link{compute_psr_league_offsets}} (using
#'       \code{psv} on \code{game_logs}, avoiding noisy raw net-goals bridge
#'       estimates) and end-add each player's decay-weighted league offset
#'       after fitting the ridge regression with league-season FE intact.
#'     \item A data.frame / data.table with columns \code{league} and either
#'       \code{offset_off} + \code{offset_def} or a single \code{offset} column
#'       (split 50/50 across offence and defence), end-added by each player's
#'       decay-weighted league exposure strictly before \code{ref_date}.
#'   }
#' @param dob Optional DOB lookup (named \code{Date} vector keyed by
#'   \code{player_id}, or data.frame with \code{player_id} and \code{dob}) used
#'   when \code{apply_age = TRUE}.
#' @param apply_age Logical; if \code{TRUE}, applies the OOS-validated additive
#'   longitudinal concave age-curve delta (\code{\link{apply_concave_age_delta}})
#'   using Unbiased EMA-Lag (\code{age_mode = "ema_lag"}, default) or gap-only
#'   (\code{age_mode = "gap"}). Default \code{FALSE} for backwards compatibility.
#' @param age_mode Character; \code{"ema_lag"} (default) or \code{"gap"}.
#' @param verbose Print step timings (default \code{FALSE}).
#' @param ... Additional arguments passed to
#'   \code{\link{calculate_epr_regression}}.
#'
#' @return A data.table with \code{player_id}, \code{player_name}, \code{epr},
#'   \code{epr_offensive}, \code{epr_defensive}, \code{n_games},
#'   \code{wt_games} (and \code{epr_league_offset} when \code{league_offsets}
#'   is supplied).
#' @family epr
#' @export
build_epr_from_net_goals <- function(game_logs,
                                     ref_date = NULL,
                                     half_life = 600,
                                     prior_strength = 5,
                                     league_offsets = NULL,
                                     dob = NULL,
                                     apply_age = FALSE,
                                     age_mode = c("ema_lag", "gap"),
                                     verbose = FALSE,
                                     ...) {
  age_mode <- match.arg(age_mode)
  if (!is.numeric(half_life) || length(half_life) != 1L || !is.finite(half_life) || half_life <= 0) {
    cli::cli_abort("{.arg half_life} must be one positive number in days.")
  }
  decay <- half_life / log(2)

  # Keep league-season FE intact inside the ridge regression so players shrink
  # toward their own league prior, then end-add external/PSR-anchored league
  # offsets weighted by each player's decay-weighted league exposure < ref_date.
  res <- calculate_epr_regression(
    player_game_epv = game_logs,
    ref_date = ref_date,
    decay = decay,
    prior_strength = prior_strength,
    league_offsets = NULL,
    use_net_goals = TRUE,
    verbose = verbose,
    ...
  )
  if (nrow(res) == 0L) return(res)

  apply_epr_age <- function(r_dt) {
    if (!isTRUE(apply_age) || nrow(r_dt) == 0L) return(r_dt)
    gl_a <- data.table::as.data.table(game_logs)
    if (!inherits(gl_a$match_date, "Date")) gl_a[, match_date := as.Date(match_date)]
    rd_a <- if (is.null(ref_date)) max(gl_a$match_date, na.rm = TRUE) else as.Date(ref_date)
    gl_a <- gl_a[!is.na(match_date) & match_date < rd_a]
    if (nrow(gl_a) == 0L) return(r_dt)
    dob_a <- dob
    if (is.null(dob_a) && any(c("dob", "date_of_birth") %in% names(gl_a))) {
      dob_c <- intersect(c("dob", "date_of_birth"), names(gl_a))[1L]
      dob_a <- gl_a[!is.na(get(dob_c)), .(dob = get(dob_c)[1L]), by = player_id]
    }
    last_dt <- gl_a[, .(last_match_date = max(match_date)), by = player_id]
    last_v <- stats::setNames(last_dt$last_match_date, as.character(last_dt$player_id))
    mu_ema <- if (identical(age_mode, "ema_lag")) {
      compute_player_mu_age_ema(
        gl_a, dob = dob_a, reference_date = rd_a,
        decay_days = decay, strict_before = TRUE
      )
    } else {
      NULL
    }
    r_adj <- apply_concave_age_delta(
      r_dt, dob = dob_a, last_dates = last_v, reference_date = rd_a,
      mu_age_ema = mu_ema
    )
    data.table::setorder(r_adj, -epr)
    r_adj[]
  }

  if (is.null(league_offsets)) return(apply_epr_age(res))

  gl <- data.table::as.data.table(game_logs)
  if (!"minutes_played" %in% names(gl) && "total_minutes" %in% names(gl)) {
    gl[, minutes_played := total_minutes]
  }
  if (!inherits(gl$match_date, "Date")) gl[, match_date := as.Date(match_date)]
  rd <- if (is.null(ref_date)) max(gl$match_date, na.rm = TRUE) else as.Date(ref_date)
  gl <- gl[match_date < rd]
  lg_col <- intersect(c("league", "competition"), names(gl))[1]
  if (is.na(lg_col) || nrow(gl) == 0L) {
    cli::cli_warn("build_epr_from_net_goals: no league column for league_offsets; returning unshifted EPR.")
    res[, epr_league_offset := 0]
    return(res[])
  }

  # Resolve offset table: "psr" -> causal PSR league network (< ref_date);
  # data.frame -> external offsets (PSR, RAPM, or explicit off/def table).
  off_dt <- if (is.character(league_offsets) && length(league_offsets) == 1L) {
    mode <- tolower(league_offsets)
    if (!identical(mode, "psr")) {
      cli::cli_abort("{.arg league_offsets} character mode must be {.val psr}, not {.val {league_offsets}}.")
    }
    if (!"psv" %in% names(gl) || all(is.na(gl$psv))) {
      cli::cli_abort("league_offsets = 'psr' requires a non-NA {.field psv} column in {.arg game_logs} (or pass a precomputed offset table).")
    }
    psr_in <- data.table::copy(gl)
    if (!"league" %in% names(psr_in)) psr_in[, league := psr_in[[lg_col]]]
    compute_psr_league_offsets(psr_in, verbose = verbose)
  } else if (is.data.frame(league_offsets)) {
    data.table::as.data.table(league_offsets)
  } else {
    cli::cli_abort("{.arg league_offsets} must be NULL, {.val psr}, or a data.frame of league offsets.")
  }

  if (!"league" %in% names(off_dt)) {
    cli::cli_abort("league_offsets must contain a {.field league} column.")
  }
  if (all(c("offset_off", "offset_def") %in% names(off_dt))) {
    off_map <- off_dt[, .(league = as.character(league),
                          offset_off = as.numeric(offset_off),
                          offset_def = as.numeric(offset_def))]
  } else if ("offset" %in% names(off_dt)) {
    off_map <- off_dt[, .(league = as.character(league),
                          offset_off = 0.5 * as.numeric(offset),
                          offset_def = 0.5 * as.numeric(offset))]
  } else {
    cli::cli_abort("league_offsets must have columns {.field offset} or {.field offset_off}/{.field offset_def}.")
  }

  # Match both 3-letter codes (ENG, ESP, ...) and Opta competition names (EPL, La_Liga, ...).
  gl_lg <- as.character(gl[[lg_col]])
  gl_comp <- vapply(unique(gl_lg[!is.na(gl_lg)]), function(L) {
    tryCatch(to_opta_league(L), error = function(e) L)
  }, character(1))
  alias_rows <- data.table::data.table(raw = names(gl_comp), comp = unname(gl_comp))
  off_direct <- off_map[, .(raw = league, offset_off, offset_def)]
  off_via_comp <- merge(alias_rows, off_map, by.x = "comp", by.y = "league")[, .(raw, offset_off, offset_def)]
  off_full <- unique(data.table::rbindlist(list(off_direct, off_via_comp)), by = "raw")

  # Decay-weighted league offset per player strictly before ref_date
  gl[, .w_epr := exp(-as.numeric(rd - match_date) / decay) * pmax(as.numeric(minutes_played), 1) / 90]
  gl[, .lg_raw := gl_lg]
  gl <- merge(gl, off_full, by.x = ".lg_raw", by.y = "raw", all.x = TRUE, sort = FALSE)
  gl[is.na(offset_off), offset_off := 0]
  gl[is.na(offset_def), offset_def := 0]
  p_off <- gl[, .(
    .poff = sum(.w_epr * offset_off, na.rm = TRUE) / pmax(sum(.w_epr, na.rm = TRUE), 1e-12),
    .pdef = sum(.w_epr * offset_def, na.rm = TRUE) / pmax(sum(.w_epr, na.rm = TRUE), 1e-12)
  ), by = player_id]

  res <- merge(res, p_off, by = "player_id", all.x = TRUE, sort = FALSE)
  res[is.na(.poff), .poff := 0]
  res[is.na(.pdef), .pdef := 0]
  res[, epr_offensive := epr_offensive + .poff]
  res[, epr_defensive := epr_defensive + .pdef]
  res[, epr := epr_offensive + epr_defensive]
  res[, epr_league_offset := .poff + .pdef]
  res[, c(".poff", ".pdef") := NULL]
  res <- apply_epr_age(res)
  data.table::setorder(res, -epr)
  res[]
}


#' Apply cross-league EPV offsets to an EPR table (end-add, PSR-consistent)
#'
#' Adds the per-league network offset to each row's \code{epr_offensive} /
#' \code{epr_defensive} (and recomputes \code{epr = epr_offensive +
#' epr_defensive}), placing league-season-centred EPR on a single Big-5-equivalent
#' scale. This is the EPR analogue of \code{\link{apply_psr_league_offsets}}:
#' run \code{\link{calculate_epr_regression}} with the league-season FE kept and
#' \code{league_offsets = NULL} (so \eqn{\beta_{player}} is "above league-season
#' mean"), then add the offset HERE.
#'
#' Why end-add rather than shifting \eqn{y} inside the regression: the offset is
#' a league-LEVEL quantity (estimated from the whole co-occurrence network), so it
#' should be applied at full strength, not discounted by each player's ridge
#' shrinkage. Shifting \eqn{y} and shrinking \eqn{\beta} toward 0 pulls low-sample
#' weak-league players back toward the GLOBAL mean — the opposite of the intent.
#' Keeping the FE then end-adding shrinks each player toward their own LEAGUE
#' prior, which is the correct behaviour (and matches PSR + unlocks the additive
#' fast-path for offset-only changes).
#'
#' @param epr_dt A data.table/data.frame with a \code{league} column and
#'   \code{epr_offensive}/\code{epr_defensive} (and optionally \code{epr}).
#' @param offsets Offset table with columns \code{league}, \code{offset_off},
#'   \code{offset_def} (e.g. from \code{build_league_network()} on offensive and
#'   defensive EPV).
#' @param verbose Report how many rows were adjusted. Default FALSE.
#'
#' @return \code{epr_dt} (as data.table) with \code{epr_offensive}/
#'   \code{epr_defensive}/\code{epr} shifted, plus an \code{epr_league_offset}
#'   column recording the applied total. Rows whose league has no offset are
#'   unchanged (offset 0).
#'
#' @seealso \code{\link{apply_psr_league_offsets}}, \code{\link{build_league_network}}
#' @family league offsets
#' @export
apply_epr_league_offsets <- function(epr_dt, offsets, verbose = FALSE) {
  dt <- data.table::as.data.table(epr_dt)
  if (!"league" %in% names(dt) && "competition" %in% names(dt)) {
    dt[, league := competition]
  }
  if (!"league" %in% names(dt)) {
    cli::cli_warn("apply_epr_league_offsets: no {.field league} column; returning unchanged.")
    dt[, epr_league_offset := 0]
    return(dt[])
  }
  off <- data.table::as.data.table(offsets)
  if (!"league" %in% names(off)) {
    cli::cli_abort("offsets missing required column: {.field league}")
  }
  if (all(c("offset_off", "offset_def") %in% names(off))) {
    off <- off[, .(league, .ooff = as.numeric(offset_off), .odef = as.numeric(offset_def))]
  } else if ("offset" %in% names(off)) {
    off <- off[, .(league, .ooff = 0.5 * as.numeric(offset), .odef = 0.5 * as.numeric(offset))]
  } else {
    cli::cli_abort("offsets missing required columns: {.field offset_off}/{.field offset_def} (or {.field offset})")
  }
  dt <- merge(dt, off, by = "league", all.x = TRUE, sort = FALSE)
  dt[is.na(.ooff), .ooff := 0]
  dt[is.na(.odef), .odef := 0]
  if ("epr_offensive" %in% names(dt)) dt[, epr_offensive := epr_offensive + .ooff]
  if ("epr_defensive" %in% names(dt)) dt[, epr_defensive := epr_defensive + .odef]
  if (all(c("epr_offensive", "epr_defensive") %in% names(dt))) {
    dt[, epr := epr_offensive + epr_defensive]   # preserve epr = off + def
  } else if ("epr" %in% names(dt)) {
    dt[, epr := epr + .ooff + .odef]
  }
  dt[, epr_league_offset := .ooff + .odef]
  dt[, c(".ooff", ".odef") := NULL]
  if (isTRUE(verbose)) {
    n_adj <- dt[epr_league_offset != 0, .N]
    cli::cli_inform("Applied EPR league offsets to {n_adj} of {nrow(dt)} rows.")
  }
  dt[]
}


#' Optimise EPR decay via hold-out prediction MSE
#'
#' Grid-search the decay parameter for \code{calculate_epr_regression()} by
#' fitting on history before a hold-out window and measuring weighted MSE
#' on next-game per-90 EPV in that window.
#'
#' @param player_game_epv As in calculate_epr_regression.
#' @param ref_date Snapshot date (the "today" of the test).
#' @param holdout_days Width of the hold-out window in days back from ref_date.
#' @param decay_grid Numeric vector of decay values (days) to evaluate.
#' @param verbose If TRUE (default), print per-candidate timing + score.
#' @param ... Passed to calculate_epr_regression (e.g., alpha, prior_strength).
#' @return A data.table with one row per decay candidate plus the chosen decay.
#' @keywords internal
optimize_epr_decay <- function(player_game_epv,
                                ref_date,
                                holdout_days = 60L,
                                decay_grid = c(200, 300, 400, 500, 700, 1000),
                                verbose = TRUE,
                                ...) {
  dt <- data.table::as.data.table(player_game_epv)
  if (!inherits(dt$match_date, "Date")) dt[, match_date := as.Date(match_date)]
  ref_date <- as.Date(ref_date)
  train_end <- ref_date - as.integer(holdout_days)
  holdout <- dt[match_date >= train_end & match_date < ref_date]
  if (nrow(holdout) < 100L) {
    cli::cli_warn("Hold-out window has only {nrow(holdout)} games; results may be unstable")
  }
  holdout[, mins_frac := pmax(as.numeric(minutes_played), 1) / 90]
  holdout[, y_off := epv_offensive / mins_frac]
  holdout[, y_def := epv_defensive / mins_frac]

  league_col <- intersect(c("league","competition"), names(dt))[1]
  has_league <- !is.na(league_col)
  has_opp    <- "opp_def_rating" %in% names(dt)

  if (isTRUE(verbose)) {
    cat(sprintf("[optimize_epr_decay] ref_date=%s, train_end=%s, holdout=%d games\n",
                ref_date, train_end, nrow(holdout)))
  }

  res <- vector("list", length(decay_grid))
  for (i in seq_along(decay_grid)) {
    dval <- decay_grid[i]
    t0 <- Sys.time()
    # Fit using TRAIN window only
    train_data <- dt[match_date < train_end]
    fit <- calculate_epr_regression(
      train_data, ref_date = train_end, decay = dval,
      verbose = FALSE, ...
    )

    # Predict holdout per-90 EPV: beta_player + alpha_league + gamma * opp_def
    # We don't have alpha/gamma exported, so re-compute by joining fit to holdout
    # via player_id and applying simple "predicted = beta_player" (league/opp
    # contributions are zero-mean by construction with FE).
    # NOTE: this is an approximation -- proper holdout pred would also
    # include the matched alpha_league_season + gamma*opp_def for each holdout game.
    # For decay-tuning purposes, ranking-by-MSE on beta_player alone is
    # adequate because league/opp terms are common across decay candidates.
    pred <- merge(holdout[, .(player_id, y_off, y_def, mins_frac)],
                   fit[, .(player_id, beta_off = epr_offensive,
                            beta_def = epr_defensive)],
                   by = "player_id", all.x = TRUE)
    pred[is.na(beta_off), beta_off := 0]
    pred[is.na(beta_def), beta_def := 0]
    mse_off <- stats::weighted.mean((pred$y_off - pred$beta_off)^2,
                                       w = pred$mins_frac, na.rm = TRUE)
    mse_def <- stats::weighted.mean((pred$y_def - pred$beta_def)^2,
                                       w = pred$mins_frac, na.rm = TRUE)
    elapsed <- as.numeric(Sys.time() - t0, units = "secs")
    res[[i]] <- data.table::data.table(
      decay   = dval,
      mse_off = mse_off,
      mse_def = mse_def,
      mse_total = mse_off + mse_def,
      elapsed_s = elapsed
    )
    if (isTRUE(verbose)) {
      cat(sprintf("  decay=%4d: mse_off=%.4f, mse_def=%.4f, total=%.4f (%.1fs)\n",
                  dval, mse_off, mse_def, mse_off + mse_def, elapsed))
    }
  }
  out <- data.table::rbindlist(res)
  data.table::setorder(out, mse_total)
  out[, is_best := seq_len(.N) == 1L]
  out[]
}
