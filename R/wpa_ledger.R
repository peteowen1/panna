# WPA as a net ledger (panna#273).
# ===========================================================================
# The per-action WPA credit (assign_wpa_credit()) pays actors and receivers but
# never debits the side that conceded, so both teams' players can total several
# wins in one match (Liverpool 2026-27: both sides +1.3 to +5.0 in every match,
# losses included). This runs the same per-action change in win probability
# through the net goals engine instead, so each team's players sum to its result
# against an even start: win +0.5, draw 0, loss -0.5. That is torp's
# `wpa_neutral` (torp#243), agreed with Pete 2026-11-09: everyone starts at 50/50,
# and the net goals engine routes the credit unchanged.

#' Build the WPA net ledger
#'
#' Each team's players sum to its result minus `start` (win = 1, draw = 0.5,
#' loss = 0): +0.5, 0 or -0.5 with the default even start. The two teams in a
#' match cancel.
#'
#' The engine is [ng_build_ledger()] in its team convention, with the goals-only
#' chain rules switched off (`shot_chain = FALSE`, `shot_aftermath = FALSE`):
#' * `shot_chain` and `shot_aftermath` restart value from 0 goals after a shot,
#'   which has no meaning in win probability;
#' * when `actions` carries `xgot` and shot xG (`shot_xg` or `epv`), shot
#'   strikes and finishes are priced in **WP units** by scaling `(xgot - xG)`
#'   by `wp_goal_value = H(m + 1) - H(m)` (from `wp_actions$wp_goal_value`, or
#'   estimated from the shot's WP jump when absent). The shooter receives
#'   `shot_strike = (xgot - xG) * L` and `shot_finish = wpa - shot_strike`,
#'   while on defence the keeper earns positive WP for saves (`+xgot * L`) and
#'   takes blame for goals conceded (`-(1 - xgot) * L`), matching GSAA in WP
#'   units instead of crediting routine saves with zero goal-conceded blame.
#'
#' The engine conserves each match's own total, which for un-centred WPA is the
#' result minus the opening win chance (the model's first action). The
#' difference between that opening and `start` (about +/-0.04 per team, the
#' home advantage in the model) is spread across each team's players by
#' minutes and reported as `wpa_start`.
#'
#' @param actions SPADL actions as the net goals ledger takes them
#'   (`match_id`, `action_id`, `team_id`, `player_id`, `action_type`, `result`,
#'   `period_id`, `time_seconds`, and optionally `xpass`, `receiver_player_id`,
#'   `receiver_team_id`, `xgot`, and `shot_xg` or `epv` on shot rows for the
#'   WP-unit xGOT split). Any existing `epv_delta` column is ignored.
#' @param wp_actions One row per action: `match_id`, `action_id`, `team_id`,
#'   `wp` (the acting team's win chance), `wpa` (its change, in the acting
#'   team's frame, NOT centred: `add_wp_vars(..., centre = FALSE)`), and
#'   optionally `wp_goal_value` (`H(m + 1) - H(m)`, attached automatically by
#'   `add_wp_vars()` for structural WP models).
#' @param fixtures `match_id`, `home_team_id`, `away_team_id`, `home_score`,
#'   `away_score`.
#' @param lineups Lineups as [ng_spread_pools()] and [ng_player_game()] take them.
#' @param adj Optional output of [ng_build_adjacency()].
#' @param start The even start every team is measured from. Default 0.5.
#' @param dacts_share Passed to [ng_spread_pools()]. Default 0 (flat pools).
#' @param own_goal_credit Share of the scoring side's gain from an own goal
#'   paid to its last player on the ball before it, as his own (`wpa_own`, role
#'   `own_goal_setup`); the rest stays in the team pool, spread by minutes. The
#'   player who put it in his own net keeps his blame apart from
#'   `own_goal_relief`. Default 0.25 (Pete, 2026-11-19: a bit more credit for
#'   the player before, not all of it). 0 gives the old split.
#' @param own_goal_relief Share of the own-goal scorer's blame moved to his
#'   team's pool, spread by minutes (Pete, 2026-11-19: a bit less blame, not a
#'   full removal). Default 0.25; 0 gives the old split.
#' @param tol Largest allowed gap between a team's total and its target, and
#'   between the engine's match total and (result - opening win chance).
#' @param penalty_credit Route penalty-winning WP cleanly to fouled players,
#'   pool defensive-foul penalty wins (clearing `winner_id` so the penalty
#'   taker does not receive a phantom turnover-winner bonus), and reprice
#'   penalty-spot `(88.5, 50.0)` kicks at `PENALTY_XG` in `shot_scale` WP units
#'   when `is_penalty` is missing. Default `TRUE`.
#' @param red_card_credit Attribute red-card WP swings directly to the sent-off
#'   player (role `red_card`, routed into `wpa_own`) without altering match or
#'   team conservation. Default `TRUE`.
#' @param keep_payments If `TRUE`, attach per-action payments table as
#'   attribute `payments`. Default `FALSE`.
#' @param verbose Print a summary. Default `TRUE`.
#'
#' @return One row per player-match: `wpa_neutral` (the ledger value),
#'   `wpa_offence`, `wpa_defence`, `wpa_start` (`wpa_offence + wpa_defence +
#'   wpa_start = wpa_neutral`), torp's three channels `wpa_own` (on-ball acts),
#'   `wpa_won` (balls won and shots stopped, where the feed names him) and
#'   `wpa_shared` (his minutes' share of the team pools plus `wpa_start`), with
#'   `wpa_own + wpa_won + wpa_shared = wpa_neutral`, and one `wpa_<role>`
#'   column per engine role.
#'   Attribute `targets`: per team-match, its result, target, opening win chance
#'   and the gap after the build.
#' @family win probability
#' @export
wpa_build_ledger <- function(actions, wp_actions, fixtures, lineups, adj = NULL,
                             start = 0.5, dacts_share = 0, own_goal_credit = 0.25,
                             own_goal_relief = 0.25, tol = 1e-6,
                             penalty_credit = TRUE, red_card_credit = TRUE,
                             keep_payments = FALSE, verbose = TRUE) {
  for (nm in c("own_goal_credit", "own_goal_relief")) {
    v <- get(nm)
    if (!is.numeric(v) || length(v) != 1L || is.na(v) || v < 0 || v > 1) {
      cli::cli_abort("{.arg {nm}} must be one number between 0 and 1.")
    }
  }
  a <- data.table::as.data.table(actions)
  w <- data.table::as.data.table(wp_actions)
  fx <- data.table::as.data.table(fixtures)
  need_w <- c("match_id", "action_id", "team_id", "wp", "wpa")
  miss <- setdiff(need_w, names(w))
  if (length(miss)) cli::cli_abort("{.arg wp_actions} is missing {.val {miss}}.")
  need_f <- c("match_id", "home_team_id", "away_team_id", "home_score", "away_score")
  miss <- setdiff(need_f, names(fx))
  if (length(miss)) cli::cli_abort("{.arg fixtures} is missing {.val {miss}}.")
  if (!is.numeric(start) || length(start) != 1L || start <= 0 || start >= 1) {
    cli::cli_abort("{.arg start} must be one number between 0 and 1, not {.val {start}}.")
  }

  a <- data.table::copy(a)
  # Preserve shot-level xG and xGOT for the WP-unit shot split (strike =
  # (xgot - xG) * L, finish = wpa - strike, where L = H(m + 1) - H(m)).
  # Drop goal-unit epv_delta, non-shot epv, shot_xg (which triggers goals-unit
  # aftermath in .ng_credit_terms_team), and fixture columns the engine merges.
  shot_xg_in <- rep(NA_real_, nrow(a))
  if ("shot_xg" %in% names(a)) shot_xg_in <- as.numeric(a$shot_xg)
  if ("epv" %in% names(a)) {
    epv_in <- as.numeric(a$epv)
    use_epv <- a$action_type == "shot" & !is.finite(shot_xg_in) & is.finite(epv_in)
    shot_xg_in[use_epv] <- epv_in[use_epv]
  }
  xgot_in <- if ("xgot" %in% names(a)) as.numeric(a$xgot) else rep(NA_real_, nrow(a))

  for (col in intersect(c("epv_delta", "xgot", "epv", "shot_xg", "shot_scale",
                          "home_team_id", "away_team_id", "is_home"), names(a))) {
    a[, (col) := NULL]
  }
  a[w, `:=`(epv_delta = i.wpa, .wp_pre = i.wp), on = c("match_id", "action_id")]
  if ("wp_goal_value" %in% names(w)) {
    a[w, shot_scale := as.numeric(i.wp_goal_value), on = c("match_id", "action_id")]
  }
  for (rc_col in intersect(c("red_card", "red_card_team_id", "red_card_player_id"), names(w))) {
    if (!rc_col %in% names(a)) {
      a[w, (rc_col) := get(paste0("i.", rc_col)), on = c("match_id", "action_id")]
    }
  }
  if (!is.null(attr(wp_actions, "red_card_events")) && is.null(attr(a, "red_card_events"))) {
    data.table::setattr(a, "red_card_events", attr(wp_actions, "red_card_events"))
  }
  n_miss <- sum(is.na(a$epv_delta))
  if (n_miss > 0) {
    cli::cli_abort(c(
      "{n_miss} action{?s} have no WPA in {.arg wp_actions}.",
      "i" = "Every action needs one: a missing change would leave its value booked to nobody."))
  }

  has_shot_xg <- any(a$action_type == "shot" & is.finite(shot_xg_in))
  has_shot_split <- any(a$action_type == "shot" & is.finite(shot_xg_in) & is.finite(xgot_in))
  if (has_shot_xg) {
    a[, epv := data.table::fifelse(action_type == "shot", shot_xg_in, NA_real_)]
    if (has_shot_split) {
      a[, xgot := data.table::fifelse(action_type == "shot", xgot_in, NA_real_)]
    }
    if (!"shot_scale" %in% names(a)) {
      # Fallback WP leverage L = H(m + 1) - H(m) when wp_goal_value is not on wp_actions.
      a[, shot_scale := NA_real_]
      is_sh <- a$action_type == "shot" & is.finite(a$epv)
      is_gl <- is_sh & (a$result %in% "success")
      is_ms <- is_sh & !(a$result %in% "success")
      a[is_gl, shot_scale := data.table::fifelse(
        (1 - epv) > 0.05 & epv_delta > 0,
        pmin(pmax(epv_delta / (1 - epv), 0), 1),
        pmin(pmax(1 - .wp_pre, 0), 1)
      )]
      a[is_ms, shot_scale := data.table::fifelse(
        epv > 0.03 & epv_delta < 0,
        pmin(pmax(-epv_delta / epv, 0), 1),
        pmin(pmax(.wp_pre * (1 - .wp_pre), 0), 0.5)
      )]
    }
    a[is.finite(shot_scale), shot_scale := pmax(shot_scale, 0)]
  }
  a[, .wp_pre := NULL]
  data.table::setattr(a, "is_wp_ledger", TRUE)

  # Each match: result, opening win chance (home frame), and the identity the
  # engine conserves. Centred WPA (add_wp_vars()'s default) breaks the identity,
  # and the ledger would then quietly spread the centring offset as "start".
  fx <- fx[match_id %in% unique(a$match_id)]
  fx[, res_home := data.table::fifelse(home_score > away_score, 1,
                    data.table::fifelse(home_score < away_score, 0, 0.5))]
  data.table::setorder(a, match_id, action_id)
  wo <- w[a[, .(match_id, action_id)], on = c("match_id", "action_id")]
  wo[fx, home_team_id := i.home_team_id, on = "match_id"]
  op <- wo[, .(open_home = data.table::fifelse(team_id[1] == home_team_id[1], wp[1], 1 - wp[1]),
               sum_home = sum(data.table::fifelse(team_id == home_team_id, wpa, -wpa))),
           by = match_id]
  fx[op, `:=`(open_home = i.open_home, sum_home = i.sum_home), on = "match_id"]
  if (anyNA(fx$open_home)) {
    cli::cli_abort("{sum(is.na(fx$open_home))} fixture{?s} have no actions; drop them from {.arg fixtures}.")
  }
  fx[, identity_gap := sum_home - (res_home - open_home)]
  bad <- fx[abs(identity_gap) > tol]
  if (nrow(bad)) {
    cli::cli_abort(c(
      "WPA does not add up to (result - opening win chance) in {nrow(bad)} match{?es}, largest gap {signif(max(abs(bad$identity_gap)), 3)}.",
      "i" = "Pass un-centred WPA: {.code add_wp_vars(..., centre = FALSE)}. The default centres each match to sum to zero.",
      "i" = "First: {.val {bad$match_id[1]}}."))
  }

  # Collecting a loose/overhit ball (Opta type 52 = Keeper Pick-Up) is not an
  # individual defensive steal: route the opponent's failed-pass turnover to
  # pool_def rather than paying the keeper 70% solo defender credit on every
  # overhit cross or through ball.
  adj_wpa <- adj
  if (!is.null(adj_wpa) && all(c("next_type_id", "next_player_id") %in% names(adj_wpa))) {
    adj_wpa <- data.table::copy(data.table::as.data.table(adj_wpa))
    adj_wpa[next_type_id == 52L, next_player_id := NA_character_]
  }

  pay <- ng_build_ledger(a, adj = adj_wpa, fixtures = fx[, .(match_id, home_team_id, away_team_id)],
                         lineups = lineups, convention = "team", shot_chain = FALSE,
                         shot_aftermath = FALSE, penalty_credit = penalty_credit,
                         red_card_credit = red_card_credit, verbose = FALSE)
  pay <- .wpa_own_goal_setup(pay, a, share = own_goal_credit, relief = own_goal_relief, verbose = verbose)
  pay <- ng_spread_pools(pay, a, lineups, dacts_share = dacts_share, verbose = FALSE)
  pg <- data.table::as.data.table(ng_player_game(pay, lineups, verbose = FALSE))

  data.table::setnames(pg, c("net_goals", "epv_offensive", "epv_defensive"),
                       c("wpa_neutral", "wpa_offence", "wpa_defence"))
  rc <- grep("^ng_", names(pg), value = TRUE)
  data.table::setnames(pg, rc, sub("^ng_", "wpa_", rc))

  # The even start: move each team from its opening to `start`, by minutes.
  tg <- rbind(fx[, .(match_id, team_id = home_team_id, result = res_home, open = open_home)],
              fx[, .(match_id, team_id = away_team_id, result = 1 - res_home, open = 1 - open_home)])
  tg[, target := result - start]
  pg[, .mins := pmax(data.table::fifelse(is.na(minutes_played), 0, minutes_played), 0)]
  pg[tg, .shift := i.open - start, on = c("match_id", "team_id")]
  pg[, .tot_mins := sum(.mins), by = .(match_id, team_id)]
  n_nomins <- pg[.tot_mins == 0, data.table::uniqueN(paste(match_id, team_id))]
  if (n_nomins > 0) {
    cli::cli_abort("{n_nomins} team-match{?es} have no lineup minutes, so the start term cannot be spread.")
  }
  pg[, wpa_start := .shift * .mins / .tot_mins]
  pg[, wpa_neutral := wpa_neutral + wpa_start]
  pg[, c(".mins", ".shift", ".tot_mins") := NULL]

  # torp's three channels (.np_v4_channels(), torp#263), not offence/defence.
  # Offence/defence puts every ball a team loses in its players' offence and
  # every ball it wins back in their defence, so on ENG 2026-27 a team's
  # offence averaged -1.95 a match and 94% of player-matches were negative
  # (Pete, 2026-11-11). Here the unnamed team share is its own channel:
  #   own    -- what the player did on the ball (actor, receiver, shooter, rebound)
  #   won    -- what the feed names him for winning or stopping (role "defender")
  #   shared -- his minutes' share of the team pools, plus the even start
  roles <- sub("^wpa_", "", grep("^wpa_", names(pg), value = TRUE))
  roles <- setdiff(roles, c("neutral", "offence", "defence", "start"))
  shared_r <- intersect(roles, c("pool_off_spread", "pool_def_spread"))
  won_r <- intersect(roles, "defender")
  own_r <- setdiff(roles, c(shared_r, won_r))
  # Named so a new engine role is a decision, not a silent default into `own`.
  own_known <- c("actor", "receiver", "shooter", "stopper_rebound",
                 "shot_strike", "shot_finish", "shot_aftermath", "own_goal_setup",
                 "red_card")
  if (length(unk <- setdiff(own_r, own_known))) {
    cli::cli_abort("WPA ledger: role{?s} {.val {unk}} not assigned to own, won or shared; add {?it/them} in {.fn wpa_build_ledger}.")
  }
  rsum <- function(r) if (length(r)) rowSums(as.matrix(pg[, paste0("wpa_", r), with = FALSE]), na.rm = TRUE) else 0
  pg[, `:=`(wpa_own = rsum(own_r), wpa_won = rsum(won_r), wpa_shared = rsum(shared_r) + wpa_start)]
  ch_gap <- max(abs(pg$wpa_own + pg$wpa_won + pg$wpa_shared - pg$wpa_neutral))
  if (!is.finite(ch_gap) || ch_gap > tol) {
    cli::cli_abort("WPA ledger: own + won + shared misses the total by {signif(ch_gap, 3)}; roles seen: {.val {roles}}.")
  }

  tt <- pg[, .(total = sum(wpa_neutral)), by = .(match_id, team_id)]
  tg[tt, total := i.total, on = c("match_id", "team_id")]
  tg[, gap := total - target]
  worst <- max(abs(tg$gap), na.rm = TRUE)
  if (anyNA(tg$total) || worst > tol) {
    cli::cli_abort(c(
      "WPA ledger does not conserve: largest team gap {signif(worst, 3)} ({sum(is.na(tg$total))} team-match{?es} with no players).",
      "i" = "Each team's players must sum to its result minus {start}."))
  }
  if (isTRUE(verbose)) {
    cli::cli_alert_success(paste0(
      "WPA ledger: {format(nrow(pg), big.mark = ',')} player-match row{?s} over ",
      "{data.table::uniqueN(pg$match_id)} match{?es}; every team within {signif(worst, 2)} of ",
      "its result minus {start}; opening win chance {round(min(fx$open_home), 3)}-{round(max(fx$open_home), 3)} (home)."))
  }
  data.table::setattr(pg, "targets", tg[])
  if (isTRUE(keep_payments)) data.table::setattr(pg, "payments", pay[])
  pg[]
}

# Own goals (panna#273, Pete 2026-11-19). The engine books the scoring side's gain
# from an own goal to that side's pool, so every player on it gets the same small
# share, and books nearly all of the loss to the player who put it in (as if it
# were his own shot). Two partial moves, both inside one team, so each team's
# total is unchanged:
#   * credit: `share` of the scoring side's pool gain goes to its last player on
#     the ball before the own goal, as his own (role "own_goal_setup", offence);
#   * blame: `relief` of the own-goal scorer's blame moves to his team's pool
#     (role "pool_def", defence), spread with the rest of the pool.
# An own goal with no earlier action by the other side keeps the credit in the pool.
.wpa_own_goal_setup <- function(pay, actions, share, relief = 0, verbose = TRUE) {
  p <- if (data.table::is.data.table(pay)) pay else data.table::as.data.table(pay)
  if ((share <= 0 && relief <= 0) || !"is_own_goal" %in% names(actions)) return(p)
  a <- if (data.table::is.data.table(actions)) actions else data.table::as.data.table(actions)
  og <- a[a$is_own_goal %in% TRUE]
  if (!nrow(og)) return(p)
  og_mids <- unique(og$match_id)
  a_og <- a[match_id %chin% og_mids & !is.na(player_id),
            .(match_id, action_id, team_id, player_id, period_id)]
  a_by_m <- split(a_og, a_og$match_id)
  p_og_idx <- which(p$match_id %chin% og_mids)
  p_by_ma <- if (length(p_og_idx)) {
    split(p_og_idx, paste(p$match_id[p_og_idx], p$action_id[p_og_idx], sep = "\r"))
  } else {
    list()
  }
  n_cred <- 0L; cred <- 0; n_rel <- 0L; rel <- 0; add <- list()
  for (i in seq_len(nrow(og))) {
    m <- og$match_id[i]; aid <- og$action_id[i]; tm <- og$team_id[i]; pl <- og$player_id[i]
    ma_idx <- p_by_ma[[paste(m, aid, sep = "\r")]]
    if (!length(ma_idx)) next
    if (share > 0) {
      # Same half only: a first-half player is not "the player before" a second-half own goal.
      am <- a_by_m[[m]]
      prior <- if (!is.null(am)) {
        am[action_id < aid & team_id != tm & period_id == og$period_id[i]]
      } else NULL
      pool <- ma_idx[p$role[ma_idx] == "pool_def" & p$team_id[ma_idx] != tm]
      if (!is.null(prior) && nrow(prior) && length(pool)) {
        who <- prior[which.max(prior$action_id)]
        new <- data.table::copy(p[pool])
        new[, `:=`(player_id = who$player_id, role = "own_goal_setup", entry = "offence",
                   value_own = value_own * share, value_home = value_home * share)]
        p[pool, `:=`(value_own = value_own * (1 - share), value_home = value_home * (1 - share))]
        add[[length(add) + 1L]] <- new
        n_cred <- n_cred + 1L; cred <- cred + sum(new$value_own)
      }
    }
    if (relief > 0 && !is.na(pl)) {
      mine <- ma_idx[p$team_id[ma_idx] == tm & (p$player_id[ma_idx] %in% pl) & p$value_own[ma_idx] < 0]
      if (length(mine)) {
        new <- data.table::copy(p[mine])
        new[, `:=`(player_id = NA_character_, role = "pool_def", entry = "defence",
                   value_own = value_own * relief, value_home = value_home * relief)]
        p[mine, `:=`(value_own = value_own * (1 - relief), value_home = value_home * (1 - relief))]
        add[[length(add) + 1L]] <- new
        n_rel <- n_rel + 1L; rel <- rel + sum(new$value_own)
      }
    }
  }
  if (isTRUE(verbose)) {
    cli::cli_alert_info(paste0(
      "WPA ledger: {nrow(og)} own goal{?s}: {round(100 * share)}% of the scoring side's gain ({signif(cred, 3)} in all) ",
      "to its last player before it on {n_cred}; {round(100 * relief)}% of the scorer's blame ({signif(rel, 3)}) ",
      "to his team's pool on {n_rel}."))
  }
  if (!length(add)) return(p)
  data.table::rbindlist(c(list(p), add), use.names = TRUE, fill = TRUE)
}
