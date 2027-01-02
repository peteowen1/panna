# Win Probability Model for Soccer
# =================================
# Predicts P(win), P(draw), P(loss) for the team in possession from in-match
# game state (possession-team POV since the 2026-05-19 retrain, not home POV).
# Draw is valued at 0.5, so WPA measures contribution toward match points.
#
# WP = P(possession_team wins) + 0.5 * P(draw)
#
# Never difference `wp` across neighbouring rows as if it were a fixed-POV
# probability: possession changes flip the POV. add_wp_vars() handles this.
#
# This follows the torpverse pattern (R/add_variables.R) adapted for soccer's
# 3-outcome structure and low-scoring nature.


# ============================================================================
# Feature engineering
# ============================================================================

#' Attach a per-action red_card flag to possession chains (#93)
#'
#' SPADL carries only on-ball gameplay actions, so card events (Opta
#' \code{type_id == 17}) are filtered out in \code{convert_opta_to_spadl()} and
#' never reach the possession chains. As a result the red-card block in
#' \code{\link{create_wp_features}} (\code{if ("red_card" \%in\% names(dt))})
#' always took its else branch and \code{red_card_diff} was a constant 0 -- a
#' dead feature. This helper re-derives red cards from the RAW events and joins
#' a 0/1 \code{red_card} column onto the chains so that block activates.
#'
#' Detection mirrors \code{extract_player_timing_from_events()} in
#' \code{splint_creation.R}: \code{type_id == 17} (Card) carrying qualifier 33
#' (straight red) or 32 (second yellow). The earliest such card per
#' (match, team) is taken, and the flag is set on the single chain action of
#' the carded team nearest that card's time (matching the SPADL clock,
#' \code{time_seconds = minute*60 + second}). One flagged action per red card is
#' exactly what \code{create_wp_features}' \code{cumsum()} logic expects.
#'
#' @param chains Possession chains (output of \code{create_possession_chains()}).
#'   Must contain \code{match_id}, \code{team_id}, \code{time_seconds},
#'   \code{period_id}.
#' @param events Raw Opta match events with \code{match_id}, \code{type_id},
#'   \code{team_id}, \code{minute}, \code{qualifier_json} (and optionally
#'   \code{second}, \code{period_id}).
#'
#' @return \code{chains} with an integer \code{red_card} column (1 on the action
#'   nearest each carded team's red-card time, else 0). If no reds are detected
#'   (or required columns are missing) every row gets \code{red_card = 0}, which
#'   reproduces the previous constant-0 behaviour for that match.
#'
#' @family possession chains
#' @export
add_red_card_to_chains <- function(chains, events, lineups = NULL) {
  dt <- data.table::copy(data.table::as.data.table(chains))
  # Default: no reds. Keeps callers simple -- create_wp_features then computes
  # red_card_diff == 0 for these matches (same as before, but now data-driven).
  dt[, `:=`(
    red_card = 0L,
    red_card_team_id = NA_character_,
    red_card_player_id = NA_character_
  )]

  ev <- data.table::as.data.table(events)
  needed <- c("match_id", "type_id", "team_id", "minute", "qualifier_json")
  if (length(setdiff(needed, names(ev))) > 0L) {
    cli::cli_warn(c(
      "add_red_card_to_chains: raw events missing {.field {setdiff(needed, names(ev))}} ",
      "- red_card left at 0 (red_card_diff stays the dead constant)."
    ))
    return(dt[])
  }

  # Card events only (type_id 17). The dismissal test is shared with
  # splint_creation.R via opta_qualifier_is_red() in utils.R -- these two must
  # agree on who was sent off, or minutes-played and the WP man-count diverge.
  cards <- ev[type_id == 17L]
  if (nrow(cards) == 0L) return(dt[])

  cards[, is_red := vapply(qualifier_json, opta_qualifier_is_red, logical(1))]
  reds <- cards[is_red == TRUE]
  if (nrow(reds) == 0L) return(dt[])

  # Exclude coach / manager / non-player red cards (blank or missing player_id)
  # when player_id is available -- a touchline dismissal does not reduce the
  # on-pitch team to 10 men.
  has_pid <- "player_id" %in% names(reds)
  if (has_pid) {
    pid_chr <- as.character(reds$player_id)
    reds <- reds[!is.na(pid_chr) & nzchar(trimws(pid_chr))]
    if (nrow(reds) == 0L) return(dt[])
  }

  # Optional lineups filter: drop unused bench subs (minutes <= 0) or players
  # already subbed off before the dismissal.
  if (has_pid && !is.null(lineups) && nrow(lineups) > 0L &&
      all(c("match_id", "player_id") %in% names(lineups))) {
    lu <- data.table::as.data.table(lineups)
    min_col <- intersect(c("minutes_played", "minutes"), names(lu))[1L]
    if (!is.na(min_col)) {
      lu_matches <- unique(as.character(lu$match_id))
      lu_ok <- lu[!is.na(get(min_col)) & as.numeric(get(min_col)) > 0,
                  .(match_id = as.character(match_id),
                    .rc_pid = trimws(as.character(player_id)),
                    .sub_off = if ("sub_off_minute" %in% names(lu)) as.numeric(sub_off_minute)
                               else if ("off_minute" %in% names(lu)) as.numeric(off_minute)
                               else NA_real_)]
      lu_ok <- lu_ok[, .(.sub_off = if (all(is.na(.sub_off))) NA_real_ else max(.sub_off, na.rm = TRUE)),
                     by = .(.mid_tmp = match_id, .rc_pid_tmp = .rc_pid)]
      reds[, .rc_pid_tmp := trimws(as.character(player_id))]
      reds[, .mid_tmp := as.character(match_id)]
      reds[, `:=`(.in_lu_ok = FALSE, .sub_off = NA_real_)]
      reds[lu_ok, on = .(.mid_tmp, .rc_pid_tmp), `:=`(.in_lu_ok = TRUE, .sub_off = i..sub_off)]
      in_lu <- reds$.mid_tmp %chin% lu_matches
      keep_rc <- !in_lu | (reds$.in_lu_ok & (is.na(reds$.sub_off) | reds$.sub_off == 0 | as.numeric(reds$minute) <= reds$.sub_off + 1.0))
      reds <- reds[keep_rc]
      reds[, c(".mid_tmp", ".rc_pid_tmp", ".in_lu_ok", ".sub_off") := NULL]
      if (nrow(reds) == 0L) return(dt[])
    }
  }

  # Card time on the SPADL clock: time_seconds = minute*60 + second.
  has_per <- ("period_id" %in% names(dt)) && ("period_id" %in% names(reds))
  reds[, card_time := as.numeric(minute) * 60 +
         (if ("second" %in% names(reds)) as.numeric(second) else 0)]
  reds[, .rc_per := if (has_per) as.integer(period_id) else 1L]
  reds[, .rc_pid := if (has_pid) as.character(player_id) else NA_character_]
  reds <- reds[is.finite(card_time)]
  if (nrow(reds) == 0L) return(dt[])

  # Preserve ALL distinct on-pitch red cards per match (including 2nd red cards
  # for the same team), deduplicating only repeated feed rows for the same
  # dismissed player.
  if (has_pid) {
    data.table::setorder(reds, match_id, team_id, .rc_pid, .rc_per, card_time)
    reds <- reds[, .SD[1L], by = .(match_id, team_id, .rc_pid)]
  } else {
    data.table::setorder(reds, match_id, team_id, .rc_per, card_time)
    reds <- reds[, .SD[1L], by = .(match_id, team_id, .rc_per, card_time)]
  }
  data.table::setorder(reds, match_id, .rc_per, card_time)

  # Match each red card to the FIRST SPADL action in the match (by EITHER team)
  # at or after (period_id, card_time). Matching only the carded team's actions
  # or using abs(time_diff) misplaced red cards onto earlier passes or minutes
  # later after the opponent's resulting free kick / penalty.
  dt[, .orig_row := .I]
  dt[, .dt_per := if (has_per) as.integer(period_id) else 1L]
  dt[, .dt_tsec := as.numeric(time_seconds)]
  has_aid <- "action_id" %in% names(dt)
  if (has_aid) {
    data.table::setorder(dt, match_id, .dt_per, .dt_tsec, action_id, .orig_row)
  } else {
    data.table::setorder(dt, match_id, .dt_per, .dt_tsec, .orig_row)
  }

  m_split <- split(seq_len(nrow(dt)), dt$match_id)
  dt_per <- dt$.dt_per
  dt_tsec <- dt$.dt_tsec
  rc_ev_rows <- list()

  for (i in seq_len(nrow(reds))) {
    m <- reds$match_id[i]
    m_rows <- m_split[[m]]
    if (is.null(m_rows) || !length(m_rows)) next
    r_per <- reds$.rc_per[i]
    r_t <- reds$card_time[i]
    ok <- if (has_per) {
      (dt_per[m_rows] > r_per) | (dt_per[m_rows] == r_per & dt_tsec[m_rows] >= r_t)
    } else {
      dt_tsec[m_rows] >= r_t
    }
    hit <- which(ok)
    if (!length(hit)) next
    row_k <- m_rows[hit[1L]]
    rtm <- as.character(reds$team_id[i])
    rpl <- as.character(reds$.rc_pid[i])
    dt$red_card[row_k] <- dt$red_card[row_k] + 1L
    dt$red_card_team_id[row_k] <- if (is.na(dt$red_card_team_id[row_k])) {
      rtm
    } else {
      paste0(dt$red_card_team_id[row_k], ";", rtm)
    }
    if (!is.na(rpl) && nzchar(rpl)) {
      dt$red_card_player_id[row_k] <- if (is.na(dt$red_card_player_id[row_k])) {
        rpl
      } else {
        paste0(dt$red_card_player_id[row_k], ";", rpl)
      }
    }
    rc_ev_rows[[length(rc_ev_rows) + 1L]] <- data.table::data.table(
      match_id = m,
      action_id = if (has_aid) dt$action_id[row_k] else dt$.orig_row[row_k],
      red_team_id = rtm,
      red_player_id = rpl,
      red_period_id = r_per,
      red_time_seconds = r_t
    )
  }

  data.table::setorder(dt, .orig_row)
  dt[, c(".orig_row", ".dt_per", ".dt_tsec") := NULL]
  if (length(rc_ev_rows) > 0L) {
    data.table::setattr(dt, "red_card_events", data.table::rbindlist(rc_ev_rows))
  }
  dt[]
}


#' Build final match results (goal counts) from raw Opta events
#'
#' Derives \code{home_goals}/\code{away_goals} per match by counting type-16
#' (Goal) events, for use as WP model training labels.
#'
#' Opta logs an own goal as a type-16 event attributed to the OWN-SCORER's
#' team (qualifier 28 -- see \code{OPTA_REFERENCE.md} and the \code{is_own_goal}
#' convention in \code{\link{parse_opta_qualifiers}}/\code{convert_opta_to_spadl}).
#' The scoreboard credit belongs to the OPPOSING team, so own-goal events are
#' flipped to the other team in the match before tallying -- otherwise every
#' own-goal match produces an inverted scoreline and win/draw/loss label
#' (H2-OG-WP). This was previously duplicated (and buggy) in
#' \code{data-raw/epv/05_train_wp_model.R} and
#' \code{data-raw/epv/06_calculate_wpa.R}; both now call this shared helper.
#'
#' @param events Raw Opta match events with \code{match_id}, \code{type_id},
#'   \code{team_id}, and (for own-goal detection) \code{qualifier_json} or
#'   \code{type_name}.
#' @param lineups Opta lineups with \code{team_position} or \code{is_home}, to
#'   determine the home/away team per match.
#'
#' @return A data.frame with \code{match_id}, \code{home_team_id},
#'   \code{away_team_id}, \code{home_goals}, \code{away_goals}.
#' @keywords internal
.build_match_results_from_events <- function(events, lineups) {
  dt_events <- data.table::as.data.table(events)
  dt_lineups <- data.table::as.data.table(lineups)

  if ("team_position" %in% names(dt_lineups)) {
    match_teams <- dt_lineups[, .(
      home_team_id = team_id[tolower(team_position) == "home"][1],
      away_team_id = team_id[tolower(team_position) == "away"][1]
    ), by = match_id]
  } else if ("is_home" %in% names(dt_lineups)) {
    match_teams <- dt_lineups[, .(
      home_team_id = team_id[is_home == 1L][1],
      away_team_id = team_id[is_home == 0L][1]
    ), by = match_id]
  } else {
    cli::cli_abort("Lineups must have team_position or is_home column")
  }

  # Exclude penalty-shootout goals (period_id >= 5): a match decided on pens is
  # a draw in open play, so shootout conversions must not produce a win/loss
  # label for what was actually a drawn match.
  reg_events <- if ("period_id" %in% names(dt_events)) {
    dt_events[!is_shootout_period(period_id)]
  } else {
    dt_events
  }
  goals <- reg_events[type_id == 16L]
  if (nrow(goals) == 0 && "type_name" %in% names(reg_events)) {
    goals <- reg_events[grepl("[Gg]oal", type_name) & !grepl("[Oo]wn", type_name)]
  }

  # Own-goal flip (H2-OG-WP). Anchor the qualifier-28 regex the same way
  # parse_opta_qualifiers() does (`[{,]"28":`) so a value like `"55":"28"`
  # can't false-positive. Falls back to the type_name "Own" marker, then to
  # "no own goals detected" if neither column is present.
  if ("qualifier_json" %in% names(goals)) {
    goals[, is_own_goal := !is.na(qualifier_json) & nchar(qualifier_json) > 2 &
            grepl('[{,]"28":', qualifier_json)]
  } else if ("type_name" %in% names(goals)) {
    goals[, is_own_goal := grepl("[Oo]wn", type_name)]
  } else {
    goals[, is_own_goal := FALSE]
  }

  goals[match_teams, `:=`(.home_team_id = i.home_team_id, .away_team_id = i.away_team_id),
        on = "match_id"]
  goals[, .scoring_team_id := data.table::fifelse(
    is_own_goal,
    data.table::fifelse(team_id == .home_team_id, .away_team_id, .home_team_id),
    team_id
  )]

  goal_counts <- goals[, .N, by = .(match_id, team_id = .scoring_team_id)]
  match_teams[goal_counts, home_goals := i.N, on = .(match_id, home_team_id = team_id)]
  match_teams[goal_counts, away_goals := i.N, on = .(match_id, away_team_id = team_id)]
  match_teams[is.na(home_goals), home_goals := 0L]
  match_teams[is.na(away_goals), away_goals := 0L]

  as.data.frame(match_teams)
}


#' Create win probability features from SPADL actions
#'
#' Builds the game-state feature set at each action for WP model training
#' and prediction. Features capture score state, expected goals state,
#' time remaining, and team strength indicators.
#'
#' @param spadl_with_epv SPADL actions with EPV. Must contain: \code{match_id},
#'   \code{team_id}, \code{time_seconds}, \code{period_id}.
#' @param match_results Data.frame with \code{match_id}, \code{home_team_id},
#'   \code{away_team_id}, \code{home_goals}, \code{away_goals} for training
#'   labels. If NULL, labels are not added (prediction mode).
#' @param home_teams Optional data.frame with \code{match_id}, \code{home_team_id}
#'   to determine home/away. If NULL, derived from match_results.
#' @param use_stoppage_time Logical; when \code{TRUE} and
#'   \code{est_match_remaining_sec} from \code{\link{add_stoppage_time_to_chains}}
#'   is present, compute causal stoppage-aware \code{time_remaining} and
#'   \code{time_elapsed_frac} instead of clamping to 0 at 90'. Default
#'   \code{FALSE} preserves exact deployed WP behavior.
#'
#' @return A data.table with one row per action, containing WP features
#'   and optionally training labels.
#'
#' @family win probability
#' @export
create_wp_features <- function(spadl_with_epv, match_results = NULL,
                                home_teams = NULL,
                                use_stoppage_time = FALSE) {
  rc_ev_attr <- attr(spadl_with_epv, "red_card_events")
  dt <- data.table::copy(data.table::as.data.table(spadl_with_epv))
  if ("action_id" %in% names(dt)) {
    data.table::setorder(dt, match_id, period_id, time_seconds, action_id)
  } else {
    data.table::setorder(dt, match_id, period_id, time_seconds)
  }

  # Determine home team per match

  if (!is.null(home_teams)) {
    ht <- data.table::as.data.table(home_teams)
  } else if (!is.null(match_results)) {
    ht <- data.table::as.data.table(match_results)[, .(match_id, home_team_id)]
  } else {
    cli::cli_abort("Either {.arg match_results} or {.arg home_teams} must be provided")
  }
  dt[ht, home_team_id := i.home_team_id, on = "match_id"]

  # Determine is_home for each action
  dt[, is_home := as.integer(team_id == home_team_id)]

  # --- Time features ---
  # ⚠ LIVE-USE / LEAKAGE NOTE: match_reached_et below is computed over the WHOLE
  # match (by = match_id), so a regulation action "knows" the match will later
  # reach ET. This is a deliberate, benign lookahead for RETROSPECTIVE WPA:
  #   (1) WPA = wp(t+1) - wp(t) is a delta and the per-match-constant denominator
  #       cancels between the two events; (2) the denominator is identical for
  #       every row of a match, so there is NO within-match discontinuity (a
  #       per-EVENT denominator WOULD create one — see below); (3) add_wp_vars()
  #       centers WPA per match, removing any residual offset. WPA is always
  #       computed on COMPLETED matches, so match_reached_et is genuinely known.
  # This model is therefore NOT safe for LIVE in-progress win probability — you
  # cannot know match_reached_et mid-match, so reusing it for a live ticker would
  # cause train/serve skew. panna's live match prediction is a separate
  # team-level model; do not repurpose this one for live WP without making the
  # denominator causal (5400 until an ET period actually starts).
  #
  # Two extra-time concepts live here and MUST NOT be confused — mixing them
  # silently reintroduces a WPA-inflation bug:
  #
  #   match_reached_et  PER-MATCH  (same for every row of a match) — did this
  #                     match go to ET at all? Drives the time DENOMINATOR.
  #   is_extra_time     PER-EVENT  (per row) — is THIS action in an ET period?
  #                     The model FEATURE.
  #
  # They differ within one match: a regulation pass in a match that later went
  # to ET has match_reached_et == TRUE but is_extra_time == 0.
  #
  # The denominator is decided PER MATCH on purpose. A fixed 5400 cap would
  # clamp every ET action to time_remaining == 0 — telling the model the match
  # is over for the full 30 min of ET, making each ET swing read as
  # near-decisive (the PSG-Arsenal WPA-inflation symptom). Widening to 7200 for
  # ALL matches instead leaves a regulation full-time whistle at 0.25,
  # deflating real late-game WPA. Per-match avoids both.
  #
  # ⚠ Do NOT swap in is_extra_time here: a per-EVENT denominator would give
  # regulation rows 5400 and ET rows 7200 WITHIN THE SAME MATCH, producing a
  # discontinuous jump in time_remaining at the 90' boundary (~0.01 -> 0.25) —
  # a fake WPA spike at exactly the moment knockouts are decided.
  #
  # Shootout events (period_id >= 5) are dropped upstream in
  # convert_opta_to_spadl(), so they never reach here.
  dt[, match_reached_et := any(period_id %in% OPTA_EXTRA_TIME_PERIODS), by = match_id]
  dt[, match_seconds := data.table::fifelse(match_reached_et,
                                            EXTRA_TIME_SECONDS, REGULATION_SECONDS)]
  if (isTRUE(use_stoppage_time) && "est_match_remaining_sec" %in% names(dt)) {
    dt[, time_remaining := pmin(1, pmax(0, as.numeric(est_match_remaining_sec) / match_seconds))]
    dt[, time_elapsed_frac := 1 - time_remaining]
  } else {
    dt[, time_remaining := pmax(0, (match_seconds - time_seconds)) / match_seconds]
    dt[, time_elapsed_frac := pmin(time_seconds / match_seconds, 1)]
  }
  # Per-event ET indicator (the model feature): 1 for periods 3-4, else 0. Lets
  # the model learn ET-specific dynamics (every chance suddenly decisive,
  # fatigue) rather than extrapolating the regulation curve.
  dt[, is_extra_time := as.integer(period_id %in% OPTA_EXTRA_TIME_PERIODS)]
  # NOTE: time_in_half_remaining is deliberately NOT a WP feature — validation
  # (2026-06-18) found it dead in WP (Gain 0.0016). It IS used by the EPV model
  # (epv_features.R), where it's marginal but kept.
  # Drop the per-match scratch columns so they can't leak downstream and be
  # mistaken for the per-event feature. time_remaining/time_elapsed_frac/
  # is_extra_time carry all the signal the model needs from here.
  dt[, c("match_reached_et", "match_seconds") := NULL]

  # --- Score state ---
  # Detect goals: action_type == "shot" & result == "success" in SPADL
  dt[, is_goal := as.integer(action_type == "shot" & result == "success")]

  # Opta logs an own goal (qualifier 28 -> is_own_goal, parsed in
  # parse_opta_qualifiers()/convert_opta_to_spadl()) under the OWN-SCORER's
  # team, but the scoreboard credit belongs to the OPPOSING team. Flip is_home
  # for goal attribution only (is_home itself, used elsewhere as a
  # possession/team feature, is untouched) -- otherwise every own-goal match
  # has the goal on the wrong side of score_diff/margin_poss/xmargin
  # (H2-OG-WP). Missing is_own_goal (e.g. a stale cached SPADL) falls back to
  # crediting the scoring player's own team and warns loudly.
  if (!"is_own_goal" %in% names(dt)) {
    cli::cli_warn("is_own_goal column not found - WP score state cannot flip own-goal attribution (H2-OG-WP)")
    dt[, is_own_goal := FALSE]
  }
  dt[, goal_credit_is_home := data.table::fifelse(
    as.logical(is_own_goal) %in% TRUE, is_home == 0L, is_home == 1L
  )]

  # Cumulative goals per team per match
  dt[, home_goal := as.integer(is_goal == 1L & goal_credit_is_home)]
  dt[, away_goal := as.integer(is_goal == 1L & !goal_credit_is_home)]
  dt[, cum_home_goals := cumsum(home_goal) - home_goal, by = match_id]
  dt[, cum_away_goals := cumsum(away_goal) - away_goal, by = match_id]
  dt[, score_diff := cum_home_goals - cum_away_goals]  # from home perspective

  # --- POSSESSION-POV convention ---
  # Everything from here on is from the possession team's perspective. The
  # model predicts P(possession_team wins match), not P(home wins). is_home
  # becomes a home-advantage feature. xmargin and wp_label follow naturally:
  #
  #   margin_poss = possession_team_score - opponent_score  (sign follows poss)
  #   epv is already possession-POV (positive = possessor about to score)
  #   xmargin = margin_poss + epv   (no sign flipping needed -- both poss-POV)
  #   wp_label = did possession_team win? (1 / 0.5 / 0)
  #
  # Benefits: (1) no sym-flip needed -- both home and away possession actions
  # naturally appear in training, (2) EPV and WP now share the same reference
  # frame, (3) home_advantage is a clean feature not a perspective question.
  dt[, margin_poss := data.table::fifelse(is_home == 1L,
                                          cum_home_goals - cum_away_goals,
                                          cum_away_goals - cum_home_goals)]
  if ("epv" %in% names(dt)) {
    dt[, xmargin := margin_poss + epv]
  } else {
    cli::cli_warn("epv column not found - xmargin falls back to margin_poss")
    dt[, xmargin := as.numeric(margin_poss)]
  }

  # --- xG state ---
  # Cumulative xG differential (if xg column available)
  if ("xg" %in% names(dt)) {
    dt[, home_xg_action := data.table::fifelse(is_home == 1L & action_type == "shot",
                                                xg, 0)]
    dt[, away_xg_action := data.table::fifelse(is_home == 0L & action_type == "shot",
                                                xg, 0)]
    dt[, cum_home_xg := cumsum(home_xg_action), by = match_id]
    dt[, cum_away_xg := cumsum(away_xg_action), by = match_id]
    dt[, xg_diff := cum_home_xg - cum_away_xg]
  } else {
    cli::cli_warn("xg column not found - WP model will operate without xG differential")
    dt[, xg_diff := 0]
  }

  # --- Red card state (if available) ---
  if ("red_card_team_id" %in% names(dt)) {
    # Resolve each dismissal against home_team_id directly (independent of
    # which team performed the first action after the red card). Supports
    # multiple simultaneous dismissals separated by ";".
    dt[, `:=`(home_red = 0L, away_red = 0L)]
    rc_idx <- which(!is.na(dt$red_card_team_id) & nzchar(dt$red_card_team_id))
    if (length(rc_idx) > 0L) {
      ht_vec <- as.character(dt$home_team_id[rc_idx])
      rt_vec <- as.character(dt$red_card_team_id[rc_idx])
      h_inc <- integer(length(rc_idx))
      a_inc <- integer(length(rc_idx))
      for (ii in seq_along(rc_idx)) {
        tms <- strsplit(rt_vec[ii], ";", fixed = TRUE)[[1L]]
        h_inc[ii] <- sum(tms == ht_vec[ii])
        a_inc[ii] <- sum(tms != ht_vec[ii])
      }
      dt$home_red[rc_idx] <- h_inc
      dt$away_red[rc_idx] <- a_inc
    }
    dt[, red_cards_home := cumsum(home_red), by = match_id]
    dt[, red_cards_away := cumsum(away_red), by = match_id]
    dt[, red_card_diff := red_cards_home - red_cards_away]
  } else if ("red_card" %in% names(dt)) {
    dt[, home_red := as.integer(red_card > 0L & is_home == 1L)]
    dt[, away_red := as.integer(red_card > 0L & is_home == 0L)]
    dt[, red_cards_home := cumsum(home_red), by = match_id]
    dt[, red_cards_away := cumsum(away_red), by = match_id]
    dt[, red_card_diff := red_cards_home - red_cards_away]
  } else {
    dt[, `:=`(red_cards_home = 0L, red_cards_away = 0L, red_card_diff = 0L)]
  }

  # --- Period ---
  dt[, is_second_half := as.integer(period_id == 2L)]

  # --- Add training labels (possession-POV) ---
  # wp_label = did the POSSESSION team win the match? Not "did home win".
  # For home-possession action: label = (home won ? 1 : lost ? 0 : 0.5)
  # For away-possession action: label = (away won ? 1 : lost ? 0 : 0.5)
  # Draw is 0.5 either way. This is what the possession-POV model predicts.
  if (!is.null(match_results)) {
    mr <- data.table::as.data.table(match_results)
    dt[mr, `:=`(home_goals = i.home_goals, away_goals = i.away_goals), on = "match_id"]
    dt[, wp_label := data.table::fcase(
      home_goals == away_goals, WP_DRAW_VALUE,
      is_home == 1L & home_goals > away_goals, 1,
      is_home == 1L & home_goals < away_goals, 0,
      is_home == 0L & away_goals > home_goals, 1,
      is_home == 0L & away_goals < home_goals, 0
    )]
  }

  # Select feature columns. score_diff (home-POV) and margin_poss (possession-POV)
  # both surfaced -- training uses xmargin, downstream may want score_diff for
  # compatibility.
  # #92: keep standalone `epv` (the fractional in-possession threat) alongside
  # `xmargin`. xmargin = margin_poss + epv is dominated by the integer
  # margin_poss, so trees never split inside the epv band -> live threat never
  # moves WP. Surfacing epv as its own feature lets the model split the threat
  # band independently. epv may be absent (warned upstream); intersect drops it.
  # Time-damped game-state features: the WP response to lead/threat should scale
  # with how much of the game has elapsed (a 1-goal lead at min 5 is worth far
  # less than at min 85). Validated 2026-06-19 (Big-5, held-out): at the shallow
  # depth-2 WP config these REPLACE raw xmargin/epv and cut early-game
  # overconfidence ~3x (ECE 0.0096 -> 0.0070) with no discrimination loss.
  # Additive here (raw forms retained); the trainer chooses which set to use.
  if (all(c("xmargin", "time_elapsed_frac") %in% names(dt)))
    dt[, xmargin_x_time := xmargin * time_elapsed_frac]
  if (all(c("epv", "time_elapsed_frac") %in% names(dt)))
    dt[, epv_x_time := epv * time_elapsed_frac]

  feature_cols <- c("match_id", "action_id", "team_id", "player_id", "player_name",
                     "action_type", "time_seconds", "period_id",
                     "time_remaining", "time_elapsed_frac",
                     "score_diff", "margin_poss", "xmargin", "epv",
                     "xmargin_x_time", "epv_x_time",
                     "xg_diff", "red_card_diff",
                     "is_home", "is_second_half", "is_extra_time", "is_goal")
  if ("wp_label" %in% names(dt)) feature_cols <- c(feature_cols, "wp_label")

  # Keep additional columns needed for WPA computation and chain joins (original_event_id).
  # Preserve man-count columns (perm_man_diff / temp_man_diff / man_diff) if present
  # on chains for diagnostics, while keeping WP's red_card_diff strictly permanent.
  keep_cols <- intersect(
    c(feature_cols, "red_cards_home", "red_cards_away",
      "red_card", "red_card_team_id", "red_card_player_id",
      "perm_man_diff", "temp_man_diff", "man_diff", "gk_red_diff",
      "stoppage_announced_sec", "est_period_remaining_sec", "est_match_remaining_sec",
      "original_event_id", "result", "home_team_id",
      "receiver_player_id", "receiver_player_name",
      "receiver_team_id", "player_credit", "epv_delta"),
    names(dt)
  )

  out <- dt[, ..keep_cols]
  if (!is.null(rc_ev_attr)) data.table::setattr(out, "red_card_events", rc_ev_attr)
  out
}


#' Train a win probability model
#'
#' Fits an XGBoost model to predict match outcome (home win / draw / away win)
#' from in-match game state features. Uses \code{WP_DRAW_VALUE} (0.5) for draws
#' so the model predicts home's expected points fraction. Uses binary:logistic
#' (cross-entropy with fractional labels) for consistency with torp's AFL WP
#' training harness and natural \verb{[0,1]} output via sigmoid.
#'
#' Two-step training (matches torp::train_live_wp_xgb.R):
#'   1. 5-fold match-grouped xgb.cv with early_stopping_rounds=20 to find
#'      optimal nrounds
#'   2. Final xgb.train at the optimal round on all data
#'
#' @param wp_features Output of \code{\link{create_wp_features}} with
#'   \code{wp_label} column and \code{match_id} (for group-aware folds).
#' @param nrounds Maximum boosting rounds (default 500; early stopping
#'   typically halts well before).
#' @param max_depth Maximum tree depth (default 4).
#' @param eta Learning rate (default 0.05).
#' @param nfolds Number of CV folds (default 5).
#' @param min_child_weight Minimum sum of instance weight needed in a leaf
#'   (default 50; higher values regularize against overfitting to rare
#'   game states).
#' @param feature_names Character vector of feature columns to train on. If
#'   \code{NULL} (default), uses the base set (\code{time_remaining},
#'   \code{xmargin}, \code{epv}, \code{xg_diff}, \code{red_card_diff},
#'   \code{is_home}, \code{is_second_half}, \code{is_extra_time}). Pass the
#'   depth-2 time-interacted set (\code{xmargin_x_time}/\code{epv_x_time} in
#'   place of \code{xmargin}/\code{epv}) to use the validated best-calibration
#'   configuration. Missing columns are silently dropped via \code{intersect()}.
#' @param objective xgboost objective (default \code{"binary:logistic"}).
#'   \code{"reg:squarederror"} minimizes Brier score directly (lower ECE) but
#'   can predict slightly outside \verb{[0,1]}, so downstream serving must clamp.
#' @param early_stopping_rounds Stop CV if logloss hasn't improved in this
#'   many rounds (default 20).
#' @param seed Random seed for reproducibility (default 42).
#' @param ... Additional parameters passed to \code{xgboost::xgb.train()}.
#'
#' @return A list with:
#'   \describe{
#'     \item{model}{Trained xgboost model object}
#'     \item{feature_names}{Character vector of feature column names}
#'     \item{cv_logloss}{Best CV logloss (held-out mean)}
#'     \item{optimal_nrounds}{The nrounds selected by early stopping}
#'   }
#'
#' @family win probability
#' @export
train_wp_model <- function(wp_features, nrounds = 500L, max_depth = 4L,
                            eta = 0.05, nfolds = 5L, min_child_weight = 50L,
                            feature_names = NULL, objective = "binary:logistic",
                            early_stopping_rounds = 20L, seed = 42L, ...) {
  if (!requireNamespace("xgboost", quietly = TRUE)) {
    cli::cli_abort("Package {.pkg xgboost} required for WP model training")
  }

  rc_ev_attr <- attr(wp_features, "red_card_events")
  dt <- data.table::as.data.table(wp_features)

  if (!"wp_label" %in% names(dt)) {
    cli::cli_abort("wp_features must contain {.val wp_label} column (from create_wp_features with match_results)")
  }
  if (!"match_id" %in% names(dt)) {
    cli::cli_abort("wp_features must contain {.val match_id} column (for match-grouped CV folds)")
  }

  # xmargin (score_diff + signed EPV) replaces score_diff -- collapses to a
  # single composite feature rather than asking the model to discover the
  # interaction. Kept score_diff out of the training set on purpose: xmargin
  # subsumes it when EPV=0, so keeping both would mostly be redundant.
  #
  # #92: `epv` is added as a STANDALONE feature alongside `xmargin`. xmargin's
  # fractional EPV component is dead -- the integer margin_poss dominates the
  # composite, so the trees never split inside the sub-1.0 epv band and live
  # threat never moves WP. A separate epv feature lets the model split the
  # threat band on its own. (intersect() drops it if upstream had no epv.)
  # Default = the #92 base set. Pass `feature_names` to use the depth-2 time-
  # interacted set: replace xmargin/epv with xmargin_x_time/epv_x_time (validated
  # 2026-06-19 best calibration + gentlest slope).
  if (is.null(feature_names)) {
    feature_names <- c("time_remaining",
                        "xmargin", "epv", "xg_diff",
                        "red_card_diff", "is_home", "is_second_half",
                        "is_extra_time")
  }
  feature_names <- intersect(feature_names, names(dt))

  # Filter to valid rows (non-NA label)
  dt <- dt[!is.na(wp_label)]

  # No sym-flip needed under possession-POV convention: training data already
  # contains both home-possession and away-possession actions naturally. Every
  # match contributes ~700 home-possession rows and ~700 away-possession rows,
  # so the symmetry is built into the data distribution. Monotonicity + data
  # symmetry emerges from the natural feature structure, not from a hack.

  mat <- as.matrix(dt[, ..feature_names])
  label <- dt$wp_label
  match_ids <- dt$match_id

  dtrain <- xgboost::xgb.DMatrix(data = mat, label = label)

  # Match-grouped CV folds: keep all rows of the same match in the same fold
  # so we don't leak match-level signal across train/test.
  unique_matches <- unique(match_ids)
  set.seed(seed)
  match_fold <- sample(rep(seq_len(nfolds), length.out = length(unique_matches)))
  names(match_fold) <- unique_matches
  row_fold <- match_fold[match_ids]
  folds <- lapply(seq_len(nfolds), function(k) which(row_fold == k))

  # Monotonicity constraint on xmargin: WP must be non-decreasing in xmargin.
  # Prevents the trees from producing wrong-direction splits (e.g. "higher
  # xmargin -> lower WP in some leaf"). Order matches feature_names.
  mono_vec <- rep(0L, length(feature_names))
  names(mono_vec) <- feature_names
  # +1 on all game-state features (raw or time-interacted): more lead / more
  # in-possession threat must not LOWER the possessor's WP (all possession-POV).
  for (f in c("xmargin", "epv", "xmargin_x_time", "epv_x_time"))
    if (f %in% feature_names) mono_vec[f] <- 1L
  mono_str <- paste0("(", paste(mono_vec, collapse = ","), ")")

  # reg:squarederror minimises Brier (a proper calibration-rewarding rule) and
  # validated ~38% lower ECE than binary:logistic for WP (2026-06-19); it can
  # predict slightly outside [0,1], so SERVING must clamp. CV metric follows.
  eval_metric <- if (grepl("squarederror", objective)) "rmse" else "logloss"
  params <- list(
    booster = "gbtree",
    objective = objective,
    eval_metric = eval_metric,
    tree_method = "hist",
    max_depth = max_depth,
    eta = eta,
    subsample = 0.8,
    colsample_bytree = 0.8,
    min_child_weight = min_child_weight,
    monotone_constraints = mono_str,
    ...
  )

  cli::cli_alert_info("Running {nfolds}-fold match-grouped CV...")
  set.seed(seed)
  cv_result <- xgboost::xgb.cv(
    params = params,
    data = dtrain,
    nrounds = nrounds,
    folds = folds,
    early_stopping_rounds = early_stopping_rounds,
    print_every_n = 25L,
    verbose = 1
  )

  metric_col <- paste0("test_", eval_metric, "_mean")
  optimal_nrounds <- which.min(cv_result$evaluation_log[[metric_col]])
  best_logloss <- min(cv_result$evaluation_log[[metric_col]])
  cli::cli_alert_info("Optimal nrounds: {optimal_nrounds}, CV logloss: {round(best_logloss, 6)}")

  set.seed(seed)
  model <- xgboost::xgb.train(
    params = params,
    data = dtrain,
    nrounds = optimal_nrounds,
    verbose = 0
  )

  cli::cli_alert_success("Trained WP model on {nrow(mat)} actions ({length(unique_matches)} matches) -- optimal nrounds={optimal_nrounds}, CV logloss={round(best_logloss, 6)}")

  list(
    model = model,
    feature_names = feature_names,
    cv_logloss = best_logloss,
    optimal_nrounds = optimal_nrounds
  )
}


#' Predict win probability
#'
#' Scores each action's game state with win probability using a trained model.
#'
#' @param wp_model Output of \code{\link{train_wp_model}} or
#'   \code{\link{train_wp_structural}} (dispatched to
#'   \code{\link{predict_wp_structural}}).
#' @param wp_features SPADL features from \code{\link{create_wp_features}}
#'   (plus \code{elo_diff} from \code{\link{add_wp_match_elo}} for a structural
#'   model).
#' @param team_agnostic Structural models only: score with the Elo gap set to 0.
#'
#' @return Numeric vector of win probabilities for the team performing each
#'   action (possession POV), same length as \code{nrow(wp_features)}.
#'
#' @family win probability
#' @export
predict_wp <- function(wp_model, wp_features, team_agnostic = FALSE) {
  if (!requireNamespace("xgboost", quietly = TRUE)) {
    cli::cli_abort("Package {.pkg xgboost} required for WP prediction")
  }
  if (.is_wp_structural(wp_model)) {
    return(predict_wp_structural(wp_model, wp_features, team_agnostic = team_agnostic))
  }
  if (.is_wp_structural_3way(wp_model)) {
    return(predict_wp_structural_3way(wp_model, wp_features, team_agnostic = team_agnostic)$wp)
  }
  if (isTRUE(team_agnostic)) {
    cli::cli_abort("{.arg team_agnostic} needs a structural WP model ({.fn train_wp_structural}); this model has no strength input.")
  }

  rc_ev_attr <- attr(wp_features, "red_card_events")
  dt <- data.table::as.data.table(wp_features)
  feature_names <- wp_model$feature_names
  mat <- as.matrix(dt[, ..feature_names])

  preds <- predict(wp_model$model, mat)

  # The clamp below silently turns out-of-range values into 0 or 1, which
  # would hide a future model regression (e.g. accidentally saved with
  # binary:logitraw / objective swapped to score-margin, etc.). Warn when
  # >0.1% of predictions are substantially outside [0, 1] -- that signals
  # the model is not producing probabilities anymore.
  out_of_range_frac <- mean(preds < -0.01 | preds > 1.01)
  if (out_of_range_frac > 0.001) {
    cli::cli_warn(c(
      "{round(100 * out_of_range_frac, 2)}% of WP predictions are outside [0, 1] ",
      "({round(min(preds), 2)} to {round(max(preds), 2)}). Model may be returning ",
      "logits or some other scale rather than probabilities. Inspect ",
      "{.code wp_model$model$params$objective} -- expected {.val binary:logistic}."
    ))
  }
  # Clamp to [0, 1]
  pmax(pmin(preds, 1), 0)
}


#' Add win probability and WPA to SPADL data
#'
#' Adds \code{wp} (model's possession-POV win probability at each action
#' — P(team that performed the action wins the match)) and \code{wpa}
#' (change in the acting team's win probability between the current and
#' the next event) columns.
#'
#' WPA delta accounts for possession switches:
#' \itemize{
#'   \item Same team in possession at t+1 (\code{team_id_next == team_id}):
#'     \code{wpa = wp_next - wp} — both values are P(same team wins)
#'   \item Possession switched at t+1: \code{wp_next} is P(other team wins),
#'     so from the t-team's POV the post-event probability is
#'     \code{(1 - wp_next)}, giving \code{wpa = (1 - wp_next) - wp}
#' }
#'
#' Pre-2026-05-29 implementation took raw \code{wp_next - wp} deltas
#' which silently inflated WPA ~30x once the model was retrained to
#' possession-POV (see \code{C:/dev/pannaverse/panna/debug/demo_wpa_logic.R}
#' for a worked example). Mirrors torpverse's \code{add_variables.R}
#' case_when on \code{team_id_next} vs \code{team_id_mdl}.
#'
#' WPA is centered per-match (\code{wpa - mean(wpa, na.rm=TRUE)} by
#' \code{match_id}) to remove model-calibration bias.
#'
#' @param wp_features SPADL features with WP model features. MUST contain:
#'   \itemize{
#'     \item \code{match_id} — match identifier for centering + shift bounds
#'     \item \code{team_id} — acting team (load-bearing for the WPA POV pivot
#'       on \code{team_id_next})
#'     \item \code{is_home} — POV indicator (currently unused but reserved)
#'     \item \code{wp_label} — last-action fallback target
#'     \item plus the feature columns the model was trained on
#'   }
#'   Missing \code{team_id} silently produces wrong WPA via the
#'   case_when on \code{team_id_next == team_id} — see WPA scale regression
#'   retro at \code{CLAUDE_TODO_WPA_SCALE_REGRESSION.md}.
#' @param wp_model Trained WP model from \code{\link{train_wp_model}}.
#'   Predictions are clamped to \code{[0, 1]} by \code{\link{predict_wp}}.
#' @param centre Centre WPA per match (default \code{TRUE}, unchanged). Pass
#'   \code{FALSE} for the raw change, whose match total is the result minus the
#'   opening win chance -- what \code{\link{wpa_build_ledger}} needs.
#' @param team_agnostic Structural models only: score as if both teams were
#'   equally strong (Elo gap 0), the site's team-agnostic WPA view. Passed to
#'   \code{\link{predict_wp}}.
#'
#' @return The input data.table with added \code{wp} (possession-POV
#'   probability) and \code{wpa} (acting-team-POV delta) columns.
#'
#' @family win probability
#' @export
add_wp_vars <- function(wp_features, wp_model, centre = TRUE, team_agnostic = FALSE) {
  required <- c("match_id", "team_id", "is_home", "wp_label")
  missing <- setdiff(required, names(wp_features))
  if (length(missing) > 0L) {
    stop(sprintf("add_wp_vars: wp_features missing required column(s): %s",
                 paste(missing, collapse = ", ")), call. = FALSE)
  }
  rc_ev_attr <- attr(wp_features, "red_card_events")
  dt <- data.table::as.data.table(wp_features)

  # The WP model predicts P(possession team wins) — so `wp` at event t
  # is always from the acting team's POV. WPA = how the acting-team-at-t's
  # win probability changed by the next event.
  #
  # Two cases:
  #   (a) Same team still in possession at t+1 -> `wp_next` is from the
  #       same POV, so direct delta is correct: wpa = wp_next - wp
  #   (b) Possession switched at t+1 -> `wp_next` is P(other team wins),
  #       so from acting-team-at-t's POV the post-event probability is
  #       (1 - wp_next), giving wpa = (1 - wp_next) - wp
  #
  # This mirrors torp's add_variables.R lines 122-124 which uses the same
  # possession-POV pattern. The PRE-2026-05-29 implementation used raw
  # `wp_next - wp` deltas (case-a only), which silently produced ~0.7
  # WPA swings every possession switch -> 30x season-WPA inflation when
  # the new possession-POV model went live with step 10b on 2026-05-29.
  if (.is_wp_structural(wp_model)) {
    comp <- predict_wp_structural(wp_model, dt, team_agnostic = team_agnostic,
                                  return_components = TRUE)
    dt[, wp := comp$wp]
    dt[, wp_goal_value := comp$wp_goal_value]
  } else {
    dt[, wp := predict_wp(wp_model, dt, team_agnostic = team_agnostic)]
  }

  dt[, wp_next       := data.table::shift(wp, type = "lead"),      by = match_id]
  dt[, team_id_next  := data.table::shift(team_id, type = "lead"), by = match_id]

  # Last action in match: fall back to wp_label (also possession-POV;
  # 1 if acting team won the match). team_id_next defaults to current
  # team_id so the case-a (same-team) branch applies cleanly.
  if ("wp_label" %in% names(dt)) {
    dt[is.na(wp_next),      wp_next      := wp_label]
  } else {
    dt[is.na(wp_next),      wp_next      := wp]  # no change at end
  }
  dt[is.na(team_id_next), team_id_next := team_id]

  # WPA from the acting-team-at-t's perspective.
  # Positive = good for the team that acted at event t.
  dt[, wpa := data.table::fifelse(
    team_id_next == team_id,
    wp_next - wp,
    (1 - wp_next) - wp
  )]

  # Center WPA per match so it sums to zero (removes WP model calibration bias).
  # centre = FALSE keeps the raw change, whose match total is (result - opening
  # win chance): the identity wpa_build_ledger() conserves (panna#273).
  if (isTRUE(centre)) dt[, wpa := wpa - mean(wpa, na.rm = TRUE), by = match_id]

  # Clean up internal columns
  dt[, c("wp_next", "team_id_next") := NULL]
  if (!is.null(rc_ev_attr)) data.table::setattr(dt, "red_card_events", rc_ev_attr)

  dt
}


# ============================================================================
# Model persistence
# ============================================================================

#' Save WP model
#'
#' @param wp_model WP model from \code{\link{train_wp_model}}.
#' @param path Directory to save. If NULL, uses \code{pannadata/data/opta/models/}.
#'
#' @return Invisibly returns the file path.
#' @family win probability
#' @export
save_wp_model <- function(wp_model, path = NULL) {
  if (is.null(path)) {
    path <- file.path(opta_data_dir(), "models")
  }
  dir.create(path, showWarnings = FALSE, recursive = TRUE)

  model_path <- file.path(path, "wp_model.rds")
  saveRDS(wp_model, model_path)

  cli::cli_alert_success("Saved WP model to {model_path}")
  invisible(model_path)
}


#' Load WP model
#'
#' Resolution order, matching load_epv_model() / load_xpass_model():
#'   1. Explicit \code{path} (if supplied and the file exists)
#'   2. pannamodels package (preferred — distributes wp_model via the
#'      `epv` release tag, downloaded + cached on first call)
#'   3. Local fallback at \code{pannadata/data/opta/models/wp_model.rds}
#'
#' @param path Directory to load from. If NULL, tries pannamodels first
#'   then falls back to \code{pannadata/data/opta/models/}.
#'
#' @return WP model list (model + feature_names).
#' @family win probability
#' @export
load_wp_model <- function(path = NULL) {
  # 1. Explicit path: hard requirement if supplied. A caller passing
  # `path = "/my/training/output"` because they want THAT model is silently
  # ignored if we fall through to pannamodels — wrong UX. Abort if the
  # caller's explicit path doesn't exist rather than substituting a
  # different model.
  if (!is.null(path)) {
    model_path <- file.path(path, "wp_model.rds")
    if (!file.exists(model_path)) {
      cli::cli_abort(c(
        "WP model not found at explicit path: {.file {model_path}}",
        "i" = "Drop the {.arg path} argument to fall back to pannamodels + local."
      ))
    }
    .report_model_provenance("WP", model_path, "explicit path")
    return(readRDS(model_path))
  }

  # 2. Try pannamodels (the canonical distribution)
  if (requireNamespace("pannamodels", quietly = TRUE)) {
    model <- .load_from_pannamodels("wp_model")
    if (!is.null(model)) {
      .report_model_provenance("WP", NULL, "pannamodels package")
      return(model)
    }
  }

  # 3. Local fallback
  default_path <- file.path(opta_data_dir(), "models", "wp_model.rds")
  if (file.exists(default_path)) {
    .report_model_provenance("WP", default_path, "local pannadata fallback")
    return(readRDS(default_path))
  }

  cli::cli_abort(c(
    "WP model not found.",
    "i" = "Install pannamodels: devtools::install_github('peteowen1/pannamodels')",
    "i" = "Or train locally: source('data-raw/epv/05_train_wp_model.R')"
  ))
}
