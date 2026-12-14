# EPV Net Goals ledger
#
# Allocates each action's `epv_delta` to players so that, summed over a match,
# the home total minus the away total equals the goal difference.
#
# Design and evidence: docs/plans/EPV-NET-GOALS.md (measurement) and
# docs/plans/EPV-NET-GOALS-RULES.md (the rules). Method deliberately mirrors
# torpverse's net points -- see torpverse/docs/plans/EPV-V4-CREDIT-RULES.md.
#
# This is a NEW entry point. It does not replace assign_epv_credit() or
# aggregate_player_game_epv(); production is untouched until a gate says
# otherwise.

#' @importFrom data.table data.table as.data.table setDT setorder shift .SD .N
#'   .I := fifelse setnames rbindlist %chin% copy setkey nafill
NULL


# =============================================================================
# CONSTANTS
# =============================================================================

#' Opta types that are dropped from SPADL but still name a player who caused a
#' possession change
#'
#' `convert_opta_to_spadl()` removes `OPTA_NON_GAMEPLAY_TYPES` before
#' `calculate_action_epv()` computes its `shift(..., type = "lead")`, so the
#' ledger's idea of "who was next" steps over every dropped row. Measured on ENG
#' 2024-2025: 92,808 of 639,507 events dropped, **60,535 of them sitting exactly
#' on a possession change** (160.6 a match). Torp paid for the same defect --
#' adjacency computed after filtering silently rewrote who did what while every
#' conservation assertion stayed green.
#'
#' These nine types are the ones worth seeing. Each names a player, and each
#' sits on a possession change often enough to matter. Everything else that is
#' filtered (deleted events, substitutions, cards, period markers, formation
#' changes) is a marker with no attribution content and stays invisible.
#'
#' Counts are ENG 2024-2025, "on change" = the surviving rows either side belong
#' to different teams. **The table below is the named-player subset**: its "on
#' change" column sums to 43,241 of the 60,535, the remaining 17,294 being
#' markers (deleted events, substitutions, cards, period boundaries) that also
#' sit on a possession change but name nobody worth paying.
#'
#' | id | name              |      n | on change |
#' |----|-------------------|--------|-----------|
#' |  5 | Ball Out          | 35,860 |    30,934 |
#' |  6 | Corner Awarded    |  7,766 |     6,328 |
#' | 74 | Blocked Pass      |  5,421 |     1,844 |
#' |  2 | Offside Pass      |  1,264 |     1,027 |
#' | 55 | Offside Provoked  |  1,264 |     1,020 |
#' | 45 | Challenge         |  5,908 |       869 |
#' | 56 | Shield Ball Opp   |    462 |       431 |
#' | 51 | Error             |    634 |       413 |
#' | 59 | Keeper Sweeper    |    463 |       375 |
#'
#' @keywords internal
NG_ATTRIBUTION_TYPES <- c(
  2L,   # Offside Pass     - the defensive line won the ball
  5L,   # Ball Out         - names who conceded the throw-in
  6L,   # Corner Awarded   - names who conceded the corner
  45L,  # Challenge        - a named contest
  51L,  # Error            - a named mistake causing a turnover
  55L,  # Offside Provoked - the mirror of 2
  56L,  # Shield Ball Opp  - shielding the ball out
  59L,  # Keeper Sweeper   - a keeper ball-win outside the box
  74L   # Blocked Pass     - a named defensive ball-win
)

# Why the type ids above are trusted by number, not by comment.
#
# OPTA_NON_GAMEPLAY_TYPES and OPTA_TYPE_NAMES disagree on several ids: 51 is
# commented "Delay of Play" but names "Error"; 55 is commented "Temp Goal" but
# names "Offside Provoked". Some of that mislabelling is already flagged in
# spadl_conversion.R, some is not. The ids above were chosen from measured
# behaviour -- how often each sits on a possession change -- not from either
# label, and ng_build_adjacency() reports the names it actually sees so a future
# reader can check rather than trust.


# =============================================================================
# STEP 1 -- FULL-STREAM ADJACENCY
# =============================================================================

#' Build a full-stream adjacency table
#'
#' Answers "what happened next" from the **complete** Opta event stream, before
#' any SPADL filtering, and returns it keyed on `event_id` so the ledger can join
#' it to SPADL actions via `original_event_id`.
#'
#' Nothing about the EPV model changes: `convert_opta_to_spadl()`, the chains,
#' the features and `calculate_action_epv()` all keep seeing exactly what they
#' see today. Only the ledger's view of "who was next" is corrected. This is
#' deliberate -- moving the filter itself would shift the model's inputs and
#' every measurement taken against them.
#'
#' @param events Raw Opta events, as returned by `load_opta_match_events()`.
#'   Needs `match_id`, `event_id`, `type_id`, `team_id`, `player_id`,
#'   `period_id`, `minute`, `second`.
#' @param verbose Print a summary of what the table found. Default `TRUE`.
#'
#' @return A data.table keyed on `match_id` + `event_id`, one row per event,
#'   with:
#'   \describe{
#'     \item{next_team_id}{team on the next *visible* event (attribution types
#'       and real actions; markers are skipped)}
#'     \item{next_player_id}{player on that event}
#'     \item{next_type_id}{its Opta type id}
#'     \item{gap_type_id}{if the next visible event is one of
#'       `NG_ATTRIBUTION_TYPES`, its id -- otherwise `NA`. This is the row SPADL
#'       drops and the ledger would otherwise step over.}
#'     \item{gap_player_id}{the player named on that dropped row}
#'     \item{true_possession_change}{next visible event belongs to the other
#'       team}
#'   }
#'
#' @family net_goals
#' @export
ng_build_adjacency <- function(events, verbose = TRUE) {
  dt <- data.table::as.data.table(events)

  req <- c("match_id", "event_id", "type_id", "team_id", "player_id",
           "period_id", "minute", "second")
  missing <- setdiff(req, names(dt))
  if (length(missing)) {
    cli::cli_abort("{.fn ng_build_adjacency} needs column{?s} {.val {missing}}.")
  }

  dt <- dt[, ..req]
  dt[, tsec := as.numeric(minute) * 60 + as.numeric(second)]

  # Break same-second ties by INPUT ROW ORDER (the feed order), exactly as
  # SPADL's stable setorder(match_id, period_id, time_seconds) does. event_id
  # is not feed order: on EPL 2025-26 it put the keeper's save BEFORE the shot
  # in 195 of 900 same-second shot/save pairs, row order in 2 (review R003).
  dt[, .ord := seq_len(.N)]
  data.table::setorder(dt, match_id, period_id, tsec, .ord)
  dt[, .ord := NULL]

  # A marker carries no attribution: it is neither a real action nor one of the
  # named-player drops worth seeing. Skipping markers is what makes "the next
  # event" mean "the next thing a player did".
  dt[, is_marker := !(type_id %in% NG_ATTRIBUTION_TYPES) &
       (type_id %in% OPTA_NON_GAMEPLAY_TYPES)]
  dt[, is_attrib := type_id %in% NG_ATTRIBUTION_TYPES]

  # Walk backwards filling each row with the next NON-marker row's fields.
  # data.table's `shift` cannot skip rows, so index the visible ones and map.
  dt[, vis_idx := cumsum(!is_marker)]
  vis <- dt[is_marker == FALSE,
            .(vis_idx, v_match = match_id, v_team = team_id,
              v_player = player_id, v_type = type_id, v_period = period_id)]

  # The next visible event is vis_idx + 1 for a marker, vis_idx + 1 for a
  # visible row too (its own entry is vis_idx, so the next is +1).
  dt[, nxt_vis := vis_idx + 1L]
  dt <- merge(dt, vis, by.x = "nxt_vis", by.y = "vis_idx",
              all.x = TRUE, sort = FALSE)

  # Never look across a match or a period boundary.
  same_scope <- !is.na(dt$v_match) & dt$v_match == dt$match_id &
    dt$v_period == dt$period_id
  dt[, `:=`(
    next_team_id   = fifelse(same_scope, v_team, NA_character_),
    next_player_id = fifelse(same_scope, v_player, NA_character_),
    next_type_id   = fifelse(same_scope, v_type, NA_integer_)
  )]

  dt[, true_possession_change :=
       !is.na(next_team_id) & !is.na(team_id) & next_team_id != team_id]

  # The gap: the next visible event is a row SPADL drops. That player caused the
  # possession change and today is paid nothing, while whoever follows the gap
  # reads as the ball winner.
  is_gap <- !is.na(dt$next_type_id) & dt$next_type_id %in% NG_ATTRIBUTION_TYPES
  dt[, `:=`(
    gap_type_id   = fifelse(is_gap, next_type_id, NA_integer_),
    gap_player_id = fifelse(is_gap, next_player_id, NA_character_)
  )]

  out <- dt[, .(match_id, event_id, type_id, team_id, player_id,
                period_id, tsec, is_marker, is_attrib,
                next_team_id, next_player_id, next_type_id,
                gap_type_id, gap_player_id, true_possession_change)]
  data.table::setkey(out, match_id, event_id)

  # Attach on-pitch red card events when qualifier_json is present so
  # ng_build_ledger() and wpa_build_ledger() can attribute red-card blame
  # directly to the sent-off player without extra caller plumbing.
  raw_ev <- data.table::as.data.table(events)
  if ("qualifier_json" %in% names(raw_ev)) {
    cards <- raw_ev[type_id == 17L]
    if (nrow(cards) > 0L) {
      is_red <- vapply(cards$qualifier_json, opta_qualifier_is_red, logical(1))
      reds <- cards[is_red %in% TRUE]
      if (nrow(reds) > 0L && "player_id" %in% names(reds)) {
        pid_chr <- as.character(reds$player_id)
        reds <- reds[!is.na(pid_chr) & nzchar(trimws(pid_chr))]
      }
      if (nrow(reds) > 0L) {
        sec_v <- if ("second" %in% names(reds)) as.numeric(reds$second) else rep(0, nrow(reds))
        per_v <- if ("period_id" %in% names(reds)) as.integer(reds$period_id) else rep(1L, nrow(reds))
        rc_dt <- data.table::data.table(
          match_id = as.character(reds$match_id),
          period_id = per_v,
          card_time = as.numeric(reds$minute) * 60 + sec_v,
          team_id = as.character(reds$team_id),
          player_id = as.character(reds$player_id)
        )
        rc_dt <- rc_dt[is.finite(card_time)]
        if (nrow(rc_dt) > 0L) {
          data.table::setorder(rc_dt, match_id, team_id, player_id, period_id, card_time)
          rc_dt <- rc_dt[, .SD[1L], by = .(match_id, team_id, player_id)]
          data.table::setattr(out, "red_cards", rc_dt[])
        }
      }
    }
  }

  if (isTRUE(verbose)) .ng_report_adjacency(out)

  out[]
}


#' Summarise what the adjacency table found
#'
#' Reports the names it actually saw rather than the ones the constants claim,
#' so a reader can check the ids in `NG_ATTRIBUTION_TYPES` against reality.
#'
#' @param adj Output of `ng_build_adjacency()`
#' @keywords internal
.ng_report_adjacency <- function(adj) {
  n_ev <- nrow(adj)
  n_mk <- sum(adj$is_marker)
  n_at <- sum(adj$is_attrib)
  n_gap <- sum(!is.na(adj$gap_type_id))

  cli::cli_alert_info(paste0(
    "Adjacency built over {format(n_ev, big.mark = ',')} events: ",
    "{format(n_mk, big.mark = ',')} marker{?s} skipped, ",
    "{format(n_at, big.mark = ',')} attribution row{?s} kept visible."))

  if (n_gap > 0) {
    nm <- OPTA_TYPE_NAMES[as.character(adj$gap_type_id[!is.na(adj$gap_type_id)])]
    tab <- sort(table(nm), decreasing = TRUE)
    top <- paste(sprintf("%s (%s)", names(tab),
                         format(as.integer(tab), big.mark = ",")),
                 collapse = ", ")
    cli::cli_alert_info(paste0(
      "{format(n_gap, big.mark = ',')} action{?s} followed by a dropped ",
      "named-player row: {top}"))
  }

  invisible(adj)
}


# =============================================================================
# STEP 2 -- THE LEDGER
# =============================================================================

#' Build the net goals ledger
#'
#' Turns per-action `epv_delta` into one payment row per (action, recipient), in
#' the **home-margin frame**: an away team's action is negated so a single number
#' conserves. Summed over a match, the payments equal the goal difference.
#'
#' The allocation at this stage is deliberately crude -- every row pays its whole
#' `epv_delta` to the acting player. That is obviously wrong about *who* and
#' provably right about *how much*, which makes it the one clean moment to assert
#' the identity: there is no rule for an error to hide behind, and nothing has
#' yet been forced toward a target. [ng_reconcile_margin()] does force one, at
#' the very end of the chain, and that is exactly why this assertion has to
#' happen HERE and stay here. Torp's suite passed 48 assertions against a ledger
#' with the away sign flipped because every test ran after its reconciler; this
#' function is the assertion point that avoids repeating that.
#'
#' Difficulty terms (the decision/surprise split, D-SHOT, defensive routing)
#' arrive in step 3 and only ever *subdivide* a row's `epv_delta`. They can never
#' change a match total.
#'
#' @param spadl_with_epv Output of `calculate_action_epv()`.
#' @param adj Output of `ng_build_adjacency()`. Optional: when supplied, the
#'   ledger uses the true next actor rather than SPADL's post-filter neighbour.
#'   12.01% of actions disagree, so leaving it out is a measurably different
#'   ledger, not a convenience.
#' @param fixtures Fixtures with `match_id`, `home_team_id`, `away_team_id`.
#'   Used only to pick the home frame, never to fit anything.
#' @param allocate Apply the credit and blame rules (`TRUE`, the default) or pay
#'   every row whole to its actor (`FALSE`). The crude mode exists so the
#'   identity can be asserted with no rule for an error to hide behind.
#' @param shares Output of `ng_shares()`. Ignored when `allocate = FALSE`.
#' @param convention `"team"` (the default, Pete 2026-09-21) allocates each
#'   action twice, once per side, so **each team** sums to its own goal
#'   difference -- +2 and -2 for a 3-1 win, zero across the match. That is the
#'   ESPN Net Points convention and what torp ships as of 1.7.0.
#'   `"margin"` allocates it once, split across both sides, so the **match**
#'   sums to the goal difference and team totals float. Its pools carry 17.4% of
#'   absolute ledger value against the team convention's 39.1%, because it never
#'   books the conceding half -- which is most of what nobody is named for. Kept
#'   for comparison.
#' @param lineups Optional lineups (`match_id`, `team_id`, `player_id`,
#'   `position`, `sub_off_minute`). Used to name each side's goalkeeper on the
#'   finish step of a shot that has no save row (a goal). Without it, that step
#'   goes to the defending side's pool.
#' @param shot_chain If `TRUE` (default), the row after a shot starts from 0,
#'   the shot's end, instead of the model's restart value, so no value appears
#'   between them unbooked (309 goals a season on ENG 2024-25). Needs `epv` on
#'   the actions; ignored without it.
#' @param shot_aftermath If `TRUE` (default), a shot is worth more than its xG:
#'   `xG + (1 - xG) * A`, where `A` is the expected value of the state after a
#'   shot that does not score (corners, rebounds, keeping the ball), fitted on
#'   the season's own non-goal shots. The row before the shot is repriced to
#'   match, and a non-goal shot ends at the real value of the next state
#'   rather than 0, so the next toucher no longer inherits it. The chain from 0
#'   (`shot_chain`) then applies after goals only. Needs `epv` on the actions.
#'   May also be a fit from an earlier build (`attr(pay, "shot_aftermath_fit")`)
#'   to price shots with that season's line -- for a single match, whose 20-odd
#'   shots are too few to fit one.
#' @param verbose Print a summary. Default `TRUE`.
#'
#' @return A data.table of payments, one row per (action, recipient):
#'   `match_id`, `action_id`, `player_id`, `team_id`, `is_home`, `role`,
#'   `play_type`, `value_home` (home-margin frame), `value_own` (the player's
#'   own frame, so positive is always good for him).
#'
#' @family net_goals
#' @export
ng_build_ledger <- function(spadl_with_epv, adj = NULL, fixtures,
                            allocate = TRUE, shares = ng_shares(),
                            convention = c("team", "margin"),
                            lineups = NULL, shot_chain = TRUE,
                            shot_aftermath = TRUE, penalty_credit = TRUE,
                            red_card_credit = TRUE,
                            verbose = TRUE) {
  convention <- match.arg(convention)
  dt <- data.table::as.data.table(spadl_with_epv)
  fx <- data.table::as.data.table(fixtures)[
    , .(match_id, home_team_id, away_team_id)]

  needed <- c("match_id", "action_id", "team_id", "player_id", "action_type",
              "epv_delta")
  # `result` is only needed once the rules run, but then it is essential: a
  # turnover requires a FAILED action, and defaulting it would quietly treat
  # every action as successful and pay no defender anything.
  if (isTRUE(allocate)) needed <- c(needed, "result")
  missing <- setdiff(needed, names(dt))
  if (length(missing)) {
    cli::cli_abort("{.fn ng_build_ledger} needs column{?s} {.val {missing}}.")
  }

  dt <- merge(dt, fx, by = "match_id", all.x = TRUE)
  n_nofx <- sum(is.na(dt$home_team_id))
  if (n_nofx > 0) {
    cli::cli_warn(paste0(
      "{format(n_nofx, big.mark = ',')} action{?s} in {uniqueN(dt[is.na(home_team_id)]$match_id)} ",
      "match{?es} have no fixture row and are dropped -- their match cannot be ",
      "framed or checked against a scoreline."))
    dt <- dt[!is.na(home_team_id)]
  }

  dt[, is_home := team_id == home_team_id]

  # PENALTY-WINNER CREDIT. Route penalty-winning decision value
  # (PENALTY_XG - epv_before) to the fouled player (penalty winner) and only
  # execution surprise (outcome - PENALTY_XG) to the penalty taker. Exact zero
  # change to match and team totals: (+d) + (-d) = 0. Works in both goal units
  # (scale = 1) and WP units (scale = shot_scale), and clears winner_id on
  # defensive-foul penalties even when shot epv is absent.
  if (isTRUE(penalty_credit)) {
    dt <- .ng_penalty_winner_credit(dt, verbose = verbose)
  }

  # THE SHOT CHAIN (Pete, 2026-09-23). A shot is valued at its xG and ends at 1
  # or 0, but the next row then RESTARTED from the model's own value for that
  # state, so the value between the shot's end and that restart was booked to
  # nobody: 337 goals of |value| on ENG 2024-2025, 4% of all value moved, most
  # of it on keeper-save rows. The row after a shot now starts from 0, the
  # shot's end, so a save that parries the ball to an attacker is charged the
  # whole rebound and the value runs unbroken. A shot after a shot keeps its own
  # xG start (a rebound shot is a new chance, priced by its own xG).
  aft_fit <- NULL
  if ((isTRUE(shot_aftermath) || is.list(shot_aftermath)) && !"epv" %in% names(dt)) {
    cli::cli_warn("{.arg shot_aftermath} needs {.field epv} on the actions; shots stay at their xG.")
  }
  if ((isTRUE(shot_aftermath) || is.list(shot_aftermath)) && "epv" %in% names(dt)) {
    r <- .ng_shot_aftermath(dt, fit = if (is.list(shot_aftermath)) shot_aftermath,
                            verbose = verbose)
    dt <- r$dt
    aft_fit <- r$fit
  }
  if (isTRUE(shot_chain) && "epv" %in% names(dt)) {
    data.table::setorder(dt, match_id, action_id)
    # With the aftermath on, a non-goal shot already ends where the next row
    # starts, so only the row after a GOAL restarts from 0.
    prev_ok <- if (!is.null(aft_fit)) c("goal") else c("goal", "other")
    n_dt <- nrow(dt)
    if (n_dt > 1L) {
      same_prev <- c(FALSE, dt$match_id[-1L] == dt$match_id[-n_dt])
      prev_at <- c(NA_character_, dt$action_type[-n_dt])
      prev_res <- c(NA_character_, dt$result[-n_dt])
      prev_shot_flag <- same_prev & (data.table::fcase(
        prev_at %in% "shot" & prev_res %in% "success", "goal",
        prev_at %in% "shot", "other", default = "none") %chin% prev_ok)
    } else {
      prev_shot_flag <- rep(FALSE, n_dt)
    }
    fix <- prev_shot_flag & dt$action_type != "shot" & is.finite(dt$epv) & is.finite(dt$epv_delta)
    dt[fix, epv_delta := epv + epv_delta]
    if (isTRUE(verbose)) {
      cli::cli_alert_info(
        "Shot chain: {format(sum(fix), big.mark = ',')} row{?s} after a shot now start from 0 ({round(sum(abs(dt$epv[fix])), 1)} goals that used to go unbooked).")
    }
  }

  # Each side's goalkeeper, for the finish step of a shot with no save row (a
  # goal). The keeper who played the most minutes -- a bench keeper can also be
  # listed as "Goalkeeper", so first-listed is not good enough -- and, if he was
  # substituted, the one substitute who came on at that minute (the feed lists
  # an incoming keeper as "Substitute", so that is the only way to find him).
  # Where it cannot be told, nobody is named and the blame goes to the pool.
  if (!is.null(lineups)) {
    lu <- data.table::as.data.table(lineups)
    if (all(c("match_id", "team_id", "player_id", "position") %in% names(lu))) {
      num <- function(v) suppressWarnings(as.numeric(v))
      if (!"minutes_played" %in% names(lu)) lu[, minutes_played := NA_real_]
      if (!"sub_off_minute" %in% names(lu)) lu[, sub_off_minute := NA_real_]
      if (!"sub_on_minute" %in% names(lu)) lu[, sub_on_minute := NA_real_]
      gk <- lu[position %chin% "Goalkeeper" & !(num(minutes_played) %in% 0),
               .(match_id, def_team_id = team_id, keeper_id = as.character(player_id),
                 mins = num(minutes_played), keeper_off = num(sub_off_minute))]
      data.table::setorder(gk, match_id, def_team_id, -mins, na.last = TRUE)
      gk <- unique(gk, by = c("match_id", "def_team_id"))
      gk[!(keeper_off > 0), keeper_off := NA_real_]
      subs <- lu[, .(match_id, def_team_id = team_id, keeper2 = as.character(player_id),
                     on = num(sub_on_minute))][on > 0]
      k2 <- merge(gk[!is.na(keeper_off), .(match_id, def_team_id, keeper_off)], subs,
                  by = c("match_id", "def_team_id"))[on == keeper_off]
      k2 <- k2[, .(keeper2 = if (.N == 1L) keeper2 else NA_character_), by = .(match_id, def_team_id)]
      gk <- merge(gk, k2, by = c("match_id", "def_team_id"), all.x = TRUE)
      dt[, def_team_id := data.table::fifelse(is_home, away_team_id, home_team_id)]
      dt <- merge(dt, gk[, .(match_id, def_team_id, keeper_id, keeper_off, keeper2)],
                  by = c("match_id", "def_team_id"), all.x = TRUE)
      if ("time_seconds" %in% names(dt)) {
        after <- !is.na(dt$keeper_off) & as.numeric(dt$time_seconds) / 60 > dt$keeper_off
        dt[after, keeper_id := keeper2]
      }
      dt[, c("def_team_id", "keeper_off", "keeper2") := NULL]
      data.table::setorder(dt, match_id, action_id)
    }
  }

  # Attach the true next actor where the caller supplied one. `original_event_id`
  # is SPADL's link back to the raw feed.
  if (!is.null(adj)) {
    if (!"original_event_id" %in% names(dt)) {
      cli::cli_abort(paste0(
        "{.arg adj} was supplied but {.field original_event_id} is missing from ",
        "{.arg spadl_with_epv}, so actions cannot be linked back to the raw feed."))
    }
    a <- data.table::as.data.table(adj)[
      , .(match_id, event_id, true_next_team = next_team_id,
          true_next_player = next_player_id, gap_type_id, gap_player_id,
          true_possession_change)]
    dt <- merge(dt, a, by.x = c("match_id", "original_event_id"),
                by.y = c("match_id", "event_id"), all.x = TRUE)
    # Match-rate guard (review R093). Every event in `adj` carries a non-NA
    # true_possession_change, so NA after the merge means the action found no
    # adjacency row. A failed join (id type/format drift, wrong league's adj)
    # would otherwise silently delete every named turnover. Penalty-shootout
    # rows (period 5) are outside the denominator.
    in_play <- if ("period_id" %in% names(dt)) !(dt$period_id %in% 5L) else rep(TRUE, nrow(dt))
    adj_hit <- if (any(in_play)) mean(!is.na(dt$true_possession_change[in_play])) else 1
    if (adj_hit < 0.5) {
      cli::cli_abort(c(
        "Adjacency join matched only {round(100 * adj_hit, 1)}% of {sum(in_play)} actions.",
        "x" = "Named turnovers would be silently dropped; {.arg adj} does not cover {.arg spadl_with_epv} (match_id / event_id drift, or the wrong league's adjacency).",
        "i" = "Build it for the same events with {.fn ng_build_adjacency}."
      ))
    } else if (adj_hit < 0.99) {
      cli::cli_warn(c(
        "Adjacency join matched only {round(100 * adj_hit, 1)}% of {sum(in_play)} actions (healthy is ~100%).",
        "i" = "Unmatched actions lose their named turnover / ball-winner."
      ))
    }
  }

  # The home-margin frame. This single negation is what makes one number
  # conserve: summed over a match the payments equal home minus away.
  dt[, value_home := fifelse(is_home, epv_delta, -epv_delta)]
  dt[is.na(value_home), value_home := 0]

  if (isTRUE(allocate) && convention == "team") {
    pay <- .ng_credit_terms_team(dt, shares)
    if (isTRUE(red_card_credit)) {
      pay <- .ng_red_card_credit(
        pay, dt, adj = adj,
        is_wp = "shot_scale" %in% names(dt) || isTRUE(attr(spadl_with_epv, "is_wp_ledger")),
        verbose = verbose
      )
    }
    .ng_assert_double_entry(dt, pay)
    pay <- merge(pay, unique(dt[, .(match_id, home_team_id)]), by = "match_id",
                 all.x = TRUE)
    pay[, is_home := team_id == home_team_id]
    pay[, value_home := fifelse(is_home, value_own, -value_own)]
    pay[, home_team_id := NULL]
    pay <- .ng_pool_unnamed(pay)
    data.table::setattr(pay, "shot_aftermath_fit", aft_fit)
    if (isTRUE(verbose)) {
      cli::cli_alert_success(paste0(
        "Ledger (team convention): {format(nrow(pay), big.mark = ',')} payment{?s} ",
        "over {format(nrow(dt), big.mark = ',')} action{?s} in ",
        "{uniqueN(dt$match_id)} match{?es}; each action booked once to each side."))
    }
    return(pay[])
  }

  if (isTRUE(allocate)) {
    pay <- .ng_credit_terms(dt, shares)
    # The identity that makes every rule safe: a row's terms sum to its value,
    # so no rule can move a match total. Checked here rather than trusted,
    # because this is the only place it can still be checked cheaply.
    .ng_assert_row_sums(dt, pay)
  } else {
    # Step 2 allocation: the whole row to the actor. Deliberately crude about
    # WHO and provably right about HOW MUCH, which is what makes it the honest
    # place to assert the identity.
    pay <- dt[, .(match_id, action_id, player_id, team_id,
                  role = "actor", play_type = action_type, value_home)]
  }

  pay <- .ng_pool_unnamed(pay)
  pay <- merge(pay, unique(dt[, .(match_id, home_team_id)]), by = "match_id",
               all.x = TRUE)
  pay[, is_home := team_id == home_team_id]
  pay[, value_own := fifelse(is_home, value_home, -value_home)]
  pay[, home_team_id := NULL]

  if (isTRUE(verbose)) {
    n_pool <- sum(pay$role %chin% c("pool_off", "pool_def"))
    cli::cli_alert_success(paste0(
      "Ledger: {format(nrow(pay), big.mark = ',')} payment{?s} over ",
      "{format(nrow(dt), big.mark = ',')} action{?s} in ",
      "{uniqueN(dt$match_id)} match{?es}",
      if (n_pool > 0) "; {format(n_pool, big.mark = ',')} go to a team pool awaiting a spread" else ""))
  }

  pay[]
}


#' Route penalty-winning decision value to the fouled player
#'
#' For an in-run penalty kick (excluding period 5 shootouts and own goals),
#' reprices the shot's starting EPV to \code{PENALTY_XG} so the penalty taker
#' receives only execution surprise (\code{outcome - PENALTY_XG}) while the
#' immediately preceding foul-won event (\code{action_type == "foul"},
#' \code{result == "success"}, same team) receives the full penalty-winning
#' decision value (\code{PENALTY_XG - epv_before}). When the preceding event is
#' a defensive foul/handball (\code{result != "success"}, opposing team), the
#' defending side is charged the full \code{PENALTY_XG} jump and the attacking
#' side's gain goes to its team pool rather than crediting the penalty taker as
#' a turnover winner. Both adjustments shift equal and opposite amounts
#' (\code{+d} and \code{-d}), preserving match and team conservation identically.
#'
#' @param dt Prepared actions data.table with \code{match_id}, \code{action_id},
#'   \code{team_id}, \code{action_type}, \code{result}, \code{epv},
#'   \code{epv_delta}.
#' @param verbose Print a summary.
#' @return \code{dt} updated in place (copy-safe) with \code{.pen_def_foul} flag.
#' @keywords internal
.ng_penalty_winner_credit <- function(dt, verbose = TRUE) {
  d <- data.table::copy(dt)
  data.table::setorder(d, match_id, action_id)
  n <- nrow(d)
  if (n < 2L) return(d)
  og <- if ("is_own_goal" %in% names(d)) d$is_own_goal %in% TRUE else rep(FALSE, n)
  is_so <- if ("period_id" %in% names(d)) d$period_id %in% 5L else rep(FALSE, n)
  is_pen_flag <- if ("is_penalty" %in% names(d)) d$is_penalty %in% TRUE else rep(FALSE, n)
  is_pen_sit <- if ("situation" %in% names(d)) {
    grepl("penalty", as.character(d$situation), ignore.case = TRUE)
  } else rep(FALSE, n)
  is_pen_spot <- if (all(c("start_x", "start_y") %in% names(d))) {
    abs(as.numeric(d$start_x) - 88.5) < 0.25 & abs(as.numeric(d$start_y) - 50.0) < 0.25
  } else rep(FALSE, n)
  is_pen <- d$action_type %chin% "shot" & !og & !is_so &
    (is_pen_flag | is_pen_sit | is_pen_spot) &
    is.finite(d$epv_delta)

  idx <- which(is_pen)
  idx <- idx[idx > 1L]
  if (!length(idx)) return(d)

  has_per <- "period_id" %in% names(d)
  same_ctx <- d$match_id[idx - 1L] == d$match_id[idx] &
    (if (has_per) d$period_id[idx - 1L] == d$period_id[idx] else TRUE) &
    d$action_type[idx - 1L] %chin% "foul" &
    is.finite(d$epv_delta[idx - 1L])
  idx <- idx[same_ctx]
  if (!length(idx)) return(d)

  has_epv <- "epv" %in% names(d)
  has_scale <- "shot_scale" %in% names(d)
  epv_delta_v <- d$epv_delta
  epv_v <- if (has_epv) d$epv else NULL
  scale_v <- if (has_scale) as.numeric(d$shot_scale) else NULL
  team_v <- d$team_id
  res_v <- d$result
  pen_def_v <- rep(FALSE, n)
  n_won <- 0L; n_def <- 0L; n_repriced <- 0L
  for (k in idx) {
    scale_k <- if (has_scale) scale_v[k] else 1
    can_reprice <- has_epv && is.finite(epv_v[k]) && is.finite(scale_k) && scale_k >= 0
    shift_d <- if (can_reprice) (PENALTY_XG - epv_v[k]) * scale_k else 0
    same_tm <- team_v[k - 1L] == team_v[k]
    foul_won <- same_tm && (res_v[k - 1L] %in% "success")
    foul_def <- !same_tm && !(res_v[k - 1L] %in% "success")
    if (foul_won) {
      if (can_reprice) {
        epv_delta_v[k - 1L] <- epv_delta_v[k - 1L] + shift_d
        epv_v[k] <- PENALTY_XG
        epv_delta_v[k] <- epv_delta_v[k] - shift_d
        n_repriced <- n_repriced + 1L
      }
      n_won <- n_won + 1L
    } else if (foul_def) {
      pen_def_v[k - 1L] <- TRUE
      if (can_reprice) {
        epv_delta_v[k - 1L] <- epv_delta_v[k - 1L] - shift_d
        epv_v[k] <- PENALTY_XG
        epv_delta_v[k] <- epv_delta_v[k] - shift_d
        n_repriced <- n_repriced + 1L
      }
      n_def <- n_def + 1L
    }
  }
  data.table::set(d, j = ".pen_def_foul", value = pen_def_v)
  if (n_repriced > 0L) {
    data.table::set(d, j = "epv_delta", value = epv_delta_v)
    data.table::set(d, j = "epv", value = epv_v)
  }
  if (isTRUE(verbose) && (n_won + n_def) > 0L) {
    cli::cli_alert_info(paste0(
      "Penalty-winner credit: {n_won} fouled-player penalt{?y/ies} routed to winner, ",
      "{n_def} defensive-foul penalt{?y/ies} pooled ({n_repriced} repriced at PENALTY_XG = {PENALTY_XG})."))
  }
  d
}


# Expected goal-difference handicap per 90 minutes of playing 10v11.
# Used in goal-unit net_goals ledger only (WP units already price the red card
# inside the structural WP model's red_home feature). Transferred strictly
# within the carded team (player -R, post-red teammates' pool_def +R), so
# match and team totals conserve identically.
NG_RED_CARD_GOALS_PER_90 <- 1.0


#' Attribute red-card value swing directly to the sent-off player
#'
#' Resolves on-pitch red cards from either columns on \code{dt}
#' (\code{red_card_team_id}, \code{red_card_player_id}, or
#' \code{attr(dt, "red_card_events")}) or \code{attr(adj, "red_cards")}.
#'
#' Two conservation-preserving steps:
#' 1. Direct transition attribution (both WP and goal units): on the action
#'    immediately preceding the red card taking effect (\code{aid_prev}), if
#'    the carded team lost value (\code{team_val < 0}), replace the carded
#'    team's payment(s) on \code{aid_prev} with a direct \code{"red_card"}
#'    payment to the sent-off player. If the carded team itself acted on
#'    \code{aid_prev} (non-shot), any opponent \code{"defender"} turnover
#'    credit is pooled to \code{"pool_def"}.
#' 2. Within-team 10v11 goal-handicap transfer (goal units only, when
#'    \code{!is_wp}): on the first action AFTER the red card (\code{aid_after}),
#'    books \code{-R} to the sent-off player (\code{role = "red_card"},
#'    \code{entry = "defence"}) and \code{+R} to the carded team's
#'    \code{"pool_def"} (\code{entry = "defence"}), where
#'    \code{R = NG_RED_CARD_GOALS_PER_90 * f_rem}. Both rows cancel to 0 on
#'    \code{aid_after}, leaving double-entry and team totals exact, while
#'    \code{ng_spread_pools()} spreads \code{+R} over the 10 remaining
#'    teammates on the pitch.
#'
#' @param pay Payments data.table from \code{.ng_credit_terms_team()}.
#' @param dt Prepared actions data.table.
#' @param adj Optional adjacency table (may carry \code{attr(adj, "red_cards")}).
#' @param is_wp Logical: \code{TRUE} when running in WP units (skips goal-unit
#'   handicap transfer because structural WP already prices the red card).
#' @param verbose Print a summary.
#' @return Updated payments data.table conserving exact double entry.
#' @keywords internal
.ng_red_card_credit <- function(pay, dt, adj = NULL, is_wp = FALSE, verbose = TRUE) {
  d <- data.table::as.data.table(dt)
  data.table::setorder(d, match_id, action_id)
  if (nrow(d) < 2L) return(pay)

  # Collect red-card records keyed to the FIRST action at/after the dismissal:
  # (match_id, idx_after, red_team_id, red_player_id, red_period_id, red_time)
  rc_list <- list()
  ev_attr <- attr(d, "red_card_events")
  if (!is.null(ev_attr) && is.data.frame(ev_attr) && nrow(ev_attr) > 0L &&
      all(c("match_id", "action_id", "red_team_id", "red_player_id") %in% names(ev_attr))) {
    ea <- data.table::as.data.table(ev_attr)
    ea <- ea[!is.na(red_player_id) & nzchar(trimws(as.character(red_player_id))) &
             !is.na(red_team_id) & nzchar(trimws(as.character(red_team_id)))]
    if (nrow(ea) > 0L) {
      d[, .row_idx := .I]
      ea_m <- merge(ea, d[, .(match_id, action_id, .row_idx,
                              .per = if ("period_id" %in% names(d)) period_id else 1L,
                              .tsec = if ("time_seconds" %in% names(d)) as.numeric(time_seconds) else NA_real_)],
                    by = c("match_id", "action_id"), all.x = FALSE)
      d[, .row_idx := NULL]
      if (nrow(ea_m) > 0L) {
        rc_list[[1L]] <- data.table::data.table(
          match_id = as.character(ea_m$match_id),
          idx_after = as.integer(ea_m$.row_idx),
          red_team_id = as.character(ea_m$red_team_id),
          red_player_id = as.character(ea_m$red_player_id),
          red_period_id = if ("red_period_id" %in% names(ea_m)) as.integer(ea_m$red_period_id) else as.integer(ea_m$.per),
          red_time = if ("red_time_seconds" %in% names(ea_m)) as.numeric(ea_m$red_time_seconds) else as.numeric(ea_m$.tsec)
        )
      }
    }
  } else if (all(c("red_card_team_id", "red_card_player_id") %in% names(d))) {
    hits <- which(!is.na(d$red_card_player_id) & nzchar(trimws(as.character(d$red_card_player_id))) &
                  !is.na(d$red_card_team_id) & nzchar(trimws(as.character(d$red_card_team_id))))
    if (length(hits) > 0L) {
      rows_exp <- lapply(hits, function(idx_i) {
        tms <- strsplit(as.character(d$red_card_team_id[idx_i]), ";", fixed = TRUE)[[1L]]
        pls <- strsplit(as.character(d$red_card_player_id[idx_i]), ";", fixed = TRUE)[[1L]]
        k_n <- min(length(tms), length(pls))
        data.table::data.table(
          match_id = rep(as.character(d$match_id[idx_i]), k_n),
          idx_after = rep(as.integer(idx_i), k_n),
          red_team_id = tms[seq_len(k_n)],
          red_player_id = pls[seq_len(k_n)],
          red_period_id = rep(if ("period_id" %in% names(d)) as.integer(d$period_id[idx_i]) else 1L, k_n),
          red_time = rep(if ("time_seconds" %in% names(d)) as.numeric(d$time_seconds[idx_i]) else NA_real_, k_n)
        )
      })
      rc_list[[1L]] <- data.table::rbindlist(rows_exp)
    }
  } else if (!is.null(adj) && !is.null(attr(adj, "red_cards")) &&
             all(c("time_seconds") %in% names(d))) {
    rc_raw <- data.table::as.data.table(attr(adj, "red_cards"))
    rc_raw <- rc_raw[match_id %chin% unique(d$match_id)]
    if (nrow(rc_raw) > 0L) {
      has_per <- "period_id" %in% names(d) && "period_id" %in% names(rc_raw)
      d_tsec <- as.numeric(d$time_seconds)
      d_per <- if (has_per) as.integer(d$period_id) else rep(1L, nrow(d))
      m_split <- split(seq_len(nrow(d)), d$match_id)
      found <- vector("list", nrow(rc_raw))
      for (i in seq_len(nrow(rc_raw))) {
        m <- rc_raw$match_id[i]
        m_rows <- m_split[[m]]
        if (is.null(m_rows) || !length(m_rows)) next
        r_per <- if (has_per) as.integer(rc_raw$period_id[i]) else 1L
        r_t <- as.numeric(rc_raw$card_time[i])
        ok <- if (has_per) {
          (d_per[m_rows] > r_per) | (d_per[m_rows] == r_per & d_tsec[m_rows] >= r_t)
        } else {
          d_tsec[m_rows] >= r_t
        }
        hit <- which(ok)
        if (!length(hit)) next
        found[[i]] <- data.table::data.table(
          match_id = m,
          idx_after = as.integer(m_rows[hit[1L]]),
          red_team_id = as.character(rc_raw$team_id[i]),
          red_player_id = as.character(rc_raw$player_id[i]),
          red_period_id = r_per,
          red_time = r_t
        )
      }
      rc_list[[1L]] <- data.table::rbindlist(found)
    }
  }

  if (!length(rc_list)) return(pay)
  rc <- data.table::rbindlist(rc_list)
  rc <- rc[!is.na(red_player_id) & nzchar(trimws(red_player_id)) &
           !is.na(red_team_id) & nzchar(trimws(red_team_id))]
  if (!nrow(rc)) return(pay)

  p <- data.table::copy(data.table::as.data.table(pay))
  add_rows <- list()
  drop_idx <- integer(0)
  n_direct <- 0L
  n_handicap <- 0L

  # Step 1: Direct transition blame on action immediately preceding idx_after
  rc_prev_groups <- rc[, .(players = list(unique(red_player_id))), by = .(match_id, idx_after, red_team_id)]
  rc_mids <- unique(rc_prev_groups$match_id)
  p_rc_idx <- which(p$match_id %chin% rc_mids)
  p_by_ma <- if (length(p_rc_idx)) {
    split(p_rc_idx, paste(p$match_id[p_rc_idx], p$action_id[p_rc_idx], sep = "\r"))
  } else {
    list()
  }
  opp_def_pool_idx <- integer(0)
  for (g in seq_len(nrow(rc_prev_groups))) {
    m <- rc_prev_groups$match_id[g]
    k <- rc_prev_groups$idx_after[g]
    rtm <- rc_prev_groups$red_team_id[g]
    pls <- rc_prev_groups$players[[g]]
    if (k <= 1L || d$match_id[k - 1L] != m) next
    aid_prev <- d$action_id[k - 1L]
    act_tm <- d$team_id[k - 1L]
    act_type <- d$action_type[k - 1L]

    ma_idx <- p_by_ma[[paste(m, aid_prev, sep = "\r")]]
    if (!length(ma_idx)) next
    sel_c <- ma_idx[p$team_id[ma_idx] == rtm]
    if (!length(sel_c)) next
    team_val <- sum(p$value_own[sel_c], na.rm = TRUE)
    if (!is.finite(team_val) || team_val >= 0) next

    # Replace carded team's payment rows on aid_prev with direct red_card blame
    orig_entry <- p$entry[sel_c[1L]]
    drop_idx <- c(drop_idx, sel_c)
    share_val <- team_val / length(pls)
    for (pl in pls) {
      add_rows[[length(add_rows) + 1L]] <- data.table::data.table(
        match_id = m, action_id = aid_prev, player_id = pl, team_id = rtm,
        role = "red_card", entry = orig_entry, play_type = "red_card",
        value_own = share_val
      )
    }
    n_direct <- n_direct + length(pls)

    # If the carded team itself acted on aid_prev (non-shot), prevent a random
    # opponent restart-taker from claiming solo "defender" turnover credit.
    if (identical(act_tm, rtm) && !(act_type %chin% "shot")) {
      sel_opp_def <- ma_idx[p$team_id[ma_idx] != rtm & p$role[ma_idx] == "defender"]
      if (length(sel_opp_def)) {
        opp_def_pool_idx <- c(opp_def_pool_idx, sel_opp_def)
      }
    }
  }
  if (length(opp_def_pool_idx)) {
    opp_def_pool_idx <- unique(opp_def_pool_idx)
    p[opp_def_pool_idx, `:=`(player_id = NA_character_, role = "pool_def")]
  }

  # Step 2: Goal-unit within-team 10v11 handicap transfer on aid_after
  if (!isTRUE(is_wp)) {
    for (i in seq_len(nrow(rc))) {
      m <- rc$match_id[i]
      k <- rc$idx_after[i]
      rtm <- rc$red_team_id[i]
      rpl <- rc$red_player_id[i]
      rper <- rc$red_period_id[i]
      rt <- rc$red_time[i]
      if (!is.finite(rt)) next
      end_sec <- if (!is.na(rper) && rper %in% c(3L, 4L)) EXTRA_TIME_SECONDS else REGULATION_SECONDS
      f_rem <- pmax(0, pmin(1, (end_sec - rt) / REGULATION_SECONDS))
      R_val <- NG_RED_CARD_GOALS_PER_90 * f_rem
      if (R_val <= 1e-9) next
      aid_after <- d$action_id[k]
      add_rows[[length(add_rows) + 1L]] <- data.table::data.table(
        match_id = c(m, m),
        action_id = c(aid_after, aid_after),
        player_id = c(rpl, NA_character_),
        team_id = c(rtm, rtm),
        role = c("red_card", "pool_def"),
        entry = c("defence", "defence"),
        play_type = c("red_card", "red_card"),
        value_own = c(-R_val, R_val)
      )
      n_handicap <- n_handicap + 1L
    }
  }

  if (length(drop_idx)) p <- p[-unique(drop_idx)]
  if (length(add_rows)) {
    p <- data.table::rbindlist(c(list(p), add_rows), use.names = TRUE)
  }
  if (isTRUE(verbose) && (n_direct > 0L || n_handicap > 0L)) {
    cli::cli_alert_info(paste0(
      "Red-card attribution: {n_direct} dismissal transition{?s} attributed directly to sent-off player",
      if (n_handicap > 0L) "; {n_handicap} within-team 10v11 goal-handicap transfer{?s} applied" else "",
      "."))
  }
  p[]
}


#' The shot aftermath line used when a build has too few shots to fit its own
#'
#' `A = intercept + slope * xG`, fitted on ENG 2024-2025 (8,709 non-goal shots,
#' 2026-09-23). A league-season with fewer than 50 non-goal shots (a small
#' tournament) uses this line rather than dropping back to plain xG, so every
#' league in one published file prices shots by the same rule.
#' @keywords internal
NG_SHOT_AFTERMATH_LINE <- list(intercept = 0.0349, slope = 0.0364, n_fit = 8709L,
                               source = "ENG 2024-2025")

#' Price a shot at more than its xG: the value it leaves behind
#'
#' A shot that does not score still leaves its side something: a corner, a
#' rebound, the ball. On ENG 2024-2025 the state straight after a non-goal shot
#' is worth +0.034 goals to the shooting side on average (8,690 shots), against
#' a mean xG of 0.112. Pricing the shot at its xG alone under-pays the pass
#' before it and the decision to shoot, and hands that value to whoever touches
#' the ball next.
#'
#' Here a shot is worth `V0 = xG + (1 - xG) * A`, where `A` is a straight line in
#' xG fitted on the season's own non-goal shots: the value of the next state to
#' the shooting side, or 0 when nothing follows in the period. It is refitted on
#' every call, as torp reprices stoppages per season. The row before a shot
#' targeted its xG, so it moves up by `V0 - xG`; a shot that does not score ends
#' at the next row's start value in its own frame; a goal still ends at 1.
#' Own goals are left alone. `shot_xg` keeps each repriced shot's xG, which
#' the credit rules need to split the row.
#'
#' @param dt The ledger's actions (modified by reference), with `epv`,
#'   `epv_delta`, `result`, `team_id`, `action_type`.
#' @param fit Optional: a fit returned by an earlier call (`intercept`,
#'   `slope`), used instead of fitting on `dt`.
#' @param verbose Print the fit.
#' @return `list(dt, fit)`. With fewer than 50 non-goal shots and no `fit`
#'   given, the line is `NG_SHOT_AFTERMATH_LINE` and `fit$fallback` is `TRUE`;
#'   this is said as a message at the time, not a deferred warning.
#' @keywords internal
.ng_shot_aftermath <- function(dt, fit = NULL, verbose = TRUE) {
  if (!"result" %in% names(dt)) {
    cli::cli_abort("{.fn .ng_shot_aftermath} needs {.field result} to tell goals from misses.")
  }
  data.table::setorder(dt, match_id, action_id)
  # Own goals keep their own pricing (-1 - value before). Found from the flag
  # AND from the value: a successful shot booked below zero is an own goal
  # whether or not `is_own_goal` came through -- repricing one as a goal would
  # flip its sign.
  og <- (if ("is_own_goal" %in% names(dt)) dt$is_own_goal %in% TRUE else FALSE) |
    (dt$action_type %chin% "shot" & dt$result %in% "success" & (dt$epv_delta < 0) %in% TRUE)
  is_sh <- dt$action_type %chin% "shot" & !og & is.finite(dt$epv)
  goal <- dt$result %in% "success"
  has_per <- "period_id" %in% names(dt)
  if (!has_per) {
    cli::cli_alert_warning(paste0(
      "Shot aftermath: no {.field period_id}, so a shot that ends a half is ",
      "valued against the next half's first action."))
  }
  # The next state's value to the side on THIS row: flipped when the other side
  # has the next row, and 0 when the period (or match) ends.
  # dt is already sorted by (match_id, action_id), so vectorized lead with a
  # same-match mask avoids three grouped shift() passes.
  n_dt <- nrow(dt)
  same_next <- if (n_dt > 1L) c(dt$match_id[-1L] == dt$match_id[-n_dt], FALSE) else rep(FALSE, n_dt)
  nx_team <- if (n_dt > 1L) data.table::fifelse(same_next, c(dt$team_id[-1L], NA_character_), NA_character_) else rep(NA_character_, n_dt)
  nx_per_ok <- if (has_per) {
    if (n_dt > 1L) (same_next & (c(dt$period_id[-1L], NA_integer_) == dt$period_id)) %in% TRUE else rep(FALSE, n_dt)
  } else {
    same_next
  }
  next_value <- function() {
    nx_epv <- if (n_dt > 1L) data.table::fifelse(same_next, c(dt$epv[-1L], NA_real_), NA_real_) else rep(NA_real_, n_dt)
    same <- !is.na(nx_epv) & is.finite(nx_epv) & nx_per_ok
    data.table::fifelse(same, data.table::fifelse(nx_team == dt$team_id, nx_epv, -nx_epv), 0)
  }
  S <- next_value()
  fitrows <- is_sh & !goal
  # Next rows with no value that are NOT a period end: counted, because they
  # are priced as "nothing follows" and pull the fitted line down.
  nx_epv0 <- if (n_dt > 1L) data.table::fifelse(same_next, c(dt$epv[-1L], NA_real_), NA_real_) else rep(NA_real_, n_dt)
  n_gap <- sum(is_sh & !goal & !is.na(nx_team) & !is.finite(nx_epv0) & nx_per_ok)
  given <- !is.null(fit)
  if (given && !all(c("intercept", "slope") %in% names(fit))) {
    cli::cli_abort("{.arg fit} needs {.field intercept} and {.field slope}.")
  }
  fallback <- !given && sum(fitrows) < 50L
  if (fallback) {
    # message(), not warning(): a deferred warning in a long multi-league run
    # prints after the success banner, if at all.
    cli::cli_alert_warning(paste0(
      "Shot aftermath: only {sum(fitrows)} non-goal shot{?s}, too few to fit; ",
      "using the {NG_SHOT_AFTERMATH_LINE$source} line."))
    fit <- NG_SHOT_AFTERMATH_LINE
    given <- TRUE
  }
  # A real copy: dt$epv shares memory with the column, and the `:=` below
  # would rewrite `xg` in place.
  xg <- data.table::copy(dt$epv)
  if (given) {
    cf <- c(fit$intercept, fit$slope)
  } else {
    cf <- unname(stats::coef(stats::lm(S ~ xg, data = data.frame(S = S[fitrows], xg = xg[fitrows]))))
  }
  A <- cf[1] + cf[2] * xg
  bump <- data.table::fifelse(is_sh, (1 - xg) * A, 0)

  dt[, shot_xg := NA_real_]
  dt[is_sh, shot_xg := epv]
  # The row before a shot was priced to reach the shot's xG (calculate_action_epv
  # recomputes it); move it to V0, in its own frame.
  nx_bump <- if (n_dt > 1L) data.table::fifelse(same_next, c(bump[-1L], NA_real_), NA_real_) else rep(NA_real_, n_dt)
  pre <- !(dt$action_type %chin% "shot") & is.finite(nx_bump) &
    nx_bump != 0 & is.finite(dt$epv_delta)
  if (any(pre)) {
    pre_idx <- which(pre)
    dt[pre_idx, epv_delta := epv_delta + data.table::fifelse(nx_team[pre_idx] == team_id, nx_bump[pre_idx], -nx_bump[pre_idx])]
  }
  dt[is_sh, epv := epv + bump[is_sh]]
  # Re-read the next state now that a rebound shot is also repriced.
  S <- next_value()
  dt[is_sh & goal, epv_delta := 1 - epv]
  dt[is_sh & !goal, epv_delta := S[is_sh & !goal] - epv]

  fit <- list(intercept = cf[1], slope = cf[2], given = given, fallback = fallback,
              n_fit = if (given) fit$n_fit else sum(fitrows), n_next_missing = n_gap, n_shots = sum(is_sh),
              mean_xg = mean(xg[is_sh]), mean_aftermath = mean(S[fitrows]),
              mean_added = mean(bump[is_sh]), rows_before = sum(pre))
  if (isTRUE(verbose)) {
    cli::cli_alert_info(paste0(
      "Shot aftermath: a non-goal shot leaves {round(fit$mean_aftermath, 4)} goals on average here ",
      "({if (given) 'line given' else 'fitted'} on {format(fit$n_fit, big.mark = ',')} shots; A = {round(fit$intercept, 4)} + ",
      "{round(fit$slope, 4)} x xG). Shots now worth +{round(fit$mean_added, 4)} over their ",
      "xG ({round(fit$mean_xg, 4)}); {format(fit$rows_before, big.mark = ',')} row{?s} before a shot repriced; ",
      "{fit$n_next_missing} non-goal shot{?s} followed by a row with no value."))
  }
  list(dt = dt, fit = fit)
}


#' Assert that each action's payments sum to that action's value
#'
#' The one property that makes the rules safe to change: a rule may move value
#' between recipients but can never create or destroy it, so a match total is
#' untouchable by definition. Checked against the action table, upstream of any
#' aggregation or reconciliation -- torp's suite passed 48 assertions against a
#' deliberately broken ledger because every one of them ran downstream of a
#' reconciler that forced the total.
#'
#' @param dt Prepared actions with `value_home`
#' @param pay Payments from `.ng_credit_terms()`
#' @param tol Absolute tolerance per action. Default 1e-9.
#' @keywords internal
.ng_assert_row_sums <- function(dt, pay, tol = 1e-9) {
  got <- pay[, .(paid = sum(value_home, na.rm = TRUE)),
             by = .(match_id, action_id)]
  want <- dt[, .(match_id, action_id, value_home)]
  cmp <- merge(want, got, by = c("match_id", "action_id"), all.x = TRUE)
  cmp[is.na(paid), paid := 0]
  bad <- cmp[abs(paid - value_home) > tol]
  if (nrow(bad) > 0) {
    worst <- bad[which.max(abs(bad$paid - bad$value_home))]
    cli::cli_abort(c(
      "Allocation does not conserve: {format(nrow(bad), big.mark = ',')} of {format(nrow(cmp), big.mark = ',')} action{?s} pay out something other than their own value.",
      "x" = "Worst: match {worst$match_id} action {worst$action_id} is worth {round(worst$value_home, 6)} and pays {round(worst$paid, 6)}.",
      "i" = "A rule must SPLIT a row's value, never add to it."
    ))
  }
  invisible(TRUE)
}


#' Check the ledger against the scoreline
#'
#' The identity is `sum(value_home) == home_score - away_score` per match. It is
#' **approximate** in football, unlike torp's: panna's EPV asks "who scores next
#' *this half*" and the shot override swaps model EPV for xG, so the telescoping
#' terms nearly but not quite cancel. Measured on ENG 2024-2025 the median error
#' is 0.198 goals and the worst match 1.339.
#'
#' This function is deliberately a *report*, not a gate: it prints what the gap
#' is rather than forcing it to zero. Anything that forces the total would make
#' every downstream assertion vacuous.
#'
#' @param pay Output of `ng_build_ledger()`
#' @param fixtures Fixtures with `match_id`, `home_score`, `away_score`
#' @param verbose Print the summary. Default `TRUE`.
#'
#' @return A data.table, one row per match: `ledger`, `gd`, `err`.
#'
#' @family net_goals
#' @export
ng_check_conservation <- function(pay, fixtures, verbose = TRUE) {
  fx <- data.table::as.data.table(fixtures)[
    , .(match_id, home_score = as.numeric(home_score),
        away_score = as.numeric(away_score))]
  m <- data.table::as.data.table(pay)[
    , .(ledger = sum(value_home, na.rm = TRUE)), by = match_id]
  m <- merge(m, fx, by = "match_id")
  m <- m[!is.na(home_score) & !is.na(away_score)]
  m[, `:=`(gd = home_score - away_score)]
  m[, err := ledger - gd]

  if (isTRUE(verbose) && nrow(m) > 0) {
    cli::cli_alert_info(paste0(
      "Conservation over {nrow(m)} match{?es}: ",
      "cor {round(stats::cor(m$ledger, m$gd), 4)}, ",
      "slope {round(stats::coef(stats::lm(gd ~ ledger, m))[2], 4)}, ",
      "median |error| {round(stats::median(abs(m$err)), 3)} goal{?s}, ",
      "max {round(max(abs(m$err)), 3)}"))
  }

  m[]
}


# =============================================================================
# STEP 3 -- CREDIT AND BLAME
# =============================================================================

#' Default shares for the net goals allocation
#'
#' None of these is identifiable from conservation -- the identity holds for
#' every value, which is the design working correctly and also why the goal
#' difference cannot choose them. They are defaults to start a year-over-year
#' repeatability search (torp D17), never results.
#'
#' @param exec_blame Share of a failed action's value the actor keeps as
#'   execution blame. The rest is the defence's credit. Torp D7's default.
#' @param named_share Share of the defence's credit going to the player the feed
#'   names, with the remainder to the defending team pool for the pressure and
#'   shape nobody is named for.
#' @param reb_named Share of a rebound going to the stopper rather than his
#'   team, per Pete 2026-09-21: the keeper is credited for the stop and charged
#'   for parrying it back into play.
#' @param off_pool Share of retained attacking value going to the attacking team
#'   pool, for the runs and structure that created the option. Torp D9.
#' @param shot_keep Share of every step of a shot (strike, finish, aftermath)
#'   the shooter keeps, the SAME whether the step gains or loses (Pete,
#'   2026-09-23). Splitting by sign -- 90% of a gain, 30% of a loss -- paid
#'   shooters +612.7 goals a season on ENG 2024-25 against +10 of actual goals
#'   minus xG, because the xGOT split turns a saved shot into a big gain (the
#'   strike) and a big loss (the finish). With one share, a shooter's shot rows
#'   add up to `shot_keep` times his real finishing.
#'
#' @return A named list of shares.
#' @family net_goals
#' @export
ng_shares <- function(exec_blame = 0.30, named_share = 0.70,
                      reb_named = 0.40, off_pool = 0.10, shot_keep = 0.90) {
  s <- list(exec_blame = exec_blame, named_share = named_share,
            reb_named = reb_named, off_pool = off_pool, shot_keep = shot_keep)
  bad <- vapply(s, function(x) !is.numeric(x) || length(x) != 1L ||
                  is.na(x) || x < 0 || x > 1, logical(1))
  if (any(bad)) {
    cli::cli_abort("Share{?s} {.val {names(s)[bad]}} must each be one number in [0, 1].")
  }
  s
}

#' Actions treated as stopping a shot
#'
#' SPADL has no block type: 2,802 of 5,124 `keeper_save` rows (54.7%) are
#' outfield players, which are blocks. So one action type covers both, which is
#' why extending the rule from keepers to all shot-stoppers costs nothing.
#' `keeper_claim`, `keeper_punch` and `keeper_pick_up` are deliberately absent --
#' all three already read positive, and changing something already correct is a
#' correctness note, not a fix.
#'
#' @keywords internal
NG_STOP_ACTIONS <- c("keeper_save")


#' Prepare actions for allocation
#'
#' The work both conventions share: who won the ball, whether it was a turnover
#' at all, the opposing team, and whether a stop has a shot in front of it.
#' Factored out so the two conventions cannot drift apart on the definitions
#' they both depend on.
#'
#' @param dt Prepared actions from `ng_build_ledger()`
#' @keywords internal
.ng_prepare_terms <- function(dt) {
  d <- data.table::copy(dt)
  n <- nrow(d)
  NAc <- rep(NA_character_, n)

  # Who won the ball, and was it a turnover at all. The adjacency table answers
  # both from the full event stream; SPADL's own neighbour disagrees on 12.01%
  # of actions because the filter runs before the shift.
  if (!"true_possession_change" %in% names(d)) {
    if (!"possession_change" %in% names(d)) d[, possession_change := FALSE]
    d[, true_possession_change := possession_change %in% TRUE]
    d[, true_next_player := NA_character_]
    d[, gap_player_id := NA_character_]
  }
  d[, winner_id := fifelse(!is.na(gap_player_id), gap_player_id, true_next_player)]
  if (".pen_def_foul" %in% names(d)) {
    d[.pen_def_foul %in% TRUE, winner_id := NA_character_]
  }

  # A turnover needs BOTH a possession change and a failed action. Possession
  # alone is not enough: the next visible event after a successful pass is often
  # an opponent's challenge or blocked-pass row, which reads as a change while
  # the pass in fact found its target. Charging those as turnovers pays an
  # opponent for the other side's good play -- caught on Man City's third goal
  # against Brentford, where Ederson's 0.13-xPass ball released Haaland to score
  # and a Brentford centre-half was charged -0.178 as its ball winner.
  d[, is_turnover := true_possession_change %in% TRUE & !(result %in% "success")]

  # The opposing team, for paying defenders.
  d[, opp_team_id := fifelse(team_id == home_team_id, away_team_id, home_team_id)]

  if (!"xpass" %in% names(d)) d[, xpass := NA_real_]
  if (!"receiver_player_id" %in% names(d)) d[, receiver_player_id := NA_character_]

  d[, `:=`(
    is_shot = action_type == "shot",
    is_stop = action_type %chin% NG_STOP_ACTIONS,
    # A receiver share is a TEAMMATE's share, so the receiver must be on the
    # acting team. SPADL names a receiver on 26.4% of actions who is on the
    # OPPOSING side -- 11,905 of them on passes SPADL calls successful, carrying
    # 201.7 goals of absolute value. Paying those the teammate split credited an
    # opponent and booked it under his own team, i.e. on the wrong side of the
    # double entry, which is how 55% of player-matches ended up with payments
    # under two team ids. Such a pass falls through to the generic branch and
    # the actor keeps it.
    #
    # Whether a pass that reaches an opponent should be `result == "success"`
    # at all is an upstream question about SPADL, not one to answer by
    # redefining `result` here.
    has_receiver = !is.na(receiver_player_id) &
      nzchar(as.character(receiver_player_id))
  )]
  # Element-wise, deliberately: `receiver_team_id %in% team_id` would test
  # membership against the WHOLE column and be TRUE on every row.
  if ("receiver_team_id" %in% names(d)) {
    d[, has_receiver := has_receiver & (receiver_team_id == team_id) %in% TRUE]
  }
  # A stop is scored on its own row, never as a turnover: its value IS the
  # rebound, which the rebound rule already pays for. Scoring it both ways would
  # charge the stopper twice for one event.
  d[is_stop == TRUE, is_turnover := FALSE]

  # Does a stopper exist for this shot? The stop is the next row 98.9% of the
  # time; 0.9% of stops are orphaned from their shot and pay the pool instead.
  data.table::setorder(d, match_id, action_id)
  if (n > 1L) {
    same_next <- c(d$match_id[-1L] == d$match_id[-n], FALSE)
    same_prev <- c(FALSE, d$match_id[-1L] == d$match_id[-n])
    nxt_act <- data.table::fifelse(same_next, c(d$action_type[-1L], NA_character_), NA_character_)
    nxt_player <- data.table::fifelse(same_next, c(d$player_id[-1L], NA_character_), NA_character_)
    nxt_team <- data.table::fifelse(same_next, c(d$team_id[-1L], NA_character_), NA_character_)
    prv_act <- data.table::fifelse(same_prev, c(NA_character_, d$action_type[-n]), NA_character_)
    prv_team <- data.table::fifelse(same_prev, c(NA_character_, d$team_id[-n]), NA_character_)
  } else {
    nxt_act <- nxt_player <- nxt_team <- prv_act <- prv_team <- rep(NA_character_, n)
  }
  stopper_id_v <- data.table::fifelse(
    d$is_shot & (nxt_act %chin% NG_STOP_ACTIONS) & !is.na(nxt_team) & nxt_team != d$team_id,
    nxt_player, NA_character_
  )
  stop_has_shot_v <- d$is_stop & (prv_act %in% "shot") & !is.na(prv_team) & prv_team != d$team_id
  d[, `:=`(nxt_act = nxt_act, nxt_player = nxt_player, nxt_team = nxt_team,
           stopper_id = stopper_id_v, prv_act = prv_act, prv_team = prv_team,
           stop_has_shot = stop_has_shot_v)]

  d[]
}


#' Split each action's value into credit and blame
#'
#' The **margin convention**. Subdivides every row's `value_home` among
#' recipients, allocating it ONCE and splitting it across both sides.
#' `.ng_credit_terms_team()` is the other convention, which books it twice.
#' Subdivides every row's `value_home` among recipients. The terms for a row
#' always sum to that row's `value_home`, so no rule can change a match total --
#' only who is paid.
#'
#' Panna's row shape differs from torp's in one way worth stating, because it
#' changes where the decision term lives. `calculate_action_epv()` overrides a
#' shot's EPV with its xG and then recalculates the preceding row's delta to
#' target that xG. So the value of working the ball into a shot worth 0.30
#' instead of 0.05 -- the decision term, averaging +0.0716 goals a shot -- is
#' already paid on the pass before it. The shot row carries only `1 - xG` on a
#' goal or `-xG` on a miss, which is the surprise. This function therefore
#' splits surprises; it does not reconstruct a decision term that is already
#' allocated elsewhere.
#'
#' @param dt Actions with `value_home`, `action_type`, `result`, recipient
#'   columns, and optionally `true_possession_change` / `true_next_player` from
#'   `ng_build_adjacency()` and `xpass` from `add_xpass_to_spadl()`.
#' @param shares Output of `ng_shares()`.
#'
#' @return A long data.table of payments with `role` and `play_type` tags.
#' @keywords internal
.ng_credit_terms <- function(dt, shares) {
  d <- .ng_prepare_terms(dt)
  n <- nrow(d)
  NAc <- rep(NA_character_, n)

  p <- list()
  add <- function(sel, player, team, value, role) {
    sel <- sel %in% TRUE
    if (!any(sel)) return(invisible(NULL))
    p[[length(p) + 1L]] <<- data.table::data.table(
      match_id = d$match_id[sel], action_id = d$action_id[sel],
      player_id = player[sel], team_id = team[sel],
      role = role, play_type = d$action_type[sel], value_home = value[sel]
    )
    invisible(NULL)
  }

  v <- d$value_home
  sh <- shares

  # --- A. Goal: the shooter converted a chance worth xG into one worth 1. ----
  a <- d$is_shot & d$result %in% "success"
  add(a, d$player_id, d$team_id, v * (1 - sh$off_pool), "shooter")
  add(a, NAc, d$team_id, v * sh$off_pool, "pool_off")

  # --- B. Shot stopped or missed: the surprise is -xG. ----------------------
  b <- d$is_shot & !(d$result %in% "success")
  add(b, d$player_id, d$team_id, v * sh$exec_blame, "shooter")
  rest_b <- v * (1 - sh$exec_blame)
  b_named <- b & !is.na(d$stopper_id)
  add(b_named, d$stopper_id, d$opp_team_id, rest_b * sh$named_share, "stopper")
  add(b_named, NAc, d$opp_team_id, rest_b * (1 - sh$named_share), "pool_def")
  # No named stopper: it went wide, or the stop is one of the 0.9% orphans.
  add(b & is.na(d$stopper_id), NAc, d$opp_team_id, rest_b, "pool_def")

  # --- C. The stop row: its value is the rebound, and nothing else. ---------
  # Measured on ENG 2024-2025: mean epv_delta on a stop row is -0.0236 when the
  # attacking team regathers and +0.0236 when it does not. Exactly symmetric --
  # the row is a pure rebound indicator, which is why splitting it out is what
  # separates "he saved it" from "it came back to them".
  cc <- d$is_stop & d$stop_has_shot
  add(cc, d$player_id, d$team_id, v * sh$reb_named, "stopper_rebound")
  add(cc, NAc, d$team_id, v * (1 - sh$reb_named), "pool_def")
  # Orphan: no shot to credit, so no rebound to charge either.
  add(d$is_stop & !d$stop_has_shot, NAc, d$team_id, v, "pool_def")

  # --- D. Turnover on any other action. -------------------------------------
  e <- d$is_turnover & !d$is_shot & !d$is_stop
  add(e, d$player_id, d$team_id, v * sh$exec_blame, "actor")
  rest_e <- v * (1 - sh$exec_blame)
  e_named <- e & !is.na(d$winner_id)
  add(e_named, d$winner_id, d$opp_team_id, rest_e * sh$named_share, "ball_winner")
  add(e_named, NAc, d$opp_team_id, rest_e * (1 - sh$named_share), "pool_def")
  add(e & is.na(d$winner_id), NAc, d$opp_team_id, rest_e, "pool_def")

  # --- E. Retained pass with a named receiver and a difficulty score. -------
  # Torp D6: the disposer takes `p` of the surprise and the receiver `1 - p`,
  # with `p` the chance of losing it, so `p = 1 - xpass` -- the harder the pass,
  # the more of it belongs to the passer.
  f <- !d$is_turnover & !d$is_shot & !d$is_stop & d$has_receiver &
    d$action_type == "pass" & !is.na(d$xpass)
  keep_f <- v * (1 - sh$off_pool)
  add(f, d$player_id, d$team_id, keep_f * (1 - d$xpass), "actor")
  add(f, d$receiver_player_id, d$team_id, keep_f * d$xpass, "receiver")
  add(f, NAc, d$team_id, v * sh$off_pool, "pool_off")

  # --- F. Everything else retained: the actor keeps it. ---------------------
  g <- !d$is_turnover & !d$is_shot & !d$is_stop & !(f %in% TRUE)
  add(g, d$player_id, d$team_id, v * (1 - sh$off_pool), "actor")
  add(g, NAc, d$team_id, v * sh$off_pool, "pool_off")

  data.table::rbindlist(p, use.names = TRUE)
}


# =============================================================================
# STEP 4 -- SPREADING TEAM POOLS
# =============================================================================

#' Spread team pools across the players who were on the pitch
#'
#' A pool payment has a team but no player: it is the pressure, the marking and
#' the runs nobody is named for. Measured on ENG 2024-2025, the pools carry
#' **17.4%** of absolute ledger value under `convention = "margin"` and
#' **39.1%** under `convention = "team"` (which books a conceding half that is
#' mostly unnamed). Leaving them unspread would read as that share of football
#' being done by nobody, and would make any comparison between positions
#' meaningless. Every figure in this file is ENG 2024-2025 unless it says
#' otherwise, and the convention is named wherever it changes the number.
#'
#' The spread is **flat across the eleven on the pitch at that minute**. That is
#' a deliberate starting point, not a result. Torp swept the alternatives and
#' found that routing by positional mirror alone made the forward/defender gap
#' *wider*, because a midfielder's mirror is another midfielder; and that its
#' richer "context" spread (pairings, defensive acts, mirror, time on ground)
#' narrowed the gap but repeated worse year over year than a flat spread. Flat
#' is the option that cannot quietly encode a prior about who deserves it.
#'
#' Substitutions are honoured to the minute, which matters more in football than
#' in AFL: a player who came on in the 80th minute is credited only for pools
#' generated after he came on.
#'
#' @param pay Payments from `ng_build_ledger()`, containing `pool_off` /
#'   `pool_def` rows.
#' @param actions The action table, for the minute each pool was generated.
#'   Needs `match_id`, `action_id`, `time_seconds`.
#' @param lineups Opta lineups with `match_id`, `player_id`, `team_id`,
#'   `is_starter`, `sub_on_minute`, `sub_off_minute`.
#' @param keeper_pool_blame,keeper_pool_credit A goalkeeper's weight in the
#'   **defensive pool's** blame and credit halves, relative to an outfield
#'   player's 1. Both default 1. Needs `position` in `lineups` to find keepers.
#' @param keeper_outside_weight A goalkeeper's weight in any pool for play
#'   OUTSIDE his own third. Default 0: a keeper shares unnamed value near his
#'   own goal, not at the other end. Needs `start_x` and `team_id` on
#'   `actions`; without them every action counts as his own third.
#' @param dacts_share How much of the **defensive pool's credit half** to route
#'   by each player's defensive work rather than flat. 0 is a flat spread; 1
#'   routes it entirely by defensive work. Default **0.5** (Pete, 2026-09-21). See the note below on why
#'   only the credit half, and why the default is 0. Credit from a keeper's
#'   save or an own goal is always spread flat (Pete, 2026-11-18): nobody's
#'   defending earned it.
#' @param dacts_measure What "defensive work" means.
#'   `"act_value"` (the default) weights each act by how much its own
#'   `epv_delta` moved the game, so a clearance off the line outweighs one on
#'   the halfway line. `"count"` counts `NG_DEFENSIVE_ACTIONS` instead, treating
#'   every act alike. `"named_value"` uses the player's named defensive payments
#'   -- **measured and rejected**, see `.ng_defensive_value()`.
#'
#'   `"act_value"` is the default because it is the only one that stays monotone
#'   without overshooting. Swept on ENG 2024-2025 at `dacts_share` 0 to 1, the
#'   spread across all six positions falls 0.221 -> 0.061 and no position ever
#'   becomes an outlier (the keeper lands mid-pack at +0.019). `"count"` flips
#'   defenders above strikers at 1 and drives the keeper to -0.069;
#'   `"named_value"` sends him to +0.422. That is a behaviour argument, not a
#'   spread-minimising one -- the spread is not a validated target.
#' @param verbose Print a summary. Default `TRUE`.
#'
#' @return The same payments with every pool row replaced by one row per player
#'   who was on the pitch, tagged `role = "pool_off_spread"` /
#'   `"pool_def_spread"`. Pools whose team has no lineup are left unspread and
#'   reported, never silently dropped.
#'
#' @family net_goals
#' @export
ng_spread_pools <- function(pay, actions, lineups, dacts_share = 0.5, keeper_pool_blame = 1,
                            keeper_pool_credit = 1, keeper_outside_weight = 0,
                            dacts_measure = c("act_value", "count", "named_value"),
                            verbose = TRUE) {
  dacts_measure <- match.arg(dacts_measure)
  if (!is.numeric(dacts_share) || length(dacts_share) != 1L ||
      is.na(dacts_share) || dacts_share < 0 || dacts_share > 1) {
    cli::cli_abort("{.arg dacts_share} must be one number in [0, 1], not {.val {dacts_share}}.")
  }
  p <- data.table::as.data.table(pay)
  is_pool <- p$role %chin% c("pool_off", "pool_def")
  if (!any(is_pool)) return(p[])

  pools <- p[is_pool]
  rest  <- p[!is_pool]

  av <- data.table::as.data.table(actions)
  if (!"period_id" %in% names(av)) {
    cli::cli_abort(c(
      "{.fn ng_spread_pools} needs {.field period_id} on the actions.",
      "i" = "Minute bins 45-56 exist in BOTH halves -- first-half stoppage time overlaps the early second half -- so a bucket keyed on the minute alone mixes the two lineups."))
  }
  acts <- av[, .(match_id, action_id, period_id,
                 minute = as.numeric(time_seconds) / 60,
                 act_team = if ("team_id" %in% names(av)) team_id else NA_character_,
                 start_x = if ("start_x" %in% names(av)) as.numeric(start_x) else NA_real_,
                 # Pools that nobody's defending earned (Pete, 2026-11-18): a
                 # keeper's save and an own goal. See the dacts_share tilt below.
                 no_tilt = (if ("action_type" %in% names(av)) action_type %chin% "keeper_save" else FALSE) |
                           (if ("is_own_goal" %in% names(av)) is_own_goal %in% TRUE else FALSE))]
  pools <- merge(pools, acts, by = c("match_id", "action_id"), all.x = TRUE)
  # Where the pooled play happened, in the POOL team's frame: its own third or
  # not. SPADL's x runs 0-100 in the ACTING team's attacking direction, so for
  # a pool on the acting side (offence) its own third is x < 33.3, and for the
  # other side's pool (defence) it is x > 66.7. Lets a keeper share unnamed
  # value near his own goal without sharing a turnover at the other end.
  pools[, zone := data.table::fifelse(
    is.na(start_x) | is.na(act_team), "own",
    data.table::fifelse((team_id == act_team & start_x < 100 / 3) |
                        (team_id != act_team & start_x > 200 / 3), "own", "rest"))]

  # Bucket by whole minute before exploding: a season has ~515k pool payments
  # but only ~75k (match, team, minute, role) buckets, and the eleven on the
  # pitch cannot change inside a minute in any way the feed records.
  # `time_seconds` is cumulative from kick-off, so a minute bin is NOT unique
  # within a match: first-half stoppage runs to minute 56 while the second half
  # starts at 45, and on ENG 2024-2025 **15.66% of all actions** fall in bins
  # 45-56 that exist in both halves. With 237 half-time substitutions across 160
  # of 377 matches, bucketing on the minute alone would spread a first-half
  # stoppage pool across the post-half-time eleven. `period_id` joins the key.
  pools[, mbin := floor(pmax(minute, 0))]
  # And the stint test needs the same care: a first-half stoppage action must be
  # tested against the first-half lineup, so its effective minute is capped just
  # below the interval.
  pools[, stint_min := fifelse(period_id %in% 1L, pmin(mbin, 44), mbin)]
  # Carry `entry` through when the team convention set it: an offensive pool and
  # a defensive pool are different accounts and must not merge.
  has_entry <- "entry" %in% names(pools)
  if (!has_entry) pools[, entry := NA_character_]

  # Credit and blame are bucketed apart so they can be routed apart. Under the
  # team convention on ENG 2024-2025 the defensive pool nets to -1,172.3 goals a
  # season but is made of +2,824.9 of credit (a ball won back with nobody named)
  # and -3,997.2 of blame (value conceded). The margin convention has no
  # conceding half, so its numbers differ; the shape of the argument does not. Routing the WHOLE pool by defensive acts would hand defenders
  # 44.9% of a net-negative account and make them worse -- which is the mirror
  # of what torp hit at rating vintage v11, where one setting spread a side's
  # OFFENCE pool by DEFENSIVE acts and charged defenders most for defending.
  pools[, half := fifelse(value_own >= 0, "credit", "blame")]
  # Credit from a keeper's save or an own goal is spread flat, never by
  # defensive work (Pete, 2026-11-18). Brighton 5-0 Palace on 2026-10-18: 2.34
  # of Brighton's 5.31 goals of defensive-pool credit was Canvot's own goal and
  # Palace saves that fell to Brighton rebound goals, and the tilt gave
  # Vuskovic about a quarter of it for his tackles and interceptions. Its own
  # half value keeps it in separate buckets, so the tilt below skips it.
  pools[half == "credit" & (no_tilt %in% TRUE | play_type %chin% "red_card"), half := "credit_flat"]
  buck <- pools[, .(value_home = sum(value_home), value_own = sum(value_own)),
                by = .(match_id, team_id, role, entry, half, zone, period_id, mbin,
                       stint_min)]
  # Unique integer bucket id replaces repeated 8-column group-bys and merges below.
  buck[, .bid := .I]

  # Opta's lineup uses 0 as the sentinel for "not substituted", NOT NA: a
  # starter who played the full 90 carries sub_off_minute == 0, and an unused
  # substitute carries sub_on_minute == 0 with minutes_played == 0. Reading
  # those zeros as real minutes ends every starter's stint at kick-off, which
  # leaves ~3 players a bucket instead of 11 -- and conservation still passes,
  # because the pool is simply divided among the wrong, smaller group.
  lu <- data.table::as.data.table(lineups)[
    , .(match_id, player_id, team_id,
        is_starter = is_starter %in% TRUE,
        is_keeper = if ("position" %in% names(lineups)) position %in% "Goalkeeper" else FALSE,
        on = suppressWarnings(as.numeric(sub_on_minute)),
        off = suppressWarnings(as.numeric(sub_off_minute)),
        mins = suppressWarnings(as.numeric(minutes_played)))]
  lu <- unique(lu, by = c("match_id", "player_id", "team_id"))
  lu <- lu[!is.na(mins) & mins > 0]
  lu[, start_min := fifelse(is_starter, 0, on)]
  # A red card also leaves off == 0 (the "not substituted" sentinel), so a
  # sent-off player used to collect pool shares to the final whistle (review
  # R031). With no real off-minute, an exit before the 85th minute (minutes
  # played says so) ends the stint at start + minutes; later exits and full
  # games run to the end, which also absorbs stoppage-time minute counts.
  lu[, early_exit := (is.na(off) | off <= 0) & !is.na(start_min) & start_min + mins < 85]
  # But a whole side "sent off" is a broken feed, not football. Some lineups
  # give every player who was never subbed off the minutes of one half (46)
  # and every substitute 1 minute (La Liga, MLS and Argentina 2025-26 have one
  # such match each; 27 of 252,305 matches in opta_lineups on 2026-10-20).
  # Read as red cards, nobody is left on the pitch after minute 46, the late
  # pools have no one to go to, and ng_player_game() then aborts for the whole
  # league-season. Four or more early exits in one team-match means the
  # minutes are wrong: nobody in it leaves early, so its players run to their
  # off-minute or the final whistle.
  lu[, n_exit := sum(early_exit), by = .(match_id, team_id)]
  n_bad <- data.table::uniqueN(lu[n_exit >= 4L, .(match_id, team_id)])
  if (n_bad > 0) {
    cli::cli_inform(c(
      "!" = "{n_bad} team-match{?es} show 4 or more players leaving early with no off-minute.",
      "i" = "Their lineup minutes look wrong (or the match was cut short), not red cards, so nobody in them is treated as sent off."))
    lu[n_exit >= 4L, early_exit := FALSE]
  }
  lu[, n_exit := NULL]
  lu[, end_min := fifelse(!is.na(off) & off > 0, off,
                   fifelse(early_exit, start_min + mins, Inf))]
  # A substitute with no on-minute cannot be placed at all and is dropped,
  # shrinking the recipient pool; that is invisible to any total, so report it.
  n_no_on <- sum(!lu$is_starter & is.na(lu$on))
  if (n_no_on > 0) {
    cli::cli_warn(c(
      "Lineup has {n_no_on} substitute{?s} with no on-minute.",
      "i" = "They are dropped from the spread.",
      "x" = "That misallocates pools without changing any total."))
  }
  lu[, early_exit := NULL]
  lu <- lu[!is.na(start_min)]

  # Cartesian within (match, team), then filter to the stint. Each bucket keeps
  # only the players actually on.
  j <- merge(buck, lu, by = c("match_id", "team_id"), allow.cartesian = TRUE)
  j <- j[stint_min >= start_min & stint_min < end_min]
  n_buck <- nrow(buck)
  tab_bid <- tabulate(j$.bid, nbins = n_buck)

  # Weight. Flat by default: every player on the pitch takes an equal share.
  # `dacts_share` tilts ONLY the defensive pool's credit half toward whoever
  # actually made defensive acts in the match.
  j[, w := 1]
  if (dacts_share > 0) {
    da <- switch(dacts_measure,
                 count       = .ng_defensive_acts(actions),
                 act_value   = .ng_defensive_acts(actions, weight_by_value = TRUE),
                 named_value = .ng_defensive_value(p))
    j[da, dacts := i.dacts, on = c("match_id", "player_id")]
    j[is.na(dacts), dacts := 0]
    tilt <- j$entry %in% "defence" & j$half %in% "credit"
    # Normalised within the bucket, so the blend is between two shares rather
    # than between a share and a raw count.
    j[, .dsum := sum(dacts), by = .bid]
    flat_v <- 1 / tab_bid[j$.bid]
    dshare_v <- j$dacts / j$.dsum
    dshare_v[!is.finite(dshare_v)] <- flat_v[!is.finite(dshare_v)]
    j[tilt, w := (1 - dacts_share) * flat_v[tilt] + dacts_share * dshare_v[tilt]]
    j[, .dsum := NULL]
  }

  # KEEPERS IN THE POOLS (Pete, 2026-09-23). Keepers share every pool, but only
  # for play in their own third (`keeper_outside_weight`, default 0): unnamed
  # value near his goal is partly his; a turnover or a carry at the other end is
  # not. Measured on ENG 2024-25, keepers average -0.230 a game sharing
  # everything flat, -0.134 out of the defensive pool, -0.035 own-third-only
  # (spread 0.114 either way), with each outfield position giving back ~0.013.
  # `keeper_pool_blame` / `keeper_pool_credit` scale his defensive-pool weight
  # further (both 1 by default). A substitute keeper is listed as "Substitute"
  # in the feed and is not recognised (rare).
  kb <- j$is_keeper & j$entry %in% "defence" & j$half %in% "blame"
  j[kb, w := w * keeper_pool_blame]
  kc <- j$is_keeper & j$entry %in% "defence" & j$half %in% c("credit", "credit_flat")
  j[kc, w := w * keeper_pool_credit]
  # Outside his own third a keeper's weight in ANY pool is keeper_outside_weight
  # (1 = shares like anyone; 0 = own third only).
  j[j$is_keeper & j$zone %in% "rest", w := w * keeper_outside_weight]
  j[, wsum := sum(w), by = .bid]
  if (any(j$wsum <= 0)) {
    zero_w <- which(j$wsum <= 0)
    j[zero_w, `:=`(w = 1, wsum = as.numeric(tab_bid[.bid]))]
  }
  n_on_vec <- tab_bid[tab_bid > 0L]
  j[, `:=`(value_home = value_home * w / wsum, value_own = value_own * w / wsum)]

  # Conservation cannot see this: dividing a pool among three players instead of
  # eleven still balances perfectly, it just pays the wrong, smaller group. So
  # assert the squad size directly. A team is eleven players until a red card,
  # so a median outside 10-11 means the stint logic is wrong, not the football.
  # A MEDIAN IS THE WRONG GUARD ON ITS OWN. It is robust by construction, so
  # just under half of all buckets could hold 3 players and it would still read
  # 11 -- which is exactly the failure this check exists to catch, merely
  # confined to a minority (one competition's lineup feed, one substitution
  # pattern). So check the share of bad buckets too, not only the centre.
  med_on <- stats::median(n_on_vec)
  bad_share <- mean(n_on_vec < 10 | n_on_vec > 11)
  if (length(n_on_vec) == 0L || med_on < 10 || med_on > 11 || bad_share > 0.02) {
    cli::cli_abort(c(
      "Pool spread: median {round(med_on, 1)} player{?s} per (match, team, period, minute) and {round(100 * bad_share, 1)}% of buckets outside 10-11.",
      "x" = "A side is eleven players; anything else means the stint logic misread the lineup.",
      "i" = "A pool divided among the wrong, smaller group still conserves perfectly, so no total will tell you.",
      "i" = "Opta uses 0, not NA, for 'not substituted' -- check {.field sub_on_minute} / {.field sub_off_minute}."
    ))
  }

  spread <- j[, .(match_id, action_id = NA_integer_, player_id, team_id,
                  role = paste0(role, "_spread"), entry, play_type = "pool",
                  value_home, is_home = NA)]

  # Pools with no lineup to spread onto: reported, not dropped.
  orphan <- buck[tab_bid == 0L]
  if (nrow(orphan) > 0) {
    cli::cli_warn(paste0(
      "{format(nrow(orphan), big.mark = ',')} pool bucket{?s} worth ",
      "{round(sum(orphan$value_home), 2)} goals have no lineup for their team ",
      "and stay unspread -- they are kept so the match total still balances."))
    orphan_rows <- orphan[, .(match_id, action_id = NA_integer_,
                              player_id = NA_character_, team_id, role, entry,
                              play_type = "pool", value_home, is_home = NA)]
    spread <- data.table::rbindlist(list(spread, orphan_rows), use.names = TRUE)
  }

  out <- data.table::rbindlist(list(rest, spread), use.names = TRUE, fill = TRUE)

  # Re-derive the frame flags for the new rows.
  hm <- unique(p[!is.na(is_home), .(match_id, team_id, is_home)])
  out[, is_home := NA]
  out[hm, is_home := i.is_home, on = c("match_id", "team_id")]
  out[, value_own := fifelse(is_home %in% TRUE, value_home, -value_home)]
  if (!has_entry) out[, entry := NULL]

  if (isTRUE(verbose)) {
    cli::cli_alert_success(paste0(
      "Pools spread: {format(nrow(pools), big.mark = ',')} pool payment{?s} ",
      "became {format(nrow(spread), big.mark = ',')} player payment{?s} ",
      "across {format(nrow(buck), big.mark = ',')} (match, team, minute) bucket{?s}."))
  }

  out[]
}


# =============================================================================
# STEP 5 -- THE TEAM CONVENTION (double entry)
# =============================================================================

#' Split each action twice, once per side
#'
#' The ESPN Net Points convention, which is what the metric actually does.
#' ESPN's own worked example: "Adding the Net Points for all of the Sixers in
#' that game equates to a plus-2. They beat the Dallas Mavericks 118-116."
#'
#' Each team's players sum to **that team's own goal difference** -- +2 for the
#' winner, -2 for the loser, zero across the match. Every unit of value is
#' allocated twice: once as credit on the side that earned it, once as blame on
#' the side that conceded it.
#'
#' Torp ships this too, as of 1.7.0 / rating vintage v6 (2026-09-08). Its
#' scoping doc `torpverse/docs/plans/NET-POINTS-TEAM-SUM-CONVENTION.md`
#' (2026-09-07) recommended against building it on AFL data, and torp shipped it
#' the next day anyway on Pete's explicit call -- against its own repeatability
#' measurements, because what it buys is a number answering who won the game
#' rather than who played well. **Cite the decision log, not a dated plan:** an
#' earlier version of this comment repeated the plan's recommendation as if it
#' still stood, which it had not for two weeks.
#'
#' What that plan got right is the cost, and it still holds. AFL play-by-play
#' carries no per-moment on-ground state, so its defensive half is spread almost
#' entirely by proxy. Football has that state -- Opta lineups give each player's
#' exact sub-on and sub-off minute -- and names the defender on 17.6% of raw
#' ledger value where AFL chains names one on none of it. Measured here, 39.1%
#' of total absolute value is proxy-spread (68.4% of the defensive half, 21.8%
#' of the offensive half); the plan feared ~55% for AFL.
#'
#' Why the arithmetic works out. Team A's total is the sum of its own actions'
#' values minus the sum of B's, and that difference is already the goal
#' difference -- measured at cor 0.9839, slope 1.0009 on ENG 2024-2025. No
#' reconciliation, no residual, no forced level. The identity falls out of double
#' entry rather than being imposed on top of it.
#'
#' @param dt Prepared actions, as `.ng_credit_terms()` takes them.
#' @param shares Output of `ng_shares()`.
#'
#' @return Payments in each recipient's **own** frame, tagged `entry`
#'   ("offence" or "defence") as well as `role` and `play_type`. Oliver splits
#'   his published numbers the same way (Jokic +365 offence, +61 defence).
#' @keywords internal
.ng_credit_terms_team <- function(dt, shares) {
  d <- .ng_prepare_terms(dt)
  n <- nrow(d)
  NAc <- rep(NA_character_, n)
  sh <- shares

  # Own frame throughout: v is what the action was worth to the team that took
  # it. The defending side is charged -v.
  v <- d$epv_delta
  v[is.na(v)] <- 0
  att <- d$team_id
  def <- d$opp_team_id

  p <- list()
  add <- function(sel, player, team, value, role, entry) {
    sel <- sel %in% TRUE
    if (!any(sel)) return(invisible(NULL))
    p[[length(p) + 1L]] <<- data.table::data.table(
      match_id = d$match_id[sel], action_id = d$action_id[sel],
      player_id = player[sel], team_id = team[sel],
      role = role, entry = entry, play_type = d$action_type[sel],
      value_own = value[sel])
    invisible(NULL)
  }

  # ---- OFFENCE: +v to the side that acted --------------------------------
  keep <- v * (1 - sh$off_pool)

  # THE xGOT SPLIT (Pete, 2026-09-23). Where a shot has xGOT, its value
  # (outcome - xG) is two steps: the STRIKE, xG -> xGOT (0 off target), which
  # is the shooter's; and the FINISH, xGOT -> 1 (goal) or -> 0 (saved), which is
  # the keeper's duel. Each step is split like any action of its sign: a gain
  # mostly to the shooter, a loss mostly to his team. `finish` is v - strike, so
  # the two always add to the row. Own goals and shots without xGOT keep the
  # single-step rule below.
  og <- if ("is_own_goal" %in% names(d)) d$is_own_goal %in% TRUE else rep(FALSE, n)
  xg0 <- if ("epv" %in% names(d)) d$epv else rep(NA_real_, n)
  # THE AFTERMATH (Pete, 2026-09-23; see .ng_shot_aftermath()). Where the shot
  # was repriced, its start is xG + (1 - xG) * A and `shot_xg` keeps the xG. The
  # aftermath step is the row minus the goal part (outcome - xG): what the shot
  # left behind against what a shot like it usually does. It is split by sign
  # like the others, and the goal part runs through the rules below unchanged.
  aft <- rep(0, n)
  if ("shot_xg" %in% names(d)) {
    has_sx <- d$is_shot & !og & is.finite(d$shot_xg)
    xg0 <- data.table::fifelse(has_sx, d$shot_xg, xg0)
    aft <- data.table::fifelse(has_sx, v - ((d$result %in% "success") - d$shot_xg), 0)
    v <- v - aft
    keep <- v * (1 - sh$off_pool)
  }
  xgt <- if ("xgot" %in% names(d)) d$xgot else rep(NA_real_, n)
  scale <- if ("shot_scale" %in% names(d)) as.numeric(d$shot_scale) else rep(1, n)
  split <- d$is_shot & !og & is.finite(xg0) & is.finite(xgt) & is.finite(scale) & scale >= 0
  strike <- data.table::fifelse(split, (xgt - xg0) * scale, 0)
  finish <- data.table::fifelse(split, v - strike, 0)
  # The FINISH is whatever happened after the strike, and it is paid whenever it
  # is not zero: a goal (-> 1), a save (-> 0), or a live rebound. The last one
  # is real: when a shot is followed by another shot, calculate_action_epv()
  # gives the first the rebound's xG as its end value (106 shots on ENG
  # 2024-25), so an off-target or blocked shot can finish well above 0 -- the
  # ball stayed live. An earlier version paid the finish only on target and
  # dropped those 106 from the row; the double-entry check caught it.
  on_target <- split & (xgt > 0 | d$result %in% "success")
  fin <- split & abs(finish) > 1e-12
  # Every step of a shot is split the same way whatever its sign: the shooter
  # keeps shot_keep, his team the rest (see ng_shares()). Each step has its own
  # role so a player's placement (strike) and his luck against keepers (finish)
  # can be read apart.
  pay_step <- function(sel, x, role) {
    add(sel, d$player_id, att, x * sh$shot_keep, role, "offence")
    add(sel, NAc, att, x * (1 - sh$shot_keep), "pool_off", "offence")
  }
  pay_step(split, strike, "shot_strike")
  pay_step(fin, finish, "shot_finish")
  has_aft <- abs(aft) > 1e-12
  pay_step(has_aft, aft, "shot_aftermath")

  # A shot with no xGOT -- own goals included -- is one step, split the same way.
  pay_step(d$is_shot & !split, v, "shooter")

  # A failed action: the actor keeps exec_blame of it and his own team-mates
  # carry the rest. This is Oliver's asymmetry in its proper place -- WITHIN a
  # team, not between them. His longshot example gives a missed heave 21.8% to
  # the shooter and 19.6% to each of four team-mates; the blame is shared by
  # people who did their own job, and it still sums to the whole miss.
  fail <- !d$is_shot & !d$is_stop & !(d$result %in% "success")
  add(fail, d$player_id, att, v * sh$exec_blame, "actor", "offence")
  add(fail, NAc, att, v * (1 - sh$exec_blame), "pool_off", "offence")

  # A completed pass with a named receiver splits by difficulty (torp D6).
  pass <- !d$is_shot & !d$is_stop & d$result %in% "success" & d$has_receiver &
    d$action_type == "pass" & !is.na(d$xpass)
  add(pass, d$player_id, att, keep * (1 - d$xpass), "actor", "offence")
  add(pass, d$receiver_player_id, att, keep * d$xpass, "receiver", "offence")
  add(pass, NAc, att, v * sh$off_pool, "pool_off", "offence")

  # A shot-stopping row's value IS the rebound (measured: mean epv_delta -0.0236
  # when the attacking team regathers and +0.0236 when it does not, exactly
  # symmetric). It must follow the rebound rule, not the generic branch, or the
  # stopper keeps 90% of it as an ordinary on-ball action and `reb_named` never
  # applies. That is what happened until 2026-09-21: `reb_named` was implemented
  # in the margin convention only, and the team convention -- the default -- fell
  # through to `other`. Neither row-level assertion could see it, because paying
  # the wrong recipient the right amount conserves perfectly.
  stop_row <- d$is_stop & d$stop_has_shot
  add(stop_row, d$player_id, att, v * sh$reb_named, "stopper_rebound", "offence")
  add(stop_row, NAc, att, v * (1 - sh$reb_named), "pool_def", "offence")
  # Orphan stop: no shot to credit, so no rebound to charge. Whole row to pool.
  add(d$is_stop & !d$stop_has_shot, NAc, att, v, "pool_def", "offence")

  other <- !d$is_shot & !d$is_stop & d$result %in% "success" & !(pass %in% TRUE)
  add(other, d$player_id, att, keep, "actor", "offence")
  add(other, NAc, att, v * sh$off_pool, "pool_off", "offence")

  # ---- DEFENCE: -v to the side that conceded it ---------------------------
  # Where the feed names the defender, he takes named_share and his team-mates
  # the rest; where it does not, the whole entry is the team's.
  w <- -v
  named <- data.table::fifelse(
    !is.na(d$stopper_id) & d$is_shot, d$stopper_id,
    data.table::fifelse(d$is_turnover, d$winner_id, NA_character_))

  # Split shots, defending side. STRIKE (-strike): a named stopper on a shot
  # that was NOT on target is a blocker, and takes named_share; otherwise the
  # team pool. FINISH (-finish, whenever it is not zero -- see `fin` above):
  # the stopper the feed names takes named_share, else the side's keeper when
  # the shot was on target or scored, else nobody; the pool takes the rest.
  kp <- if ("keeper_id" %in% names(d)) d$keeper_id else NAc
  blocker <- data.table::fifelse(split & !on_target, d$stopper_id, NA_character_)
  add(split & !is.na(blocker), blocker, def, -strike * sh$named_share, "defender", "defence")
  add(split & !is.na(blocker), NAc, def, -strike * (1 - sh$named_share), "pool_def", "defence")
  add(split & is.na(blocker), NAc, def, -strike, "pool_def", "defence")
  # Who is named on the finish: the stopper the feed names; failing that, the
  # side's keeper when the shot was on target or scored; otherwise nobody.
  saver <- data.table::fifelse(!is.na(d$stopper_id), d$stopper_id,
                               data.table::fifelse(on_target, kp, NA_character_))
  add(fin & !is.na(saver), saver, def, -finish * sh$named_share, "defender", "defence")
  add(fin & !is.na(saver), NAc, def, -finish * (1 - sh$named_share), "pool_def", "defence")
  add(fin & is.na(saver), NAc, def, -finish, "pool_def", "defence")

  # The aftermath's other side: nobody is named, the pool takes it.
  add(has_aft, NAc, def, -aft, "pool_def", "defence")

  named[split] <- NA_character_
  rest <- !split
  has <- rest & !is.na(named)
  add(has, named, def, w * sh$named_share, "defender", "defence")
  add(has, NAc, def, w * (1 - sh$named_share), "pool_def", "defence")
  add(rest & !has, NAc, def, w, "pool_def", "defence")

  out <- data.table::rbindlist(p, use.names = TRUE)
  out[]
}


#' Check each team's players against that team's own goal difference
#'
#' The team convention's identity: for a 3-1 win the winners sum to +2 and the
#' losers to -2, and the match sums to zero. Unlike the margin convention this
#' is checked per team, not per match.
#'
#' Like `ng_check_conservation()` this is a report, not a gate, and it measures
#' the RAW ledger -- before [ng_reconcile_margin()] forces each team onto its
#' scoreline. That gap is the thing worth watching: on ENG 2024-2025 it is a
#' median 0.20 goals per team-match, and the reconciliation that closes it is
#' only safe while it stays small. If this report moves, the reconciliation is
#' quietly doing more of the work than the ledger is, which is the failure torp
#' recorded for its `half_margin` mode (residual 102% of the value, players
#' reordered). Read this number before trusting the reconciled one.
#'
#' @param pay Payments from `ng_build_ledger(convention = "team")`
#' @param fixtures Fixtures with `match_id`, `home_team_id`, `home_score`,
#'   `away_score`
#' @param verbose Print the summary. Default `TRUE`.
#'
#' @return One row per team-match: `own_total`, `own_gd`, `err`.
#' @family net_goals
#' @export
ng_check_team_totals <- function(pay, fixtures, verbose = TRUE) {
  fx <- data.table::as.data.table(fixtures)[
    , .(match_id, home_team_id, away_team_id,
        home_score = as.numeric(home_score), away_score = as.numeric(away_score))]
  t <- data.table::as.data.table(pay)[
    , .(own_total = sum(value_own, na.rm = TRUE)), by = .(match_id, team_id)]
  t <- merge(t, fx, by = "match_id")
  t <- t[(team_id == home_team_id | team_id == away_team_id) &
           !is.na(home_score) & !is.na(away_score)]
  t[, own_gd := fifelse(team_id == home_team_id,
                        home_score - away_score, away_score - home_score)]
  t[, err := own_total - own_gd]

  if (isTRUE(verbose) && nrow(t) > 0) {
    zero <- t[, .(s = sum(own_total)), by = match_id]
    cli::cli_alert_info(paste0(
      "Team totals over {nrow(t)} team-match{?es}: ",
      "cor {round(stats::cor(t$own_total, t$own_gd), 4)}, ",
      "slope {round(stats::coef(stats::lm(own_gd ~ own_total, t))[2], 4)}, ",
      "median |error| {round(stats::median(abs(t$err)), 3)} goal{?s}, ",
      "max {round(max(abs(t$err)), 3)}; ",
      "the two sides cancel to {format(max(abs(zero$s)), digits = 3, scientific = TRUE)}"))
  }

  t[]
}


#' Assert the two entries for an action cancel
#'
#' Under the team convention every action is booked twice -- once to the side
#' that acted, once negated to the side that conceded -- so its payments sum to
#' zero. That is what makes a match sum to zero and each team to its own goal
#' difference, with no reconciliation anywhere.
#'
#' @param dt Prepared actions with `epv_delta`
#' @param pay Payments from `.ng_credit_terms_team()`
#' @param tol Absolute tolerance per action and per side. Default 1e-9.
#' @keywords internal
.ng_assert_double_entry <- function(dt, pay, tol = 1e-9) {
  chk <- pay[, .(
    net = sum(value_own, na.rm = TRUE),
    o   = sum(data.table::fifelse(entry == "offence", value_own, 0), na.rm = TRUE)
  ), by = .(match_id, action_id)]
  bad <- chk[abs(net) > tol]
  if (nrow(bad) > 0) {
    worst <- bad[which.max(abs(bad$net))]
    cli::cli_abort(c(
      "Double entry does not cancel on {format(nrow(bad), big.mark = ',')} action{?s}.",
      "x" = "Worst: match {worst$match_id} action {worst$action_id} nets {round(worst$net, 6)} instead of 0.",
      "i" = "Every action must be booked +v to the side that acted and -v to the side that conceded."
    ))
  }

  # And each side's half must equal the action's own value, not merely cancel:
  # two equal and opposite halves of the WRONG size would pass the check above.
  want <- dt[, .(match_id, action_id, v = fifelse(is.na(epv_delta), 0, epv_delta))]
  want[chk, o := i.o, on = c("match_id", "action_id")]
  want[is.na(o), o := 0]
  bad2 <- want[abs(o - v) > tol]
  if (nrow(bad2) > 0) {
    worst <- bad2[which.max(abs(bad2$o - bad2$v))]
    cli::cli_abort(c(
      "The offensive half does not equal the action's value on {format(nrow(bad2), big.mark = ',')} action{?s}.",
      "x" = "Worst: match {worst$match_id} action {worst$action_id} is worth {round(worst$v, 6)} and books {round(worst$o, 6)}."
    ))
  }
  invisible(TRUE)
}


#' Count each player's defensive acts in a match
#'
#' The weight behind `ng_spread_pools(dacts_share = )`. Successful tackles,
#' interceptions, clearances, recoveries, aerials and keeper actions -- the
#' things a player visibly did to win or deny the ball.
#'
#' Two caveats worth stating rather than discovering later. It counts the
#' **whole match**, so a pool generated in the 10th minute is routed partly by
#' acts made in the 80th; that is acceptable for a descriptive metric and would
#' not be for a predictive one. And it counts acts, not their value, so a
#' routine clearance weighs the same as a goal-line block.
#'
#' @param actions SPADL actions with `match_id`, `player_id`, `action_type`,
#'   `result`, and `epv_delta` when `weight_by_value` is `TRUE`.
#' @param weight_by_value Weight each act by how much its own `epv_delta` moved
#'   the game rather than counting it. Fixes "a routine clearance weighs the
#'   same as a goal-line block" without reaching for the player's own payments,
#'   which is what made `.ng_defensive_value()` run away.
#' @return `match_id`, `player_id`, `dacts`.
#' @keywords internal
.ng_defensive_acts <- function(actions, weight_by_value = FALSE) {
  a <- data.table::as.data.table(actions)
  a <- a[action_type %chin% NG_DEFENSIVE_ACTIONS & result %in% "success" &
           !is.na(player_id) & nzchar(as.character(player_id))]
  if (!isTRUE(weight_by_value)) return(a[, .(dacts = .N), by = .(match_id, player_id)])
  if (!"epv_delta" %in% names(a)) {
    cli::cli_abort("{.code weight_by_value = TRUE} needs {.field epv_delta} on the actions.")
  }
  a[, .(dacts = sum(pmax(epv_delta, 0), na.rm = TRUE)), by = .(match_id, player_id)]
}

#' Actions counted as defensive acts
#'
#' Measured per 90 on ENG 2024-2025: Defender 12.18, Defensive Midfielder 10.58,
#' Midfielder 10.02, Attacking Midfielder 6.89, Striker 5.48. So a fully
#' defensive-acts spread gives defenders 44.9% of their team's pool against 9.1%
#' under a flat one.
#'
#' **`keeper_pick_up` and `keeper_claim` are deliberately excluded.** With them
#' in, a keeper counted 11.88 acts a 90 -- effectively a defender's 12.18 -- of
#' which picking the ball up alone was 5.78 (48.6%). Routing on raw counts then
#' made the keeper the best position in the league at `dacts_share = 1`
#' (+0.171 a 90 against every outfield position between -0.039 and -0.001).
#'
#' The reason it is wrong is that the same event was paying him twice through
#' different doors: `keeper_pick_up` already credits him +0.1235 a 90 directly
#' as the actor, *and* bought him the defensive pool share on top. The two
#' figures quoted for that event are different quantities and should not be
#' expected to match: 4,396 events at mean `epv_delta` +0.0237 is +104.2 goals
#' of raw row value, of which he is paid +93.8 after the 10% `off_pool` slice. Collecting a ball that is
#' already safe is a state change, not a defensive act. Without the two,
#' a keeper counts 5.24 a 90 against outfielders' 9.81.
#'
#' `keeper_save` and `keeper_punch` stay: those are shot-stopping.
#'
#' @keywords internal
NG_DEFENSIVE_ACTIONS <- c("tackle", "interception", "clearance", "keeper_save",
                          "ball_recovery", "aerial", "keeper_punch")


#' Value each player's named defensive work in a match
#'
#' The default weight behind `ng_spread_pools(dacts_share = )`. Where
#' `.ng_defensive_acts()` counts acts and lets a routine clearance weigh the
#' same as a goal-line block, this uses the ledger's own valuation of the
#' defensive work the feed *did* name him for, and spreads the work it could not
#' name in proportion to it.
#'
#' Only positive payments count. A named defensive payment is a credit almost by
#' construction -- the defender is paid `-v` on an action that cost the attacker
#' `v` -- but the sign is clamped rather than assumed, so a negative one reduces
#' a player to no claim on the pool instead of a negative claim, which would
#' invert his share.
#'
#' This is self-referential by design: the pool is routed by the ledger's own
#' numbers. `dacts_share` is what keeps it from running away, because every
#' setting below 1 blends it with a flat share, so a player who was never named
#' still holds a floor.
#'
#' @param pay Payments from `ng_build_ledger(convention = "team")`.
#' @return `match_id`, `player_id`, `dacts`.
#' @keywords internal
.ng_defensive_value <- function(pay) {
  p <- data.table::as.data.table(pay)
  if (!"entry" %in% names(p)) {
    cli::cli_abort(c(
      "{.code dacts_measure = \"value\"} needs the {.field entry} tag.",
      "i" = "It is set by {.code ng_build_ledger(convention = \"team\")}; the margin convention does not produce one."))
  }
  d <- p[entry %in% "defence" & role %in% "defender" &
           !is.na(player_id) & nzchar(as.character(player_id))]
  d[, .(dacts = sum(pmax(value_own, 0), na.rm = TRUE)), by = .(match_id, player_id)]
}


#' Route a payment whose recipient the feed does not name into a team pool
#'
#' A payment with no player would be dropped by any per-player aggregation --
#' silently, because the team totals are untouched by the loss. Both conventions
#' need this, and for a while only the margin one had it: the team branch
#' returned before reaching it, so an action with no attributed player produced
#' an `actor` row with `player_id = NA` that sat outside `ng_spread_pools()`
#' (which only touches pool roles) and vanished from every player-level rollup.
#'
#' @param pay Payments with `player_id`, `role`.
#' @return The same payments with unnamed non-pool rows re-tagged as pools.
#' @keywords internal
.ng_pool_unnamed <- function(pay) {
  unnamed <- (is.na(pay$player_id) | !nzchar(as.character(pay$player_id))) &
    !(pay$role %chin% c("pool_off", "pool_def"))
  if (any(unnamed)) {
    pool_role <- if ("entry" %in% names(pay)) {
      fifelse(pay$entry[unnamed] %in% "defence", "pool_def", "pool_off")
    } else "pool_off"
    pay[unnamed, `:=`(role = pool_role, player_id = NA_character_)]
  }
  pay
}


# =============================================================================
# STEP 6 -- PER-GAME AGGREGATION
# =============================================================================

#' Aggregate net goals to one row per player-match
#'
#' Turns the payment ledger into the frame the rating layer consumes. The
#' column contract deliberately matches `aggregate_player_game_epv()`'s --
#' `player_id`, `player_name`, `match_date`, `minutes_played`,
#' `epv_offensive`, `epv_defensive` -- so `calculate_epr_regression()` can be
#' pointed at either without changing, and the two can be gated against each
#' other on identical footing.
#'
#' **The offence/defence split means something different here, and it is the
#' better of the two.** `aggregate_player_game_epv()` splits by bucketing action
#' types (passing and shooting are offensive, tackles and keeper handling
#' defensive), which is presentational -- re-bucketing an action changes the
#' split and not the total. Net goals splits by which half of the double entry
#' the payment sits on: `offence` is the side that acted, `defence` the side
#' that conceded. Every player is paid on both halves of every action his team
#' is involved in, so a defender who never touches the ball still has a
#' defensive number, which is the whole point.
#'
#' Pools must be spread first. A payment with no player is real value, and
#' dropping it here would quietly shrink a player-game total while every team
#' total stayed correct -- so an unspread pool aborts rather than being skipped.
#'
#' @param pay Payments from `ng_spread_pools()`.
#' @param lineups Opta lineups, for minutes, names, date, league and season.
#' @param verbose Print a summary. Default `TRUE`.
#'
#' @return One row per player-match: identifiers, `minutes_played`,
#'   `net_goals`, `epv_offensive`, `epv_defensive`, and one `ng_*` column per
#'   role so a rating layer can choose its own grouping rather than inheriting
#'   this one (torp D3: store tags, group later).
#'
#' @family net_goals
#' @export
ng_player_game <- function(pay, lineups, verbose = TRUE) {
  p <- data.table::as.data.table(pay)

  unspread <- p$role %chin% c("pool_off", "pool_def")
  if (any(unspread)) {
    cli::cli_abort(c(
      "{format(sum(unspread), big.mark = ',')} payment{?s} are still unspread team pools.",
      "i" = "Run {.fn ng_spread_pools} first: a pool has no player, so aggregating now would drop that value from every player-game while the team totals stayed correct.",
      "i" = "Unspread pools carry {round(sum(abs(p$value_own[unspread])), 1)} goals of absolute value here."))
  }
  p <- p[!is.na(player_id) & nzchar(as.character(player_id))]

  if (!"entry" %in% names(p)) {
    cli::cli_abort(c(
      "{.fn ng_player_game} needs the {.field entry} tag to split offence from defence.",
      "i" = "It is set by {.code ng_build_ledger(convention = \"team\")}."))
  }

  # Single aggregation over the payment table; tot, halves, and roles all roll up from it.
  agg <- p[, .(v = sum(value_own, na.rm = TRUE)),
           by = .(match_id, player_id, team_id, entry, role)]
  tot <- agg[, .(net_goals = sum(v)), by = .(match_id, player_id, team_id)]
  halves <- data.table::dcast(
    agg[, .(v = sum(v)), by = .(match_id, player_id, entry)],
    match_id + player_id ~ entry, value.var = "v", fill = 0)
  for (nm in c("offence", "defence")) if (!nm %in% names(halves)) halves[, (nm) := 0]
  data.table::setnames(halves, c("offence", "defence"),
                       c("epv_offensive", "epv_defensive"))

  # One column per role. A rating layer that wants three channels, or five, can
  # build them from these rather than inheriting whatever grouping suited the
  # display -- the same reason torp keeps role tags rather than fixed channels.
  roles <- data.table::dcast(
    agg[, .(v = sum(v)), by = .(match_id, player_id, role)],
    match_id + player_id ~ role, value.var = "v", fill = 0)
  rcols <- setdiff(names(roles), c("match_id", "player_id"))
  data.table::setnames(roles, rcols, paste0("ng_", rcols))

  out <- merge(tot, halves, by = c("match_id", "player_id"))
  out <- merge(out, roles, by = c("match_id", "player_id"))

  lu <- data.table::as.data.table(lineups)
  keep <- intersect(c("match_id", "player_id", "player_name", "match_date",
                      "minutes_played", "competition", "season"), names(lu))
  lu <- unique(lu[, ..keep], by = c("match_id", "player_id"))
  out <- merge(out, lu, by = c("match_id", "player_id"), all.x = TRUE)
  if ("competition" %in% names(out)) data.table::setnames(out, "competition", "league")
  if ("minutes_played" %in% names(out)) {
    out[, minutes_played := suppressWarnings(as.numeric(minutes_played))]
  }

  n_nolu <- sum(is.na(out$minutes_played))
  if (n_nolu > 0) {
    cli::cli_warn(paste0(
      "{format(n_nolu, big.mark = ',')} player-match row{?s} have no lineup entry, ",
      "so no minutes, name, date or league. They keep their net goals and will ",
      "be dropped by any rating layer that needs minutes."))
  }

  data.table::setcolorder(out, intersect(
    c("player_id", "player_name", "match_id", "team_id", "match_date", "league",
      "season", "minutes_played", "net_goals", "epv_offensive", "epv_defensive"),
    names(out)))

  if (isTRUE(verbose)) {
    cli::cli_alert_success(paste0(
      "Per-game: {format(nrow(out), big.mark = ',')} player-match row{?s} over ",
      "{uniqueN(out$match_id)} match{?es}; net goals sum {round(sum(out$net_goals), 3)} ",
      "(zero across a full set of matches, because every action is booked to both sides)."))
  }

  out[]
}


# =============================================================================
# STEP 7 -- THE RATING-LAYER ADJUSTMENT
# =============================================================================

#' Position-centre per-game net goals for the rating layer
#'
#' The two-layer split, made explicit. The ledger conserves and therefore
#' carries no baseline: the moment a positional mean is subtracted, a team's
#' players stop summing to its goal difference. Predicting is a different job
#' with different rules, so the centring belongs here, downstream, where
#' breaking conservation is allowed and useful.
#'
#' **What this mirrors, and why it is needed for a fair comparison.** Production
#' EPR is fed `epv_offensive_adj` / `epv_defensive_adj` renamed to the raw
#' names (`data-raw/match-predictions-opta/build_epr_weekly.R:63-66`) -- the
#' position-centred columns produced at export by `10b_export_game_logs.R`, not
#' the raw ones. `ng_player_game()` emits raw net goals. Feeding those two to
#' `calculate_epr_regression()` unchanged would compare a centred input against
#' an uncentred one and attribute the difference to the ledger, which it is not.
#' This function removes that confound.
#'
#' Centring is per position **and season**: position means drift between
#' seasons, and a single pooled mean would carry one season's shape into
#' another. Measured on ENG 2024-2025 the means run from +0.088 for a striker
#' to -0.035 for a defender per player-game -- small, real, and exactly the
#' systematic offset a rating should not reward or punish a player for.
#'
#' @param player_game Output of `ng_player_game()`, or any per-game frame with
#'   `player_id`, `epv_offensive` and `epv_defensive` -- the gate runs this on
#'   the production credit layer too, so both arms are centred identically and
#'   only the allocation differs.
#' @param positions A player-to-position map with `player_id` and `position`,
#'   e.g. from `get_player_positions()`. Rows whose position is unknown are
#'   centred on the all-player mean rather than dropped, and reported.
#' @param by_season Centre within season as well as position. Default `TRUE`.
#' @param verbose Print a summary. Default `TRUE`.
#'
#' @return The same frame with `epv_offensive` and `epv_defensive` replaced by
#'   their centred values, the originals kept as `*_raw`, and `net_goals_raw`
#'   preserved. The column names are deliberately unchanged so this is a
#'   drop-in for `calculate_epr_regression()`.
#'
#' @family net_goals
#' @export
ng_adjust_for_rating <- function(player_game, positions, by_season = TRUE,
                                 verbose = TRUE) {
  d <- data.table::as.data.table(player_game)
  need <- c("player_id", "epv_offensive", "epv_defensive")
  missing <- setdiff(need, names(d))
  if (length(missing)) {
    cli::cli_abort("{.fn ng_adjust_for_rating} needs column{?s} {.val {missing}}.")
  }

  pos <- unique(data.table::as.data.table(positions)[, .(player_id, position)],
                by = "player_id")
  d <- merge(d, pos, by = "player_id", all.x = TRUE)
  n_nopos <- sum(is.na(d$position))
  if (n_nopos > 0) {
    # Centred on everyone rather than dropped: a player with no position map is
    # still a player, and dropping him would quietly shrink the rating pool.
    d[is.na(position), position := "__unknown__"]
    if (isTRUE(verbose)) {
      cli::cli_warn(paste0(
        "{format(n_nopos, big.mark = ',')} player-match row{?s} have no position ",
        "and are centred together as one group."))
    }
  }

  # `net_goals` is this ledger's name for the total, but the function's job is
  # centring a per-game frame and it is used on the production credit layer too
  # (which has no such column) so the gate can hold everything else constant.
  # Derive it where it is absent rather than demanding it.
  if (!"net_goals" %in% names(d)) d[, net_goals := epv_offensive + epv_defensive]
  d[, `:=`(net_goals_raw = net_goals,
           epv_offensive_raw = epv_offensive,
           epv_defensive_raw = epv_defensive)]

  grp <- if (isTRUE(by_season) && "season" %in% names(d)) {
    c("position", "season")
  } else {
    "position"
  }
  if (isTRUE(by_season) && !"season" %in% names(d)) {
    cli::cli_warn("No {.field season} column: centring by position only.")
  }

  d[, epv_offensive := epv_offensive - mean(epv_offensive, na.rm = TRUE), by = grp]
  d[, epv_defensive := epv_defensive - mean(epv_defensive, na.rm = TRUE), by = grp]
  d[, net_goals := epv_offensive + epv_defensive]

  if (isTRUE(verbose)) {
    shift <- d[, .(m = mean(net_goals_raw, na.rm = TRUE)), by = position][order(-m)]
    cli::cli_alert_success(paste0(
      "Centred {format(nrow(d), big.mark = ',')} player-match row{?s} by ",
      "{paste(grp, collapse = ' x ')}; position means removed ran from ",
      "{round(max(shift$m), 3)} to {round(min(shift$m), 3)} net goals a game. ",
      "The ledger's own totals are untouched -- {.field net_goals_raw} keeps them."))
  }

  d[]
}


# =============================================================================
# STEP 8 -- FOLDING VALUE THE PUBLISHED FRAME CANNOT CARRY
# =============================================================================

#' Fold value owed to unpublished players back into their team
#'
#' The ledger pays every player who was on the pitch, because the pool spread
#' reaches all eleven. The published game-logs frame is built from
#' `aggregate_player_game_epv()`, which is ACTION-driven: a substitute who came
#' on for a minute and never touched the ball has no actions, so he has no row.
#' Measured on ENG 2024-2025 that is 45 of 11,472 rows -- every one of them a
#' substitute with 1 to 12 minutes, all genuinely in the lineup.
#'
#' Joining the ledger onto that frame therefore drops their value, and a match's
#' two sides stop cancelling: 0.116 goals instead of ~1e-14. **That is a
#' publishing artefact, not model error, and it is a different problem from the
#' 0.20-goal median gap to the scoreline that [ng_reconcile_margin()] closes.**
#' Nothing here is forced toward a target; the value simply has to land
#' somewhere real. Running this FIRST is what keeps the reconciliation honest --
#' otherwise the gap those 45 rows leave would be charged to the reconciliation
#' as if the model had produced it.
#'
#' So it goes back to the team, spread across the team-mates the frame does
#' carry, by minutes. That is the same rule `.ng_pool_unnamed()` already
#' applies one layer up: a payment with no publishable recipient becomes the
#' team's. After this, a published team's rows sum to exactly what the ledger
#' gave that team, and the only remaining gap to the scoreline is the model's.
#'
#' @param ng Per-game ledger output from `ng_player_game()`. Needs `match_id`,
#'   `player_id`, `team_id`, `minutes_played`, `net_goals`, `ng_offensive`,
#'   `ng_defensive`.
#' @param published A frame with the `match_id` + `player_id` pairs that will be
#'   published.
#' @param verbose Print what was folded. Default `TRUE`.
#' @param value_cols The value columns to fold, first one used in the report.
#'   Default the three net goals columns; the WPA ledger (panna#273) passes its
#'   own.
#'
#' @return `ng` restricted to the published pairs, with each team's totals
#'   preserved exactly.
#'
#' @family net_goals
#' @export
ng_fold_unpublished <- function(ng, published, verbose = TRUE,
                                value_cols = c("net_goals", "ng_offensive", "ng_defensive")) {
  d <- data.table::as.data.table(ng)
  need <- c("match_id", "player_id", "team_id", "minutes_played", value_cols)
  missing <- setdiff(need, names(d))
  if (length(missing)) {
    cli::cli_abort("{.fn ng_fold_unpublished} needs column{?s} {.val {missing}}.")
  }
  keys <- unique(data.table::as.data.table(published)[, .(match_id, player_id)])
  keys[, .published := TRUE]
  d <- merge(d, keys, by = c("match_id", "player_id"), all.x = TRUE)
  d[is.na(.published), .published := FALSE]

  if (all(d$.published)) {
    if (isTRUE(verbose)) {
      cli::cli_alert_success("Every ledger row is published; nothing to fold.")
    }
    d[, .published := NULL]
    return(d[])
  }

  vcols <- value_cols
  # What each team is owed by players the frame will not carry.
  owed <- d[.published == FALSE, lapply(.SD, sum, na.rm = TRUE),
            by = .(match_id, team_id), .SDcols = vcols]
  data.table::setnames(owed, vcols, paste0("owed_", vcols))

  keep <- d[.published == TRUE]
  keep <- merge(keep, owed, by = c("match_id", "team_id"), all.x = TRUE)
  for (v in vcols) {
    ov <- paste0("owed_", v)
    keep[is.na(get(ov)), (ov) := 0]
  }
  # Minutes are the weight, with an equal split as the fallback when a team's
  # published rows somehow carry none -- dropping the value instead would be
  # the very thing this function exists to stop.
  keep[, .w := {
    m <- minutes_played
    m[is.na(m) | m <= 0] <- 0
    if (sum(m) > 0) m / sum(m) else rep(1 / .N, .N)
  }, by = .(match_id, team_id)]
  for (v in vcols) keep[, (v) := get(v) + get(paste0("owed_", v)) * .w]

  n_folded <- sum(!d$.published)
  v_folded <- sum(d[.published == FALSE][[vcols[1]]], na.rm = TRUE)
  keep[, c(".published", ".w", paste0("owed_", vcols)) := NULL]

  # A team that has NO published rows cannot receive its own value back. Report
  # it rather than lose it quietly: the totals below would not balance.
  orphan_teams <- owed[!unique(keep[, .(match_id, team_id)]),
                       on = c("match_id", "team_id")]
  if (nrow(orphan_teams) > 0) {
    cli::cli_warn(paste0(
      "{nrow(orphan_teams)} team-match{?es} have unpublished value but no ",
      "published rows to fold it into; {round(sum(orphan_teams[[paste0('owed_', vcols[1])]]), 3)} ",
      "of {.field {vcols[1]}} cannot be placed."))
  }

  if (isTRUE(verbose)) {
    cli::cli_alert_success(paste0(
      "Folded {n_folded} unpublished row{?s} worth {round(v_folded, 3)} ({vcols[1]}) ",
      "back to their teams; published team totals now match the ledger exactly."))
  }
  keep[]
}


# =============================================================================

#' Force each team's published rows to sum to that team's own goal difference
#'
#' The last gap. After [ng_fold_unpublished()] a match's two sides cancel to
#' rounding, but neither side lands on the scoreline: measured on ENG 2024-2025
#' the median team-match is **0.20 goals** from its own goal difference and the
#' worst is 1.39. The ledger is antisymmetric by construction and anchored to
#' nothing, so what it tracks is the EPV the actions generated, not the goals
#' the match actually produced. Restarts, half-time, and the event types SPADL
#' does not carry all move the state without booking a payment, and that
#' difference has to go somewhere or the metric is not net goals.
#'
#' **torp does exactly this and it is why torp reaches 0.000.**
#' `.np_team_margin()` computes `short = want - tot` per team-match and spreads
#' it across the side by time on ground. This is the same step in goals.
#'
#' ## Why this is safe here and the thing torp rejected was not
#'
#' torp's own docs reject a reconciliation, and the rejection is of a different
#' step: `.np_reconcile(level = "half_margin")`, measured *before* the team-sum
#' convention, whose residual was **102% of** `|net_points|` and reordered
#' players against time on ground. That is a correction larger than the thing it
#' corrects. Sized the same way before this was written, panna's is not:
#'
#' \tabular{lr}{
#'   residual as a share of total `|net_goals|` \tab 7.6% \cr
#'   correlation, per player-game, before vs after \tab 0.9972 \cr
#'   Spearman on season totals \tab 0.9944 \cr
#'   correlation of the residual with minutes \tab 0.0008
#' }
#'
#' Nobody meaningfully reorders and the residual carries no minutes bias, so it
#' is not quietly paying whoever was on the pitch longest. It is in the same
#' range as the `sum`-level reconciliation torp actually ships (3%).
#'
#' ## Where it lands in the offence/defence split
#'
#' All of it on the defensive half, which is what torp does (it books the change
#' against the pool channel, "the honest home for the difference"). The gap is
#' unattributed team-level value, and panna's team pool is already
#' defence-weighted. Splitting it across both halves pro-rata was the
#' alternative and it explodes on a player whose two halves nearly cancel --
#' the same failure torp records from rescaling components.
#'
#' @param ng Per-game frame from [ng_player_game()], optionally already folded
#'   by [ng_fold_unpublished()]. Needs `match_id`, `player_id`, `team_id`,
#'   `minutes_played` and `net_goals`, plus the two halves under either the
#'   `epv_*` or the `ng_*` spelling.
#' @param fixtures Fixtures with `match_id`, `home_team_id`, `away_team_id`,
#'   `home_score`, `away_score`.
#' @param verbose Print the before-and-after error. Default `TRUE`.
#'
#' @return `ng` with `net_goals` and the defensive half adjusted, plus an
#'   `ng_recon` column holding what each player was given, so a reader tracing
#'   one number by hand can see the three parts separately.
#'
#' @family net_goals
#' @export
ng_reconcile_margin <- function(ng, fixtures, verbose = TRUE) {
  d <- data.table::as.data.table(ng)
  def <- if ("ng_defensive" %in% names(d)) "ng_defensive" else "epv_defensive"
  need <- c("match_id", "player_id", "team_id", "minutes_played", "net_goals", def)
  missing <- setdiff(need, names(d))
  if (length(missing)) {
    cli::cli_abort(c(
      "{.fn ng_reconcile_margin} needs column{?s} {.val {missing}}.",
      "i" = "The offence/defence halves may be spelled {.field epv_*} or {.field ng_*}."))
  }

  fx <- data.table::as.data.table(fixtures)[
    , .(match_id, home_team_id, away_team_id,
        home_score = as.numeric(home_score), away_score = as.numeric(away_score))]
  fx <- unique(fx[!is.na(home_score) & !is.na(away_score)], by = "match_id")

  # A row whose team is unknown cannot be reconciled toward any scoreline, and
  # must not silently join one side's pool either. It keeps its ledger value and
  # is reported: on ENG 2024-2025 that is 14 rows, all substitutes the lineups
  # frame has no team for, and they are the entire reason the two sides were
  # not already cancelling to rounding.
  n_noteam <- sum(is.na(d$team_id))
  if (n_noteam > 0) {
    cli::cli_warn(paste0(
      "{n_noteam} row{?s} have no {.field team_id}; they keep their ledger value ",
      "and are left out of the reconciliation, so their match will not cancel exactly."))
  }

  # `%in%`, not `%chin%`: the latter errors outright when its table is not a
  # character vector, and `match_id` arrives as an integer from some loaders in
  # this package (`R/rapm_matrix.R` casts it before its own joins for the same
  # reason). An additive column must not be able to abort a league's export.
  tm <- d[!is.na(team_id) & match_id %in% fx$match_id,
          .(got = sum(net_goals, na.rm = TRUE),
            wsum = sum(pmax(as.numeric(minutes_played), 0), na.rm = TRUE),
            n = .N),
          by = .(match_id, team_id)]
  tm <- merge(tm, fx, by = "match_id")
  tm <- tm[team_id == home_team_id | team_id == away_team_id]
  tm[, want := data.table::fifelse(team_id == home_team_id,
                                   home_score - away_score, away_score - home_score)]
  tm[, short := want - got]
  before <- if (nrow(tm)) stats::median(abs(tm$short)) else NA_real_

  d <- merge(d, tm[, .(match_id, team_id, .short = short, .wsum = wsum, .n = n)],
             by = c("match_id", "team_id"), all.x = TRUE)
  # Minutes are the weight, with an equal split when a team's rows carry none --
  # the same fallback `ng_fold_unpublished()` uses, and for the same reason:
  # dropping the value would defeat the point of the step.
  d[, .w := {
    m <- pmax(as.numeric(minutes_played), 0)
    m[is.na(m)] <- 0
    if (sum(m) > 0) m / sum(m) else rep(1 / .N, .N)
  }, by = .(match_id, team_id)]
  d[, ng_recon := data.table::fifelse(is.na(.short), 0, .short * .w)]
  d[, net_goals := net_goals + ng_recon]
  data.table::set(d, j = def, value = d[[def]] + d$ng_recon)
  d[, c(".short", ".wsum", ".n", ".w") := NULL]

  if (isTRUE(verbose)) {
    chk <- d[!is.na(team_id) & match_id %in% fx$match_id,
             .(got = sum(net_goals, na.rm = TRUE)), by = .(match_id, team_id)]
    chk <- merge(chk, tm[, .(match_id, team_id, want)], by = c("match_id", "team_id"))
    cli::cli_alert_success(paste0(
      "Reconciled {nrow(tm)} team-match{?es} to their own goal difference: ",
      "median |error| {round(before, 3)} -> ",
      "{format(max(abs(chk$got - chk$want)), digits = 3, scientific = TRUE)} (max). ",
      "Residual is {round(100 * sum(abs(d$ng_recon)) / sum(abs(d$net_goals)), 1)}% ",
      "of absolute value."))
  }
  d[]
}


#' Score extra-time matches from the events, not the 90-minute fixture score
#'
#' `opta_fixtures.parquet` stores the 90-minute score: Dinamo Zagreb v Thun
#' (2026-07-28) reads 2-2 there, 3-2 in the events after a period-4 goal. Net
#' goals reconciles each team to its goal difference, so without this the
#' value of an extra-time goal is reconciled away from the side that scored it
#' (panna#463: 703 of the 704 matches with an extra-time goal differ).
#'
#' Only matches with an event in period 3 or 4 are rescored, from
#' [.build_match_results_from_events()] (extra time in, shootout out). A normal
#' match keeps its fixture score, so a thin feed missing a goal event cannot
#' move its target. The events' home/away sides are matched to the fixture's by
#' team id; a match whose two teams do not match is left as it is and counted.
#'
#' @param fixtures Fixtures with `match_id`, `home_team_id`, `away_team_id`,
#'   `home_score`, `away_score`.
#' @param events Opta events with `match_id`, `period_id`, `type_id`,
#'   `team_id` and `qualifier_json` (own goals).
#' @param lineups Opta lineups (home/away side per match).
#'
#' @return `fixtures` as a data.table with the scores replaced on extra-time
#'   matches, and attributes `n_extra_time` (matches rescored),
#'   `n_changed` (scores that moved) and `n_unmatched` (teams did not match).
#' @keywords internal
.ng_fixtures_extra_time <- function(fixtures, events, lineups) {
  fx <- data.table::as.data.table(fixtures)
  ev <- data.table::as.data.table(events)
  fx[, `:=`(home_score = as.numeric(home_score), away_score = as.numeric(away_score))]
  et_ids <- if ("period_id" %in% names(ev)) unique(ev[period_id %in% c(3L, 4L), match_id]) else NULL
  et_ids <- intersect(et_ids, fx$match_id)
  data.table::setattr(fx, "n_extra_time", 0L)
  data.table::setattr(fx, "n_changed", 0L)
  data.table::setattr(fx, "n_unmatched", 0L)
  if (!length(et_ids)) return(fx[])

  mr <- data.table::as.data.table(.build_match_results_from_events(
    ev[match_id %in% et_ids], data.table::as.data.table(lineups)[match_id %in% et_ids]))
  m <- merge(fx[match_id %in% et_ids, .(match_id, home_team_id, away_team_id, home_score, away_score)],
             mr[, .(match_id, e_home = home_team_id, e_away = away_team_id,
                    e_hg = as.numeric(home_goals), e_ag = as.numeric(away_goals))],
             by = "match_id")
  m[, `:=`(
    new_home = data.table::fifelse(e_home == home_team_id & e_away == away_team_id, e_hg,
               data.table::fifelse(e_home == away_team_id & e_away == home_team_id, e_ag, NA_real_)),
    new_away = data.table::fifelse(e_home == home_team_id & e_away == away_team_id, e_ag,
               data.table::fifelse(e_home == away_team_id & e_away == home_team_id, e_hg, NA_real_)))]
  n_unmatched <- sum(is.na(m$new_home)) + length(setdiff(et_ids, m$match_id))
  m <- m[!is.na(new_home)]
  n_changed <- m[, sum(new_home != home_score | new_away != away_score, na.rm = TRUE)]
  fx[m, `:=`(home_score = i.new_home, away_score = i.new_away), on = "match_id"]
  data.table::setattr(fx, "n_extra_time", nrow(m))
  data.table::setattr(fx, "n_changed", as.integer(n_changed))
  data.table::setattr(fx, "n_unmatched", as.integer(n_unmatched))
  fx[]
}
