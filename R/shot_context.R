# Shot context: what was known about a shot BEFORE it was struck, read from the
# full Opta event stream. One function for training (data-raw/epv/xg-vnext) and
# scoring (add_xg_to_spadl / add_xgot_to_spadl), so the two cannot drift -- the
# divergent-construction failure that once made SPM xG-blind and cost the season
# term a 70-minute rebuild. Design and evidence: pannaverse/docs/plans/XG-VNEXT-2026-09.md.

# Shot tags the xG v5 / xGOT v3 models read: fast break, 1 on 1, individual play,
# intentional assist, lob. All are recorded before the shot is struck. The
# outcome-revealing tags (230/231, 217, 468 and the goal-only / save-only
# families) are never computed here -- see the plan's qualifier table. Big
# chance (214) reaches the models through SPADL's is_big_chance, as before.
.SHOT_CONTEXT_TAGS <- c("23", "89", "215", "154", "117", "328")
# Pass tags read off the assist: cross, through ball, pull back, chipped, lay-off,
# flick-on, long ball, free kick, corner, throw-in.
.SHOT_ASSIST_TAGS <- c("2", "4", "195", "155", "156", "168", "1", "5", "6", "107")
# Event types on which a side has the ball: when did the other team last have it?
.SHOT_ONBALL_TYPES <- c(1L, 3L, 12L, 13L, 14L, 15L, 16L, 61L, 50L)
# Clean gameplay on-ball types for v7 strictly pre-shot (dt >= 1s) context.
# Explicitly EXCLUDES 5=Out, 43=Deleted, and 51=Error (retrospective Opta tag).
.SHOT_SEQ_TYPES <- c(1L, 2L, 3L, 4L, 7L, 8L, 10L, 11L, 12L, 13L, 14L, 15L, 16L,
                     44L, 45L, 49L, 50L, 52L, 54L, 61L, 74L)

.has_q <- function(json, id) grepl(sprintf('"%s":', id), json, fixed = TRUE)
.num_q <- function(json, id) {
  suppressWarnings(as.numeric(sub(sprintf('.*"%s":"?([-0-9.]+).*', id), "\\1",
                                  ifelse(.has_q(json, id), json, NA))))
}

#' Pre-shot context for every shot in an Opta event stream
#'
#' For each shot (types 13-16, periods 1-4): its pre-shot tags, the assist (the
#' last pass by the shooting team tagged 210 in the 20 seconds before), seconds
#' since the other team last had the ball and completed passes since, whether it
#' follows another shot within 5 seconds, and the score before it (own goals,
#' qualifier 28, count for the other side). Events are ordered by period,
#' minute, second, then event_id.
#'
#' @param events Opta events for whole matches: `match_id`, `event_id`,
#'   `type_id`, `team_id`, `period_id`, `minute`, `second`, `outcome`, `x`, `y`,
#'   `qualifier_json`. Pass every event of each match, not a filtered subset:
#'   possession and score are read from the events around the shot.
#' @return data.table, one row per shot: `match_id`, `event_id` and the context
#'   columns (`q<tag>`, `has_assist`, `a<tag>`, `a_len`, `a_x`, `a_y`,
#'   `poss_secs`, `poss_passes`, `rebound`, `goals_for`, `goals_against`,
#'   `score_diff`, `minute`).
#' @keywords internal
.shot_context <- function(events) {
  need <- c("match_id", "event_id", "type_id", "team_id", "period_id", "minute", "second",
            "outcome", "x", "y", "qualifier_json")
  miss <- setdiff(need, names(events))
  if (length(miss)) cli::cli_abort("Shot context needs {.field {miss}} on the events.")
  ev <- data.table::as.data.table(events)[period_id %in% 1:4,
          .(match_id = as.character(match_id), event_id = as.character(event_id), type_id = as.integer(type_id),
            ev_ord = as.numeric(event_id), team_id,
            player_id = if ("player_id" %in% names(events)) data.table::fcoalesce(as.character(player_id), "") else "",
            period_id, minute, second, outcome, x, y, qualifier_json)]
  # tie-break within a second on the NUMERIC event id (as text, "1316229790" sorts
  # before "469459429" and 0.6% of shots get the wrong assist / possession)
  data.table::setorder(ev, match_id, period_id, minute, second, ev_ord)
  ev[, `:=`(idx = .I, t = minute * 60 + second)]
  shots <- ev[type_id %in% 13:16]
  if (!nrow(shots)) return(data.table::data.table())
  teams <- ev[, .(teams = list(unique(team_id))), by = match_id]
  other_of <- function(tm, a) setdiff(a, tm)[1]
  shots[teams, on = "match_id", other := mapply(other_of, team_id, i.teams)]
  for (id in .SHOT_CONTEXT_TAGS)
    data.table::set(shots, j = paste0("q", id), value = as.integer(.has_q(shots$qualifier_json, id)))
  shots[, j_idx := idx - 0.5]

  # assist: last pass tagged 210 by the shooting team, within 20 s
  ap <- ev[type_id == 1L & .has_q(qualifier_json, "210"),
           .(match_id, team_id, a_idx = idx, a_t = t, a_period = period_id, a_x = x, a_y = y, qualifier_json)]
  for (id in .SHOT_ASSIST_TAGS)
    data.table::set(ap, j = paste0("a", id), value = as.integer(.has_q(ap$qualifier_json, id)))
  ap[, a_len := .num_q(qualifier_json, "212")][, qualifier_json := NULL]
  a_cols <- c(paste0("a", .SHOT_ASSIST_TAGS), "a_len", "a_x", "a_y", "a_t", "a_period")
  asst <- ap[shots[, .(match_id, team_id, j_idx)], on = .(match_id, team_id, a_idx = j_idx), roll = Inf]
  for (cc in a_cols) data.table::set(shots, j = cc, value = asst[[cc]])
  shots[, has_assist := !is.na(a_t) & a_period == period_id & (t - a_t) <= 20]
  a_vals <- c(paste0("a", .SHOT_ASSIST_TAGS), "a_len", "a_x", "a_y")
  shots[has_assist == FALSE, (a_vals) := NA]
  shots[, c("a_t", "a_period") := NULL]

  # possession: when did the other team last have the ball? (a rolling join
  # returns the LOOKUP's value in the join column, so the matched row's own
  # position rides in o_pos)
  ob <- ev[type_id %in% .SHOT_ONBALL_TYPES, .(match_id, team_id, o_idx = idx, o_pos = idx, o_t = t, o_period = period_id)]
  po <- ob[shots[, .(match_id, team_id = other, j_idx)], on = .(match_id, team_id, o_idx = j_idx), roll = Inf]
  shots[, `:=`(opp_idx = po$o_pos, opp_t = po$o_t, opp_period = po$o_period)]
  shots[, poss_secs := data.table::fifelse(!is.na(opp_t) & opp_period == period_id, t - opp_t, NA_real_)]
  pc <- ev[type_id == 1L & outcome == 1L, .(match_id, team_id, p_idx = idx)]
  pc[, n := seq_len(.N), by = .(match_id, team_id)]
  n_at <- function(key_idx) pc[data.table::data.table(match_id = shots$match_id, team_id = shots$team_id, p_idx = key_idx),
                               on = .(match_id, team_id, p_idx), roll = Inf]$n
  shots[, poss_passes := data.table::fcoalesce(n_at(j_idx), 0L) -
          data.table::fcoalesce(n_at(data.table::fcoalesce(as.numeric(opp_idx), 0) + 0.5), 0L)]
  shots[is.na(poss_secs), poss_passes := NA]

  # rebound: another shot in the same match and period in the 5 s before
  ps <- shots[, .(match_id, r_idx = idx, r_t = t, r_period = period_id)]
  rb <- ps[shots[, .(match_id, j_idx)], on = .(match_id, r_idx = j_idx), roll = Inf]
  shots[, rebound := as.integer(!is.na(rb$r_t) & rb$r_period == period_id & (t - rb$r_t) <= 5)]

  # score before the shot
  g <- shots[type_id == 16L, .(match_id, g_idx = idx, team_id, og = .has_q(qualifier_json, "28"))]
  g[teams, on = "match_id", scorer := ifelse(og, mapply(other_of, team_id, i.teams), team_id)]
  sb <- merge(shots[, .(match_id, event_id, team_id, other, j_idx)], g[, .(match_id, g_idx, scorer)],
              by = "match_id", allow.cartesian = TRUE)
  sb <- sb[g_idx < j_idx, .(goals_for = sum(scorer == team_id), goals_against = sum(scorer == other)),
           by = .(match_id, event_id)]
  shots[sb, on = .(match_id, event_id), `:=`(goals_for = i.goals_for, goals_against = i.goals_against)]
  shots[is.na(goals_for), `:=`(goals_for = 0L, goals_against = 0L)]
  shots[, score_diff := goals_for - goals_against]

  # Derived pure-coordinate assist/cutback/tempo geometry (xG v6 leak-free, zero extra tags)
  has_a <- shots$has_assist %in% TRUE & !is.na(shots$a_x) & !is.na(shots$a_y)
  shots[, `:=`(
    assist_dx           = data.table::fifelse(has_a, x - a_x, NA_real_),
    assist_abs_dy       = data.table::fifelse(has_a, abs(y - a_y), NA_real_),
    assist_dist_to_goal = data.table::fifelse(has_a, sqrt(((100 - a_x) * 1.05)^2 + ((50 - a_y) * 0.68)^2), NA_real_),
    assist_angle_change = data.table::fifelse(
      has_a,
      abs(atan2((50 - y) * 0.68, pmax(100 - x, 0.1) * 1.05) -
          atan2((50 - a_y) * 0.68, pmax(100 - a_x, 0.1) * 1.05)),
      NA_real_
    ),
    is_cutback_geom     = as.integer(has_a & a_x > 88 & x < a_x & abs(y - a_y) >= 8),
    poss_tempo          = data.table::fifelse(!is.na(poss_secs) & !is.na(poss_passes), poss_passes / pmax(poss_secs, 1), NA_real_)
  )]

  # Strictly earlier clock second (dt >= 1s) event-stream features (xG v7 / xGOT v5 leak-free):
  # Excludes same-second (dt == 0) Opta outcome-paired events (Save/Out) and type_id == 51 (Error).
  gp <- ev[type_id %in% .SHOT_SEQ_TYPES]
  gp[, gidx := .I]
  shots[, t_prev := t - 1L]

  # 1. Immediate prior gameplay event strictly at t_ev <= t - 1
  pe <- gp[, .(pe_player = player_id[.N], pe_gidx = gidx[.N]), by = .(match_id, period_id, pe_t = t)]
  pe_j <- pe[shots[, .(match_id, period_id, pe_t = t_prev)], on = .(match_id, period_id, pe_t), roll = Inf]
  shots[, prev_ev_same_player := as.integer(!is.na(pe_j$pe_player) & pe_j$pe_player != "" & pe_j$pe_player == player_id)]
  pe_gidx <- data.table::fcoalesce(pe_j$pe_gidx, 0L)

  # 2. Successful shooter take-on within 1..5s strictly before shot
  tk_pl <- gp[type_id == 3L & outcome == 1L & player_id != "",
              .(tk_t = t[.N]), by = .(match_id, period_id, player_id, t_key = t)]
  if (nrow(tk_pl) > 0L) {
    tk_j <- tk_pl[shots[, .(match_id, period_id, player_id, t_key = t_prev)],
                  on = .(match_id, period_id, player_id, t_key), roll = 4]
    shots[, prev_ev_was_takeon := as.integer(!is.na(tk_j$tk_t))]
  } else {
    shots[, prev_ev_was_takeon := 0L]
  }

  # 3. Last opponent on-ball event strictly at t_ev <= t - 1 (coords rotated into shooter orientation)
  ob_v2 <- gp[type_id %in% .SHOT_ONBALL_TYPES,
              .(o_x = x[.N], o_y = y[.N], o_t = t[.N], o_gidx = gidx[.N]),
              by = .(match_id, period_id, team_id, t_key = t)]
  if (nrow(ob_v2) > 0L) {
    ob_j <- ob_v2[shots[, .(match_id, period_id, team_id = other, t_key = t_prev)],
                  on = .(match_id, period_id, team_id, t_key), roll = Inf]
    opp_xa <- 100 - ob_j$o_x
    opp_ya <- 100 - ob_j$o_y
    dt_opp <- shots$t - ob_j$o_t
    o_gidx <- data.table::fcoalesce(ob_j$o_gidx, 0L)
  } else {
    opp_xa <- rep(NA_real_, nrow(shots))
    opp_ya <- rep(NA_real_, nrow(shots))
    dt_opp <- rep(NA_real_, nrow(shots))
    o_gidx <- rep(0L, nrow(shots))
  }
  shots[, `:=`(
    opp_last_x          = opp_xa,
    opp_last_y          = opp_ya,
    regain_dist_to_goal = sqrt(((100 - opp_xa) * 1.05)^2 + ((50 - opp_ya) * 0.68)^2),
    high_press_regain   = as.integer(!is.na(opp_xa) & dt_opp <= 6 & opp_xa >= 70),
    poss_prog_x         = x - opp_xa,
    poss_speed_x        = (x - opp_xa) / pmax(dt_opp, 1)
  )]

  # 4. Shooting-team take-ons in this possession strictly at dt >= 1s (between o_gidx and pe_gidx)
  tk_tm <- gp[type_id == 3L & outcome == 1L, .(match_id, period_id, team_id, tk_gidx = gidx)]
  if (nrow(tk_tm) > 0L) {
    tk_tm[, n := seq_len(.N), by = .(match_id, period_id, team_id)]
    tk_at <- function(g_key) {
      tk_tm[data.table::data.table(match_id = shots$match_id, period_id = shots$period_id,
                                   team_id = shots$team_id, tk_gidx = g_key),
            on = .(match_id, period_id, team_id, tk_gidx), roll = Inf]$n
    }
    shots[, n_takeons_poss := as.integer(pmax(0L, data.table::fcoalesce(tk_at(pe_gidx), 0L) -
                                                   data.table::fcoalesce(tk_at(o_gidx), 0L)))]
  } else {
    shots[, n_takeons_poss := 0L]
  }

  # 5. Rich rebound geometry strictly at dt in 1..8s (saved vs blocked vs post vs same-team)
  ps_v2 <- gp[type_id %in% 13:16,
              .(ps_t = t[.N], ps_type = type_id[.N], ps_team = team_id[.N],
                ps_x = x[.N], ps_y = y[.N],
                ps_blk = (type_id[.N] == 15L & .has_q(qualifier_json[.N], "82"))),
              by = .(match_id, period_id, t_key = t)]
  if (nrow(ps_v2) > 0L) {
    ps_j <- ps_v2[shots[, .(match_id, period_id, t_key = t_prev)],
                  on = .(match_id, period_id, t_key), roll = 7]
    same_ps <- !is.na(ps_j$ps_t) & (ps_j$ps_team == shots$team_id)
    ps_xa <- data.table::fifelse(same_ps, ps_j$ps_x, 100 - ps_j$ps_x)
    ps_ya <- data.table::fifelse(same_ps, ps_j$ps_y, 100 - ps_j$ps_y)
    dt_ps <- shots$t - ps_j$ps_t
    shots[, `:=`(
      prev_shot_dist        = sqrt(((100 - ps_xa) * 1.05)^2 + ((50 - ps_ya) * 0.68)^2),
      prev_shot_same_team   = as.integer(same_ps),
      prev_shot_was_saved   = as.integer(!is.na(ps_j$ps_t) & dt_ps <= 5 & ps_j$ps_type == 15L & !ps_j$ps_blk),
      prev_shot_was_blocked = as.integer(!is.na(ps_j$ps_t) & dt_ps <= 5 & ps_j$ps_type == 15L & ps_j$ps_blk),
      prev_shot_was_post    = as.integer(!is.na(ps_j$ps_t) & dt_ps <= 5 & ps_j$ps_type == 14L)
    )]
  } else {
    shots[, `:=`(
      prev_shot_dist = NA_real_, prev_shot_same_team = 0L,
      prev_shot_was_saved = 0L, prev_shot_was_blocked = 0L, prev_shot_was_post = 0L
    )]
  }

  keep <- c("match_id", "event_id", paste0("q", .SHOT_CONTEXT_TAGS), "has_assist", a_vals,
            "poss_secs", "poss_passes", "rebound", "goals_for", "goals_against", "score_diff", "minute",
            "assist_dx", "assist_abs_dy", "assist_dist_to_goal", "assist_angle_change",
            "is_cutback_geom", "poss_tempo",
            "opp_last_x", "opp_last_y", "regain_dist_to_goal", "high_press_regain",
            "poss_prog_x", "poss_speed_x",
            "prev_shot_dist", "prev_shot_was_saved", "prev_shot_was_blocked",
            "prev_shot_was_post", "prev_shot_same_team",
            "prev_ev_same_player", "prev_ev_was_takeon", "n_takeons_poss")
  shots[, ..keep]
}

#' Each shooter's earlier foot shots, for the weak-foot input
#'
#' For every (player, match): how many foot shots the player took in EARLIER
#' matches (by match date; same-day matches excluded) and how many of those were
#' right-footed. `foot_share` for a shot is then the share of those earlier foot
#' shots taken with the foot used for this shot.
#'
#' @param shot_events Opta shot events with `player_id`, `match_id`,
#'   `body_part` (RightFoot / LeftFoot / Head / ...) and `match_date`.
#' @return data.table: `player_id`, `match_id`, `r_prev`, `n_prev`.
#' @keywords internal
.shot_foot_history <- function(shot_events) {
  s <- data.table::as.data.table(shot_events)
  if ("is_own_goal" %in% names(s)) s <- s[!(is_own_goal %in% TRUE)]   # as in training (prepare_shots_for_xg)
  s <- s[
    !is.na(match_date) & !is.na(player_id) & body_part %in% c("RightFoot", "LeftFoot"),
    .(player_id, match_id = as.character(match_id), match_date = as.Date(match_date), right = as.integer(body_part == "RightFoot"))]
  d <- s[, .(r = sum(right), n = .N), by = .(player_id, match_date)][order(player_id, match_date)]
  d[, `:=`(r_prev = cumsum(r) - r, n_prev = cumsum(n) - n), by = player_id]
  m <- unique(s[, .(player_id, match_id, match_date)])
  out <- m[d, on = .(player_id, match_date), nomatch = NULL][, .(player_id, match_id, r_prev, n_prev)]
  unique(out, by = c("player_id", "match_id"))
}

# Minimum earlier foot shots before foot_share is trusted (below it, NA: the
# model learned "unknown" on the 33% of training shots without enough history).
SHOT_FOOT_MIN <- 10L

.foot_share <- function(is_header, is_right_foot, r_prev, n_prev, min_n = SHOT_FOOT_MIN) {
  n_prev <- as.numeric(n_prev)
  data.table::fifelse(is_header == 0 & data.table::fcoalesce(n_prev, 0) >= min_n,
                      data.table::fifelse(is_right_foot == 1, r_prev / n_prev, 1 - r_prev / n_prev), NA_real_)
}

# Smooth Beta-Binomial Empirical Bayes foot_share (xG v7 / xGOT v5): removes
# the SHOT_FOOT_MIN = 10 cliff by shrinking toward the global right-foot prior
# (~66.5%, strength M = 12 shots) so rookies and low-volume shooters stay scored.
.foot_share_eb <- function(is_header, is_right_foot, r_prev, n_prev, prior_r = 7.98, prior_n = 12.0) {
  r0 <- data.table::fcoalesce(as.numeric(r_prev), 0)
  n0 <- data.table::fcoalesce(as.numeric(n_prev), 0)
  p_right <- (r0 + prior_r) / (n0 + prior_n)
  data.table::fifelse(is_header == 0,
                      data.table::fifelse(is_right_foot == 1, p_right, 1 - p_right), NA_real_)
}

# Every model input this file can supply. A model whose feature_cols include any
# of them needs the context at scoring time (xG v5/v6/v7, xGOT v3/v4/v5).
.SHOT_CONTEXT_FEATURES <- c(paste0("q", .SHOT_CONTEXT_TAGS), "rebound", "has_assist",
                            paste0("a", .SHOT_ASSIST_TAGS), "a_len", "a_x", "a_y",
                            "poss_secs", "poss_passes", "score_diff", "minute",
                            "foot_share", "foot_share_eb",
                            "assist_dx", "assist_abs_dy", "assist_dist_to_goal",
                            "assist_angle_change", "is_cutback_geom", "poss_tempo",
                            "opp_last_x", "opp_last_y", "regain_dist_to_goal", "high_press_regain",
                            "poss_prog_x", "poss_speed_x",
                            "prev_shot_dist", "prev_shot_was_saved", "prev_shot_was_blocked",
                            "prev_shot_was_post", "prev_shot_same_team",
                            "prev_ev_same_player", "prev_ev_was_takeon", "n_takeons_poss")

#' Add the pre-shot context a model needs to its shot features
#'
#' @param features Shot feature frame, one row per shot in `shots` (same order).
#' @param shots SPADL shot rows: `match_id`, `original_event_id`, `player_id`.
#' @param need Context columns the model reads (from its feature_cols).
#' @param events Full Opta events for these matches (see `.shot_context()`).
#'   Always required for context inputs: columns already on `shots` are not
#'   trusted, since other steps write same-named columns with other meanings.
#' @param foot_history `.shot_foot_history()` output; needed for `foot_share`.
#' @param what Model name for messages.
#' @return `features` with the `need` columns added. Missing values stay NA:
#'   the models were trained with NA meaning "no assist" / "too few earlier
#'   shots", and read it that way (predict_xg honours `na_is_missing`).
#' @keywords internal
.add_shot_context_features <- function(features, shots, need, events = NULL, foot_history = NULL, what = "xG") {
  foot_cols <- intersect(need, c("foot_share", "foot_share_eb"))
  ctx_need <- setdiff(need, foot_cols)
  if (length(ctx_need)) {
    # Always rebuilt from the events: a same-named column already on SPADL is not
    # trusted (create_wp_features() writes a HOME-perspective score_diff, the
    # model's is the shooter's -- review finding, 2026-09-24).
    {
      if (is.null(events)) {
        cli::cli_abort(c(
          "This {what} model reads pre-shot context ({length(ctx_need)} inputs) but no {.arg events} were given.",
          "x" = "Scoring without them would put every shot on the wrong branch of the model.",
          "i" = "Pass the full Opta events for these matches: {.code events = load_opta_match_events(league, season)}."
        ))
      }
      cx <- .shot_context(events)
      idx <- match(paste(shots$match_id, shots$original_event_id), paste(cx$match_id, cx$event_id))
      hit <- mean(!is.na(idx))
      if (!is.finite(hit) || hit < 0.95) {
        cli::cli_abort(c(
          "{what}: pre-shot context found for only {round(100 * hit, 1)}% of {nrow(shots)} shots.",
          "x" = "The events given do not cover these shots (wrong league/season, or a filtered event set)."
        ))
      }
      for (cc in ctx_need) features[[cc]] <- as.numeric(cx[[cc]][idx])
    }
  }
  if (length(foot_cols) > 0L) {
    if (is.null(foot_history)) {
      cli::cli_abort(c(
        "This {what} model reads the shooter's weak foot but no {.arg foot_history} was given.",
        "i" = "Build it once from the shot history: {.code .shot_foot_history(shot_events)}."
      ))
    }
    fh <- data.table::as.data.table(foot_history)
    j <- match(paste(shots$player_id, shots$match_id), paste(fh$player_id, fh$match_id))
    # Match-rate guard (review R047): every foot shot by a named player has a
    # (player, match) row in a complete history, so a low hit rate means the
    # history does not cover these matches and foot_share would silently go NA
    # (the model reads that as "too few earlier shots"). Headers are excluded:
    # they have no foot and are expected to be unmatched.
    foot <- which(features$is_header %in% 0 & !is.na(shots$player_id))
    if (length(foot) > 0L) {
      hit_fh <- mean(!is.na(j[foot]))
      if (hit_fh < 0.5) {
        cli::cli_abort(c(
          "{what}: foot history found for only {round(100 * hit_fh, 1)}% of {length(foot)} foot shots.",
          "x" = "The history does not cover these matches (stale shot-events file, or wrong ids); foot_share would be NA for nearly every shot.",
          "i" = "Rebuild it with {.code .load_shot_foot_history(refresh = TRUE)} after {.code pb_download_opta()}."
        ))
      } else if (hit_fh < 0.95) {
        cli::cli_warn(c(
          "{what}: foot history found for only {round(100 * hit_fh, 1)}% of {length(foot)} foot shots; the rest get foot_share = NA.",
          "i" = "Healthy coverage is ~100%; check the history covers the latest match dates."
        ))
      }
    }
    if ("foot_share" %in% foot_cols) {
      features$foot_share <- .foot_share(features$is_header, features$is_right_foot, fh$r_prev[j], fh$n_prev[j])
    }
    if ("foot_share_eb" %in% foot_cols) {
      features$foot_share_eb <- .foot_share_eb(features$is_header, features$is_right_foot, fh$r_prev[j], fh$n_prev[j])
    }
  }
  features
}

# Penalty value for a model and season: the model's own by-season table when it
# carries one (earlier-seasons pooled rate, xg-vnext), else PENALTY_XG as before.
.penalty_xg_for <- function(xg_model, season = NULL) {
  tab <- xg_model$panna_metadata$penalty_xg_by_season
  if (is.null(tab) || is.null(season)) return(PENALTY_XG)
  yr <- suppressWarnings(as.integer(extract_season_end_year(season)))
  if (length(yr) != 1L || is.na(yr)) {
    cli::cli_alert_warning("Penalty xG: could not read a season from {.val {season}}; using PENALTY_XG ({PENALTY_XG}).")
    return(PENALTY_XG)
  }
  yrs <- as.integer(names(tab))
  ok <- !is.na(yr) & yrs <= yr
  if (!any(ok)) return(unname(tab[which.min(yrs)]))
  unname(tab[which.max(ifelse(ok, yrs, -Inf))])
}

# Does this xG / xGOT model read pre-shot context (and so need `events`, and
# `foot_history` for the weak-foot input, at scoring time)?
.needs_shot_context <- function(model) {
  any(model$panna_metadata$feature_cols %in% .SHOT_CONTEXT_FEATURES)
}

.shot_history_cache <- new.env(parent = emptyenv())

#' Every shooter's earlier foot shots, from the full local shot history
#'
#' The weak-foot input counts a player's foot shots in EARLIER matches in every
#' league, so it is built once from the consolidated shot events and fixtures
#' (all leagues), not per league-season. Cached for the session.
#'
#' @param refresh Rebuild even if cached.
#' @return `.shot_foot_history()` output.
#' @keywords internal
.load_shot_foot_history <- function(refresh = FALSE) {
  if (!refresh && !is.null(.shot_history_cache$foot)) return(.shot_history_cache$foot)
  dir <- opta_data_dir()
  se_path <- file.path(dir, "opta_shot_events.parquet")
  fx_path <- file.path(dir, "opta_fixtures.parquet")
  miss <- c(se_path, fx_path)[!file.exists(c(se_path, fx_path))]
  if (length(miss)) {
    cli::cli_abort(c(
      "Weak-foot history needs the consolidated shot events and fixtures: {.file {miss}} missing.",
      "i" = "Sync them with {.code pb_download_opta()}."
    ))
  }
  se <- data.table::as.data.table(arrow::read_parquet(
    se_path, col_select = c("player_id", "match_id", "body_part", "is_own_goal")))
  fx <- unique(data.table::as.data.table(arrow::read_parquet(
    fx_path, col_select = c("match_id", "match_date"))), by = "match_id")
  se[fx, on = "match_id", match_date := i.match_date]
  # The fixtures file has no row for some backfilled league-seasons (2010-11 to
  # 2012-13: Serie A, La Liga, Ligue 1, Bundesliga, Eredivisie, UCL, UEL and
  # others; 5,576 matches, 148,705 shots on 2026-11-13). The lineups carry a date
  # for every one of them, so fill from there: an undated shot is dropped from the
  # history, and 10b's match-rate guard then refuses the whole league-season.
  lu_path <- file.path(dir, "opta_lineups.parquet")
  if (anyNA(se$match_date) && file.exists(lu_path)) {
    lu <- unique(data.table::as.data.table(arrow::read_parquet(
      lu_path, col_select = c("match_id", "match_date")))[!is.na(match_date)], by = "match_id")
    n_before <- sum(is.na(se$match_date))
    se[is.na(match_date), match_date := lu[.SD, on = "match_id", x.match_date]]
    cli::cli_alert_info("Weak-foot history: {n_before - sum(is.na(se$match_date))} of {n_before} undated shots dated from the lineups")
  }
  n_dated <- sum(!is.na(se$match_date))
  if (n_dated < 0.95 * nrow(se)) {
    cli::cli_abort("Weak-foot history: only {n_dated} of {nrow(se)} shots have a match date; the fixtures file looks short.")
  }
  fh <- .shot_foot_history(se)
  cli::cli_alert_info("Weak-foot history: {nrow(se)} shots, {data.table::uniqueN(fh$player_id)} players")
  .shot_history_cache$foot <- fh
  fh
}
