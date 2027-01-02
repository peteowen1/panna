# Enriched Opta Event Context (Stoppage Time, Defensive Counterparts, Offside Traps)
# ==================================================================================
# Extracts high-signal Opta events that are intentionally dropped from SPADL
# (to avoid duplicate ball actions or bogus (0, 0) coordinates) and attaches
# them cleanly as causal features or zero-sum defensive counterparts:
#   - type_id == 70 (Injury Time Announcement, q277): exact causal stoppage time
#     announced at 45:00 / 90:00 (and ET halves). Eliminates the time_remaining = 0
#     clamp in stoppage time for WP and EPV.
#   - type_id == 45 (Challenge / Dribbled Past): 100% same-second match onto the
#     opposing attacker's successful take-on (type_id == 3).
#   - type_id == 74 (Blocked Pass): ~95-97% match onto the opposing failed pass
#     (type_id == 1, outcome == 0).
#   - type_id == 59 (Keeper Sweeper): flags the same keeper's immediate action
#     within 3s without creating a duplicate SPADL row.
#   - type_id == 55 + 2 (Offside Provoked + Offside Pass): 100% same-second 1:1
#     pair naming both the offside passer and the offside-trap defender.


#' Extract Announced Stoppage Time from Raw Opta Events (type_id == 70)
#'
#' Parses Opta \code{type_id == 70} (\code{Injury Time Announcement}, qualifier
#' \code{277}) to recover the exact 4th-official announced added minutes per
#' \code{(match_id, period_id)} together with the causal timestamp when the
#' board went up (typically \code{44:59}/\code{45:00} and \code{89:59}/\code{90:00}).
#'
#' @param events Raw Opta match events with \code{match_id}, \code{type_id},
#'   \code{period_id}, \code{minute}, \code{qualifier_json} (and optionally
#'   \code{second}).
#' @param stoppage_buffer_sec Empirical buffer in seconds added on top of the
#'   announced minimum added time to estimate expected period end (default
#'   \code{30}; measured EPL 2026-27 mean actual minus announced is +25s in 1H,
#'   +34s in 2H, r = 0.91-0.92).
#'
#' @return A \code{data.table} with one row per \code{(match_id, period_id)}:
#'   \code{match_id}, \code{period_id}, \code{announced_time_seconds},
#'   \code{added_minutes}, \code{added_seconds}, \code{nominal_end_seconds},
#'   and \code{expected_end_seconds}.
#' @family possession chains
#' @export
extract_stoppage_time <- function(events, stoppage_buffer_sec = 30) {
  empty_dt <- data.table::data.table(
    match_id = character(0),
    period_id = integer(0),
    announced_time_seconds = numeric(0),
    added_minutes = integer(0),
    added_seconds = numeric(0),
    nominal_end_seconds = numeric(0),
    expected_end_seconds = numeric(0)
  )
  if (is.null(events) || nrow(events) == 0L) return(empty_dt)

  ev <- data.table::as.data.table(events)
  req <- c("match_id", "type_id", "period_id", "minute", "qualifier_json")
  miss <- setdiff(req, names(ev))
  if (length(miss) > 0L) {
    cli::cli_warn("extract_stoppage_time: events missing {.field {miss}} - returning empty table.")
    return(empty_dt)
  }

  t70 <- ev[as.integer(type_id) == 70L]
  if (nrow(t70) == 0L) return(empty_dt)

  has_sec <- "second" %in% names(t70)
  qj <- as.character(t70$qualifier_json)
  qj[is.na(qj)] <- ""
  # Extract integer value of qualifier "277" (announced stoppage minutes)
  m <- regexec('"277"\\s*:\\s*"?([0-9]+)"?', qj)
  reg_hits <- regmatches(qj, m)
  added_min <- vapply(reg_hits, function(x) {
    if (length(x) >= 2L) suppressWarnings(as.integer(x[2L])) else NA_integer_
  }, integer(1L))

  dt <- data.table::data.table(
    match_id = as.character(t70$match_id),
    period_id = as.integer(t70$period_id),
    announced_time_seconds = as.numeric(t70$minute) * 60 +
      (if (has_sec) as.numeric(t70$second) else 0),
    added_minutes = added_min
  )
  dt <- dt[!is.na(period_id) & period_id %in% 1:4 & !is.na(added_minutes) &
             is.finite(announced_time_seconds)]
  if (nrow(dt) == 0L) return(empty_dt)

  # Keep latest announcement per (match_id, period_id) in case of correction
  data.table::setorder(dt, match_id, period_id, announced_time_seconds)
  dt <- dt[, .SD[.N], by = .(match_id, period_id)]

  dt[, added_seconds := as.numeric(added_minutes) * 60]
  dt[, nominal_end_seconds := data.table::fcase(
    period_id == 1L, REGULATION_SECONDS / 2,
    period_id == 2L, REGULATION_SECONDS,
    period_id == 3L, REGULATION_SECONDS + (EXTRA_TIME_SECONDS - REGULATION_SECONDS) / 2,
    period_id == 4L, EXTRA_TIME_SECONDS,
    default = REGULATION_SECONDS
  )]
  dt[, expected_end_seconds := nominal_end_seconds + added_seconds + as.numeric(stoppage_buffer_sec)]
  dt[, names(empty_dt), with = FALSE][]
}


#' Attach Strictly Causal Stoppage-Time Clocks to Possession Chains
#'
#' Joins announced injury time (\code{type_id == 70}, qualifier \code{277}) onto
#' SPADL / possession chains strictly causally with a smooth Bayesian update at
#' the announcement timestamp:
#' \itemize{
#'   \item BEFORE the board goes up (\code{time_seconds < announced_time_seconds}):
#'     \code{stoppage_announced_sec = NA}, and expected period end uses the
#'     empirical league prior (\code{prior_1h_sec = 175} s, \code{prior_2h_sec = 330} s,
#'     \code{prior_et_sec = 90} s) so minute 81:30 (~14 min truly remaining) and
#'     minute 90:01 with +8' announced (~8.5 min truly remaining) sit on the exact
#'     same true-seconds-remaining scale without a fake upward jump at 90:00.
#'   \item AT OR AFTER the announcement (\code{time_seconds >= announced_time_seconds}):
#'     updates expected period end to \code{nominal_end + added_seconds + stoppage_buffer_sec}
#'     so late-game WP/EPV models smoothly distinguish +1' from +9' of added time.
#' }
#'
#' @param chains SPADL / possession chains with \code{match_id}, \code{period_id},
#'   and \code{time_seconds}.
#' @param events Raw Opta match events (passed to \code{\link{extract_stoppage_time}}).
#' @param stoppage_buffer_sec Empirical buffer in seconds added to announced
#'   stoppage time (default \code{30}).
#' @param prior_1h_sec Prior expected 1H stoppage seconds before 45:00 announcement
#'   (default \code{175}, ~2.9 min).
#' @param prior_2h_sec Prior expected 2H stoppage seconds before 90:00 announcement
#'   (default \code{330}, ~5.5 min).
#' @param prior_et_sec Prior expected stoppage seconds per ET half before announcement
#'   (default \code{90}, ~1.5 min).
#'
#' @return Copy of \code{chains} (as \code{data.table}) with three numeric
#'   columns: \code{stoppage_announced_sec}, \code{est_period_remaining_sec},
#'   and \code{est_match_remaining_sec}, plus \code{attr(out, "stoppage_time")}.
#' @family possession chains
#' @export
add_stoppage_time_to_chains <- function(chains, events,
                                        stoppage_buffer_sec = 30,
                                        prior_1h_sec = 175,
                                        prior_2h_sec = 330,
                                        prior_et_sec = 90) {
  dt <- data.table::copy(data.table::as.data.table(chains))
  st <- extract_stoppage_time(events, stoppage_buffer_sec = stoppage_buffer_sec)
  data.table::setattr(dt, "stoppage_time", st)

  if (nrow(dt) == 0L) {
    dt[, `:=`(
      stoppage_announced_sec = numeric(0),
      est_period_remaining_sec = numeric(0),
      est_match_remaining_sec = numeric(0)
    )]
    return(dt[])
  }

  .reg_half <- REGULATION_SECONDS / 2
  .et_half  <- (EXTRA_TIME_SECONDS - REGULATION_SECONDS) / 2
  .p1 <- as.numeric(prior_1h_sec)
  .p2 <- as.numeric(prior_2h_sec)
  .pe <- as.numeric(prior_et_sec)

  dt[, .st_mid := as.character(match_id)]
  dt[, .st_per := as.integer(period_id)]
  dt[, .st_nom_end := data.table::fcase(
    .st_per == 1L, .reg_half + .p1,
    .st_per == 2L, REGULATION_SECONDS + .p2,
    .st_per == 3L, REGULATION_SECONDS + .et_half + .pe,
    .st_per == 4L, EXTRA_TIME_SECONDS + .pe,
    default = REGULATION_SECONDS + .p2
  )]

  dt[, `:=`(
    .st_ann_t = NA_real_,
    .st_add_sec = NA_real_,
    .st_exp_end = NA_real_
  )]

  if (nrow(st) > 0L) {
    dt[st, on = .(.st_mid = match_id, .st_per = period_id), `:=`(
      .st_ann_t = i.announced_time_seconds,
      .st_add_sec = i.added_seconds,
      .st_exp_end = i.expected_end_seconds
    )]
  }

  # Strictly causal reveal: stoppage time is visible ONLY at/after announced_time_seconds
  dt[, .st_revealed := !is.na(.st_ann_t) & as.numeric(time_seconds) >= .st_ann_t]
  dt[, stoppage_announced_sec := data.table::fifelse(.st_revealed, .st_add_sec, NA_real_)]

  dt[, est_period_remaining_sec := pmax(
    0,
    data.table::fifelse(.st_revealed, .st_exp_end, .st_nom_end) - as.numeric(time_seconds)
  )]

  # Remaining seconds in the rest of the match (including prior stoppage in future halves)
  dt[, .st_has_et := any(.st_per %in% OPTA_EXTRA_TIME_PERIODS), by = .st_mid]
  dt[, .st_future_periods_sec := data.table::fcase(
    .st_per == 1L & !.st_has_et, .reg_half + .p2,
    .st_per == 1L &  .st_has_et, .reg_half + .p2 + (EXTRA_TIME_SECONDS - REGULATION_SECONDS) + 2 * .pe,
    .st_per == 2L & !.st_has_et, 0,
    .st_per == 2L &  .st_has_et, (EXTRA_TIME_SECONDS - REGULATION_SECONDS) + 2 * .pe,
    .st_per == 3L, .et_half + .pe,
    .st_per == 4L, 0,
    default = 0
  )]
  dt[, est_match_remaining_sec := est_period_remaining_sec + .st_future_periods_sec]

  dt[, c(".st_mid", ".st_per", ".st_nom_end", ".st_ann_t", ".st_add_sec",
         ".st_exp_end", ".st_revealed", ".st_has_et", ".st_future_periods_sec") := NULL]
  dt[]
}


#' Attach Dropped Defensive Counterpart Events (Types 45, 74, 59) to SPADL Chains
#'
#' Enriches SPADL actions from raw Opta events without inserting duplicate ball
#' rows, mirroring \code{\link{attach_missed_tackles}} (\code{type_id == 83}):
#' \itemize{
#'   \item \code{type_id == 45} (Challenge / Dribbled Past): attaches
#'     \code{dribbled_past_player_id} / \code{dribbled_past_player_name} onto
#'     the opposing attacker's successful \code{take_on} (\code{type_id == 3};
#'     100\% same-second match in Big-5). When \code{apply_45_to_opponent = TRUE},
#'     also populates \code{opponent_player_id} (where NA) and sets
#'     \code{opponent_from_45 = TRUE} for zero-sum defender blame in
#'     \code{\link{assign_epv_credit}}.
#'   \item \code{type_id == 74} (Blocked Pass): attaches
#'     \code{pass_blocker_player_id} / \code{pass_blocker_player_name} onto
#'     the opposing failed \code{pass} (\code{type_id == 1}, \code{result == "fail"};
#'     ~95-97\% match in Big-5).
#'   \item \code{type_id == 59} (Keeper Sweeper): flags \code{is_sweeper_keeper = TRUE}
#'     on the same goalkeeper's immediate SPADL action within \code{[0, window]}
#'     seconds (~91\% match in Big-5).
#' }
#'
#' @param chains SPADL actions data frame or data.table containing
#'   \code{match_id}, \code{period_id}, \code{time_seconds}, \code{team_id},
#'   \code{player_id}, \code{action_type}, \code{result}.
#' @param events Raw Opta match events with \code{match_id}, \code{type_id},
#'   \code{period_id}, \code{minute}, \code{team_id}, \code{player_id} (and
#'   optionally \code{second}, \code{player_name}).
#' @param window Maximum timestamp tolerance in seconds (default \code{3}).
#' @param apply_45_to_opponent Logical; if \code{TRUE}, copies
#'   \code{dribbled_past_player_id}/\code{name} into \code{opponent_player_id}/
#'   \code{name} (only where \code{NA}) and marks \code{opponent_from_45 = TRUE}.
#'   Default \code{FALSE} leaves existing duel columns untouched.
#'
#' @return Copy of \code{chains} (as \code{data.table}) with
#'   \code{dribbled_past_player_id}, \code{dribbled_past_player_name},
#'   \code{pass_blocker_player_id}, \code{pass_blocker_player_name},
#'   \code{is_sweeper_keeper}, and (when \code{apply_45_to_opponent = TRUE})
#'   \code{opponent_from_45}.
#' @family possession chains
#' @export
attach_defensive_counterparts <- function(chains,
                                          events,
                                          window = 3,
                                          apply_45_to_opponent = FALSE) {
  dt <- data.table::copy(data.table::as.data.table(chains))
  dt[, `:=`(
    dribbled_past_player_id = NA_character_,
    dribbled_past_player_name = NA_character_,
    pass_blocker_player_id = NA_character_,
    pass_blocker_player_name = NA_character_,
    is_sweeper_keeper = FALSE
  )]
  if (isTRUE(apply_45_to_opponent)) {
    if (!"opponent_player_id" %in% names(dt)) dt[, opponent_player_id := NA_character_]
    if (!"opponent_player_name" %in% names(dt)) dt[, opponent_player_name := NA_character_]
    if (!"opponent_from_45" %in% names(dt)) dt[, opponent_from_45 := FALSE]
  }

  if (nrow(dt) == 0L || is.null(events) || nrow(events) == 0L) return(dt[])

  ev <- data.table::as.data.table(events)
  req_ev <- c("match_id", "type_id", "period_id", "minute", "team_id", "player_id")
  miss_ev <- setdiff(req_ev, names(ev))
  if (length(miss_ev) > 0L) {
    cli::cli_warn("attach_defensive_counterparts: events missing {.field {miss_ev}} - skipping enrichment.")
    return(dt[])
  }

  sub_ev <- ev[as.integer(type_id) %in% c(45L, 59L, 74L)]
  if (nrow(sub_ev) == 0L) return(dt[])

  has_sec <- "second" %in% names(sub_ev)
  has_pname <- "player_name" %in% names(sub_ev)
  ev_dt <- data.table::data.table(
    match_id = as.character(sub_ev$match_id),
    tid = as.integer(sub_ev$type_id),
    per = as.integer(sub_ev$period_id),
    tsec = as.numeric(sub_ev$minute) * 60 + (if (has_sec) as.numeric(sub_ev$second) else 0),
    team_id = as.character(sub_ev$team_id),
    player_id = trimws(as.character(sub_ev$player_id)),
    player_name = if (has_pname) as.character(sub_ev$player_name) else NA_character_
  )
  ev_dt <- ev_dt[is.finite(tsec) & !is.na(player_id) & nzchar(player_id)]
  if (nrow(ev_dt) == 0L) return(dt[])

  # Helper: 1-to-1 nearest-time greedy matcher within (match_id, period_id)
  .match_counterpart <- function(ev_sub, cand_idx, same_team = FALSE, same_player = FALSE,
                                 forward_only = FALSE, win = window) {
    if (nrow(ev_sub) == 0L || length(cand_idx) == 0L) {
      return(list(dt_idx = integer(0), ev_idx = integer(0)))
    }
    c_mid <- as.character(dt$match_id[cand_idx])
    c_per <- as.integer(dt$period_id[cand_idx])
    c_key <- paste0(c_mid, "|", c_per)
    e_key <- paste0(ev_sub$match_id, "|", ev_sub$per)

    common_keys <- intersect(unique(e_key), unique(c_key))
    if (length(common_keys) == 0L) {
      return(list(dt_idx = integer(0), ev_idx = integer(0)))
    }

    c_split <- split(cand_idx, c_key)
    e_split <- split(seq_len(nrow(ev_sub)), e_key)

    dt_t <- as.numeric(dt$time_seconds)
    dt_tm <- as.character(dt$team_id)
    dt_pid <- trimws(as.character(dt$player_id))

    out_dt <- integer(0)
    out_ev <- integer(0)

    for (ky in common_keys) {
      ci <- c_split[[ky]]
      ei <- e_split[[ky]]
      used <- logical(length(ci))

      for (e_row in ei) {
        et <- ev_sub$tsec[e_row]
        etm <- ev_sub$team_id[e_row]
        epid <- ev_sub$player_id[e_row]
        diff_t <- dt_t[ci] - et
        ok <- !used & (if (forward_only) (diff_t >= 0 & diff_t <= win) else (abs(diff_t) <= win))
        if (same_team) {
          ok <- ok & (dt_tm[ci] == etm)
        } else {
          ok <- ok & (dt_tm[ci] != etm)
        }
        if (same_player) {
          ok <- ok & (dt_pid[ci] == epid)
        }
        hits <- which(ok)
        if (length(hits) == 0L) next
        best_pos <- hits[which.min(abs(diff_t[hits]))]
        used[best_pos] <- TRUE
        out_dt <- c(out_dt, ci[best_pos])
        out_ev <- c(out_ev, e_row)
      }
    }
    list(dt_idx = out_dt, ev_idx = out_ev)
  }

  has_otid <- "opta_type_id" %in% names(dt)

  # 1. type_id == 45 (Challenge / Dribbled Past) -> opp successful take_on (type 3)
  ev45 <- ev_dt[tid == 45L]
  if (nrow(ev45) > 0L) {
    cand45 <- which((if (has_otid) dt$opta_type_id == 3L else dt$action_type == "take_on") &
                      dt$result == "success")
    m45 <- .match_counterpart(ev45, cand45, same_team = FALSE, same_player = FALSE,
                              forward_only = FALSE, win = window)
    if (length(m45$dt_idx) > 0L) {
      dt$dribbled_past_player_id[m45$dt_idx] <- ev45$player_id[m45$ev_idx]
      dt$dribbled_past_player_name[m45$dt_idx] <- ev45$player_name[m45$ev_idx]
      if (isTRUE(apply_45_to_opponent)) {
        free <- is.na(dt$opponent_player_id[m45$dt_idx])
        if (any(free)) {
          di <- m45$dt_idx[free]; ei <- m45$ev_idx[free]
          dt$opponent_player_id[di] <- ev45$player_id[ei]
          dt$opponent_player_name[di] <- ev45$player_name[ei]
          dt$opponent_from_45[di] <- TRUE
        }
      }
    }
  }

  # 2. type_id == 74 (Blocked Pass) -> opp failed pass (type 1)
  ev74 <- ev_dt[tid == 74L]
  if (nrow(ev74) > 0L) {
    cand74 <- which((if (has_otid) dt$opta_type_id == 1L else dt$action_type %in% c("pass", "cross")) &
                      dt$result == "fail")
    m74 <- .match_counterpart(ev74, cand74, same_team = FALSE, same_player = FALSE,
                              forward_only = FALSE, win = window)
    if (length(m74$dt_idx) > 0L) {
      dt$pass_blocker_player_id[m74$dt_idx] <- ev74$player_id[m74$ev_idx]
      dt$pass_blocker_player_name[m74$dt_idx] <- ev74$player_name[m74$ev_idx]
    }
  }

  # 3. type_id == 59 (Keeper Sweeper) -> same keeper's immediate action within [0, window]s
  ev59 <- ev_dt[tid == 59L]
  if (nrow(ev59) > 0L) {
    cand59 <- which(!is.na(dt$player_id) & nzchar(trimws(as.character(dt$player_id))))
    m59 <- .match_counterpart(ev59, cand59, same_team = TRUE, same_player = TRUE,
                              forward_only = TRUE, win = window)
    if (length(m59$dt_idx) > 0L) {
      dt$is_sweeper_keeper[m59$dt_idx] <- TRUE
    }
  }

  dt[]
}


#' Extract Paired Offside Traps (Opta Type 2 Offside Pass + Type 55 Offside Provoked)
#'
#' Pairs each attacking \code{type_id == 2} (\code{Offside Pass}) 1-to-1 with
#' the opposing defender's \code{type_id == 55} (\code{Offside Provoked};
#' 100\% exact same-second match in Big-5 2026-27), returning both players and
#' pitch coordinates for offside-trap defensive credit or attacker offside-turnover
#' analysis.
#'
#' @param events Raw Opta match events with \code{match_id}, \code{type_id},
#'   \code{period_id}, \code{minute}, \code{team_id}, \code{player_id} (and
#'   optionally \code{second}, \code{player_name}, \code{x}, \code{y}).
#' @param window Maximum timestamp tolerance in seconds (default \code{1}).
#'
#' @return A \code{data.table} with one row per paired offside trap:
#'   \code{match_id}, \code{period_id}, \code{time_seconds},
#'   \code{attack_team_id}, \code{passer_player_id}, \code{passer_player_name},
#'   \code{pass_x}, \code{pass_y}, \code{defend_team_id},
#'   \code{provoker_player_id}, \code{provoker_player_name},
#'   \code{provoker_x}, \code{provoker_y}.
#' @family possession chains
#' @export
extract_offside_traps <- function(events, window = 1) {
  empty_dt <- data.table::data.table(
    match_id = character(0),
    period_id = integer(0),
    time_seconds = numeric(0),
    attack_team_id = character(0),
    passer_player_id = character(0),
    passer_player_name = character(0),
    pass_x = numeric(0),
    pass_y = numeric(0),
    defend_team_id = character(0),
    provoker_player_id = character(0),
    provoker_player_name = character(0),
    provoker_x = numeric(0),
    provoker_y = numeric(0)
  )
  if (is.null(events) || nrow(events) == 0L) return(empty_dt)

  ev <- data.table::as.data.table(events)
  req <- c("match_id", "type_id", "period_id", "minute", "team_id", "player_id")
  miss <- setdiff(req, names(ev))
  if (length(miss) > 0L) {
    cli::cli_warn("extract_offside_traps: events missing {.field {miss}} - returning empty table.")
    return(empty_dt)
  }

  sub <- ev[as.integer(type_id) %in% c(2L, 55L)]
  if (nrow(sub) == 0L) return(empty_dt)

  has_sec <- "second" %in% names(sub)
  has_pn  <- "player_name" %in% names(sub)
  has_xy  <- all(c("x", "y") %in% names(sub))

  dt <- data.table::data.table(
    match_id = as.character(sub$match_id),
    tid = as.integer(sub$type_id),
    per = as.integer(sub$period_id),
    tsec = as.numeric(sub$minute) * 60 + (if (has_sec) as.numeric(sub$second) else 0),
    team_id = as.character(sub$team_id),
    player_id = trimws(as.character(sub$player_id)),
    player_name = if (has_pn) as.character(sub$player_name) else NA_character_,
    x = if (has_xy) as.numeric(sub$x) else NA_real_,
    y = if (has_xy) as.numeric(sub$y) else NA_real_
  )
  dt <- dt[is.finite(tsec)]

  e2 <- dt[tid == 2L]
  e55 <- dt[tid == 55L]
  if (nrow(e2) == 0L || nrow(e55) == 0L) return(empty_dt)

  k2 <- paste0(e2$match_id, "|", e2$per)
  k55 <- paste0(e55$match_id, "|", e55$per)
  common <- intersect(unique(k2), unique(k55))
  if (length(common) == 0L) return(empty_dt)

  s2 <- split(seq_len(nrow(e2)), k2)
  s55 <- split(seq_len(nrow(e55)), k55)

  rows <- list()
  for (ky in common) {
    i2s <- s2[[ky]]
    i55s <- s55[[ky]]
    used <- logical(length(i55s))
    for (r2 in i2s) {
      dt_t <- abs(e55$tsec[i55s] - e2$tsec[r2])
      ok <- !used & dt_t <= window & (e55$team_id[i55s] != e2$team_id[r2])
      hits <- which(ok)
      if (length(hits) == 0L) next
      best <- hits[which.min(dt_t[hits])]
      used[best] <- TRUE
      r55 <- i55s[best]
      rows[[length(rows) + 1L]] <- data.table::data.table(
        match_id = e2$match_id[r2],
        period_id = e2$per[r2],
        time_seconds = e2$tsec[r2],
        attack_team_id = e2$team_id[r2],
        passer_player_id = e2$player_id[r2],
        passer_player_name = e2$player_name[r2],
        pass_x = e2$x[r2],
        pass_y = e2$y[r2],
        defend_team_id = e55$team_id[r55],
        provoker_player_id = e55$player_id[r55],
        provoker_player_name = e55$player_name[r55],
        provoker_x = e55$x[r55],
        provoker_y = e55$y[r55]
      )
    }
  }
  if (length(rows) == 0L) return(empty_dt)
  out <- data.table::rbindlist(rows)
  data.table::setorder(out, match_id, period_id, time_seconds)
  out[]
}
