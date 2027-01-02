# Unified On-Pitch Man-Count State (Red Cards, Player Retired, Temp Off-Pitch)
# ============================================================================
# Opta's 2026-27 feed explicitly tracks temporary off-pitch treatment spells
# (IFAB mandatory 1-minute treatment rule) alongside permanent dismissals and
# injury retirements after all subs are exhausted:
#   - type_id == 17 (with opta_qualifier_is_red()): permanent dismissal
#   - type_id == 20 ("Player Retired"): permanent injury exit (no subs left)
#   - type_id == 90 ("Player Off Pitch (Temp)", q41 injury / q488 kit-blood):
#       temporary off-pitch window closed by matching type_id == 91
#       ("Player Re-enters Pitch"), type_id == 18 ("Player Off" sub),
#       type_id == 20 ("Player Retired"), or type_id == 30 (period end).
#
# Separation invariant:
#   * Instantaneous models (EPV v2, shot xG, EPR exposure) care about live
#     on-pitch player count (`man_diff` = permanent + temporary, deduped per
#     player).
#   * Match-outcome models (WP / WPA) must NEVER add 60-second temporary spells
#     into `red_card_diff`, which prices permanent rest-of-match man advantage.
#   * Net Goals blame (`.ng_red_card_credit`) must stay strictly on type_id == 17
#     red cards — injured players (type_id 20 / 90) are never charged red-card
#     blame.


#' Extract On-Pitch Man-Down Intervals from Raw Opta Events
#'
#' Builds a unified interval table of every period where a team plays short-handed:
#' permanent on-pitch red cards (\code{type_id == 17} passing
#' \code{\link{opta_qualifier_is_red}}), permanent injury retirements when no
#' substitutions remain (\code{type_id == 20}), and temporary off-pitch treatment
#' spells (\code{type_id == 90} closed by matching \code{type_id == 91},
#' \code{18}, \code{20}, \code{17}, or \code{30} period end).
#'
#' Intervals follow a half-open \code{[start, end)} convention within a period
#' for player-closed events (\code{91}, \code{18}, \code{20}, \code{17}) so a
#' \code{90 -> 20} handoff never double-counts the same player at the boundary,
#' and a closed \code{[start, end]} convention for period-end / match-end caps.
#'
#' @param events Raw Opta match events data frame or data.table with at least
#'   \code{match_id}, \code{type_id}, \code{team_id}, \code{minute} (and
#'   optionally \code{second}, \code{period_id}, \code{player_id},
#'   \code{event_id}, \code{qualifier_json}).
#' @param lineups Optional Opta lineups data frame used to filter bench /
#'   already-subbed-off red cards (same hygiene as
#'   \code{\link{add_red_card_to_chains}}).
#' @param include_red_cards Logical; include on-pitch red cards (\code{type_id == 17},
#'   default \code{TRUE}).
#' @param include_retired Logical; include permanent injury retirements
#'   (\code{type_id == 20}, default \code{TRUE}).
#' @param include_temp_off Logical; include temporary off-pitch treatment spells
#'   (\code{type_id == 90 -> 91/18/20/30}, default \code{TRUE}).
#'
#' @return A \code{data.table} with columns \code{match_id}, \code{team_id},
#'   \code{player_id}, \code{reason} (\code{"red_card"}, \code{"retired"},
#'   \code{"temp_off"}), \code{is_permanent}, \code{start_period_id},
#'   \code{start_time_seconds}, \code{end_period_id}, \code{end_time_seconds},
#'   \code{end_reason}, and \code{qualifier_type}.
#' @family possession chains
#' @export
extract_man_count_intervals <- function(events,
                                        lineups = NULL,
                                        include_red_cards = TRUE,
                                        include_retired = TRUE,
                                        include_temp_off = TRUE) {
  empty_dt <- data.table::data.table(
    match_id = character(0),
    team_id = character(0),
    player_id = character(0),
    reason = character(0),
    is_permanent = logical(0),
    start_period_id = integer(0),
    start_time_seconds = numeric(0),
    end_period_id = integer(0),
    end_time_seconds = numeric(0),
    end_reason = character(0),
    qualifier_type = character(0),
    is_gk = logical(0)
  )

  if (is.null(events) || nrow(events) == 0L) return(empty_dt)

  ev <- data.table::as.data.table(events)
  req <- c("match_id", "type_id", "team_id", "minute")
  miss <- setdiff(req, names(ev))
  if (length(miss) > 0L) {
    cli::cli_warn("extract_man_count_intervals: events missing {.field {miss}} - returning empty interval table.")
    return(empty_dt)
  }

  has_sec <- "second" %in% names(ev)
  has_per <- "period_id" %in% names(ev)
  has_pid <- "player_id" %in% names(ev)
  has_q   <- "qualifier_json" %in% names(ev)
  has_eid <- "event_id" %in% names(ev)

  parts <- list()

  # --- 1. Permanent on-pitch red cards (type_id == 17) ---
  if (isTRUE(include_red_cards) && has_q) {
    cards <- ev[as.integer(type_id) == 17L]
    if (nrow(cards) > 0L) {
      is_red <- vapply(cards$qualifier_json, opta_qualifier_is_red, logical(1L))
      reds <- cards[is_red == TRUE]
      if (nrow(reds) > 0L && has_pid) {
        pid_chr <- trimws(as.character(reds$player_id))
        reds <- reds[!is.na(pid_chr) & nzchar(pid_chr)]
      }
      # Optional lineup filter: drop unused bench subs & already-subbed-off reds
      if (nrow(reds) > 0L && has_pid && !is.null(lineups) && nrow(lineups) > 0L &&
          all(c("match_id", "player_id") %in% names(lineups))) {
        lu <- data.table::as.data.table(lineups)
        min_col <- intersect(c("minutes_played", "minutes"), names(lu))[1L]
        if (!is.na(min_col)) {
          lu_matches <- unique(as.character(lu$match_id))
          lu_ok <- lu[!is.na(get(min_col)) & as.numeric(get(min_col)) > 0,
                      .(match_id = as.character(match_id),
                        .mc_pid = trimws(as.character(player_id)),
                        .sub_off = if ("sub_off_minute" %in% names(lu)) as.numeric(sub_off_minute)
                                   else if ("off_minute" %in% names(lu)) as.numeric(off_minute)
                                   else NA_real_)]
          lu_ok <- lu_ok[, .(.sub_off = if (all(is.na(.sub_off))) NA_real_ else max(.sub_off, na.rm = TRUE)),
                         by = .(.mid_tmp = match_id, .mc_pid_tmp = .mc_pid)]
          reds[, .mc_pid_tmp := trimws(as.character(player_id))]
          reds[, .mid_tmp := as.character(match_id)]
          reds[, `:=`(.in_lu_ok = FALSE, .sub_off = NA_real_)]
          reds[lu_ok, on = .(.mid_tmp, .mc_pid_tmp), `:=`(.in_lu_ok = TRUE, .sub_off = i..sub_off)]
          in_lu <- reds$.mid_tmp %chin% lu_matches
          keep_rc <- !in_lu | (reds$.in_lu_ok & (is.na(reds$.sub_off) | reds$.sub_off == 0 | as.numeric(reds$minute) <= reds$.sub_off + 1.0))
          reds <- reds[keep_rc]
          reds[, c(".mid_tmp", ".mc_pid_tmp", ".in_lu_ok", ".sub_off") := NULL]
        }
      }
      if (nrow(reds) > 0L) {
        rc_dt <- data.table::data.table(
          match_id = as.character(reds$match_id),
          team_id = as.character(reds$team_id),
          player_id = if (has_pid) trimws(as.character(reds$player_id)) else NA_character_,
          start_period_id = if (has_per) as.integer(reds$period_id) else 1L,
          start_time_seconds = as.numeric(reds$minute) * 60 +
            (if (has_sec) as.numeric(reds$second) else 0)
        )
        rc_dt <- rc_dt[is.finite(start_time_seconds) & !is.na(team_id) & nzchar(team_id)]
        if (nrow(rc_dt) > 0L) {
          if (has_pid) {
            data.table::setorder(rc_dt, match_id, team_id, player_id, start_period_id, start_time_seconds)
            rc_dt <- rc_dt[, .SD[1L], by = .(match_id, team_id, player_id)]
          } else {
            data.table::setorder(rc_dt, match_id, team_id, start_period_id, start_time_seconds)
            rc_dt <- rc_dt[, .SD[1L], by = .(match_id, team_id, start_period_id, start_time_seconds)]
          }
          rc_dt[, `:=`(
            reason = "red_card",
            is_permanent = TRUE,
            end_period_id = 99L,
            end_time_seconds = Inf,
            end_reason = "match_end",
            qualifier_type = "red_card",
            is_gk = FALSE
          )]
          parts[[length(parts) + 1L]] <- rc_dt[, names(empty_dt), with = FALSE]
        }
      }
    }
  }

  # --- 2. Permanent player retirement (type_id == 20, injury with no subs left) ---
  if (isTRUE(include_retired)) {
    ret <- ev[as.integer(type_id) == 20L]
    if (nrow(ret) > 0L) {
      ret_dt <- data.table::data.table(
        match_id = as.character(ret$match_id),
        team_id = as.character(ret$team_id),
        player_id = if (has_pid) trimws(as.character(ret$player_id)) else NA_character_,
        start_period_id = if (has_per) as.integer(ret$period_id) else 1L,
        start_time_seconds = as.numeric(ret$minute) * 60 +
          (if (has_sec) as.numeric(ret$second) else 0)
      )
      ret_dt <- ret_dt[is.finite(start_time_seconds) & !is.na(team_id) & nzchar(team_id)]
      if (has_pid) {
        ret_dt <- ret_dt[!is.na(player_id) & nzchar(player_id)]
      }
      if (nrow(ret_dt) > 0L) {
        if (has_pid) {
          data.table::setorder(ret_dt, match_id, team_id, player_id, start_period_id, start_time_seconds)
          ret_dt <- ret_dt[, .SD[1L], by = .(match_id, team_id, player_id)]
        } else {
          data.table::setorder(ret_dt, match_id, team_id, start_period_id, start_time_seconds)
          ret_dt <- ret_dt[, .SD[1L], by = .(match_id, team_id, start_period_id, start_time_seconds)]
        }
        ret_dt[, `:=`(
          reason = "retired",
          is_permanent = TRUE,
          end_period_id = 99L,
          end_time_seconds = Inf,
          end_reason = "match_end",
          qualifier_type = "retired",
          is_gk = FALSE
        )]
        parts[[length(parts) + 1L]] <- ret_dt[, names(empty_dt), with = FALSE]
      }
    }
  }

  # --- 3. Temporary off-pitch treatment spells (type_id == 90 -> 91/18/20/17/30) ---
  if (isTRUE(include_temp_off)) {
    ev_90 <- ev[as.integer(type_id) == 90L]
    if (nrow(ev_90) > 0L) {
      mids_90 <- unique(as.character(ev_90$match_id))
      # Only slice relevant event types inside matches that have a type_id 90
      sub_ev <- ev[as.character(match_id) %chin% mids_90 &
                     as.integer(type_id) %in% c(17L, 18L, 20L, 30L, 90L, 91L)]
      sub_dt <- data.table::data.table(
        match_id = as.character(sub_ev$match_id),
        tid = as.integer(sub_ev$type_id),
        team_id = as.character(sub_ev$team_id),
        player_id = if (has_pid) trimws(as.character(sub_ev$player_id)) else NA_character_,
        per = if (has_per) as.integer(sub_ev$period_id) else 1L,
        tsec = as.numeric(sub_ev$minute) * 60 + (if (has_sec) as.numeric(sub_ev$second) else 0),
        eid = if (has_eid) suppressWarnings(as.numeric(sub_ev$event_id)) else seq_len(nrow(sub_ev)),
        qj = if (has_q) as.character(sub_ev$qualifier_json) else ""
      )
      sub_dt[is.na(eid), eid := seq_len(.N)]
      sub_dt[is.na(qj), qj := ""]
      sub_dt <- sub_dt[is.finite(tsec)]
      # Precompute max time per (match_id, period_id) from ALL events in those matches
      # in case a period ends without an explicit type_id == 30 marker.
      all_m90 <- ev[as.character(match_id) %chin% mids_90]
      per_max <- data.table::data.table(
        match_id = as.character(all_m90$match_id),
        per = if (has_per) as.integer(all_m90$period_id) else 1L,
        tsec = as.numeric(all_m90$minute) * 60 + (if (has_sec) as.numeric(all_m90$second) else 0)
      )[is.finite(tsec), .(max_t = max(tsec)), by = .(match_id, per)]
      per_max_key <- stats::setNames(per_max$max_t, paste0(per_max$match_id, "|", per_max$per))

      # Mark red cards among type_id == 17 so yellow cards never close a 90 spell
      sub_dt[, is_red_17 := FALSE]
      idx_17 <- which(sub_dt$tid == 17L)
      if (length(idx_17) > 0L && has_q) {
        sub_dt$is_red_17[idx_17] <- vapply(sub_dt$qj[idx_17], opta_qualifier_is_red, logical(1L))
      }

      data.table::setorder(sub_dt, match_id, per, tsec, eid)
      by_mp <- split(sub_dt, by = c("match_id", "per"), keep.by = TRUE)

      temp_rows <- list()
      for (chunk in by_mp) {
        idx90 <- which(chunk$tid == 90L)
        if (length(idx90) == 0L) next
        nr <- nrow(chunk)
        tids <- chunk$tid
        pids <- chunk$player_id
        tsecs <- chunk$tsec
        is_r17 <- chunk$is_red_17

        for (i in idx90) {
          pid_i <- pids[i]
          tm_i <- chunk$team_id[i]
          if (is.na(tm_i) || !nzchar(tm_i)) next
          t0 <- tsecs[i]
          per_i <- chunk$per[i]
          mid_i <- chunk$match_id[i]
          qj_i <- chunk$qj[i]
          qtype <- if (grepl('"41"\\s*:', qj_i)) {
            "injury"
          } else if (grepl('"488"\\s*:', qj_i)) {
            "equipment"
          } else {
            "other"
          }

          end_t <- NA_real_
          end_r <- NA_character_
          if (i < nr) {
            for (j in (i + 1L):nr) {
              tj <- tids[j]
              same_p <- !is.na(pid_i) && nzchar(pid_i) && identical(pids[j], pid_i)
              if (tj == 91L && same_p) {
                end_t <- tsecs[j]; end_r <- "91_return"; break
              }
              if (tj == 18L && same_p) {
                end_t <- tsecs[j]; end_r <- "18_sub_off"; break
              }
              if (tj == 20L && same_p) {
                end_t <- tsecs[j]; end_r <- "20_retired"; break
              }
              if (tj == 17L && is_r17[j] && same_p) {
                end_t <- tsecs[j]; end_r <- "17_red_card"; break
              }
              if (tj == 30L) {
                end_t <- tsecs[j]; end_r <- "30_period_end"; break
              }
            }
          }
          if (is.na(end_t)) {
            pm <- per_max_key[[paste0(mid_i, "|", per_i)]]
            end_t <- if (!is.null(pm) && is.finite(pm)) max(t0, pm) else t0
            end_r <- "period_change"
          }

          temp_rows[[length(temp_rows) + 1L]] <- data.table::data.table(
            match_id = mid_i,
            team_id = tm_i,
            player_id = if (!is.na(pid_i) && nzchar(pid_i)) pid_i else NA_character_,
            reason = "temp_off",
            is_permanent = FALSE,
            start_period_id = per_i,
            start_time_seconds = t0,
            end_period_id = per_i,
            end_time_seconds = end_t,
            end_reason = end_r,
            qualifier_type = qtype,
            is_gk = FALSE
          )
        }
      }
      if (length(temp_rows) > 0L) {
        parts[[length(parts) + 1L]] <- data.table::rbindlist(temp_rows)
      }
    }
  }

  if (length(parts) == 0L) return(empty_dt)
  out <- data.table::rbindlist(parts, use.names = TRUE)

  # Flag goalkeeper exits (red cards or retirements):
  # (1) From lineups position ("Goalkeeper" / "GK") when available
  if (!is.null(lineups) && nrow(lineups) > 0L &&
      all(c("match_id", "player_id", "position") %in% names(lineups))) {
    lu_gk <- data.table::as.data.table(lineups)[
      grepl("goalkeeper|^gk$", as.character(position), ignore.case = TRUE),
      .(match_id = as.character(match_id), player_id = trimws(as.character(player_id)))
    ]
    lu_gk <- unique(lu_gk[!is.na(player_id) & nzchar(player_id)])
    if (nrow(lu_gk) > 0L) {
      out[lu_gk, on = .(match_id, player_id), is_gk := TRUE]
    }
  }
  # (2) Fallback signal from Opta type_id == 22 ("Player Becomes Goalkeeper")
  # when an outfield player goes in goal within [-60s, +300s] of a permanent exit
  ev22 <- ev[as.integer(type_id) == 22L]
  if (nrow(ev22) > 0L) {
    t22 <- data.table::data.table(
      match_id = as.character(ev22$match_id),
      team_id = as.character(ev22$team_id),
      t22_sec = as.numeric(ev22$minute) * 60 + (if (has_sec) as.numeric(ev22$second) else 0)
    )[is.finite(t22_sec)]
    for (r22 in seq_len(nrow(t22))) {
      hit <- which(out$is_permanent &
                     out$match_id == t22$match_id[r22] &
                     out$team_id == t22$team_id[r22] &
                     (t22$t22_sec[r22] - out$start_time_seconds) >= -60 &
                     (t22$t22_sec[r22] - out$start_time_seconds) <= 300)
      if (length(hit) > 0L) out$is_gk[hit] <- TRUE
    }
  }

  data.table::setorder(out, match_id, start_period_id, start_time_seconds, reason)
  out[]
}


#' Attach Instantaneous & Permanent On-Pitch Man-Count State to Possession Chains
#'
#' Computes exact acting-team POV man-advantage columns on SPADL / possession
#' chains from raw Opta events, separating permanent man-down state (red cards
#' and \code{type_id == 20} injury retirements) from temporary off-pitch
#' treatment spells (\code{type_id == 90 -> 91/18/20/30}).
#'
#' Deduplicates overlapping intervals for the same \code{(team_id, player_id)}
#' so a player who leaves for treatment (\code{90}) and then retires (\code{20})
#' or is dismissed (\code{17}) can never count as two men down simultaneously.
#'
#' @param chains Possession chains or SPADL data frame / data.table containing
#'   \code{match_id}, \code{team_id}, \code{time_seconds} (and ideally
#'   \code{period_id}).
#' @param events Raw Opta match events (passed to
#'   \code{\link{extract_man_count_intervals}}).
#' @param lineups Optional Opta lineups for on-pitch red-card filtering.
#' @param include_red_cards Logical; include red cards (default \code{TRUE}).
#' @param include_retired Logical; include \code{type_id == 20} retirements
#'   (default \code{TRUE}).
#' @param include_temp_off Logical; include \code{type_id == 90} temporary
#'   treatment spells (default \code{TRUE}).
#'
#' @return A copy of \code{chains} (as \code{data.table}) with three integer
#'   acting-team POV columns clipped to \code{[-2L, 2L]}:
#'   \itemize{
#'     \item \code{perm_man_diff}: \code{opp_perm_down - own_perm_down}
#'       (red cards + \code{type_id == 20} retirements)
#'     \item \code{temp_man_diff}: \code{opp_temp_down - own_temp_down}
#'       (temporary \code{90 -> 91/18/20/30} treatment spells only)
#'     \item \code{man_diff}: total instantaneous on-pitch advantage
#'       (\code{opp_total_down - own_total_down}, per-player deduplicated)
#'   }
#'   The extracted interval table is attached as \code{attr(out, "man_count_intervals")}.
#' @family possession chains
#' @export
add_man_count_to_chains <- function(chains,
                                    events,
                                    lineups = NULL,
                                    include_red_cards = TRUE,
                                    include_retired = TRUE,
                                    include_temp_off = TRUE) {
  dt <- data.table::copy(data.table::as.data.table(chains))
  dt[, `:=`(
    perm_man_diff = 0L,
    temp_man_diff = 0L,
    man_diff = 0L,
    gk_red_diff = 0L
  )]

  intervals <- extract_man_count_intervals(
    events = events,
    lineups = lineups,
    include_red_cards = include_red_cards,
    include_retired = include_retired,
    include_temp_off = include_temp_off
  )
  data.table::setattr(dt, "man_count_intervals", intervals)

  if (nrow(dt) == 0L || nrow(intervals) == 0L) return(dt[])

  has_per <- "period_id" %in% names(dt)
  dt_mid <- as.character(dt$match_id)
  dt_tm  <- as.character(dt$team_id)
  dt_per <- if (has_per) as.integer(dt$period_id) else rep(1L, nrow(dt))
  dt_t   <- as.numeric(dt$time_seconds)

  iv_mids <- unique(intervals$match_id)
  hit_rows <- which(dt_mid %chin% iv_mids)
  if (length(hit_rows) == 0L) return(dt[])

  iv_split <- split(intervals, intervals$match_id)
  row_split <- split(hit_rows, dt_mid[hit_rows])

  perm_out <- dt$perm_man_diff
  temp_out <- dt$temp_man_diff
  tot_out  <- dt$man_diff
  gk_out   <- dt$gk_red_diff

  for (mid in names(row_split)) {
    iv_m <- iv_split[[mid]]
    if (is.null(iv_m) || nrow(iv_m) == 0L) next
    rows_m <- row_split[[mid]]
    n_r <- length(rows_m)

    r_per <- dt_per[rows_m]
    r_t   <- dt_t[rows_m]
    r_tm  <- dt_tm[rows_m]

    # Build a (n_r x n_iv) logical matrix of which intervals are active at each action.
    # n_iv per match is tiny (typically 1-5), so this is instant and exact.
    n_iv <- nrow(iv_m)
    act_mat <- matrix(FALSE, nrow = n_r, ncol = n_iv)

    for (k in seq_len(n_iv)) {
      sp <- iv_m$start_period_id[k]
      st <- iv_m$start_time_seconds[k]
      if (isTRUE(iv_m$is_permanent[k])) {
        act_mat[, k] <- if (has_per) {
          (r_per > sp) | (r_per == sp & r_t >= st)
        } else {
          r_t >= st
        }
      } else {
        ep <- iv_m$end_period_id[k]
        et <- iv_m$end_time_seconds[k]
        closed_end <- iv_m$end_reason[k] %chin% c("30_period_end", "period_change")
        in_time <- if (closed_end) (r_t >= st & r_t <= et) else (r_t >= st & r_t < et)
        act_mat[, k] <- if (has_per) (r_per == sp & in_time) else in_time
      }
    }

    any_act <- rowSums(act_mat) > 0L
    if (!any(any_act)) next

    iv_tm   <- iv_m$team_id
    iv_pid  <- iv_m$player_id
    iv_perm <- iv_m$is_permanent
    iv_gk   <- iv_m$is_gk %in% TRUE
    # Player key for dedup (falls back to interval index when player_id is NA)
    iv_pkey <- ifelse(!is.na(iv_pid) & nzchar(iv_pid),
                      paste0(iv_tm, "|", iv_pid),
                      paste0(iv_tm, "|#", seq_len(n_iv)))

    act_idx <- which(any_act)
    for (ii in act_idx) {
      cols <- which(act_mat[ii, ])
      tm_r <- r_tm[ii]
      if (is.na(tm_r) || !nzchar(tm_r)) next

      # Permanent count (deduped by player) + GK-red indicator
      p_cols <- cols[iv_perm[cols]]
      if (length(p_cols) > 0L) {
        p_keep <- !duplicated(iv_pkey[p_cols])
        p_sel <- p_cols[p_keep]
        p_tms <- iv_tm[p_sel]
        own_p <- sum(p_tms == tm_r)
        opp_p <- length(p_tms) - own_p
        perm_out[rows_m[ii]] <- max(-2L, min(2L, as.integer(opp_p - own_p)))
        gk_sel <- p_sel[iv_gk[p_sel]]
        if (length(gk_sel) > 0L) {
          gk_tms <- iv_tm[gk_sel]
          own_gk <- sum(gk_tms == tm_r)
          opp_gk <- length(gk_tms) - own_gk
          gk_out[rows_m[ii]] <- max(-1L, min(1L, as.integer(opp_gk - own_gk)))
        }
      }

      # Temporary count (deduped by player, excluding players already permanently down)
      t_cols <- cols[!iv_perm[cols]]
      if (length(t_cols) > 0L) {
        if (length(p_cols) > 0L) {
          p_keys <- iv_pkey[p_cols]
          t_cols <- t_cols[!(iv_pkey[t_cols] %chin% p_keys)]
        }
        if (length(t_cols) > 0L) {
          t_keep <- !duplicated(iv_pkey[t_cols])
          t_tms <- iv_tm[t_cols[t_keep]]
          own_t <- sum(t_tms == tm_r)
          opp_t <- length(t_tms) - own_t
          temp_out[rows_m[ii]] <- max(-2L, min(2L, as.integer(opp_t - own_t)))
        }
      }

      # Total instantaneous count (deduped union across permanent + temporary)
      u_keep <- !duplicated(iv_pkey[cols])
      u_tms <- iv_tm[cols[u_keep]]
      own_u <- sum(u_tms == tm_r)
      opp_u <- length(u_tms) - own_u
      tot_out[rows_m[ii]] <- max(-2L, min(2L, as.integer(opp_u - own_u)))
    }
  }

  dt[, `:=`(
    perm_man_diff = perm_out,
    temp_man_diff = temp_out,
    man_diff = tot_out,
    gk_red_diff = gk_out
  )]
  dt[]
}
