# Optional PossSeqEncoder ONNX Fusion for Leak-Free xG and xGOT
#
# Bridges panna's R scoring pipeline to the exported PossSeqEncoder Transformer
# ONNX bundles (`poss_seq_xg.onnx` / `poss_seq_xgot.onnx`, published on
# `peteowen1/pannamodels@epv`, 2.32 MB each) via `scripts/score_poss_seq_onnx.py`.
#
# Design principles:
#   - Zero PyTorch dependency at inference time (Python `onnxruntime` + `pyarrow`
#     on CPU only, mirroring `scripts/score_mirrored_catboost.py`).
#   - Graceful no-op when ONNX assets or Python `onnxruntime` are unavailable,
#     so R-only / GHA environments never break.
#   - Strictly causal (`dt >= 1s`, excludes `type_id == 51` Error, masks
#     sequence channels 5:9 and 10) matching `xgv_19a_extract_event_context_v2.py`
#     and `xg_model_v7_nobc` / `xgot_model_v5_nobc`.

.POSS_SEQ_DEFAULT_BLEND <- list(xg = 0.30, xgot = 0.31)

.POSS_SEQ_XG_CTX_COLS <- c(
  "q23", "q215", "q154", "rebound", "has_assist",
  "a2", "a4", "a195", "a155", "a156", "a168", "a1", "a5", "a6", "a107",
  "a_len", "a_x", "a_y", "poss_secs", "poss_passes", "score_diff", "minute",
  "foot_share_eb", "assist_dx", "assist_abs_dy", "assist_dist_to_goal",
  "assist_angle_change", "is_cutback_geom", "poss_tempo", "q328",
  "opp_last_x", "opp_last_y", "regain_dist_to_goal", "high_press_regain",
  "poss_prog_x", "poss_speed_x", "prev_shot_dist", "prev_shot_was_saved",
  "prev_shot_was_blocked", "prev_shot_was_post", "prev_shot_same_team",
  "prev_ev_same_player", "prev_ev_was_takeon", "n_takeons_poss"
)


#' Locate PossSeqEncoder ONNX scorer script
#' @keywords internal
.find_poss_seq_script <- function() {
  candidates <- c(
    Sys.getenv("PANNA_POSS_SEQ_SCRIPT", ""),
    file.path("scripts", "score_poss_seq_onnx.py"),
    file.path("..", "..", "scripts", "score_poss_seq_onnx.py"),
    system.file("scripts", "score_poss_seq_onnx.py", package = "panna")
  )
  for (p in candidates) {
    if (nzchar(p) && file.exists(p)) return(normalizePath(p, winslash = "/"))
  }
  NULL
}


#' Locate a Python interpreter with onnxruntime and pyarrow installed
#' @keywords internal
.find_onnx_python <- function(python_bin = NULL) {
  candidates <- if (!is.null(python_bin) && nzchar(python_bin)) {
    python_bin
  } else {
    unique(c(
      Sys.getenv("PANNA_ONNX_PYTHON", ""),
      if (.Platform$OS.type == "windows") "C:/Python313/python.exe" else character(0),
      unname(Sys.which("python")),
      unname(Sys.which("python3"))
    ))
  }
  candidates <- candidates[nzchar(candidates)]
  for (py in candidates) {
    if (!file.exists(py) && !nzchar(Sys.which(py))) next
    res <- tryCatch(
      suppressWarnings(system2(
        py,
        c("-c", shQuote("import onnxruntime, pyarrow, pandas, numpy")),
        stdout = FALSE, stderr = FALSE
      )),
      error = function(e) 1L
    )
    if (identical(as.integer(res), 0L)) return(py)
  }
  NULL
}


#' Resolve directory holding poss_seq_{task}.onnx and _meta.json
#' @keywords internal
.resolve_poss_seq_dir <- function(model_dir = NULL, task = c("xg", "xgot"),
                                  download = FALSE) {
  task <- match.arg(task)
  onnx_name <- sprintf("poss_seq_%s.onnx", task)
  meta_name <- sprintf("poss_seq_%s_meta.json", task)

  has_bundle <- function(d) {
    !is.null(d) && nzchar(d) &&
      file.exists(file.path(d, onnx_name)) &&
      file.exists(file.path(d, meta_name))
  }

  candidates <- if (!is.null(model_dir) && nzchar(model_dir)) {
    model_dir
  } else {
    c(
      Sys.getenv("PANNA_POSS_SEQ_DIR", ""),
      tryCatch(file.path(opta_data_dir(), "models", "poss_seq"), error = function(e) ""),
      if (.Platform$OS.type == "windows") "C:/dev/_model-backups/gpu_2026/panna_xg_xgot_v7_seq" else character(0)
    )
  }
  for (d in candidates) {
    if (has_bundle(d)) return(normalizePath(d, winslash = "/"))
  }

  if (isTRUE(download)) {
    dest_dir <- if (!is.null(model_dir) && nzchar(model_dir)) {
      model_dir
    } else {
      file.path(tempdir(), "panna_poss_seq_onnx")
    }
    dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)
    base_url <- "https://github.com/peteowen1/pannamodels/releases/download/epv/"
    ok <- TRUE
    for (fname in c(onnx_name, meta_name)) {
      dest <- file.path(dest_dir, fname)
      if (!file.exists(dest)) {
        dl <- tryCatch({
          utils::download.file(paste0(base_url, fname), dest, mode = "wb", quiet = TRUE)
          file.exists(dest)
        }, error = function(e) FALSE, warning = function(w) FALSE)
        if (!isTRUE(dl)) ok <- FALSE
      }
    }
    if (ok && has_bundle(dest_dir)) return(normalizePath(dest_dir, winslash = "/"))
  }

  NULL
}


#' Add Optional PossSeqEncoder ONNX Fusion to SPADL Actions
#'
#' Runs the pre-trained 8-step pre-shot possession Transformer
#' (\code{PossSeqEncoder}) via ONNX Runtime and fuses its sequence logit with
#' the GBDT \code{xg} or \code{xgot} probability already attached to
#' \code{spadl_actions}. Gracefully no-ops (returning \code{spadl_actions}
#' unchanged) when ONNX model files or Python \code{onnxruntime} are absent.
#'
#' @param spadl_actions SPADL actions data frame (ideally already scored by
#'   \code{add_xg_to_spadl()} or \code{add_xgot_to_spadl()}).
#' @param events Full Opta match events for these matches.
#' @param shot_lookup Data frame keyed by (\code{match_id}, \code{event_id})
#'   with \code{body_part}, \code{situation} (and for \code{task = "xgot"}:
#'   \code{type_id}, \code{goalmouth_y}, \code{goalmouth_z}, \code{is_blocked}).
#' @param task \code{"xg"} or \code{"xgot"}.
#' @param model_dir Optional directory containing \code{poss_seq_{task}.onnx}
#'   and \code{poss_seq_{task}_meta.json}. If NULL, searches
#'   \code{PANNA_POSS_SEQ_DIR}, \code{opta_data_dir()/models/poss_seq}, and
#'   local dev backups.
#' @param blend_weight Weight on the sequence logit in
#'   \code{(1 - w) * logit(base_prob) + w * seq_logit}. Defaults to \code{0.30}
#'   for \code{xg} and \code{0.31} for \code{xgot}.
#' @param league_base_logit Optional scalar or per-shot numeric prior for
#'   \code{league_base_logit_asof}. When NULL, defaults to the training mean
#'   (zero-centered after standardization).
#' @param foot_history Optional shooter foot history from
#'   \code{.load_shot_foot_history()} for \code{foot_share_eb}.
#' @param replace Logical. If \code{TRUE}, overwrites \code{xg} (or \code{xgot})
#'   with the fused probability while preserving penalty, direct-corner, and
#'   off-target overrides. Default \code{FALSE} (attaches \code{xg_seq} /
#'   \code{xg_fused} or \code{xgot_seq} / \code{xgot_fused} alongside).
#' @param download Logical. If \code{TRUE} and ONNX assets are not found
#'   locally, attempts to download them from \code{peteowen1/pannamodels@epv}.
#' @param python_bin Optional explicit path to a Python interpreter with
#'   \code{onnxruntime} and \code{pyarrow}.
#' @return \code{spadl_actions} with \code{<task>_seq} and \code{<task>_fused}
#'   columns added (or unchanged if ONNX Runtime / assets are unavailable).
#' @keywords internal
add_poss_seq_fusion_to_spadl <- function(spadl_actions,
                                         events,
                                         shot_lookup = NULL,
                                         task = c("xg", "xgot"),
                                         model_dir = NULL,
                                         blend_weight = NULL,
                                         league_base_logit = NULL,
                                         foot_history = NULL,
                                         replace = FALSE,
                                         download = FALSE,
                                         python_bin = NULL) {
  task <- match.arg(task)
  if (is.null(blend_weight)) blend_weight <- .POSS_SEQ_DEFAULT_BLEND[[task]]

  shot_idx <- which(spadl_actions$action_type == "shot")
  if (length(shot_idx) == 0L) return(spadl_actions)

  if (is.null(events) || nrow(events) == 0L) {
    cli::cli_alert_info("PossSeqEncoder ({task}) skipped: no Opta events provided.")
    return(spadl_actions)
  }

  resolved_dir <- .resolve_poss_seq_dir(model_dir = model_dir, task = task, download = download)
  if (is.null(resolved_dir)) {
    cli::cli_alert_info("PossSeqEncoder ({task}) skipped: ONNX bundle not found locally.")
    return(spadl_actions)
  }

  script_path <- .find_poss_seq_script()
  if (is.null(script_path)) {
    cli::cli_alert_info("PossSeqEncoder ({task}) skipped: scripts/score_poss_seq_onnx.py not found.")
    return(spadl_actions)
  }

  py <- .find_onnx_python(python_bin = python_bin)
  if (is.null(py)) {
    cli::cli_alert_info("PossSeqEncoder ({task}) skipped: Python with onnxruntime+pyarrow not found.")
    return(spadl_actions)
  }

  if (!all(c("match_id", "original_event_id") %in% names(spadl_actions))) {
    cli::cli_abort("spadl_actions must carry {.field match_id} and {.field original_event_id}.")
  }

  shots <- spadl_actions[shot_idx, , drop = FALSE]
  bodypart <- NULL
  situation <- NULL
  joined_lk <- NULL

  if (!is.null(shot_lookup)) {
    lk <- shot_lookup[!duplicated(shot_lookup[, c("match_id", "event_id"), drop = FALSE]), , drop = FALSE]
    idx <- match(
      paste(shots$match_id, as.character(shots$original_event_id)),
      paste(lk$match_id, as.character(lk$event_id))
    )
    joined_lk <- lk[idx, , drop = FALSE]
    if ("body_part" %in% names(joined_lk)) bodypart <- joined_lk$body_part
    if ("situation" %in% names(joined_lk)) situation <- joined_lk$situation
  }

  # Identify scoreable rows (matching add_xg_to_spadl / add_xgot_to_spadl)
  if (task == "xg") {
    score_mask <- rep(TRUE, nrow(shots))
  } else {
    if (is.null(joined_lk) || !all(c("type_id", "goalmouth_y", "goalmouth_z") %in% names(joined_lk))) {
      cli::cli_alert_info("PossSeqEncoder (xgot) skipped: shot_lookup lacks type_id / goalmouth coords.")
      return(spadl_actions)
    }
    on_target <- !is.na(joined_lk$type_id) & (joined_lk$type_id %in% XGOT_ON_TARGET_TYPE_IDS)
    if ("is_blocked" %in% names(joined_lk)) {
      on_target <- on_target & !(joined_lk$is_blocked %in% TRUE)
    }
    has_gm <- !is.na(joined_lk$goalmouth_y) & !is.na(joined_lk$goalmouth_z)
    score_mask <- on_target & has_gm
  }

  seq_col <- paste0(task, "_seq")
  fused_col <- paste0(task, "_fused")
  spadl_actions[[seq_col]] <- NA_real_
  spadl_actions[[fused_col]] <- if (task %in% names(spadl_actions)) spadl_actions[[task]] else NA_real_

  if (!any(score_mask)) return(spadl_actions)

  sub_shots <- shots[score_mask, , drop = FALSE]
  feats <- .create_shot_features(
    x = sub_shots$start_x,
    y = sub_shots$start_y,
    bodypart = if (!is.null(bodypart)) bodypart[score_mask] else NULL,
    situation = if (!is.null(situation)) situation[score_mask] else NULL,
    is_big_chance = 0L
  )

  if (task == "xgot") {
    plc <- .create_placement_features(
      joined_lk$goalmouth_y[score_mask],
      joined_lk$goalmouth_z[score_mask]
    )
    feats <- cbind(feats, plc)
    feats <- .add_xgot_derived_features(feats)
  }

  ctx_cols <- if (is.null(foot_history)) {
    setdiff(.POSS_SEQ_XG_CTX_COLS, "foot_share_eb")
  } else {
    .POSS_SEQ_XG_CTX_COLS
  }
  feats <- .add_shot_context_features(
    feats,
    sub_shots,
    ctx_cols,
    events = events,
    foot_history = foot_history,
    what = paste0("PossSeq-", toupper(task))
  )
  if (!"foot_share_eb" %in% names(feats)) {
    feats$foot_share_eb <- NA_real_
  }

  if (!is.null(league_base_logit)) {
    feats$league_base_logit_asof <- if (length(league_base_logit) == 1L) {
      rep(as.numeric(league_base_logit), nrow(feats))
    } else {
      as.numeric(league_base_logit[score_mask])
    }
  } else {
    feats$league_base_logit_asof <- NA_real_
  }

  feats$match_id <- as.character(sub_shots$match_id)
  feats$event_id <- as.character(sub_shots$original_event_id)
  if (task %in% names(sub_shots)) {
    feats$base_prob <- as.numeric(sub_shots[[task]])
  }

  ev_cols <- intersect(
    c("match_id", "event_id", "type_id", "player_id", "team_id",
      "period_id", "minute", "second", "x", "y", "end_x", "end_y", "outcome"),
    names(events)
  )
  ev_sub <- as.data.frame(events)[, ev_cols, drop = FALSE]
  ev_sub$match_id <- as.character(ev_sub$match_id)
  ev_sub$event_id <- as.character(ev_sub$event_id)

  tmp_dir <- tempfile("panna_poss_seq_")
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE), add = TRUE)

  shots_pq <- file.path(tmp_dir, "shots.parquet")
  events_pq <- file.path(tmp_dir, "events.parquet")
  out_pq <- file.path(tmp_dir, "preds.parquet")

  arrow::write_parquet(feats, shots_pq)
  arrow::write_parquet(ev_sub, events_pq)

  args <- c(
    shQuote(script_path),
    "--model-dir", shQuote(resolved_dir),
    "--task", task,
    "--shots-parquet", shQuote(shots_pq),
    "--events-parquet", shQuote(events_pq),
    "--blend-weight", sprintf("%.6f", as.numeric(blend_weight)),
    "--out-parquet", shQuote(out_pq)
  )
  out_log <- suppressWarnings(system2(py, args, stdout = TRUE, stderr = TRUE))
  status <- attr(out_log, "status")
  if (!is.null(status) && !identical(as.integer(status), 0L)) {
    cli::cli_warn(c(
      "PossSeqEncoder ({task}) ONNX scoring failed (exit {status}); leaving base predictions unchanged.",
      "i" = paste(tail(out_log, 6), collapse = "\n")
    ))
    return(spadl_actions)
  }

  preds <- as.data.frame(arrow::read_parquet(out_pq))
  if (nrow(preds) != nrow(sub_shots)) {
    cli::cli_warn("PossSeqEncoder ({task}) returned {nrow(preds)} rows for {nrow(sub_shots)} shots; skipping.")
    return(spadl_actions)
  }

  target_rows <- shot_idx[score_mask]
  spadl_actions[[seq_col]][target_rows] <- as.numeric(preds$seq_prob)
  fused_vals <- if ("fused_prob" %in% names(preds)) {
    as.numeric(preds$fused_prob)
  } else {
    as.numeric(preds$seq_prob)
  }
  spadl_actions[[fused_col]][target_rows] <- fused_vals

  # Preserve penalty & direct-corner overrides identically to add_xg_to_spadl()
  if (task == "xg") {
    if ("is_penalty" %in% names(spadl_actions)) {
      pen_idx <- which(spadl_actions$action_type == "shot" & (spadl_actions$is_penalty %in% TRUE))
      if (length(pen_idx) > 0L) {
        pen_val <- if ("xg" %in% names(spadl_actions)) spadl_actions$xg[pen_idx] else PENALTY_XG
        spadl_actions[[fused_col]][pen_idx] <- pen_val
      }
    }
    dc <- .flag_direct_corners(shots, situation, events)
    if (any(dc)) {
      spadl_actions[[fused_col]][shot_idx[dc]] <- DIRECT_CORNER_XG
    }
  } else {
    # Off-target shots stay 0 for xgot_fused
    off_target <- !is.na(joined_lk$type_id) & !(joined_lk$type_id %in% XGOT_ON_TARGET_TYPE_IDS)
    if ("is_blocked" %in% names(joined_lk)) {
      off_target <- off_target | (joined_lk$is_blocked %in% TRUE)
    }
    spadl_actions[[fused_col]][shot_idx[off_target]] <- 0
  }

  if (isTRUE(replace)) {
    spadl_actions[[task]][shot_idx] <- spadl_actions[[fused_col]][shot_idx]
  }

  cli::cli_alert_success(
    "PossSeqEncoder ({task}) fused {length(target_rows)} shots (blend_weight = {round(blend_weight, 2)}{if (isTRUE(replace)) ', replaced base' else ''})"
  )
  spadl_actions
}
