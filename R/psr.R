# Player Skill Rating (PSR)
# =========================
# Predict match xG/goal differential from team-aggregated player skills via
# glmnet, then apportion coefficients back to individual players.
# PSR = "predicted xG differential contribution" above league average.
#
# Adapted from the torpverse PSR methodology (AFL) for football (soccer).


# ============================================================================
# PSR skill feature columns
# ============================================================================

#' Get PSR skill feature column names
#'
#' Returns the per-90 rate and efficiency columns used as PSR features.
#' This matches the feature set used in \code{fit_spm_opta()} minus position
#' dummies -- the elastic net selects relevant features automatically.
#'
#' @return Character vector of column names
#' @keywords internal
.get_psr_skill_cols <- function() {

  # Per-90 rate columns -- outfield player actions only
  # GK/team-level stats (saves, attempts_conceded, etc.) moved to .get_gk_skill_cols()
  rate_cols <- c(
    "goals_p90", "shots_p90", "shots_on_target_p90", "shots_ibox_p90",
    "shots_obox_p90", "big_chance_scored_p90", "big_chance_missed_p90",
    "assists_p90", "big_chance_created_p90", "total_att_assist_p90",
    "key_passes_p90", "through_balls_p90",
    "passes_p90", "passes_accurate_p90", "final_third_passes_p90",
    "long_balls_p90", "crosses_p90", "forward_pass_p90",
    "tackles_p90", "tackles_won_p90", "interceptions_p90",
    "interceptions_won_p90", "clearances_p90", "clearances_effective_p90",
    "blocks_p90", "blocked_passes_p90",
    "duel_won_p90", "duel_lost_p90", "aerial_won_p90", "aerial_lost_p90",
    "touches_p90", "touches_opp_box_p90",
    "poss_won_def3rd_p90", "poss_won_mid3rd_p90", "poss_won_att3rd_p90",
    "ball_recovery_p90", "dispossessed_p90", "turnover_p90",
    "times_tackled_p90",
    "corners_taken_p90", "corners_won_p90",
    "pen_area_entries_p90", "final_third_entries_p90",
    "fouls_p90", "was_fouled_p90",
    "fwd_zone_pass_p90", "open_play_pass_p90",
    "error_lead_to_shot_p90", "error_lead_to_goal_p90",
    "att_fastbreak_p90", "shot_fastbreak_p90",
    "att_openplay_p90", "att_setpiece_p90", "att_headed_p90",
    "att_one_on_one_p90", "crosses_open_play_p90",
    "penalty_won_p90", "penalty_conceded_p90",
    "offtarget_att_assist_p90",
    "last_man_tackle_p90", "six_yard_block_p90", "clearance_off_line_p90",
    "unsuccessful_touch_p90", "overrun_p90", "flick_on_p90"
  )

  # NO RATIOS. Every scale-free accuracy/success ratio (pass_accuracy,
  # duel_success, aerial_success, tackle_success, shot_accuracy, the zone-pass
  # accuracies, bad_touch_rate, …) has been REMOVED — a per-game ratio gives
  # 1/1 == 10/10, discarding volume, and on small live denominators it saturates
  # at 0/1. Each is replaced by a volume-correct ABOVE-EXPECTED count or the
  # additive raw counts already in rate_cols:
  #   • passing accuracy   → xpass_overperformance_per90 (completions above xPass)
  #   • shooting/finishing → npg_minus_npxg / placement_added
  #   • aerial/duel/tackle → 5 xDuel above-expected counts: aerial_woe (win header),
  #     aerial_poss_woe (keep ball after header), takeon_woe (beat man), tackle_poss_woe
  #     (win ball when tackling), containment_woe (stop a dribbler). See duel_model.R.
  #   • touches/turnovers  → unsuccessful_touch_p90, overrun_p90, dispossessed_p90
  # See PSV_EFFICIENCY_REDESIGN_PLAN.md + PLAYER_BASED_SUCCESS_MODELS_IDEA.md.

  # xMetrics / above-expected columns (if available). All additive & volume-correct.
  xmetrics_cols <- c(
    "xg_per90", "npxg_per90", "xa_per90_xmetrics",
    "xpass_overperformance_per90_xmetrics",
    # NB the ZONAL finishing split (ibox_g_minus_xg_per90 / obox_g_minus_xg_per90)
    # was REMOVED 2026-07-20. Both are signed goals-minus-xG quantities that
    # cancel under aggregation, so their training sds collapse (obox's stored sd
    # was 0.0037 vs an actual season-grain 0.0281 — 7.5x too small, the sparsest
    # feature trained on a population where it was mostly missing-filled-to-zero:
    # 55/210 league-seasons lacked bymatch coverage at training time). PSV
    # standardises by that stored sd, so at MATCH grain obox was amplified 44x
    # (ibox 12x) while every other feature in the model sits at 0.2-3.6x. The
    # result: obox alone drove 57% of DSV's spread via a collinearity-noise
    # defensive beta, and the biggest values were all cameos (a 16-minute sub
    # scoring from distance reads +5.19/90). Aggregate finishing signal is
    # retained by npg_minus_npxg_per90 and placement_added_per90 (1.9x/1.1x,
    # both well-behaved) — only the inside/outside-box SPLIT is gone.
    # These remain in SPM (spm_opta.R), which scores at season grain where the
    # scale transfer does not arise.
    "npg_minus_npxg_per90",
    "placement_added_per90",
    # Above-expected physical-duel counts (5 xDuel contests; replace *_success ratios)
    "aerial_woe_per90", "aerial_poss_woe_per90", "takeon_woe_per90",
    "tackle_poss_woe_per90", "containment_woe_per90"
  )

  c(rate_cols, xmetrics_cols)
}


#' Get GK-specific PSR skill feature column names
#'
#' Returns the per-90 rate and efficiency columns used for the GK sub-model.
#' GK model uses goal differential (not xG diff) as target, so GK action stats
#' like save percentage can have meaningful signal.
#'
#' @return Character vector of column names
#' @keywords internal
.get_gk_skill_cols <- function() {

  # GK action stats -- things the keeper actually does.
  # gsaa_per90 = shot-stopping above expected (expected goals faced - goals
  # conceded, per 90); a volume-correct value that replaces save_percentage.
  gk_action_cols <- c(
    "saves_p90", "saves_ibox_p90", "saves_obox_p90",
    "keeper_sweeper_p90", "gk_smother_p90",
    "high_claim_p90", "good_high_claim_p90",
    "punches_p90", "keeper_throws_p90_kadj", "keeper_pickup_p90",
    "gsaa_per90"
  )

  # NO RATIOS (same policy as outfield). save_percentage → gsaa_per90 (above);
  # keeper_sweeper_accuracy / keeper_throws_accuracy / pass_accuracy /
  # long_ball_accuracy / long_pass_own_to_opp_accuracy / aerial_success all
  # REMOVED in favour of the additive per-90 counts below + GSAA.

  # Distribution / passing -- GKs contribute here meaningfully (additive counts).
  # Club-adjusted (`_kadj`, R/keeper_style.R, panna#429): a keeper's distribution
  # is mostly his club's instruction. Of 617 keepers who changed clubs, the new
  # club's previous keepers predicted his long-ball rate with weight 0.66 vs 0.19
  # for his own previous rate, so the raw stats scored team tactics. Throws are
  # adjusted the same way (above).
  distribution_cols <- c(
    "passes_p90_kadj", "passes_accurate_p90_kadj",
    "long_balls_p90_kadj",
    "goals_conceded_p90"
  )

  # Shared outfield stats that GKs also accumulate (additive counts only)
  shared_cols <- c(
    "clearances_p90", "aerial_won_p90", "aerial_lost_p90",
    "touches_p90_kadj",  # club-adjusted like distribution (panna#429): raw touches took over the club signal
    "error_lead_to_shot_p90", "error_lead_to_goal_p90"
  )

  c(gk_action_cols, distribution_cols, shared_cols)
}


# ============================================================================
# Batch pre-match skill estimation
# ============================================================================

#' Canonical stat-column detector — ONE source of truth
#'
#' Returns the modelled stat columns present in \code{dt}: per-90 rates
#' (\code{_p90} AND \code{_per90} — the xMetrics over-performance rates), the
#' efficiency/ratio stats from \code{.classify_skill_stats()}, and the
#' registered PSR/GK skill-col lists (catches \code{_xmetrics}-suffixed cols).
#'
#' Why this exists: the same `grep("_p90$")` detection was duplicated across
#' \code{.estimate_prematch_skills_batch} (psr.R), \code{estimate_player_skills},
#' \code{compute_position_multipliers}, and \code{adjust_match_stats_for_context}
#' (estimated_skills.R). The `_p90$`-only pattern silently dropped EVERY
#' `_per90` xMetrics column — and fixing one copy left the others broken (the
#' train/serve skew we hit twice). All detectors now route through here so a new
#' feature can't be dropped by one divergent copy.
#'
#' @param dt data.frame/data.table of match stats.
#' @return Character vector of stat column names present in \code{dt}.
#' @keywords internal
.detect_skill_stat_cols <- function(dt) {
  nm <- names(dt)
  p90 <- grep("_p90$|_per90$", nm, value = TRUE)
  eff <- intersect(names(.classify_skill_stats()), nm)
  registered <- intersect(c(.get_psr_skill_cols(), .get_gk_skill_cols()), nm)
  unique(intersect(c(p90, eff, registered), nm))
}

#' Estimate pre-match skills at multiple dates (incremental batch version)
#'
#' Highly optimized for sequential date estimation. Instead of re-processing
#' all historical data at each date, maintains running cumulative sums that
#' are decayed forward and incrementally updated with new observations.
#' Uses \code{rowsum()} (C-level) for grouped matrix sums.
#'
#' Complexity: O(N + D * new_rows_per_date) instead of O(N * D).
#' For typical data (~1M rows, 659 dates), this is ~100-300x faster.
#'
#' @param match_stats Match-level stats (output of
#'   \code{compute_match_level_opta_stats}).
#' @param ref_dates Character or Date vector of dates to estimate skills at.
#' @param decay_params Decay parameters (default: \code{get_default_decay_params()}).
#' @param min_weighted_90s The estimator's REGRESSION threshold, not an
#'   inclusion gate (default 3). Shrinkage toward the prior is what handles
#'   thin samples -- see \code{estimate_player_skills} and the note at
#'   \code{data-raw/estimated-skills/02_estimate_skills.R:23}. Do NOT use this
#'   to trim output rows; that is \code{output_min_w90}.
#' @param output_min_w90 Drop rows from each per-date snapshot whose
#'   \code{weighted_90s} is below this (default 0 = keep every row). This is a
#'   pure memory lever for callers that only need active players at each date.
#'   \strong{Leave it at 0 for anything that trains a model.} Setting it to 3
#'   for all callers on 2026-09-01 (456d8329) dropped
#'   \code{07_train_psr_model.R}'s skill coverage from 100.0% to 84.7%: the
#'   trimmed players still have player-match rows, so they matched no skill row,
#'   and step 07 imputes missing skills to 0 -- which attenuates every
#'   coefficient. That commit's claim that "every consumer joins on
#'   (player_id, exact date), so the dropped rows were never read" was wrong;
#'   step 07 reads exactly those rows. Its coverage guard caught it.
#' @param stream_dir If supplied, write each date's full (uncoverage-filtered)
#'   snapshot to \code{file.path(stream_dir, "<date>.rds")} as soon as it's
#'   computed, freeing it from R's memory immediately, instead of
#'   accumulating all dates in a single in-memory list (default \code{NULL} =
#'   old in-memory behaviour, unchanged). This is a MEMORY lever, orthogonal to
#'   \code{output_min_w90} -- it changes WHERE full-coverage results live, not
#'   WHICH rows exist, so it carries none of \code{output_min_w90}'s coverage
#'   risk. Added 2026-09-04: at full multi-season history (~684 weekly dates x
#'   ~47k players x ~142 stats), the in-memory list alone peaks at 70GB+,
#'   which does not reliably fit alongside other load on a shared machine (two
#'   observed OOM near-misses the same night). \code{stream_dir} bounds peak
#'   memory to roughly one date's snapshot regardless of history length. The
#'   directory is NOT cleaned up by this function on success -- the caller owns
#'   that (orphaned chunks from a previous run ARE cleared at entry, see below).
#'
#'   \strong{Do not point two concurrent runs at the same \code{stream_dir}.}
#'   For resume to work the caller must pass a STABLE path (a
#'   \code{tempfile()} is unique per R session and would never be found again),
#'   which means two overlapping invocations would share one checkpoint and
#'   clobber each other's state. `07_train_psr_model.R`'s outfield and GK
#'   paths deliberately use two different directories for this reason; an
#'   accidental double-dispatch of the whole script is the case to avoid.
#' @param source_fingerprint Optional caller-supplied value folded into the
#'   checkpoint fingerprint -- e.g. \code{file.mtime()}/\code{file.size()} of
#'   the file \code{match_stats} was read from. The count-based fingerprint
#'   cannot see a data change that preserves n_rows/n_players/n_dates and the
#'   date sum; passing this closes most of that gap for a few bytes. Optional
#'   because not every caller has a single source file.
#' @param keep_players Optional data.frame/data.table whose first two columns are
#'   \code{date} and \code{player_id}, restricting each date's OUTPUT to the
#'   players a caller actually needs. The running sums still cover every player
#'   (they must, for the decay recurrence to stay correct) — only the returned
#'   snapshot is narrowed, before the table is built. Without it an as-of run
#'   over N dates returns N x 46,044 rows. Note chunking the call is NOT an
#'   alternative: this function deep-copies \code{match_stats} on entry, so
#'   chunking pays that copy once per chunk instead of once in total.
#' @param as_of If \code{TRUE}, reproduce \code{estimate_player_skills()}'s
#'   per-date view of the data instead of the full-history view (default
#'   \code{FALSE}, which is what step 07's training relies on and is left
#'   unchanged). Two things differ between the modes:
#'   \itemize{
#'     \item \strong{Position.} Default: each player's modal position group and
#'       the position-scaled prior centre are fixed from ALL matches, including
#'       ones after the snapshot date. \code{as_of = TRUE}: both come from
#'       matches strictly before that date (counts carried forward date to
#'       date), and a player whose only appearances so far are as a substitute
#'       gets \code{primary_position = NA} and the un-scaled global prior,
#'       exactly like the single-date estimator.
#'     \item \strong{Population.} Default: every player in \code{match_stats}
#'       is returned at every date (players who debut later come back with
#'       \code{weighted_90s = 0}). \code{as_of = TRUE}: only players with at
#'       least one match before the date, like the single-date estimator.
#'   }
#'   \code{player_name} is still the player's first name over the whole data in
#'   both modes (the single-date estimator takes the first name before the
#'   date; the two only differ for a player whose name changes in the source).
#'   The use case is a full snapshot rebuild (step 08b), where the batch
#'   estimator's running sums are far cheaper than refiltering all history at
#'   every date. Resuming a checkpoint also restores the position counts, and a
#'   checkpoint from a non-\code{as_of} run is rejected (fingerprint).
#'   \code{as_of = TRUE} requires cached \code{position_multipliers} in
#'   \code{decay_params} and stops without them, since computing them here
#'   would use matches after each date. Without cached \code{prior_centers}
#'   each date's centres come from the matches before it (running sums), as
#'   \code{estimate_player_skills()} does; a partial set still stops.
#' @param verbose Print progress (default TRUE).
#'
#' @return Named list keyed by date string. Each element is a data.table (one
#'   row per player with skill columns) when \code{stream_dir} is
#'   \code{NULL}, or the file path it was streamed to (a length-1 character
#'   string) when \code{stream_dir} is supplied -- use
#'   \code{.read_skill_chunk()} to transparently handle either case.
#' @keywords internal
.estimate_prematch_skills_batch <- function(match_stats, ref_dates,
                                            decay_params = NULL,
                                            min_weighted_90s = 3,
                                            keep_players = NULL,
                                            output_min_w90 = 0,
                                            stream_dir = NULL,
                                            source_fingerprint = NULL,
                                            as_of = FALSE,
                                            verbose = TRUE) {
  if (!is.null(stream_dir) && !dir.exists(stream_dir)) {
    dir.create(stream_dir, recursive = TRUE)
  }
  checkpoint_path <- if (!is.null(stream_dir)) file.path(stream_dir, "_checkpoint.rds") else NULL
  # Self-clean orphaned chunks. A checkpoint is deleted the moment the batch
  # completes, so chunks present WITHOUT one are leftovers from a run that
  # finished the batch and then died (or stopped) before its caller consumed
  # them -- stale, never resumable, and safe to clear. Chunks WITH a
  # checkpoint are live resume state and are never touched here.
  if (!is.null(stream_dir) && !file.exists(checkpoint_path)) {
    stale <- list.files(stream_dir, pattern = "\\.rds$", full.names = TRUE)
    if (length(stale) > 0) {
      if (verbose) {
        progress_msg(sprintf("Clearing %d orphaned skill chunk(s) from a prior run (no checkpoint present)",
                              length(stale)))
      }
      unlink(stale)
    }
  }
  if (is.null(decay_params)) decay_params <- get_default_decay_params()
  # keep_players: optional data.frame(date, player_id) restricting each date's
  # OUTPUT to the players a caller actually needs. The running sums still cover
  # every player (they must, for the decay recurrence to be correct) -- only the
  # returned snapshot is narrowed. Without it an as-of run over N dates returns
  # N x 46,044 rows, which is what drove a 100+ minute serialization and 1.7GB
  # free RAM on 2026-09-01. Chunking the call is the WRONG fix: the function
  # deep-copies match_stats on entry, so chunking pays that copy once per chunk.
  if (!is.null(keep_players)) {
    keep_players <- data.table::as.data.table(keep_players)
    data.table::setnames(keep_players, names(keep_players)[1:2], c("date", "player_id"))
    keep_players[, date := as.Date(date)]
    data.table::setkey(keep_players, date)
  }

  ref_dates <- sort(unique(as.Date(ref_dates)))
  n_dates <- length(ref_dates)
  results <- vector("list", n_dates)
  failed_dates <- character(0)  # R137
  names(results) <- as.character(ref_dates)

  if (verbose) {
    progress_msg(sprintf("Estimating pre-match skills at %d dates (%s to %s)",
                          n_dates, ref_dates[1], ref_dates[n_dates]))
  }

  # === PRE-COMPUTE SHARED STATE ===
  # Avoid copying all ~150 stat columns of match_stats (3.2+ GB on GHA):
  # hold a single integer date-sort index `ord` and slice stat columns lazily
  # per date window. Caller's match_stats is never mutated.
  n_rows <- nrow(match_stats)
  avail_names <- names(match_stats)
  raw_dates <- match_stats[["match_date"]]
  if (!inherits(raw_dates, "Date")) raw_dates <- as.Date(raw_dates)
  ord <- order(raw_dates, na.last = FALSE)
  dt_dates <- raw_dates[ord]
  rm(raw_dates)

  dt_pid <- match_stats[["player_id"]][ord]
  dt_pname <- match_stats[["player_name"]][ord]
  dt_pos <- if ("position" %in% avail_names) match_stats[["position"]][ord] else rep(NA_character_, n_rows)
  dt_tmins <- match_stats[["total_minutes"]][ord]

  .slice_num0 <- function(vec, idx) {
    v <- vec[idx]
    if (!is.numeric(v)) v <- as.numeric(v)
    na_i <- which(is.na(v))
    if (length(na_i) > 0L) v[na_i] <- 0
    v
  }

  # Auto-detect stat columns via the ONE shared detector (catches _p90 AND
  # _per90 xMetrics rates + registered skill cols). See .detect_skill_stat_cols.
  eff_map <- .classify_skill_stats()
  stat_cols <- .detect_skill_stat_cols(match_stats)
  eff_cols <- intersect(names(eff_map), avail_names)  # subset needing denominators

  if (length(stat_cols) == 0) {
    cli::cli_warn("No stat columns found in match_stats.")
    return(list())
  }

  # Resolve lambda per stat
  stat_lambdas <- vapply(stat_cols, function(sc) {
    .resolve_lambda(sc, decay_params, eff_map)
  }, numeric(1))

  # as_of promises the single-date estimator's view, which takes position multipliers and prior
  # centres from the pre-date slice. Without the cached ones in decay_params, the batch path below
  # would compute both from the WHOLE of match_stats: a lookahead in every prior centre.
  if (as_of && is.null(decay_params$position_multipliers)) {
    cli::cli_abort(c(
      "{.code as_of = TRUE} needs {.field position_multipliers} in {.arg decay_params}.",
      "i" = "Without them they would come from all of {.arg match_stats}, including matches after each date.",
      "i" = "Load them as step 08b does (the cached skills step 02b output)."))
  }
  # No cached prior_centers: compute each date's centres from the matches before it, as
  # estimate_player_skills() does on its pre-date slice (predictions step 02b passes no
  # centres, panna#442). Running minutes-weighted sums, updated as the cursor moves.
  centres_asof <- as_of && is.null(decay_params$prior_centers)
  # A partial cache leaks the same way: .stat_grand_means() fills any stat missing from
  # prior_centers with its mean over the whole of match_stats.
  if (as_of && !centres_asof) {
    no_centre <- setdiff(stat_cols, names(decay_params$prior_centers))
    if (length(no_centre)) {
      cli::cli_abort(c(
        "{.code as_of = TRUE}: {.field prior_centers} has no centre for {length(no_centre)} stat{?s}: {.val {head(no_centre, 5)}}.",
        "i" = "Their centres would come from all of {.arg match_stats}, including matches after each date.",
        "i" = "Rebuild the cached centres (skills step 02b) so they cover every estimated stat."))
    }
  }

  # Position multipliers & grand means -- compute once.
  # When as_of = TRUE, player_pos is unused (positions accumulate incrementally
  # from raw `position`) and cached position_multipliers are already verified above.
  # When centres_asof = TRUE, grand_means is overwritten on the first non-empty
  # date from running sums, so skip the full-table scan (~1.9 GB on GHA).
  pos_multipliers <- .resolve_position_multipliers(decay_params, match_stats, stat_cols)

  if (!as_of) {
    pos_dt <- data.table::data.table(player_id = dt_pid, position = dt_pos)
    pos_dt <- .resolve_positions(pos_dt)
    player_pos <- .modal_pos_group(pos_dt)
    rm(pos_dt)
  }

  grand_means <- if (centres_asof) {
    stats::setNames(numeric(length(stat_cols)), stat_cols)
  } else {
    .stat_grand_means(
      list(total_minutes = dt_tmins), stat_cols, decay_params$prior_centers,
      take = function(sc) match_stats[[sc]][ord],
      available = avail_names, gc_every = 20L
    )
  }

  # Pre-compute minutes/90
  dt_mins90 <- data.table::fifelse(is.na(dt_tmins), 0, as.numeric(dt_tmins) / 90)

  # Check denominator column availability for efficiency stats (skip missing);
  # denominators are sliced per date window instead of holding full-length copies.
  .has_denom_cols <- function(spec) {
    if (grepl("\\+", spec)) {
      any(strsplit(spec, "\\+")[[1]] %in% avail_names)
    } else {
      spec %in% avail_names
    }
  }
  skip_stats <- character(0)
  for (sc in eff_cols) {
    if (sc %in% names(eff_map) && !.has_denom_cols(eff_map[[sc]])) {
      skip_stats <- c(skip_stats, sc)
    }
  }
  if (length(skip_stats) > 0) {
    stat_cols <- setdiff(stat_cols, skip_stats)
    stat_lambdas <- stat_lambdas[stat_cols]
    if (verbose) {
      progress_msg(sprintf("  Skipped %d stats (missing denominators): %s",
                            length(skip_stats), paste(skip_stats, collapse = ", ")))
    }
  }

  # Classify stats
  rate_stats <- setdiff(stat_cols, names(eff_map))
  eff_stats <- intersect(stat_cols, names(eff_map))
  unique_lambdas <- unique(stat_lambdas)
  rate_lam <- decay_params$rate

  # Prior strengths per stat
  stat_prior_strengths <- vapply(stat_cols, function(sc) {
    .resolve_prior_strength(sc, decay_params, sc %in% names(eff_map))
  }, numeric(1))

  # Build player index: integer mapping for rowsum()
  all_player_ids <- sort(unique(dt_pid))
  n_players <- length(all_player_ids)
  pid_int <- match(dt_pid, all_player_ids)  # integer index per row
  pname_lookup <- dt_pname[match(all_player_ids, dt_pid)]
  rm(dt_pid, dt_pname)

  # Pre-compute position-specific prior centers per player (constant across dates)
  # as_of: start from "no player has a position yet" (all NA); the loop below
  # fills positions in from the matches seen so far.
  player_pg <- if (as_of) {
    rep(NA_character_, n_players)
  } else {
    player_pos$pos_group[match(all_player_ids, player_pos$player_id)]
  }

  # Rate stat priors: alpha0 matrix (n_players x n_rate_stats)
  rate_alpha0 <- matrix(0, nrow = n_players, ncol = length(rate_stats))
  colnames(rate_alpha0) <- rate_stats
  for (ci in seq_along(rate_stats)) {
    sc <- rate_stats[ci]
    ps <- stat_prior_strengths[sc]
    gm <- grand_means[sc]
    pm_lookup <- if (sc %in% names(pos_multipliers)) pos_multipliers[[sc]] else NULL
    a0 <- .position_prior_center(gm, pm_lookup, player_pg)
    rate_alpha0[, ci] <- pmax(a0 * ps, 1e-4)
  }

  # Efficiency stat priors: mu0 per stat (n_players vector each)
  eff_mu0 <- list()
  for (sc in eff_stats) {
    gm <- grand_means[sc]
    pm_lookup <- if (sc %in% names(pos_multipliers)) pos_multipliers[[sc]] else NULL
    m0 <- .position_prior_center(gm, pm_lookup, player_pg)
    eff_mu0[[sc]] <- pmax(pmin(m0, 1 - 1e-6), 1e-6)
  }

  # as_of state: running position counts (player x position group), the
  # position currently assigned to each player, and which players have any
  # match before the current date. Ties go to the first group in sorted order,
  # which is what table()/which.max() does in .modal_pos_group().
  if (as_of) {
    raw_pg <- .simplify_position(dt_pos)
    pos_levels <- sort(unique(raw_pg[!is.na(raw_pg)]))
    raw_pg_int <- match(raw_pg, pos_levels)
    rm(raw_pg)
    pos_cnt <- matrix(0, nrow = n_players, ncol = length(pos_levels))
    cur_pg <- rep(NA_character_, n_players)
    seen <- logical(n_players)
  }
  rm(dt_pos)

  # Player position lookup aligned to all_player_ids
  ppos_lookup <- player_pg

  if (verbose) {
    progress_msg(sprintf("  Pre-computed: %d stats (%d rate + %d eff), %d lambdas, %d players",
                          length(stat_cols), length(rate_stats), length(eff_stats),
                          length(unique_lambdas), n_players))
  }

  # === INCREMENTAL CUMULATIVE APPROACH ===
  #
  # Key insight: for exponential decay weights,
  #   w_num_D' = exp(-lam * delta) * w_num_D + sum_{new rows} contribution
  # So we maintain running sums and only add new data at each step.

  # Group rate stats by lambda for shared running sums
  rate_by_lambda <- split(rate_stats, stat_lambdas[rate_stats])
  eff_by_lambda <- split(eff_stats, stat_lambdas[eff_stats])

  # Initialize running sum accumulators per lambda group
  # For rate stats: w_num (n_players x n_cols), w_den (n_players x 1)
  # For eff stats: w_num and w_den per stat (n_players x 1 each)

  run_rate <- list()
  for (lam_key in names(rate_by_lambda)) {
    cols <- rate_by_lambda[[lam_key]]
    run_rate[[lam_key]] <- list(
      w_num = matrix(0, nrow = n_players, ncol = length(cols),
                     dimnames = list(NULL, cols)),
      w_den = numeric(n_players)  # shared denominator for rate stats
    )
  }

  run_eff <- list()
  for (sc in eff_stats) {
    run_eff[[sc]] <- list(w_num = numeric(n_players), w_den = numeric(n_players))
  }

  # Running weighted 90s (uses rate lambda)
  run_w90 <- numeric(n_players)

  # Track cursor: which rows have been incorporated
  prev_date <- ref_dates[1]  # will be adjusted
  cursor <- 0L  # index into dt -- rows 1:cursor have been processed

  # Vectors we'll index repeatedly (dt_dates and dt_mins90 already extracted above)
  dt_pid_int <- pid_int

  # Running prior-centre sums (centres_asof only): sum(stat x minutes) and
  # sum(minutes) over the rows before the current date, NA treated as 0 exactly
  # as .stat_grand_means() does.
  if (centres_asof) {
    dt_wts <- data.table::fifelse(is.na(dt_tmins), 0, as.numeric(dt_tmins))
    cum_w <- 0
    cum_vw <- stats::setNames(numeric(length(stat_cols)), stat_cols)
  }
  rm(dt_tmins)

  # Pre-compute cursor positions for all ref_dates (vectorized binary search)
  # cursor_positions[i] = number of rows in dt with match_date < ref_dates[i]
  dt_dates_num <- as.numeric(dt_dates)
  ref_dates_num <- as.numeric(ref_dates)
  # findInterval returns last index where dt_dates_num <= x
  # We want strict < so subtract a small epsilon (dates are integers, 0.5 works)
  cursor_positions <- findInterval(ref_dates_num - 0.5, dt_dates_num)

  cursor <- 0L

  # === RESUME FROM CHECKPOINT, if one exists and matches this exact run ===
  # A fingerprint of the inputs (not the data itself -- too expensive to hash
  # 8.9M rows) guards against silently resuming a checkpoint from a DIFFERENT
  # match_stats/ref_dates/decay_params than this call is using; a mismatch
  # falls back to a full restart rather than risk building on wrong state.
  resume_from <- 1L
  # decay_params is embedded WHOLE (it's a small list of scalars + per-stat
  # lookups, a few KB) rather than summarised: resuming a checkpoint built
  # under different decay settings would splice two different computations
  # together silently -- the running sums up to the resume point would carry
  # the OLD decay while every date after it uses the NEW one, with no error
  # and no visible symptom. Counts alone can't see that (decay_params doesn't
  # change n_rows/n_players/n_dates), which is exactly why they aren't enough.
  fingerprint <- list(n_rows = n_rows, n_players = n_players, n_dates = n_dates,
                      ref_dates_sum = sum(ref_dates_num),
                      min_weighted_90s = min_weighted_90s,
                      output_min_w90 = output_min_w90,
                      decay_params = decay_params,
                      source_fingerprint = source_fingerprint)
  # Only added when TRUE so default-mode fingerprints (and any checkpoint a
  # default run is mid-way through) are unchanged.
  if (as_of) fingerprint$as_of <- TRUE
  if (centres_asof) fingerprint$centres_asof <- TRUE
  if (!is.null(checkpoint_path) && file.exists(checkpoint_path)) {
    cp <- tryCatch(readRDS(checkpoint_path), error = function(e) {
      # A truncated/corrupt RDS (e.g. from a killed process -- exactly the
      # scenario this checkpoint feature exists to survive) previously fell
      # through to the SAME "starting fresh" path as a fingerprint-mismatched
      # checkpoint, but silently: the `!is.null(cp)` guard below only logs
      # when readRDS() succeeded, so a read failure printed nothing at any
      # verbosity, hiding exactly why an expensive job restarted from scratch
      # (silent-failure-hunter finding, panna#F1 PR, 2026-09-11).
      if (verbose) {
        progress_msg(sprintf("Checkpoint unreadable (%s) -- starting fresh.",
                              conditionMessage(e)))
      }
      NULL
    })
    if (.psr_checkpoint_usable(cp, fingerprint, n_dates)) {
      run_rate <- cp$run_rate
      run_eff <- cp$run_eff
      run_w90 <- cp$run_w90
      cursor <- cp$cursor
      if (as_of) {
        pos_cnt <- cp$pos_cnt
        cur_pg <- cp$cur_pg
        seen <- cp$seen
        rate_alpha0 <- cp$rate_alpha0
        eff_mu0 <- cp$eff_mu0
      }
      if (centres_asof) {
        cum_w <- cp$cum_w
        cum_vw <- cp$cum_vw
        grand_means <- cp$grand_means
      }
      resume_from <- cp$i + 1L
      for (k in seq_len(cp$i)) {
        chunk_path <- file.path(stream_dir, paste0(as.character(ref_dates[k]), ".rds"))
        if (file.exists(chunk_path)) results[[k]] <- chunk_path
      }
      if (verbose) {
        progress_msg(sprintf("Resuming from checkpoint: %d/%d dates already done", cp$i, n_dates))
      }
    } else if (!is.null(cp) && verbose) {
      progress_msg(sprintf("Checkpoint found but unusable: %s -- starting fresh.",
                            .psr_checkpoint_reject_reason(cp, fingerprint, n_dates)))
    }
  }

  for (i in seq_len(n_dates)) {
    if (i < resume_from) next  # already done, restored from checkpoint above
    rd <- ref_dates[i]

    if (verbose && (i %% 50 == 0 || i == 1 || i == n_dates || i == resume_from)) {
      progress_msg(sprintf("  Date %d/%d: %s", i, n_dates, rd))
    }

    # Collect into a local and store with results[i] <- list(val): assigning
    # NULL via results[[i]] DELETES the slot, shifting every later snapshot
    # one place left under the wrong date's name (review R044).
    prev_cursor <- cursor
    val <- tryCatch({
      new_cursor <- cursor_positions[i]

      # Skip dates with no prior data (use NULL, not return() -- we're in tryCatch)
      if (new_cursor == 0) {
        NULL
      } else {

      new_rows <- if (new_cursor > cursor) (cursor + 1L):new_cursor else integer(0)
      has_new <- length(new_rows) > 0
      idx_rows <- if (has_new) ord[new_rows] else integer(0)

      # Days between this ref_date and the previous one (for decay of existing sums)
      if (i == 1) {
        delta_days <- 0  # no previous sums to decay
      } else {
        delta_days <- as.numeric(rd - ref_dates[i - 1L])
      }

      # --- Update running sums ---
      # Step 1: Decay existing sums by exp(-lam * delta_days)
      # Step 2: Add contributions from new rows

      # Rate stats (grouped by lambda)
      for (lam_key in names(rate_by_lambda)) {
        lam <- as.numeric(lam_key)
        cols <- rate_by_lambda[[lam_key]]
        rs <- run_rate[[lam_key]]

        # Decay existing
        if (i > 1 && delta_days > 0) {
          decay_factor <- exp(-lam * delta_days)
          rs$w_num <- rs$w_num * decay_factor
          rs$w_den <- rs$w_den * decay_factor
        }

        # Add new rows
        if (has_new) {
          new_pid <- dt_pid_int[new_rows]
          # Days from each new match to THIS ref_date
          new_days <- as.numeric(rd - dt_dates[new_rows])
          new_w <- exp(-lam * new_days)
          new_w_mins <- new_w * dt_mins90[new_rows]

          # Denominator: rowsum of w * mins_90 by player
          den_contrib <- rowsum(new_w_mins, new_pid, reorder = FALSE)
          den_players <- as.integer(rownames(den_contrib))
          rs$w_den[den_players] <- rs$w_den[den_players] + den_contrib[, 1]

          # Numerator: process in 20-column blocks, pre-multiplying by new_w_mins
          # per column to avoid allocating two full n_new x n_cols matrices (~1.3 GB
          # peak spike at late-season dates on 16 GB runners).
          block_sz <- 20L
          n_cols <- length(cols)
          n_new <- length(new_rows)
          for (b_start in seq.int(1L, n_cols, by = block_sz)) {
            b_end <- min(b_start + block_sz - 1L, n_cols)
            b_idx <- b_start:b_end
            stat_mat <- matrix(0, nrow = n_new, ncol = length(b_idx))
            for (k in seq_along(b_idx)) {
              stat_mat[, k] <- .slice_num0(match_stats[[cols[b_idx[k]]]], idx_rows) * new_w_mins
            }
            num_contrib <- rowsum(stat_mat, new_pid, reorder = FALSE)
            rs$w_num[den_players, b_idx] <-
              rs$w_num[den_players, b_idx, drop = FALSE] + num_contrib
          }
          rm(stat_mat, num_contrib)
        }

        run_rate[[lam_key]] <- rs
      }

      # Efficiency stats
      for (sc in eff_stats) {
        lam <- stat_lambdas[sc]
        rs <- run_eff[[sc]]

        if (i > 1 && delta_days > 0) {
          decay_factor <- exp(-lam * delta_days)
          rs$w_num <- rs$w_num * decay_factor
          rs$w_den <- rs$w_den * decay_factor
        }

        if (has_new) {
          new_pid <- dt_pid_int[new_rows]
          new_days <- as.numeric(rd - dt_dates[new_rows])
          new_w <- exp(-lam * new_days)
          denom_spec <- eff_map[[sc]]
          if (grepl("\\+", denom_spec)) {
            parts <- strsplit(denom_spec, "\\+")[[1]]
            new_denom <- rep(0, length(idx_rows))
            for (p in parts) {
              if (p %in% avail_names) {
                new_denom <- new_denom + .slice_num0(match_stats[[p]], idx_rows)
              }
            }
          } else {
            new_denom <- .slice_num0(match_stats[[denom_spec]], idx_rows)
          }

          num_v <- new_w * .slice_num0(match_stats[[sc]], idx_rows) * new_denom
          den_v <- new_w * new_denom

          num_contrib <- rowsum(num_v, new_pid, reorder = FALSE)
          den_contrib <- rowsum(den_v, new_pid, reorder = FALSE)
          rp <- as.integer(rownames(num_contrib))
          rs$w_num[rp] <- rs$w_num[rp] + num_contrib[, 1]
          rs$w_den[rp] <- rs$w_den[rp] + den_contrib[, 1]
        }

        run_eff[[sc]] <- rs
      }

      # Weighted 90s (rate lambda)
      if (i > 1 && delta_days > 0) {
        run_w90 <- run_w90 * exp(-rate_lam * delta_days)
      }
      if (has_new) {
        new_pid <- dt_pid_int[new_rows]
        new_days <- as.numeric(rd - dt_dates[new_rows])
        w90_v <- exp(-rate_lam * new_days) * dt_mins90[new_rows]
        w90_contrib <- rowsum(w90_v, new_pid, reorder = FALSE)
        rp <- as.integer(rownames(w90_contrib))
        run_w90[rp] <- run_w90[rp] + w90_contrib[, 1]
      }

      cursor <- new_cursor

      # --- as_of: carry position counts forward and re-centre changed priors ---
      if (as_of && has_new) {
        new_pid <- dt_pid_int[new_rows]
        seen[new_pid] <- TRUE
        g <- raw_pg_int[new_rows]
        ok <- !is.na(g)
        if (any(ok)) {
          onehot <- matrix(0, nrow = sum(ok), ncol = length(pos_levels))
          onehot[cbind(seq_len(sum(ok)), g[ok])] <- 1
          pc <- rowsum(onehot, new_pid[ok], reorder = FALSE)
          ch <- as.integer(rownames(pc))
          pos_cnt[ch, ] <- pos_cnt[ch, ] + pc
          new_pg <- pos_levels[max.col(pos_cnt[ch, , drop = FALSE], ties.method = "first")]
          old_pg <- cur_pg[ch]
          differs <- is.na(old_pg) != is.na(new_pg) |
            (!is.na(old_pg) & !is.na(new_pg) & old_pg != new_pg)
          moved <- ch[differs]
          if (length(moved) > 0) {
            cur_pg[moved] <- new_pg[differs]
            pg_m <- cur_pg[moved]
            for (ci in seq_along(rate_stats)) {
              sc <- rate_stats[ci]
              pm_lookup <- if (sc %in% names(pos_multipliers)) pos_multipliers[[sc]] else NULL
              a0 <- .position_prior_center(grand_means[sc], pm_lookup, pg_m)
              rate_alpha0[moved, ci] <- pmax(a0 * stat_prior_strengths[sc], 1e-4)
            }
            for (sc in eff_stats) {
              pm_lookup <- if (sc %in% names(pos_multipliers)) pos_multipliers[[sc]] else NULL
              m0 <- .position_prior_center(grand_means[sc], pm_lookup, pg_m)
              eff_mu0[[sc]][moved] <- pmax(pmin(m0, 1 - 1e-6), 1e-6)
            }
          }
        }
      }

      # --- centres_asof: move the prior centres to the rows seen so far, and
      # re-centre every player's prior (the centre is shared, so all move). ---
      if (centres_asof && has_new) {
        w_new <- dt_wts[new_rows]
        cum_w <- cum_w + sum(w_new)
        for (sc in stat_cols) {
          cum_vw[sc] <- cum_vw[sc] + sum(.slice_num0(match_stats[[sc]], idx_rows) * w_new)
        }
        grand_means[stat_cols] <- if (cum_w > 0) cum_vw[stat_cols] / cum_w else 0
        for (ci in seq_along(rate_stats)) {
          sc <- rate_stats[ci]
          pm_lookup <- if (sc %in% names(pos_multipliers)) pos_multipliers[[sc]] else NULL
          a0 <- .position_prior_center(grand_means[sc], pm_lookup, cur_pg)
          rate_alpha0[, ci] <- pmax(a0 * stat_prior_strengths[sc], 1e-4)
        }
        for (sc in eff_stats) {
          pm_lookup <- if (sc %in% names(pos_multipliers)) pos_multipliers[[sc]] else NULL
          m0 <- .position_prior_center(grand_means[sc], pm_lookup, cur_pg)
          eff_mu0[[sc]] <- pmax(pmin(m0, 1 - 1e-6), 1e-6)
        }
      }

      # --- Compute posteriors from running sums ---

      # Rate stats
      rate_skill_mat <- matrix(0, nrow = n_players, ncol = length(rate_stats))
      colnames(rate_skill_mat) <- rate_stats
      col_offset <- 0
      for (lam_key in names(rate_by_lambda)) {
        cols <- rate_by_lambda[[lam_key]]
        rs <- run_rate[[lam_key]]
        for (ci in seq_along(cols)) {
          sc <- cols[ci]
          ps <- stat_prior_strengths[sc]
          si <- match(sc, rate_stats)
          rate_skill_mat[, si] <- (rate_alpha0[, si] + rs$w_num[, ci]) /
                                   (ps + rs$w_den)
        }
      }

      # Efficiency stats
      eff_skill_vals <- list()
      for (sc in eff_stats) {
        ps <- stat_prior_strengths[sc]
        rs <- run_eff[[sc]]
        eff_skill_vals[[sc]] <- (eff_mu0[[sc]] * ps + rs$w_num) / (ps + rs$w_den)
      }

      # --- Build result data.table ---
      # Narrow to the requested rows BEFORE constructing the table: building the
      # full n_players x n_stats frame and subsetting afterwards still allocates
      # it, which is the whole cost we are avoiding.
      # NB min_weighted_90s is NOT applied here for the full-population
      # (keep_players = NULL) case -- per its own docstring it is a
      # regression/shrinkage threshold, not an inclusion gate; output_min_w90
      # is the caller's actual row-count lever. Gating on it here silently
      # dropped ~15-18% of player-matches in every era once this narrowing was
      # added (2026-09-12, 273d5cf0) -- training callers pass output_min_w90=0
      # expecting every player back, shrunk toward the prior, not omitted.
      sel <- if (is.null(keep_players)) {
        if (as_of) which(seen) else seq_len(n_players)
      } else {
        # Same rule as above: narrow to the requested players only, don't
        # ALSO drop explicitly-requested players for having thin history --
        # a caller who names a player wants that player's (possibly heavily
        # shrunk-toward-prior) estimate back, not a silent omission.
        want <- keep_players[.(rd), player_id, nomatch = 0L]
        idx <- match(want, all_player_ids)
        idx[!is.na(idx)]
      }
      if (length(sel) == 0L) {
        NULL
      } else {

      result <- data.table::data.table(
        player_id = all_player_ids[sel],
        player_name = pname_lookup[sel],
        primary_position = if (as_of) cur_pg[sel] else ppos_lookup[sel],
        date = rd,
        weighted_90s = run_w90[sel]
      )

      for (ci in seq_along(rate_stats)) {
        data.table::set(result, j = rate_stats[ci], value = rate_skill_mat[sel, ci])
      }
      for (sc in eff_stats) {
        data.table::set(result, j = sc, value = eff_skill_vals[[sc]][sel])
      }

      if (output_min_w90 > 0) result[weighted_90s >= output_min_w90] else result
      }
      }  # end else (has prior data)
    },
    error = function(e) {
      # R137: always say so -- a failed date used to vanish unless verbose.
      message(sprintf("  skills batch: date %s FAILED: %s", rd, conditionMessage(e)))
      failed_dates <<- c(failed_dates, as.character(rd))
      NULL
    })

    # Streaming mode: write this date's full snapshot to disk immediately and
    # replace the in-memory copy with its path, so peak memory stays bounded
    # to ~one date's snapshot regardless of how many ref_dates there are. See
    # the stream_dir docs above -- this is unrelated to output_min_w90 and
    # carries none of its coverage risk (every row is still written, just not
    # all kept in RAM at once).
    if (!is.null(stream_dir) && !is.null(val)) {
      chunk_path <- file.path(stream_dir, paste0(as.character(rd), ".rds"))
      saveRDS(val, chunk_path)
      val <- chunk_path
    }
    results[i] <- list(val)
    if ((cursor - prev_cursor) >= 50000L) gc(verbose = FALSE)

    # Checkpoint the running-sum state every 25 dates, so a kill mid-run loses
    # at most ~25 dates of recomputation rather than the whole history. Cheap
    # relative to a single date's own cost (a few small matrices/vectors, not
    # the ~47k-player-wide result table).
    if (!is.null(checkpoint_path) && i %% 25 == 0) {
      cp_state <- list(fingerprint = fingerprint, run_rate = run_rate, run_eff = run_eff,
                       run_w90 = run_w90, cursor = cursor, i = i)
      if (as_of) {
        cp_state <- c(cp_state, list(pos_cnt = pos_cnt, cur_pg = cur_pg, seen = seen,
                                     rate_alpha0 = rate_alpha0, eff_mu0 = eff_mu0))
      }
      if (centres_asof) {
        cp_state <- c(cp_state, list(cum_w = cum_w, cum_vw = cum_vw, grand_means = grand_means))
      }
      saveRDS(cp_state, checkpoint_path)
    }
  }

  if (!is.null(checkpoint_path) && file.exists(checkpoint_path)) unlink(checkpoint_path)

  if (length(failed_dates) > 0) {
    message(sprintf("skills batch: %d of %d date(s) FAILED and are missing from the output: %s%s",
                    length(failed_dates), length(results),
                    paste(utils::head(failed_dates, 5), collapse = ", "),
                    if (length(failed_dates) > 5) ", ..." else ""))
  }

  # Drop NULLs
  out <- results[!vapply(results, is.null, logical(1))]
  attr(out, "failed_dates") <- failed_dates
  out
}


#' Read a pre-match skill snapshot, transparently handling streamed chunks
#'
#' \code{.estimate_prematch_skills_batch(stream_dir = )} returns a file path
#' (character length-1) in place of each data.table element. Callers that
#' need to work with either mode (streaming or the old in-memory list) should
#' route every read through this helper rather than assuming the element is
#' already a data.table.
#'
#' @param x One element of \code{.estimate_prematch_skills_batch()}'s
#'   returned list: either a data.table/data.frame (in-memory mode) or a
#'   length-1 character file path (streaming mode). \code{NULL} passes
#'   through unchanged.
#' @return The data.table for that date, or \code{NULL}.
#' @keywords internal
.read_skill_chunk <- function(x) {
  if (is.null(x)) return(NULL)
  if (is.character(x) && length(x) == 1L) return(readRDS(x))
  x
}


#' Decide whether a loaded checkpoint may be resumed from
#'
#' Split out of \code{.estimate_prematch_skills_batch()} so the decision that
#' gates resuming can be tested directly -- accepting a checkpoint built from
#' DIFFERENT inputs silently splices two computations together (running sums
#' from one set of inputs, later dates from another) with no error and no
#' visible symptom, so this is the single most consequential branch in the
#' streaming/resume path.
#'
#' @param cp The deserialized checkpoint (or \code{NULL} if it was missing or
#'   unreadable).
#' @param fingerprint The fingerprint computed for the CURRENT call.
#' @param n_dates Number of ref_dates in the current call, used to reject a
#'   checkpoint whose recorded position can't apply to this run.
#' @return \code{TRUE} only if the checkpoint is structurally complete and
#'   its fingerprint matches exactly.
#' @keywords internal
.psr_checkpoint_usable <- function(cp, fingerprint, n_dates) {
  isTRUE(.psr_checkpoint_reject_reason(cp, fingerprint, n_dates) == "")
}


#' Why a checkpoint was rejected (empty string = usable)
#'
#' Split from \code{.psr_checkpoint_usable()} so a resume failure logs the
#' ACTUAL reason. The message used to say "fingerprint mismatch"
#' unconditionally, which is misleading when the real cause was a truncated
#' checkpoint or an out-of-range position -- exactly the situation where
#' someone reading the log is trying to work out why a long run restarted
#' from scratch.
#'
#' @inheritParams .psr_checkpoint_usable
#' @return Empty string if usable, else a short human-readable reason.
#' @keywords internal
.psr_checkpoint_reject_reason <- function(cp, fingerprint, n_dates) {
  if (is.null(cp) || !is.list(cp)) return("unreadable or not a list")
  required <- c("fingerprint", "run_rate", "run_eff", "run_w90", "cursor", "i")
  missing <- setdiff(required, names(cp))
  if (length(missing) > 0) {
    return(sprintf("incomplete (missing %s)", paste(missing, collapse = ", ")))
  }
  if (isTRUE(fingerprint$as_of)) {
    as_of_keys <- c("pos_cnt", "cur_pg", "seen", "rate_alpha0", "eff_mu0")
    missing_as_of <- setdiff(as_of_keys, names(cp))
    if (length(missing_as_of) > 0) {
      return(sprintf("incomplete (missing %s)", paste(missing_as_of, collapse = ", ")))
    }
  }
  if (isTRUE(fingerprint$centres_asof)) {
    missing_c <- setdiff(c("cum_w", "cum_vw", "grand_means"), names(cp))
    if (length(missing_c) > 0) {
      return(sprintf("incomplete (missing %s)", paste(missing_c, collapse = ", ")))
    }
  }
  if (!identical(cp$fingerprint, fingerprint)) {
    # Union of both key sets, not just the current fingerprint's: a field
    # present in one and absent in the other (e.g. a checkpoint written
    # before source_fingerprint existed) is exactly the case worth naming.
    keys <- union(names(fingerprint), names(cp$fingerprint))
    changed <- keys[!vapply(keys, function(k)
      identical(cp$fingerprint[[k]], fingerprint[[k]]), logical(1))]
    return(sprintf("inputs changed (%s)",
                   if (length(changed)) paste(changed, collapse = ", ") else "fingerprint differs"))
  }
  if (!is.numeric(cp$i) || length(cp$i) != 1L || is.na(cp$i)) {
    return("position is not a single non-NA number")
  }
  if (cp$i < 1L || cp$i > n_dates) {
    return(sprintf("position %s outside this run's 1..%d range", cp$i, n_dates))
  }
  ""
}


# ============================================================================
# Core PSR calculation
# ============================================================================

#' Calculate Player Skill Ratings (PSR)
#'
#' Computes PSR for each player by applying pre-trained glmnet coefficients to
#' individual player skill values. PSR represents each player's predicted
#' contribution to xG/goal differential based on their skill profile.
#'
#' @param skills A data.table/data.frame with player skill estimates,
#'   containing identity columns (\code{player_id}, \code{player_name}) and
#'   numeric skill columns matching the \code{stat_name} values in \code{coef_df}.
#' @param coef_df A data.frame with columns \code{stat_name} and \code{beta}.
#'   If an \code{sd} column is present, each skill is divided by its SD before
#'   multiplying by beta (i.e. the coefficients are on the standardized scale).
#'
#'   \strong{\code{sd} is deliberately the TEAM-SUM standard deviation from
#'   training, not a player-population sd (panna#167).} \code{07_train_psr_model.R}
#'   regresses match outcome on team-summed skill features
#'   (\eqn{X_{team,j} = \sum_{11 players} skill_j}), standardized by that sum's
#'   own sd. Since \eqn{\partial X_{team,j} / \partial(\text{one player's raw
#'   value}) = 1} exactly, the chain rule gives
#'   \eqn{\partial(\text{predicted margin}) / \partial(\text{player's raw
#'   value}_j) = \beta_j / sd_{team,j}} — which is exactly this function's
#'   \code{raw\_value / sd * beta} formula. This is the mathematically correct
#'   divisor for "marginal team-outcome effect of fielding a player with this
#'   stat profile" (the metric's documented purpose — see DECISIONS.md
#'   2026-07-20). Dividing by a player-population sd instead would answer a
#'   different, undefined question with a beta that was never fit for that
#'   scale, and was investigated and rejected as a "fix" — see panna#167 and
#'   \code{pannaverse/docs/plans/FABLE-167-PSV-PSR-SD-INVESTIGATION.md} for the
#'   full derivation, a face-validity audit (high-touch players like Busquets/
#'   Kimmich/Casemiro score correctly despite their signature stats carrying
#'   15-21x team-sum/player-sd ratios), and a collinearity diagnostic
#'   confirming those extreme ratios track feature collinearity in the
#'   team-sum training data, not a scale-mismatch defect.
#' @param center Logical. If TRUE (default), subtract the league mean so
#'   PSR = contribution above average player.
#'
#' @return A data.table with identity columns plus \code{psr_raw} and \code{psr}.
#'
#' @family psr
#' @export
calculate_psr <- function(skills, coef_df, center = TRUE) {
  dt <- data.table::as.data.table(skills)

  if (!all(c("stat_name", "beta") %in% names(coef_df))) {
    cli::cli_abort("{.arg coef_df} must have columns {.val stat_name} and {.val beta}")
  }

  # Filter to non-zero coefficients
  coef_df <- coef_df[coef_df$beta != 0, , drop = FALSE]

  if (nrow(coef_df) == 0) {
    cli::cli_warn("All coefficients are zero -- PSR will be zero for all players")
    dt[, c("psr_raw", "psr") := 0]
    id_cols <- intersect(
      c("player_id", "player_name", "season_end_year", "primary_position",
        "weighted_90s", "total_minutes", "competition"),
      names(dt)
    )
    return(dt[, c(id_cols, "psr_raw", "psr"), with = FALSE])
  }

  # Match stat_name to columns in data
  available <- coef_df$stat_name %in% names(dt)

  if (sum(available) == 0) {
    cli::cli_abort("No matching skill columns found in data")
  }
  if (any(!available)) {
    missing <- coef_df$stat_name[!available]
    cli::cli_warn("Skill columns not found (skipped): {paste(missing, collapse = ', ')}")
  }

  coef_df <- coef_df[available, , drop = FALSE]
  skill_cols <- coef_df$stat_name
  betas <- coef_df$beta

  # Build skill matrix
  mat <- as.matrix(dt[, skill_cols, with = FALSE])
  mat[is.na(mat)] <- 0

  # Standardize if SD provided
  if ("sd" %in% names(coef_df)) {
    sds <- coef_df$sd
    sds[sds == 0 | is.na(sds)] <- 1
    mat <- sweep(mat, 2, sds, "/")
  }

  dt[, psr_raw := as.numeric(mat %*% betas)]

  if (center) {
    league_mean <- mean(dt$psr_raw, na.rm = TRUE)
    dt[, psr := psr_raw - league_mean]
  } else {
    dt[, psr := psr_raw]
  }

  id_cols <- intersect(
    c("player_id", "player_name", "season_end_year", "primary_position",
      "weighted_90s", "total_minutes", "competition", "n_matches"),
    names(dt)
  )

  dt[, c(id_cols, "psr_raw", "psr"), with = FALSE]
}


#' Calculate PSR with Offensive/Defensive Decomposition
#'
#' Computes the margin-based PSR (best single predictor of match outcomes),
#' then decomposes it into offensive (OSR) and defensive (DSR) components using
#' separately trained coefficient models (outfield). For keepers the two
#' models are the margin fit with its betas split by stat meaning
#' (\code{.gk_split_coefficients()}, panna#429), so the shift below is ~0. The
#' decomposition uses an additive shift so that \code{osr + dsr = psr} exactly.
#'
#' @inheritParams calculate_psr
#' @param osr_coef_df Coefficient data.frame for the offensive model (same
#'   format as \code{coef_df}: columns \code{stat_name}, \code{beta},
#'   optionally \code{sd}).
#' @param dsr_coef_df Coefficient data.frame for the defensive model.
#'
#' @return A data.table with columns: identity columns, \code{psr_raw},
#'   \code{psr}, \code{osr}, \code{dsr}.
#'
#' @keywords internal
calculate_psr_components <- function(skills, coef_df, osr_coef_df, dsr_coef_df,
                                     center = TRUE) {
  # Margin PSR (the authoritative total)
  psr_result <- calculate_psr(skills, coef_df, center = center)

  # Raw offensive and defensive scores
  osr_result <- calculate_psr(skills, osr_coef_df, center = center)
  dsr_result <- calculate_psr(skills, dsr_coef_df, center = center)

  # Additive shift: distribute residual evenly so osr + dsr = psr
  raw_osr <- osr_result$psr
  raw_dsr <- dsr_result$psr
  delta <- (psr_result$psr - raw_osr - raw_dsr) / 2

  psr_result[, osr := raw_osr + delta]
  psr_result[, dsr := raw_dsr + delta]

  psr_result
}


# ============================================================================
# Per-Game Player Stat Value (PSV/OSV/DSV)
# ============================================================================

#' Resolve the minutes column PSV scales by
#'
#' The ONE place that decides which column \code{\link{calculate_psv}} uses
#' for its per-90 adjustment, its \code{center_weights = "minutes"} weights
#' and its \code{scale_to_minutes} factor: \code{minutes_played} when present,
#' else \code{total_minutes}, else \code{NULL}. Anything that must price in
#' the SAME minutes as a PSV it adds to (the game-logs league offset, panna#164)
#' should read the \code{psv_minutes} column \code{calculate_psv} returns
#' rather than re-deriving a minutes column of its own.
#'
#' @param dt A data.frame or data.table of per-game stats.
#' @return A single column name, or \code{NULL} when neither column exists.
#' @keywords internal
.psv_minutes_col <- function(dt) {
  nms <- names(dt)
  if ("minutes_played" %in% nms) "minutes_played"
  else if ("total_minutes" %in% nms) "total_minutes"
  else NULL
}

#' Minutes to scale a PSV league offset by
#'
#' Returns, per row, the number of minutes \code{calculate_psv} actually
#' scaled that row's PSV by (its \code{psv_minutes} column, carried through
#' \code{\link{build_player_game_ratings}}), divided by 90 and floored at 0.
#' Rows with no \code{psv_minutes} (no PSV row at all, so \code{psv} is NA
#' and the offset cannot reach a value) fall back to \code{fallback_minutes},
#' which keeps the published \code{psv_league_offset} column unchanged for
#' them. When the \code{psv_minutes} column is absent altogether, everything
#' falls back, as before panna#164.
#'
#' @param psv_minutes Numeric vector (or \code{NULL}) of minutes PSV used.
#' @param fallback_minutes Numeric vector of lineup-derived minutes
#'   (\code{total_minutes}), same length.
#' @return Numeric vector of \code{minutes / 90}, never NA or negative.
#' @keywords internal
.psv_offset_mins_scale <- function(psv_minutes, fallback_minutes) {
  mins <- as.numeric(fallback_minutes)
  if (!is.null(psv_minutes)) {
    pm <- as.numeric(psv_minutes)
    mins <- ifelse(is.na(pm), mins, pm)
  }
  scale <- mins / 90
  scale[is.na(scale) | scale < 0] <- 0
  scale
}


#' Calculate Per-Game Player Stat Value
#'
#' Applies pre-trained glmnet coefficients to raw per-game box-score stats,
#' producing a single-game "stat contribution" value. This is the per-game
#' analogue of \code{\link{calculate_psr}}, which operates on smoothed skill
#' ratings.
#'
#' Stats are minutes-adjusted (divided by \code{minutes_played / 90}) to get
#' per-90 rates, then optionally standardized using training SDs from the
#' coefficient file. Efficiency stats (ratios) are excluded from PSV by default.
#'
#' @param player_match_stats Data.frame/data.table with one row per player per
#'   match. Must contain raw stat columns matching \code{coef_df$stat_name},
#'   plus optionally \code{minutes_played} (or \code{total_minutes}).
#' @param coef_df Coefficient data.frame with columns \code{stat_name},
#'   \code{beta}, and optionally \code{sd}.
#' @param min_adjust Logical. Divide raw counts by \code{minutes_played / 90}
#'   to get per-90 rates before applying coefficients. Default \code{TRUE}.
#' @param center Logical. Center PSV within each matchday/round so
#'   PSV = contribution above average that round. Default \code{TRUE}.
#' @param center_weights One of \code{"none"} (default) or \code{"minutes"}.
#'   \code{"none"} centers on the plain row mean of \code{psv_raw} within each
#'   \code{(season, round)} group -- unchanged legacy behaviour, and the ONLY
#'   path the RAPM \code{psvf90} target and every other pre-existing caller
#'   use (bit-identical when this argument is left at its default).
#'   \code{"minutes"} centers on the minutes-weighted mean instead (weight =
#'   \code{minutes_played / 90}, or \code{total_minutes / 90} when that's the
#'   only minutes column present -- the same resolution \code{scale_to_minutes}
#'   uses). Combined with \code{scale_to_minutes = TRUE} this makes the
#'   round's SUMMED (minutes-scaled) PSV exactly 0: writing \eqn{w_i =
#'   minutes_i/90} and \eqn{\bar{x}_w = \sum w_i x_i / \sum w_i} for the
#'   weighted mean of \code{psv_raw}, the scaled centered value is
#'   \eqn{w_i(x_i - \bar{x}_w)}, and \eqn{\sum_i w_i(x_i - \bar{x}_w) =
#'   \sum_i w_i x_i - \bar{x}_w \sum_i w_i = 0} by construction. A group whose
#'   weights all resolve to 0 (e.g. every row's minutes missing/non-positive)
#'   falls back to the plain mean for that group so centering never divides by
#'   zero. Display path only (game-logs export) -- has no effect when
#'   \code{center = FALSE}.
#' @param exclude_efficiency Logical. Exclude efficiency/ratio stats from PSV
#'   calculation. Default \code{TRUE}.
#' @param scale_to_minutes Logical. If TRUE, multiply the (per-90) PSV by
#'   \code{minutes_played / 90} so the result is additive over a player's
#'   games (like EPV), rather than a per-90 rate. Default \code{FALSE}
#'   (per-90, the form consumed by the multi-target RAPM and skills pipeline).
#' @param reliability Optional data.frame with columns \code{stat_name} and
#'   \code{lambda} (see \code{\link{load_psv_match_reliability}}),
#'   pre-filtered to a single population (\code{compute_player_psv} does this
#'   via \code{model}). When supplied, each standardized stat column is
#'   multiplied by that stat's \code{lambda} in \code{[0, 1]} -- the
#'   reliability of a SINGLE match as evidence of persistent player skill
#'   (\code{Var_between / (Var_between + Var_within)} from a variance
#'   decomposition over players). Standardization always uses the
#'   coefficient file's \code{sd} (the scale betas are calibrated to); a v1
#'   design that instead swapped the standardization denominator for a
#'   per-match sd was rejected by the empirical gate (it re-weighted features
#'   by \code{sd_train/sd_match}, up to 38x, which AMPLIFIES rather than
#'   damps stable-scale features). Because \code{lambda <= 1}, reliability
#'   shrinkage can only shrink a contribution, never amplify it. A stat
#'   present in \code{coef_df} but absent from \code{reliability} (or with an
#'   \code{NA} lambda, e.g. too few players to estimate) is left unshrunk
#'   (\code{lambda = 1}) with a \code{cli::cli_warn} naming it. Default
#'   \code{NULL} (no shrinkage, unchanged behaviour). When supplied (non-NULL,
#'   non-empty), \code{psv_raw}/\code{psv} are ALSO multiplied by
#'   \code{\link{PSV_RELIABILITY_GD_SCALE}}, putting the result in "expected
#'   GD contribution per 90" units (see that constant's docs for the
#'   derivation) -- the \code{reliability = NULL} path is unaffected and
#'   stays bit-identical to the pre-scale behaviour.
#'
#' @return A data.table with identifier columns plus \code{psv_raw} and
#'   \code{psv}. With \code{scale_to_minutes = TRUE} it also carries
#'   \code{psv_minutes}: the minutes each row's PSV was actually scaled by
#'   (from \code{minutes_played}, else \code{total_minutes}; NA or negative
#'   input minutes read as 0). Add any further per-90 quantity (e.g. the
#'   game-logs league offset) using this column, so it can never be priced in
#'   a different minutes source than the PSV it joins (panna#164).
#'
#' @family psr
#' @export
calculate_psv <- function(player_match_stats, coef_df, min_adjust = TRUE,
                           center = TRUE, exclude_efficiency = TRUE,
                           scale_to_minutes = FALSE, reliability = NULL,
                           center_weights = c("none", "minutes"),
                           z_cap = 6) {
  center_weights <- match.arg(center_weights)
  dt <- data.table::as.data.table(player_match_stats)

  if (!all(c("stat_name", "beta") %in% names(coef_df))) {
    cli::cli_abort("{.arg coef_df} must have columns {.val stat_name} and {.val beta}")
  }

  coef_df <- coef_df[coef_df$beta != 0, , drop = FALSE]

  if (nrow(coef_df) == 0) {
    dt[, c("psv_raw", "psv") := 0]
    id_cols <- intersect(
      c("player_id", "player_name", "season", "round", "match_id",
        "team_name", "match_date", "minutes_played", "total_minutes",
        "position", "primary_position", "pos_grp"),
      names(dt)
    )
    return(dt[, c(id_cols, "psv_raw", "psv"), with = FALSE])
  }

  # Exclude efficiency stats from PSV (they're ratios, not additive counts)
  if (exclude_efficiency) {
    eff_stats <- .get_psr_efficiency_cols()
    keep <- !coef_df$stat_name %in% eff_stats
    coef_df <- coef_df[keep, , drop = FALSE]
  }

  stat_cols <- coef_df$stat_name
  available <- stat_cols %in% names(dt)

  if (sum(available) == 0) {
    cli::cli_abort("No matching stat columns found in data for PSV calculation")
  }
  if (any(!available)) {
    missing <- stat_cols[!available]
    cli::cli_warn("Stat columns not found (skipped): {paste(missing, collapse = ', ')}")
  }

  coef_df <- coef_df[available, , drop = FALSE]
  stat_cols <- stat_cols[available]
  betas <- coef_df$beta

  # Extract raw stat values
  mat <- as.matrix(dt[, stat_cols, with = FALSE])
  mat[is.na(mat)] <- 0

  # Minutes-adjust: divide counts by minutes/90 to get per-90 rates.
  # Efficiency/ratio stats (e.g. ibox_goal_rate, pass_accuracy) are already
  # rates, not additive counts — dividing them by minutes/90 is meaningless,
  # so exempt them from the per-90 scaling. (Matters only when efficiency stats
  # are kept, i.e. exclude_efficiency = FALSE; otherwise they aren't in `mat`.)
  if (min_adjust) {
    mins_col <- .psv_minutes_col(dt)
    if (!is.null(mins_col)) {
      mins <- as.numeric(dt[[mins_col]])
      mins[is.na(mins) | mins <= 0] <- 90  # default to 90 for missing
      ratio_mask <- stat_cols %in% .get_psr_efficiency_cols()
      if (any(!ratio_mask)) {
        mat[, !ratio_mask] <- mat[, !ratio_mask, drop = FALSE] / (mins / 90)
      }
    }
  }

  # Standardize using SDs from the coefficient file (skill-estimate scale --
  # the scale betas are calibrated to). Always coefficient sd; a v1 design
  # that swapped this denominator for a per-match sd was rejected by the
  # empirical gate (see @param reliability).
  if ("sd" %in% names(coef_df)) {
    sds <- coef_df$sd
    sds[sds == 0 | is.na(sds)] <- 1
    mat <- sweep(mat, 2, sds, "/")
    # Winsorize standardized single-match z-scores so ultra-sparse binary
    # events with tiny team-sum sd (e.g. last_man_tackle_p90, sd = 0.0124 ->
    # +161 SDs on 2 tackles) cannot explode a single game's PSV by +3 goals.
    if (!is.null(z_cap) && is.finite(z_cap) && z_cap > 0) {
      mat <- pmax(pmin(mat, z_cap), -z_cap)
    }
  }

  # Reliability shrinkage (LIVE-PSV-UNBLOCK D1 v2): multiply each
  # (already-standardized) column by that stat's single-match reliability
  # lambda in [0, 1] -- shrinks noisy/rare features, barely touches stable
  # volume features, and can never amplify (lambda <= 1). Missing/NA lambda
  # falls back to 1 (unshrunk) with a warning.
  if (!is.null(reliability) && NROW(reliability) > 0) {
    reliability <- data.table::as.data.table(reliability)
    lambda_lookup <- stats::setNames(as.numeric(reliability$lambda), reliability$stat_name)
    lambdas <- unname(lambda_lookup[stat_cols])
    missing_lambda <- stat_cols[is.na(lambdas)]
    if (length(missing_lambda) > 0) {
      cli::cli_warn(c(
        "reliability missing/NA for {length(missing_lambda)} stat(s); leaving unshrunk (lambda = 1): {paste(missing_lambda, collapse = ', ')}"
      ))
      lambdas[is.na(lambdas)] <- 1
    }
    mat <- sweep(mat, 2, lambdas, "*")
  }

  dt[, psv_raw := as.numeric(mat %*% betas)]

  # GD-unit display scale (LIVE-PSV-UNBLOCK D1-v2 FINAL): only applied on the
  # reliability-shrinkage path, and applied exactly once here (before
  # centering -- both orders are equivalent since scaling is linear, but this
  # keeps `psv_raw` and `psv` on the same units). See PSV_RELIABILITY_GD_SCALE.
  if (!is.null(reliability) && NROW(reliability) > 0) {
    dt[, psv_raw := psv_raw * PSV_RELIABILITY_GD_SCALE]
  }

  if (center) {
    group_cols <- intersect(c("season", "round"), names(dt))
    if (center_weights == "minutes") {
      # Same minutes-column resolution as scale_to_minutes, so the weight
      # used here is EXACTLY the per-row factor that later multiplies psv —
      # that identity is what makes the post-scale group sum exactly 0.
      w_mins_col <- .psv_minutes_col(dt)
      if (is.null(w_mins_col)) {
        cli::cli_warn(
          "center_weights = \"minutes\" but no minutes column found; falling back to unweighted centering"
        )
        cw <- rep(1, nrow(dt))
      } else {
        cw <- as.numeric(dt[[w_mins_col]]) / 90
        cw[is.na(cw) | cw < 0] <- 0
      }
      dt[, .psv_cw := cw]
      .wmean <- function(x, w) {
        wsum <- sum(w)
        if (is.finite(wsum) && wsum > 0) sum(x * w, na.rm = TRUE) / wsum
        else mean(x, na.rm = TRUE)
      }
      if (length(group_cols) > 0) {
        dt[, psv := psv_raw - .wmean(psv_raw, .psv_cw), by = group_cols]
      } else {
        dt[, psv := psv_raw - .wmean(psv_raw, .psv_cw)]
      }
      dt[, .psv_cw := NULL]
    } else if (length(group_cols) > 0) {
      dt[, psv := psv_raw - mean(psv_raw, na.rm = TRUE), by = group_cols]
    } else {
      dt[, psv := psv_raw - mean(psv_raw, na.rm = TRUE)]
    }
  } else {
    dt[, psv := psv_raw]
  }

  # Scale per-90 value to the player's actual minutes so PSV is additive
  # (like EPV): a 90-min game keeps its per-90 value, a cameo gets a fraction.
  # Summing across games is then meaningful; consumers can divide by
  # total_minutes/90 to recover the per-90 rate. Preserves osv + dsv = psv
  # (both components scaled by the same per-row factor).
  if (scale_to_minutes) {
    mins_col <- .psv_minutes_col(dt)
    if (is.null(mins_col)) {
      cli::cli_warn(
        "scale_to_minutes = TRUE but no minutes column found; PSV left per-90"
      )
    } else {
      scale_fac <- as.numeric(dt[[mins_col]]) / 90
      scale_fac[is.na(scale_fac) | scale_fac < 0] <- 0
      dt[, psv_raw := psv_raw * scale_fac]
      dt[, psv := psv * scale_fac]
      # Expose the minutes this PSV was actually scaled by (panna#164), so a
      # caller adding a per-90 quantity (the league offset) prices it in the
      # same minutes instead of re-resolving a column of its own.
      dt[, psv_minutes := scale_fac * 90]
    }
  }

  id_cols <- intersect(
    c("player_id", "player_name", "season", "round", "match_id",
      "team_name", "match_date", "minutes_played", "total_minutes",
      "position", "primary_position", "pos_grp"),
    names(dt)
  )

  out_cols <- c(id_cols, "psv_raw", "psv", intersect("psv_minutes", names(dt)))
  dt[, out_cols, with = FALSE]
}


#' Calculate PSV with Offensive/Defensive Decomposition
#'
#' Applies offensive and defensive coefficient models to per-game stats,
#' producing \code{psv}, \code{osv}, and \code{dsv} columns where
#' \code{osv + dsv = psv} exactly (via additive reconciliation).
#'
#' @inheritParams calculate_psv
#' @param osr_coef_df Coefficient data.frame for the offensive model
#'   (predicting goals scored / xG for).
#' @param dsr_coef_df Coefficient data.frame for the defensive model
#'   (predicting goals conceded / xG against).
#' @param reliability Optional per-match reliability lookup, passed through
#'   to each of the three \code{\link{calculate_psv}} calls
#'   (margin/offense/defense) so all three components shrink stats on the
#'   same scale. See \code{\link{calculate_psv}}.
#'
#' @return A data.table with identifier columns plus \code{psv_raw},
#'   \code{psv}, \code{osv}, \code{dsv}.
#'
#' @family psr
#' @export
calculate_psv_components <- function(player_match_stats, coef_df, osr_coef_df,
                                      dsr_coef_df, min_adjust = TRUE,
                                      center = TRUE, scale_to_minutes = FALSE,
                                      exclude_efficiency = TRUE,
                                      reliability = NULL,
                                      center_weights = c("none", "minutes"),
                                      z_cap = 6) {
  center_weights <- match.arg(center_weights)
  psv_result <- calculate_psv(player_match_stats, coef_df,
                               min_adjust = min_adjust, center = center,
                               scale_to_minutes = scale_to_minutes,
                               exclude_efficiency = exclude_efficiency,
                               reliability = reliability,
                               center_weights = center_weights,
                               z_cap = z_cap)
  osv_result <- calculate_psv(player_match_stats, osr_coef_df,
                               min_adjust = min_adjust, center = center,
                               scale_to_minutes = scale_to_minutes,
                               exclude_efficiency = exclude_efficiency,
                               reliability = reliability,
                               center_weights = center_weights,
                               z_cap = z_cap)
  dsv_result <- calculate_psv(player_match_stats, dsr_coef_df,
                               min_adjust = min_adjust, center = center,
                               scale_to_minutes = scale_to_minutes,
                               exclude_efficiency = exclude_efficiency,
                               reliability = reliability,
                               center_weights = center_weights,
                               z_cap = z_cap)

  # Additive shift so osv + dsv = psv. This is a per-row algebraic identity
  # (delta is defined FROM the three already-computed psv columns), so it
  # reconciles exactly regardless of which centering (plain or
  # minutes-weighted) produced them -- the zero-sum property of the total
  # psv does NOT automatically transfer to osv/dsv individually (their own
  # weighted group means differ from the margin model's), which is expected:
  # only the total psv is documented as zero-sum.
  raw_osv <- osv_result$psv
  raw_dsv <- dsv_result$psv
  delta <- (psv_result$psv - raw_osv - raw_dsv) / 2

  psv_result[, osv := raw_osv + delta]
  psv_result[, dsv := raw_dsv + delta]

  psv_result
}


# ============================================================================
# Within-position normalization (BPM-style "evaluate in-role")
# ============================================================================
# The PSR/PSV coefficients are trained TEAM-level (home vs away aggregated
# skills -> match xGD), so the betas reward possession/passing volume. Applied to
# an INDIVIDUAL, a pure #9 is then judged against midfielder passing norms and
# buried (Haaland OSV ~0). Subtracting the player's POSITION mean from each skill
# before scoring evaluates them vs their role (VORP/BPM-style). Validated 2026-06:
# position-normalized PSV aligns with career-panna (RAPM) far better than base
# (Spearman 0.38 -> 0.62), and lifts the elite scorers RAPM rates 90-100th pct.

# GK detection shared by compute_player_psv() and the 07b sd_match build --
# ONE source of truth so the two never drift (mirrors compute_player_psr's
# primary_position == "GK" check, generalized to also accept a `position` col
# for match-stats rows that lack primary_position).
#' A genuine keeper's own position label reads "Substitute" -- a lineup
#' STATUS, not a position -- for any appearance off the bench, so a per-row
#' grep alone misses every bench appearance a keeper makes (measured
#' 2026-09-13: 3,756 rows, 0.184% of \code{01_match_stats.rds}). Those rows
#' were being scored/trained through the outfield model instead, with no
#' shot-stopping credit.
#'
#' Falls back to a MAJORITY VOTE across the player's other rows in \code{dt},
#' not "ever GK". Measured on the same table: of 3,403 players who show a GK
#' label at least once, 119 have a GK share under 50% -- overwhelmingly
#' outfielders with a rare emergency-keeper appearance (e.g. after a red
#' card) or a stray mislabel, not genuine keepers, several as low as 0.3-16%
#' GK share among players who ALSO appear as substitutes. "Ever GK" would
#' misroute every one of THEIR substitute rows to the GK model too. A >50%
#' majority correctly separates genuine keepers (2,276 of 3,403 sit above 99%
#' GK share) from that tail. An exact 50/50 split defaults to NOT-GK, the
#' conservative side for a genuinely rare dual-role case.
#'
#' The vote is computed WITHIN whatever \code{dt} is passed in, not cached
#' globally -- consistent with \code{\link{resolve_position_group}} and
#' \code{\link{.psv_pos_grp}}, so a call scoped to one season resolves using
#' that season's own rows and a call scoped to the whole table uses the whole
#' table.
#'
#' @keywords internal
.detect_gk_rows <- function(dt) {
  pos_col <- if ("primary_position" %in% names(dt)) "primary_position"
             else if ("position" %in% names(dt)) "position" else NULL
  raw_gk <- if (!is.null(pos_col)) {
    grepl("GK|Goalkeeper", dt[[pos_col]], ignore.case = TRUE)
  } else rep(FALSE, nrow(dt))
  raw_gk[is.na(raw_gk)] <- FALSE

  if (!is.null(pos_col) && "player_id" %in% names(dt) && any(raw_gk) && any(!raw_gk)) {
    pid <- as.character(dt[["player_id"]])
    tab <- data.table::data.table(pid = pid, gk = raw_gk)
    share <- tab[, .(gk_share = mean(gk)), by = pid]
    is_gk_player <- share$gk_share[match(pid, share$pid)] > 0.5
    is_gk_player[is.na(is_gk_player)] <- FALSE
    raw_gk <- raw_gk | is_gk_player
  }
  raw_gk
}

# Collapse the 16-role classify_role() output to the broad GK/DEF/MID/FWD bucket.
.role16_to_broad <- function(r) {
  data.table::fcase(
    r == "GK", "GK",
    r %in% c("CB", "LB", "RB", "LWB", "RWB"), "DEF",
    r %in% c("DM", "CM", "LM", "RM", "CAM"), "MID",
    r %in% c("LW", "RW", "CF", "LF", "RF"), "FWD",
    default = "OTHER")
}

# The 8 normalization buckets, one layer finer than GK/DEF/MID/FWD (Pete,
# 2026-09-14). Exposed as a constant because the means artifact, the grain
# detector and the tests must all agree on the level set.
PSR_ROLE8_LEVELS <- c("GK", "CB", "FB", "DM", "CM", "AM", "W", "ST")

#' As-at role8 lookup: a player's bucket from their RECENT PRIOR matches only
#'
#' A career-wide modal bucket is wrong twice over for a point-in-time snapshot.
#' It is era-inappropriate (a player who converted from full-back to centre-back
#' is scored as a centre-back in the seasons he spent at full-back) and it is a
#' LOOK-AHEAD (a 2016 snapshot's bucket informed by 2024 minutes), which cuts
#' against the whole as-at design of the weekly snapshots.
#'
#' Measured 2026-09-14 on the live table: a career bucket disagrees with the
#' season-appropriate one on **19.16% of player-seasons** and 16.36% of minutes,
#' affecting 31.42% of players, with a median PSR error of 0.0173 on the rows it
#' touches. The whole role8 normalization fix is worth 0.0055-0.0184, so the
#' career shortcut would have cost about as much as the fix gained. Named cases:
#' Declan Rice (career CM, seasons at CB and DM), Son Heung-Min (career ST,
#' seasons at AM and W), Koke, Xhaka, Brandt, Sabitzer.
#'
#' Uses a trailing window rather than the whole prior career so the bucket
#' tracks a conversion instead of being anchored by long-past minutes. Falls
#' back to ALL prior matches when the window is empty (returning from injury,
#' sparse lower-league coverage), then to "OTHER".
#'
#' @param match_stats Match-level stats with player_id, match_date, position,
#'   position_side and total_minutes. Must NOT have been column-narrowed:
#'   `position_side` is commonly dropped, and `classify_role()` silently returns
#'   "UNK" for every outfielder without it.
#' @param as_of Date. Only matches STRICTLY BEFORE this contribute.
#' @param window_days Trailing window length; default 365.
#' @return data.table(player_id, role8) for players with any prior match.
#' @keywords internal
#' @noRd
#' @rdname role8-asof
.role8_prepare <- function(match_stats) {
  # Read columns straight off the input: as.data.table() deep-copies even a
  # data.table, and on 08b's 2.1M x 400+ match_stats that copy left RSS ~4.9 GB
  # higher after gc (run 38745046526), OOM-killing the weekly PSR job.
  d <- match_stats
  if (!"position_side" %in% names(d)) {
    cli::cli_abort(c(
      "`match_stats` has no `position_side` column.",
      "x" = "`classify_role()` returns \"UNK\" for every outfielder without it, \\
             collapsing the whole population to \"OTHER\".",
      "i" = "Prepare the role BEFORE any column narrowing."))
  }
  out <- data.table::data.table(
    player_id     = as.character(d$player_id),
    match_date    = as.Date(d$match_date),
    total_minutes = as.numeric(d$total_minutes),
    role16        = classify_role(d$position, d$position_side)
  )
  out[, role8 := .role16_to_role8(role16)]
  out[, pos10 := .role16_to_pos10(role16)]   # calibration positions (panna#216)
  out[, role16 := NULL]
  out[is.na(total_minutes), total_minutes := 0]
  # Drop rows that can never contribute, ONCE, then sort by date so
  # .role8_asof() can binary-search its window instead of scanning the whole
  # table twice per call. Two full 2M-row logical scans per date was the actual
  # cost -- not classify_role(), which a first optimization attempt wrongly
  # blamed and which moved the measured time by 1.1s/date.
  out <- out[!is.na(match_date) & role8 != "OTHER" & total_minutes > 0]
  data.table::setorder(out, match_date)
  attr(out, "role8_sorted") <- TRUE
  out
}

.role8_asof <- function(match_stats, as_of, window_days = 365L) {
  d <- match_stats   # column reads only; no copy (see .role8_prepare())
  # `role8` is date-INDEPENDENT, so a caller looping over many dates should
  # precompute it once with .role8_prepare() rather than paying classify_role()
  # on the full table per date -- measured at ~8.6s/date on a 2M-row table,
  # which is ~34 min across 08b's 237 snapshots.
  if ("role8" %in% names(d)) {
    r8 <- as.character(d$role8)
  } else {
    if (!"position_side" %in% names(d)) {
      cli::cli_abort(c(
        "`match_stats` has no `position_side` column.",
        "x" = "`classify_role()` returns \"UNK\" for every outfielder without \\
               it, collapsing the whole population to \"OTHER\".",
        "i" = "Resolve the role BEFORE any column narrowing."))
    }
    r8 <- .role16_to_role8(classify_role(d$position, d$position_side))
  }
  as_of <- as.Date(as_of)
  if (isTRUE(attr(match_stats, "role8_sorted"))) {
    # Fast path: pre-filtered and date-sorted by .role8_prepare(), so the two
    # windows are contiguous row ranges found by binary search.
    dv <- as.numeric(d$match_date)
    hi <- findInterval(as.numeric(as_of) - 1e-9, dv)   # last row strictly before
    if (hi < 1L) return(data.table::data.table(player_id = character(0),
                                               role8 = character(0)))
    base <- data.table::data.table(player_id = d$player_id[seq_len(hi)],
                                   role8 = r8[seq_len(hi)],
                                   md = d$match_date[seq_len(hi)],
                                   mins = d$total_minutes[seq_len(hi)])
  } else {
    md <- as.Date(d$match_date)
    mins <- as.numeric(d$total_minutes)
    mins[is.na(mins)] <- 0
    keep <- !is.na(md) & md < as_of & r8 != "OTHER" & mins > 0
    if (!any(keep)) return(data.table::data.table(player_id = character(0),
                                                  role8 = character(0)))
    base <- data.table::data.table(player_id = as.character(d$player_id[keep]),
                                   role8 = r8[keep], md = md[keep],
                                   mins = mins[keep])
  }
  pick <- function(tab) {
    if (nrow(tab) == 0) return(NULL)
    agg <- tab[, .(m = sum(mins)), by = .(player_id, role8)]
    # `role8` is a DETERMINISTIC tie-break, not decoration. Without it a player
    # with equal minutes in two buckets is resolved by input row order, so the
    # same player gets a different bucket depending on how the caller happened
    # to sort the table -- which is what an equivalence check between the sorted
    # and unsorted paths caught here. Same family as the ties.method="first"
    # coin-flip that mis-assigned league tags in panna#222.
    data.table::setorder(agg, player_id, -m, role8)
    agg[, .SD[1L], by = player_id][, .(player_id, role8)]
  }
  recent <- pick(base[md >= as_of - window_days])
  # (see .role8_prepare() for the per-date-loop fast path)
  # Players with no minutes in the window still get a bucket, from their full
  # prior history -- silently dropping them would send them to "OTHER", which
  # is the collapse this whole guard chain exists to prevent.
  older <- pick(base)
  if (is.null(recent)) return(if (is.null(older)) base[0, .(player_id, role8)] else older)
  missing <- older[!player_id %in% recent$player_id]
  data.table::rbindlist(list(recent, missing), use.names = TRUE)
}

#' As-at pos10 MIX: each player's share of recent prior minutes in each calibration position
#'
#' The position calibration (panna#216, Pete 2026-11-05) gives a player the
#' minutes mix of the 10 position factors rather than one bucket's factor, so a
#' player who splits W and ST gets a factor in between. Same windows as
#' \code{.role8_asof()}: the trailing \code{window_days} before \code{as_of},
#' falling back to all prior matches for a player with none in the window.
#'
#' @inheritParams .role8_asof
#' @return data.table(player_id, pos10, share); shares sum to 1 per player.
#' @keywords internal
#' @noRd
.pos10_mix_asof <- function(match_stats, as_of, window_days = 365L) {
  if (!isTRUE(attr(match_stats, "role8_sorted"))) {
    match_stats <- .role8_prepare(match_stats)
  }
  d <- match_stats
  as_of <- as.Date(as_of)
  empty <- data.table::data.table(player_id = character(0), pos10 = character(0),
                                  share = numeric(0))
  hi <- findInterval(as.numeric(as_of) - 1e-9, as.numeric(d$match_date))
  if (hi < 1L) return(empty)
  base <- data.table::data.table(player_id = d$player_id[seq_len(hi)],
                                 pos10 = d$pos10[seq_len(hi)],
                                 md = d$match_date[seq_len(hi)],
                                 mins = d$total_minutes[seq_len(hi)])
  shares <- function(tab) {
    if (nrow(tab) == 0) return(NULL)
    agg <- tab[, .(m = sum(mins)), by = .(player_id, pos10)]
    agg[, share := m / sum(m), by = player_id]
    agg[, .(player_id, pos10, share)]
  }
  recent <- shares(base[md >= as_of - window_days])
  older <- shares(base)
  if (is.null(recent)) return(if (is.null(older)) empty else older)
  data.table::rbindlist(list(recent, older[!player_id %in% recent$player_id]),
                        use.names = TRUE)
}

#' Pos10 mix per player-season (seasonal PSR table, panna#216)
#'
#' @param match_stats Match stats with player_id, season (or season_end_year),
#'   position, position_side and total_minutes. Not column-narrowed.
#' @return data.table(player_id, season_end_year, pos10, share).
#' @keywords internal
#' @noRd
.pos10_mix_by_season <- function(match_stats) {
  d <- match_stats
  if (!"position_side" %in% names(d)) {
    cli::cli_abort("`match_stats` has no `position_side` column; resolve roles before narrowing.")
  }
  sey <- if ("season_end_year" %in% names(d)) as.integer(d$season_end_year) else
    as.integer(extract_season_end_year(d$season))
  mins <- as.numeric(d$total_minutes); mins[is.na(mins)] <- 0
  tab <- data.table::data.table(player_id = as.character(d$player_id), season_end_year = sey,
                                pos10 = .role16_to_pos10(classify_role(d$position, d$position_side)),
                                mins = mins)[pos10 != "OTHER" & !is.na(season_end_year) & mins > 0]
  tab <- tab[, .(m = sum(mins)), by = .(player_id, season_end_year, pos10)]
  tab[, share := m / sum(m), by = .(player_id, season_end_year)]
  tab[, .(player_id, season_end_year, pos10, share)]
}

#' Calibrate PSR by each player's pos10 minutes mix (panna#216)
#'
#' factor(player) = sum over buckets of share x the position's \code{pos10}
#' factor. A player with no mix row gets the GK factor if his
#' \code{primary_position} is GK and 1 otherwise (1 is the minutes-weighted
#' mean factor). The number of such rows is returned as attribute
#' \code{psr_pos10_fallback} so callers can log it.
#'
#' @param dt PSR table with \code{player_id} (and the \code{by} columns).
#' @param calibration Calibration table with \code{axis == "pos10"} rows.
#' @param role_mix data.table(by..., pos10, share).
#' @param by Join columns between \code{dt} and \code{role_mix}.
#' @keywords internal
#' @noRd
.calibrate_psr_pos10 <- function(dt, calibration, role_mix, by = "player_id") {
  dt <- data.table::as.data.table(dt)
  tab <- calibration[calibration$axis == "pos10", ]
  ok <- tab[is.finite(tab$factor) & tab$factor > 0, ]
  miss <- setdiff(PSR_POS10_LEVELS, ok$level)
  if (length(miss)) {
    cli::cli_abort(c("The calibration table has no usable {.val pos10} factor for: {.val {miss}}.",
                     "i" = "Calibrating only some buckets changes the ordering between them."))
  }
  if (!all(by %in% names(dt)) || !all(c(by, "pos10", "share") %in% names(role_mix))) {
    cli::cli_abort("`dt` and `role_mix` must both carry {.field {by}}; `role_mix` also pos10 and share.")
  }
  if (nrow(dt) == 0) return(dt)
  m <- data.table::as.data.table(role_mix)[, c(by, "pos10", "share"), with = FALSE]
  m[, f := ok$factor[match(pos10, ok$level)]]
  pf <- m[, .(.pf = sum(share * f) / sum(share)), by = by]
  key_dt <- do.call(paste, c(lapply(by, function(b) as.character(dt[[b]])), sep = "\r"))
  key_pf <- do.call(paste, c(lapply(by, function(b) as.character(pf[[b]])), sep = "\r"))
  f <- pf$.pf[match(key_dt, key_pf)]
  n_fb <- sum(is.na(f))
  if (n_fb) {
    gk <- if ("primary_position" %in% names(dt)) dt$primary_position %in% "GK" else rep(FALSE, nrow(dt))
    f[is.na(f)] <- ifelse(gk[is.na(f)], ok$factor[ok$level == "GK"], 1)
  }
  for (col in intersect(c("psr_raw", "psr", "osr", "dsr"), names(dt))) {
    data.table::set(dt, j = col, value = dt[[col]] * f)
  }
  data.table::setattr(dt, "psr_pos10_fallback", n_fb)
  dt[]
}

# The 10 CALIBRATION positions (panna#216, Pete 2026-11-05). Not the same as the
# 8 normalization buckets above: tested on 16 roles, left vs right never differed
# (|t| < 1) but full-back vs wing-back (t -4.1/-2.5) and wide midfielder vs
# winger (t -2.8/-2.7) did, and 10 positions fit as well as 16 (F p = 0.80) and
# better than 8 (p = 1.5e-19). See docs/plans/PSR-POSITION-CALIBRATION-216.md.
PSR_POS10_LEVELS <- c("GK", "CB", "FB", "WB", "DM", "CM", "AM", "WM", "W", "ST")

.role16_to_pos10 <- function(r) {
  data.table::fcase(
    r == "GK", "GK", r == "CB", "CB",
    r %in% c("LB", "RB"), "FB", r %in% c("LWB", "RWB"), "WB",
    r == "DM", "DM", r == "CM", "CM", r == "CAM", "AM",
    r %in% c("LM", "RM"), "WM", r %in% c("LW", "RW"), "W",
    r %in% c("CF", "LF", "RF"), "ST",
    default = "OTHER")
}

# Collapse the 16-role classify_role() output to the 8 normalization buckets.
# Wing-backs join full-backs (a formation label, not a different job); wide
# midfielders join wingers (LM/RM and LW/RW do the same work, and the broad
# mapper above splits them across MID and FWD, which is the defect this fixes);
# LF/RF join CF (negligible volume, and those players are inside forwards).
.role16_to_role8 <- function(r) {
  data.table::fcase(
    r == "GK", "GK",
    r == "CB", "CB",
    r %in% c("LB", "RB", "LWB", "RWB"), "FB",
    r == "DM", "DM",
    r == "CM", "CM",
    r == "CAM", "AM",
    r %in% c("LM", "RM", "LW", "RW"), "W",
    r %in% c("CF", "LF", "RF"), "ST",
    default = "OTHER")
}

# Which grain is a position_role_means artifact keyed on? Detected from the
# file's own role levels rather than passed as a parameter, because the build
# and the scorer must agree and a drifting flag is exactly how they stop
# agreeing. Any finer level present => role8.
.position_means_grain <- function(position_means) {
  lv <- unique(as.character(position_means$role))
  if (any(setdiff(PSR_ROLE8_LEVELS, c("GK")) %in% lv)) "role8" else "broad"
}

#' Player role for within-position normalization (broad GK/DEF/MID/FWD bucket)
#'
#' Broad buckets align with career-panna (RAPM) as well as the finer 16-role
#' (Spearman 0.613 vs 0.615) without needing a \code{position_side} the PSR skills
#' tables lack. PREFERS \code{classify_role()} -> broad when \code{position} +
#' \code{position_side} are present (PSV match-stats + the means artifact): it
#' recognizes far more position strings than the legacy \code{.simplify_position},
#' shrinking the "OTHER" bucket (0.613 vs 0.595). Falls back to the modal
#' \code{primary_position} (PSR skills, also broad) / \code{pos_group}. Both
#' branches emit the same GK/DEF/MID/FWD labels, so artifact keys are consistent
#' across paths. Anything outside GK/DEF/MID/FWD -> "OTHER".
#' @keywords internal
.player_role <- function(dt, is_gk = NULL) {
  r <- NULL
  if (all(c("position", "position_side") %in% names(dt))) {
    r16 <- tryCatch(as.character(classify_role(dt$position, dt$position_side)),
                    error = function(e) NULL)
    if (!is.null(r16)) r <- .role16_to_broad(r16)
  }
  if (is.null(r) && "primary_position" %in% names(dt)) {
    # primary_position is usually already broad (GK/DEF/MID/FWD), but route a
    # fine-grained label (CB/LB/DM/...) through the broad mapper so it degrades to
    # its bucket instead of collapsing the whole population to OTHER at line ~930.
    pp <- toupper(as.character(dt$primary_position))
    r <- data.table::fifelse(pp %in% c("GK", "DEF", "MID", "FWD"), pp, .role16_to_broad(pp))
  }
  if (is.null(r) && "pos_group" %in% names(dt)) r <- as.character(dt$pos_group)
  if (is.null(r)) {
    r <- rep(NA_character_, nrow(dt))
  } else {
    r <- toupper(r)
    r[is.na(r) | !r %in% c("GK", "DEF", "MID", "FWD")] <- NA_character_
  }
  # Pin to the SAME GK router compute_player_psv()/compute_player_psr() use
  # (.detect_gk_rows()), exactly like .psv_pos_grp() already does for PSV
  # calibration bucketing (see its roxygen). Without this, a row the GK
  # majority-vote fix routes to the GK sub-model but whose raw position looks
  # unclassifiable (blank/"Substitute" -- precisely the population that fix
  # targets) lands in a non-GK bucket here, mixing GK-scored and outfield-
  # scored rows under one nominally role-constant group. Confirmed 2026-09-13:
  # broke 07c's "K constant within (league,role)" invariant, first surfacing
  # in the OTHER bucket. NA (not "GK") in the opposite direction -- a row
  # classified GK here but that the router did NOT send to the GK model --
  # rather than inheriting a role that does not match how it was scored.
  #
  # `is_gk`: pass the SAME classification the caller's scorer will actually
  # use, when the caller has a more stable one available. .detect_gk_rows()'s
  # majority vote is computed fresh on whatever table it's given, which is
  # NOT scope-invariant -- a rare emergency keeper's vote share can be >50%
  # over their full career (all leagues/seasons) but borderline or row-
  # inconsistent within one small per-league-season slice, since the vote
  # denominator changes with the slice. Confirmed 2026-09-13 (panna#249
  # follow-up): 3 MLS-2026 rows for 3 keepers with only 3-5 TOTAL career rows
  # each (100% GK career-wide) got is_gk=TRUE on one of their MLS-2026 rows and
  # FALSE on another, purely from being recomputed on that narrow slice.
  # Defaults to the old scope-unstable behaviour (compute fresh on `dt`) so
  # every other caller is unaffected; callers iterating over slices of a
  # larger population (07c, potentially 06/08b/10b) should compute
  # .detect_gk_rows() ONCE on the full population and pass it through.
  if (is.null(is_gk)) is_gk <- .detect_gk_rows(dt)
  r <- .psv_pin_gk(r, is_gk)
  r[is.na(r)] <- "OTHER"
  r
}

#' Player role at the finer 8-bucket grain (GK/CB/FB/DM/CM/AM/W/ST)
#'
#' The broad GK/DEF/MID/FWD grain pools centre-backs with attacking full-backs
#' and attacking midfielders with holding ones, so normalizing against it leaves
#' every player in the smaller sub-bucket carrying a standing offset. Measured
#' 2026-09-14 on the live table: CB -0.0116 and FB +0.0172 of PSR, which is
#' essentially the entire observed CB-vs-FB mean gap; the largest distortion is
#' AM at -0.0481. See pannaverse docs/reviews/PSR-DEFENSIVE-BLINDNESS-2026-09-14.md.
#'
#' IMPORTANT: this grain is NOT recoverable from `primary_position`, which is
#' already collapsed to GK/DEF/MID/FWD. Rows that only carry the broad label
#' come back "OTHER". Callers scoring a skills table (which has no `position` /
#' `position_side`) must therefore supply `role_override` -- resolved once on
#' the full match-stats population, the same pattern as
#' `compute_player_psv(.pos_grp_override=)`.
#'
#' @param dt Table with `position` + `position_side`, or already-fine labels in
#'   `primary_position`.
#' @param is_gk Optional pre-computed GK split; see `.player_role()`.
#' @return Character vector of `PSR_ROLE8_LEVELS`, or "OTHER".
#' @keywords internal
#' @noRd
.player_role8 <- function(dt, is_gk = NULL) {
  r <- NULL
  if (all(c("position", "position_side") %in% names(dt))) {
    r16 <- tryCatch(as.character(classify_role(dt$position, dt$position_side)),
                    error = function(e) NULL)
    if (!is.null(r16)) r <- .role16_to_role8(r16)
  }
  if (is.null(r) && "primary_position" %in% names(dt)) {
    # Only useful when primary_position already carries a fine label; a broad
    # one (the usual case on skills tables) maps to OTHER by design rather than
    # silently inventing a finer bucket it cannot know.
    pp <- toupper(as.character(dt$primary_position))
    r <- .role16_to_role8(pp)
  }
  if (is.null(r)) {
    r <- rep(NA_character_, nrow(dt))
  } else {
    r <- toupper(r)
    r[is.na(r) | !r %in% PSR_ROLE8_LEVELS] <- NA_character_
  }
  # Same GK pinning rule as .player_role(): the bucket must never disagree with
  # the sub-model that actually scored the row.
  if (is.null(is_gk)) is_gk <- .detect_gk_rows(dt)
  r <- .psv_pin_gk(r, is_gk)
  r[is.na(r)] <- "OTHER"
  r
}

#' Position bucket for PSV calibration, pinned to the GK router
#'
#' A thin wrapper over \code{\link{resolve_position_group}} -- the canonical
#' resolver, which already handles the hard part: Opta's \code{position} is the
#' match ROLE, so roughly 29\% of match-grain rows read \code{"Substitute"}, and
#' bucketing on that blends every position into one group. It resolves each
#' player's minutes-weighted modal non-Substitute position per season, falls back
#' to their career modal, and only then to the row's own label. Do NOT
#' reimplement that here: a duplicated position classifier is exactly what
#' \code{\link{.psv_position_group}}'s notes record going wrong before.
#'
#' What this adds is the one thing the resolver cannot know -- which MODEL scored
#' the row.
#'
#' @section Why the bucket is pinned to the GK router:
#' A calibration factor is only meaningful against the model it was fitted on, so
#' the bucket must describe the scoring path, not the player's true position.
#' \code{is_gk} therefore wins outright: a row the GK router sent to the outfield
#' model must never receive the GK factor.
#'
#' UPDATE 2026-09-13: \code{\link{.detect_gk_rows}} was fixed to route the vast
#' majority of these correctly (a >50\% GK-share majority vote across the
#' player's other rows), so the case below is now rare rather than routine.
#' This pin function is kept as the safety net for what remains: a player whose
#' rows split exactly 50/50 defaults to non-GK, and any caller-supplied
#' \code{is_gk} that disagrees with the resolved position for some other
#' reason.
#'
#' Historical case, now mostly resolved. \code{\link{.detect_gk_rows}} used to
#' grep only the row's own \code{position}, which reads \code{"Substitute"} for
#' a keeper coming off the bench -- so substitute keepers (measured 2026-09:
#' 3,756 rows, 0.184\%) were scored by the OUTFIELD model even though their
#' resolved position was GK. Without this pin they would have taken the GK
#' factor onto an outfield-model score. Any row still like this returns
#' \code{NA}, which \code{\link{apply_psv_calibration}} treats as factor 1 --
#' honest, because that scoring path has no fitted factor. Callers should
#' report that count rather than let it pass silently: it is a gap, not a
#' known value.
#'
#' The coefficient RETRAIN this routing fix calls for (07_train_psr_model.R,
#' whose GK/outfield training split also runs through
#' \code{.detect_gk_rows()}, deliberately, so train and serve route
#' identically) is a separate, tracked step -- the newly-captured GK rows are
#' correctly SCORED now, but the GK coefficients themselves were fit before
#' those rows were part of the GK training set.
#'
#' @param dt Table with \code{position} and \code{player_id}; \code{total_minutes}
#'   and \code{season_end_year} improve the resolution when present.
#' @param is_gk Logical vector marking rows routed to the GK sub-model; defaults
#'   to the same detection the scorer uses.
#' @return Character vector of GK/DEF/MID/FWD, or \code{NA} where unresolved.
#'   \code{"GK"} appears if and only if \code{is_gk} is \code{TRUE}.
#' @keywords internal
.psv_pos_grp <- function(dt, is_gk = .detect_gk_rows(dt)) {
  # resolve_position_group() aborts without these; PSV is still scoreable
  # without a resolvable position, so degrade to "uncalibrated" not "failed".
  if (!all(c("player_id", "position") %in% names(dt))) {
    return(.psv_pin_gk(rep(NA_character_, nrow(dt)), is_gk))
  }
  .psv_pin_gk(resolve_position_group(dt), is_gk)
}

# Force the bucket to agree with the GK router, so pos_grp == "GK" exactly when
# the row was scored by the GK sub-model. A GK-resolved row the router sent to
# the outfield model (rare since the 2026-09-13 majority-vote fix -- an exact
# 50/50 split, or some other router/resolver disagreement) becomes NA rather
# than inheriting a GK factor that does not apply to its score. See
# .psv_pos_grp()'s roxygen.
.psv_pin_gk <- function(r, is_gk) {
  r <- as.character(r)
  if (length(is_gk) != length(r)) return(r)
  is_gk[is.na(is_gk)] <- FALSE
  r[is_gk] <- "GK"
  r[!is_gk & !is.na(r) & r == "GK"] <- NA_character_
  r
}

# Season-end-year for each row (era key). Prefers an explicit season_end_year
# column; else derives from `season` via extract_season_end_year (computed on the
# unique labels for speed). NA where neither is available.
.season_end_year_col <- function(dt) {
  if ("season_end_year" %in% names(dt)) return(suppressWarnings(as.integer(dt$season_end_year)))
  if ("season" %in% names(dt)) {
    us <- unique(as.character(dt$season))
    m <- vapply(us, function(s) suppressWarnings(extract_season_end_year(s)), numeric(1))
    return(as.integer(m[as.character(dt$season)]))
  }
  rep(NA_integer_, nrow(dt))
}

#' Per-(era, role) mean of each skill feature (the within-position baseline)
#'
#' Position stat-profiles drift across eras, so means are computed PER
#' season-end-year x role (cells with >= \code{min_n} player-matches), plus a
#' role-overall fallback row (\code{season_end_year = NA}) for thin/missing cells.
#' Scoring (\code{.position_normalize_skills}) looks up the player-season's era,
#' falling back to the role-overall mean — so both current and historical
#' game-logs get an era-appropriate baseline.
#'
#' @param player_stats Player-level skill table with position, season (or
#'   season_end_year) and the skill feature columns.
#' @param skill_cols Skill feature names to summarise.
#' @param min_n Minimum player-matches for a per-(season, role) cell to be kept.
#' @param role_grain Role bucket to key on. \code{"broad"} (default) keys on
#'   GK/DEF/MID/FWD; \code{"role8"} keys on GK/CB/FB/DM/CM/AM/W/ST, which stops
#'   centre-backs being centred on a mean pooled with attacking full-backs and
#'   attacking midfielders on one pooled with holding midfielders. The grain
#'   written here is DETECTED at scoring time by
#'   \code{.position_means_grain()}; writing \code{"role8"} obliges every
#'   scoring caller to resolve a role at that grain (skills tables carry only
#'   the broad \code{primary_position}, so they must pass
#'   \code{.position_normalize_skills(role_override=)}) or normalization aborts.
#' @return data.table(season_end_year, role, stat_name, mean); rows with
#'   \code{season_end_year = NA} are the role-overall fallback.
#' @keywords internal
compute_position_role_means <- function(player_stats, skill_cols, min_n = 200L,
                                        role_grain = c("broad", "role8")) {
  role_grain <- match.arg(role_grain)
  dt <- data.table::as.data.table(player_stats)
  # The grain written here is what `.position_normalize_skills()` detects and
  # must match at scoring time -- see `.position_means_grain()`. Writing role8
  # means obliges every scoring caller to supply a role at that grain.
  dt[, .role := if (role_grain == "role8") .player_role8(dt) else .player_role(dt)]
  dt[, .sey := .season_end_year_col(dt)]
  cols <- intersect(skill_cols, names(dt))
  if (length(cols) == 0L) {
    return(data.table::data.table(
      season_end_year = integer(0), role = character(0),
      stat_name = character(0), mean = numeric(0)
    ))
  }

  # Guard against missing/unjoined upstream coverage (e.g. a season whose
  # xMetrics files were absent and zero-filled by enrich_match_stats_with_xmetrics,
  # panna#449): if an entire season has identically 0 across every row for a
  # stat that is non-zero elsewhere, drop that dead (season, stat) from both
  # the per-era table and the role-overall pooled fallback so 0.000000 cells
  # are never written and never dilute the fallback mean.
  dead_se <- list()
  has_sey <- any(!is.na(dt$.sey))
  if (has_sey) {
    seys <- sort(unique(dt$.sey[!is.na(dt$.sey)]))
    for (s in cols) {
      v <- dt[[s]]
      if (!any(is.finite(v) & v != 0)) next
      for (yr in seys) {
        vy <- v[!is.na(dt$.sey) & dt$.sey == yr]
        if (length(vy) > 0L && any(is.finite(vy)) && all(!is.finite(vy) | vy == 0)) {
          dead_se[[length(dead_se) + 1L]] <- data.table::data.table(
            season_end_year = yr, stat_name = s
          )
        }
      }
    }
  }
  dead_dt <- if (length(dead_se)) {
    data.table::rbindlist(dead_se)
  } else {
    data.table::data.table(season_end_year = integer(0), stat_name = character(0))
  }
  if (nrow(dead_dt) > 0L) {
    by_yr <- dead_dt[, .(stats = paste(stat_name, collapse = ", ")), by = season_end_year]
    summary_txt <- paste(sprintf("%d (%s)", by_yr$season_end_year, by_yr$stats), collapse = "; ")
    cli::cli_warn(c(
      "compute_position_role_means: dropped {nrow(dead_dt)} all-zero (season, stat) cell(s) indicating missing upstream coverage (panna#449).",
      "i" = "Dropped: {summary_txt}",
      "i" = "Those eras will fall back to the role-overall mean instead of writing 0.000000."
    ))
  }

  # Per (season, role) cells with enough data.
  by_se <- dt[!is.na(.sey),
              c(list(.n = .N), lapply(.SD, function(v) mean(v, na.rm = TRUE))),
              by = .(season_end_year = .sey, role = .role), .SDcols = cols]
  by_se <- by_se[.n >= min_n]
  by_se[, .n := NULL]
  long_se <- data.table::melt(by_se, id.vars = c("season_end_year", "role"),
                              variable.name = "stat_name", value.name = "mean",
                              variable.factor = FALSE)
  if (nrow(dead_dt) > 0L && nrow(long_se) > 0L) {
    dead_keys <- paste(dead_dt$season_end_year, dead_dt$stat_name)
    long_se <- long_se[!paste(season_end_year, stat_name) %in% dead_keys]
  }

  # Role-overall fallback (all valid eras pooled) for thin/missing (season, role) cells.
  if (nrow(dead_dt) > 0L) {
    dead_by_stat <- split(dead_dt$season_end_year, dead_dt$stat_name)
    role_parts <- lapply(cols, function(s) {
      bad_yrs <- dead_by_stat[[s]]
      sub_dt <- if (length(bad_yrs)) dt[is.na(.sey) | !(.sey %in% bad_yrs)] else dt
      sub_dt[, .(stat_name = s, mean = mean(get(s), na.rm = TRUE)), by = .(role = .role)]
    })
    long_role <- data.table::rbindlist(role_parts, use.names = TRUE)
    long_role[, season_end_year := NA_integer_]
  } else {
    by_role <- dt[, lapply(.SD, function(v) mean(v, na.rm = TRUE)),
                  by = .(role = .role), .SDcols = cols]
    long_role <- data.table::melt(by_role, id.vars = "role", variable.name = "stat_name",
                                  value.name = "mean", variable.factor = FALSE)
    long_role[, season_end_year := NA_integer_]
  }

  data.table::rbindlist(list(long_se, long_role), use.names = TRUE)[]
}

#' Skill-scale per-role means from decayed/shrunk skill estimates (panna#449)
#'
#' Computes per-role (and per-(season, role) when multiple seasons are present)
#' weighted means directly on the decayed/shrunk skill estimates being scored.
#' Using skill-scale means instead of raw single-match means eliminates the
#' raw-vs-shrunk scale bias (e.g. a 4x tagging jump in \code{last_man_tackle_p90}
#' or broad-group prior shrinkage mismatch) by construction.
#'
#' Weighting by \code{weighted_90s} (when present) anchors each role mean on
#' active playing volume rather than retired/inactive players shrunk toward
#' broad priors. Falls back to unweighted mean if \code{weight_col} is absent
#' or sums to zero within a role.
#'
#' @param skills Player skill estimates table (one row per player, or per
#'   player-season).
#' @param skill_cols Skill feature columns to summarise; defaults to all
#'   detected PSR/GK skill columns present in \code{skills}.
#' @param is_gk Optional logical vector marking GK rows (matches scorer split).
#' @param role_override Optional character vector of role labels (one per row).
#' @param weight_col Name of the weight column (default \code{"weighted_90s"}).
#' @param min_n Minimum rows for a per-(season, role) cell when multiple seasons
#'   are present (default 20L).
#' @return data.table(season_end_year, role, stat_name, mean).
#' @keywords internal
compute_skill_role_means <- function(skills, skill_cols = NULL, is_gk = NULL,
                                     role_override = NULL,
                                     weight_col = "weighted_90s",
                                     min_n = 20L) {
  dt <- data.table::as.data.table(skills)
  if (is.null(is_gk)) is_gk <- .detect_gk_rows(dt)
  if (!is.null(role_override)) {
    if (length(role_override) != nrow(dt)) {
      cli::cli_abort(c(
        "`role_override` must have one entry per row of `skills`.",
        "x" = "Got {length(role_override)} for {nrow(dt)} row{?s}."
      ))
    }
    role <- .psv_pin_gk(toupper(as.character(role_override)), is_gk)
    role[is.na(role)] <- "OTHER"
  } else if (all(c("position", "position_side") %in% names(dt))) {
    role <- .player_role8(dt, is_gk = is_gk)
  } else {
    role <- .player_role(dt, is_gk = is_gk)
  }

  # Same collapse-to-OTHER guard as external-table normalization.
  matched <- if (nrow(dt) > 0L) mean(role != "OTHER") else 1
  other_share <- if (nrow(dt) > 0L) mean(role == "OTHER") else 0
  if (nrow(dt) > 0L && matched < 0.5) {
    cli::cli_abort(c(
      "position normalization (self): only {round(100 * matched, 1)}% of rows resolve to a REAL role; {round(100 * other_share, 1)}% fell through to \"OTHER\".",
      "x" = "Those rows would be normalized against a pooled substitute mean rather than their own position.",
      "i" = "Resolved roles: {paste(utils::head(unique(role), 8), collapse = ', ')}",
      "i" = "Pass `role_override` resolved from match stats before any column narrowing."
    ))
  }

  if (is.null(skill_cols)) {
    skill_cols <- union(.detect_skill_stat_cols(dt),
                        union(.get_psr_skill_cols(), .get_gk_skill_cols()))
  }
  cols <- intersect(skill_cols, names(dt))
  cols <- cols[vapply(cols, function(s) is.numeric(dt[[s]]), logical(1))]
  if (length(cols) == 0L || nrow(dt) == 0L) {
    return(data.table::data.table(
      season_end_year = integer(0), role = character(0),
      stat_name = character(0), mean = numeric(0)
    ))
  }

  w <- if (!is.null(weight_col) && weight_col %in% names(dt)) {
    wv <- as.numeric(dt[[weight_col]])
    wv[!is.finite(wv) | wv < 0] <- 0
    wv
  } else {
    rep(1, nrow(dt))
  }

  .wmean <- function(v, wt) {
    ok <- is.finite(v)
    if (!any(ok)) return(NA_real_)
    vo <- v[ok]
    wo <- wt[ok]
    sw <- sum(wo)
    if (sw > 0) sum(wo * vo) / sw else mean(vo)
  }

  work <- dt[, cols, with = FALSE]
  work[, .role := role]
  work[, .w := w]
  sey <- .season_end_year_col(dt)
  n_seasons <- length(unique(sey[!is.na(sey)]))

  parts <- list()
  if (n_seasons > 1L) {
    work[, .sey := sey]
    by_se <- work[!is.na(.sey),
                  c(list(.n = .N), lapply(.SD, .wmean, wt = .w)),
                  by = .(season_end_year = .sey, role = .role), .SDcols = cols]
    by_se <- by_se[.n >= min_n]
    by_se[, .n := NULL]
    long_se <- data.table::melt(by_se, id.vars = c("season_end_year", "role"),
                                variable.name = "stat_name", value.name = "mean",
                                variable.factor = FALSE)
    parts[[length(parts) + 1L]] <- long_se
  }

  by_role <- work[, lapply(.SD, .wmean, wt = .w), by = .(role = .role), .SDcols = cols]
  long_role <- data.table::melt(by_role, id.vars = "role", variable.name = "stat_name",
                                value.name = "mean", variable.factor = FALSE)
  long_role[, season_end_year := NA_integer_]
  parts[[length(parts) + 1L]] <- long_role

  data.table::rbindlist(parts, use.names = TRUE)[]
}

#' Load the bundled within-position normalization artifact
#'
#' Per-role skill means built by \code{07b_build_position_means.R}. Pass the
#' result as \code{position_means} to \code{compute_player_psv}/
#' \code{compute_player_psr} to enable BPM-style within-position scoring.
#' @return data.table(role, stat_name, mean), or NULL if the artifact is absent.
#' @keywords internal
load_position_role_means <- function() {
  p <- system.file("extdata", "position_role_means.csv", package = "panna")
  if (p == "" || !file.exists(p)) {
    cli::cli_warn("position_role_means.csv not found -- position normalization disabled")
    return(NULL)
  }
  data.table::fread(p)
}

#' Load the bundled per-match reliability artifact for PSV pricing
#'
#' Per-(model, stat) variance decomposition of the single-match per-90 rate
#' over players, built by \code{07b_build_position_means.R} over the same
#' enriched \code{match_stats} population as \code{position_role_means.csv}.
#' \code{lambda = Var_between / (Var_between + Var_within)} in \code{[0, 1]}
#' is the reliability of a single match as evidence of a persistent player
#' level. Pass the result as \code{reliability} to
#' \code{\link{compute_player_psv}}/\code{\link{calculate_psv_components}}/
#' \code{\link{calculate_psv}} to shrink each stat's contribution by its
#' lambda (LIVE-PSV-UNBLOCK D1 v2; supersedes the v1 sd-swap design, which
#' the empirical gate rejected for amplifying stable-scale features).
#'
#' @return data.table(model, stat_name, n_players, n_player_matches,
#'   sd_match, var_between, var_within, lambda), or NULL if the artifact is
#'   absent.
#' @family psr
#' @export
load_psv_match_reliability <- function() {
  p <- system.file("extdata", "psv_match_reliability.csv", package = "panna")
  if (p == "" || !file.exists(p)) {
    cli::cli_warn("psv_match_reliability.csv not found -- per-match PSV reliability shrinkage disabled")
    return(NULL)
  }
  data.table::fread(p)
}

# Minutes-weighted sd of a single-match per-90 rate (weight = minutes/90),
# mirroring 07_train_psr_model.R's minutes/90 aggregation weighting. Shared by
# 07b_build_position_means.R (via devtools::load_all) so the sd_match artifact
# and any future caller use the identical formula.
#' @keywords internal
.weighted_sd_match <- function(x, w) {
  ok <- is.finite(x) & is.finite(w) & w > 0
  x <- x[ok]; w <- w[ok]
  n <- length(x)
  if (n < 2 || sum(w) <= 0) return(c(sd_match = NA_real_, n = n))
  wm <- sum(w * x) / sum(w)
  c(sd_match = sqrt(sum(w * (x - wm)^2) / sum(w)), n = n)
}

# Subtract the per-(era, role) skill mean before scoring (no-op when
# position_means NULL). Supports two modes:
#   - "self" (panna#449): compute weighted_90s-weighted per-role means directly
#     from `dt` via compute_skill_role_means(), guaranteeing zero raw-vs-shrunk
#     scale bias across seasons and stat-definition shifts.
#   - data.frame/data.table (e.g. load_position_role_means()): look up the
#     player-season's era and fall back to the role-overall mean
#     (season_end_year = NA) when the (season, role) cell is absent or dead
#     all-zero across every role while the fallback is non-zero.
.position_normalize_skills <- function(dt, position_means, is_gk = NULL,
                                       role_override = NULL) {
  if (is.null(position_means)) return(dt)
  self_mode <- is.character(position_means) && length(position_means) == 1L &&
    identical(position_means, "self")
  if (self_mode) {
    if (nrow(dt) == 0L) return(dt)
    pm <- compute_skill_role_means(dt, is_gk = is_gk, role_override = role_override)
    if (nrow(pm) == 0L) return(dt)
  } else {
    if (NROW(position_means) == 0L) return(dt)
    pm <- data.table::as.data.table(position_means)
  }
  has_era <- "season_end_year" %in% names(pm)

  # Resolve the role at whatever grain the artifact is keyed on. Detected from
  # the artifact itself, never assumed: this function zero-fills an unmatched
  # role (`sub[is.na(sub)] <- 0` below), so a build/scorer grain mismatch would
  # silently turn normalization into a NO-OP instead of failing. That is the
  # single most dangerous failure mode here -- every rating would still compute,
  # just un-normalized -- hence the detector plus the hard match-rate guard.
  grain <- .position_means_grain(pm)
  if (!is.null(role_override)) {
    if (length(role_override) != nrow(dt)) {
      cli::cli_abort(c(
        "`role_override` must have one entry per row of `dt`.",
        "x" = "Got {length(role_override)} for {nrow(dt)} row{?s}."))
    }
    role <- .psv_pin_gk(toupper(as.character(role_override)),
                        if (is.null(is_gk)) .detect_gk_rows(dt) else is_gk)
    role[is.na(role)] <- "OTHER"
  } else if (identical(grain, "role8")) {
    role <- .player_role8(dt, is_gk = is_gk)
  } else {
    role <- .player_role(dt, is_gk = is_gk)
  }

  # Guard. TWO distinct failures, and the second is the one that nearly shipped.
  #
  # (a) CROSS-GRAIN: a role8 artifact scored against a table resolving broad
  #     roles ("DEF"/"MID"/"FWD") matches nothing, every lookup misses, every
  #     feature is left un-normalized.
  # (b) COLLAPSE-TO-OTHER: role resolution fails for a different reason and
  #     every row degrades to the catch-all "OTHER". This is NOT caught by a
  #     plain match-rate test, because `compute_position_role_means()` always
  #     writes an "OTHER" row (its role-overall fallback has no min_n filter),
  #     so "OTHER" is a legitimately MATCHED role and the rate reads ~100%.
  #     Every player then gets normalized against a pooled mean over
  #     substitutes and unclassifiable rows, silently. Found in review
  #     2026-09-14: `.narrow_match_stats_for_skills()` drops `position_side`,
  #     and `classify_role(position, NULL)` returns "UNK" for every outfielder,
  #     so one caller collapsed its whole outfield population this way.
  # Hence: exclude "OTHER" from the numerator, and test it separately.
  real_roles <- setdiff(unique(as.character(pm$role)), "OTHER")
  matched <- mean(role %in% real_roles)
  other_share <- mean(role == "OTHER")
  if (nrow(dt) > 0 && matched < 0.5) {
    cli::cli_abort(c(
      "position normalization: only {round(100 * matched, 1)}% of rows resolve \\
       to a REAL role in the means artifact ({grain} grain); \\
       {round(100 * other_share, 1)}% fell through to \"OTHER\".",
      "x" = "Those rows would be normalized against a meaningless pooled mean, \\
             or left UN-normalized -- silently, with every rating still computing.",
      "i" = "Resolved roles: {paste(utils::head(unique(role), 8), collapse = ', ')}",
      "i" = "Artifact roles: {paste(utils::head(unique(as.character(pm$role)), 10), collapse = ', ')}",
      "i" = "A skills table carries only broad `primary_position` -- pass \\
             `role_override` resolved from match stats BEFORE any column \\
             narrowing, since `position_side` is commonly dropped."))
  }
  sey <- if (has_era) .season_end_year_col(dt) else rep(NA_integer_, nrow(dt))
  pm_stats <- unique(as.character(pm$stat_name))
  stats <- intersect(pm_stats, names(dt))
  # Lockstep guard: a skill feature present in the data but ABSENT from the means
  # artifact is silently NOT normalized (defeats the BPM adjustment for it). Warn
  # so a stale position_role_means.csv (added a feature, forgot 07b) is visible.
  if (!self_mode) {
    skill_in_dt <- intersect(union(.get_psr_skill_cols(), .get_gk_skill_cols()), names(dt))
    unnorm <- setdiff(skill_in_dt, pm_stats)
    if (length(unnorm)) {
      cli::cli_warn(c(
        "position normalization: {length(unnorm)} skill column(s) absent from position_role_means.csv -- NOT normalized.",
        "i" = "Rebuild via 07b_build_position_means.R after adding features: {paste(unnorm, collapse = ', ')}"
      ))
    }
  }

  # Scorer-side guard against dead all-zero era cells in an external table
  # (panna#449): if every role in an era has mean == 0 for a stat whose
  # role-overall fallback is non-zero, ignore those dead era cells so lookup
  # falls back to the non-zero role-overall mean rather than subtracting 0.
  zero_era_hits <- character(0)
  for (s in stats) {
    lk <- pm[stat_name == s]
    if (has_era) {
      se_lk <- lk[!is.na(season_end_year)]
      ro_lk <- lk[is.na(season_end_year)]
      if (!self_mode && nrow(se_lk) > 0L && nrow(ro_lk) > 0L &&
          any(is.finite(ro_lk$mean) & ro_lk$mean != 0)) {
        era_chk <- se_lk[, .(all_zero = all(!is.finite(mean) | mean == 0)),
                         by = season_end_year]
        bad_yrs <- era_chk[all_zero == TRUE]$season_end_year
        if (length(bad_yrs) > 0L) {
          zero_era_hits <- c(zero_era_hits, sprintf("%s@%s", s, paste(bad_yrs, collapse = "/")))
          se_lk <- se_lk[!(season_end_year %in% bad_yrs)]
        }
      }
      sub <- se_lk$mean[match(paste(sey, role), paste(se_lk$season_end_year, se_lk$role))]
      fb <- ro_lk$mean[match(role, ro_lk$role)]
      sub[is.na(sub)] <- fb[is.na(sub)]
    } else {
      sub <- lk$mean[match(role, lk$role)]
    }
    sub[is.na(sub)] <- 0
    dt[, (s) := get(s) - sub]
  }
  if (length(zero_era_hits) > 0L) {
    cli::cli_warn(c(
      "position normalization: ignored {length(zero_era_hits)} all-zero era cell(s) in position_means and fell back to role-overall means (panna#449).",
      "i" = "Affected stat@season: {paste(utils::head(zero_era_hits, 10), collapse = ', ')}{if (length(zero_era_hits) > 10) ', ...' else ''}",
      "i" = "Rebuild position_role_means.csv via 07b_build_position_means.R with full xMetrics coverage."
    ))
  }
  dt[]
}


#' Compute PSV from bundled coefficient files
#'
#' Convenience wrapper that loads pre-trained coefficients and calls
#' \code{\link{calculate_psv_components}}.
#'
#' The underlying coefficient CSVs' \code{sd} column is the TEAM-SUM training
#' sd, not a player-population sd -- this is deliberate, not a bug. See
#' \code{\link{calculate_psr}}'s \code{coef_df} docs for the full derivation
#' (panna#167).
#'
#' @param player_match_stats Per-game player stats (one row per player per
#'   match).
#' @param min_adjust Logical. Minutes-adjust raw counts. Default \code{TRUE}.
#' @param center Logical. Center within each round. Default \code{TRUE}.
#' @param scale_to_minutes Logical. Multiply the per-90 PSV by
#'   \code{minutes_played / 90} so values are additive over games (like EPV).
#'   Default \code{FALSE}. See \code{\link{calculate_psv}}.
#' @param exclude_efficiency Logical. Exclude efficiency/ratio stats. Default
#'   \code{TRUE}. Set \code{FALSE} to score with the full trained coefficient
#'   vector (the form used for the displayed blog PSV). See
#'   \code{\link{calculate_psv}}.
#' @param target One of \code{"xg"} (default, xG differential), \code{"goals"}
#'   (goal differential), or \code{"blend"} (alpha*xG + (1-alpha)*goals — the
#'   displayed value model; falls back to \code{"xg"} until the blend is
#'   trained).
#' @param position_means Optional pre-computed position-mean lookup table used
#'   to center skill columns before scoring (see \code{\link{compute_player_psr}}).
#'   If \code{NULL}, no cross-position centering is applied.
#' @param reliability Optional per-match reliability lookup table (see
#'   \code{\link{load_psv_match_reliability}}), columns \code{model},
#'   \code{stat_name}, \code{lambda}. Filtered to the
#'   \code{"outfield"}/\code{"gk"} subset for each scoring branch and passed
#'   to \code{\link{calculate_psv_components}}/\code{\link{calculate_psv}}.
#'   \code{NULL} (default) applies no shrinkage -- unchanged behaviour.
#' @param center_weights One of \code{"none"} (default) or \code{"minutes"};
#'   passed through to \code{\link{calculate_psv_components}}/
#'   \code{\link{calculate_psv}} for BOTH the outfield and GK branches (each
#'   sub-population is centered -- weighted or not -- separately, same as
#'   today). See \code{\link{calculate_psv}} for the zero-sum property.
#' @param is_gk Optional logical vector, one per row of \code{player_match_stats},
#'   marking rows to route to the GK sub-model. \code{NULL} (default) computes
#'   it fresh via \code{\link{.detect_gk_rows}} on \code{player_match_stats} --
#'   unchanged behaviour for single-call use. Pass this explicitly when
#'   scoring REPEATED SLICES of a larger population (looping per league,
#'   season, or date): \code{.detect_gk_rows()}'s majority vote is NOT
#'   scope-invariant, so the same player can get a different (even internally
#'   inconsistent) classification depending on how much of their history the
#'   current slice contains -- confirmed 2026-09-13 (panna#249 follow-up) for
#'   rare emergency keepers with few total career rows. Compute
#'   \code{.detect_gk_rows()} ONCE on the full population and subset it
#'   alongside each slice instead.
#' @param .pos_grp_override Optional character vector, one per row of
#'   \code{player_match_stats}, supplying the \code{pos_grp} calibration
#'   bucket directly instead of resolving it internally via
#'   \code{\link{.psv_pos_grp}}. Same scope-narrowness motivation as
#'   \code{is_gk}: \code{\link{resolve_position_group}}'s season- and
#'   career-modal fallback tiers can only see the rows handed to THIS call, so
#'   a caller scoring one league-season at a time (10b) narrows the "career"
#'   tier to that single league's own history -- a player whose \code{position}
#'   is blank across that whole league-season resolves to \code{NA} (scored
#'   uncalibrated, factor 1) even when their wider career makes the bucket
#'   obvious. Resolve once on the full population and pass it here. Named with
#'   a dot prefix deliberately: a parameter called \code{pos_grp} would be
#'   shadowed by the column of the same name inside \code{dt[...]}.
#' @param role_override Optional character vector, one per row of
#'   \code{player_match_stats}, supplying the fine-grained role label directly
#'   instead of resolving it from \code{position} + \code{position_side}.
#'   Usually unnecessary here, since match stats carry both columns. It exists
#'   for callers that score slices of a larger population and want the same
#'   scope-stable role everywhere, for the same reason as \code{is_gk} and
#'   \code{.pos_grp_override}. \code{NULL} (default) resolves roles natively.
#'
#' @return A data.table with \code{psv}, \code{osv}, \code{dsv} columns.
#'
#' @family psr
#' @export
compute_player_psv <- function(player_match_stats, min_adjust = TRUE,
                                center = TRUE, target = c("xg", "goals", "blend"),
                                scale_to_minutes = FALSE,
                                exclude_efficiency = TRUE,
                                position_means = NULL,
                                reliability = NULL,
                                center_weights = c("none", "minutes"),
                                is_gk = NULL,
                                .pos_grp_override = NULL,
                                role_override = NULL,
                                z_cap = 6) {
  target <- match.arg(target)
  center_weights <- match.arg(center_weights)
  dt <- data.table::as.data.table(player_match_stats)
  if (!is.null(.pos_grp_override)) {
    if (length(.pos_grp_override) != nrow(dt)) {
      cli::cli_abort("{.arg .pos_grp_override} must have one entry per row of {.arg player_match_stats} ({nrow(dt)}), got {length(.pos_grp_override)}.")
    }
    if (!is.character(.pos_grp_override)) {
      cli::cli_abort("{.arg .pos_grp_override} must be a character vector, got {.cls {class(.pos_grp_override)}}.")
    }
  }
  if (!is.null(is_gk)) {
    if (length(is_gk) != nrow(dt)) {
      cli::cli_abort("{.arg is_gk} must have one entry per row of {.arg player_match_stats} ({nrow(dt)}), got {length(is_gk)}.")
    }
    if (!is.logical(is_gk)) {
      # data.table's `[` treats a non-logical vector as POSITIONAL ROW
      # INDICES, not a mask: dt[is_gk] silently selects/duplicates rows by
      # position, and dt[!is_gk] silently EXCLUDES those same positions
      # (equivalent to dt[-is_gk]) rather than negating a mask -- both
      # branches misbehave, differently, with no error. Reject outright
      # rather than let a numeric 0/1 override corrupt either branch.
      cli::cli_abort("{.arg is_gk} must be a logical vector, got {.cls {class(is_gk)}}.")
    }
    if (anyNA(is_gk)) {
      cli::cli_abort("{.arg is_gk} must not contain NA -- resolve to TRUE/FALSE before calling.")
    }
  }
  if (is.null(is_gk)) is_gk <- .detect_gk_rows(dt)
  # `role_override` is usually unnecessary here: this function is handed MATCH
  # STATS, which carry `position` + `position_side`, so `.player_role8()` can
  # resolve the finer grain natively. It exists for callers that slice a larger
  # population (07c) and want the same scope-stable role everywhere, for the
  # same reason `is_gk` and `.pos_grp_override` do.
  if (!is.null(role_override) && length(role_override) != nrow(dt)) {
    cli::cli_abort(c(
      "`role_override` must have one entry per row of `player_match_stats`.",
      "x" = "Got {length(role_override)} for {nrow(dt)} row{?s}."))
  }
  dt <- .position_normalize_skills(dt, position_means, is_gk = is_gk,
                                   role_override = role_override)

  # Route keepers through the GK sub-model (which carries gsaa_per90 and GK
  # features), outfield through the target model — mirroring compute_player_psr.
  # Without this, keepers are scored as bad outfielders (no GK shot-stopping
  # credit). Splitting also centers GKs vs GKs and outfield vs outfield.
  # (`is_gk` resolved above, before position normalization needed it too.)

  # Export the position bucket the position calibration keys on, stamped BEFORE
  # the split below: the split scores the two groups separately and rbinds them,
  # so a bucket derived afterwards would be computed on a table whose row order
  # no longer matches the input. Passing `is_gk` pins the bucket to the model
  # that actually scored each row, which is the only thing a fitted factor is
  # valid against -- see .psv_pos_grp()'s roxygen for the substitute-keeper case
  # this rules out. A caller-supplied `pos_grp` wins: .psv_pos_grp() ->
  # resolve_position_group()'s season/career fallback tiers can only see the
  # population handed to THIS call, so a caller scoring per league-season
  # (10b) narrows those tiers to one league's own history -- a player whose
  # `position` is blank across that whole league-season resolves to NA even
  # when their career elsewhere makes it obvious. Same scope-narrowness shape
  # as the `is_gk` parameter above; see its roxygen.
  # NB `.pos_grp_override` deliberately does NOT share a name with the column:
  # a param named `pos_grp` would be shadowed by the column inside dt[...],
  # silently assigning the column to itself (this repo's own documented
  # data.table NSE trap).
  if (is.null(.pos_grp_override)) {
    dt[, pos_grp := .psv_pos_grp(dt, is_gk)]
  } else {
    # Pin the caller's buckets to the is_gk actually used for scoring, exactly
    # as the internal path does. Without this the invariant would rest on
    # caller discipline alone: a row routed to the outfield sub-model but
    # handed pos_grp = "GK" would be scored by one model and calibrated by the
    # other's factor -- the 07c failure mode this parameter family exists to
    # rule out. Enforce it here rather than trusting every call site.
    dt[, pos_grp := .psv_pin_gk(.pos_grp_override, is_gk)]
  }

  .score <- function(sub, tgt, model) {
    margin <- load_psr_coefficients("margin", target = tgt, model = model)
    rel <- NULL
    if (!is.null(reliability) && NROW(reliability) > 0) {
      reliability_dt <- data.table::as.data.table(reliability)
      rsub <- reliability_dt[reliability_dt$model == model, ]
      if (nrow(rsub) > 0) rel <- rsub
    }
    if (model == "gk") {
      # keepers: OSR/DSR from the margin fit, split by what each stat is (panna#429)
      sp <- .gk_split_coefficients(margin, present = names(sub))
      if (is.null(sp$osr) || is.null(sp$dsr)) {
        res <- calculate_psv(sub, margin, min_adjust = min_adjust, center = center,
          scale_to_minutes = scale_to_minutes, exclude_efficiency = exclude_efficiency,
          reliability = rel, center_weights = center_weights, z_cap = z_cap)
        return(.gk_fill_components(res, osr_empty = is.null(sp$osr), total = "psv", o = "osv", d = "dsv"))
      }
      osr <- sp$osr; dsr <- sp$dsr
    } else {
      osr <- .load_psr_coef_optional("offense", target = tgt, model = model)
      dsr <- .load_psr_coef_optional("defense", target = tgt, model = model)
    }
    if (!is.null(osr) && !is.null(dsr)) {
      calculate_psv_components(sub, margin, osr, dsr, min_adjust = min_adjust,
        center = center, scale_to_minutes = scale_to_minutes,
        exclude_efficiency = exclude_efficiency, reliability = rel,
        center_weights = center_weights, z_cap = z_cap)
    } else {
      cli::cli_inform("OSR/DSR coefficient files not found -- computing PSV only")
      calculate_psv(sub, margin, min_adjust = min_adjust, center = center,
        scale_to_minutes = scale_to_minutes, exclude_efficiency = exclude_efficiency,
        reliability = rel, center_weights = center_weights, z_cap = z_cap)
    }
  }

  parts <- list()
  if (any(!is_gk)) parts$outfield <- .score(dt[!is_gk], target, "outfield")
  # GK sub-model is trained on goal-diff regardless of the outfield target.
  if (any(is_gk))  parts$gk <- .score(dt[is_gk], "goals", "gk")
  data.table::rbindlist(parts, fill = TRUE, use.names = TRUE)
}


# ============================================================================
# PSV helper: efficiency stat exclusion list
# ============================================================================

#' Get efficiency stat columns to exclude from PSV
#'
#' Returns the subset of \code{.get_psr_skill_cols()} that are efficiency/ratio
#' stats. These are excluded from PSV because they are ratios (not additive
#' counts) and are redundant when their numerator and denominator are already
#' included as rate stats.
#'
#' @return Character vector
#' @keywords internal
.get_psr_efficiency_cols <- function() {
  c(
    "shot_accuracy", "goals_per_shot", "pass_accuracy",
    "tackle_success", "duel_success", "aerial_success",
    "big_chance_conversion", "final_third_pass_acc",
    "long_ball_accuracy", "cross_accuracy",
    "fwd_zone_pass_accuracy", "open_play_pass_accuracy",
    "crosses_open_play_accuracy", "bad_touch_rate",
    "keeper_sweeper_accuracy", "keeper_throws_accuracy", "errors_total_p90",
    "headed_goal_rate", "flick_on_accuracy",
    "back_zone_pass_accuracy", "chipped_pass_accuracy",
    "ibox_goal_rate", "obox_goal_rate",
    "penalty_conversion", "long_pass_own_to_opp_accuracy",
    "fifty_fifty_success", "poss_lost_ctrl_per_touch",
    "save_percentage"
  )
}


# ============================================================================
# Coefficient loading
# ============================================================================

#' Load the bundled PSV position-calibration table
#'
#' Reads \code{inst/extdata/psv_calibration.csv}: per-position factors that put
#' PSV from every position on a common goals footing. Missing file returns an
#' empty table and warns, so callers degrade to uncalibrated rather than error.
#'
#' @return A data.table with \code{axis}, \code{level}, \code{factor} (the
#'   shipped, scale-preserving multiplier), \code{slope} (duplicate of
#'   \code{factor} for interface parity with \code{load_psr_calibration}),
#'   \code{se}, \code{n_obs}, and \code{slope_raw} (the un-normalised fitted
#'   slope \code{factor} was derived from -- see
#'   \code{\link{apply_psv_calibration}} for why the raw slope is not what's
#'   applied).
#' @seealso \code{\link{apply_psv_calibration}}
#' @keywords internal
load_psv_calibration <- function() {
  path <- system.file("extdata", "psv_calibration.csv", package = "panna")
  if (path == "") {
    cli::cli_warn(c(
      "PSV calibration table not found: {.file psv_calibration.csv}",
      "i" = "PSV will be returned uncalibrated (all factors 1)."
    ))
    return(data.table::data.table(axis = character(0), level = character(0),
                                   factor = numeric(0)))
  }
  data.table::as.data.table(utils::read.csv(path, stringsAsFactors = FALSE))
}

#' Apply the PSV position calibration
#'
#' Multiplies \code{psv} (and \code{osv}/\code{dsv} when present, so
#' \code{osv + dsv == psv} is preserved) by that player's position factor.
#'
#' \strong{Apply this BEFORE the league offsets, not after.} This LOOKS like it
#' contradicts the project's general calibration-ordering rule (see
#' \code{docs/reference/RATING_CALIBRATION.md}: PSR calibrates \emph{after} its
#' additive league offset, because scaling first was measured to leave the
#' offset itself uncalibrated). PSV's case is different in a way that flips the
#' correct order: PSR's offset is a separately-estimated additive constant that
#' does not depend on PSR's own scale, so PSR can be scaled either side of it.
#' PSV's league offsets are not separate -- they are \code{compute_psr_league_offsets()}
#' -> \code{build_league_network(value_col = "psv")}, i.e. \emph{derived from PSV
#' itself}. Calibrating after that derivation would leave the offsets estimated
#' on uncalibrated input, which is the one ordering the general rule exists to
#' rule out. In step 06 the sequence is: strip \code{psv_league_offset} ->
#' \code{apply_psv_calibration()} -> \code{compute_psr_league_offsets()}. Do not
#' iterate: feeding offset-adjusted PSV back into the network makes each cycle
#' estimate the residual of its own previous output.
#'
#' \strong{The position column must be a RESOLVED position, not the per-match
#' role.} Opta records \code{position == "Substitute"} for anyone appearing off
#' the bench -- roughly 29% of game-log rows as measured 2026-09 (an absolute
#' count would already be stale given the daily Opta scrape; re-measure rather
#' than trust a cached number). Bucketing on that field puts a blend of every
#' position into one group and biases the outfield factors. Resolve each
#' player's modal non-Substitute position first (per season, career fallback);
#' the factors shipped here were derived that way.
#'
#' Factors come from a \strong{leak-free} fit -- season S-1 PSV predicting season
#' S match outcomes, 450-minute prior gate. Fitting them against the same match's
#' goal difference is tautological for PSV (a keeper's PSV is built from that
#' match's saves and goals conceded) and inverts them.
#'
#' \strong{The shipped factors are SCALE-PRESERVING}: the raw fitted slopes
#' (\code{slope_raw}: GK 0.7847, DEF 1.3627, MID 1.5804, FWD 1.9319) are divided
#' by their minute-weighted mean (1.4833) so the overall PSV level is unchanged
#' and only the relative position weighting moves. That matters because these
#' offsets are ADDED to PSR at full strength on the assumption that PSV and PSR
#' share units. Using the raw slopes inflates all of PSV ~1.5x and every league
#' offset with it -- which looks like a large correction (+55% on weak leagues)
#' but is a units artefact. The genuine differential effect on the offsets is
#' about \strong{+4.6%}; the real payoff of this table is to PSV itself, where it
#' cuts goalkeeper share of the top 1% from 4.2x the population rate to ~0.2x.
#'
#' \strong{These figures are a point-in-time measurement (2026-09), not an
#' enforced invariant} -- there is no checked-in script that regenerates
#' \code{psv_calibration.csv} yet (unlike \code{07d_derive_psv_gd_scale.R} for
#' \code{\link{PSV_RELIABILITY_GD_SCALE}}). If the PSR/PSV coefficients are ever
#' retrained, re-derive these factors rather than assume they still hold.
#'
#' @param psv_dt A data.frame/data.table with \code{psv} and a position column.
#' @param position_col Name of the resolved-position column. Default
#'   \code{"pos_grp"}; \code{"primary_position"} and \code{"position"} are used as
#'   fallbacks when present.
#' @param calibration Calibration table; defaults to \code{\link{load_psv_calibration}}.
#'
#' @return \code{psv_dt} with \code{psv} (and \code{osv}/\code{dsv}) scaled, and
#'   an attribute \code{panna_psv_calibrated = TRUE}.
#' @seealso \code{\link{load_psv_calibration}}, \code{\link{compute_psr_league_offsets}}
#' @family psr
#' @export
apply_psv_calibration <- function(psv_dt, position_col = "pos_grp",
                                   calibration = load_psv_calibration()) {
  dt <- data.table::as.data.table(psv_dt)
  if (is.null(calibration) || NROW(calibration) == 0 || nrow(dt) == 0) return(dt)
  if (isTRUE(attr(psv_dt, "panna_psv_calibrated"))) {
    cli::cli_abort(c(
      "These PSV values have already been calibrated.",
      "x" = "Applying the position factors twice would square them.",
      "i" = "Call {.fn apply_psv_calibration} once, before the league offsets."
    ))
  }
  pc <- position_col
  if (!pc %in% names(dt)) {
    pc <- intersect(c("pos_grp", "primary_position", "position"), names(dt))[1]
    if (is.na(pc)) cli::cli_abort("No position column found for PSV calibration.")
  }
  pos <- .psv_position_group(dt[[pc]])
  cal <- calibration[axis == "position"]
  fac <- stats::setNames(cal$factor, cal$level)
  f <- unname(fac[pos])
  f[is.na(f)] <- 1                       # unknown position passes through, as PSR does
  for (col in intersect(c("psv", "osv", "dsv"), names(dt))) {
    data.table::set(dt, j = col, value = as.numeric(dt[[col]]) * f)
  }
  data.table::setattr(dt, "panna_psv_calibrated", TRUE)
  dt[]
}

#' Resolve each row's position group, ignoring the "Substitute" match role
#'
#' Opta's \code{position} is the player's role IN THAT MATCH, so anyone appearing
#' off the bench is recorded as \code{"Substitute"} — 394,248 rows in
#' \code{01_match_stats.rds}, ~29\% of game-log rows. Bucketing on it directly
#' puts a blend of every position into one group. This takes each player's modal
#' NON-Substitute position (minute-weighted, per season, career fallback, then
#' the row's own label as a last resort) and returns the calibration's groups.
#'
#' @param dt data.frame/data.table with \code{player_id}, \code{position} and,
#'   ideally, \code{season_end_year} and \code{total_minutes}.
#' @return Character vector of \code{"GK"}/\code{"DEF"}/\code{"MID"}/\code{"FWD"}/\code{NA},
#'   one per row of \code{dt}.
#' @keywords internal
resolve_position_group <- function(dt) {
  d <- data.table::as.data.table(dt)
  if (!"position" %in% names(d) || !"player_id" %in% names(d)) {
    cli::cli_abort("resolve_position_group needs {.field player_id} and {.field position}.")
  }
  w <- if ("total_minutes" %in% names(d)) as.numeric(d$total_minutes) else rep(1, nrow(d))
  real <- data.table::data.table(player_id = d$player_id, position = as.character(d$position),
                                  w = data.table::fifelse(is.na(w), 0, w))
  if ("season_end_year" %in% names(d)) real[, season_end_year := d$season_end_year]
  real <- real[!is.na(position) & !position %in% c("Substitute", "")]
  # Every row a substitute or blank leaves nothing to resolve FROM. Returning
  # all-NA (which apply_psv_calibration treats as factor 1) is the honest answer;
  # without this guard `pick()` hands data.table a NULL column and the whole call
  # errors. That is not hypothetical: nine league-seasons (Primeira_Liga
  # 2015-2016, Liga_MX, A_League, Super_Lig, Championship, all 2013-2016) carry a
  # blank `position` on 100% of rows. A caller scoped to ONE league-season -- as
  # the game-log export is -- hits it directly, and inside that export's
  # per-league tryCatch an error silently drops the entire league.
  if (nrow(real) == 0L) return(rep(NA_character_, nrow(d)))
  # which.max() on an all-NA/empty tally returns integer(0) -> NULL in j, same
  # failure one group down. Keep the return length at exactly 1.
  pick <- function(pos, wt) {
    t <- tapply(wt, pos, sum, na.rm = TRUE)
    if (length(t) == 0L || all(is.na(t))) return(NA_character_)
    names(t)[which.max(t)]
  }
  career <- real[, .(career_pos = pick(position, w)), by = player_id]
  out <- data.table::data.table(player_id = d$player_id, row_pos = as.character(d$position))
  if ("season_end_year" %in% names(real) && "season_end_year" %in% names(d)) {
    seas <- real[, .(seas_pos = pick(position, w)), by = .(player_id, season_end_year)]
    out[, season_end_year := d$season_end_year]
    out <- merge(out, seas, by = c("player_id", "season_end_year"), all.x = TRUE, sort = FALSE)
  } else out[, seas_pos := NA_character_]
  out <- merge(out, career, by = "player_id", all.x = TRUE, sort = FALSE)
  resolved <- data.table::fcoalesce(out$seas_pos, out$career_pos)
  resolved[is.na(resolved) & !out$row_pos %in% c("Substitute", "")] <-
    out$row_pos[is.na(resolved) & !out$row_pos %in% c("Substitute", "")]
  .psv_position_group(resolved)
}

#' Bucket a position label into the calibration's position groups
#'
#' Accepts three input vocabularies, tried in order: an already-broad label
#' (\code{GK}/\code{DEF}/\code{MID}/\code{FWD}, passed through); a raw Opta
#' match-role string (\code{"Goalkeeper"}, \code{"Defender"}, ...), resolved via
#' the canonical \code{\link{.simplify_position}} rather than a second hand-rolled
#' mapping (review finding, panna#211: an earlier version of this function
#' regex-matched the same vocabulary independently, which is exactly the kind of
#' duplicated classifier this codebase's own gotchas warn drifts silently); or a
#' 16-role \code{classify_role()} code (\code{"CB"}, \code{"DM"}, ...), resolved
#' via \code{.role16_to_broad()} -- needed because
#' \code{apply_psv_calibration()}'s own fallback chain can hand this function a
#' fine-grained \code{primary_position} (see \code{\link{.player_role}}'s
#' comment: that column is "usually already broad... but \[sometimes\] a
#' fine-grained label"). Anything none of the three recognize returns NA, which
#' \code{apply_psv_calibration()} treats as factor 1 (uncalibrated passthrough).
#' @keywords internal
.psv_position_group <- function(p) {
  p <- as.character(p)
  broad <- data.table::fifelse(p %in% c("GK", "DEF", "MID", "FWD"), p, NA_character_)
  raw <- .simplify_position(p)
  role16 <- .role16_to_broad(toupper(p))
  role16[role16 == "OTHER"] <- NA_character_   # only trust a POSITIVE 16-role match
  data.table::fcoalesce(broad, raw, role16)
}

#' Load bundled PSR coefficients
#'
#' Loads pre-trained PSR coefficient CSV files from the package's
#' \code{inst/extdata} directory.
#'
#' @param type One of \code{"margin"}, \code{"offense"}, or \code{"defense"}.
#' @param target One of \code{"xg"} (default, xG differential), \code{"goals"}
#'   (goal differential), or \code{"blend"} (alpha*xG + (1-alpha)*goals; falls
#'   back to \code{"xg"} if the blend files are not yet generated).
#' @param model One of \code{"outfield"} (default) or \code{"gk"} (goalkeeper
#'   sub-model, trained on goal differential).
#'
#' @return A data.frame with columns \code{stat_name}, \code{beta}, and
#'   optionally \code{sd}.
#'
#' @keywords internal
load_psr_coefficients <- function(type = c("margin", "offense", "defense"),
                                   target = c("xg", "goals", "blend"),
                                   model = c("outfield", "gk")) {
  type <- match.arg(type)
  target <- match.arg(target)
  model <- match.arg(model)

  if (model == "gk") {
    # GK sub-model always uses goal diff target
    prefix <- "gk_"
  } else {
    prefix <- switch(target, goals = "gd_", blend = "blend_", "")
  }

  stub <- switch(type, margin = "psr", offense = "osr", defense = "dsr")
  filename <- paste0(prefix, stub, "_coefficients.csv")
  path <- system.file("extdata", filename, package = "panna")

  # Graceful fallback: the blend_ models are generated by a retrain; until then
  # fall back to the xG ("") set so callers (e.g. the blog export) keep working.
  if (path == "" && prefix == "blend_") {
    cli::cli_warn(c(
      "Blended coefficient file not found: {.file {filename}}",
      "i" = "Falling back to xG coefficients. Re-run 07_train_psr_model.R to generate the blend."
    ))
    filename <- paste0(stub, "_coefficients.csv")
    path <- system.file("extdata", filename, package = "panna")
  }

  if (path == "") {
    cli::cli_abort(c(
      "PSR coefficient file not found: {.file {filename}}",
      "i" = "Run {.file data-raw/estimated-skills/07_train_psr_model.R} to generate coefficients."
    ), class = "panna_psr_coef_missing")
  }

  utils::read.csv(path, stringsAsFactors = FALSE)
}


#' Keeper distribution stats: the terms of the keeper PSR fit that count as attack
#'
#' panna#429 (Pete, 2026-11-17): a keeper's PSR is split into OSR and DSR by what
#' each stat is, not by separate OSR/DSR fits. The separate fits had conceding
#' raise DSR (+0.041 per sd on goals_conceded_p90) and errors raise OSR, so Neuer
#' read 0.322 attack / -0.068 defence. Split by meaning on 347 keepers (2025-26):
#' DSR vs goals conceded per 90 went from -0.34 to -0.76
#' (`pannaverse/docs/reviews/panna-validity-2026-11/gk_split_walkthrough.R`).
#' @keywords internal
#' @noRd
GK_DISTRIBUTION_STATS <- c("passes_p90_kadj", "passes_accurate_p90_kadj", "long_balls_p90_kadj",
                           "keeper_throws_p90_kadj", "touches_p90_kadj",
                           # raw names too, in case a caller scores the unadjusted columns
                           "passes_p90", "passes_accurate_p90", "long_balls_p90", "keeper_throws_p90", "touches_p90")

#' Split the keeper PSR coefficients into an attack set and a defence set
#'
#' Returns the margin coefficient table twice: `osr` keeps only the
#' distribution betas (\code{GK_DISTRIBUTION_STATS}), `dsr` keeps every other
#' beta. PSR and PSV are linear in the betas (and centering is linear), so the
#' two scores add to the margin score exactly.
#' @param margin_coef Keeper margin coefficient data.frame (`stat_name`, `beta`, optionally `sd`).
#' @param present Column names in the data being scored. A distribution stat that
#'   is absent there scores 0 in the margin fit too, so it is left out of both sets.
#' @return list(osr, dsr). Either is NULL when it has no non-zero beta on a
#'   present column: the caller then gives that side 0 and the other side all of PSR.
#' @keywords internal
#' @noRd
.gk_split_coefficients <- function(margin_coef, present = NULL) {
  stopifnot(all(c("stat_name", "beta") %in% names(margin_coef)))
  is_dist <- margin_coef$stat_name %in% GK_DISTRIBUTION_STATS
  ok <- if (is.null(present)) rep(TRUE, nrow(margin_coef)) else margin_coef$stat_name %in% present
  osr <- margin_coef; osr$beta[!is_dist] <- 0
  dsr <- margin_coef; dsr$beta[is_dist] <- 0
  live <- function(cf) any(cf$beta != 0 & ok)
  list(osr = if (live(osr)) osr else NULL, dsr = if (live(dsr)) dsr else NULL)
}

# Keeper components when one side of the split is empty: that side is 0, the other is all of the total.
.gk_fill_components <- function(res, osr_empty, total = "psr", o = "osr", d = "dsr") {
  data.table::setDT(res)
  if (osr_empty) { res[, (o) := 0]; res[, (d) := get(total)] } else { res[, (o) := get(total)]; res[, (d) := 0] }
  res
}

#' Load optional OSR/DSR coefficients, returning NULL only when the file is absent
#'
#' The offense/defense split is optional: when its coefficient file has not
#' been generated, callers fall back to margin-only scoring. Only the
#' "file not found" condition is treated as absent. Any other error (for
#' example a corrupt file that \code{read.csv} cannot parse) propagates, so a
#' broken file cannot silently drop the components from published ratings.
#'
#' @param ... Passed to \code{load_psr_coefficients()}.
#' @return A data.frame, or NULL if the coefficient file does not exist.
#' @keywords internal
#' @noRd
.load_psr_coef_optional <- function(...) {
  tryCatch(load_psr_coefficients(...),
           panna_psr_coef_missing = function(e) NULL)
}


#' Compute PSR from skills using bundled coefficients
#'
#' Convenience wrapper that loads pre-trained coefficients and computes
#' PSR with OSR/DSR decomposition. Automatically routes goalkeepers through
#' a separate GK sub-model (trained on goal differential with GK-specific
#' features) and outfield players through the standard xG-based model.
#'
#' GKs and outfield players are centered separately within their respective
#' populations, then combined.
#'
#' @param skills Player skill data (output of \code{estimate_player_skills()}
#'   or \code{load_opta_skills()}).
#' @param center Logical. Center PSR around position-group mean (default TRUE).
#' @param target Outfield coefficient set: \code{"blend"} (default,
#'   \code{0.6 * xG + 0.4 * goals}), \code{"xg"}, or \code{"goals"}. The GK
#'   sub-model always uses goal differential regardless.
#'
#'   Default moved \code{"xg"} -> \code{"blend"} (panna#214). The xG-trained
#'   set cannot reward finishing by construction — \code{npg_minus_npxg_per90}
#'   is precisely the part of scoring xG does not capture — which made the net
#'   effect of an extra non-penalty goal NEGATIVE (-0.059) and left Messi 93rd
#'   among outfielders. Measured out-of-sample (prior-season rating -> next
#'   season's matches, fit <=2022 / test >=2023, n = 15,912), blend is the only
#'   set never worse than second: best on xG difference (test R2 0.1664 vs
#'   0.1618 xG / 0.1611 goals) and a statistical tie for best on goal
#'   difference (0.1428 vs 0.1431 goals / 0.1360 xG). Differences across sets
#'   are small (<1 R2 point), so the switch costs no predictive accuracy while
#'   materially improving valuation.
#' @param position_means Within-position normalization specification used to
#'   center skill columns before scoring: \code{NULL} (no cross-position
#'   centering), \code{"self"} (compute \code{weighted_90s}-weighted per-role
#'   means directly from \code{skills} via \code{compute_skill_role_means()},
#'   eliminating raw-vs-shrunk scale bias across seasons and stat-definition
#'   shifts, panna#449), or a pre-computed lookup table (see
#'   \code{\link{load_position_role_means}}).
#' @param gk_goal_scale \strong{Superseded} by
#'   \code{\link{apply_psr_calibration}}, which covers goalkeepers along with
#'   every other position AND is applied at the correct point (after the
#'   cross-league offsets). Defaults to \code{1} (no-op). Retained only so a
#'   caller can pin the old panna#202 behaviour by passing
#'   \code{GK_PSR_GOAL_SCALE} and skipping \code{apply_psr_calibration()};
#'   doing both would double-scale keepers.
#' @param is_gk Optional logical vector, one per row of \code{skills}, marking
#'   rows to route to the GK sub-model. \code{NULL} (default) computes it via
#'   \code{\link{.detect_gk_rows}} on \code{skills} -- as of 2026-09-14, this
#'   is the SAME majority-vote GK router \code{\link{compute_player_psv}}
#'   uses (previously this function used a plain \code{primary_position ==
#'   "GK"} check and never benefited from the substitute-keeper routing fix,
#'   panna PR #248). Pass this explicitly when scoring REPEATED SLICES of a
#'   larger population (looping per season, date, or fixture) -- see
#'   \code{\link{compute_player_psv}}'s \code{is_gk} docs for why
#'   \code{.detect_gk_rows()} is not scope-invariant on its own.
#'
#' @return A data.table with \code{psr}, \code{osr}, \code{dsr} columns.
#'
#' @keywords internal
compute_player_psr <- function(skills, center = TRUE,
                                target = c("blend", "xg", "goals"),
                                position_means = NULL,
                                gk_goal_scale = 1,
                                is_gk = NULL,
                                role_override = NULL) {
  target <- match.arg(target)
  dt <- data.table::as.data.table(skills)
  if (!is.null(is_gk)) {
    if (length(is_gk) != nrow(dt)) {
      cli::cli_abort("{.arg is_gk} must have one entry per row of {.arg skills} ({nrow(dt)}), got {length(is_gk)}.")
    }
    if (!is.logical(is_gk)) {
      cli::cli_abort("{.arg is_gk} must be a logical vector, got {.cls {class(is_gk)}}.")
    }
    if (anyNA(is_gk)) {
      cli::cli_abort("{.arg is_gk} must not contain NA -- resolve to TRUE/FALSE before calling.")
    }
  }

  # Split GKs from outfield players. Computed BEFORE position normalization
  # (and passed into it explicitly) so the two agree. Defaults to
  # .detect_gk_rows() (the same majority-vote router compute_player_psv()
  # uses) rather than the old plain primary_position == "GK" check -- see
  # the is_gk roxygen above.
  if (is.null(is_gk)) is_gk <- .detect_gk_rows(dt)
  if (!is.null(role_override) && length(role_override) != nrow(dt)) {
    cli::cli_abort(c(
      "`role_override` must have one entry per row of `skills`.",
      "x" = "Got {length(role_override)} for {nrow(dt)} row{?s}."))
  }
  dt <- .position_normalize_skills(dt, position_means, is_gk = is_gk,
                                   role_override = role_override)

  # When position_means = "self", every role (including GK) is already centered
  # on its weighted_90s-weighted skill mean (so weighted mean psr_raw == 0 in
  # every role). Running unweighted calculate_psr(center = TRUE) separately on
  # outfield vs GK afterwards would let inactive/retired low-minute keepers
  # shift active GKs relative to outfielders (panna#449).
  inner_center <- if (identical(position_means, "self")) FALSE else center

  has_gks <- any(is_gk, na.rm = TRUE)
  has_outfield <- any(!is_gk, na.rm = TRUE)

  results <- list()

  # --- Outfield model: xG/GD target, outfield features ---
  if (has_outfield) {
    outfield_skills <- dt[!is_gk]
    margin_coef <- load_psr_coefficients("margin", target = target)

    # Route osr/dsr through the shared loader rather than rebuilding the prefix
    # here: it already maps goals -> "gd_" / blend -> "blend_" and carries the
    # blend-missing fallback. The old inline `if (target == "goals") "gd_"`
    # silently resolved blend to the xG files, so target = "blend" would have
    # mixed a blend margin with xG components.
    osr_coef <- .load_psr_coef_optional("offense", target = target)
    dsr_coef <- .load_psr_coef_optional("defense", target = target)

    if (!is.null(osr_coef) && !is.null(dsr_coef)) {
      results$outfield <- calculate_psr_components(
        outfield_skills, margin_coef, osr_coef, dsr_coef, center = inner_center
      )
    } else {
      results$outfield <- calculate_psr(outfield_skills, margin_coef, center = inner_center)
    }
  }

  # --- GK model: goal diff target, GK-specific features ---
  if (has_gks) {
    gk_skills <- dt[is_gk]

    # Check if trained GK coefficients exist
    gk_psr_path <- system.file("extdata", "gk_psr_coefficients.csv",
                                package = "panna")

    if (gk_psr_path != "") {
      gk_margin_coef <- utils::read.csv(gk_psr_path, stringsAsFactors = FALSE)

      # Check if all betas are zero (placeholder -- model not yet trained)
      if (all(gk_margin_coef$beta == 0)) {
        cli::cli_inform(c(
          "i" = "GK PSR coefficients are placeholders (all zero).",
          "i" = "Run {.file 07_train_psr_model.R} to train the GK sub-model.",
          "i" = "GKs will have PSR = 0 until trained."
        ))
      }

      # OSR/DSR from the margin fit, split by what each stat is (panna#429). The
      # gk_osr/gk_dsr coefficient files are no longer read: their separate fits
      # had conceding raise DSR and errors raise OSR.
      gk_sp <- .gk_split_coefficients(gk_margin_coef, present = names(gk_skills))
      results$gk <- if (is.null(gk_sp$osr) || is.null(gk_sp$dsr)) {
        .gk_fill_components(calculate_psr(gk_skills, gk_margin_coef, center = inner_center), osr_empty = is.null(gk_sp$osr))
      } else {
        calculate_psr_components(gk_skills, gk_margin_coef, gk_sp$osr, gk_sp$dsr, center = inner_center)
      }

      # Legacy GK-only scale. Superseded by the position calibration applied to
      # the combined table below, which covers GK too -- so this defaults to 1
      # (no-op) and exists only so a caller pinning the old behaviour still
      # works. Passing both would double-scale keepers.
      results$gk <- .scale_gk_psr(results$gk, gk_goal_scale)
    } else {
      # No GK model at all -- warn and assign zeros
      cli::cli_warn("GK coefficient files not found. GKs will have PSR = 0.")
      id_cols <- intersect(
        c("player_id", "player_name", "season_end_year", "primary_position",
          "weighted_90s", "total_minutes", "competition", "n_matches"),
        names(gk_skills)
      )
      gk_result <- gk_skills[, id_cols, with = FALSE]
      gk_result[, c("psr_raw", "psr", "osr", "dsr") := 0]
      results$gk <- gk_result
    }
  }

  # NOTE: calibration is deliberately NOT applied here. Both axes are applied
  # by apply_psr_calibration() AFTER the additive cross-league offsets, because
  # the published rating is `psr * factor + offset` -- scaling before the offset
  # leaves the offset uncalibrated and dilutes the correction (measured: it cut
  # the position-slope equalisation from a 0.058 spread to 0.195).
  combined <- data.table::rbindlist(results, fill = TRUE, use.names = TRUE)
  # Mark that keepers were already scaled, so apply_psr_calibration() can refuse
  # to scale them twice (0.5 * 0.6411 ~= 0.32 instead of one or the other).
  #
  # As a COLUMN, not only an attribute. `rbindlist()` drops attributes -- hence
  # the re-stamp here -- but so does `merge()`, and merge is exactly what both
  # export paths run between computing PSR and calibrating it (the league-offset
  # join in 08b and 06). An attribute-only marker is therefore silently gone by
  # the time the guard reads it, which defeats the guard in the one code shape
  # this pipeline actually uses. A column survives merge, rbindlist(fill=TRUE)
  # and subsetting. The attribute is kept alongside it for any caller still
  # reading it.
  if (!isTRUE(all.equal(gk_goal_scale, 1))) {
    combined[, panna_gk_scaled := TRUE]
    data.table::setattr(combined, "panna_gk_scaled", TRUE)
  }
  combined
}

#' Apply the per-position PSR calibration
#'
#' Multiplies each row's rating columns by its position factor from
#' \code{\link{load_psr_calibration}}, so a unit of PSR means the same amount of
#' goal difference regardless of position. Scales \code{psr}/\code{osr}/
#' \code{dsr}/\code{psr_raw} together, preserving \code{osr + dsr == psr}.
#'
#' Positions absent from the table (including \code{NA} \code{primary_position})
#' pass through with a factor of 1 rather than becoming \code{NA}.
#'
#' @param dt Combined PSR table with \code{primary_position}.
#' @param calibration Calibration table, or \code{NULL} to skip entirely.
#' @keywords internal
#' @noRd
.calibrate_psr_positions <- function(dt, calibration) {
  if (is.null(calibration) || NROW(calibration) == 0) return(dt)
  if (NROW(dt) == 0 || !"primary_position" %in% names(dt)) return(dt)
  dt <- data.table::as.data.table(dt)
  f <- .psr_calibration_factor(calibration, "position", dt$primary_position)
  if (all(f == 1)) return(dt[])
  for (col in intersect(c("psr_raw", "psr", "osr", "dsr"), names(dt))) {
    data.table::set(dt, j = col, value = dt[[col]] * f)
  }
  dt[]
}


#' Is a player-season eligible for a PSR leaderboard? (panna#215)
#'
#' Returns a logical vector, one per row — deliberately NOT a filtered table.
#' A low-minutes rating is still that player's best available estimate; it is
#' only too noisy to \emph{rank} against a full season. Keep the rows, flag
#' them, and let the display decide.
#'
#' Without this, 23 of the outfield top 100 are sub-15-nineties part-seasons
#' (Totti 7.0, Pinilla 5.5, Pastore 9.7).
#'
#' @param psr_dt Table containing \code{weighted_90s}.
#' @param min_90s Minimum weighted 90s; defaults to
#'   \code{\link{MIN_90S_PSR_LEADERBOARD}}.
#' @param season_coverage Optional table from \code{\link{psr_season_coverage}}.
#'   When supplied, a row must also sit in a season with enough Opta coverage
#'   (\code{\link{psr_season_covered}}); \code{NULL} (default) applies the
#'   workload bar alone. Needs \code{season_end_year} in \code{psr_dt}.
#' @return Logical vector. \code{NA} or missing \code{weighted_90s} is treated
#'   as NOT eligible — an unknown workload cannot clear a workload bar.
#' @family psr
#' @export
psr_leaderboard_eligible <- function(psr_dt, min_90s = MIN_90S_PSR_LEADERBOARD,
                                     season_coverage = NULL) {
  dt <- data.table::as.data.table(psr_dt)
  if (!"weighted_90s" %in% names(dt)) {
    cli::cli_abort(c(
      "{.arg psr_dt} must contain {.field weighted_90s}.",
      "i" = "Eligibility is a workload bar; without minutes it cannot be judged."
    ))
  }
  w <- suppressWarnings(as.numeric(dt$weighted_90s))
  ok <- !is.na(w) & is.finite(w) & w >= min_90s
  if (!is.null(season_coverage)) ok <- ok & psr_season_covered(dt, season_coverage)
  ok
}


#' Matches per season with real player stats
#'
#' Counts distinct matches per \code{season_end_year} in a match-level stats
#' table (one row per player-match, as built by step 01 of the skills pipeline).
#' Those rows already carry the minimum-minutes filter, so a match only counts
#' if it has player box-score data -- which is what PSR needs, and what early
#' Opta seasons mostly lack (panna#221).
#'
#' @param match_stats Table with \code{match_id} and either
#'   \code{season_end_year} or \code{season}.
#' @return \code{data.table(season_end_year, n_matches)}, one row per season.
#' @family psr
#' @export
psr_season_coverage <- function(match_stats) {
  dt <- data.table::as.data.table(match_stats)
  if (!"match_id" %in% names(dt)) {
    cli::cli_abort("{.arg match_stats} must contain {.field match_id}.")
  }
  if (!"season_end_year" %in% names(dt)) {
    if (!"season" %in% names(dt)) {
      cli::cli_abort("{.arg match_stats} needs {.field season_end_year} or {.field season}.")
    }
    # by label, never by exact "YYYY-YYYY" match (CLAUDE.md season rule)
    dt <- data.table::copy(dt)
    dt[, season_end_year := as.integer(extract_season_end_year(season))]
  }
  dt[!is.na(season_end_year) & !is.na(match_id),
     .(n_matches = data.table::uniqueN(match_id)),
     by = .(season_end_year = as.integer(season_end_year))][order(season_end_year)]
}


#' Is a player-season in a season with enough Opta coverage? (panna#221)
#'
#' Returns a logical vector, one per row -- a flag, not a filter. Opta's first
#' seasons are sparse (2014: 822 matches with player stats against ~6,000 in a
#' normal season), so one well-covered club tops any cross-season table. Pair
#' with \code{\link{psr_leaderboard_eligible}}, which accepts this gate through
#' its \code{season_coverage} argument so consumers need not know about it.
#'
#' The latest season in \code{season_coverage} always passes: it can be in
#' progress and so legitimately short, and the ramp-up seasons this gate exists
#' for are never the latest. A season absent from the table, or an \code{NA}
#' season, is NOT covered -- unknown coverage cannot clear a coverage bar.
#' An empty \code{season_coverage}, or one ending before the latest season in
#' \code{psr_dt}, is an error: either means it was not built from the full
#' match-stats table.
#'
#' @param psr_dt Table containing \code{season_end_year}.
#' @param season_coverage Table from \code{\link{psr_season_coverage}}.
#' @param min_matches Minimum matches; defaults to
#'   \code{\link{MIN_MATCHES_PSR_SEASON}}.
#' @return Logical vector.
#' @family psr
#' @export
psr_season_covered <- function(psr_dt, season_coverage,
                               min_matches = MIN_MATCHES_PSR_SEASON) {
  dt <- data.table::as.data.table(psr_dt)
  if (!"season_end_year" %in% names(dt)) {
    cli::cli_abort("{.arg psr_dt} must contain {.field season_end_year}.")
  }
  if (!all(c("season_end_year", "n_matches") %in% names(season_coverage))) {
    cli::cli_abort(
      "{.arg season_coverage} must come from {.fn psr_season_coverage}.")
  }
  sey <- suppressWarnings(as.integer(dt$season_end_year))
  cov_years <- suppressWarnings(as.integer(season_coverage$season_end_year))
  # An empty table made max() -Inf, so every season counted as "latest" and
  # passed: the gate failed open on exactly the input a broken upstream gives.
  if (!any(!is.na(cov_years))) {
    cli::cli_abort(c(
      "{.arg season_coverage} has no seasons, so coverage cannot be judged.",
      "i" = "Build it from the full match-stats table with {.fn psr_season_coverage}."))
  }
  latest <- max(cov_years, na.rm = TRUE)
  # A coverage table that stops before the seasons being judged was built from a
  # subset; its "latest" is then some thin season, which would wrongly pass.
  if (any(sey > latest, na.rm = TRUE)) {
    cli::cli_abort(c(
      "{.arg season_coverage} ends at {latest} but {.arg psr_dt} has later seasons.",
      "i" = "Build it from the full match-stats table, not a subset."))
  }
  n <- season_coverage$n_matches[match(sey, cov_years)]
  !is.na(sey) & ((!is.na(n) & n >= min_matches) | sey == latest)
}

#' Load the PSR calibration table
#'
#' Per-position and per-season multipliers putting PSR on a common
#' goals-per-90 footing (panna#202/#213/#214). See
#' \code{inst/extdata/psr_calibration.csv}.
#'
#' Derived leak-free: each player's season S-1 rating predicts season S
#' matches, minute-weighted and summed per position group, entered as
#' own-minus-opponent differences against actual goal difference. The fitted
#' slope for a cell is how much goal difference one unit of its rating actually
#' buys, so multiplying by that slope maps the cell into goal units.
#'
#' Estimated as two SEPARABLE marginals, not 6 x 13 joint cells: each marginal
#' is well powered, the joint would be mostly sampling noise.
#'
#' \strong{The factor IS the slope}, so calibrated PSR is denominated in goals:
#' if \code{GD = slope * psr}, then \code{psr * slope} regresses on goal
#' difference with a coefficient of 1. Verified after application -- every
#' position lands at 0.97-1.02 and every season at 0.98-1.03 (sd around 1 of
#' 0.015). A player with calibrated PSR 0.30 contributed about 0.30 goals of
#' difference per 90, whatever their position or era.
#'
#' @return data.table with \code{axis} ("position"/"season"), \code{level},
#'   \code{factor}, plus the underlying \code{slope}/\code{se} for auditing.
#' @family psr
#' @export
load_psr_calibration <- function() {
  path <- system.file("extdata", "psr_calibration.csv", package = "panna")
  if (path == "") {
    cli::cli_warn(c(
      "PSR calibration table not found: {.file psr_calibration.csv}",
      "i" = "Ratings will be returned uncalibrated (all factors 1)."
    ))
    return(data.table::data.table(axis = character(0), level = character(0),
                                   factor = numeric(0)))
  }
  data.table::as.data.table(utils::read.csv(path, stringsAsFactors = FALSE))
}

#' Look up a calibration factor, defaulting to 1
#'
#' An unknown key returns 1 (no adjustment) rather than NA. That matters most
#' for the CURRENT season: its factor can only be estimated once the FOLLOWING
#' season's matches exist, so the newest season is always uncalibrated by
#' construction and must pass through untouched rather than becoming NA.
#'
#' @keywords internal
#' @noRd
.psr_calibration_factor <- function(calibration, axis_name, keys) {
  if (is.null(calibration) || nrow(calibration) == 0) return(rep(1, length(keys)))
  tab <- calibration[calibration$axis == axis_name, ]
  if (nrow(tab) == 0) return(rep(1, length(keys)))
  # column is `level`, NOT `key`: `key` is a reserved argument of
  # data.table::data.table(), so a column of that name cannot be constructed
  # literally (`data.table(axis = ..., key = ...)` sets a key instead of adding
  # a column, and errors).
  f <- tab$factor[match(as.character(keys), as.character(tab$level))]
  f[is.na(f) | !is.finite(f) | f <= 0] <- 1
  f
}

#' Apply the PSR calibration (position and season)
#'
#' Puts every position and season on a common goals-per-90 footing, so 0.1 PSR
#' means the same amount of goal difference for a keeper in 2016 and a striker
#' in 2025.
#'
#' \strong{Call this AFTER the cross-league offsets.} The published rating is
#' \code{psr * factor + offset}; scaling before the additive offset leaves the
#' offset itself uncalibrated and dilutes the correction. Measured: applying
#' position before the offset equalised position slopes to a spread of only
#' 0.195, versus 0.058 when applied after.
#'
#' The season axis is skipped when \code{season_end_year} is absent (e.g. the
#' weekly snapshot path, which is keyed on \code{snapshot_date}), so this is
#' safe to call from any consumer.
#'
#' @param psr_dt PSR table with \code{primary_position}, optionally
#'   \code{season_end_year}.
#' @param calibration Calibration table; defaults to the shipped one. Pass
#'   \code{NULL} to skip.
#' @param role_mix Optional table of each player's role8 minutes shares
#'   (\code{player_id}, \code{pos10}, \code{share}, plus \code{season_end_year}
#'   for a seasonal table). When given, the position axis uses the 10
#'   \code{pos10} factors weighted by each player's mix (panna#216) instead of
#'   the 4-bucket \code{position} factors keyed on \code{primary_position}.
#' @param role_mix_by Columns joining \code{psr_dt} to \code{role_mix}.
#' @return \code{psr_dt} with rating columns calibrated on both axes.
#' @family psr
#' @export
apply_psr_calibration <- function(psr_dt, calibration = load_psr_calibration(),
                                  role_mix = NULL, role_mix_by = "player_id") {
  dt <- data.table::as.data.table(psr_dt)
  if (is.null(calibration) || NROW(calibration) == 0 || nrow(dt) == 0) return(dt)
  # Guard the one way this can be silently wrong: calibrating a table whose
  # keepers were already scaled by the superseded gk_goal_scale would apply
  # ~0.5 twice (~0.32).
  #
  # Check the COLUMN first and the attribute second. Both export paths merge the
  # league offsets onto the ratings between computing and calibrating them, and
  # merge() drops R attributes -- so on the attribute alone this guard is already
  # gone by the time it runs, in exactly the code shape the pipeline uses.
  # NB isTRUE() takes a length-1 logical, so isTRUE(c(TRUE, TRUE)) is FALSE --
  # wrapping the whole column in it would make this guard never fire. Reduce to
  # a scalar with any() FIRST, then test that.
  .gk_marked <- isTRUE(attr(dt, "panna_gk_scaled")) ||
    ("panna_gk_scaled" %in% names(dt) &&
       isTRUE(any(as.logical(dt[["panna_gk_scaled"]]), na.rm = TRUE)))
  if (.gk_marked) {
    cli::cli_abort(c(
      "These ratings were already scaled by {.arg gk_goal_scale}.",
      "x" = "Calibrating again would double-scale goalkeepers.",
      "i" = "Use {.emph either} {.arg gk_goal_scale} (superseded) {.emph or} {.fn apply_psr_calibration}, not both."
    ))
  }
  if (!is.null(role_mix)) {
    dt <- .calibrate_psr_pos10(dt, calibration, role_mix, by = role_mix_by)
  } else {
    dt <- .calibrate_psr_positions(dt, calibration)
  }
  if ("season_end_year" %in% names(dt)) {
    dt <- apply_psr_season_calibration(dt, calibration)
  }
  dt[]
}

#' Apply per-season PSR calibration
#'
#' Multiplies \code{psr}/\code{osr}/\code{dsr}/\code{psr_raw} by the season
#' factor from \code{\link{load_psr_calibration}}, preserving
#' \code{osr + dsr == psr}. Applied AFTER \code{\link{compute_player_psr}}
#' (which cannot see the season) and alongside the cross-league offsets.
#'
#' Seasons absent from the table pass through unchanged — see
#' \code{.psr_calibration_factor}.
#'
#' @param psr_dt PSR table containing \code{season_end_year}.
#' @param calibration Calibration table; defaults to the shipped one.
#' @return \code{psr_dt} with rating columns season-calibrated.
#' @family psr
#' @export
apply_psr_season_calibration <- function(psr_dt, calibration = load_psr_calibration()) {
  dt <- data.table::as.data.table(psr_dt)
  if (nrow(dt) == 0) return(dt)
  if (!"season_end_year" %in% names(dt)) {
    cli::cli_abort(c(
      "{.arg psr_dt} must contain {.field season_end_year} to apply season calibration.",
      "i" = "Call this after the season has been stamped onto the ratings."
    ))
  }
  f <- .psr_calibration_factor(calibration, "season", dt$season_end_year)
  for (col in intersect(c("psr_raw", "psr", "osr", "dsr"), names(dt))) {
    data.table::set(dt, j = col, value = dt[[col]] * f)
  }
  dt[]
}


#' Scale goalkeeper PSR onto the outfield goals footing (panna#202)
#'
#' Multiplies a GK result's rating columns by \code{scale}. Applied to
#' \code{psr}, \code{osr}, \code{dsr} and \code{psr_raw} together so the
#' \code{osr + dsr == psr} identity survives and the pre-centering value stays
#' consistent with the centered one. A \code{scale} of 1 is an exact no-op, so
#' callers can reproduce pre-#202 behaviour.
#'
#' @param gk_result GK rating table from \code{calculate_psr_components()} or
#'   \code{calculate_psr()}.
#' @param scale Multiplier; see \code{GK_PSR_GOAL_SCALE}.
#' @return \code{gk_result} with its rating columns scaled.
#' @keywords internal
#' @noRd
.scale_gk_psr <- function(gk_result, scale) {
  if (is.null(gk_result) || nrow(gk_result) == 0) return(gk_result)
  if (!is.numeric(scale) || length(scale) != 1L || !is.finite(scale)) {
    cli::cli_abort("{.arg gk_goal_scale} must be a single finite number.")
  }
  if (isTRUE(all.equal(scale, 1))) return(gk_result)
  dt <- data.table::as.data.table(gk_result)
  for (col in intersect(c("psr_raw", "psr", "osr", "dsr"), names(dt))) {
    data.table::set(dt, j = col, value = dt[[col]] * scale)
  }
  # Marker so apply_psr_calibration() can refuse to scale keepers twice.
  data.table::setattr(dt, "panna_gk_scaled", TRUE)
  dt[]
}


# ============================================================================
# Cross-league PSR calibration (transfer-graph offsets)
# ============================================================================

#' Estimate cross-league PSR offsets from the per-game PSV network
#'
#' PSR is computed from box-score skill rates, which vary little across leagues,
#' so a strong player in a weak league posts an inflated PSR. This computes a
#' per-league additive offset to neutralize that, using PSR's own per-game
#' analogue — \strong{PSV} — through the same-season co-occurrence network
#' (\code{\link{build_league_network}}): every same-season pairing a player
#' straddles (domestic + continental + international) is solved jointly via a
#' player-season fixed effect. Because PSV is PSR's own per-game value, the
#' resulting offset is on the right scale and is applied to PSR directly (no
#' cross-metric rescaling). Each metric league-adjusts with its own signal —
#' EPR uses the EPV network, PSR uses the PSV network, Panna needs none (RAPM
#' already controls opponents).
#'
#' Game-log league codes (e.g. \code{ENG}, \code{AUS}) are mapped to the
#' displayed competition names (\code{EPL}, \code{A_League}) via
#' \code{\link{to_opta_league}} so the result joins straight onto the seasonal
#' PSR table.
#'
#' @param game_logs Per-game data with \code{player_id}, \code{league},
#'   \code{total_minutes}, \code{psv}, and \code{season}/\code{season_end_year}
#'   (the rbinded \code{game_logs_*.parquet} files).
#' @param big5 Big-5 anchor league codes (game-log 3-letter form). Default the
#'   five majors.
#' @param shrink_k Small-N shrinkage passed to \code{build_league_network}
#'   (default 3 — gentle).
#' @param bucket_years Bridge window passed to \code{build_league_network}.
#'   Default 1 (same-season network — current production). Set 2 to also bridge
#'   leagues straddled across adjacent seasons, which widens under-connected
#'   leagues (Argentina/Saudi/MLS) while leaving well-connected ones ~unchanged.
#' @param verbose Print the offset table. Default TRUE.
#'
#' @return A data.table with columns \code{league} (display competition name),
#'   \code{offset} (add to PSR), and \code{n_bridge}.
#'
#' @seealso \code{\link{build_league_network}}, \code{\link{apply_psr_league_offsets}}
#' @family league offsets
#' @export
compute_psr_league_offsets <- function(game_logs,
                                       big5 = c("ENG", "ESP", "GER", "ITA", "FRA"),
                                       shrink_k = 3, bucket_years = 1L,
                                       verbose = FALSE) {
  net <- build_league_network(game_logs, value_col = "psv", big5 = big5,
                              shrink_k = shrink_k, bucket_years = bucket_years,
                              verbose = FALSE)
  # Map game-log league codes -> displayed competition names (EPL, A_League, ...)
  net[, comp := vapply(league, function(L)
    tryCatch(to_opta_league(L), error = function(e) L), character(1))]
  out <- net[, .(league = comp, offset = round(offset, 4), n_bridge)]
  if (isTRUE(verbose)) {
    cat("\n== PSR league offsets (PSV network, Big-5-equivalent) ==\n")
    cat("offset is ADDED to psr; negative = league inflates PSR.\n")
    print(out[order(offset)])
  }
  out[]
}


# Rows whose league has no (non-NA) offset get an offset of 0 downstream, which
# is indistinguishable from a league genuinely centred on the reference (review
# R094). The 0 is kept (documented behaviour, healthy output unchanged); this
# makes the gap visible with the league list and counts. `offsets` needs
# columns `league` and `.off`.
# Reported as a message, not a warning: on healthy data six cup/bridge
# competitions (Libertadores, Leagues Cup, Club World Cup, ...) deliberately
# have no offset, so a warning would fire every run and be ignored. Rows with
# league NA (players with no domestic competition, by design) are not counted.
.warn_leagues_without_offset <- function(leagues, offsets, context, minutes = NULL) {
  keep <- !is.na(leagues)
  leagues <- leagues[keep]
  if (!is.null(minutes)) minutes <- minutes[keep]
  if (!length(leagues)) return(invisible(character()))
  ok <- leagues %in% offsets$league[!is.na(offsets$.off)]
  n_bad <- sum(!ok)
  if (n_bad == 0L) return(invisible(character()))
  bad_lg <- sort(unique(as.character(leagues[!ok])), na.last = TRUE)
  mins <- if (is.null(minutes)) "" else
    sprintf(" (%s minutes)", format(round(sum(as.numeric(minutes)[!ok], na.rm = TRUE)), big.mark = ","))
  pct <- round(100 * n_bad / length(leagues), 1)
  n_lg <- length(bad_lg)
  lg_txt <- paste0(utils::head(bad_lg, 10), collapse = ", ")
  if (n_lg > 10) lg_txt <- paste0(lg_txt, ", ...")
  cli::cli_inform(c(
    "!" = "{context}: {n_bad} of {length(leagues)} rows ({pct}%) in {n_lg} league(s) have no league offset and get 0{mins}.",
    "i" = "Leagues: {lg_txt}",
    "i" = "A league with no offset row is treated as centred on the reference; re-run the offsets step if it should have one."
  ))
  invisible(bad_lg)
}

#' Apply cross-league PSR offsets to a PSR table
#'
#' Adds the per-league offset from \code{\link{compute_psr_league_offsets}} to
#' each row's \code{psr}, putting weak-league players on a Big-5-equivalent
#' scale. If \code{osr}/\code{dsr} are present, the offset is split evenly so the
#' \code{osr + dsr = psr} identity is preserved.
#'
#' @param psr_dt A data.table/data.frame with a \code{league} column and a
#'   \code{psr} column (optionally \code{osr}, \code{dsr}).
#' @param offsets Offset table from \code{compute_psr_league_offsets} (columns
#'   \code{league}, \code{offset}).
#' @param verbose Report how many rows / leagues were adjusted. Default FALSE.
#'
#' @return \code{psr_dt} (as data.table) with \code{psr} (and \code{osr},
#'   \code{dsr}) shifted, plus a \code{psr_league_offset} column recording the
#'   applied value. Rows whose league has no offset are unchanged (offset 0).
#'
#' @seealso \code{\link{compute_psr_league_offsets}}
#' @family league offsets
#' @export
apply_psr_league_offsets <- function(psr_dt, offsets, verbose = FALSE) {
  dt <- data.table::as.data.table(psr_dt)
  if (!"league" %in% names(dt) && "competition" %in% names(dt)) {
    dt[, league := competition]
  }
  if (!"league" %in% names(dt)) {
    cli::cli_warn("apply_psr_league_offsets: no {.field league} column; returning unchanged.")
    dt[, psr_league_offset := 0]
    return(dt[])
  }
  off <- data.table::as.data.table(offsets)[, .(league, .off = offset)]
  if (anyDuplicated(off$league)) {
    cli::cli_abort(c(
      "{.arg offsets} has more than one row for league{?s} {.val {unique(off$league[duplicated(off$league)])}}.",
      "x" = "The join would duplicate player rows."
    ))
  }
  .warn_leagues_without_offset(dt$league, off, "apply_psr_league_offsets", minutes = dt$total_minutes)
  dt <- merge(dt, off, by = "league", all.x = TRUE, sort = FALSE)
  dt[is.na(.off), .off := 0]
  dt[, psr := psr + .off]
  if (all(c("osr", "dsr") %in% names(dt))) {
    dt[, osr := osr + .off / 2]
    dt[, dsr := dsr + .off / 2]
  }
  data.table::setnames(dt, ".off", "psr_league_offset")
  if (isTRUE(verbose)) {
    n_adj <- dt[psr_league_offset != 0, .N]
    cli::cli_inform("Applied PSR league offsets to {n_adj} of {nrow(dt)} rows.")
  }
  dt[]
}

#' Zero-center an applied additive league offset across a PSR snapshot or season
#'
#' Cross-league offsets are anchored at Big-5 = 0, so across all ~31 leagues
#' their weighted mean is roughly -0.037. Adding them to a role-centered
#' (zero-mean) PSR shifts the global population mean below zero right before
#' multiplicative position calibration (\code{psr * factor}), which turns
#' position factors into unintended level shifts and biases starter-minutes
#' calibration fits (panna#449). Subtracting a single scalar weighted mean of
#' the offset per snapshot (or per \code{by} group) preserves every relative
#' league and player difference exactly while keeping the population centered
#' at 0 before multiplicative scaling.
#'
#' @param psr_dt data.table with \code{psr} (and optionally \code{osr}/\code{dsr}).
#' @param offset_col Name of the numeric offset column already added to \code{psr}.
#' @param weight_col Name of the weight column (default \code{"weighted_90s"}).
#' @param by Optional character vector of grouping columns (e.g. \code{"season_end_year"}).
#' @return \code{psr_dt} shifted by a scalar constant per group, preserving
#'   \code{osr + dsr == psr}.
#' @keywords internal
#' @noRd
.center_psr_offset <- function(psr_dt, offset_col = "psr_league_offset",
                               weight_col = "weighted_90s", by = NULL) {
  dt <- data.table::as.data.table(psr_dt)
  if (nrow(dt) == 0L || !offset_col %in% names(dt) || !"psr" %in% names(dt)) {
    return(dt[])
  }
  .wmean_off <- function(off, wt) {
    ok <- is.finite(off)
    if (!any(ok)) return(0)
    oo <- off[ok]
    wo <- wt[ok]
    sw <- sum(wo)
    if (sw > 0) sum(wo * oo) / sw else mean(oo)
  }
  w <- if (!is.null(weight_col) && weight_col %in% names(dt)) {
    wv <- as.numeric(dt[[weight_col]])
    wv[!is.finite(wv) | wv < 0] <- 0
    wv
  } else {
    rep(1, nrow(dt))
  }
  if (is.null(by) || length(by) == 0L) {
    m <- .wmean_off(as.numeric(dt[[offset_col]]), w)
    if (is.finite(m) && m != 0) {
      dt[, psr := psr - m]
      if (all(c("osr", "dsr") %in% names(dt))) {
        dt[, osr := osr - m / 2]
        dt[, dsr := dsr - m / 2]
      }
    }
  } else {
    dt[, .cpo_w := w]
    dt[, .cpo_m := .wmean_off(as.numeric(get(offset_col)), .cpo_w), by = by]
    dt[!is.finite(.cpo_m), .cpo_m := 0]
    dt[, psr := psr - .cpo_m]
    if (all(c("osr", "dsr") %in% names(dt))) {
      dt[, osr := osr - .cpo_m / 2]
      dt[, dsr := dsr - .cpo_m / 2]
    }
    dt[, c(".cpo_w", ".cpo_m") := NULL]
  }
  dt[]
}


#' Fold the PSV league offsets into the live-PSV centring constants
#'
#' Step 10b adds a per-league offset to game-log PSV after centring and
#' position calibration (\code{psv + offset * minutes / 90}, with half of it on
#' each of \code{osv} and \code{dsv}). The live scorer computes
#' \code{(f * raw - K) * minutes / 90}, so K has to carry the same offset with
#' the opposite sign or every league's live PSV sits \code{-offset} away from
#' its game-log PSV (panna#516). This subtracts the offset from \code{psr} and
#' half of it from each of \code{osr} and \code{dsr}, which keeps
#' \code{osr + dsr = psr}.
#'
#' League codes are mapped the way 10b maps them (\code{to_opta_league()},
#' falling back to the code itself). A league with no offset row gets 0, as in
#' 10b. The \code{"__default__"} rows are left alone: the live scorer only uses
#' them for a league that has no constants of its own, and such a league has no
#' offset to apply.
#'
#' @param constants data.table of live constants with columns \code{league},
#'   \code{psr}, \code{osr}, \code{dsr}.
#' @param offsets Offset table (columns \code{league} in Opta naming,
#'   \code{offset}), as written to \code{psr_league_offsets.parquet}.
#' @return \code{constants} with \code{psr}/\code{osr}/\code{dsr} shifted and a
#'   \code{psv_league_offset} column recording the per-90 offset used.
#' @keywords internal
.psv_live_fold_league_offsets <- function(constants, offsets) {
  dt <- data.table::copy(data.table::as.data.table(constants))
  off <- data.table::as.data.table(offsets)
  need <- c("league", "psr", "osr", "dsr")
  if (!all(need %in% names(dt))) {
    cli::cli_abort("{.arg constants} needs columns {.val {need}}.")
  }
  if (!all(c("league", "offset") %in% names(off)) || nrow(off) == 0L) {
    cli::cli_abort("{.arg offsets} needs columns {.val league} and {.val offset} and at least one row.")
  }
  if (anyDuplicated(off$league) || anyNA(off$league) || anyNA(off$offset)) {
    cli::cli_abort("{.arg offsets} has a duplicated league, or an NA league or offset.")
  }
  if ("psv_league_offset" %in% names(dt)) {
    cli::cli_abort(c(
      "{.arg constants} already has a {.field psv_league_offset} column.",
      "x" = "Folding the offsets in twice would double them."
    ))
  }
  lgs <- setdiff(unique(dt$league), "__default__")
  opta <- vapply(lgs, function(L) tryCatch(to_opta_league(L), error = function(e) L),
                 character(1))
  per_league <- off$offset[match(opta, off$league)]
  names(per_league) <- lgs
  if (!length(lgs) || all(is.na(per_league))) {
    cli::cli_abort(c(
      "No league in {.arg constants} matched a league in {.arg offsets}.",
      "x" = "The constants would ship without any league offset (panna#516)."
    ))
  }
  no_off <- sort(lgs[is.na(per_league)])
  if (length(no_off)) {
    cli::cli_inform(c(
      "!" = "Live PSV constants: {length(no_off)} league{?s} with no league offset get 0, as in 10b.",
      "i" = "Leagues: {no_off}"
    ))
  }
  per_league[is.na(per_league)] <- 0
  dt[, psv_league_offset := 0]
  dt[league != "__default__", psv_league_offset := unname(per_league[league])]
  dt[, `:=`(psr = psr - psv_league_offset,
            osr = osr - psv_league_offset / 2,
            dsr = dsr - psv_league_offset / 2)]
  dt[]
}


# ============================================================================
# Convenience wrapper: player_psr()
# ============================================================================

#' Get Player Skill Ratings
#'
#' Returns a ranked PSR leaderboard using pre-computed weekly snapshots.
#' Snaps to the nearest weekly date at or before \code{date}. Players under
#' \code{min_90s} weighted nineties are left off the ranking (a name lookup
#' via \code{player} is exempt).
#'
#' @param date Date to query as a \code{Date} or \code{"YYYY-MM-DD"} string.
#'   Defaults to the latest available snapshot.
#' @param player Optional player name filter (partial match, case-insensitive).
#'   E.g., \code{"Salah"} matches "Mohamed Salah".
#' @param n Number of top players to show (default 50, NULL for all).
#' @param min_90s Minimum weighted 90s to appear in the leaderboard (default
#'   \code{\link{MIN_90S_PSR_LEADERBOARD}}, panna#215). Applied through
#'   \code{\link{psr_leaderboard_eligible}} before ranking. Not applied when
#'   \code{player} is given, so a single-player lookup still shows a short
#'   season's rating. Use \code{0} to rank every row.
#' @param position Filter by position group: \code{"GK"}, \code{"DEF"},
#'   \code{"MID"}, \code{"FWD"}, or NULL for all.
#' @param target One of \code{"xg"} (default, xG differential) or
#'   \code{"goals"} (goal differential). Note: weekly snapshots are xG-based;
#'   \code{"goals"} recomputes from skills on-demand (slower).
#' @param source Data source: \code{"remote"} (default, GitHub Releases) or
#'   \code{"local"}.
#'
#' @return A data.table with columns: \code{snapshot_date}, \code{player_name},
#'   \code{primary_position}, \code{psr}, \code{osr}, \code{dsr},
#'   \code{weighted_90s}.
#'
#' @family psr
#' @export
#'
#' @examples
#' \dontrun{
#' # Latest PSR leaderboard
#' player_psr()
#'
#' # As of a specific date
#' player_psr(date = "2026-03-18")
#'
#' # Look up a specific player
#' player_psr(date = "2026-03-18", player = "Salah")
#'
#' # Top midfielders
#' player_psr(position = "MID")
#' }
player_psr <- function(date = NULL, player = NULL, n = 50,
                        min_90s = MIN_90S_PSR_LEADERBOARD,
                        position = NULL, target = c("xg", "goals"),
                        source = c("remote", "local")) {
  source <- match.arg(source)
  target <- match.arg(target)

  if (target == "goals") {
    cli::cli_warn(c(
      "Weekly snapshots are xG-based.",
      "i" = "goal-diff PSR is not pre-computed; returning xG-based PSR."
    ))
  }

  # Load from weekly snapshot parquet (snaps to nearest date <= requested)
  psr <- data.table::as.data.table(
    load_opta_psr_weekly(date = date, source = source)
  )

  if (is.null(psr) || nrow(psr) == 0) {
    cli::cli_abort("No weekly PSR data available{if (!is.null(date)) paste0(' for date ', date) else ''}.")
  }

  # Filter by player name (partial, case-insensitive)
  if (!is.null(player)) {
    target_clean <- tolower(gsub("[^a-zA-Z0-9]", "", player))
    clean_names  <- tolower(gsub("[^a-zA-Z0-9]", "", psr$player_name))
    psr <- psr[grepl(target_clean, clean_names, fixed = TRUE)]
    if (nrow(psr) == 0) {
      cli::cli_abort("No players found matching {.val {player}}.")
    }
  }

  # Filter by position (primary_position values are GK/DEF/MID/FWD)
  if (!is.null(position)) {
    position <- toupper(position)
    valid_positions <- c("GK", "DEF", "MID", "FWD")
    if (!position %in% valid_positions) {
      cli::cli_abort(c(
        "Invalid position: {.val {position}}.",
        "i" = "Valid positions: {paste(valid_positions, collapse = ', ')}"
      ))
    }
    psr <- psr[primary_position == position]
  }

  # Minutes floor for the ranking (panna#215). A name lookup is a profile view,
  # not a ranking, so it keeps short seasons.
  if (is.null(player)) {
    # flag computed outside `[`: inside it, `psr` would resolve to the column
    eligible <- psr_leaderboard_eligible(psr, min_90s = min_90s)
    psr <- psr[eligible]
    if (nrow(psr) == 0) {
      cli::cli_abort(c(
        "No players have at least {min_90s} weighted 90s.",
        "i" = "Lower {.arg min_90s} to rank thinner samples."
      ))
    }
  }

  # Sort by PSR descending
  data.table::setorder(psr, -psr)

  # Limit output
  if (!is.null(n) && nrow(psr) > n) {
    psr <- psr[seq_len(n)]
  }

  # Round numeric columns for display
  num_cols <- names(psr)[vapply(psr, is.numeric, logical(1))]
  for (col in setdiff(num_cols, "weighted_90s")) {
    data.table::set(psr, j = col, value = round(psr[[col]], 3))
  }

  psr
}

# ---- territory-adjusted defensive features -----------------------------------

#' Defensive volume features, adjusted for how much defending was required
#'
#' A defensive box score is mostly a record of how much territory a team lost.
#' Measured 2026-09-15 on 280 ENG centre-back performances: conceding three or
#' more comes with MORE clearances (6.27 vs 5.55) and MORE aerials won (4.27 vs
#' 2.96) than a clean sheet, so counting actions counts being under siege. The
#' shipped DSV pays a centre-back +0.05 for conceding 3+, and four of its six
#' worst-rated performances are clean sheets.
#'
#' Dividing each defensive volume by the opponent's shot count in that
#' team-match, rescaled to a median-territory match, removes that. Combined with
#' role8 position normalization it moves centre-backs from Spearman -0.229 to
#' +0.346 against the opponent-controlled reference — **neither treatment works
#' alone** (territory only -0.034, role8 only -0.134). Evidence and the three
#' denominators tried: pannaverse
#' docs/reviews/DEFENSIVE-RATING-INVESTIGATION-2026-09-15.md.
#'
#' ADDITIVE by design: writes `<feature>_terr` columns and leaves the originals
#' untouched, so nothing downstream changes until a feature list asks for them.
#'
#' Lives beside the xmetrics enrichment and is called from the same shared
#' helper so training and scoring cannot drift — the exact train/serve skew that
#' helper exists to prevent.
#'
#' @param dt Match-level stats with `match_id`, `team_id`, `total_minutes` and
#'   `shots_p90`. Needs BOTH teams of a match present to find the opponent; rows
#'   whose match has only one team get no adjustment (factor 1) rather than a
#'   wrong one.
#' @param cols Defensive volume columns to adjust. Defaults to the set tested.
#' @return `dt` by reference, with `<col>_terr` added.
#' @keywords internal
#' @noRd
.add_territory_features <- function(dt, cols = NULL) {
  need <- c("match_id", "team_id", "total_minutes", "shots_p90")
  if (!all(need %in% names(dt))) return(dt)
  if (is.null(cols)) {
    cols <- c("clearances_p90", "blocks_p90", "interceptions_p90",
              "interceptions_won_p90", "tackles_won_p90", "tackles_p90",
              "aerial_won_p90", "aerial_lost_p90", "duel_won_p90",
              "duel_lost_p90", "ball_recovery_p90", "poss_won_def3rd_p90",
              "blocked_passes_p90", "clearances_effective_p90",
              "last_man_tackle_p90", "six_yard_block_p90")
  }
  cols <- intersect(cols, names(dt))
  if (!length(cols)) return(dt)

  mins <- as.numeric(dt$total_minutes); mins[is.na(mins)] <- 0
  sh <- as.numeric(dt$shots_p90); sh[is.na(sh)] <- 0
  tm <- data.table::data.table(match_id = dt$match_id, team_id = dt$team_id,
                               s = sh * mins / 90)
  tm <- tm[, .(s = sum(s)), by = .(match_id, team_id)]
  two <- tm[, .N, by = match_id][N == 2L, match_id]
  tm <- tm[match_id %in% two]
  opp <- data.table::copy(tm)
  data.table::setnames(opp, c("team_id", "s"), c(".o_team", ".opp_shots"))
  pr <- merge(tm, opp, by = "match_id", allow.cartesian = TRUE)[
    team_id != .o_team, .(match_id, team_id, .opp_shots)]

  key <- paste(dt$match_id, dt$team_id)
  terr <- pr$.opp_shots[match(key, paste(pr$match_id, pr$team_id))]
  # A match with only one team present cannot have an opponent resolved. Give
  # those rows factor 1 (unadjusted) rather than dropping or guessing -- a
  # silent wrong adjustment is worse than no adjustment.
  ok <- is.finite(terr)
  # Always WRITE the columns, even when nothing resolves. A missing column is
  # worse than an unadjusted one: downstream feature lists would silently drop
  # it and the fit would quietly lose the feature, which is the failure mode
  # this repo has hit before with a 100%-NA column passing every schema check.
  fac <- rep(1, length(terr))
  if (any(ok)) {
    floor_v <- stats::quantile(terr[ok], 0.05, names = FALSE)
    terr[ok] <- pmax(terr[ok], floor_v)
    med <- stats::median(terr[ok])
    fac[ok] <- med / terr[ok]
  }

  for (cc in cols) {
    v <- as.numeric(dt[[cc]]); v[is.na(v)] <- 0
    data.table::set(dt, j = paste0(cc, "_terr"), value = v * fac)
  }
  dt
}

# ---- SPMR: decayed SPM ------------------------------------------------------

#' Decay-weighted SPM (SPMR / OSPMR / DSPMR)
#'
#' SPM is fitted per season against RAPM. `fit_spmr()` decay-weights those
#' seasonal values into a single "how good is this player now" rating, filling
#' the one empty cell in the career / season / decayed matrix (see pannaverse
#' docs/reference/RATING-TIME-AGGREGATIONS.md, which recorded decayed SPM as
#' missing).
#'
#' **It is not redundant with `panna`**, despite xRAPM using SPM as its prior —
#' that was the obvious objection and it was tested and falsified on 2026-09-15.
#' Predicting HELD-OUT 2026 seasonal RAPM defence from data <= 2025: decayed SPM
#' **0.194**, panna as-at 0.179, SPM 2025 alone 0.177. Added on top of panna it
#' lifts adj R^2 0.0360 -> 0.0617, a partial correlation of +0.164 net of panna.
#' Decaying SPM directly recovers something the prior route loses.
#'
#' Weights are per SEASON, `0.5 ^ (seasons_ago / halflife_seasons)`, and are
#' multiplied by minutes so a full season counts more than a cameo. The default
#' halflife was copied from `panna`'s 365 days and is **not tuned** — tuning it
#' is an open item.
#'
#' @param seasonal_spm `seasonal_spm` from `07_seasonal_ratings.rds`: one row per
#'   (player, season) with `offense_spm`, `defense_spm`, `spm`, `total_minutes`.
#' @param ref_season Season to decay toward. Defaults to the latest present.
#' @param halflife_seasons Seasons at which a season's weight halves.
#' @param min_minutes Drop player-seasons below this before weighting.
#' @param coverage_col Column used as the events-present check, applied when
#'   present in `seasonal_spm`. A minutes floor cannot catch a player-season with
#'   real minutes and no events -- see the coverage note in the body.
#' @param coverage_min Minimum `coverage_col` value to keep. Default 5 touches
#'   per 90 against a population mean of ~57: generous enough that no real
#'   footballer is excluded, strict enough to reject an empty record.
#' @param min_prior_minutes Minimum effective-minutes empirical Bayes shrinkage
#'   prior `k` applied to each player's decayed effective minutes `eff_w`
#'   (`(v * eff_w + prior_mean * k) / (eff_w + k)`). Default `900` (10 full
#'   matches), ensuring both low-minute cameos and multi-year retired/inactive
#'   players (whose `eff_w` halves each `halflife_seasons`) shrink smoothly
#'   toward `prior_mean` while active full-season starters (`eff_w ~ 2,500-5,500`)
#'   retain most of their rating. Set to `0` to rely strictly on the empirical
#'   decile OLS slope.
#' @param prior_mean Shrinkage target in SPM units. Default `0` (replacement
#'   level, matching EPR/PSR so inactive players decay cleanly toward `0` rather
#'   than toward the starter average). Set to `NULL` to shrink toward the
#'   `eff_w`-weighted sample mean.
#' @return data.table(player_id, spmr, ospmr, dspmr, total_minutes, n_seasons,
#'   ref_season, sign_convention). `dspmr` is positive=good, inherited from
#'   `defense_spm` (trained on 05_spm.R's flipped column) — verified empirically,
#'   not assumed.
#' @keywords internal
#' @noRd
fit_spmr <- function(seasonal_spm, ref_season = NULL, halflife_seasons = 1,
                     min_minutes = 90, coverage_col = "touches_p90",
                     coverage_min = 5, min_prior_minutes = 900,
                     prior_mean = 0) {
  dt <- data.table::as.data.table(seasonal_spm)
  need <- c("player_id", "season_end_year", "offense_spm", "defense_spm",
            "spm", "total_minutes")
  miss <- setdiff(need, names(dt))
  if (length(miss)) {
    cli::cli_abort("`seasonal_spm` is missing {.val {miss}}.")
  }
  dt <- dt[is.finite(total_minutes) & total_minutes >= min_minutes]
  if (!nrow(dt)) cli::cli_abort("No player-seasons clear `min_minutes`.")

  # COVERAGE FLOOR, not just a minutes floor. Found 2026-09-15: 18 player-seasons
  # (all 2024, all continental competitions) carry real minutes but essentially
  # NO events -- 0.43 touches per 90 against a population mean of 56.8, zero key
  # passes. SPM has never seen a player who is on the pitch and does nothing, so
  # the linear fit extrapolates them to +0.45, eight times the 99th percentile,
  # and they take the top five places on the SPMR leaderboard.
  #
  # A minutes floor does not catch this -- these players clear 200 minutes
  # comfortably. The defect is minutes-present-events-absent, so the guard has to
  # test events. This is the repo's own "assert COVERAGE, not presence" rule: the
  # columns all exist and every schema check passes, they are simply zero.
  if (!is.null(coverage_col) && coverage_col %in% names(dt)) {
    cov <- as.numeric(dt[[coverage_col]])
    cov[is.na(cov)] <- 0
    n_before <- nrow(dt)
    dt <- dt[cov >= coverage_min]
    n_drop <- n_before - nrow(dt)
    if (n_drop > 0) {
      cli::cli_alert_info(
        "SPMR coverage floor dropped {n_drop} player-season{?s} with minutes \\
         but no events ({coverage_col} < {coverage_min}).")
    }
    if (!nrow(dt)) cli::cli_abort("No player-seasons clear the coverage floor.")
  }
  if (is.null(ref_season)) ref_season <- max(dt$season_end_year, na.rm = TRUE)
  dt <- dt[season_end_year <= ref_season]

  # Weight = recency decay x minutes. Minutes matter: a 3000-minute season is
  # stronger evidence than a 200-minute one at the same recency.
  dt[, .w := (0.5 ^ ((ref_season - season_end_year) / halflife_seasons)) * total_minutes]
  raw <- dt[, .(spmr  = sum(spm         * .w) / sum(.w),
                ospmr = sum(offense_spm * .w) / sum(.w),
                dspmr = sum(defense_spm * .w) / sum(.w),
                total_minutes = sum(total_minutes),
                eff_w = sum(.w),
                n_seasons = .N),
            by = player_id]

  # RELIABILITY + INACTIVITY SHRINKAGE.
  # Without shrinkage the leaderboard is owned by cameos; shrinking on raw
  # un-decayed `total_minutes` kept retired legends (David Silva, Thiago,
  # Aguero, Pique, Ibrahimovic, Robben) pinned near the top forever because the
  # recency weight `.w` cancels out in `sum(spm * .w) / sum(.w)` when a player
  # stops playing.
  #
  # Two distinct roles, kept separate:
  # 1. Estimating `k_emp` via decile variance regression uses un-decayed
  #    `total_minutes`, because `eff_w`'s bottom deciles mix high-minute retired
  #    veterans (low noise) with low-minute active players (high noise), which
  #    breaks the `var ~ 1/md` slope.
  # 2. Applying shrinkage uses DECAYED EFFECTIVE MINUTES `eff_w` toward
  #    `prior_mean` (default 0 = replacement level, matching EPR/PSR):
  #      shrunk = (v * eff_w + m0 * k) / (eff_w + k)
  #    so active full-season players (eff_w ~ 2,500-5,500) retain ~75-86% of
  #    their signal, low-minute cameos shrink strongly, and retired players
  #    smoothly decay toward 0 as eff_w -> 0.
  #
  # Walk-forward OOS (2018-2026 predicting next-season RAPM, n = 56,374):
  # switching from total_minutes/m0=mean to eff_w/m0=0 at k=900 improved RAPM
  # RMSE 0.04595 -> 0.04506, cor_rapm 0.3129 -> 0.3259 (+0.0130), cor_def
  # 0.1767 -> 0.1857 (+0.0090), and cut returning-player gap bias by 82%.
  shrink_col <- function(v, mins, eff_w) {
    m0 <- if (is.null(prior_mean)) sum(v * eff_w) / sum(eff_w) else as.numeric(prior_mean)
    k_emp <- 0
    q <- stats::quantile(mins, 0:10 / 10)
    dec <- cut(mins, unique(q), include.lowest = TRUE, labels = FALSE)
    agg <- data.table::data.table(v = v, mins = mins, dec = dec)[
      !is.na(dec), .(vr = stats::var(v), md = stats::median(mins)), by = dec]
    agg <- agg[is.finite(vr) & md > 0]
    if (nrow(agg) >= 4) {
      fit <- stats::lm(vr ~ I(1 / md), data = agg)
      s2_between <- unname(stats::coef(fit)[1])
      s2_within  <- unname(stats::coef(fit)[2])
      if (is.finite(s2_between) && is.finite(s2_within) &&
          s2_between > 0 && s2_within > 0) {
        k_emp <- s2_within / s2_between
      }
    }
    # Floor k at min_prior_minutes so selection bias in minutes vs talent
    # variance (where decile-1/decile-10 sd < 1 for spmr/ospmr) never leaves
    # 200-500 min cameos or retired players unshrunk at the top of career_spm.
    k_floor <- if (is.numeric(min_prior_minutes) && length(min_prior_minutes) == 1L &&
                   is.finite(min_prior_minutes) && min_prior_minutes > 0) min_prior_minutes else 0
    k <- max(k_emp, k_floor)
    if (k <= 0) return(v)
    (v * eff_w + m0 * k) / (eff_w + k)
  }
  out <- data.table::copy(raw)
  for (cc in c("spmr", "ospmr", "dspmr")) {
    data.table::set(out, j = cc,
                    value = shrink_col(raw[[cc]], raw$total_minutes, raw$eff_w))
  }
  out[, eff_w := NULL]
  if ("player_name" %in% names(dt)) {
    nm <- dt[order(-season_end_year), .SD[1L], by = player_id][, .(player_id, player_name)]
    out <- merge(out, nm, by = "player_id", all.x = TRUE)
  }
  out[, ref_season := ref_season]
  out[, sign_convention := SPMR_SIGN_CONVENTION]
  out[]
}

#' Abort if an SPMR artifact is missing or on a stale sign convention
#' @keywords internal
#' @noRd
.assert_spmr_sign_convention <- function(x, what = "SPMR") {
  if (!"sign_convention" %in% names(x)) {
    cli::cli_abort(c(
      "{what} carries no {.field sign_convention} column.",
      "x" = "Reading {.field dspmr} under the wrong convention silently inverts it.",
      "i" = "Regenerate with 09d_spmr.R. This is exactly how career_rapm.parquet \
             came to rank Gabriel Magalhaes 383rd of 383."))
  }
  got <- unique(as.character(x$sign_convention))
  if (!identical(got, SPMR_SIGN_CONVENTION)) {
    cli::cli_abort(c(
      "{what} is on sign convention {.val {got}}, expected \
       {.val {SPMR_SIGN_CONVENTION}}.",
      "i" = "Regenerate with 09d_spmr.R."))
  }
  invisible(TRUE)
}
