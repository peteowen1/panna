# Generate per-(league, role, role8) live-PSV centering constants for the blog's
# live in-match scorer (inthegame-blog/football/stat-value.js).
#
# THEORY (see session notes): exact game-logs PSV (per-90, pre-minutes) is
#   exactPSV = raw_full(x) - B_role[role8] - C_pop[league, pop]   (x f[role] calib)
# so the single constant live must subtract is
#   K[league,role,role8] = raw_full(x) - exactPSV
# and x cancels => K is CONSTANT within every (league, role, role8). The role8
# key is needed since #254 moved position means to the 8-bucket role, and the
# broad role stays in the key because the PSV calibration multiplier is keyed on
# it (panna#281: a broad-MID W and a broad-FWD W get different K). The CSV gained
# a `role8` column; the blog must look K up by both. We compute it
# empirically (drift-proof: consistent with whatever 10b ships) and self-check
# that the within-group SD ~ 0. Missing-feature terms (xMetrics/duel WOE) live
# inside both raw_full and exactPSV so they cancel — K is clean regardless.
#
# Cold-start: current-season K is shrunk toward a prior:
#   prev-season same-league K  ->  cross-league __default__  (n/(n+k) weight)
# so the first game of a season / a brand-new league regresses to the prior.

suppressMessages({ library(data.table) })
devtools::load_all(".", quiet = TRUE)

SHRINK_K <- 80L   # player-games of prior weight (n/(n+k) shrinkage)

# Tournament leagues fetched inline from box scores when the skills cache lacks
# their current-season rows (the skills pipeline lags the tournament — the same
# gap 10b's pannadata#74 fallback closes for game-logs). Same transform as 10b:
# load_opta_stats -> compute_match_level_opta_stats -> enrich.
INLINE_LEAGUES <- c("WC")

# panna#123: leagues whose K is built on the LIVE-OBSERVABLE feature subset.
# The blog's live scorer builds its vector from the Opta matchstats block +
# event-derived counts (stat-value.js eventFeaturesFromRows); for the WC that
# block is thin (~27 stat types vs ~90 club), so the live raw score is missing
# the unobservable features' contribution. A full-vector K would over-subtract
# by the population mean of exactly that contribution (every player negative —
# the Kane −0.13 bug). Building K as mean(raw_OBSERVABLE − exactPSV) absorbs it.
# NB for these leagues K is NOT constant within (league, role, role8) — the within-
# group SD is the irreducible live-estimate noise, reported not enforced.
LIVE_SUBSET_LEAGUES <- c("WC")

# The live-observable panna features, transcribed from inthegame-blog
# football/stat-value.js (PER90 map ∩ cols eventFeaturesFromRows derives, plus
# shots_on_target_p90 + goals_conceded_p90 which even the thin block carries —
# ontargetScoringAtt is deliberately NOT event-derived, see stat-value.js).
# LOCKSTEP: if the blog's event-derived builder gains/loses a feature, update
# this list and regenerate (inthegame-blog#378 — "constants must match whatever
# vector this ships"). Everything else in the coefficient files — through
# balls, blocks (incl. blocked_passes: "No reliable event type derives
# blockedPass"), errors, niche GK counts, and ALL xMetrics/WOE model outputs —
# scores as 0 live.
# panna#<blog-xmetrics-live>: 5 of the 12 xMetrics coefficient features became
# live-observable when the blog's live scorer started deriving them itself
# from the worker's live-scored per-shot xG (inthegame-blog
# football/stat-value.js). The other 7 xMetrics features (+ xg_per90/
# npxg_per90, which the blog does NOT derive this way) remain unobservable —
# see the enrichment block below, which keeps these 5 real and drops the rest.
# panna#153: gsaa_per90 + xa_per90_xmetrics require inthegame-blog#447 (live
# xGOT/per-shot xG) on blog main — CONFIRMED merged 2026-07-18, so both stay.
# ibox/obox_g_minus_xg_per90 dropped from the PSR/PSV family 2026-07-20 (see
# .get_psr_skill_cols() in psr.R) — they are no longer scored, so they cannot be
# live features either. The lockstep checker (07c_check_live_features.R) enforces
# that this list stays a subset of the scored feature set.
LIVE_XMETRICS_FEATURES <- c(
  "npg_minus_npxg_per90",
  "xa_per90_xmetrics", "gsaa_per90",
  # panna#153 round 2 (2026-07-22 lockstep re-check): xg_per90/npxg_per90
  # newly blog-derivable (client now aggregates raw live-scored per-shot xG,
  # not just the over-performance/xA/GSAA derivatives). Both nonzero on
  # margin(blend_psr); npxg_per90 also nonzero on osr, xg_per90 on osr+dsr.
  "xg_per90", "npxg_per90"
)
LIVE_OBSERVABLE_FEATURES <- c(
  # shooting
  "goals_p90", "shots_p90", "shots_on_target_p90", "shots_ibox_p90",
  "shots_obox_p90", "big_chance_scored_p90", "big_chance_missed_p90",
  "att_openplay_p90", "att_setpiece_p90", "att_fastbreak_p90",
  "offtarget_att_assist_p90",
  # creation / passing
  "assists_p90", "big_chance_created_p90", "total_att_assist_p90",
  "key_passes_p90", "passes_p90", "passes_accurate_p90",
  "final_third_passes_p90", "long_balls_p90", "crosses_p90",
  "crosses_open_play_p90", "corners_taken_p90", "forward_pass_p90",
  "fwd_zone_pass_p90", "open_play_pass_p90", "pen_area_entries_p90",
  "final_third_entries_p90",
  # defending / duels
  "tackles_p90", "tackles_won_p90", "interceptions_p90",
  "interceptions_won_p90", "clearances_p90", "clearances_effective_p90",
  "duel_won_p90", "duel_lost_p90",
  "aerial_won_p90", "aerial_lost_p90",
  "poss_won_def3rd_p90", "poss_won_mid3rd_p90", "poss_won_att3rd_p90",
  "ball_recovery_p90",
  # possession / discipline
  "touches_p90", "touches_opp_box_p90", "dispossessed_p90",
  "unsuccessful_touch_p90", "fouls_p90", "was_fouled_p90",
  # GK (thin block + event-derived: saves / punches / high claims)
  "saves_p90", "punches_p90", "high_claim_p90", "good_high_claim_p90",
  "goals_conceded_p90",
  # panna#153: 10 more blog-derivable features found missing (stat-value.js
  # 2026-07-18 audit). Each verified to carry a NONZERO blend/gk coefficient
  # in at least one of margin(psr)/osr/dsr before adding (blocked_passes_p90 +
  # turnover_p90 are zero on margin but nonzero on OSR, so they still shape the
  # live OSV/DSV constants — omitting them would bias K_osr/K_dsr).
  "att_headed_p90", "att_one_on_one_p90", "blocked_passes_p90", "turnover_p90",
  "error_lead_to_shot_p90", "error_lead_to_goal_p90",
  "saves_ibox_p90", "saves_obox_p90", "keeper_sweeper_p90", "gk_smother_p90",
  # panna#153 round 2 (2026-07-22 lockstep re-check): event-derived features
  # found missing. clearance_off_line_p90 is zero on margin (blend_psr) but
  # nonzero on osr/dsr -- same zero-on-margin pattern as blocked_passes_p90/
  # turnover_p90 above, still shapes K_osr/K_dsr. last_man_tackle_p90 nonzero
  # on margin + osr. penalty_conceded_p90 zero on margin, nonzero osr/dsr
  # (same pattern). penalty_won_p90 nonzero on margin + osr + dsr. The first
  # checker pass also flagged gsaa_per90/xa_per90_xmetrics as NOT derivable --
  # a checker false positive (07c_check_live_features.R's add() regex missed
  # add(pr.player_id,...)/add(gk,...) calls crediting a non-primary actor;
  # fixed in that script, not a real gap here).
  "clearance_off_line_p90", "last_man_tackle_p90",
  "penalty_conceded_p90", "penalty_won_p90",
  # xMetrics (client-side aggregated from live-scored per-shot xG — see above)
  LIVE_XMETRICS_FEATURES
)

pm <- load_position_role_means()
# Reliability shrinkage (LIVE-PSV-UNBLOCK D1 v2, #158 Rec 2). Threaded into
# BOTH the exact (ex) and raw (rw/rw_full) sides of score_one() below,
# uniformly — lambda is a linear per-feature scaling of the standardized
# contribution (not centering/position-norm), so applying it symmetrically
# preserves the "K is constant within (league,role)" invariant the hard-fail
# check below relies on (x cancels regardless of which lambdas are used, as
# long as both sides use the SAME ones).
# Reliability-lambda retired from the display path (2026-07-20 audit, #158) —
# default OFF, must match 10b's default so K calibrates against the same
# pricing the game-logs ship with.
.psv_reliability <- if (exists("psv_reliability_pricing") && isTRUE(psv_reliability_pricing)) {
  load_psv_match_reliability()
} else NULL
# Centering-weight convention must ALSO match 10b (same reasoning as
# reliability above): 10b defaults center_weights = "minutes" (#162
# minutes-weighted zero-sum centring), so the exact side of K must be
# centered with the same weights or K is calibrated against a round mean the
# shipped game-logs no longer use (bites exactly in lopsided-cameo rounds).
.psv_center_weights <- if (exists("psv_center_weights", envir = globalenv(),
                                  inherits = FALSE) &&
                           identical(get("psv_center_weights", envir = globalenv()),
                                     "none")) {
  "none"
} else "minutes"
ms <- as.data.table(readRDS("data-raw/cache-skills/01_match_stats.rds"))

# Keep the two most recent end-years (current + prior-as-prior), blog-ish leagues
sey_map <- vapply(unique(ms$season), extract_season_end_year, numeric(1))
ms[, sey := sey_map[season]]
recent <- head(sort(unique(ms$sey), decreasing = TRUE), 2)  # head() not [1:2]: no NA pad if only 1 season
if (length(recent) < 1L) stop("no parseable season end-years in 01_match_stats.rds")
ms <- ms[sey %in% recent]
cat(sprintf("rows: %d  seasons(end_year): %s  leagues: %d\n",
            nrow(ms), paste(recent, collapse=","), uniqueN(ms$league)))

# Inline current-season box stats for tournament leagues the skills cache
# lacks (10b's pannadata#74 pattern). Best-effort per league: a tournament
# outside its window (resolve_league_season -> NULL) or a fetch failure skips
# that league without killing the club constants.
cur_year <- max(recent)
cur_domestic <- sprintf("%d-%d", cur_year - 1L, cur_year)
inline_failures <- character(0)   # feeds the upload gate at the bottom
for (lg in INLINE_LEAGUES) {
  tryCatch({
    lg_season <- resolve_league_season(lg, cur_domestic, tournament_leagues = lg)
    if (is.null(lg_season)) {
      cat(sprintf("[inline] %s: no tournament for end-year %d — skipped\n", lg, cur_year))
    } else {
      box <- load_opta_stats(lg, season = lg_season)
      if (!is.null(box) && nrow(box) > 0) {
        box_dt <- as.data.table(box)
        # 10b's per-match coverage gate + dedupe (10b:474-489): fetch ONLY the
        # matches the skills cache doesn't already cover. A fixed row-count gate
        # has two failure modes this avoids: a stale partial cache (>=N early
        # rows suppress the fetch and K is built on matchday-1 data), and
        # duplicate (match_id, player_id) keys when cached matches are appended
        # again (the downstream K merge then double-counts or errors).
        cached_ids <- unique(ms[league == lg & sey == cur_year, match_id])
        box_dt <- box_dt[!match_id %in% cached_ids]
        if (nrow(box_dt) > 0L) {
          box_dt[, league := lg]
          box_dt[, season := lg_season]
          inline_ms <- as.data.table(compute_match_level_opta_stats(box_dt, min_minutes = 10))
          inline_ms[, sey := cur_year]
          ms <- rbindlist(list(ms, inline_ms), fill = TRUE, use.names = TRUE)
          cat(sprintf("[inline] %s %s: +%d player-games from %d matches beyond the cache\n",
                      lg, lg_season, nrow(inline_ms), uniqueN(inline_ms$match_id)))
        } else {
          cat(sprintf("[inline] %s %s: skills cache already covers all matches\n",
                      lg, lg_season))
        }
      } else {
        cat(sprintf("[inline] %s %s: no box scores available — skipped\n", lg, lg_season))
      }
    }
  }, error = function(e) {
    cat(sprintf("[inline] %s FAILED: %s — skipped\n", lg, conditionMessage(e)))
    inline_failures <<- c(inline_failures, lg)
  })
}

# panna#<blog-xmetrics-live>: enrich with REAL per-match xMetrics ONCE up front
# (not per league-season, for efficiency) so both the `ex` and `rw` sides of
# the K computation below see real values for LIVE_XMETRICS_FEATURES (the 5
# the blog can now derive live -- panna#153 round 2 added xg_per90/npxg_per90
# to the original 3) -- covers the inline-fetched rows above too.
#
# Every OTHER column enrich_match_stats_with_xmetrics() adds (the 7 xMetrics
# features still NOT live: placement_added_per90,
# xpass_overperformance_per90_xmetrics, aerial_woe_per90, aerial_poss_woe_per90,
# takeon_woe_per90, tackle_poss_woe_per90, containment_woe_per90) is DROPPED
# entirely rather than zeroed. This matters: position_role_means.csv (pm) DOES
# carry per-role means for most of these (07b enriches fully before averaging),
# so leaving them PRESENT-but-zero would make .position_normalize_skills
# subtract that role mean from the literal 0 on the `ex` (exact, position_means
# = pm) side ONLY -- injecting a role-specific, non-cancelling offset that `rw`
# (position_means = NULL, never normalized) does not share. Dropping the column
# instead excludes it from both the coefficient dot-product AND position
# normalization on BOTH sides, reproducing the original "fully unenriched"
# convention validated by debug/k_enrich_bias_check.R, now scoped to just the
# still-not-live subset instead of all 12.
.ms_cols_before <- names(ms)
ms <- enrich_match_stats_with_xmetrics(ms, verbose = TRUE, source = "remote")
.xm_new_cols  <- setdiff(names(ms), .ms_cols_before)
.xm_drop_cols <- setdiff(.xm_new_cols, LIVE_XMETRICS_FEATURES)
# Keep the club-adjusted keeper columns (`_kadj`, panna#429): the keeper
# coefficients use them, and 10b/07b score with them. Not live-observable, so
# .zero_unobservable() zeroes them on the raw side like every other non-live
# keeper feature. Dropping them here would build K without features 10b uses.
.xm_drop_cols <- setdiff(.xm_drop_cols, grep("_kadj$", .xm_drop_cols, value = TRUE))
if (length(.xm_drop_cols) > 0L) ms[, (.xm_drop_cols) := NULL]
cat(sprintf(
  "[xmetrics] enriched ms with %d col(s): %s\n  keeping live-observable: %s\n  dropping (still not live): %s\n",
  length(.xm_new_cols), paste(.xm_new_cols, collapse = ", "),
  paste(intersect(.xm_new_cols, LIVE_XMETRICS_FEATURES), collapse = ", "),
  paste(.xm_drop_cols, collapse = ", ")))

# is_gk computed ONCE here, on the full multi-league/season population, and
# threaded through every score_one() call below (rather than letting
# compute_player_psv() recompute .detect_gk_rows() fresh on each small
# per-league-season `blk`). The majority vote is NOT scope-invariant: a rare
# emergency keeper's vote share can clear 50% over their full history but sit
# below it (or come out row-inconsistent) within one narrow slice, since the
# vote denominator shrinks with the slice. Confirmed 2026-09-13 (panna#249
# follow-up) -- 3 MLS-2026 rows for keepers with only 3-5 total career rows
# each (100% GK career-wide) broke this script's own K-invariant check this
# way. See compute_player_psv()'s `is_gk` param and .player_role()'s roxygen.
ms[, .is_gk_full := .detect_gk_rows(ms)]

# broad role per player-game (same classifier position-norm uses). Pinned to
# the SAME .is_gk_full computed above, not recomputed per-row here.
ms[, role := .player_role(ms, is_gk = ms$.is_gk_full)]
# panna#281: the 8-bucket role (GK/CB/FB/DM/CM/AM/W/ST) that position
# normalization keys on since #254. K = B_role + C_pop now varies with the role8
# bucket AND (via the broad-role PSV calibration multiplier) with the broad role,
# so it is constant only within (league, role, role8): e.g. ENG 2026 MID K_osr
# DM 0.201 / CM 0.214 / W 0.276 / AM 0.301, and a broad-MID W differs from a
# broad-FWD W. Same row-level resolver compute_player_psv() normalizes with.
ms[, role8 := .player_role8(ms, is_gk = ms$.is_gk_full)]

# Load ONCE and pass explicitly (review finding): score_one() runs up to 3x per
# subset league-season inside the loop below, and apply_psv_calibration()'s
# default arg re-evaluates load_psv_calibration() -- i.e. re-reads and re-parses
# the CSV -- on every call if not passed explicitly. Harmless when the file is
# present, but if it's ever missing, load_psv_calibration()'s warning would fire
# once per call instead of once, burying the one warning that matters in noise.
.psv_cal <- load_psv_calibration()

# Running coverage tally across every score_one() call (review finding: 06 logs
# its resolved/unresolved rate; this file had no equivalent, so a role_lookup
# merge regression -- e.g. a key-type mismatch silently dropping matches --
# would produce NA roles -> factor 1 -> a wrong K constant with NOTHING in the
# log to show it. Printed as one summary after the main loop, not per call,
# to match this file's own after-the-loop diagnostic style rather than adding
# per-league-season noise).
.role_calib_n <- 0L
.role_calib_na <- 0L

score_one <- function(d, center, position_means, reliability = .psv_reliability) {
  # Disable z_cap (commit 48e8e038e added default z_cap = 6):
  # K = raw(x) - exactPSV(x) relies on exact linearity so x cancels within every
  # (league, role, role8). Clipping after .position_normalize_skills() clips
  # (x - B_role)/sd on `ex` vs uncentered x/sd on `rw`, breaking cancellation
  # (notably GK volume stats whose uncentered x/sd routinely exceeds 6, pushing
  # within-group SD to ~0.10 > 1e-6). The blog's live dotProduct() is also
  # linear (unclipped), so z_cap = Inf matches both the live scorer and the
  # algebraic definition of K.
  scored <- compute_player_psv(d, min_adjust = FALSE, center = center,
                     scale_to_minutes = FALSE, exclude_efficiency = FALSE,
                     target = "blend", position_means = position_means,
                     reliability = reliability,
                     center_weights = .psv_center_weights,
                     is_gk = d$.is_gk_full,
                     z_cap = Inf)
  # panna#211: PSV position calibration MUST be threaded into BOTH ex and rw
  # identically, exactly like the reliability lambda above (line ~121) --
  # `d$role` is the SAME per-player-game classification on both sides, so a
  # role-level multiplier scales K = psv_rw - psv_ex by that same constant
  # (K_new = f[role] * K_old) rather than breaking the "K constant within
  # (league,role)" invariant the hard-fail check below relies on. Apply here,
  # not on the merged K table, so it also reaches the live-subset rw_full
  # diagnostic further down.
  scored <- as.data.table(scored)
  role_lookup <- unique(d[, c("match_id", "player_id", "role"), with = FALSE],
                        by = c("match_id", "player_id"))
  scored <- merge(scored, role_lookup, by = c("match_id", "player_id"),
                  all.x = TRUE, sort = FALSE)
  .role_calib_n  <<- .role_calib_n + nrow(scored)
  .role_calib_na <<- .role_calib_na + sum(is.na(scored$role))
  scored <- apply_psv_calibration(scored, position_col = "role", calibration = .psv_cal)
  scored[, role := NULL]
  scored[]
}

# Compute K per (league, season): raw (no norm, no center) minus exactPSV
# (norm + per-league/per-population center). Score each league-season block on
# its OWN population so centering matches 10b exactly. For LIVE_SUBSET_LEAGUES
# the raw side zeroes every coefficient feature the live scorer can't build, so
# K = mean(raw_observable − exact) absorbs the unobservable features' mean
# contribution (see the panna#123 note above).
# HARD-FAIL on any coefficient load: a swallowed error here would leave
# all_coef_stats empty/partial, make .zero_unobservable a silent no-op, and ship
# a full-vector K labeled live_subset=TRUE — the exact Kane over-subtraction bug
# this script exists to fix, with a green run. (Scoring needs these same CSVs,
# so aborting early loses nothing.)
all_coef_stats <- unique(unlist(lapply(
  list(c("margin","blend","outfield"), c("offense","blend","outfield"),
       c("defense","blend","outfield"), c("margin","goals","gk"),
       c("offense","goals","gk"), c("defense","goals","gk")),
  function(a) load_psr_coefficients(a[1], target = a[2], model = a[3])$stat_name
)))
if (length(all_coef_stats) < 50L)
  stop(sprintf(paste("coefficient stat union suspiciously small (%d stats, expected ~70+)",
                     "— refusing to build the live-subset K from a partial list"),
               length(all_coef_stats)))
.zero_unobservable <- function(blk) {
  out <- copy(blk)
  zero_cols <- setdiff(intersect(all_coef_stats, names(out)), LIVE_OBSERVABLE_FEATURES)
  for (cc in zero_cols) set(out, j = cc, value = 0)
  out
}

res <- list()
for (s in recent) {
  for (lg in sort(unique(ms[sey == s, league]))) {
    blk <- ms[sey == s & league == lg]
    if (nrow(blk) < 20L) next
    is_subset <- lg %in% LIVE_SUBSET_LEAGUES
    g <- tryCatch({
      # `blk` (from `ms`) is now PARTIALLY enriched with xMetrics — see the
      # enrichment block above `ms[, role := ...]`: LIVE_XMETRICS_FEATURES (5
      # of 12) carry REAL per-match values on BOTH `ex` and `rw` below (the
      # blog's live scorer now derives these itself — see the LIVE_XMETRICS_
      # FEATURES comment above), while every other xMetrics column (xg_per90/
      # npxg_per90 + the 7 still-not-live features) was DROPPED entirely, not
      # zeroed, so it's excluded from both the coefficient dot-product and
      # position normalization on both sides — the same "fully unenriched"
      # convention this comment used to describe for all 12, now scoped to
      # just the remaining not-live subset (measured bias from getting this
      # wrong: debug/k_enrich_bias_check.R; K built on data missing xm entirely
      # tracks the blog-truth K* = mean(raw_obs − enriched exact) within ±0.01,
      # because the position norm absorbs the xm role-means on the exact side).
      ex <- as.data.table(score_one(blk, center = TRUE,  position_means = pm))
      rw_input <- if (is_subset) .zero_unobservable(blk) else blk
      rw <- as.data.table(score_one(rw_input, center = FALSE, position_means = NULL))
      key <- c("match_id", "player_id")
      m <- merge(ex[, c(key, "psv","osv","dsv"), with=FALSE],
                 rw[, c(key, "psv","osv","dsv"), with=FALSE],
                 by = key, suffixes = c("_ex","_rw"))
      role_lookup <- unique(blk[, c(key, "role", "role8"), with=FALSE], by = key)
      m <- merge(m, role_lookup, by = key)
      m[, `:=`(K_psr = psv_rw - psv_ex, K_osr = osv_rw - osv_ex, K_dsr = dsv_rw - dsv_ex)]
      gg <- m[, .(psr = mean(K_psr), osr = mean(K_osr), dsr = mean(K_dsr),
                  sd_psr = sd(K_psr), sd_osr = sd(K_osr), sd_dsr = sd(K_dsr), n = .N),
              by = .(role, role8)]
      gg[, `:=`(league = lg, sey = s, live_subset = is_subset)]
      # Diagnostic for subset leagues: the full-vector K alongside, so the delta
      # (= population-mean contribution of the live-unobservable features) is
      # visible in the log every rebuild.
      if (is_subset) {
        rw_full <- as.data.table(score_one(blk, center = FALSE, position_means = NULL))
        mf <- merge(ex[, c(key, "psv"), with=FALSE], rw_full[, c(key, "psv"), with=FALSE],
                    by = key, suffixes = c("_ex","_rw"))
        mf <- merge(mf, role_lookup, by = key)
        kf <- mf[, .(K_full = mean(psv_rw - psv_ex)), by = .(role, role8)]
        diag <- merge(gg[, .(role, role8, K_obs = psr)], kf, by = c("role", "role8"))
        diag[, unobservable_mean := K_full - K_obs]
        cat(sprintf("\n[subset] %s %s — K on live-observable subset vs full vector:\n", lg, s))
        print(diag[order(role, role8)])
      }
      gg
    }, error = function(e) {
      if (is_subset || lg %in% INLINE_LEAGUES) {
        cat(sprintf("[subset/inline] %s %s FAILED: %s — league skipped\n",
                    lg, s, conditionMessage(e)))
        NULL
      } else stop(e)   # club leagues keep fail-fast
    })
    if (!is.null(g)) res[[paste(s, lg)]] <- g
  }
}
K <- rbindlist(res)

cat(sprintf("\n[calibration] role resolved for %.1f%% of scored rows across all score_one() calls (%.1f%% NA -> factor 1)\n",
            100 * (1 - .role_calib_na / max(.role_calib_n, 1)),
            100 * .role_calib_na / max(.role_calib_n, 1)))

# ---- THEORY CHECK (HARD): K must be constant within (league,role,role8) ----
# (role8 added 2026-10-08, panna#281: since #254's role8 position means, K is
# constant per role8 bucket, not per broad role.)
# This invariant is the whole justification for shipping ONE constant per group.
# Abort rather than ship a wrong constant if it ever breaks — e.g. a future
# round/matchweek column splitting calculate_psv's centering into subgroups, or
# GK/role-taxonomy drift contaminating a bucket. Checks all three components
# (K_osr/K_dsr can drift while K_psr stays flat).
# LIVE_SUBSET_LEAGUES are exempt BY DESIGN: their raw side drops per-player
# amounts of unobservable-feature contribution, so within-group SD is the
# irreducible live-estimate noise — reported below, not enforced.
SD_TOL <- 1e-6
K_full <- K[live_subset == FALSE]
max_sd <- max(c(K_full$sd_psr, K_full$sd_osr, K_full$sd_dsr), na.rm = TRUE)
cat(sprintf("\n[check] max within-group SD of K (psr/osr/dsr, full-vector leagues): %.3e (tol %.0e)\n",
            max_sd, SD_TOL))
print(head(K_full[order(-sd_psr), .(league, sey, role, role8, n, sd_psr, sd_osr, sd_dsr)], 5))
if (is.finite(max_sd) && max_sd > SD_TOL)
  stop(sprintf(paste("K is NOT constant within (league,role,role8): max SD %.3e > %.0e.",
                     "The centering-constant assumption is broken (round-split centering?",
                     "GK/role taxonomy drift?). Aborting rather than shipping a wrong constant."),
               max_sd, SD_TOL))
if (any(K$live_subset)) {
  cat("\n[subset] within-group SD for live-subset leagues (= irreducible live noise, per-90):\n")
  print(K[live_subset == TRUE, .(league, sey, role, role8, n,
                                 sd_psr = round(sd_psr, 4), sd_osr = round(sd_osr, 4),
                                 sd_dsr = round(sd_dsr, 4))])
  # SANITY BOUND: subset SD is expected nonzero (live noise, observed 0.06-0.31
  # per-90 at WC 2026) but a centering regression or role-taxonomy drift that
  # would trip the hard invariant above for club leagues must not ship silently
  # for subset leagues either. 0.6 ~ 2x the worst legitimate noise observed.
  SUBSET_SD_MAX <- 0.6
  bad <- K[live_subset == TRUE &
             (sd_psr > SUBSET_SD_MAX | sd_osr > SUBSET_SD_MAX | sd_dsr > SUBSET_SD_MAX)]
  if (nrow(bad) > 0) {
    print(bad[, .(league, sey, role, role8, n, sd_psr, sd_osr, sd_dsr)])
    stop(sprintf(paste("live-subset within-group SD exceeds %.1f per-90 — far above the",
                       "irreducible live noise. Likely a centering split or role-taxonomy",
                       "drift; aborting rather than shipping a wrong subset constant."),
                 SUBSET_SD_MAX))
  }
}

# ---- How much does C_pop vary across leagues? (does cold-start matter?) ----
cur <- max(recent)
cat(sprintf("\n[spread] cross-league K_psr by role, current season (end %d):\n", cur))
print(K[sey == cur, .(mean = round(mean(psr),4), sd = round(sd(psr),4),
                      min = round(min(psr),4), max = round(max(psr),4), nlg = .N), by = .(role, role8)])

# ---- Shrink toward a prior, KEEPING prior-only leagues -------------------------
# Prior hierarchy: current-season league K (weight n/(n+SHRINK_K)) blended with
# prev-season same-league K, else the cross-league __default__. A league with NO
# current-season block (n=0: season not started yet, or relegated/one-off comp)
# is KEPT with n=0 -> 100% its OWN prev-season prior, rather than dropped to the
# generic default (that drop was the cold-start regression this is designed to do
# right). __default__ is the n-WEIGHTED cross-league mean so a thin 20-game league
# can't skew the offset every unseen league inherits.
cur_dt <- K[sey == cur,         .(league, role, role8, c_psr = psr, c_osr = osr, c_dsr = dsr, n)]
prev   <- K[sey == min(recent), .(league, role, role8, p_psr = psr, p_osr = osr, p_dsr = dsr)]
# __default__ from full-vector leagues ONLY: a live-subset K is a different
# convention (observable-subset raw) and would contaminate the prior every
# unseen club league inherits.
defaults <- K[sey == cur & live_subset == FALSE,
              .(psr = weighted.mean(psr, n), osr = weighted.mean(osr, n),
                dsr = weighted.mean(dsr, n)), by = .(role, role8)]  # __default__

# universe = every (league, role, role8) seen in EITHER season (keeps prior-only leagues)
universe <- unique(rbind(cur_dt[, .(league, role, role8)], prev[, .(league, role, role8)]))
g <- merge(universe, cur_dt, by = c("league","role","role8"), all.x = TRUE)
g <- merge(g, prev,     by = c("league","role","role8"), all.x = TRUE)
g <- merge(g, defaults[, .(role, role8, d_psr = psr, d_osr = osr, d_dsr = dsr)], by = c("role","role8"), all.x = TRUE)
g[is.na(n), n := 0L]
for (cc in c("c_psr","c_osr","c_dsr")) g[is.na(get(cc)), (cc) := 0]   # n=0 -> weight 0, value unused
# prior = prev-season league K if present, else cross-league default
g[, `:=`(pr_psr = fifelse(is.na(p_psr), d_psr, p_psr),
         pr_osr = fifelse(is.na(p_osr), d_osr, p_osr),
         pr_dsr = fifelse(is.na(p_dsr), d_dsr, p_dsr))]
w <- function(n) n / (n + SHRINK_K)
# Shrinkage weight from the BROAD-role sample (summed over its role8 cells), not
# the cell's own n (panna#281 review): K is exact within a cell, so the prior
# only guards against season-to-season C_pop drift, which is shared across a
# role's cells. Weighting by the smaller per-cell n would have pulled every
# cell harder toward last season than the pre-role8 constants did.
# A cell with no current-season games (n = 0, c_* zero-filled above) keeps
# weight 0 -> 100% its prior, exactly as before; only cells WITH games borrow
# the broad-role weight.
g[, n_role := sum(n), by = .(league, role)]
g[, wt := fifelse(n > 0, w(n_role), 0)]
g[, `:=`(psr = wt*c_psr + (1-wt)*pr_psr,
         osr = wt*c_osr + (1-wt)*pr_osr,
         dsr = wt*c_dsr + (1-wt)*pr_dsr)]

# Live-subset leagues bypass the shrinkage blend entirely: their prior would be
# a full-vector K (prev season or __default__), i.e. the wrong convention —
# blending 10–15% of it back in re-introduces exactly the over-subtraction the
# subset K exists to remove. Own current-season value, or drop if none.
g[, live_subset := league %in% LIVE_SUBSET_LEAGUES]
g[live_subset == TRUE & n > 0, `:=`(psr = c_psr, osr = c_osr, dsr = c_dsr)]
g <- g[!(live_subset == TRUE & n == 0)]

# ---- Fold in the PSV league offsets (panna#516) --------------------------------
# 10b adds psv_league_offset to game-log PSV AFTER centring and calibration, so it
# is not part of the K measured above (score_one() never applies it). Without this
# step live PSV = game-log PSV - offset: Scottish Premiership starters read +0.11
# a game high, Premier League ones 0.02 low. Subtract it from K here, after the
# shrinkage, so a league whose prior is the cross-league default still gets its
# own full offset. Missing file = stop: a CSV built without it is exactly the bug.
psv_offsets_path <- file.path("data-raw", "cache-skills", "psr_league_offsets.parquet")
if (!file.exists(psv_offsets_path))
  stop(sprintf(paste("%s not found. 10b adds these offsets to game-log PSV, so live",
                     "constants built without them are biased by league (panna#516).",
                     "Download it from pannadata's predictions-cache release."),
               psv_offsets_path))
g <- .psv_live_fold_league_offsets(g, arrow::read_parquet(psv_offsets_path))
cat("
[league offset] per-90 offset folded into K (psr - offset, osr/dsr - offset/2):
")
print(unique(g[, .(league, psv_league_offset = round(psv_league_offset, 4))])[order(psv_league_offset)])
# Direction anchor, chosen before looking: a Scottish Premiership game is worth
# less than a Premier League one, so its offset is lower and its K rises by more.
.anch <- unique(g[league %in% c("ENG", "SCO"), .(league, psv_league_offset)])
if (nrow(.anch) != 2L)
  stop("league offset anchor cannot run: ENG and SCO must both be in the constants.")
if (!(.anch[league == "SCO", psv_league_offset] < .anch[league == "ENG", psv_league_offset]))
  stop("league offset anchor failed: SCO offset is not below ENG. Wrong offsets file or league mapping.")

out <- rbind(
  # role8 sits between role and psr; live_subset MUST stay the last column
  # (psr-weekly-snapshot.yml reads it as awk $NF).
  g[, .(league, role, role8, psr, osr, dsr, n, live_subset)],
  defaults[, .(league = "__default__", role, role8, psr, osr, dsr, n = 0L, live_subset = FALSE)]
)
setorder(out, league, role, role8)
# A constant with an NA key or NA value must never ship: the live scorer would
# look up nothing, or subtract NA.
stopifnot(!anyNA(out[, .(role8, psr, osr, dsr)]))

# ---- UPLOAD GATE: expected live-subset leagues must be present ---------------
# Every WC failure path above (inline fetch, enrich xG-blind abort, scoring) is
# a logged skip so club diagnostics still print — but a CSV silently missing an
# expected subset league must NOT ship: the weekly workflow would clobber
# blog-latest with it, the blog falls back to the full-vector __default__ K for
# WC live scoring, and every live WC PSV drops by ~the unobservable-mean (the
# Kane bug, reintroduced by an upload). Fail the run instead — a stale-but-
# correct published CSV beats a fresh degraded one. "Expected" = has CURRENT-
# season rows (or a failed inline fetch), so a tournament aging out of the
# 2-season window is a legitimate absence, not a red run.
# Union with INLINE_LEAGUES, not just LIVE_SUBSET_LEAGUES (review finding): the
# two lists are equal today (both = c("WC")), which made checking LIVE_SUBSET_
# LEAGUES alone accidentally correct rather than actually correct. An inline
# league that ISN'T also a live-subset league is caught by the subset/inline
# tryCatch's cat()-only skip path below with no OTHER safety net -- it produces
# no row, and without this union the gate would not notice.
subset_expected <- intersect(union(LIVE_SUBSET_LEAGUES, INLINE_LEAGUES),
                             union(unique(ms[sey == cur_year, league]), inline_failures))
subset_missing <- setdiff(subset_expected, unique(out$league))
if (length(subset_missing) > 0)
  stop(sprintf(paste("live-subset/inline league(s) %s expected this season but ABSENT from",
                     "the output — an upstream fetch/enrich/scoring failure was skipped (see",
                     "log above). Refusing to write a degraded constants CSV."),
               paste(subset_missing, collapse = ", ")))

fwrite(out, "inst/extdata/psv_live_constants.csv")
cat(sprintf("\nwrote inst/extdata/psv_live_constants.csv: %d rows (%d leagues + default)\n",
            nrow(out), uniqueN(out$league) - 1L))
print(out[league %in% c("ENG", intersect(LIVE_SUBSET_LEAGUES, out$league), "__default__")])
