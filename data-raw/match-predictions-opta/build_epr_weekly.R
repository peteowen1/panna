## Build a weekly EPR cache via the regression method (with league FE +
## opponent strength + cross-league EPV calibration + data-chosen decay),
## mirroring opta_psr_weekly.parquet's structure.
##
## RUN FROM THE PACKAGE ROOT (cwd = panna/) — all input/output paths below are
## cwd-relative, not script-relative. Moved here from debug/keep/ 2026-06-23 so
## it's version-controlled and can run in CI (epr-weekly-snapshot.yml); the old
## location was gitignored, which is why EPR had no automated rebuild.
## FULL REBUILD by default (since 2026-11-15, ~25-46 min on a runner): every
## snapshot is refitted from today's game logs, so the file is one vintage.
## EPR_INCREMENTAL=1 reuses snapshots older than a 28-day buffer (~3 min) for a
## quick local run; see section 4b for why that is no longer the default.
##
## Method: calculate_epr_regression() — for each snapshot date, fit a weighted
## ridge regression
##     epv_p90 ~ β_player + α_league_season + γ × opp_def_rating
## with exponential time-decay weights. β_player is the EPR.
##
## Cross-league calibration: the regression keeps the league-season FE (β_player
## is "above league-season mean"), then a per-league network offset is END-ADDED
## (apply_epr_league_offsets) to place each league on a single Big-5-equivalent
## scale — consistent with PSR, and at full strength (not discounted by per-player
## ridge shrinkage). See section 3b. Because the offset is now additive, a future
## offset-ONLY change is a cheap re-apply; but THIS migration changes the whole
## application (FE kept, tier off, end-add) so it needs one full rebuild
## (EPR_FORCE_FULL_REBUILD=1) to re-fit every snapshot.
##
## Inputs: per-season game_logs.parquet files + opta_lineups (for opponents)
##         + cache-opta/team_season_strength.parquet (for opp_def_rating)
## Output: opta_epr_weekly.parquet — one row per (player_id × snapshot_date)
##
## Publish: this script now uploads the parquet to opta-latest itself via
## vb_publish() (section 6b) -- epr-weekly-snapshot.yml no longer has a
## separate `gh release upload` step. Set upload_epr <- FALSE before sourcing
## to skip publishing (e.g. local test runs).
##
## League offsets are computed IN-RUN (no cached input) via build_league_network()
## — the same same-season co-occurrence estimator PSR uses — run on offensive and
## defensive EPV (see section 3b). Migrated 2026-06-23 off the legacy
## compute_league_offsets() (which over-swung on thin-bridge leagues like MLS).

suppressPackageStartupMessages({
  library(data.table); library(arrow); library(Matrix); library(glmnet)
  devtools::load_all()
})

t_log <- function(msg) cat(sprintf("[%s] %s\n",
                                     format(Sys.time(), "%H:%M:%S"), msg))
t_log("===== build_epr_weekly (regression method) =====")

cache_dir <- "data-raw/cache-predictions-opta"

## --- 1. Load and stack ALL available game_logs ---
## Loads every game_logs_*.parquet in the cache (2015-2016 -> current, plus
## Brazilian Serie A) so the EPR weekly cache spans the full history — the
## match-prediction pipeline (step 02) needs historical EPR to attach to
## training matches, not just the recent window.
t0 <- Sys.time()
files <- list.files(cache_dir, pattern = "^game_logs_.*\\.parquet$",
                    full.names = TRUE)
## EPR_MIN_SEASON_END_YEAR -- restrict the history to seasons ending at or
## after this year. Default NULL = every file, the historical behaviour.
##
## Why it exists: `net_goals` cannot be built before 2015-2016. Those seasons
## have events but no LINEUPS for most leagues (measured 2026-09-22: NED, ITA,
## GER, POR and UEL all report "No data found" for 2011-2012 and 2012-2013),
## and the ledger needs lineups to spread the team pool. So net_goals coverage
## tops out around 91% with them included and the 95% guard below can never
## pass. Setting this makes BOTH arms of a comparison use the same matches,
## which is the only way it stays honest -- filtering one arm alone would
## confound the rating change with a population change.
## Read from globalenv() explicitly, not the calling frame. Every current call
## path happens to be top-level or `source(local = FALSE)`, so a bare
## `inherits = FALSE` would work today -- but the moment this is sourced from
## inside a function (which is how run_predictions_opta.R invokes the numbered
## steps) the guard would see nothing, fall through to NULL, and SILENTLY keep
## every file. `10b_export_game_logs.R` documents that exact bug class twice.
.min_sy <- if (exists("EPR_MIN_SEASON_END_YEAR", envir = globalenv(),
                      inherits = FALSE)) {
  get("EPR_MIN_SEASON_END_YEAR", envir = globalenv())
} else NULL
if (!is.null(.min_sy)) {
  .sy <- suppressWarnings(as.integer(
    sub("^game_logs_[0-9]{4}-([0-9]{4})[.]parquet$", "\\1", basename(files))))
  ## A file whose name carries no season (game_logs_BRA.parquet) yields NA and
  ## is DROPPED, deliberately: it is not a season, so it cannot be said to fall
  ## inside the window.
  .keep <- !is.na(.sy) & .sy >= .min_sy
  t_log(sprintf("EPR_MIN_SEASON_END_YEAR=%s: using %d of %d game-log files",
                .min_sy, sum(.keep), length(files)))
  if (any(!.keep)) {
    t_log(sprintf("  excluded: %s", paste(basename(files[!.keep]), collapse = ", ")))
  }
  files <- files[.keep]
  if (length(files) == 0L) stop("EPR_MIN_SEASON_END_YEAR excluded every game-log file.")
}

gl <- rbindlist(lapply(files, read_parquet),
                use.names = TRUE, fill = TRUE)

## Deduplicate on (player_id, match_id). These files are SUPPOSED to partition
## the history by season and nothing enforces it: `game_logs_BRA.parquet`, a
## leftover from debug/build_bra_game_logs.R, holds 14,707 rows that are ALL
## already in the season files -- 467 matches and 1,064 players counted twice
## in every fit since May 2026, a median 17% row inflation for those players.
## rbindlist does not dedup, and the stray carries every column the fit reads,
## so its rows reach the regression rather than being dropped as incomplete.
## Report what goes: a silent dedup would hide the next stray exactly as this
## one was hidden.
.n_before <- nrow(gl)
gl <- unique(gl, by = c("player_id", "match_id"))
if (nrow(gl) < .n_before) {
  t_log(sprintf("Dropped %s duplicate player-match row%s (%.2f%%) before fitting",
                format(.n_before - nrow(gl), big.mark = ","),
                if (.n_before - nrow(gl) == 1L) "" else "s",
                100 * (.n_before - nrow(gl)) / .n_before))
}

gl[, match_date := as.Date(sub("Z$","", match_date))]
## WHICH LEDGER FEEDS THE RATING. "epv" is the production credit layer, read as
## the position-centred `epv_*_adj` columns renamed to the raw names -- the
## historical behaviour, and the default. "net_goals" is the net goals ledger
## (pannaverse/docs/plans/EPV-NET-GOALS.md), centred here rather than at export
## because the ledger must stay conserving upstream of the rating layer.
##
## The EPR gate measured these against each other over 5 leagues walk-forward,
## 5,232 matches: net goals won every fold (MAE 1.3135 vs 1.3254, sign test
## p = 0.007). The gain is small and real; see that plan's section 14 before
## reading more into it.
##
## NOT flipped by default, because `net_goals` only exists in game logs built
## after panna 0.3.62. Flipping before a full rebuild would silently drop every
## season that predates it, so the branch below ABORTS instead of quietly
## training on a fraction of the history.
##
## Override with a global EPR_SOURCE, else the env var of the same name. A global
## wins: in an interactive session a previous run of this script leaves
## EPR_SOURCE behind, so set or rm() it before rerunning. Read from globalenv()
## for the reason given for EPR_MIN_SEASON_END_YEAR above. Whatever is chosen is
## stamped on the output, and section 4b rebuilds in full when it changes.
EPR_SOURCE <- if (exists("EPR_SOURCE", envir = globalenv(), inherits = FALSE)) {
  get("EPR_SOURCE", envir = globalenv())
} else Sys.getenv("EPR_SOURCE", "epv")
stopifnot(EPR_SOURCE %in% c("epv", "net_goals"))
t_log(sprintf("EPR source: %s (seasons ending >= %s)", EPR_SOURCE,
              if (is.null(.min_sy)) "all" else .min_sy))

if (EPR_SOURCE == "net_goals") {
  need <- c("net_goals", "ng_offensive", "ng_defensive")
  missing <- setdiff(need, names(gl))
  if (length(missing)) {
    stop(sprintf(paste0(
      "EPR_SOURCE='net_goals' but game_logs lacks %s.
",
      "  Rebuild the game logs first (10b, panna >= 0.3.62) -- training on the ",
      "seasons that happen to carry the column would silently drop the rest."),
      paste(missing, collapse = ", ")))
  }
  n_have <- sum(!is.na(gl$net_goals))
  if (n_have < 0.95 * nrow(gl)) {
    stop(sprintf(paste0(
      "EPR_SOURCE='net_goals' but only %s of %s rows carry it (%.1f%%).
",
      "  A partial rebuild trains on a biased slice of history."),
      format(n_have, big.mark = ","), format(nrow(gl), big.mark = ","),
      100 * n_have / nrow(gl)))
  }
  ## Centre by the player's MODAL non-Substitute position, never the first row seen:
  ## game_logs carries a position per player-MATCH, so taking the first gives whichever
  ## slot he happened to fill that day.
  posmap <- gl[!is.na(position) & !position %in% c("Substitute", ""), .N, by = .(player_id, position)]
  setorder(posmap, player_id, -N, position)
  posmap <- posmap[, .SD[1], by = player_id][, .(player_id, position)]
  gl <- gl[!is.na(net_goals),
           .(player_id, player_name, match_id, match_date, league, season,
             team_id, minutes_played = total_minutes,
             epv_offensive = ng_offensive, epv_defensive = ng_defensive)]
  gl <- as.data.table(ng_adjust_for_rating(gl, posmap, verbose = FALSE))
  gl <- gl[, .(player_id, player_name, match_id, match_date, league, season,
               team_id, minutes_played, epv_offensive, epv_defensive)]
} else {
  gl <- gl[!is.na(epv_offensive_adj) & !is.na(epv_defensive_adj),
           .(player_id, player_name, match_id, match_date, league, season,
              team_id, minutes_played = total_minutes,
              epv_offensive = epv_offensive_adj,
              epv_defensive = epv_defensive_adj)]
}
# Season from the LABEL, never the match month: the month>=7 rule mis-seasoned
# 272,671 of 2.4M game-log rows (BRA 70%, MLS 52%, ARG 38%, every summer
# tournament), so they joined the wrong season's opponent strength and sat in
# the wrong league-season FE (review R074/R075).
.sey_map <- unique(gl$season)
.sey_map <- stats::setNames(as.integer(extract_season_end_year(.sey_map)), .sey_map)
gl[, season_end_year := unname(.sey_map[season])]
if (anyNA(gl$season_end_year)) {
  cli::cli_abort("Unparseable season label{?s} in game logs: {.val {unique(gl$season[is.na(gl$season_end_year)])}}")
}
t_log(sprintf("loaded game_logs in %.1fs: %s rows, %s players, %s matches",
              as.numeric(Sys.time()-t0, units="secs"),
              format(nrow(gl), big.mark=","),
              format(uniqueN(gl$player_id), big.mark=","),
              format(uniqueN(gl$match_id), big.mark=",")))

## --- 2. Build match → opponent lookup (once for all snapshots) ---
t0 <- Sys.time()
lu <- as.data.table(read_parquet("../pannadata/data/opta/opta_lineups.parquet"))
match_teams <- unique(lu[, .(match_id, team_id, team_name)])
match_pairs <- match_teams[, {
  if (.N == 2L) list(team_id = team_id, opp_team_id = rev(team_id),
                       opp_team_name = rev(team_name))
  else list(team_id = team_id, opp_team_id = NA_character_,
             opp_team_name = NA_character_)
}, by = match_id]
gl <- match_pairs[gl, on = c("match_id","team_id")]
t_log(sprintf("opponent lookup + join in %.1fs (NAs: %d/%d)",
              as.numeric(Sys.time()-t0, units="secs"),
              sum(is.na(gl$opp_team_id)), nrow(gl)))

## --- 2b. Compute per-player man-advantage shares (share_up / share_dn) ---
## Strips the residual 11v10/10v11 volume surplus (+0.06 to +0.14 per 90 for
## attackers, validated on 2.39M Big-5 actions) inside calculate_epr_regression().
## Uses opta_events.parquet + opta_lineups.parquet (on-pitch players only,
## coach/bench/subbed-off reds excluded, 2nd-yellow double rows deduplicated).
EPR_CONTROL_MAN_ADV <- if (exists("EPR_CONTROL_MAN_ADV", envir = globalenv(), inherits = FALSE)) {
  isTRUE(get("EPR_CONTROL_MAN_ADV", envir = globalenv()))
} else !identical(Sys.getenv("EPR_CONTROL_MAN_ADV", "1"), "0")

ev_path <- "../pannadata/data/opta/opta_events.parquet"
if (isTRUE(EPR_CONTROL_MAN_ADV) && file.exists(ev_path)) {
  t0 <- Sys.time()
  ev_rc <- as.data.table(read_parquet(
    ev_path,
    col_select = c("match_id", "event_type", "minute", "second", "team_id", "player_id")
  ))[event_type %in% c("red_card", "second_yellow") &
       !is.na(player_id) & nzchar(trimws(as.character(player_id)))]
  ev_rc[, red_minute := as.numeric(minute) + ifelse(is.na(second), 0, as.numeric(second) / 60)]
  ev_rc[, `:=`(match_id = as.character(match_id),
               player_id = trimws(as.character(player_id)),
               team_id = as.character(team_id))]
  # Filter against lineups (played > 0 mins, not already subbed off before red)
  lu_rc <- lu[!is.na(minutes_played) & as.numeric(minutes_played) > 0,
              .(match_id = as.character(match_id),
                player_id = trimws(as.character(player_id)),
                .sub_off = as.numeric(sub_off_minute))]
  lu_rc <- lu_rc[, .(.sub_off = if (all(is.na(.sub_off))) NA_real_ else max(.sub_off, na.rm = TRUE)),
                 by = .(match_id, player_id)]
  lu_mids <- unique(as.character(lu$match_id))
  ev_rc[, `:=`(.in_lu_ok = FALSE, .sub_off = NA_real_)]
  ev_rc[lu_rc, on = .(match_id, player_id), `:=`(.in_lu_ok = TRUE, .sub_off = i..sub_off)]
  ev_rc <- ev_rc[!(match_id %chin% lu_mids) |
                   (.in_lu_ok & (is.na(.sub_off) | .sub_off == 0 | red_minute <= .sub_off + 1.0))]
  # Deduplicate second_yellow + red_card per (match_id, player_id)
  setorder(ev_rc, match_id, player_id, red_minute)
  ev_rc <- ev_rc[, .SD[1L], by = .(match_id, player_id)][, .(match_id, team_id, red_minute)]

  # Build exact [on_minute, off_minute] intervals from lineups for rows in gl
  lu_int <- lu[, .(
    match_id = as.character(match_id),
    player_id = as.character(player_id),
    on_minute = fifelse(is_starter %in% TRUE, 0,
                        fifelse(!is.na(sub_on_minute), as.numeric(sub_on_minute), 0)),
    off_minute = fifelse(!is.na(sub_off_minute) & as.numeric(sub_off_minute) > 0,
                         as.numeric(sub_off_minute),
                         pmin(90, fifelse(is_starter %in% TRUE, 0,
                                          fifelse(!is.na(sub_on_minute), as.numeric(sub_on_minute), 0)) +
                                as.numeric(minutes_played)))
  )]
  lu_int <- unique(lu_int, by = c("match_id", "player_id"))
  gl_int <- merge(gl[, .(match_id = as.character(match_id),
                         player_id = as.character(player_id),
                         team_id = as.character(team_id),
                         minutes_played)],
                  lu_int, by = c("match_id", "player_id"), all.x = TRUE)
  gl_int[is.na(on_minute), on_minute := 0]
  gl_int[is.na(off_minute), off_minute := pmin(as.numeric(minutes_played), 90)]

  ma_shares <- compute_player_man_adv_share(gl_int, ev_rc)
  n_before_ma <- nrow(gl)
  gl <- merge(gl, ma_shares[, .(match_id, player_id, share_up, share_dn)],
              by = c("match_id", "player_id"), all.x = TRUE)
  stopifnot(nrow(gl) == n_before_ma)
  gl[is.na(share_up), share_up := 0]
  gl[is.na(share_dn), share_dn := 0]
  t_log(sprintf("man-advantage shares joined in %.1fs: %s clean reds, %.2f%% rows with share_up>0, %.2f%% with share_dn>0",
                as.numeric(Sys.time() - t0, units = "secs"),
                format(nrow(ev_rc), big.mark = ","),
                100 * mean(gl$share_up > 0),
                100 * mean(gl$share_dn > 0)))
  rm(ev_rc, lu_rc, lu_int, gl_int, ma_shares)
} else {
  t_log(sprintf("man-advantage shares skipped (enabled=%s, opta_events exists=%s)",
                EPR_CONTROL_MAN_ADV, file.exists(ev_path)))
}

## --- 3. Join opp_def_rating from team_season_strength ---
t0 <- Sys.time()
ts <- as.data.table(read_parquet("data-raw/cache-opta/team_season_strength.parquet"))
## Since panna#224 the file is keyed on team_id, so the team_name remap this
## used to do is gone -- it was the source of ~0% match rates in MLS / Liga MX /
## Saudi / Argentina, and its inline season parser had the same calendar-year
## bug (it read "2025" as season_end_year 2025 only by luck of the branch order).
if (!"team_id" %in% names(ts)) {
  cli::cli_abort(paste(
    "team_season_strength.parquet has no {.field team_id} column -- it predates",
    "panna#224. Regenerate with",
    "{.path data-raw/player-ratings-opta/07c_team_season_strength.R}."))
}
.assert_team_strength_sign_convention(ts, "build_epr_weekly.R")
stopifnot(!anyDuplicated(ts, by = c("team_id", "season_end_year")))

n_before <- nrow(gl)
gl <- merge(gl, ts[, .(team_id, season_end_year,
                         opp_def_rating = def_rating,
                         opp_ts_coverage = coverage)],
             by.x = c("opp_team_id","season_end_year"),
             by.y = c("team_id","season_end_year"), all.x = TRUE)
stopifnot(nrow(gl) == n_before)   # a duplicated key would row-multiply, not error
n_na <- sum(is.na(gl$opp_def_rating))
## Fill with the season median, not 0: the ratings are not centred on 0, and a
## constant fill is absorbed by the league-season FE -- which is precisely how
## the control went inert for eight competitions without anything failing.
if (n_na > 0) {
  med <- gl[, .(.med = median(opp_def_rating, na.rm = TRUE)), by = season_end_year]
  gl <- merge(gl, med, by = "season_end_year", all.x = TRUE)
  gl[is.na(opp_def_rating), opp_def_rating := .med]
  gl[, .med := NULL]
  gl[is.na(opp_def_rating), opp_def_rating := 0]   # season with no ratings at all
}
stopifnot(!anyNA(gl$opp_def_rating))
t_log(sprintf("opp_def_rating joined on team_id in %.1fs: %d unmatched (%.1f%%), median-filled",
              as.numeric(Sys.time()-t0, units="secs"),
              n_na, 100*n_na/nrow(gl)))

## --- 3b. Per-league EPV calibration offsets (co-occurrence NETWORK, END-ADD) ---
## Estimated with build_league_network() — the SAME same-season co-occurrence
## estimator PSR uses (PSR <- PSV network) — run separately on offensive and
## defensive EPV to produce offset_off / offset_def, Big-5-anchored.
##
## APPLICATION = END-ADD, consistent with PSR (apply_psr_league_offsets): we run
## calculate_epr_regression with the league-season FE KEPT (league_offsets=NULL),
## so β_player is "above its league-season mean", then ADD offset_off/offset_def
## to epr_off/epr_def per player's as-of-date primary league (apply_epr_league_
## offsets). We do NOT shift y inside the regression: the offset is a LEAGUE-level
## quantity and must apply at full strength, not be discounted by each player's
## ridge shrinkage (which shifting-y-then-shrinking-β does — it pulls low-sample
## weak-league players back toward the GLOBAL mean, defeating the purpose). End-add
## shrinks each player toward their own LEAGUE prior — correct, and additive so an
## offset-only change is a cheap re-apply (no full rebuild), like PSR.
##
## Replaces the legacy UCL-anchored compute_league_offsets(), which over-swung on
## thin-bridge leagues (MLS -0.346 vs network -0.102, burying the whole league;
## CAFCL -0.169 from a 7-player chain). build_league_network needs `total_minutes`;
## gl renamed it to minutes_played.
##
## FLAT vs quality-aware — settled empirically (2026-06-23, same-season mover study,
## ~10.6k EPV / 10.5k PSV movers, harmonic-mean-of-minutes weights):
##   * The dramatic "elites get discounted less" signal was ~90% regression-to-the-
##     mean artifact (regressing weak-strong on strong). Gone under a clean proxy.
##   * Mean inflation is rock-solid (+0.041 EPV) -> the flat offset MAGNITUDE is right.
##   * Gap-controlled independent-proxy slope = +0.15 (EPV, real flat-track-bully:
##     elites inflate weak-league EPV MORE) but small (~0.03 across the quality
##     range) and points toward discounting elites *more* -> flat is conservative,
##     not harsh. PSR slope ~0 (flat). So a FLAT offset is the right, non-overfit call.
## FUTURE POLISH (documented, low priority): (a) optional gentle flat-track-bully
## tilt for EPR (+~0.03 to top-quality); (b) rescale offsets ~1.1-1.2x — the gap
## coefficient was 1.10 (EPV)/1.20 (PSV), i.e. the network mildly under-estimates
## the true league gap.
gl[, total_minutes := minutes_played]
off_net <- build_league_network(gl, value_col = "epv_offensive", verbose = FALSE)
def_net <- build_league_network(gl, value_col = "epv_defensive", verbose = FALSE)
league_offsets <- merge(off_net[, .(league, offset_off = offset)],
                        def_net[, .(league, offset_def = offset)],
                        by = "league", all = TRUE)
league_offsets[is.na(offset_off), offset_off := 0]
league_offsets[is.na(offset_def), offset_def := 0]
league_offsets[, offset_tot := offset_off + offset_def]
t_log(sprintf("EPV-network league offsets: %d leagues (Big-5-anchored, end-add)", nrow(league_offsets)))
print(league_offsets[order(offset_tot), .(league,
                       offset_off = round(offset_off, 3),
                       offset_def = round(offset_def, 3),
                       offset_tot = round(offset_tot, 3))])

## Per-player as-of-date DECAY-WEIGHTED BLEND of league offsets.
## Each game contributes its league's offset, weighted the SAME way the regression
## weights it (decay = 900d × minutes), then end-added outside the regression so it
## survives at full strength (an in-regression per-game y-shift gets washed out by
## the ridge — tested: MLS mean -0.003 vs -0.10). This is game-level adjustment
## realized at full strength, and it handles mid-season movers correctly (e.g. a
## 60% MLS / 40% EPL window gets a blended discount, not the single primary league).
##
## Efficiency: w_g = exp(-(d - md_g)/decay)·min_g; the exp(-d/decay) factor is
## common to numerator and denominator so it CANCELS in the blend ratio. We
## precompute the per-game factor gfac = exp((md_g - max_md)/decay)·min_g once
## (max-date-shifted for numerical safety), and each snapshot is just a weighted
## sum over games before d. NA-offset leagues contribute offset 0.
DECAY_BLEND_DAYS <- 900L                      # match the EPR-regression decay
glb <- merge(gl[!is.na(league), .(player_id, league, match_date, minutes_played)],
             league_offsets[, .(league, offset_off, offset_def)], by = "league", all.x = TRUE)
glb[is.na(offset_off), offset_off := 0]
glb[is.na(offset_def), offset_def := 0]
.maxmd <- as.numeric(max(glb$match_date))
glb[, gfac := exp((as.numeric(match_date) - .maxmd) / DECAY_BLEND_DAYS) * minutes_played]
glb[, c("woff", "wdef") := .(gfac * offset_off, gfac * offset_def)]
data.table::setkey(glb, match_date)
.blend_offset_asof <- function(d) {
  hist <- glb[match_date < d]
  if (!nrow(hist)) return(NULL)
  hist[, .(offset_off = sum(woff) / sum(gfac),
           offset_def = sum(wdef) / sum(gfac)), by = player_id]
}

## --- 4. Define snapshot dates (full history, weekly) ---
## Weekly snapshots across the whole game_logs history. Step 02 of the match-
## prediction pipeline takes the latest snapshot within each season_end_year,
## so coverage must span every training season — mirroring opta_psr_weekly.
end_date   <- max(gl$match_date)
start_date <- min(gl$match_date) + 90L   # skip first ~3 months (thin history)
snapshots  <- seq(start_date, end_date, by = "week")
## The weekly grid is anchored on the first match date, so it lands on one weekday
## (Fridays) and every fit uses match_date < ref_date. A Wednesday run therefore
## stopped at the previous Friday: the file published 2026-11-11 had its newest
## snapshot at 2026-11-06 and held no match from that weekend, and by the next
## run the "current" EPR was two weekends behind. Add one snapshot the day after
## the newest match, as the weekly PSR file does. It is off the grid, so an
## incremental run never reuses it (section 4b) and only the newest one exists.
weekly_grid <- snapshots
if (end_date + 1L > max(snapshots)) snapshots <- c(snapshots, end_date + 1L)
t_log(sprintf("Building %d weekly snapshots: %s -> %s",
              length(snapshots), start_date, end_date))

out_path <- "../pannadata/data/opta/opta_epr_weekly.parquet"

## --- 4b. Incremental: reuse snapshots older than a recompute buffer ----
## Each snapshot is an independent calculate_epr_regression() fit filtered to
## `match_date < ref_date` (verified leak-free), so a snapshot older than the
## buffer is fully determined by matches that already existed last run — it is
## immutable and can be reused verbatim. We recompute only the recent window
## (covers new matches + late-arriving results) and any brand-new snapshot
## dates the advancing end_date introduced. ~25 min full rebuild -> ~3 min.
## Set EPR_FORCE_FULL_REBUILD=1 to force all 1346 snapshots (e.g. after a
## method/offset change that shifts historical values).
RECOMPUTE_BUFFER_DAYS <- 28L
## DEFAULT IS NOW A FULL REBUILD (2026-11-15). Reuse is only sound while the game
## logs an old snapshot was fitted on have not changed, and they change in two
## ways nothing here can see cheaply: (1) rebuilds and re-pricings -- four between
## June and November 2026, each of which left a join in the published file
## (week-on-week correlation of EPR across all players, normally 0.999+, was
## 0.920 at 2026-06-26 and 0.966 at 2026-09-18, and every player moved by +0.0046
## in one week at 2026-09-25); (2) every weekly export re-centres the in-progress
## season's epv_*_adj columns over the whole league-season, so even "unchanged"
## matches carry slightly different values each run. A fingerprint of the old
## game logs was tried and dropped in review: (2) makes it differ most weeks.
## A full rebuild is 25-46 minutes on a runner and cannot mix vintages.
## Set EPR_INCREMENTAL=1 for a quick local run that reuses old snapshots; do not
## publish one. EPR_FORCE_FULL_REBUILD is still honoured and wins.
## (pannaverse docs/reviews/FABLE-FULL-REVIEW-2026-11-15.md, W3.)
force_full_epr <- nzchar(Sys.getenv("EPR_FORCE_FULL_REBUILD")) ||
  !nzchar(Sys.getenv("EPR_INCREMENTAL"))
keep_existing <- NULL
if (force_full_epr) {
  t_log("Full rebuild (the default; EPR_INCREMENTAL=1 reuses old snapshots) — recomputing every snapshot")
} else if (file.exists(out_path)) {
  existing_epr <- tryCatch(as.data.table(read_parquet(out_path)),
                           error = function(e) { t_log(sprintf(
                             "could not read existing parquet (%s) — full rebuild",
                             conditionMessage(e))); NULL })
  ## Reuse is only sound when the old snapshots were built from the same ledger
  ## and window. A file from before the stamp existed counts as "epv" on every
  ## season. Without this check a switch of source would keep ~99% of its
  ## snapshots from the old build and recompute a 28-day tail -- a mixed file
  ## that reads as the new source.
  .config_changed <- FALSE
  .old_src <- if (!is.null(existing_epr) && "epr_source" %in% names(existing_epr))
    unique(existing_epr$epr_source) else "epv"
  .old_min <- if (!is.null(existing_epr) && "epr_min_season_end_year" %in% names(existing_epr))
    unique(existing_epr$epr_min_season_end_year) else NA_integer_
  .new_min <- if (is.null(.min_sy)) NA_integer_ else as.integer(.min_sy)
  if (!is.null(existing_epr) &&
      !(identical(.old_src, EPR_SOURCE) && identical(as.integer(.old_min), .new_min))) {
    t_log(sprintf("existing parquet was built from %s (seasons >= %s), this run is %s (>= %s) -- full rebuild",
                  paste(.old_src, collapse = "/"), paste(.old_min, collapse = "/"),
                  EPR_SOURCE, .new_min))
    existing_epr <- NULL
    .config_changed <- TRUE
  }
  if (!is.null(existing_epr) && "snapshot_date" %in% names(existing_epr) &&
      nrow(existing_epr) > 0) {
    existing_epr[, snapshot_date := as.Date(snapshot_date)]
    cutoff <- end_date - RECOMPUTE_BUFFER_DAYS
    ## Grid dates only: a previous run's run-date snapshot is not reused.
    keep_existing <- existing_epr[snapshot_date < cutoff & snapshot_date %in% weekly_grid]
    snapshots <- snapshots[snapshots >= cutoff]
    t_log(sprintf("Incremental: reuse %s rows (<%s), recompute %d snapshots (>=%s)",
                  format(nrow(keep_existing), big.mark = ","), cutoff,
                  length(snapshots), cutoff))
  } else if (!isTRUE(.config_changed)) {
    t_log("existing parquet unusable (no snapshot_date / empty) — full rebuild")
  }
} else {
  t_log("no existing parquet — full rebuild")
}

## --- 5. Run calculate_epr_regression() at each snapshot ---
## Note: weight is exp(-days_since / DECAY), so true half-life is DECAY * ln(2).
## Legacy EPV uses DECAY = 900 (623.8d half-life); net_goals uses DECAY = 433
## (~300d true half-life).
DECAY <- if (EPR_SOURCE == "net_goals") 433L else 900L
PRIOR_STRENGTH <- 5
ALPHA <- 0   # pure ridge (keeps all players, no zeroing)

t0 <- Sys.time()
all_snaps <- vector("list", length(snapshots))
for (i in seq_along(snapshots)) {
  d <- snapshots[i]
  # FE-mode (league_offsets = NULL keeps the league-season FE; tier off, since
  # the network offset replaces the coarse tier interaction). β_player is then
  # "above league-season mean"; we end-add the network offset below.
  res <- calculate_epr_regression(
    gl, ref_date = d, decay = DECAY,
    prior_strength = PRIOR_STRENGTH, alpha = ALPHA,
    tier_interaction = FALSE, league_offsets = NULL,
    verbose = FALSE
  )
  if (nrow(res) > 0) {
    res <- as.data.table(res)
    bl <- .blend_offset_asof(d)                # decay-weighted blend offset per player
    if (!is.null(bl)) {
      res <- merge(res, bl, by = "player_id", all.x = TRUE)
      res[is.na(offset_off), offset_off := 0]
      res[is.na(offset_def), offset_def := 0]
      res[, epr_offensive := epr_offensive + offset_off]     # end-add (full strength)
      res[, epr_defensive := epr_defensive + offset_def]
      res[, epr := epr_offensive + epr_defensive]            # preserve epr = off + def
      res[, c("offset_off", "offset_def") := NULL]           # keep the slim schema
    }
    res[, snapshot_date := d]
    all_snaps[[i]] <- res
  }
  if (i %% 10 == 0) {
    el <- as.numeric(Sys.time() - t0, units = "secs")
    rate <- el / i
    eta <- rate * (length(snapshots) - i)
    cat(sprintf("  snapshot %d/%d (%s) — %.0fs elapsed, ~%.0fs remaining\n",
                i, length(snapshots), d, el, eta))
  }
}
new_epr <- rbindlist(all_snaps, use.names = TRUE, fill = TRUE)
n_new_snaps <- if (nrow(new_epr) > 0) uniqueN(new_epr$snapshot_date) else 0L
if (n_new_snaps == 0L) {
  stop("All recomputed snapshots failed (0 produced) — refusing to publish. ",
       "Reused rows alone would stagnate the EPR cache.", call. = FALSE)
}

## Merge reused (immutable) rows with freshly recomputed ones. Dedup on
## (snapshot_date, player_id) keeping the new rows on any overlap.
if (!is.null(keep_existing) && nrow(keep_existing) > 0) {
  common <- intersect(names(keep_existing), names(new_epr))
  epr_weekly <- rbindlist(list(keep_existing[, ..common], new_epr[, ..common]),
                          use.names = TRUE, fill = TRUE)
  epr_weekly <- unique(epr_weekly, by = c("snapshot_date", "player_id"),
                       fromLast = TRUE)
  t_log(sprintf("Merged: %s reused + %s recomputed -> %s rows",
                format(nrow(keep_existing), big.mark = ","),
                format(nrow(new_epr), big.mark = ","),
                format(nrow(epr_weekly), big.mark = ",")))
} else {
  epr_weekly <- new_epr
}
setorder(epr_weekly, snapshot_date, player_id)
## Stamp what built the file, so the next incremental run can tell (section 4b).
epr_weekly[, epr_source := EPR_SOURCE]
epr_weekly[, epr_min_season_end_year := if (is.null(.min_sy)) NA_integer_ else as.integer(.min_sy)]
t_log(sprintf("Done fitting %d snapshots in %.1f min",
              length(snapshots),
              as.numeric(Sys.time()-t0, units="mins")))
t_log(sprintf("Output: %d rows across %d snapshots, %d unique players",
              nrow(epr_weekly), uniqueN(epr_weekly$snapshot_date),
              uniqueN(epr_weekly$player_id)))

## --- 6. Save ---
write_parquet(epr_weekly, out_path)
t_log(sprintf("Saved -> %s (%.1f MB)",
              out_path, file.size(out_path) / 1e6))

## --- 6b. Publish to opta-latest (manifest-gated) ---
## vb_publish() (R/versebus.R) replaces epr-weekly-snapshot.yml's separate
## `gh release upload` step: hashes first, uploads with bounded retries,
## verifies the live asset list, then writes bus_manifest.json last -- same
## publish path as 08b_export_psr_weekly.R / 13_publish_release_data.R,
## unified onto opta-latest (Pete's decision 2026-07-14). Upload toggle
## mirrors 08b/10b's upload_psr/upload_game_logs -- set upload_epr <- FALSE
## before sourcing to build the parquet locally without publishing.
if (!exists("upload_epr")) upload_epr <- TRUE
## R026: CI sets PANNA_PUBLISH_DISABLED on any ref other than main/dev.
if (tolower(Sys.getenv("PANNA_PUBLISH_DISABLED", "")) %in% c("true", "1")) {
  t_log("PANNA_PUBLISH_DISABLED is set -- forcing upload_epr = FALSE")
  upload_epr <- FALSE
}
if (!isTRUE(upload_epr)) {
  t_log("upload_epr = FALSE -- wrote parquet locally, NOT publishing.")
} else {
  manifest <- vb_publish(out_path, repo = "peteowen1/pannadata", tag = "opta-latest",
                         rows = c(opta_epr_weekly.parquet = nrow(epr_weekly)))
  t_log(sprintf("Published -> opta-latest (generation %s)", manifest$generation))
}

## --- 6. Latest snapshot sanity check ---
latest <- max(epr_weekly$snapshot_date)
cat(sprintf("\nLatest snapshot: %s\n", latest))
top10 <- epr_weekly[snapshot_date == latest][order(-epr)][1:10]
cat("Top 10 by EPR:\n")
print(top10[, .(player_name,
                 epr = round(epr, 3),
                 epr_off = round(epr_offensive, 3),
                 epr_def = round(epr_defensive, 3),
                 wt_games = round(wt_games, 1),
                 n_games)])
