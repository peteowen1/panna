# Changelog

## panna 0.3.136

- Net goals breakdown: a “Share of unlisted team-mates” row now needs
  more than 1e-12 goals, not more than 0. Float rounding left ~1e-16
  rows for players with nothing folded to them, a different set on each
  run (1,633 of 9,143 such rows in 2015-16). Totals move by under 1e-12.
- `game-logs-rebuild.yml` builds skills step 01 once in its own job
  instead of in every season part (47% of the 26 Nov run’s runner time).
  Tested on 2015-16 against main’s workflow: game logs identical, season
  jobs 12-13 min instead of 19-28.
- New: `data-raw/check_published_freshness.py` with a daily
  `freshness-check.yml` (issue
  [\#504](https://github.com/peteowen1/panna/issues/504)), and
  `data-raw/epv/fetch_rebuild_parts.sh` (with `join_rebuild_parts.R` and
  `compare_rebuilt_game_logs.R`) to check a rebuild against the
  published game logs.

## panna 0.3.135

- CI: every job that reads `WORKFLOW_PAT` now takes it from the
  `cross-repo` GitHub Environment, which only `main` and `dev` can use.
  Its first step fails on those branches if the PAT is empty, so the
  `github.token` fallback cannot hide a missing secret.
  `epr-weekly-snapshot.yml` and `league-walkforward.yml` gain
  `actions: read` for branch dry runs on `github.token`.
- `data-raw/`: 14 finished research files deleted and the v5.1/v5.2 EPV
  publishers moved to `data-raw/epv/one-shot/` (issue
  [\#506](https://github.com/peteowen1/panna/issues/506)).
- New analysis scripts, not called by any pipeline:
  `score_vs_bookmaker.R` (match model against bookmaker prices) and
  `player-stat-preds/00_score_simple_baselines.R`.
- The EPV job publishes its scored-shots cache,
  `opta_scored_shots.parquet`, to the `predictions-cache` release, and
  the Opta RAPM job downloads it before step 1 (issue
  [\#505](https://github.com/peteowen1/panna/issues/505)). Step 1 reuses
  a league-season only when its key matches, as before, so a missing or
  stale file just means local conversion. Not `opta-latest`, which
  [`pb_download_opta()`](https://peteowen1.github.io/panna/reference/pb_download_opta.md)
  downloads whole.

## panna 0.3.134

- EPV credit: an Opta type 83 (a defender’s missed tackle) is no longer
  an action (panna#532,
  [\#533](https://github.com/peteowen1/panna/issues/533)). It used to
  reach SPADL as a `take_on`, so the defending team held the ball for
  one row. That charged the attacker’s action before it a turnover that
  never happened (2,405 actions, mean -0.0101, EPL 2026-27) and paid the
  attacker after it as if he had won the ball back (+21.5 EPV).
  [`attach_missed_tackles()`](https://peteowen1.github.io/panna/reference/attach_missed_tackles.md)
  now makes the defender the duel loser (`opponent_player_id`,
  `opponent_from_83`) of the attacking team’s next action within 3 s and
  drops the row.
  [`assign_epv_credit()`](https://peteowen1.github.io/panna/reference/assign_epv_credit.md)
  moves half of that action’s positive credit to him as blame. This is
  zero-sum like other duels, applies to every action type including
  shots, and a loss is not shared. Per-player EPV moves a median 0.056
  (rank agreement 0.9963, 246 EPL players). The EPV model is not
  retrained: it still learned 83 as `take_on`. A SPADL cache built
  before this version is rebuilt.
- R-CMD-check and pkgdown use `GITHUB_TOKEN`, not `WORKFLOW_PAT`; they
  only install the public pannamodels.

## panna 0.3.133

- RAPM step 1 takes penalties from SPADL’s `is_penalty`, so they leave
  the non-penalty xG target (panna#521,
  [\#526](https://github.com/peteowen1/panna/issues/526)). The old
  detector expected a JSON array and found 0 penalties in 2.19M shots;
  step 1 now also stops when 5,000+ shots score 0 penalties. Moves every
  RAPM-descended rating (xRAPM rank agreement 0.9868 against a control
  build); ships with a rebuilt SPM panel and legacy prior, per
  pannaverse `docs/plans/PANNA521-ROLLOUT.md`.
- Keeper GSAA, `xgot_faced` and `goals_minus_xgot` in the xmetrics table
  use the md5-pinned xGOT v3.2, as the shot table and 10b do (panna#523,
  [\#524](https://github.com/peteowen1/panna/issues/524)).
  `placement_added`/`xgot_placement` still subtract the September xG
  until panna#466.
- Opta RAPM step 1 and the EPV xMetrics job score shots through one
  function, `score_spadl_shots()` (`R/scored_shots_cache.R`), instead of
  two copies (issue
  [\#505](https://github.com/peteowen1/panna/issues/505)). The EPV job
  writes `data-raw/cache/epv/opta_scored_shots.parquet`, one row per
  shot with a `cache_key` per league-season (hash of the events, the
  shot lookup, the xG model and `SCORED_SHOTS_VERSION`). RAPM step 1
  reuses a league-season only when that key equals the key recomputed
  from the events it loaded; anything else (no file, no entry, a changed
  event file or xG model) converts and scores locally as before. Nothing
  publishes or downloads the file yet, so until a workflow does, every
  league-season is a local conversion.
- Structural WP: the `red_home` monotone constraint is -1, not +1
  (panna#511). `red_home` is home reds minus away reds, so the +1
  constraint could not be met and the live model ignores red cards.
  Takes effect when the model is retrained (05d) and republished.

## panna 0.3.132

- New exported
  [`calibrate_spm_variance()`](https://peteowen1.github.io/panna/reference/calibrate_spm_variance.md)
  (panna#168): an order-preserving linear rescale of SPM to a target sd
  (a vector such as RAPM, or a number), about the weighted mean, for a
  separate display column such as `spm_display`. SPM is compressed at
  every grain (season sd 0.025 against PSV 0.06-0.07); this is the
  issue’s cheapest knob. It is not wired into any pipeline or export, so
  no published number changes, and the xRAPM prior still reads the raw
  `spm`. Lambda below `lambda.min` and a glmnet-only or
  match-grain-trained SPM for per-match display are not done.
- `pack_publish_game_logs.R` writes the current-season alias
  `game_logs.parquet` only when the pack includes the newest season. A
  past-seasons-only republish (`GL_SEASONS` without 2026-27) would have
  pointed the alias at 2025-26; caught on the 25 Nov dry run, before the
  22-season republish.

## panna 0.3.131

- Live PSV constants now carry the PSV league offset (panna#516). 10b
  adds `psv_league_offset` to game-log PSV after centring and
  calibration, and `07c_build_live_psv_constants.R` did not, so live PSV
  on match pages sat `-offset` away from the game logs (Scottish
  Premiership starters +0.11 a game, A-League +0.12, Premier League
  -0.02). 07c now subtracts each league’s offset from K (`psr` in full,
  `osr`/`dsr` half each) through the new internal
  [`.psv_live_fold_league_offsets()`](https://peteowen1.github.io/panna/reference/dot-psv_live_fold_league_offsets.md),
  and stops if `psr_league_offsets.parquet` is missing.
  `inst/extdata/psv_live_constants.csv` is the build CI published to
  pannadata `blog-latest` on 19 Nov with the same step applied (61,229
  player-games behind it, against 16,075 in the hand-built file it
  replaces).
- `piero_percentile` in the published game logs is now a season-wide
  rank. 10b ranks over the leagues one run builds and the rebuild builds
  each season in parts by league, so each player was ranked within his
  part (2023-2024: 1,956 of 11,347 players carried more than one
  percentile, up to 87 points off). `pack_publish_game_logs.R` now
  recomputes it on each whole season file before publishing, through the
  new internal `recompute_piero_percentile()` (panna#507).

## panna 0.3.130

- WPA net ledger, own goals (panna#273,
  [\#514](https://github.com/peteowen1/panna/issues/514)):
  [`wpa_build_ledger()`](https://peteowen1.github.io/panna/reference/wpa_build_ledger.md)
  gives 25% of the scoring side’s gain to its last player on the ball
  before the own goal, in the same half (`own_goal_credit`, role
  `own_goal_setup`, in `wpa_own`), and moves 25% of the own-goal
  scorer’s blame to his team’s pool (`own_goal_relief`). Team totals are
  unchanged; both at 0 reproduce the old ledger. Brighton 5-0 Palace:
  Groß 0.029 -\> 0.076, Canvot -0.201 -\> -0.159.

## panna 0.3.129

- The weekly PSR job publishes `psv_live_constants.csv` (blog-latest)
  and step 08 publishes `opta_skills.parquet` /
  `opta_match_stats.parquet` (opta-latest) through
  [`vb_publish()`](https://peteowen1.github.io/panna/reference/vb_publish.md),
  not `gh release upload --clobber` / `pb_upload(overwrite = TRUE)`,
  which delete the live asset before uploading (panna#512).

## panna 0.3.128

- Predictions step 02b computes its 1 July skill snapshots in one batch
  pass instead of one
  [`estimate_player_skills()`](https://peteowen1.github.io/panna/reference/estimate_player_skills.md)
  call per date (panna#442, ~4 min off each daily run). The batch
  estimator’s `as_of` mode now works without cached prior centres: each
  date is centred on the matches before it, as the single-date estimator
  does. Checked on the real caches for every date 2014-2026: identical
  players and positions, skills within 3e-13.

## panna 0.3.127

- Net goals: pool credit from a keeper save or an own goal is now spread
  flat across the players on the pitch, never by defensive work
  ([`ng_spread_pools()`](https://peteowen1.github.io/panna/reference/ng_spread_pools.md),
  Pete 2026-11-18). The rest of the defensive pool keeps
  `dacts_share = 0.5`. Brighton 5-0 Palace (18 Oct): 2.34 of Brighton’s
  5.31 goals of defensive-pool credit was an own goal and Palace saves
  falling to rebound goals. ENG 2026-27: team totals unchanged, position
  means per 90 within 0.003, Vušković -0.32, Groß +0.19 for the season.

## panna 0.3.126

- `career-panna.yml` publishes only after a rank check: step 09 builds,
  and a new last step uploads `career_panna.parquet` when its rank
  Spearman against the published file is at least 0.95 (`force_publish`
  dispatch input for a deliberate change). The weekly run used to
  publish before its compare step ran.

## panna 0.3.125

- `returner_status()` is replaced by
  [`returner_rust()`](https://peteowen1.github.io/panna/reference/returner_rust.md),
  a returning-player rule with no cliffs
  ([\#497](https://github.com/peteowen1/panna/issues/497)): rust rises
  on an S-curve of club matches missed (centre 4; an unused-sub game
  counts 0.75) and drains over 1,800 minutes back.
  [`returner_adjusted_panna()`](https://peteowen1.github.io/panna/reference/returner_adjusted_panna.md)
  now takes rust, with `max_discount = 0.25`. Chosen on hold-outs that
  include fringe players; ties the earlier flat rule. Not used by any
  pipeline.

## panna 0.3.124

- `skills-seasonal.yml`’s Monday schedule now publishes
  `06_seasonal_ratings.rds` and its siblings on main. It was gate-only
  until Pete walked the first publish through on named players
  (2026-11-14); the coverage gate and the republished-mid-run refusal
  still guard every upload.

## panna 0.3.123

- Keeper OSR/DSR (and OSV/DSV) are now the keeper PSR fit split by what
  each stat is: distribution (passes, accurate passes, long balls,
  throws, touches; club-adjusted) is attack, every other term is defence
  ([\#429](https://github.com/peteowen1/panna/issues/429)). The separate
  `gk_osr`/`gk_dsr` fits had conceding raise DSR and errors raise OSR
  (Neuer 0.322 attack / -0.068 defence; now 0.004 / 0.249). Total
  PSR/PSV are unchanged;
  `gk_osr_coefficients.csv`/`gk_dsr_coefficients.csv` are no longer
  read.
- New `returner_status()` and
  [`returner_adjusted_panna()`](https://peteowen1.github.io/panna/reference/returner_adjusted_panna.md):
  the returning-player rule and the flat discount (keep 85% of the lead
  over replacement) chosen on a hold-out in
  [\#497](https://github.com/peteowen1/panna/issues/497). Not used by
  any pipeline; the team page uses pannadata’s copy.

## panna 0.3.122

- [`add_wp_xi_strength()`](https://peteowen1.github.io/panna/reference/add_wp_xi_strength.md)
  de-duplicates ratings on (player_id, snapshot) before its rolling
  join, so a repeated ratings row can no longer count a starter twice
  ([\#484](https://github.com/peteowen1/panna/issues/484),
  [\#487](https://github.com/peteowen1/panna/issues/487)).
- `ci_fetch_models.R` md5-pins `wp_structural_model.rds` (2a190fac) like
  the xG/xGOT models. A different model stops the run; a failed or
  missing download turns the WPA ledger off
  ([\#484](https://github.com/peteowen1/panna/issues/484),
  [\#487](https://github.com/peteowen1/panna/issues/487)).

## panna 0.3.121

- `career-panna.yml` now runs every Monday at 20:00 UTC and publishes
  `career_panna.parquet`
  ([\#494](https://github.com/peteowen1/panna/issues/494)). It had no
  schedule, so the site’s Panna sat at the 2026-10-18 build for four
  weeks.

## panna 0.3.120

- The weekly EPR job rebuilds every snapshot from the current game logs
  on each run, and adds a snapshot for the day after the newest match
  ([\#488](https://github.com/peteowen1/panna/issues/488)). The
  published file was a join of fits made on different game-log vintages.
  The first run after this changes every historical EPR value slightly.
- The weekly PSR job (08b) narrows `match_stats` before its incremental
  check instead of after
  ([\#492](https://github.com/peteowen1/panna/issues/492)). Dry-run peak
  13.0 GB -\> 8.5 GB of the 16 GB runner.
- 10b catches up MLS, Argentina and Brazil game logs that the
  clock-season logic skipped
  ([\#486](https://github.com/peteowen1/panna/issues/486)).
- Removed `archive/` (the retired FBref/Understat pipeline) and fixed
  CLAUDE.md drift
  ([\#485](https://github.com/peteowen1/panna/issues/485)).

## panna 0.3.119

- The predictions pipeline no longer runs out of memory on the GHA
  runner ([\#490](https://github.com/peteowen1/panna/issues/490)).
  Lineup minutes (panna#469) grew `01_match_stats.rds` to 2.49M rows x
  427 cols, and steps 02, 02b and 10b each read all of it. Step 01 now
  also writes `01_match_stats_narrow.rds` (every row, the 173 columns
  those steps use) and `01_match_stats_recent.rds` (all columns, last 3
  seasons) when `write_predictions_sidecars` is TRUE. The steps read
  those, and fall back to the full table when either file is missing or
  older than it. 10b peak: 12.2 GB -\> 9.6 GB.

## panna 0.3.118

- Game logs price shots with xG v5.2 / xGOT v3.2 (panna#465,
  [\#467](https://github.com/peteowen1/panna/issues/467)/#468). All 23
  published seasons were rebuilt and published to blog-latest on
  2026-11-15; `game-logs-rebuild.yml` builds any season list in parts,
  and `pack_publish_game_logs.R` publishes from a rebuild directory
  (`GL_PACK_DIR`, `GL_SEASONS`), filling only by-design gaps as all-NA
  columns (no PSV before 2013-14, no raw-stat SPM before 2012-13, no net
  goals in 2007-08)
  ([\#477](https://github.com/peteowen1/panna/issues/477)).
- Skills step 01 fills missing `minsPlayed` from the lineups (panna#469,
  [\#470](https://github.com/peteowen1/panna/issues/470)): older Opta
  player stats lack minutes on most rows (EPL 2014-15: 80 of 380 matches
  kept before, 380 now).
- Game-log `spm_overall` is always the raw-stat seasonal SPM from
  `cache-opta/07`, never the skills copy in 06, which rated fewer
  players ([\#476](https://github.com/peteowen1/panna/issues/476)). 07
  is a required download in both workflows.
- Game-log PSV: a match whose source gives no player a position gets NA
  PSV instead of pushing the whole league under the position-resolve
  guard ([\#478](https://github.com/peteowen1/panna/issues/478)); the
  coverage gate explains those losses only when neither file has a
  position for the match.
- Memory (panna#475): skills step 01 spills each league-season to disk
  and binds into a pre-allocated table
  ([`.spill_piece()`](https://peteowen1.github.io/panna/reference/dot-spill_piece.md),
  [`.bind_spilled()`](https://peteowen1.github.io/panna/reference/dot-bind_spilled.md);
  peak 14.6 -\> 9.0 GB on a 16 GB runner, identical output)
  ([\#480](https://github.com/peteowen1/panna/issues/480),
  [\#481](https://github.com/peteowen1/panna/issues/481)), with
  `MALLOC_MMAP_THRESHOLD_` set for the skills pipeline; step 06 reads
  `01_match_stats` once, narrowed to its ten columns (stage peak 14.8
  -\> 8.7 GB) ([\#482](https://github.com/peteowen1/panna/issues/482));
  10b resolves keeper and position groups on five columns
  ([\#472](https://github.com/peteowen1/panna/issues/472)).
- Net goals now reconciles extra-time matches to their extra-time score
  (panna#463). `opta_fixtures.parquet` stores the 90-minute score, so
  step 10b’s
  [`ng_reconcile_margin()`](https://peteowen1.github.io/panna/reference/ng_reconcile_margin.md)
  was pulling an extra-time goal’s value away from the side that scored
  it. 10b now rescores matches with period 3/4 events from the events
  ([`.ng_fixtures_extra_time()`](https://peteowen1.github.io/panna/reference/dot-ng_fixtures_extra_time.md);
  extra time in, shootout out) and logs how many it moved. Other matches
  keep their fixture score. In the local events 712 matches have an
  extra-time goal; on UCL/UEL/UECL 2025-26, 12 of 20 extra-time matches
  move, and their 90-minute event scores match the fixture on 20 of 20.
- New structural win probability model (panna#273):
  [`train_wp_structural()`](https://peteowen1.github.io/panna/reference/train_wp_structural.md)
  predicts the home team’s win chance from the scoreboard (margin, time,
  red cards, half, extra time) plus the pre-match Elo gap
  ([`add_wp_match_elo()`](https://peteowen1.github.io/panna/reference/add_wp_match_elo.md)),
  with live threat as the chance of the next goal. Who has the ball is
  not an input by default (`use_possession = FALSE`).
  [`predict_wp()`](https://peteowen1.github.io/panna/reference/predict_wp.md)
  and
  [`add_wp_vars()`](https://peteowen1.github.io/panna/reference/add_wp_vars.md)
  use it whenever they are given one, so
  [`wpa_build_ledger()`](https://peteowen1.github.io/panna/reference/wpa_build_ledger.md)
  works unchanged; `team_agnostic = TRUE` scores with the Elo gap at 0
  (the site’s team-agnostic WPA). Hold-out, seasons ending 2026, 14
  competitions, 4,203 matches: log loss 0.4841 vs 0.5031 for the
  published model, and a goal is worth 31 lost possessions instead of 6.
  Not wired into any pipeline yet; the published WP model is unchanged.
- [`train_wp_structural()`](https://peteowen1.github.io/panna/reference/train_wp_structural.md)
  now defaults to `use_possession = TRUE` (SEP, chosen 2026-11-10), and
  `team_agnostic = TRUE` zeroes the starting-XI gap `xi_diff` as well as
  the Elo gap, so the team-agnostic view carries no team strength at
  all.
- [`ng_fold_unpublished()`](https://peteowen1.github.io/panna/reference/ng_fold_unpublished.md)
  gains `value_cols`, so the WPA ledger’s columns fold the same way.
- Step 10b builds the WPA ledger when a structural WP model is supplied
  (`wp_structural_model_override` or `_path`): additive columns
  `wpa_neutral` (team-agnostic, each team sums to result - 0.5),
  `wpa_team` and `wpa_team_start` (team-value, real Elo + XI gap; NA
  where a match has no Elo), each split torp’s way into `_own` (on-ball
  acts), `_won` (balls won and shots stopped where the feed names the
  player) and `_shared` (the team share and the even start).
  [`wpa_build_ledger()`](https://peteowen1.github.io/panna/reference/wpa_build_ledger.md)
  returns `wpa_own`, `wpa_won` and `wpa_shared`. Offence/defence is not
  published: it booked every lost ball to offence and every regain to
  defence, -1.95 / +1.95 per team-match on ENG 2026-27. Pre-match Elo
  for every league comes from `data-raw/epv/wp_structural_elo.R`, shared
  with 05d. Off by default until the model is published.
  `career-panna-asof.yml` runs monthly.

## panna 0.3.117

- Keeper style (`_kadj`, panna#429): a club new to the data (promoted
  from a tier we don’t cover, or a cup side) now counts as an average
  club (style 0) and gets the in-season club shift from its matches this
  season. Before, its keepers kept the raw value all season: on
  2026-11-10 that was 24 of the game logs’ 343 teams. The published
  `keeper-style.parquet` carries these clubs with `club_style` 0, and is
  now sorted by `team_id` in about 20 row groups so the site reads a few
  KB per match page (ITG, pannadata#225 pattern). The first season in
  the data still stays raw. Keeper PSR was trained on the old values for
  these rows, so the next step 07 retrain picks it up.

## panna 0.3.116

- Step 10b applies the club-adjusted keeper columns (`_kadj`, panna#429)
  after trimming match stats to the seasons it builds, not on the full
  2.1M-row table. On the 16 GB GitHub runner the full-table pass ran out
  of memory: the daily predictions run lost its runner three times on
  2026-11-09/10, so no game logs, blog data or keeper-style published
  after 2026-11-08. The values are unchanged (the in-season club term
  reads only the same club-season, and the trim keeps whole seasons); a
  new test in `test-keeper-style.R` checks it.

## panna 0.3.115

- New
  [`wpa_build_ledger()`](https://peteowen1.github.io/panna/reference/wpa_build_ledger.md)
  (panna#273): football WPA as a net ledger. Each team’s players sum to
  its result against an even start (win +0.5, draw 0, loss -0.5), torp’s
  `wpa_neutral`. It runs the per-action change in win probability
  through the net goals engine with the goals-only rules off (shot
  chain, shot aftermath, and the xGOT strike/finish split, which is
  priced in goals), spreads the gap between the model’s opening win
  chance and 0.5 by minutes (`wpa_start`), and refuses centred WPA or
  any team that misses its target. Additive: nothing calls it yet, and
  the published `wpa_total` is unchanged. On Liverpool’s 9 EPL 2026-27
  matches it reproduces the 2026-11-09 prototype exactly (279
  player-matches). Which WP model feeds it is still Pete’s call
  (panna#273).

- [`add_wp_vars()`](https://peteowen1.github.io/panna/reference/add_wp_vars.md)
  gains `centre = TRUE`; `FALSE` keeps the raw change, whose match total
  is the result minus the opening win chance.
  [`create_wp_features()`](https://peteowen1.github.io/panna/reference/create_wp_features.md)
  now keeps `action_id` when present.

- [`.estimate_prematch_skills_batch()`](https://peteowen1.github.io/panna/reference/dot-estimate_prematch_skills_batch.md)
  gains `as_of = FALSE`
  ([\#446](https://github.com/peteowen1/panna/issues/446), panna#442).
  `as_of = TRUE` reproduces
  [`estimate_player_skills()`](https://peteowen1.github.io/panna/reference/estimate_player_skills.md)
  per date (positions, position-scaled prior centres and the returned
  population come only from matches before each date), so step 08b can
  later switch to the batch estimator; the default is unchanged and step
  07 is unaffected. `as_of = TRUE` now stops unless `decay_params`
  carries cached `position_multipliers` and `prior_centers`, since
  computing them from all of `match_stats` would use matches after each
  date; it also stops when `prior_centers` misses any estimated stat,
  which would leak the same way. Real-data check before any switch:
  `data-raw/estimated-skills/99c_compare_batch_vs_single_snapshots.R`.

- New diagnostic
  `data-raw/estimated-skills/99d_continental_league_check.R`
  ([\#419](https://github.com/peteowen1/panna/issues/419), panna#219):
  continental-match residuals per league as a check on the PSR league
  offsets. Reads only; changes no offset.

- Test: a lambda-only
  [`optimize_stat_prior()`](https://peteowen1.github.io/panna/reference/optimize_stat_prior.md)
  search recovers a planted decay
  ([\#445](https://github.com/peteowen1/panna/issues/445), panna#439).

## panna 0.3.114

Released to main 2026-11-09 via
[\#454](https://github.com/peteowen1/panna/issues/454) (shipped without
this version bump, which follows on dev).

- `skills-seasonal.yml`: the Monday schedule is gate-only. Uploading to
  predictions-cache needs a dispatch on main with `publish=true`, until
  Pete has walked the first new `06_seasonal_ratings.rds` through on
  named players.
- Regression test that an 08b smoke run never writes the full-history
  `opta_psr_weekly.parquet`
  ([\#444](https://github.com/peteowen1/panna/issues/444), panna#441;
  the fix itself is
  [\#443](https://github.com/peteowen1/panna/issues/443)).
- Keeper style is published for the site’s live PSV scorer (panna#452).
  Skills step 01c also writes `keeper-style.parquet` (+ `.csv`): per
  club-season and keeper stat, the as-of `club_style` and the in-season
  `shift`, one row per step of the shift (`after_date`). For a keeper
  row, `<stat>_kadj = raw - club_style - shift` from the row with the
  latest `after_date` before the match. Built by
  `build_keeper_style_table()` from the same `.keeper_style_parts()` /
  `.keeper_style_shift()` code as `.add_keeper_style_features()`; on
  local data (2,041,183 rows) the lookup reproduces the pipeline’s
  `_kadj` on all 141,835 keeper-stat rows of the published seasons (max
  diff 1.4e-14). New predictions step 10e registers it for blog-latest;
  pannadata passes it to R2 as `football/keeper-style.parquet`.

## panna 0.3.113

- [`optimize_stat_prior()`](https://peteowen1.github.io/panna/reference/optimize_stat_prior.md):
  a one-parameter search now uses a tolerance scaled to its interval.
  The fixed `tol = 0.01` was half the default lambda range, so a
  lambda-only search stopped after a step or two (panna#439). The prior
  search keeps 0.01; the unused quantile search tightens to 9e-5; the
  joint prior + lambda fit used by 02b is unchanged.
- 07d reads xMetrics from the same source as 07 (`XMETRICS_SOURCE`), not
  always the local tree (panna#440).
- 08b smoke runs (`psr_smoke_n`) write `opta_psr_weekly_SMOKE.parquet`
  instead of replacing the local full-history `opta_psr_weekly.parquet`,
  also in raw mode (panna#441).
- Retrained the PSR/PSV coefficients (step 07) on the fitted skill
  priors from panna#432 (02b fit on all 9,258 Big-5 players, every skill
  stat on the xMetrics-enriched table). Cross-validated error is
  unchanged (xG margin 0.9585 -\> 0.9575, goal-diff margin 2.3837 -\>
  2.3848). The outfield model now keeps 57 stats instead of 31, and
  `goals_p90` drops out of the blend and goal-diff sets.
  `PSV_RELIABILITY_GD_SCALE` is refit by 07d from 2.668 to 3.002, and
  07c rebuilds `psv_live_constants.csv` against it. Ratings move: PSR
  rank correlation with the previous coefficients is 0.92 (2,532 players
  with 15+ weighted 90s), keepers and finishers fall, creators rise.
- PSR tests: fixtures now carry every shipped coefficient stat
  (`helper-coef-cols.R`), so a retrain that drops a stat no longer
  breaks them, and two keeper-scaling tests that a retrain had turned
  into silent skips now fail instead of skipping.
- Keeper PSR scores club-adjusted distribution (panna#429): passes,
  accurate passes, long balls, throws and touches each have the as-of
  club style removed (`R/keeper_style.R`, built by skills step 01c into
  `keeper_style_asof.rds`), and the keeper coefficients are retrained on
  the `<stat>_kadj` columns. Every scoring site (02, 10b, enrich)
  applies it on the full population and fails loudly when the table is
  missing. Keeper PSR correlates less with long balls per 90 (-0.75 -\>
  -0.55) and more with shot-stopping (0.44 -\> 0.53), n = 3,411
  keeper-seasons.
- `position_role_means.csv` and `psv_match_reliability.csv` list the
  five `_kadj` stats, and `psv_live_constants.csv` is rebuilt for the
  keeper coefficients (panna#450). Published weekly PSR and game-log PSV
  do not move: both are re-centred per group.

## panna 0.3.112

- `league-walkforward.yml` gains a `horizon` input. `season` makes each
  monthly refit predict every later match in its season, one row per
  (refit `cutoff_date`, match), published as
  `predictions_walkforward_all_refits_<league>_<first>_<last>.parquet`.
  That is what a forecaster looking several weeks ahead had at each
  refit (fplverse’s 6-gameweek projections). The default `month` is
  unchanged.

## panna 0.3.111

- New one-off backfill of honest pre-match predictions for past league
  seasons:
  `data-raw/match-predictions-opta/backfill_league_walkforward.R` refits
  steps 05-06 at the start of every month on matches played before it
  and predicts that month with step 07 (`record = "backtest"`).
  `league-walkforward.yml` runs one job per season from a Predictions
  Pipeline run’s new `match-dataset` artifact, checks every match is
  predicted, and can publish
  `predictions_walkforward_<league>_<first>_<last>.parquet` plus a
  coverage CSV to pannadata `predictions-latest`. Built for fplverse’s
  ENG 2021-22 to 2024-25 backtest.
- Steps 05 and 06 skip validation scoring when a segment has no
  validation rows (metrics are NA then); a normal run is unchanged.
  `backfill_wc_walkforward.R` now copies `01_fixture_results.rds` into
  each work folder, which step 07 needs since
  [\#411](https://github.com/peteowen1/panna/issues/411).

## panna 0.3.110

- Skills step 02b’s joint search for each stat’s prior strength and
  decay rate now actually searches. It used to start the prior at the
  middle of its bounds on the raw scale, with optim’s default step
  applied to a decay rate near 0.002, and on flat stats it stopped where
  it began: production carried prior 50.05 for `npg_minus_npxg_per90`
  and `placement_added_per90`.
  [`optimize_stat_prior()`](https://peteowen1.github.io/panna/reference/optimize_stat_prior.md)
  now starts from the best point of a log grid, searches log(prior),
  scales the decay step by its own size, and allows rate-stat priors up
  to 1000. No published file changes with this release; whether to
  publish refit values is panna#432.

## panna 0.3.109

- Parked the 10-position PSR calibration from 0.3.108 (panna#216). On
  the first full weekly rebuild it put 11 keepers in the top 30 (3
  before, same date, 10+ weighted 90s), because the keeper factor rose
  to 0.741 while centre-backs fell to 0.792 and full-backs to 0.661, on
  top of keepers already carrying a larger attacking rating than
  outfield players. Steps 06 and 08b and
  `inst/extdata/psr_calibration.csv` are back to their 0.3.107 versions;
  the restored live `opta_psr_weekly.parquet` was built with that table,
  so the weekly run stays incremental. The pos10 functions in `R/psr.R`
  stay, unused, for the keeper fix that comes next.

## panna 0.3.108

- PSR position calibration now uses 10 positions (GK, CB, FB, WB, DM,
  CM, AM, WM, W, ST; left and right pooled) instead of GK/DEF/MID/FWD,
  applied to each player by his trailing 365-day minutes mix
  (`apply_psr_calibration(role_mix = , role_mix_by = )`, new `pos10`
  rows in `psr_calibration.csv`). Players with no starting minutes in
  the window get factor 1 (keepers the GK factor). Held-out W/D/L log
  loss matches the 4-bucket calibration (1.0248 vs 1.0250); the gain is
  fairness between full-backs and wing-backs, and wide midfielders and
  wingers ([\#216](https://github.com/peteowen1/panna/issues/216)).
- The calibration file is in 08b’s model fingerprint, so the next weekly
  PSR run rebuilds every snapshot; `psr-weekly-snapshot.yml`’s timeout
  rises to 240 minutes to fit it.
- `04c_rapm_decayed.R` and `03_skill_spm.R` read Opta data through
  [`opta_data_dir()`](https://peteowen1.github.io/panna/reference/opta_data_dir.md),
  so they run on a GitHub runner.

## panna 0.3.107

- [`aggregate_player_game_epv()`](https://peteowen1.github.io/panna/reference/aggregate_player_game_epv.md)
  gains `epv_shot_stopping`, the `keeper_save` share of `epv_keeping`,
  so a keeper’s shot-stopping EPV can be read apart from handling
  (`epv_keeping - epv_shot_stopping`) and distribution (`epv_passing`).
  It is a subset of `epv_keeping`, not a new bucket: `epv_keeping`,
  `epv_defending`, `epv_offensive`/`epv_defensive` and every headline
  EPV are unchanged. It is carried through
  [`build_player_game_ratings()`](https://peteowen1.github.io/panna/reference/build_player_game_ratings.md)
  and the 10b game-log export. Part 1 of
  [\#210](https://github.com/peteowen1/panna/issues/210) only; the
  GSAA-shaped save credit (part 2) changes published numbers and is not
  done here.

## panna 0.3.106

- `data-raw/estimated-skills/08b_export_psr_weekly.R` gains
  `PSR_RAW_UNCALIBRATED=1`: a full rebuild of the weekly PSR snapshots
  without the position calibration, written to
  `opta_psr_weekly_RAW_uncalibrated.parquet` and never uploaded, so the
  calibration can be refitted on the as-at ratings the site shows
  ([\#216](https://github.com/peteowen1/panna/issues/216),
  [\#417](https://github.com/peteowen1/panna/issues/417)). `99b` takes
  `PSR_WEEKLY_FILE` / `PSR_99B_OUT` to fit on it. Default behaviour is
  unchanged.
- Help pages for the versebus 1.2.0 helpers
  ([\#416](https://github.com/peteowen1/panna/issues/416)).

## panna 0.3.105

- Release uploads through
  [`vb_publish()`](https://peteowen1.github.io/panna/reference/vb_publish.md)
  no longer delete the published asset before its replacement lands
  (versebus 1.2.0, synced from torp;
  [\#414](https://github.com/peteowen1/panna/issues/414)). Each data
  file and `bus_manifest.json` goes up under a temporary `vbnew-` name,
  is confirmed on GitHub at the local size, and only then replaces the
  old copy, so a failed upload leaves the previous file for readers.
  [`vb_publish()`](https://peteowen1.github.io/panna/reference/vb_publish.md)
  also stops at once when no GitHub token is visible, and a refused
  upload fails straight away.

## panna 0.3.104

- `predictions.parquet` (and the blog’s `match_predictions.parquet`) now
  carry `home_goals_aet`, `away_goals_aet` and `shootout_winner`
  (`home`/`away`/null)
  ([\#411](https://github.com/peteowen1/panna/issues/411)).
  `home_goals`/`away_goals` stay the 90-minute score, which the model is
  evaluated on; the aet columns add extra-time goals from the events
  (own goals credited to the opponent) and equal the 90-minute score
  when there was no extra time. They are only derived for leagues that
  can have extra time (everything outside `PANNA_DOMESTIC_LEAGUES`); a
  match with no events at all gets `NA` rather than a guessed copy. On
  World Cup matches since 2014 this changes the score of 13 of 296
  matches (2014 final 1-0, 2018 Croatia-England 2-1, 2022 final 3-3 with
  a home shootout win). `derive_extra_time_scores()` /
  `add_extra_time_scores()` in `R/extra_time_scores.R`, called from step
  07.
- AFCON 2023 now builds on a GitHub Actions runner
  ([\#376](https://github.com/peteowen1/panna/issues/376)). The catalog
  lists it under two labels, “2023 Cote d’Ivoire” and “2023 Côte
  d’Ivoire”, but the released tables store only the accent-free one.
  Locally a per-season file with the accented name hid this; a runner
  downloads only the consolidated files, so the accented label matched
  nothing and step 10b skipped AFCON as “insufficient data”.
  [`load_opta_table()`](https://peteowen1.github.io/panna/reference/load_opta_table.md)
  now retries an empty season with its accents removed, and (if that is
  empty too) with the accented spellings the catalog lists, so a table
  stored under either spelling is found (an exact label the data does
  store is still tried first).
  [`list_opta_seasons()`](https://peteowen1.github.io/panna/reference/list_opta_seasons.md)
  lists the tournament once, under the accent-free label.
  `data-raw/match-predictions-opta/check_rebuild_leagues.R` (built on
  `leagues_missing_from_rebuild()` in data-raw/pipeline_utils.R)
  compares a game-logs rebuild part’s leagues with the published
  season’s, with an allow-list for leagues that may legitimately be
  absent; the workflow’s refuse step is to call it.

## panna 0.3.103

- Keeper GSAA / `xgot_faced` / `goals_conceded` now credit each conceded
  shot to the keeper on the pitch when it was taken, not the whole match
  to the keeper with most minutes. A keeper’s span runs from kick-off
  (or `sub_on_minute`) to `sub_off_minute`; a half-time change leaves
  first-half stoppage shots with the outgoing keeper. A keeper who came
  off the bench (lineup `position = "Substitute"`) is found from
  keeper-only events (types 11/41/52/53/54/59), from being a keeper in
  his other lineup rows, or from being the single substitute who came on
  at the minute the starting keeper went off; if none of these
  identifies him the match id is warned about and the shots after the
  change stay with the starter. `gsaa_minutes` is each keeper’s own
  minutes. A keeper who played but faced no shot reads 0, not missing.
  Without `time_seconds`, or where no keeper’s span covers a shot, the
  old most-minutes keeper still gets it. Not reproduced on real data.
  The issue ([\#351](https://github.com/peteowen1/panna/issues/351))
  reports Barcelona v Racing (2026-09-16, `7h4zres5o8hqsaici9wxjwx04`)
  as García -0.59 on 1.41 faced / 2 conceded and Szczęsny 0/0, and
  expects about 0.31 faced / 1 conceded and 1.12 faced / 1 conceded.
  Those are the issue’s numbers; a unit test with the same shot times
  and xGOT values covers the shape (issue
  [\#351](https://github.com/peteowen1/panna/issues/351)).

- Step 10b’s role8 EPV fallback to start_label now also writes a GitHub
  Actions `::warning::`, so a weekly run that falls back for a league is
  visible rather than green and silent.

- [`ng_spread_pools()`](https://peteowen1.github.io/panna/reference/ng_spread_pools.md)
  no longer reads a broken lineup as a mass sending-off. Some lineups
  give every player who was never subbed off one half’s minutes (46) and
  every substitute 1 minute; the red-card rule (R031) then ended all
  their stints at minute 46, left the late pools with nobody to go to,
  and
  [`ng_player_game()`](https://peteowen1.github.io/panna/reference/ng_player_game.md)
  aborted for the whole league-season. Four or more early exits in one
  team-match now count as bad minutes, and nobody in it is treated as
  sent off. This dropped net goals for all of La Liga, MLS and Argentina
  in the 2025-26 game-log rebuild (one such match each; 27 of 252,305
  matches in `opta_lineups.parquet`).

- [`player_psr()`](https://peteowen1.github.io/panna/reference/player_psr.md)
  now ranks only players with at least `MIN_90S_PSR_LEADERBOARD` (15)
  weighted nineties, through
  [`psr_leaderboard_eligible()`](https://peteowen1.github.io/panna/reference/psr_leaderboard_eligible.md),
  with a new `min_90s` argument (0 turns it off). A name lookup
  (`player =`) is exempt. On the latest weekly snapshot 21 of the top 50
  had fewer than 15 nineties. The skills-pipeline “Top 20 by PSR”
  console prints (steps 07 and 08b) use the same floor. The weekly
  parquet still carries every player
  ([\#215](https://github.com/peteowen1/panna/issues/215)).

- Season-coverage gate for cross-season PSR displays:
  [`psr_season_coverage()`](https://peteowen1.github.io/panna/reference/psr_season_coverage.md)
  counts matches with player stats per season,
  [`psr_season_covered()`](https://peteowen1.github.io/panna/reference/psr_season_covered.md)
  flags seasons under `MIN_MATCHES_PSR_SEASON` (4,000), and
  `psr_leaderboard_eligible(season_coverage = )` applies both bars. The
  latest season always passes (it may be in progress). Measured on the
  raw feed: matches with player stats are 822 in 2014 and 2,663 in 2015,
  against 5,456+ from 2016. The sparsity is Opta box-score coverage, not
  a pipeline filter: lineup rows exist for all 6,183 matches of 2014
  ([\#221](https://github.com/peteowen1/panna/issues/221)).

## panna 0.3.102

- [`estimate_player_skills()`](https://peteowen1.github.io/panna/reference/estimate_player_skills.md)
  peaks lower: skills step 02 on the 16 GB runner falls from 13.3 GB to
  10.7 GB (clean branch run 38935197894, 106,206 player-seasons). Three
  in-call causes, each about 3 GB: the row copy before the `target_date`
  filter (now column views by row position), the minutes weights rebuilt
  once per stat (now built once, with a
  [`gc()`](https://rdrr.io/r/base/gc.html) every 25 stats), and 142
  update joins with [`get()`](https://rdrr.io/r/base/get.html) in `j` at
  result assembly (now [`match()`](https://rdrr.io/r/base/match.html) +
  `set()`). Output identical to the old function in 8 local cases
  ([\#348](https://github.com/peteowen1/panna/issues/348)).
- Skills step 09b refuses to publish when any snapshot date has under
  90% of its published rows, not only when a date is missing
  (`.snapshot_shrink_problems()`,
  [\#346](https://github.com/peteowen1/panna/issues/346)).
- [`calculate_spm_value()`](https://peteowen1.github.io/panna/reference/calculate_spm_value.md)
  and
  [`player_skill_profile()`](https://peteowen1.github.io/panna/reference/player_skill_profile.md)
  no longer deep-copy `match_stats`
  ([\#347](https://github.com/peteowen1/panna/issues/347)).

## panna 0.3.101

- Skills step 08 writes its parquets without
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html), which
  deep-copied the 6.6 GB, 422-column match_stats. The new internal
  [`.as_df_no_copy()`](https://peteowen1.github.io/panna/reference/dot-as_df_no_copy.md)
  views the same columns, so the files are byte-identical. Step 08’s
  peak on the 16 GB runner falls from 14.4 GB (main run 38860800656) to
  8.0 GB (branch run
  38866981903. ([\#344](https://github.com/peteowen1/panna/issues/344)).

## panna 0.3.100

- The skills export’s pre-publish check reads only the row count,
  `season_end_year` and `league` from the published copy
  (`read_published_asset(columns =)`). Reading all 422 columns of the
  published `opta_match_stats.parquet` (6.6 GB in R) OOM-killed step 08
  on the first 0.3.99 run on main (38836860556), after skills step 02
  had passed, so `opta_skills.parquet` stayed at 2026-09-13
  ([\#342](https://github.com/peteowen1/panna/issues/342)).

## panna 0.3.99

### Weekly PSR job fits the 16 GB runner again ([\#339](https://github.com/peteowen1/panna/issues/339), [\#340](https://github.com/peteowen1/panna/issues/340))

`psr-weekly-snapshot.yml` had been OOM-killed (exit 143) on every run
since 2026-10-14, and its skills rebuild had never finished on GHA, so
`opta_skills.parquet` on opta-latest stayed at 2026-09-13.

- `.role8_prepare()` / `.role8_asof()` no longer deep-copy the 2.1M-row,
  400+-column match_stats to read 5 columns (~4.9 GB of RSS).
- 08b reads the existing weekly parquet as an Arrow Table and converts
  only the reused rows; the incremental path reuses 7,966,842 rows and
  recomputes 5 dates instead of 239.
- [`aggregate_skills_for_spm()`](https://peteowen1.github.io/panna/reference/aggregate_skills_for_spm.md)
  aliases the caller’s columns instead of `copy()`, and skills step 02
  narrows match_stats 422 -\> 183 columns before the season loop. Output
  [`identical()`](https://rdrr.io/r/base/identical.html) to before.
- RSS checkpoints through 08b’s incremental check and after each season
  of
  [`aggregate_skills_for_spm()`](https://peteowen1.github.io/panna/reference/aggregate_skills_for_spm.md).
  Step 02 now peaks at 13.3 GB, which leaves ~2.7 GB headroom.

### Pipeline safety

- Each skills-pipeline step runs in its own R process; on GHA the skills
  rebuild reads per-match xMetrics from opta-latest
  (`XMETRICS_SOURCE=remote`).
- `09b_career_panna_asof.R` refuses to publish
  `career_panna_asof.parquet` if it would drop published snapshot dates.
- The EPR source gate never publishes an arm’s EPR to opta-latest, and
  three bugs were fixed before its first run.
- Predictions steps 01-08 honour a pre-set `cache_dir`.

## panna 0.3.98

- [`load_opta_fixtures()`](https://peteowen1.github.io/panna/reference/load_opta_fixtures.md)
  applies its `status` filter even when `columns` leaves out
  `match_status`, and errors if the column is missing instead of
  returning every fixture. The events-coverage guard counted 83 unplayed
  A-League 2026-2027 fixtures as expected matches and aborted the
  season’s game logs (predictions run 38564255778).

## panna 0.3.97

### Publish safety and CI (review batch 5)

- A dispatched workflow publishes only from `main` or `dev` (R026). From
  any other branch it builds but uploads nothing, and the run summary
  says so. Scheduled and `repository_dispatch` runs use `main` and
  publish as before.
- CI now runs the full test suite from the source tree in a
  `source-tests` job (R025). R CMD check builds the package without
  `data-raw/` and `.github/`, so the tests guarding publishing and
  pipeline scripts had always skipped there.
- `opta-pipeline.yml` gets a concurrency group and no longer uploads
  caches from a failed run (R099).
- The skills export refuses to publish if a skill column is all NA, rows
  fall below 90% of the published file, or a published season or league
  is missing (R064).
- The PSR smoke-test guard that forces `upload_psr` off now engages
  (R065), and the weekly PSR summary checks the asset’s real upload time
  (R100).

## panna 0.3.96

### Silent zero-fills made loud (review batch 4)

Eleven places where a failed join, missing model or empty input quietly
became 0 now say so, without changing any output on healthy data. Aborts
where continuing would publish wrong numbers: EPV scoring with no
feature table or features out of line with the actions (R030, R112),
foot-history lookup under 50% (R047), net-goals adjacency join under 50%
(R093), duplicate league-offset rows (R094). Warnings or messages with
counts elsewhere: xMetrics coverage per league-season (R036/R037; warns
for the latest season, older permanent gaps are a message), leagues with
no PSR offset (R094, a message: cup competitions have none by design),
splints with no EPV/WPA stream rows (R045), `complete.cases` drops in
the SPM panel fit (R095), zero reference checks run (R038), and a
missing duel sub-model (R108, now NA expected wins and WOE instead of
WOE = wins). A real 10b run on ENG/ESP/GER/UCL 2026-27 produced no new
warnings.

## panna 0.3.95

### Expected minutes ignore lineups after `as_of` (review R032)

[`build_team_expected_minutes()`](https://peteowen1.github.io/panna/reference/build_team_expected_minutes.md)
had no upper date bound, so a lineup after `as_of` got a decay weight
above 1 (the future, in a backtest). It now keeps `match_date <= as_of`.
The World Cup squad builder (`announced_squads.R`) now defaults `as_of`
to the run date instead of the 2026-06-11 kickoff, so the in-tournament
boost sees exactly the tournament matches already played, which is how
`tournament_boost = 5` was tuned (Pete, 2026-10-12). No live effect
until the next tournament.

## panna 0.3.94

### Splints on one continuous match clock (review R009 + R051)

Opta’s clock restarts the second half at 45:00, so second-half times
overlapped first-half stoppage: in 379 of 380 EPL 2024-25 matches a
splint could hold both a half-time substitute and the player they
replaced. Player timing, period ends, shots, goal/sub/card events and
the EPV/WPA value streams now all use one continuous clock (second-half
times shift by the real first-half length; extra time by the real
second-half end). Step 01 attaches each event’s period from the raw
match events, and a match missing a period-end marker uses the period’s
last event for players, events and shots alike. Every target now uses
(start, end\] splints, so an event on a boundary belongs to the splint
it ends, counted once. Full rebuild against main: seasonal xRAPM
correlates 0.999 (RAPM 0.997), season-to-season stability unchanged
within bootstrap noise (xRAPM +0.0006, 95% interval -0.0004 to +0.0014),
total player-minutes +2.27% (first-half stoppage now counted).

## panna 0.3.93

### Game-log PSV centred on the full box-score population

10b scored PSV only on matches with event data, but PSV is centred on
the whole league-season (no `round` in the inputs). 2026-27 cup
qualifiers have box scores but no events (UECL 58 of 108 matches, UEL 47
of 68, UCL 42 of 52), so cup game-log PSV was centred on a partial slice
and read below the live scorer, whose K is built on every match. 10b now
scores each league-season once on all its box-score matches (skills
cache plus an inline top-up, always taken for the current season) and
keeps the event-covered rows. On identical inputs, starters’ mean PSV
per 90 moves UECL +0.143, UEL +0.101, UCL +0.062, ENG 0.000. Rows can
move a little week to week as a season fills in (Pete’s choice, to agree
with the season-level live K).

## panna 0.3.92

### Publish what worked, then fail the run ([\#320](https://github.com/peteowen1/panna/issues/320))

Pete’s policy (2026-10-12) for a publishing step that loses a league or
season for a real reason (not “no data”): publish the rest, but end the
run red. Game logs (10b) and xMetrics (epv step 03) now print each
failure at once and write it to a `.partial_publish_failures` marker;
the last step of `predictions-pipeline.yml` / `epv-pipeline.yml` turns
the marker into error annotations and a failed run, after the publish
(and, for predictions, after the blog build is dispatched). Skills step
06 stops at the end, after saving, when a season with xRAPM has no PSR.
Opta step 07 still stops before writing when a season errors (it
replaces the whole ratings file); its deliberate skips are now printed,
not deferred warnings. Review R073, R057, R061, R081.

## panna 0.3.91

### EPV position centring: usual starting position, per 90 minutes ([\#319](https://github.com/peteowen1/panna/issues/319))

[`adjust_epv_for_position()`](https://peteowen1.github.io/panna/reference/adjust_epv_for_position.md)
centred each game on the mean for that day’s lineup label, so
“Substitute” (27% of player-games) was a position of its own, a full-90
starter was compared with starters averaging ~80 minutes, and a 4-minute
cameo was charged a whole substitute appearance. It now uses each
player’s usual starting position (Wing Back counts as Defender) and
charges the position’s per-minute average for the minutes played. EPL
2024-25 season totals: Salah 11.59 -\> 9.52, Mbeumo 8.42 -\> 6.15,
Nwaneri 0.18 -\> 1.07 (ranks Spearman 0.953). Feeds `epv_total_adj`, so
EPR and piero move at the next game-log and EPR runs. Review R027
(decided with Pete after walking real rows).

## panna 0.3.90

### Review fixes batch 3 ([\#318](https://github.com/peteowen1/panna/issues/318))

Fixes from the 2026-10-11 codebase review, each checked on real data:

- **Net goals**
  ([`ng_build_adjacency()`](https://peteowen1.github.io/panna/reference/ng_build_adjacency.md)):
  same-second events keep feed order, not `event_id` order, matching
  SPADL. On EPL 2025-26 the save came before the shot in 195 of 900
  same-second pairs; 13% of events get a different “next event”. The
  artifacts’ `INPUT_VERSION` is bumped so cached inputs rebuild. Review
  R003.
- **Net goals**
  ([`ng_spread_pools()`](https://peteowen1.github.io/panna/reference/ng_spread_pools.md)):
  a sent-off player stops receiving pool shares at his exit (Opta writes
  a red card as `sub_off_minute = 0`). EPL 2024-25: 46 such rows against
  55 red cards. Review R031.
- **Weekly PSR** (08b): every row carries a `model_fingerprint` of the
  coefficient files (all 12, incl. the goalkeeper model), position
  means, decay params, league offsets and calibration; old snapshots are
  reused only when it matches, otherwise the history is rebuilt. The
  first weekly run after this does one full rebuild. Review R016.
- **EPR weekly**: season from the season label, not the match month.
  272,671 of 2.4M game-log rows (BRA 70%, MLS 52%, ARG 38%, summer
  tournaments) had joined the neighbouring season’s opponent strength.
  [`compute_league_offsets()`](https://peteowen1.github.io/panna/reference/compute_league_offsets.md)
  and step 07’s goalkeeper path use the label too. Review
  R074/R075/R039.
- **Match predictions** (step 03): upcoming fixtures get each team’s
  form as of its last played match, with rest days to the fixture. They
  used to reuse the pre-match values of the team’s last home (or away)
  match: rest days after the October break read 3-4 instead of ~21.
  Review R069/R070.
- **Game logs** (10b): WPA labels use the own-goal-aware match-results
  helper. The local copy matched the official EPL 2024-25 score in 345
  of 380 matches (now 377). Review R071.
- **Pre-match skills batch**: a date with no data no longer shifts every
  later snapshot onto the wrong date. Review R044.
- **Model loaders**: a pannamodels integrity failure aborts instead of
  silently using a local copy; other failures are reported. Review
  R052/R091.
- **Step 07** stops when the goalkeeper fit fails but an earlier run’s
  `gk_*` coefficients would stay live (`allow_stale_gk <- TRUE` to
  override). xDuel training uses the real league names (EPL/UCL were
  silently dropped). `player_opta_*()` report NA, not 0, for a stat the
  data lacks. Review R063, R054, R041.

## panna 0.3.89

### Game logs: piero is called `piero` ([\#317](https://github.com/peteowen1/panna/issues/317))

The game-log export renamed piero to `panna` and the raw EPV
attack/defence split to `offense`/`defense`, the names of the
decayed-xRAPM rating. It now ships `piero`, `epv_offensive`,
`epv_defensive` and `piero_percentile`. A partial-league rebuild renames
an older file’s columns before merging. The blog reads both names during
the switch (inthegame-blog#886).

## panna 0.3.88

### Game-log piero recomputed after the PSV calibration ([\#316](https://github.com/peteowen1/panna/issues/316))

10b published each game’s `panna` (piero) and `piero_value_p90` from the
raw PSV, before the position calibration (keepers x0.529) and league
offsets it applies to `psv`. Keepers’ uncalibrated PSV went straight
into piero: in 2024-25 their mean per-game value was +0.0024 published
vs -0.0133 from the final PSV, and 6 keepers were in the top 50 season
totals (Schmeichel 5th) vs 0 once recomputed. Both columns, and the
season percentile built on them, now come from the final `psv`; 10b logs
the keepers’ share of the top 20. Takes effect on the next full game-log
rebuild (a partial-league rebuild keeps the old values for leagues it
skips). Review R019.

## panna 0.3.87

### SPM primary position: the position a player starts in, not “Substitute” ([\#315](https://github.com/peteowen1/panna/issues/315))

[`aggregate_opta_stats()`](https://peteowen1.github.io/panna/reference/aggregate_opta_stats.md)
and the S6 panel took each player’s most common lineup `position`, and
every bench row reads “Substitute”. In 2024-25 that made “Substitute”
the primary position of 53% of EPL and 57% of La Liga players, so they
got no position dummy, and half the keepers who started in goal (21 of
42 EPL, 22 of 44 La Liga) were not flagged `is_gk`. Both now use
[`.spm_primary_position()`](https://peteowen1.github.io/panna/reference/dot-spm_primary_position.md):
the most common position over games the player started. Wing Back now
sets `is_df`. A refit with this change (steps 5-7, nothing published)
moves seasonal SPM very little (correlation 0.999 with production;
next-season RAPM correlation 0.4355 -\> 0.4363), so this is a
correctness fix rather than an accuracy gain. The S6 panel
(`spm_panel.rds`) picks it up when it is next rebuilt with
`04c_build_spm_panel.R`. Review R010.

## panna 0.3.86

### Missing PSV is NA, not 0 ([\#314](https://github.com/peteowen1/panna/issues/314))

[`build_player_game_ratings()`](https://peteowen1.github.io/panna/reference/build_player_game_ratings.md)
filled every missing number with 0, so a player-game with no PSV row
shipped `psv`/`osv`/`dsv` as exact zeros and `piero_value` as its EPV
half alone. In 2022-26 that was every cameo of 1-9 minutes, 62,030 rows
in all leagues: PSV is only scored from 10 minutes up, and 10b’s league
offset turned most of those zeros into small non-zero values (only
ESP/GER, offset ~0, showed as exact zeros). PSV, WPA and `piero_value`
now stay NA when missing, `has_psv` / `has_wpa` are per row, and 10b
logs the share of played player-games without PSV.
[`aggregate_season_ratings()`](https://peteowen1.github.io/panna/reference/aggregate_season_ratings.md)
keeps an all-missing season NA and divides each per-90 rate by the
minutes where that metric is present; the game-log season percentile is
NA for players with no piero at all. Review R007. Cameos still get no
PSV by design (the 10-minute floor in skills step 01); they now show as
NA.

## panna 0.3.85

### Player stats are keyed on player_id, not the abbreviated name ([\#313](https://github.com/peteowen1/panna/issues/313))

`player_opta_*()` and
[`compare_players()`](https://peteowen1.github.io/panna/reference/compare_players.md)
grouped rows by `player_name`. Opta abbreviates names, so different
players who share one (A. Onana, B. Johnson in ENG 2024-25) were summed
into a single row. They now group by `player_id`, showing the most
frequent name per id, and return a `player_id` column. A name search
finds the matching ids and then keeps every row of those ids, so a
player seen under two spellings is not cut short. Rows with no name or
id are dropped with a message rather than pooled into one “NA” player.
`matches` now counts appearances with minutes played, so unused
substitutes no longer count, which raises keepers’ `clean_sheet_pct`.
Review R008, R040, R042.

## panna 0.3.84

### UEFA cups: January league-phase matches are no longer treated as qualifiers ([\#312](https://github.com/peteowen1/panna/issues/312))

Three places dropped every UCL/UEL/UECL match before September as a
qualifying round, which also dropped January’s league-phase matchdays
(144 UCL+UEL matches in the current fixture cache): the league offsets,
the blog standings (frozen at matchday 6), and the knockout simulator’s
team pool. All three now keep September to January and drop February to
August. Review R121.

## panna 0.3.83

### WPA credit and pipeline early exits ([\#310](https://github.com/peteowen1/panna/issues/310))

- WPA credit (review R011, R012):
  [`create_wp_features()`](https://peteowen1.github.io/panna/reference/create_wp_features.md)
  now keeps `receiver_team_id`, so the cross-team sign flip in
  [`assign_wpa_credit()`](https://peteowen1.github.io/panna/reference/assign_wpa_credit.md)
  actually runs (a keeper who saves is credited, not charged), and it
  aborts if the column is missing. Goals, own goals included, and the
  last action of each period keep 100% for the actor; the opposing
  kick-off taker no longer receives half of a goal.
- A top-level [`return()`](https://rdrr.io/r/base/function.html) in a
  sourced pipeline script does not stop it (review R060, R068, R076).
  The cache-hit checks that relied on it never worked and are removed;
  real early exits now stop via a one-shot block; step 02b’s “train
  without skill features” fallback is reported live and on GHA. A test
  fails on any new top-level
  [`return()`](https://rdrr.io/r/base/function.html) under data-raw/.

## panna 0.3.82

### Skills: position-specific priors for every stat; no future as-of dates ([\#309](https://github.com/peteowen1/panna/issues/309))

Step 02b cached position multipliers for 52 of 88 skill stats, so the
other 36 (keeper stats, xG, GSAA, duel WOE) shrank low-minute players
toward the all-player mean: a back-up keeper’s saves toward 0.15 per 90
rather than the keeper mean 1.76. 02b now caches multipliers for every
detected stat after joining xMetrics, and readers never fill a gap from
their own slice
([`.resolve_position_multipliers()`](https://peteowen1.github.io/panna/reference/dot-resolve_position_multipliers.md)).
The season in progress is no longer estimated as of 30 June of its end
year (a future date that decayed every weight about x0.41); the as-of
date is capped at the day after the last match. Review R015, R004.
Published skills and PSR change on the next skills retrain (02b, 02-07).

## panna 0.3.81

### Match-prediction training rows use as-at player ratings ([\#308](https://github.com/peteowen1/panna/issues/308))

Step 02 gave every played match its players’ end-of-season EPR, PSR and
SPM, which already contain the match being predicted, so the goals and
outcome models trained on ratings that knew the result (Chelsea 0-2 Man
City, 18 Aug 2024, was fed June 2025 EPR: team sum 0.451 instead of
0.431). Played lineups now carry the latest weekly EPR/PSR snapshot
strictly before the match and the previous season’s SPM, which
[`aggregate_lineup_ratings()`](https://peteowen1.github.io/panna/reference/aggregate_lineup_ratings.md)
prefers over the season lookup (`asof_*` columns). Expect the held-out
metrics to drop on the next retrain: the leak was flattering them.
Review R005/R017
([\#297](https://github.com/peteowen1/panna/issues/297)).

## panna 0.3.80

### Step 01 cleans the goal events: phantom 0:00 copies dropped, own goals credited correctly ([\#294](https://github.com/peteowen1/panna/issues/294))

The goal rows in `opta_events.parquet` that step 01 counts for match
scores, and step 03 turns into the splint score state, had three
defects. Older feeds repeat every goal at 0:00 (303,685 of 958,439 rows;
about every RAPM-league match 2014-2017), own goals carry the conceding
team, and some older rows carry the wrong team.
[`.clean_goal_events()`](https://peteowen1.github.io/panna/reference/dot-clean_goal_events.md)
drops the copies and takes each goal’s team from its matched goal shot,
flipped on Opta’s own-goal qualifier. Matches whose score disagrees with
`opta_fixtures` fell from 26.52% to 0.82% in step 01’s leagues; step 01
now stops above 5%. Found by the 2026-10-11 codebase review (R022).
RAPM-family ratings change on the next pipeline run, most for 2014-2018.

## panna 0.3.79

### Four review fixes: coverage gate, keeper GSAA, shootout export, 04b resume ([\#292](https://github.com/peteowen1/panna/issues/292))

- The events-coverage gate before step 10b’s publish now checks the
  remote events a GHA runner actually uses; before, every league counted
  as “not local yet” and the gate could never abort (R006).
- Keeper GSAA is NA, not minus goals conceded, in matches whose
  on-target shots lack goalmouth coordinates, and shooter placement and
  `goals_minus_xgot` exclude the same matches. Per-90s, including SPM’s,
  divide by the minutes of matches that are defined (`gsaa_minutes`,
  `placement_added_minutes`, `xgot_goals`) (R013, R053).
- Step 10d exports shootouts for every league; it used to stop at the
  first league with none (R020).
- Step 04b refuses to resume an untagged pre-sign-flip window-target
  cache instead of stamping it as current (R023).

## panna 0.3.78

### Weekly PSR snapshots include current-season matches again ([\#291](https://github.com/peteowen1/panna/issues/291))

`psr-weekly-snapshot.yml` built every snapshot from a hand-uploaded
`01_match_stats.rds` whose newest match was 2026-07-03, so all published
PSR since July was decay with no new minutes (all 38,126 players fell).
The job now rebuilds match stats with skills step 01 before 8b, and 8b
refuses a match-stats table whose newest match is more than
`PSR_MAX_STATS_AGE_DAYS` (default 21) old. A `force_full_rebuild`
dispatch input regenerates the already-published weeks. Found by the
2026-10-11 codebase review (R001). \# panna 0.3.77

### Upcoming-fixture predictions no longer double each team’s lineup; live skill ratings work again ([\#290](https://github.com/peteowen1/panna/issues/290))

Step 02 of the predictions pipeline stacked `opta_lineups.parquet` and
the RAPM-cache lineups without de-duplicating them, so each team’s
latest XI appeared twice and every upcoming domestic and European
fixture got doubled team-sum features (up to 22 rated players a side).
It now keeps each player once per match and one match per team, drops
used substitutes the feed flags as starters, and warns or stops when an
XI exceeds 11 (1,134 of 6,768 teams over 11 before, 5 after). The
date-specific skill ratings for fixtures had failed on every run since
July because `01_match_stats.rds` lacks the xMetrics predictors the
skill SPM needs; step 02 now joins them as 08b does, and a fallback to
seasonal ratings is reported while the run is live. Found by the
2026-10-11 codebase review (R002, R018).

## panna 0.3.76

### The Opta RAPM/SPM pipeline fits the 16 GB runner again; daily run back on ([\#286](https://github.com/peteowen1/panna/issues/286), panna#87)

Every full `opta-pipeline.yml` run had been OOM-killed since the June
league expansion: step 07 peaked at 15.3 GB and step 05 at 15.6-15.8 GB
of 15,989 MB. Step 07 now fits each season in its own `callr` child,
seeded with `set.seed(season)` (its cv.glmnet folds were unseeded), and
fails rather than shipping a partial result when a season errors. Steps
05 and 07 read `02_opta_stats_narrow.rds`, which step 02 writes with
only the ~146 of 289 stats columns they use; the keep lists are in
`R/spm_opta.R`. A full rebuild took 2h05m with 2.2 GB headroom at the
tightest step (steps 1-2, 13.8 GB), and step 07’s output matched
production (SPM identical, RAPM/xRAPM Pearson \>= 0.9996, the old fold
noise). The `opta-scrape-complete` trigger is re-enabled, and
`upload_caches = false` no longer uploads anyway.

### EPV prediction no longer passes xgboost’s deprecated `reshape` argument ([\#285](https://github.com/peteowen1/panna/issues/285))

## panna 0.3.75

### Live-PSV constants keyed on the 8-bucket role ([\#281](https://github.com/peteowen1/panna/issues/281))

`Weekly PSR Snapshot` had failed every week since 2026-09-16.
[\#254](https://github.com/peteowen1/panna/issues/254) moved position
normalization to the 8-bucket role, so the live centering constant K is
no longer constant within a broad role, and 07c’s hard check stopped the
run (max within-group SD 0.045). `07c_build_live_psv_constants.R` now
builds, checks and shrinks K per (league, role, role8), and
`psv_live_constants.csv` gains a `role8` column. On ENG 2026 the
offensive K for broad MID splits into DM 0.201, CM 0.214, W 0.276 and AM
0.301. The blog’s live scorer must look K up by role8 before its
coefficients are regenerated from this file.

## panna 0.3.74

### xG v5.2 and xGOT v3.2: trained without direct corners ([\#277](https://github.com/peteowen1/panna/issues/277))

Published 2026-10-06 under the same asset names (`MODELS.md`). v5.1 and
v3.1 retrained without direct-from-corner shots: 332 xG rows and 159
on-target xGOT rows, flagged by Opta qualifier 263
(`xgv_13_direct_corner_flags.R`) or the corner-flag box. On the same
rows, out of fold, the wide byline’s goals per xG moved from 0.83 to
1.01 and every other zone and season was unchanged
(`xgv_14_direct_corner_report.R`). EPV keeps its labels from xG v5.1.

## panna 0.3.73

### Direct-from-corner shots score 0.02 xG ([\#277](https://github.com/peteowen1/panna/issues/277))

Opta logs a corner kick as a shot only when it threatens the goal, so xG
had learned 0.875 at the corner flag (238 goals from 272 tagged shots)
when the rate across all 1,253,311 corners taken is 0.00019.
[`add_xg_to_spadl()`](https://peteowen1.github.io/panna/reference/add_xg_to_spadl.md)
now scores these shots at `DIRECT_CORNER_XG` (0.02): any shot with Opta
qualifier 263, or a Corner-situation shot inside the corner-flag box (x
\>= 97, y \<= 4 or \>= 96).

On-target direct corners get xGOT `DIRECT_CORNER_XGOT` (0.08) in
[`add_xgot_to_spadl()`](https://peteowen1.github.io/panna/reference/add_xgot_to_spadl.md):
238 direct goals against 2,624 corners first met by a save or tip-over
from the keeper inside his six-yard box.

## panna 0.3.72

### xG v5.1 and xGOT v3.1: goals-only feeds never train

xG v5 priced 11,698 shots above 0.9 and 98.7% of them were goals. 3,229
matches in the Opta data are goals-only feeds (kick-off, the goals,
full-time), and v5 had learned to recognise their rows. A match now
trains only if its event feed has at least 200 passes
(`xgv_12_feed_passes.R`); EPV and WP were retrained on the result. v5.1
is right on average every season (out-of-fold goals per xG 0.997 to
1.004), and published 2026-09-29 under the same asset names
(`MODELS.md`).

### Season labels with an apostrophe

The per-season parquet readers quote their path for DuckDB with
`.sql_path()`, so a tournament label such as “2023 Côte d’Ivoire” no
longer breaks the query. It had cost AFCON 2022-23’s game logs their
xGOT, keeper and duel columns.

## panna 0.3.71

### Opta injury markers and “failed to block” are no longer scored as plays

Opta types 90 and 91 (an injury stoppage and the restart, always at (0,
0), naming the injured player) and 69 (“failed to block”, GER 2015-17
only) join `OPTA_NON_GAMEPLAY_TYPES`. They reached SPADL as `other`: on
ENG2 2026-27 the 143 injury markers paid the injured players +2.92 goals
and moved 259 of the 274 actions around them. 69 is dropped like the
50/50s rather than blamed, since only one feed tags it.
[`get_or_build_spadl()`](https://peteowen1.github.io/panna/reference/get_or_build_spadl.md)
rebuilds a cache that still holds an excluded type. Both choices, with
their alternatives, are in pannaverse
`docs/reference/NET-GOALS-DECISION-POINTS.md`. Game logs change at the
next rebuild.

## panna 0.3.70

### Player breakdown file sorted by a numeric player bucket

`ng_player_breakdown_<season>.parquet` is now sorted by `bucket`, a
number from
[`.ng_player_bucket()`](https://peteowen1.github.io/panna/reference/dot-ng_player_bucket.md)
(a hash of the player id with an identical JavaScript twin on the player
page), and the page filters on it. The site’s parquet reader skips row
groups only on a numeric filter, so filtering on `player_id` read all 39
row groups, one R2 request each, and timed out at 30 s.

## panna 0.3.69

### Player season totals for the EPV breakdown, and stage timers in 10b

[`.ng_breakdown_players()`](https://peteowen1.github.io/panna/reference/dot-ng_breakdown_players.md)
sums each player’s net goals breakdown over a season, across every
competition, and 10b writes it as
`ng_player_breakdown_<season>.parquet`: sorted by player in row groups
of 5,000, so the player page’s filtered read takes 0.35 s instead of
13.7 s for the per-match file (2024-25, 2.4M rows).
`data-raw/epv/net-goals/build_ng_player_breakdown.R` builds it from
per-match files already on disk; `pack_publish_game_logs.R` publishes
both and checks each player’s total and games count against the game
logs.

10b now times its stages (loading, SPADL and chains, EPV, the net goals
ledger, WPA, PSV, merge) and prints each league’s split and the run’s
totals, so the next rebuild says where its time goes.

## panna 0.3.68

### Net goals by play type for the player page

[`.ng_breakdown()`](https://peteowen1.github.io/panna/reference/dot-ng_breakdown.md)
splits every published player-match’s `net_goals` into the kinds of play
that earned or cost it (passing, carrying, shooting in four parts,
tackles, keeper work, …), plus the three steps that build the published
number: the team pool share, the share of unlisted team-mates
([`ng_fold_unpublished()`](https://peteowen1.github.io/panna/reference/ng_fold_unpublished.md))
and the anchor to the real goal difference. The parts add up to the
published value; it aborts at a 1e-9 gap, and checks the
unlisted-team-mates part against what folding handed out per team-match,
because that part is computed as a remainder. Step 10b writes
`ng_breakdown_<season>.parquet` beside the game logs and registers it
for `blog-latest`. A league whose breakdown fails keeps its game logs
and is left out of the file (also dropped from it on a subset re-run),
so its players show no chart rather than last run’s numbers; the run
ends with a warning naming it, as a GitHub Actions annotation in CI. The
football twin of torp’s `.np_breakdown()`.

## panna 0.3.67

### Pre-shot context for the next xG / xGOT models

[`.shot_context()`](https://peteowen1.github.io/panna/reference/dot-shot_context.md)
builds what was known before a shot from the Opta event stream: the
assist (pass tagged 210 in the 20 s before, with its type, length and
origin), seconds since the other team had the ball and passes since,
whether it follows another shot within 5 s, and the score.
[`.shot_foot_history()`](https://peteowen1.github.io/panna/reference/dot-shot_foot_history.md)
gives each shooter’s earlier foot shots for the weak-foot input. The
same functions build the training features and score shots: on ENG
2024-25 the scoring path equals the model’s predictions on its training
features for all 9,699 shots (max difference 0).

[`add_xg_to_spadl()`](https://peteowen1.github.io/panna/reference/add_xg_to_spadl.md)
/
[`add_xgot_to_spadl()`](https://peteowen1.github.io/panna/reference/add_xgot_to_spadl.md)
take optional `events` and `foot_history` (and
[`add_xgot_to_spadl()`](https://peteowen1.github.io/panna/reference/add_xgot_to_spadl.md)
a `season`); a model that reads context aborts without them. Models
without these inputs score exactly as before. The new models are not
published yet.

### `predict_xg()` keeps NA for models trained with it

It replaced every NA with 0. The new models learned a branch for NA (no
assist, too few earlier foot shots), so a zero fill would score an
unassisted shot as assisted from the goal line. NA is now kept when the
model’s metadata sets `na_is_missing`; older models are unchanged.

### Penalty xG by season

A model carrying `penalty_xg_by_season` (the pooled conversion of
earlier seasons, in-match penalties only: 0.7775 for 2026-27) prices
penalties from it; otherwise `PENALTY_XG`, as before.

### Game logs: a failed xMetrics join no longer ships quietly

10b reported a failed xMetrics display join with
[`warning()`](https://rdrr.io/r/base/warning.html), which R holds to the
end of a run; on 2026-09-24 that hid a season published without its 12
xGOT / GSAA / duel columns. It now reports each failure as it happens,
lists them all at the end, and refuses to upload when more than a fifth
of league-seasons failed.

## panna 0.3.66

### Net goals: every step of a shot splits the same way, gain or loss

`ng_shares(shot_keep = 0.90)`: the shooter keeps 90% of each step of a
shot – strike (xG to xGOT), finish (xGOT to the result) and aftermath –
whether it gains or loses. The old rule gave him 90% of a gain and 30%
of a loss, and the xGOT split turns a saved shot into one big gain (the
strike) and one big loss (the finish). On ENG 2024-25 that paid shooters
+612.7 goals on their shot rows, funded by their teams’ pools (-664.5),
against league finishing of -23.7 goals minus xG (9,782 shots, own goals
out). Now shooters are paid exactly 0.9 of their shot rows (-17.6). Van
Dijk’s saved header against Man City: +0.46 -\> +0.013.

The steps have their own roles (`shot_strike`, `shot_finish`,
`shot_aftermath`; `shooter` for a shot with no xGOT, own goals
included), so placement and luck against keepers read apart. Position
means, net goals a game: strikers +0.067 -\> -0.002, attacking
midfielders +0.033 -\> -0.001, defenders -0.072 -\> -0.028, keepers
unchanged at +0.032.

## panna 0.3.65

### Net goals: a shot is worth more than its xG

A shot that does not score still leaves its side a corner, a rebound or
the ball: on ENG 2024-25 the state after a non-goal shot is worth +0.038
goals to the shooters on average (8,709 shots), against a mean xG of
0.112. `ng_build_ledger(shot_aftermath = TRUE)` (the new default) prices
each shot at `xG + (1 - xG) * A`, with `A` a straight line in xG fitted
on the season’s own non-goal shots
([`.ng_shot_aftermath()`](https://peteowen1.github.io/panna/reference/dot-ng_shot_aftermath.md)),
reprices the row before the shot to match, and ends a non-goal shot at
the real value of the next state instead of 0. The shot row gains a
third step, `role = "shot_aftermath"`, beside the strike and the finish.
The chain from 0 now applies after goals only. Fewer than 50 non-goal
shots cannot fit the line: pass a season’s fit
(`attr(pay, "shot_aftermath_fit")`) or the shots stay at their xG, with
a warning.

ENG 2024-25: won aerials straight before the same player’s headed shot
go from -0.062 to -0.028 a row (828 rows); keepers from -0.036 to +0.032
a game, because a save row is no longer charged for the danger the shot
created before the keeper touched it; raw team totals land a median
0.0146 goals from goal difference (was 0.0145). With
`shot_aftermath = FALSE` the ledger is identical to 0.3.64. A/B:
`data-raw/epv/net-goals/ng_aftermath_ab.R`.

`build_net_goals_artifacts.R` now caches only its slow inputs (SPADL,
EPV, xPass, xGOT) and rebuilds the ledger from live code on every run,
so a rule change needs no cache bump.

## panna 0.3.64

### Net goals: keepers back in every pool, weighted by where the play happened

Pools are keyed by pitch zone (the pool team’s own third or not), and a
keeper’s weight outside his own third is
`ng_spread_pools(keeper_outside_weight = 0)`: he shares unnamed value
near his goal, not at the other end. `keeper_pool_blame` /
`keeper_pool_credit` return to 1. ENG 2024-25 keepers: -0.230 a game
sharing everything flat, -0.134 out of the defensive pool, -0.035
own-third only. Keepers are paid exactly 70% of goals saved against xGOT
(`ng_keeper_check.R`: slope 0.696, r 0.997), so their low average came
from the pools.

## panna 0.3.63

### Net goals: the xGOT shot split, unbroken value after shots, keepers out of the defensive pool

- **Shot chain** (`ng_build_ledger(shot_chain = TRUE)`): the row after a
  shot starts from 0 (the shot’s end) instead of the model’s restart
  value. 309 goals of \|value\| a season used to appear there booked to
  nobody; before reconciliation the ledger now lands a median 0.014
  goals from each team’s goal difference (was 0.198), and the
  reconciliation moves 0.5% of value (was 7.6%).
- **xGOT split**: a shot with xGOT is two steps. The strike (xG → xGOT,
  or → 0 off target) is the shooter’s; the finish (xGOT → goal, save or
  live rebound) is the keeper duel, with the keeper named for 70% (the
  saver, else the side’s keeper from `lineups`). Each row still books
  exactly its value.
- **Keepers sit out the defensive pool**
  (`ng_spread_pools(keeper_pool_blame = 0, keeper_pool_credit = 0)`):
  they are now named on every goal and save, so what is left in that
  pool is outfield work.
- Step 10b adds xGOT and lineups to the ledger, and skips a league’s net
  goals rather than publish them if its shots lack xGOT.
- Page generator `data-raw/epv/net-goals/build_net_goals_artifacts.R`
  (per-player play types and a walkthrough, in the page shape torp uses)
  and real-season edge-case checks `ng_scenarios.R`.

### `net_goals` published into game logs

Step 10b now joins three additive columns onto every player-match row:
`net_goals` and its two halves `ng_offensive` / `ng_defensive`. Every
existing column is untouched, and a league whose ledger cannot be built
publishes the rest rather than nothing.

Computed deliberately BEFORE the position and opponent adjustments, so
the published column carries the raw ledger. Centring breaks
conservation by construction; a rating layer that wants it calls
[`ng_adjust_for_rating()`](https://peteowen1.github.io/panna/reference/ng_adjust_for_rating.md).

xPass is added explicitly and asserted.
[`assign_epv_credit()`](https://peteowen1.github.io/panna/reference/assign_epv_credit.md)
computes it internally without leaving it on the frame, and without it
the passer/receiver difficulty split silently degrades to
actor-keeps-all instead of failing — so the block aborts if fewer than
half of passes carry one.

Verified on ENG 2024-2025: 11,427 of 11,427 player-rows matched, the two
halves sum to the total at 3.3e-15, and a team’s players sum to that
team’s own goal difference at cor 0.9834, median error 0.201 goals.

The published column is the ledger RESTRICTED to players the game-logs
frame carries (11,472 ledger rows against 11,427 published on ENG
2024-2025), so a match’s two sides cancel to about 0.1 goals rather than
the ~1e-14 the standalone ledger reaches. Second order against the 0.20
median error already in the metric, but it means `net_goals` as
published is very nearly conserving, not exactly conserving.

Three stages sat between computing the column and writing it, two of
which rebuild the frame from a fixed column set. The first attempt
logged “11427 of 11427 matched” and wrote a parquet with no net-goals
columns at all. Verify the written artifact, not the log.

The blog’s new `scripts/validate-football-epv-units.mjs` already carries
the check for this column and will pick it up on the next build —
asserted PER TEAM against that team’s own goal difference, never through
a home-minus-away fit.

## panna 0.3.61 (dev)

### The rating-layer adjustment for net goals

[`ng_adjust_for_rating()`](https://peteowen1.github.io/panna/reference/ng_adjust_for_rating.md)
position-centres per-game net goals, by position and season, returning
the same column names so it is a drop-in for
[`calculate_epr_regression()`](https://peteowen1.github.io/panna/reference/calculate_epr_regression.md).

This makes the EPR gate like-for-like, which it would not otherwise be.
Production EPR is fed `epv_offensive_adj` / `epv_defensive_adj` renamed
to the raw names (`build_epr_weekly.R:63-66`) — the position-centred
columns produced at export by `10b_export_game_logs.R`.
[`ng_player_game()`](https://peteowen1.github.io/panna/reference/ng_player_game.md)
emits raw net goals. Feeding those two to EPR unchanged would compare a
centred input against an uncentred one and credit the difference to the
ledger, which it is not.

Measured on ENG 2024-2025: the position means removed run from +0.054
for a goalkeeper to -0.042 for a defender per player-game.
Within-position spread is unchanged (defender sd 0.2852 before and
after) and no player moves relative to a positional peer — a level
shift, not a different metric. The ledger’s own totals survive as
`net_goals_raw`, `epv_offensive_raw`, `epv_defensive_raw`.

Centring lives here and not in the ledger for the reason torp records as
D4: the moment a positional mean is subtracted, a team’s players stop
summing to its goal difference. The centred total is ~0 by construction,
which is exactly why it cannot sit upstream.

## panna 0.3.60 (dev)

### Per-game net goals, and a receiver paid to the wrong team

[`ng_player_game()`](https://peteowen1.github.io/panna/reference/ng_player_game.md)
aggregates the payment ledger to one row per player-match, deliberately
matching
[`aggregate_player_game_epv()`](https://peteowen1.github.io/panna/reference/aggregate_player_game_epv.md)’s
column contract (`player_id`, `player_name`, `match_date`,
`minutes_played`, `epv_offensive`, `epv_defensive`) so
[`calculate_epr_regression()`](https://peteowen1.github.io/panna/reference/calculate_epr_regression.md)
can be pointed at either and the two gated against each other on
identical footing. It also emits one `ng_*` column per role, so a rating
layer can pick its own channels rather than inheriting a display
grouping.

The offence/defence split means something better here than in the
existing aggregator. That one buckets action types (passing offensive,
tackles defensive), which is presentational — re-bucketing changes the
split and not the total. Net goals splits by which half of the double
entry a payment sits on, so a defender who never touches the ball still
has a defensive number.

**Bug found while building it.** SPADL names a receiver on 26.4% of
actions who is on the *opposing* team — 11,905 of them on passes it
calls successful, carrying 201.7 goals of absolute value. The pass
branch paid those the teammate receiver split and booked it under the
receiver’s own team, i.e. the wrong side of the double entry, leaving
55% of player-matches holding payments under two team ids. A receiver
share now requires the receiver to be on the acting team; such a pass
falls through to the generic branch and the actor keeps it.

Effect: Salah 14.32 to 14.00 across the season, Pickford 6.46 to 6.83,
and the top 20 reorders slightly. Team totals are untouched (cor 0.9835,
median error 0.198), because the misrouted value was always booked
somewhere on the right match — just to the wrong side of it.

Whether a pass that reaches an opponent should be `result == "success"`
at all is an upstream SPADL question and is not answered here.

## panna 0.3.59 (dev)

### Net goals: a readable page, and the repeatability test

`pkgdown/assets/net-goals.html`, generated live by
`data-raw/epv/net-goals/build_net_goals_page.R`. A worked attacker and a
worked defender traced action by action with both halves of the double
entry visible, the identity check, the leaderboard, and the position and
play-type tables. Nothing is cached, so it cannot drift from the ledger
the way torp’s equivalent page did.

`data-raw/epv/net-goals/ng_repeatability.R` runs torp’s D17 arbiter:
correlate a player’s net goals per 90 between consecutive seasons and
prefer the setting that repeats. Over ENG 2022-2023 to 2024-2025, 397
players clearing 900 minutes in both seasons of a pair:

- Repeatability falls monotonically as `dacts_share` rises – 0.658 flat,
  0.583 at 0.25, **0.525 at the shipped 0.50**, 0.502 at 1.00.
- Every other lever prefers less redistribution too: lower `exec_blame`,
  lower `named_share`, lower `off_pool` all repeat better.

Recorded, not acted on. Repeatability rewards concentrating value on
high-volume players because volume repeats, and net goals is a
descriptive metric – torp shipped its own team convention against the
same measurement deliberately. The shares are unchanged pending Pete’s
call, with the cost now measured.

## panna 0.3.58 (dev)

### EPV net goals ledger (`ng_*`), a new entry point

Allocates each action’s `epv_delta` to players so that a match’s
payments sum to the scoreline. Production is untouched:
[`assign_epv_credit()`](https://peteowen1.github.io/panna/reference/assign_epv_credit.md),
[`aggregate_player_game_epv()`](https://peteowen1.github.io/panna/reference/aggregate_player_game_epv.md)
and every pipeline behave exactly as before.

Method deliberately mirrors torpverse’s net points. Under the default
`convention = "team"` each side’s players sum to that team’s own goal
difference – +2 and -2 for a 3-1 win, zero across the match – which is
the ESPN Net Points convention and what torp ships as of 1.7.0.
`"margin"` is kept for comparison, pinning the match total and letting
team totals float.

Measured on ENG 2024-2025 (514,458 actions, 377 matches, 754
team-matches): cor 0.9835 with each team’s own goal difference, slope
1.0012, median error 0.198 goals, the two sides cancelling to 1.2e-13.
No reconciliation and no forced level – the identity falls out of double
entry.

What it fixes, and why it was wrong before:

- **Shot-stopping went from -51.2 to +195.2 goals across the season.** A
  successful stop was worth **-0.0100 goals to its own team** and every
  position read negative, because the shot row charges the shooter
  `0 - xG` for missing while nobody was ever paid the xG the stop
  prevented. SPADL has no `block` type – 2,802 of 5,124 `keeper_save`
  rows (54.7%) are outfield players – so keepers and blockers are
  covered by one rule.
- **Adjacency is now computed on the full 639,507-event stream**
  ([`ng_build_adjacency()`](https://peteowen1.github.io/panna/reference/ng_build_adjacency.md)),
  before SPADL’s filter rather than after it. 12.01% of actions had the
  wrong next team; 30,038 were classified as turnovers that are not.
  Nine dropped Opta types name the player who caused the possession
  change (Ball Out alone is 82 a match) and are now visible to the
  ledger. The SPADL filter itself is unchanged, so no model input moves.
- **Team pools are spread across the eleven on the pitch, to the
  minute**
  ([`ng_spread_pools()`](https://peteowen1.github.io/panna/reference/ng_spread_pools.md)),
  with `dacts_share = 0.5` routing half the defensive pool’s credit half
  by defensive work. Positions land within 0.122 goals per 90 of each
  other against 0.221 under a flat spread.

New exports:
[`ng_build_adjacency()`](https://peteowen1.github.io/panna/reference/ng_build_adjacency.md),
[`ng_build_ledger()`](https://peteowen1.github.io/panna/reference/ng_build_ledger.md),
[`ng_check_conservation()`](https://peteowen1.github.io/panna/reference/ng_check_conservation.md),
[`ng_check_team_totals()`](https://peteowen1.github.io/panna/reference/ng_check_team_totals.md),
[`ng_shares()`](https://peteowen1.github.io/panna/reference/ng_shares.md),
[`ng_spread_pools()`](https://peteowen1.github.io/panna/reference/ng_spread_pools.md).
Regenerable analysis scripts live in `data-raw/epv/net-goals/`.

Design and measurement: `pannaverse/docs/plans/EPV-NET-GOALS.md`; rules,
build log and share sweeps:
`pannaverse/docs/plans/EPV-NET-GOALS-RULES.md`.

## panna 0.3.57 (dev)

### Agent-skills triage config (docs only)

Wires up mattpocock-skills `/triage`, issue-tracker, and domain-docs
config for this repo
(`docs/agents/{issue-tracker,triage-labels,domain}.md`), and fixes
`.gitignore` so `docs/agents/` isn’t caught by the blanket
pkgdown-output `docs/` ignore rule. No code changes.

## panna 0.3.56 (dev)

### Skill-SPM’s RAPM target is now decayed (panna#257, partial)

Skill-SPM’s predictors are decay-weighted per stat, but its target was
`04_rapm.rds` – an all-history pooled RAPM fit with zero decay. Target
and features disagreed about what “now” means, which is how a declined
player (T. Müller) could rank 2nd on the target despite a decayed signal
that had already fallen. `04c_rapm_decayed.R` applies the same decay
[`fit_career_rapm()`](https://peteowen1.github.io/panna/reference/fit_career_rapm.md)
already uses for panna’s own signal half (halflife 365d). Verified at
every stage (rank of ~25-36k, lower is better): raw target offense 2nd
-\> 6th, skill-SPM ensemble 2nd -\> 5th, final panna posterior still 1st
but now a near-tie with Kimmich rather than a clear outlier. Does not
fully resolve panna#257 – left open.

### S6 panel promoted per-season, not a single static prior (panna#258, panna#168)

`05_spm.R` deliberately collapsed the S6 panel to its latest vintage
year before scoring – every season’s xRAPM prior, 2016 as much as 2026,
got the same all-history-informed value (measured cost: 0.55/0.12
offense/defense correlation with a leak-free 2016 prior). `05_spm.R` now
scores every vintage year (no new fitting –
[`predict_spm_panel()`](https://peteowen1.github.io/panna/reference/predict_spm_panel.md)
already supports scoring any panel slice); `07_seasonal_ratings.R`’s
per-season loop picks its own vintage for the xRAPM prior (on by
default) and, opt-in via `seasonal_spm_use_s6_display`, for the
displayed seasonal SPM table SPMR/ DSPMR read directly.

Verified: seasonal defensive spread widened 2.44x overall / 2.87x on
S6-covered seasons (2019-2026), matching the ~2.26-2.52x predicted in
`docs/reviews/DEFENSIVE-METRIC-SCALES-2026-09-15.md`. DSPMR’s top 15 is
now real elite CBs/DMs at 0.07-0.09 (Rodri, Thiago Silva, Rúben Dias,
Marquinhos, J. Stones) instead of 0.01-0.02.

## panna 0.3.55 (dev)

### SPMR: decay-weighted SPM becomes a rating in its own right

`fit_spmr()` and `data-raw/estimated-skills/09d_spmr.R` produce
`career_spm.parquet` (spmr / ospmr / dspmr), filling the one empty cell
in the career / season / decayed matrix – RAPM and xRAPM both had a
decayed form, SPM did not.

The obvious objection is that xRAPM already uses SPM as its prior, so a
decayed SPM should just re-derive `panna`. Tested and falsified:
predicting held-out 2026 seasonal RAPM defence from data \<= 2025,
decayed SPM scores 0.194 against panna-as-at’s 0.179 and single-season
SPM’s 0.177, and adding it on top of panna lifts adj R-squared 0.0360
-\> 0.0617 (partial correlation +0.164 net of panna).

Halflife tuned rather than copied: walk-forward over 8 target seasons
(2019-2026), 39,684 pairs per arm, all arms scored in one pass on
identical rows. The value is unresolvable across \[0.75, 2\], but decay
belongs there at all – 8/8 seasons on every component (defence vs no
decay +0.0063, t=6.15; vs last-season-only +0.0194, t=11.49). Kept at 1;
do not re-sweep it.

Two guards the first run needed. A **coverage floor**: 18 player-seasons
with real minutes and ~0.43 touches/90 took the top five leaderboard
places at eight times the 99th percentile, and a minutes floor cannot
catch them because they clear it comfortably. And **minutes-exposure
shrinkage**: five players with 210-271 career minutes ranked above Messi
on 42,393. Exposure had to be minutes, not the decay weight, whose
bottom decile has a median of 0 and so conflates “few minutes” with
“long ago”.

### SPM’s offensive and defensive halves are now exported

`10_export_blog_data.R` took only `spm_overall` and dropped
`offense_spm`/`defense_spm`, which is why the strongest defensive rating
in the stack was invisible downstream. DSPM scores +0.439 against the
career reference where DSR manages +0.343 and shipped DSV +0.241,
against a ceiling of +0.800. Additive; sign verified empirically rather
than trusted from the comment.

### Territory-adjusted defensive features, deliberately dormant

`.add_territory_features()` divides defensive volume stats by opponent
shot volume, rescaled to a median match, writing `<col>_terr` beside the
originals. Nothing consumes them yet, so no current output changes. They
live in the shared
[`enrich_match_stats_with_xmetrics()`](https://peteowen1.github.io/panna/reference/enrich_match_stats_with_xmetrics.md)
helper so a later retrain cannot introduce train/serve skew.

### Piero takes SPMR at weight 0.20

`12_export_wc2026_blog.R` joins SPMR into the WC squads file. The World
Cup pages recompute Piero client-side, so without an `spmr` column there
they would renormalize to ~.5/.375/.125 while every other page used
.4/.3/.2/.1 – the same player reading differently on two pages.

## panna 0.3.53 (dev)

### Position normalization now keys on a finer 8-bucket role (GK/CB/FB/DM/CM/AM/W/ST)

`position_role_means.csv` was keyed on GK/DEF/MID/FWD, so
`.position_normalize_skills()` centred centre-backs on a mean pooled
with attacking full-backs, and attacking midfielders on one pooled with
holding midfielders. Everyone in the smaller sub-bucket carried a
standing offset.

Measured end to end, both arms scored in one execution on identical
rows: ST +0.0121, DM +0.0099, CB +0.0090, CM +0.0055, GK 0.0000, FB
-0.0118, W -0.0136, AM -0.0184. The CB-to-FB gap closes by 0.0208, about
45% of a centre-back PSR standard deviation.

Callers split by what they are handed. 07c/07d/10b get match stats
carrying `position` + `position_side` and resolve natively; 06/08b/02
get a skills table carrying only the broad `primary_position` and pass
`role_override`.

Roles are resolved AS AT each scoring date (`.role8_asof()`, trailing
365-day window, strictly prior matches) rather than career-wide. A
career mode is both era-inappropriate and a look-ahead: measured on the
live table it disagrees with the season-appropriate bucket on 19.16% of
player-seasons and 16.36% of minutes, median PSR error 0.0173 – about
the size of the whole fix.

The grain is detected from the artifact’s own role levels rather than
passed as a flag, and `.position_normalize_skills()` aborts below a 50%
match rate on REAL roles. `"OTHER"` is excluded from that numerator
deliberately: every artifact carries an `"OTHER"` row, so counting it
made a total collapse read as ~100% matched – which is exactly how a
live defect in `02_player_ratings_to_team.R` (role resolved after
`position_side` had been narrowed away) went unseen.

Related: a finer *calibration* table was measured and rejected – its
anchor failed, moving the best centre-back from 86th to 468th. See
pannaverse `docs/reviews/PSR-DEFENSIVE-BLINDNESS-2026-09-14.md`.

## panna 0.3.52 (dev)

### Cut uncalibrated PSV minutes 2.24% -\> 0.44% (panna#253)

10b resolved `pos_grp` per league-season, so
[`resolve_position_group()`](https://peteowen1.github.io/panna/reference/resolve_position_group.md)’s
season- and career-modal fallback tiers were capped at one league’s own
history – leaving ~2.3% of minutes scored uncalibrated (factor 1),
concentrated in 2013-2016 league-seasons with a blank `position` column.
Adds a `.pos_grp_override` parameter to
[`compute_player_psv()`](https://peteowen1.github.io/panna/reference/compute_player_psv.md)
and resolves both `is_gk` and `pos_grp` once on the full cross-league
population. Measured on the live cache: unresolved rows 3.52% -\> 0.77%,
minutes 2.24% -\> 0.44%. The override is pinned to `is_gk` inside the
function, so a row’s calibration bucket can never disagree with the
sub-model that scored it.

## panna 0.3.51 (dev)

### Give compute_player_psr() the same substitute-keeper routing as compute_player_psv() (panna#252)

[`compute_player_psr()`](https://peteowen1.github.io/panna/reference/compute_player_psr.md)
split GK/outfield via a plain `primary_position == "GK"` check and never
used
[`.detect_gk_rows()`](https://peteowen1.github.io/panna/reference/dot-detect_gk_rows.md),
so PSR (and Piero) never benefited from the substitute-keeper
majority-vote fix (panna#248). Added the same `is_gk` override pattern
as
[`compute_player_psv()`](https://peteowen1.github.io/panna/reference/compute_player_psv.md)
(panna#250), threaded through the three call sites that iterate over
slices of a larger population: `06_seasonal_skill_ratings.R` (simple
row-filter), `08b_export_ psr_weekly.R` and
`02_player_ratings_to_team.R` (both need a join, since their skills
tables come from a different-shaped estimator).

Note: getting this into already-published historical PSR data needs a
full `08b` rebuild (`PSR_FORCE_FULL_REBUILD=1`), not a plain re-run –
queued, not run in this release (~4-6h for a bug affecting a small
population).

## panna 0.3.50 (dev)

### Eliminate duplicate skill-estimation recompute in the GK sub-model (panna#251)

`07_train_psr_model.R`’s outfield (Section 6) and GK (Section 18)
training both called
[`.estimate_prematch_skills_batch()`](https://peteowen1.github.io/panna/reference/dot-estimate_prematch_skills_batch.md)
on functionally identical inputs, costing ~14-55 minutes of pure
duplicate work (~30%+ of total runtime) because Section 6’s per-date
skill chunks were deleted right after Section 7’s join, before Section
18 could reuse them. Section 18 now reconstructs the same file list from
disk instead, gated on an exact match against the dates Section 6
actually produced (not the theoretical full set) so a
partial/interrupted chunk directory falls back safely to the original
recompute rather than silently training on an incomplete population.

## panna 0.3.49 (dev)

### Fix `.detect_gk_rows()` scope-instability breaking live-PSV constants (panna#250)

`07c_build_live_psv_constants.R`’s own hard-fail check (K constant
within league+role) started failing after the coverage-gate and
GK-routing fixes:
[`.detect_gk_rows()`](https://peteowen1.github.io/panna/reference/dot-detect_gk_rows.md)’s
majority vote is computed fresh on whatever table it’s handed, so a rare
emergency keeper’s classification could disagree with itself depending
on which slice of their history a given call saw. Gave
[`compute_player_psv()`](https://peteowen1.github.io/panna/reference/compute_player_psv.md)
an `is_gk` override parameter so callers with a stable full-population
classification (like `07c`) can supply it instead of each call
recomputing on a narrow slice. Also fixed the same default change
accidentally breaking
[`compute_player_psr()`](https://peteowen1.github.io/panna/reference/compute_player_psr.md)’s
internal consistency (caught in review) and rebuilt
`position_role_means.csv`, `psv_match_reliability.csv`,
`psv_live_constants.csv`, and `PSV_RELIABILITY_GD_SCALE` (5.293 -\>
2.668).

## panna 0.3.48 (dev)

### Fix a coverage-gate regression in `.estimate_prematch_skills_batch()` (panna#249)

A memory optimization added the day before (273d5cf0) applied its
`min_weighted_90s` gate even to the full-population case, silently
dropping every player below 3 decayed weighted-90s of history from a
live retrain – 82.6% skill coverage against a required \>=95%, flat
across every season 2016-2025. Restored full-population output for both
the `keep_players = NULL` training path and the `keep_players`-provided
(currently unused) path. Retrains the GK sub-model coefficients now that
the gate is fixed; outfield coefficients came back byte-identical, as
expected.

## panna 0.3.47 (dev)

Version heading realigned to `DESCRIPTION` (0.3.47). As with the
0.3.26-0.3.31 run before it, 0.3.33-0.3.46 were `gh pr create` hook
bumps with no NEWS sections of their own – the hook bumps the patch
version at PR-creation time, so a session that opens several PRs
advances the version several times without any of them being a release.
The sections below cover the actual work.

### Position calibration reached the published PSR and PSV (panna#202/#211/#214)

The position factors existed and were correct, but two of the three
export paths never applied them, so a unit of the published rating still
meant different amounts of goal difference depending on where a player
played. Goalkeepers were the visible symptom: PSV overstates their
goal-difference impact by roughly 1/0.529 = 1.9x, which put three of
them in the published top 10 (Joan García 4th, David Raya 7th, Julien
Butez 9th on 2025-2026).

- **Seasonal PSR (`06_seasonal_skill_ratings.R`)** now calibrates after
  the league offsets. Step 08b already did; step 06’s own comment
  referenced “the same ordering rule as the seasonal path in 06” for a
  call site that did not exist. Across the 13 complete seasons in the
  cached table, keepers had taken 50-70% of the top 20 in every season
  from 2017 on against an ~8% population share. Outfield/GK spread moved
  0.432 -\> 0.149 from parity; keeper top-20 over-representation 42.5
  -\> 6.2 percentage points. Position axis only: the shipped table
  carries season factors for 2016-2025 only, so applying that axis would
  rescale history while leaving the live seasons untouched.

- **Published PSV (`10b_export_game_logs.R`)** now calibrates too, and
  does so BEFORE the league offsets – the opposite of PSR’s ordering,
  because PSV’s offsets are derived FROM PSV by step 06 (which
  calibrates first) and therefore arrive already on the calibrated
  scale. Calibrating afterwards would compute `(psv + offset) * f` and
  shrink a keeper’s league offset by 0.529.

- [`compute_player_psv()`](https://peteowen1.github.io/panna/reference/compute_player_psv.md)
  now returns **`pos_grp`**, the bucket the calibration keys on,
  resolved through the canonical
  [`resolve_position_group()`](https://peteowen1.github.io/panna/reference/resolve_position_group.md)
  and pinned to the GK router. The exported `position` column cannot be
  used for this: it is the per-match LINEUP position and reads
  “Substitute” on ~29% of rows, which collapses to a single blended
  bucket – a calibration keyed on it is a silent no-op that changes
  nothing and reports no error. `pos_grp` also now ships in
  `game_logs.parquet` alongside `position`, giving consumers a usable
  position for the first time.

#### Fixes found while wiring this

- [`resolve_position_group()`](https://peteowen1.github.io/panna/reference/resolve_position_group.md)
  errored when every row of its input was a substitute or had a blank
  position, because the filtered table left `pick()` returning NULL into
  data.table’s `j`. Nine league-seasons (Primeira_Liga 2015-2016,
  Liga_MX, A_League, Super_Lig, Championship, all 2013-2016) carry a
  blank `position` on 100% of rows, so any caller scoped to one
  league-season hit it – and inside the game-log export’s per-league
  `tryCatch`, that error would have silently dropped the entire league.
  Now returns all-NA, which
  [`apply_psv_calibration()`](https://peteowen1.github.io/panna/reference/apply_psv_calibration.md)
  treats as factor 1.

- Substitute goalkeepers (3,756 rows, 0.184%) are routed to the OUTFIELD
  model, because
  [`.detect_gk_rows()`](https://peteowen1.github.io/panna/reference/dot-detect_gk_rows.md)
  greps the row’s own `position` and sees “Substitute”. Their resolved
  position is still GK, so they would have taken the GK factor onto a
  score it was never fitted against; they are returned as NA instead.
  The underlying routing gap is left alone deliberately:
  [`.detect_gk_rows()`](https://peteowen1.github.io/panna/reference/dot-detect_gk_rows.md)
  also selects the GK training set in `07_train_psr_model.R`, so
  changing it at serve time only would create a train/serve skew. That
  fix needs a coordinated step-07 retrain.

About 2.3% of minutes ship uncalibrated (players whose every appearance
in a league-season was a substitute, plus the blank-position seasons
above). The export logs that count per season rather than passing it off
as zero.

### career_panna.parquet’s defense rating shipped inverted for ~4 days (panna#F1)

The 2026-09-04 sign-convention flip (`795feeb1`) removed the
defense-sign negation at every export site that reads
`career_panna.parquet`, on the assumption the release file already
stored `panna_defense` as positive=good. It didn’t — the asset was 7
weeks stale — so every consumer that stopped flipping inherited the OLD
convention and published elite defenders (Rodri, Saliba, Gabriel
Magalhães) as the worst in the game. Confirmed live:
`build-blog-data.yml` went green 2026-09-07 (an unrelated CI-guard fix
landed without the required republish happening first), so the inverted
data reached the public blog for about 4 days before this fix.

Fixed by running the skills-pipeline refit end-to-end for the first time
(after 5 prior memory-death attempts, root-caused and fixed via
`09b_career_panna_asof.R`’s `stream_dir` mode), regenerating and
republishing `career_panna.parquet`, and adding a `sign_convention`
guard column +
[`.assert_career_panna_sign_convention()`](https://peteowen1.github.io/panna/reference/dot-assert_career_panna_sign_convention.md)
(mirrors the existing `TEAM_STRENGTH_SIGN_CONVENTION` pattern) to every
real consumer so a stale-vintage file aborts loudly instead of silently
shipping inverted again. `career_panna_asof.parquet` (the
predictions-pipeline’s point-in-time model feature) is still on the old
vintage — flagged as a follow-up.

### Fix test-xgot-model.R:172 fixture (panna#148) — test bug, not a code bug

CI had been red on this test for 8+ days. Own-goal detection
(`xgot_model.R`) already correctly prefers the `is_own_goal` qualifier
over the positional heuristic — the actual failure was an unrelated test
fixture missing a `body_part` column, tripped by a later, unrelated
warning (the 2026-09-03 header/footedness train-serve-skew fix). Fixed
the fixture.

### Domestic Tiento squads join on team_id, not club name (panna#193 follow-up)

The first live run of step 12d (2026-08-23) refused to publish, and it
was right to. Two clubs came back with **zero** players and the
min-squad guard stopped the export. Both symptoms traced to one cause:
the squad join was keyed on club NAME, and Opta reuses names freely
across competitions and countries.

It was wrong in both directions at once.

*Too much.* `Liverpool` matches three Opta clubs – Liverpool FC,
Liverpool FC Women (WSL) and Liverpool FC Montevideo. Inside the
1095-day window that built a **168-player** squad against a real 69,
roughly a quarter of it the women’s team. `Arsenal` was 155 against 73
(Arsenal WFC + Arsenal de Sarandi) and `Everton` 155 against 63. Since
Tiento is a minutes-weighted mean of player ratings, this dragged
exactly the biggest clubs on the site toward whatever the other clubs
were worth. 59 club names in `opta_lineups.parquet` map to more than one
`team_id`, covering 5.4% of all lineup rows.

*Too little.* Fixtures spell clubs `Le Mans FC` and `SV 07 Elversberg`
where lineups say `Le Mans` and `Elversberg`, so those two squads
resolved to nothing. These were the visible failure.

Fixed by carrying `team_id` from `01_fixture_results.rds` (step 01
already backfills it, its section 6b) through `.classify_team_leagues()`
and keying the `opta_lineups` slice on it. The name to filter on is now
taken from the lineups slice itself, since
[`build_team_expected_minutes()`](https://peteowen1.github.io/panna/reference/build_team_expected_minutes.md)
matches on `team_name` internally and the two sources spell clubs
differently. A team with no usable id still falls back to the name join,
but says so in the log rather than merging silently.

Worth recording how the guard behaved, because it shaped the fix: the
min-squad floor caught the two empty squads and was structurally blind
to the merged ones, which are far more damaging. A merged squad has MORE
players and reads as healthier than a correct one, so no size threshold
can catch it. The new guard is structural instead – one row of the
export is one club, so its lineup slice must contain exactly one
`team_id` – and cannot be fooled by a merge that happens to look
plausible.

Two rounds of review found the fallback path itself had a residual gap:
a `team_id` present on the fixture side but absent from
`opta_lineups.parquet` (a scrape-lag case `01_fixture_results.R` already
calls “the silent split-identity risk”) was falling back to a plain name
join – which could silently match a *different* real club sharing that
name, since only one id is present in that slice and the multi-id
structural guard can’t see a single-id wrong match. Fixed by treating an
unresolved (but present) id as “no lineups for this club” rather than
attempting a name match, so it hits the min-squad guard instead of
publishing quietly. A second gap – `.pick_one()` silently discarding a
team_id split within a single league, with no log line – is now reported
before it’s collapsed.

Four regression tests cover the merge, the spelling mismatch, the
name-fallback path, and the unresolved-id case; all four were confirmed
to fail with the fix reverted.

Version heading realigned to `DESCRIPTION` (0.3.32); the intervening
bumps came from the PR hook without their own NEWS sections.

### Tiento for every domestic + cup club, not just the World Cup 48 (panna#193)

New step `12d_export_domestic_team_strength.R` publishes
`team_strength.parquet` (one row per team:
`panna, offense, defense, epr, psr, elo, tiento, rank_tiento, squad_n, n_rated, elo_seeded, seed_method, is_domestic_league, build_id`)
for every club in the current fixture window – domestic-league clubs and
cup-only clubs from leagues panna doesn’t scrape (e.g. Champions League
opponents, ~253 teams at spec time). Squad aggregation mirrors
`12_export_wc2026_blog.R` section 5 exactly
(`build_team_expected_minutes(international_only = FALSE)`, same
minutes-weighted formula, same rating sources), and Tiento reuses the
existing weights (`panna .40 / epr .20 / elo .30 / psr .10`) unmodified,
z-scored across the GLOBAL pool per `DOMESTIC-TIENTO-2026-08-21.md`. A
dual-labelled team (domestic league + a continental cup this season, ~19
of them) is pinned to its domestic league.

Elo is the one genuinely new piece: a team freshly promoted from a
division panna doesn’t scrape (currently Le Mans FC from Ligue 2, SV 07
Elversberg from 2. Bundesliga – confirmed against the live
`predictions-latest` release, which shows exactly these two and no
others with NA Elo in the current fixture window) has no tracked history
at all, and `03_team_rolling_features.R` deliberately surfaces that as
NA rather than falling back to `ELO_INITIAL = 1500`. This step seeds
such a team at the mean final Elo of the teams relegated from that
league the previous season – measured near-unbiased (mean error +15, MAE
69, sd 89 across 57 clean league-seasons) versus the league mean (179
MAE) or ELO_INITIAL=1500 (97 MAE), so no correction term. Falls back to
the league mean (and says so in the log) when no relegated cohort is
identifiable – a league’s first tracked season, or a cup-only team (a
cup has no relegation concept). `elo_seeded` marks every seeded team;
`seed_method` records which rule fired. Non-fatal in the pipeline
(`run_pred_step_optional`, step 12d) – a failure here must never hold
back predictions-latest or blog-latest, same reasoning as step 12.

### A missing events table no longer discards an entire season’s matches (panna#166)

`01_build_fixture_results.R` loaded `events` before `fixtures` in its
per- `(league, season)` loop, and the whole block is wrapped in a
`tryCatch` that only [`message()`](https://rdrr.io/r/base/message.html)s
on error. When the derived `opta_events.parquet` table is missing for
one season,
[`load_opta_events()`](https://peteowen1.github.io/panna/reference/load_opta_events.md)
threw before
[`load_opta_fixtures()`](https://peteowen1.github.io/panna/reference/load_opta_fixtures.md)
was ever reached, and the outer handler silently dropped every match for
that season — on every run.

Confirmed live for AFCON “2021 Cameroon”: 52 fixtures and 2,320 lineup
rows in the Opta data, 86,748 raw events in `events_AFCON.parquet`, but
0 rows in the derived `opta_events.parquet` (the raw events were never
derived into the smaller table — a pannadata-side gap, not a scrape
failure or a label mismatch). Every one of those 52 matches vanished
from the results dataset each time the predictions pipeline ran.

`events` is a fallback — the code’s own comments call
`opta_fixtures.parquet` the primary source for scores, used only when
fixtures has no score for a match. So a `vb_error_absent` from
[`load_opta_events()`](https://peteowen1.github.io/panna/reference/load_opta_events.md)
(a genuinely missing table) is now caught locally and treated as zero
events rather than as a fatal error for the season: fixtures-backed
scores still resolve normally, and only matches with no score from
*either* source still get dropped (as before, with the existing
warning). A real load failure (any other error class) still aborts the
season, as before. \## SPM coefficients now wired into the routine
pipeline run (panna#173)

[`export_spm_coefficients_csv()`](https://peteowen1.github.io/panna/reference/export_spm_coefficients_csv.md)
and its `05b_export_spm_coefficients.R` caller
(`inst/extdata/spm{,_osr,_dsr}_coefficients.csv`, same
`{stat_name, beta, sd}` shape as `blend_{psr,osr,dsr}_coefficients.csv`)
already existed but were never called from `run_pipeline_opta.R` — a
completely standalone script nothing invoked. Added
`step_05b_export_spm_coefficients` as a fractional step
(`start_step <= 5.5`), same idiom as the skills pipeline’s
`step_08b_export_psr_weekly`, running right after step 5 (SPM) since it
only reads `cache-opta/05_spm.rds`, no refit. Not registered in a
`publish_files` accumulator — neither is the PSR/OSR/DSR equivalent;
these are committed package data under `inst/extdata`, not
GitHub-Release-published pipeline output. `check_step()` in the driver
was refactored from a `(step_num, step_name)` pair that happened to
double as the `step_results` index to a single index argument, reading
the true step number/name back off the stored result — inserting the
fractional step had made those two values diverge for every step after
it, which is exactly the kind of position-based mismatch that stays
silent until a failure message prints the wrong number.

## panna 0.3.26

### The match dataset is no longer invisible from outside a pipeline run

`04_match_dataset.rds` is built on the runner and thrown away. Nothing
uploads it, so “what did the model actually see for this fixture?” has
been unanswerable without a full local run — and step 02 loads a 5.9GB
cache, so that is not a casual thing to do. Two investigations stalled
on this in the same week, both saying so in as many words:
[\#190](https://github.com/peteowen1/panna/issues/190)
(“`04_match_dataset.rds` is a build artifact and is not available
outside a pipeline run”) and
[\#192](https://github.com/peteowen1/panna/issues/192) (“the published
`predictions.parquet` does not \[carry actuals\], which is why this
issue stops at the symptom”).

New opt-in step **4b** writes `match_features.parquet` and registers it
for `predictions-latest`: the identity columns, the team-strength
features, and the actual goals, per fixture.

- **The strength subset is defined by the same regex
  `07_predict_fixtures.R` uses** for its degraded-features guard,
  deliberately duplicated rather than reinvented. A diagnostic
  describing a different column set than the guard inspects would send
  the next investigation somewhere the guard never looks.

- **It aborts if that regex matches nothing**, rather than writing a
  valid empty parquet and reporting SUCCESS — the “looks like it worked”
  shape this pipeline has been bitten by repeatedly.

- Not the whole match dataset. Measured on the first published build,
  that is 223 columns × 58,780 rows; the export carries 15 identity + 94
  strength columns at ~37MB. My pre-build estimate of “~40 strength
  columns, a few MB” was wrong by roughly five times — the file is
  legitimately that size, and compression barely moves it (snappy 46.1MB
  → zstd 43.5MB), so the columns are real data rather than bloat.

- **Derived `*_diff` columns are dropped — but only the ones proved
  recomputable.** The first attempt dropped all 14 on the strength of
  checking one (`elo_diff == home_elo - away_elo`, 100% of 58,780 rows)
  and generalising. Review caught that the generalisation was false:
  `rest_diff` is `home_days_since_last - away_days_since_last`, and
  neither operand matches the keep patterns, so dropping it destroyed
  the only record of rest in the export — silently, which is the failure
  shape this file exists to help investigate.

  The step now *proves* derivability per column: for each candidate it
  looks for a surviving `(home_X, away_X)` pair whose difference
  reproduces it on real rows, and keeps anything that fails to match. No
  hand-maintained base-name map (`panna_diff` → `sum_panna` is not
  mechanical), and it cannot rot — a differential added upstream is
  proved or kept, never silently lost. Against the published build: 13
  proved and dropped, `rest_diff` kept.

- **The step is non-fatal**, and the first version of it was not — a
  review finding. It sits between steps 5 and 6, so a fatal wrapper
  there sets `pipeline_failed` before steps 6, 7, 9, 10, 10b/c/d, 11–12c
  and 13, and nothing publishes at all. Position is what makes fatal
  expensive, not publish-safety. The likely trigger would have been this
  step’s own abort-on-empty-regex guard, fired by a feature rename
  upstream: a correct guard taking the release down with it is the
  2026-08-13 outage exactly, so reintroducing it the same day it was
  fixed would have been careless.

## panna 0.3.25 (dev)

### versebus: four silent-failure defects ported from bouncer’s review (panna#187)

`R/versebus.R` was byte-identical to bouncer’s pre-fix copy, so four
defects found in a bouncer code review were live here at the same line
numbers. All four turn a transient failure into a silently-accepted
“everything is fine”:

- **[`vb_read_manifest()`](https://peteowen1.github.io/panna/reference/vb_read_manifest.md)’s
  retry-once branch classified every error as “confirmed absent”**
  instead of reusing
  [`vb_classify_error()`](https://peteowen1.github.io/panna/reference/vb_classify_error.md)
  like the first attempt does. A network blip on the retry looked
  identical to the manifest genuinely having been deleted, fell through
  to legacy mode, and **disabled sha256 verification for every download
  on that tag for the rest of the session** behind a one-time warning
  nobody would connect to the cause.
- **[`vb_download()`](https://peteowen1.github.io/panna/reference/vb_download.md)’s
  `verify_by_size()` swallowed a failed asset listing silently.** It now
  warns, naming the file and saying it was accepted *without*
  verification. It deliberately still accepts it: this function is the
  sha-mismatch path’s graceful degradation, and a stale manifest entry
  is far more common than real corruption, so aborting on a transient
  API blip would brick the asset until someone republished the manifest
  – the exact outcome that caller exists to prevent. bouncer shipped the
  aborting version, its CI caught it, and it was reverted
  (`bouncerverse/bouncer@5edd3ac`, 2026-08-16) for this reason. Only the
  silence was a defect.
- **[`vb_publish()`](https://peteowen1.github.io/panna/reference/vb_publish.md)’s
  cache-invalidation hook failed via bare `try(..., silent = TRUE)`** –
  the only failure path in this file with no logging at all. A dead hook
  meant downstream consumers kept serving pre-publish data indefinitely
  with nothing recording why.
- **[`vb_generation()`](https://peteowen1.github.io/panna/reference/vb_generation.md)
  ran [`max()`](https://rdrr.io/r/base/Extremes.html) on `updated_at`
  with no `na.rm`.** One unrelated asset missing a timestamp (which
  [`vb_list_assets()`](https://peteowen1.github.io/panna/reference/vb_list_assets.md)
  deliberately tolerates as `NA` rather than failing the whole listing)
  silently turned the entire generation into `NA`, indistinguishable
  from “no assets at all”. Latent today (no caller in this package yet).

All four fixed in place per bouncer’s `peteowen1/bouncer@86e2ebc`; each
has a dedicated regression test in `tests/testthat/test-versebus.R`,
mutation-tested by reverting the fix and confirming the test fails.
`torpverse/torp/R/versebus.R` carries the same four defects (confirmed,
not yet fixed) – see panna#187. \## Step 12 now checks step 11 finished,
not just that its files exist

Review of the change below found the existence check was not enough, and
the gap is not theoretical. Step 11 writes `wc2026_bt_ratings.parquet`
**before**
[`simulate_world_cup()`](https://peteowen1.github.io/panna/reference/simulate_world_cup.md)
runs and `wc2026_simulation.parquet` /
`wc2026_group_expectations.parquet` **after**. So a failure inside the
simulation — a documented, previously-observed one — leaves a *fresh* BT
file beside *stale* simulation files, with all three present.
[`file.exists()`](https://rdrr.io/r/base/files.html) on the three
passes, section 5 merges the two vintages into one
`wc2026_team_strength.parquet`, and step 13 publishes it. Step 11 has
been non-fatal since panna#194, so “failed partway and carried on” is
now routine rather than rare.

- **Step 11 writes a commit marker.** It deletes
  `.wc11_outputs_complete` on entry and rewrites it only after all three
  outputs are on disk. Step 12 requires it, so a partial run reads as
  “not ready” rather than “ready”.
- **`build_id` is only stamped on files the run actually wrote.**
  `.vb_generation_stamp()` is wall-clock plus run id — a per-run stamp,
  not a data vintage — so stamping a file the run did not rewrite
  asserts a freshness that isn’t there, and hands two genuinely
  different vintages the same id. That is precisely the signal the
  blog’s `detectMixedBuild()` reads to spot a torn publish. Skipped
  outputs now keep the `build_id` they were last published with, which
  is the honest answer: they *are* from an earlier run. Post-tournament
  this means the World Cup pages will show a “mixed data build” label,
  correctly — the predictions refresh while the simulation stays frozen
  at the final.

### Step 12’s blog export ran into the WC2026 liveness gate it should never have been in

panna#194’s WC2026 liveness gate (0.3.23 below) disabled steps
11/12/12b/12c together once the tournament was over. Step 12 should not
have been on that list: it *exports*, it does not simulate. Its
match-prediction exports (`wc2026_predictions.parquet`,
`wc_history_predictions.parquet`) read only `07_predictions.rds` and are
exactly as valid post-tournament as pre- — they are how the blog browses
a *finished* World Cup — but with step 12 gated off, both files stayed
frozen at their 2026-08-12 publish (0 rows / 140-byte header-only CSV)
even after the separate
[\#191](https://github.com/peteowen1/panna/issues/191) fix restored
WC2026 rows to `07_predictions.rds`.

- `run_predictions_opta.R` no longer includes
  `step_12_export_wc2026_blog` in `.wc_steps` — step 12 now runs on
  every predictions-pipeline run, regardless of tournament liveness.
  Steps 11, 12b and 12c stay gated (they simulate, or snapshot a
  simulation in progress).
- `12_export_wc2026_blog.R` computes `.wc11_available` from whether step
  11’s three output files exist (`wc2026_simulation.parquet`,
  `wc2026_group_expectations.parquet`, `wc2026_bt_ratings.parquet`) and
  gates the sections that read them (3, 4, 5, 5c, and the reference-fact
  validation in 8) on that flag instead of hard-erroring via a bare
  `read_parquet()`. Sections 2/2b (match predictions) and the existing
  build_id-stamp/publish- registration logic in 6/7 are unaffected — 6/7
  already tolerated absent files file-by-file. The four
  step-11-dependent sections are gated together as one block, not
  independently, because section 5’s team-strength numbers and section
  5c’s per-player squad ratings are two views of one “team ==
  Sigma(squad)” invariant the blog relies on; refreshing one without the
  other would break it.
- Also fixed while adding a Windows-run test for this: the
  build_id-stamp loop in section 6 read and immediately overwrote the
  same parquet path without `mmap = FALSE`, which fails with a
  file-locking error on Windows (section 3 already used `mmap = FALSE`
  for exactly this read-then-rewrite pattern).
- `tests/testthat/test-wc2026-export.R` sources the real step-12 script
  against a fixture cache holding only `07_predictions.rds` and proves
  the match-prediction exports are written and the step-11-dependent
  ones are not, including the case where only one of the three step-11
  files is present (must still count as unavailable). Mutation-tested:
  forcing `.wc11_available` to always `TRUE` reproduces the pre-fix hard
  error.

## panna 0.3.24

### A double quote in a workflow comment truncated the R payload

The first run on `main` after the fix below died two minutes in with
`Error: unexpected end of input`. A comment added to
`predictions-pipeline.yml` read
`# so a log line reading "DISABLING steps 11/12/12b/12c"`. Workflows run
R via `Rscript -e "<payload>"`, and the shell ends that string at the
first unescaped `"` — so the payload the shell handed R was **74 lines
instead of 97**, cut off mid-comment. Harmless in a `.R` file; fatal
here.

YAML validation passed, every `.R` file parsed, and the review missed
it, because nothing checked the string the *shell* would build.
`tests/testthat/test-workflow-r-payloads.R` now reconstructs each
`Rscript -e` payload the way the shell does and parses it.
Mutation-tested: reintroducing the quote reproduces the production error
verbatim.

## panna 0.3.23

### The World Cup branch no longer takes the daily publish down with it

The Predictions Pipeline failed every day from 2026-08-13 to 2026-08-21
and published nothing for eight days. The predictions themselves were
fine and sat in the cache the whole time.

- **Steps 11/12/12b/12c are gated on the tournament still being live.**
  They simulate a World Cup in progress. After the final, step 11 found
  zero WC2026 rows and carried on anyway — fitting Bradley-Terry ratings
  and reporting champion probabilities for a competition already won,
  reporting SUCCESS. Then
  [`build_knockout_lookup()`](https://peteowen1.github.io/panna/reference/build_knockout_lookup.md)
  gained a correct invariant (a team’s aggregates must be constant
  across its own WC rows, since the lookup reads row `[1]`) which holds
  for unplayed fixtures carrying one as-of snapshot and fails for played
  rows carrying per-match ones — so from the next run it aborted on
  Argentina. `run_predictions_opta.R` now asks
  [`.wc2026_fixtures_remaining()`](https://peteowen1.github.io/panna/reference/dot-wc2026_fixtures_remaining.md)
  first and turns the four steps off, loudly, when nothing is left to
  play. `11_simulate_wc2026.R` refuses to start on the same condition
  for standalone runs, naming the real cause instead of Argentina’s
  feature values.
- **[`.wc2026_fixtures_remaining()`](https://peteowen1.github.io/panna/reference/dot-wc2026_fixtures_remaining.md)
  answers “cannot tell” rather than guessing.** A missing cache, a
  missing column, and WC rows whose `status` is entirely NA all return
  `NA_integer_`, which leaves the steps as configured. Only a real count
  of zero disables them — `sum(na.rm = TRUE)` over a corrupt column
  would have reported 0, i.e. “tournament over”, and turned the branch
  off with a tidy log and no symptom.
- **Unresolved knockout slots do not count as fixtures remaining.** They
  sit in the data as blank-team placeholders with status `"fixture"`,
  and `11_simulate_wc2026.R` drops them from the set it simulates.
  Counting them in the gate would have left the WC steps enabled on a
  day step 11 had nothing to run. Step 11’s standalone guard now calls
  the same helper instead of recomputing its own count, so the two
  cannot drift apart again.
- **A World Cup failure is no longer fatal to the pipeline.**
  `run_pipeline_step()` sets `pipeline_failed` on any failure, which
  makes every later step print “SKIPPED (previous step failed)” —
  including step 13, the one and only publish. That is right for the
  model chain and wrong for a side branch nothing else consumes. Steps
  11/12/12b/12c now go through `run_pred_step_optional()`: still FAILED
  in the summary, still in the log, but the publish proceeds. Steps
  09/10/10b/10c/10d keep the fatal treatment, because they register
  files in `publish_files` and half of one failing is a real reason to
  hold the release back.
- **Non-fatal is not the same as invisible.** The workflow’s exit code
  follows `pipeline_failed`, so a WC step failing for a real reason — a
  bug, not “the tournament ended” — would leave a green tick and a job
  summary still claiming blog data was uploaded. Each non-fatal failure
  is now recorded to a marker file that the workflow’s summary step
  turns into a GitHub warning annotation. The run stays green on
  purpose; it just stops being silent.

### The 13 “flaky” test failures were one bug, hiding two more

The suite had 13 failures across four files that each appeared to pass
in isolation, so they read as flaky and had been left alone. They were
neither flaky nor independent.

- **A test was reloading the package mid-suite.**
  `test-publish-gating.R`
  [`source()`](https://rdrr.io/r/base/source.html)s real pipeline
  scripts, and every numbered step opens with `devtools::load_all()` so
  it can run standalone. Under `devtools::test()` that reloads the
  namespace mid-run, which (a) discards the `local_mocked_bindings()`
  the sourcing test just installed — so `vb_publish` un-mocks itself
  partway through and the test errors on its own — and (b) swaps the
  package’s session-state environments (`.opta_env`, `.opta_remote_env`,
  `.vb_state`) for fresh ones, breaking every file that runs after it.
  Confirmed by address: `.opta_remote_env` is a different environment
  before and after. The package is already loaded when testthat runs, so
  the script’s own `load_all()` is redundant there; it is stubbed for
  the duration of those four tests. **That alone fixed 11 of the 13.**
- **`09_export_ratings.R` has published four files since panna#165** —
  the raw RAPM pair must advance together with the shrunk pair — but the
  fixture still supplied two, so the script aborted on
  `seasonal_rapm is empty or NULL`. The M-RATINGS-PAIR invariant test
  had not been checking the current contract.
- **The both-or-neither test asserted only an error *class***, so it
  would have passed against any early abort — vacuous the moment a
  fixture went stale, which is exactly what had happened. It now asserts
  it reached `vb_publish`.
- The fixture’s synthetic `replacement` row exercised the
  export-boundary drop without asserting it; row counts are now captured
  inside the mock (the script unlinks its temp dir as soon as
  `vb_publish` returns) so the assertion fails if the drop regresses.
- Closed a second, non-failing leak: the two `download_opta_catalog`
  tests cleared the session cache on the way in but not out, leaving a
  one-league fixture catalog behind for later readers. A residual path
  still populates it indirectly from elsewhere in that file; it causes
  no failures today.

**723 tests, 0 failures.** Bisected in the real `devtools::test()`
harness — sequential `test_file()` does not reproduce it, which is part
of why it survived.

## panna 0.3.22 (dev)

### Pipeline guards: partial loads and skipped steps now fail instead of reporting success

Both of these were cases where the pipeline finished, printed SUCCESS,
and published incomplete data. Neither was detectable from the logs.

- **`01_load_opta_data.R` now asserts league-season coverage.** The
  per-season error handler logs and continues (deliberate — one bad
  league-season must not kill a 40-minute run), but nothing counted the
  losses: ~49 league-seasons died on `non-character argument` in the
  2026-06 rerun and the run still reported success. The two end-of-step
  guards could not catch it — the league check passes when a single
  season per league survives, and the 100-match floor is three orders of
  magnitude below a real run. Outcomes are now counted separately: an
  **exception** is never legitimate and fails the step
  (`max_failed_league_seasons`, default 0), while **missing upstream
  data** (no lineups / no events / no SPADL) is listed and held to a
  coverage floor (`min_coverage_frac`, default 0.90). Both are
  overridable before sourcing.
  - Coverage is measured on the **shots/xG** grain, not lineups. Lineups
    are staged before the raw-events and SPADL checks, so a season whose
    events failed still landed in `combined_lineups` and looked covered
    while carrying no xG — and that is reachable for a whole league at
    once, since
    [`load_opta_match_events()`](https://peteowen1.github.io/panna/reference/load_opta_match_events.md)
    is a per-league call.
  - **League-level losses are tracked too.** The season ledgers start
    inside the season loop, so a league dropped at the
    [`list_opta_seasons()`](https://peteowen1.github.io/panna/reference/list_opta_seasons.md)
    step was in none of them — coverage computed 100% over the leagues
    that did run while a whole competition was missing. A listing
    *exception* now aborts (it was being swallowed into `character(0)`,
    making a corrupt catalog indistinguishable from “not scraped yet”);
    a league that legitimately lists zero seasons is reported in the
    summary.
- **`run_step()` aborts on a step key that isn’t in `run_steps`.** It
  previously returned `DISABLED` — visually identical in the summary to
  a deliberate `FALSE`. Renaming a step at one of its two call sites, or
  a GHA `run_steps` override drifting after a rename, silently turned
  the step into a no-op. `print_pipeline_summary()` also now **aborts**
  on `run_steps` keys that no call site consumed (the reverse drift: a
  typo’d override). It warned at first, on the reasoning that failing
  after the work is done is pointless — but a key nothing consumes means
  the step it names never ran, so the output *is* incomplete, and
  [`warning()`](https://rdrr.io/r/base/warning.html) sets no exit code
  in `Rscript`, leaving CI green. Set
  `allow_unconsumed_step_keys <- TRUE` for a deliberately partial run.
  The guard found two already-stale local debug runners on its first
  run.
- `xg_model.R`: keeper GSAA now warns loudly whenever the GK columns
  don’t land, instead of silently dropping
  `gsaa`/`gsaa_per90`/`xgot_faced`/`goals_conceded` from the output —
  the GK PSR/PSV sub-model is built on `gsaa_per90`, so losing it scored
  every keeper with no shot-stopping credit. The warning is gated on
  “the join did not happen”, **not** on an exception being thrown:
  [`.compute_keeper_gsaa()`](https://peteowen1.github.io/panna/reference/dot-compute_keeper_gsaa.md)
  has six ordinary `return(NULL)` early exits (missing columns, no
  shots, no keepers with minutes, …), and warning only in the `tryCatch`
  handler covered the rare path while leaving every common one silent.
  Keepers missing from the GSAA join are left `NA` rather than filled
  with 0; 0 is correct for an outfielder but fabricates “exactly
  league-average shot-stopping” for a keeper.
- [`load_opta_eventless_ids()`](https://peteowen1.github.io/panna/reference/load_opta_eventless_ids.md)
  distinguishes a registry that doesn’t exist yet (quiet, normal) from
  one that exists and won’t parse or has lost its `match_id` column
  (warns). Both still return empty, but the second case is a corrupt
  download or upstream schema change and was indistinguishable before —
  and since the registry is *subtracted* from the coverage denominator,
  silently empty turns every legitimately event-less match into an
  apparent gap.

### `extract_season_end_year()` is vectorized

- It was scalar-only: the `is.na(season) || !nzchar(season)` guard is a
  hard error on length \> 1 under R \>= 4.3, so every call site had to
  remember a [`vapply()`](https://rdrr.io/r/base/lapply.html) wrapper,
  and one that didn’t was a crash rather than a wrong number —
  [`.season_end_year_for_date()`](https://peteowen1.github.io/panna/reference/dot-season_end_year_for_date.md)
  passed a vectorized
  [`extract_season_from_date()`](https://peteowen1.github.io/panna/reference/extract_season_from_date.md)
  result straight through. Scalar behaviour is unchanged (verified
  identical across 25 inputs including all three season label formats),
  so existing [`vapply()`](https://rdrr.io/r/base/lapply.html) call
  sites keep working.
- `07_seasonal_ratings.R` / `01_load_opta_data.R`: replaced
  `sapply(unique(x), extract_season_end_year)` with a
  [`setNames()`](https://rdrr.io/r/stats/setNames.html) lookup —
  `sapply` returns a *list* on empty input — and switched the
  season-matching index to
  [`which()`](https://rdrr.io/r/base/which.html), since an unparseable
  label yields `NA` and `names(v)[NA]` injects an `NA` that then matches
  every `NA`-season row.

### `opta_loaders.R` split into four files

- At 2,635 lines it held four unrelated responsibilities. Now:
  `opta_paths.R` (data directory, league-code translation, season
  discovery, SQL/parquet helpers), `opta_coverage.R` (event-less
  registry + coverage gate), `opta_remote.R` (catalog download/TTL
  cache, league listing, remote query engine), and `opta_loaders.R` (the
  `load_opta_*()` family, 1,313 lines).
- Pure move, mechanically verified: all 563 namespace objects present
  with byte-identical function bodies before and after, `NAMESPACE`
  unchanged, and the only `man/` churn is the
  `% Please edit documentation in R/...` line.

### Other

- `versebus.R` (synced with canonical `torpverse/torp`, now
  `VERSEBUS_VERSION` 1.1.0):
  [`vb_publish()`](https://peteowen1.github.io/panna/reference/vb_publish.md)
  restores `piggyback_cache_duration` on exit instead of leaking it for
  the rest of the session; `.vb_generation_stamp()` no longer calls
  [`sample()`](https://rdrr.io/r/base/sample.html), which advanced the
  caller’s RNG stream and silently changed the draws of any simulation
  seeded before a publish.
- `spm_panel.R`: per-90 rate columns are written with
  [`data.table::set()`](https://rdrr.io/pkg/data.table/man/assign.html)
  rather than `[[<-` (which forces a full copy), and zero-minute rows
  get `NA` rather than a fabricated 0. The `NA` still becomes 0
  downstream via
  [`.clean_numeric_na()`](https://peteowen1.github.io/panna/reference/dot-clean_numeric_na.md),
  but now goes through that function’s counter, so the imputation is
  reported instead of invisible.
- `01_load_opta_data.R`: `events`/`stats` are guarded before use. When
  their league-level load failed they were `NULL`, and
  `events$league <- league` coerces `NULL` into a *list*; the season was
  dropped only because `.stage_write()` then threw on a zero-length
  condition, at a misleading call site.

## panna 0.3.21 (dev)

### Skills join fixed — PSR/PSV were trained on half their weekly bins

- **`07_train_psr_model.R`: the chunked skill join visited every second
  weekly date.** `prematch_skills[[j]] <- NULL` deletes a list element
  rather than blanking it, so the list shrank under the loop while
  `names(prematch_skills)[j]` re-read it; past the halfway point the
  lookup returned `NULL` and an
  [`is.null()`](https://rdrr.io/r/base/NULL.html) guard swallowed it.
  338 of 677 bins were skipped, their player-matches re-added with `NA`
  skills and **imputed to 0**, then minute-weighted into team totals —
  silently, with the loop reporting success. Live since `a317281`
  (2026-03-17). Coverage is now 100.0% (1,885,239 / 1,885,715
  player-matches). **All PSR/PSV/blend/goal-diff coefficients are
  regenerated.** The GK path was never affected (it iterates
  [`names()`](https://rdrr.io/r/base/names.html) directly) and its
  coefficients are byte-identical.
- The damage was **not** simple attenuation: zero-filling half the rows
  changed which features the penalized fit *selected* (PSR exact-zero
  betas 43 → 10, OSR 40 → 49). Anything derived from the old
  coefficients must be refit, not rescaled.
- **New tripwires**: abort if \>5% of weekly dates go unjoined, or if
  \<95% of player-matches have skills. Both numbers were already
  printed; nothing asserted on them.
- Orphaned player-matches are now found by an anti-join on the
  `(match_id, player_id)` **pair** rather than an OR of two independent
  membership tests, which could only see a wholesale-absent match or
  player.
- `PSV_RELIABILITY_GD_SCALE` re-derived, 5.134 → **2.717**, and
  `psv_live_constants.csv` rebuilt. The old value had been stale since
  2026-07-21: two retrains changed the coefficients it is fit against
  and neither re-derived it. Step 07 now names the artifacts it
  invalidates, and 07d warns when its fitted slope drifts \>2% from the
  shipped constant.

### Correctness guards in the RAPM core

- [`validate_parquet_file()`](https://peteowen1.github.io/panna/reference/validate_parquet_file.md)
  returns `TRUE`/`FALSE`/**`NA`**, and `TRUE && NA` is `NA`, so
  `if (NA)` **aborted** at three cache-read sites instead of falling
  through to the re-download they were written for. Now
  `isTRUE`/`isFALSE`; the `NA` case refetches without deleting a file it
  could not validate.
- The penalty factor is built positionally, assuming covariates occupy
  the last columns — now asserted rather than assumed.
  `covariate_names`/`covariate_cols` unified across
  [`fit_rapm()`](https://peteowen1.github.io/panna/reference/fit_rapm.md)
  and
  [`fit_rapm_with_prior()`](https://peteowen1.github.io/panna/reference/fit_rapm_with_prior.md).
- [`fit_rapm_with_prior()`](https://peteowen1.github.io/panna/reference/fit_rapm_with_prior.md)
  gains `parallel`/`n_cores` (the production xRAPM path was the serial
  one), aborts on a non-finite prior, and reports a weighted R²
  denominator to match its weighted `cvm`.
- All five `player_mapping` name-joins share one duplicate-guarded
  helper; a duplicated `player_id` previously multiplied rating rows
  silently.
- [`.subset_rapm_data_expanding()`](https://peteowen1.github.io/panna/reference/dot-subset_rapm_data_expanding.md)
  rejects a net-mode design instead of returning a vector of `NA`s.

## panna 0.3.20 (dev)

### Simplification campaign — dead code removal, vignette rewrite, API curation

- **Opta-only cleanup**: removed the dead FBref/Understat processing
  chain and the slow FBref splint path, the legacy piggyback tarball
  download layer, deprecated EPV stubs, a duplicate
  [`pb_download_opta()`](https://peteowen1.github.io/panna/reference/pb_download_opta.md),
  and other dead `utils.R` helpers. `globals.R` pruned of
  stale/duplicate entries.
- **`panna_rating.R` (the RAPM+SPM glmnet blend) removed** — superseded
  by the EPR/PSR/Panna/Piero composite system; no longer referenced
  anywhere in the pipeline.
- **Vignettes rewritten for the current system**: `getting-started`,
  `player-ratings` (EPR/PSR/Panna/Piero), and `pipeline-walkthrough`
  (now a “Pipeline Anatomy” reference) rewritten; two new vignettes
  added, `match-prediction` (prediction reading + WC2026 tournament
  simulation) and `data-bus` (downloading and publishing pipeline data).
  README refreshed to match, dead-function examples removed.
- **`data-raw/` extraction**: shared pipeline helpers (banner,
  step-runner, blog leagues, backfill) factored into `pipeline_utils.R`.
- **Reference index curation**: removed 30 phantom entries from
  `_pkgdown.yml` (non-exported functions that still had a listed topic,
  including the by-then-deleted `fit_panna_model` family) and the two
  sections that emptied out as a result. Added `@family` tags to every
  exported function mirroring the reference index’s section structure,
  then converted each section’s `contents:` to `has_concept("<family>")`
  so the index self-heals instead of drifting from `NAMESPACE`. Fixed
  six roxygen defects that were producing `R CMD check` warnings
  (missing titles, undocumented arguments, a malformed `\link{}`
  cross-reference, a merged roxygen block that had bled one function’s
  docs onto its neighbour).
- **Conservative export prune**: un-exported 11 of 198 functions
  (`apply_canonical_player_ids`, `augment_ratings_with_history`,
  `build_minutes_training_data`, `build_player_id_canonical_map`,
  `clean_column_names`, `fit_minutes_model`, `fit_spm_opta_target`,
  `optimize_epr_decay`, `save_xg_model`, `save_xpass_model`,
  `weight_rating_by_minutes`) — each had zero callers outside `R/` and
  is internal-shaped plumbing (a builder, fitter, or low-level
  converter); the console-facing API (player lookups, Opta loaders, the
  data bus, prediction/simulation entry points, constants) is untouched.
- **DESCRIPTION** Title/Description rewritten for the current Opta-only,
  RAPM+SPM+EPV+WPA-based rating system (previously still described
  FBref/ Understat as active sources).

### `panna_value` → `piero_value` rename (2026-07-06, not previously recorded)

- Renamed the `panna_value`/`panna_value_p90` columns produced by
  [`build_player_game_ratings()`](https://peteowen1.github.io/panna/reference/build_player_game_ratings.md)
  and
  [`player_value()`](https://peteowen1.github.io/panna/reference/player_value.md)
  to `piero_value`/ `piero_value_p90` (column names only — the
  underlying 50/50 EPV+PSV per-match blend is unchanged). The old name
  implied “per-match panna”, which the metric never was — single-game
  RAPM is too noisy for panna to have a per-match twin. `piero_value` is
  Piero’s value counterpart through the R↔︎V pairing (EPR↔︎EPV, PSR↔︎PSV).

### EPR rebuild — regression-based + league/opponent FE

- **[`calculate_epr_regression()`](https://peteowen1.github.io/panna/reference/calculate_epr_regression.md)**
  in `player_ratings_epv.R` — new weighted ridge regression for EPR:
  `epv_p90 ~ β_player + α_league_season + γ × opp_def_rating + ε` with
  `exp(-Δt/decay) × mins/90` weights. Player coefficients are
  L2-penalized (Bayesian shrinkage), league-season and opponent terms
  are unpenalized fixed effects. Returns β_player as the new EPR.
- **[`optimize_epr_decay()`](https://peteowen1.github.io/panna/reference/optimize_epr_decay.md)**
  — held-out MSE grid search for the decay parameter. Empirical winner:
  900 days. All candidates within 0.001% of each other, so decay turns
  out to be near-irrelevant.
- **opp_def_rating** sourced from
  `cache-opta/team_season_strength.parquet` (minute-weighted aggregation
  of player panna/offense/defense per team-season). Drives most of the
  league-bias correction.
- WC sim impact: Türkiye dropped
  [\#2](https://github.com/peteowen1/panna/issues/2) →
  [\#5](https://github.com/peteowen1/panna/issues/5) on team mw_epr;
  Croatia [\#4](https://github.com/peteowen1/panna/issues/4) →
  [\#12](https://github.com/peteowen1/panna/issues/12); Morocco
  [\#9](https://github.com/peteowen1/panna/issues/9) →
  [\#13](https://github.com/peteowen1/panna/issues/13). Top-20
  individual EPR (Mbappé, Kane, Veerman, Tavernier, Kimmich, Olise,
  Yamal, etc.) is now uniformly elite players.

### aggregate_lineup_ratings — silent value-metric drop fix

- **Bug**: the `rating_cols` filter in `R/match_prediction.R` only kept
  `panna/offense/defense/spm` from input ratings, silently dropping any
  value-metric columns (`psr/osr/dsr`,
  `epr/epr_offensive/epr_defensive`, `wpa_rating`, `psv_rating`,
  `centrality`) before the function’s own `has_psr`/`has_epr` checks
  could see them. Result: `sum_psr`/`sum_epr`/etc. were never created in
  team-level features.
- **Fix**: `rating_cols` now uses
  `intersect(known_optional, names(dt_ratings))` to carry through any
  present value-metric columns. Coverage-shrunk team-mean imputation
  extended to those columns so missing-data teams
  (Mexico/Korea/Canada/USA) aren’t biased low on sum_epr.
- **Diagnostic**: opt-in warning when expected optional columns are
  missing — set `options(panna.verbose_ratings = TRUE)`.

### PSR — league-season FE in skill→xG regression

- `07_train_psr_model.R` adds unpenalized league-season FE columns to
  the team-aggregated skill regression. PSR betas are now estimated
  controlling for league baseline, making cross-league rankings
  comparable. Türkiye correctly drops to mid-pack on PSR.
- Tried team-season FE first (over-corrected — team strength is partly
  caused by player skill, stripped elite players of their contribution
  to their teams). League-season FE is the right granularity.

### Pipeline robustness

- Data.table NSE fixes in
  `data-raw/match-predictions-opta/05_fit_goals_model.R`,
  `06_fit_outcome_model.R`, `07_predict_fixtures.R`,
  `08_evaluate_model.R` — wrapped filtered subsets in
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) so
  `train_data[, feature_cols, drop = FALSE]` works when input is a
  data.table.
- Brazilian Serie A EPR coverage extension via standalone
  `debug/keep/build_bra_game_logs.R` (Brazilian seasons use single-year
  format that 10b_export_game_logs.R can’t handle directly). Brazil EPR
  coverage 84.6% → 96.2% post-fix.

## panna 0.3.0

Value metrics infrastructure, pipeline hardening, and match prediction
improvements.

### Value Metrics (Two-Path System)

- **EPR** (Expected Points Rating) — Decay-weighted Bayesian EPV ratings
  per player. New functions:
  [`calculate_epr()`](https://peteowen1.github.io/panna/reference/calculate_epr.md),
  [`calculate_epr_batch()`](https://peteowen1.github.io/panna/reference/calculate_epr_batch.md)
  in `player_ratings_epv.R`
- **WPA** (Win Probability Added) — 3-class win probability model
  (H/D/A) with action-level WPA credit assignment. New functions:
  [`create_wp_features()`](https://peteowen1.github.io/panna/reference/create_wp_features.md),
  [`train_wp_model()`](https://peteowen1.github.io/panna/reference/train_wp_model.md),
  [`add_wp_vars()`](https://peteowen1.github.io/panna/reference/add_wp_vars.md),
  [`assign_wpa_credit()`](https://peteowen1.github.io/panna/reference/assign_wpa_credit.md),
  [`aggregate_player_game_wpa()`](https://peteowen1.github.io/panna/reference/aggregate_player_game_wpa.md)
- **PSV/PSR** (Player Stat Value / Player Skill Rating) — Per-game stat
  value via glmnet coefficients with O/D decomposition. New functions:
  [`calculate_psv()`](https://peteowen1.github.io/panna/reference/calculate_psv.md),
  [`calculate_psv_components()`](https://peteowen1.github.io/panna/reference/calculate_psv_components.md),
  [`calculate_psr()`](https://peteowen1.github.io/panna/reference/calculate_psr.md)
- **panna_value** — Combined per-game metric: 50% EPV + 50% PSV.
  [`build_player_game_ratings()`](https://peteowen1.github.io/panna/reference/build_player_game_ratings.md)
  merges EPV + WPA + PSV into unified per-game output
- **Multi-target RAPM** — xG, EPV, WPA, PSV as response variables via
  [`fit_spm_opta_target()`](https://peteowen1.github.io/panna/reference/fit_spm_opta_target.md)

### New Features

- **Player centrality** — PageRank-based network centrality from
  opponent graphs.
  [`calculate_player_centrality()`](https://peteowen1.github.io/panna/reference/calculate_player_centrality.md)
  in `centrality.R`, integrated as step 07b in Opta pipeline
- **Player attribution** — Zero-ablation contribution method.
  [`calculate_player_attribution()`](https://peteowen1.github.io/panna/reference/calculate_player_attribution.md) +
  [`batch_player_attribution()`](https://peteowen1.github.io/panna/reference/batch_player_attribution.md)
  in `player_attribution.R`
- **Weather integration** — Weather data for match features via
  `weather.R`
- **Match simulation** — Monte Carlo season simulation engine via
  `simulate.R`
- **Player comparison** — Side-by-side player comparison via
  `compare_players.R`

### Pipeline Improvements

- **Unified `run_step()`** in `pipeline_utils.R` — serves all 4
  pipelines (Opta, FBref, Skills, Predictions)
- **Skills pipeline expanded** to 12 scripts (00, 01-06, 07, 08, 08b)
  with PSR model training and weekly PSR exports
- **EPV pipeline expanded** to 6 steps — WP model training (step 05) and
  WPA calculation (step 06) added
- **Opta pipeline GHA** — `opta-pipeline.yml` for running Opta RAPM/SPM
  on GitHub Actions with auto cache upload
- **Bootstrap script** — `data-raw/bootstrap.R` for one-command fresh
  clone setup (data + models + caches)
- **Predictions pipeline** — Skills-based team features (step 02b), blog
  dispatch guard (`if: success()`)

### Bug Fixes & Hardening

- Fixed [`library()`](https://rdrr.io/r/base/library.html) vs
  [`requireNamespace()`](https://rdrr.io/r/base/ns-load.html) in PSOCK
  parallel workers — workers need
  [`library()`](https://rdrr.io/r/base/library.html) to attach packages
- Fixed [`on.exit()`](https://rdrr.io/r/base/on.exit.html) calls to use
  `add = TRUE` to prevent DuckDB connection leaks
- Pipeline joins migrated from `player_name` to `player_id` (one legacy
  join remains in `06_xrapm.R`)
- `filter_bad_xg_data` threshold set to 30% for Opta (25% zero-xG
  splints is normal with SPADL)

### Tests

- 35 test files, 2248+ expectations across loaders, models, pipelines,
  scraping, and value metrics

## panna 0.2.0

Major expansion: Opta is now the primary data source with full pipeline
support across 15 leagues.

### Breaking Changes

- `load_opta_*()` functions now default to `source = "remote"` instead
  of `"local"`. Existing code that relied on the default loading from
  local files will now download from GitHub. Add `source = "local"`
  explicitly to restore the old behavior.
  ([\#11](https://github.com/peteowen1/panna/issues/11))
- [`player_skill_profile()`](https://peteowen1.github.io/panna/reference/player_skill_profile.md)
  now errors (with name suggestions) when a player is not found, instead
  of returning `NULL` with a warning. Code checking `is.null(result)`
  should use [`tryCatch()`](https://rdrr.io/r/base/conditions.html)
  instead. ([\#13](https://github.com/peteowen1/panna/issues/13))
- [`player_skill_profile()`](https://peteowen1.github.io/panna/reference/player_skill_profile.md)
  return columns changed: `weighted_90s` and `confidence` removed; new
  columns `type`, `raw_avg`, `n90`, `w90`, `attempts`, `w_attempts`
  added. ([\#13](https://github.com/peteowen1/panna/issues/13))
- [`to_opta_league()`](https://peteowen1.github.io/panna/reference/to_opta_league.md)
  now errors on unknown league codes when the catalog is available
  (previously warned and passed through). Typos like `"EPLL"` now fail
  fast. ([\#11](https://github.com/peteowen1/panna/issues/11))
- [`suggest_opta_seasons()`](https://peteowen1.github.io/panna/reference/suggest_opta_seasons.md)
  is no longer exported (now internal). Use
  [`list_opta_seasons()`](https://peteowen1.github.io/panna/reference/list_opta_seasons.md)
  instead. ([\#11](https://github.com/peteowen1/panna/issues/11))

### User Experience Improvements

- `load_opta_*()` functions now default to `source = "remote"`, so data
  loads directly from GitHub without requiring
  [`pb_download_opta()`](https://peteowen1.github.io/panna/reference/pb_download_opta.md)
  first ([\#11](https://github.com/peteowen1/panna/issues/11))
- [`to_opta_league()`](https://peteowen1.github.io/panna/reference/to_opta_league.md)
  now accepts case-insensitive input: “epl”, “eng”, “Eng” all work
  ([\#11](https://github.com/peteowen1/panna/issues/11))
- [`list_opta_seasons()`](https://peteowen1.github.io/panna/reference/list_opta_seasons.md)
  and
  [`list_opta_leagues()`](https://peteowen1.github.io/panna/reference/list_opta_leagues.md)
  now accept `source = "remote"` as an alias for `"catalog"` for
  consistency with `load_opta_*()` functions
  ([\#11](https://github.com/peteowen1/panna/issues/11))
- Local-only error messages now suggest `source = 'remote'` as an
  alternative ([\#11](https://github.com/peteowen1/panna/issues/11))
- [`player_skill_profile()`](https://peteowen1.github.io/panna/reference/player_skill_profile.md)
  auto-loads pre-computed skills and match stats from GitHub releases
  when called with no data, instead of downloading ~200 MB of raw stats
  ([\#13](https://github.com/peteowen1/panna/issues/13))
- New
  [`load_opta_skills()`](https://peteowen1.github.io/panna/reference/load_opta_skills.md)
  function for loading pre-computed skill estimates from GitHub releases
  ([\#13](https://github.com/peteowen1/panna/issues/13))
- Corrupt parquet files from interrupted downloads are now detected and
  re-downloaded automatically
  ([\#12](https://github.com/peteowen1/panna/issues/12))
- DuckDB “No magic bytes” errors now give a clear message and
  auto-remove the corrupt cache
  ([\#12](https://github.com/peteowen1/panna/issues/12))
- Fixed [`on.exit()`](https://rdrr.io/r/base/on.exit.html) calls to use
  `add = TRUE` to prevent DuckDB connection leaks
  ([\#12](https://github.com/peteowen1/panna/issues/12))

### Opta RAPM/SPM Pipeline

- Full RAPM/SPM/Panna rating pipeline for Opta data (15 leagues, 42K+
  matches)
- Opta SPM uses 80+ features including xMetrics enrichment
- Parallel pipeline scripts in `data-raw/player-ratings-opta/`
- 15 leagues: Big 5 + NED/POR/TUR/ENG2/SCO + UCL/UEL/UECL + WC/EURO

### EPV (Expected Possession Value)

- Action-level player valuation from Opta event data with x/y
  coordinates
- SPADL conversion for Opta events
  ([`convert_opta_to_spadl()`](https://peteowen1.github.io/panna/reference/convert_opta_to_spadl.md))
- XGBoost models for xG, xPass, P(scoring), P(conceding)
- EPV credit assignment with pass credit splitting
- Pre-trained models stored in GitHub Releases

### xMetrics Pipeline

- Pre-computed xG/xA/xPass metrics for all 15 Opta leagues
- Uses pre-trained SPADL + XGBoost models (penalty xG overridden to
  0.76)
- Output as parquet files per league/season
- Loaded via
  [`load_opta_xmetrics()`](https://peteowen1.github.io/panna/reference/load_opta_xmetrics.md)

### Estimated Skills

- Bayesian decay-weighted skill estimation with exponential recency
  weighting
- Position-specific prior multipliers (GK/DEF/MID/FWD)
- 3-pass optimization of prior strength, lambda, and quantile
- Context adjustments for opponent quality, venue, and league level
- Player skill profiles with percentiles and confidence intervals
- Backtest framework for evaluating prediction accuracy
- New functions:
  [`estimate_player_skills()`](https://peteowen1.github.io/panna/reference/estimate_player_skills.md),
  [`player_skill_profile()`](https://peteowen1.github.io/panna/reference/player_skill_profile.md),
  [`backtest_skill_predictions()`](https://peteowen1.github.io/panna/reference/backtest_skill_predictions.md),
  [`optimize_all_priors()`](https://peteowen1.github.io/panna/reference/optimize_all_priors.md)

### Match Predictions

- XGBoost Poisson model for home/away goal counts
- XGBoost multinomial model for W/D/L probabilities
- Elo rating system with
  [`init_team_elos()`](https://peteowen1.github.io/panna/reference/init_team_elos.md),
  [`compute_match_elos()`](https://peteowen1.github.io/panna/reference/compute_match_elos.md)
- Rolling team form features (5/10/20 match windows)
- Team-level skill feature aggregation from estimated skills
- Calibration and logloss evaluation tools

### New Opta Data Loaders

- [`load_opta_match_events()`](https://peteowen1.github.io/panna/reference/load_opta_match_events.md) -
  All events with x/y coordinates
- [`load_opta_lineups()`](https://peteowen1.github.io/panna/reference/load_opta_lineups.md) -
  Lineup data
- [`load_opta_fixtures()`](https://peteowen1.github.io/panna/reference/load_opta_fixtures.md) -
  Fixture/results data with match status filtering
- [`load_opta_xmetrics()`](https://peteowen1.github.io/panna/reference/load_opta_xmetrics.md) -
  Pre-computed xG/xA/xPass metrics
- [`load_opta_shot_events()`](https://peteowen1.github.io/panna/reference/load_opta_shot_events.md) -
  Individual shots with coordinates
- [`load_opta_events()`](https://peteowen1.github.io/panna/reference/load_opta_events.md) -
  Goals, cards, substitutions
- [`list_opta_leagues()`](https://peteowen1.github.io/panna/reference/list_opta_leagues.md) -
  Automatic league discovery from data catalog
- [`load_opta_match_stats()`](https://peteowen1.github.io/panna/reference/load_opta_match_stats.md) -
  Load pre-computed match-level statistics

### Other Improvements

- Opta column count corrected to 263 (was incorrectly documented as 271)
- Opta xG model documented as SPADL + XGBoost (was incorrectly shown as
  “None”)
- Opta history starts 2013+ (was incorrectly shown as 2010+)

## panna 0.1.0

Initial release of the panna player rating system.

### Rating System

- RAPM (Regularized Adjusted Plus-Minus) implementation using
  splint-based analysis
- SPM (Statistical Plus-Minus) for box score prediction of RAPM
- Combined Panna ratings with SPM as Bayesian prior
- Offensive and defensive rating decomposition

### Data Sources

- FBref support with StatsBomb xG (Big 5 leagues, cups, international)
- Opta support with 263 columns per player (15 leagues, 2013+)
- Understat support with xGChain and xGBuildup (Big 5 + Russia)

### Data Loading

- DuckDB-based efficient parquet loading
- `load_summary()`, `load_passing()`, `load_defense()`,
  `load_possession()`, `load_shots()`, `load_metadata()` for FBref
- [`load_opta_stats()`](https://peteowen1.github.io/panna/reference/load_opta_stats.md),
  [`load_opta_shots()`](https://peteowen1.github.io/panna/reference/load_opta_shots.md),
  [`load_opta_big5()`](https://peteowen1.github.io/panna/reference/load_opta_big5.md)
  for Opta
- `load_understat_roster()`, `load_understat_shots()` for Understat

### Player Statistics

- Aggregated player statistics with `player_fbref_*()`,
  `player_opta_*()`, `player_understat_*()` functions
- Filtering by minimum minutes, leagues, and seasons

### Data Distribution

- GitHub Releases integration via piggyback
- `pb_download_source()` for data download
- `pb_upload_parquet()` for data upload
