# MODELS.md — which model is used where, and how to pin it

Single source of truth for every ML model in the panna value pipeline: the loader,
its fallback chain, the canonical (correct) version, and the override to pin it.

> ⚠ **The trap this file exists to prevent.** Every `load_*_model()` has a SILENT
> fallback chain: explicit `path` → `pannamodels` package → local
> `pannadata/data/opta/models/*.rds`. If the preferred source is absent (e.g.
> `pannamodels` not installed) it falls through with **no error** and can return a
> STALE model. This shipped inflated EPV on 2026-06-21 (a standalone game-logs
> rebuild used the pre-overhaul `epv_model.rds` instead of the post-overhaul clean
> model → Messi EPV 3.65 instead of 2.49, every player positive). The loaders now
> print the resolved file + **modification date** and warn if >14 days old
> (`.report_model_provenance` in `R/epv_model.R`) — but the real safety is to
> **pass explicit overrides for game-logs** (below).

## The models

| Model | Loader | Fallback chain | Default resolves to | Iterating? |
|-------|--------|----------------|---------------------|-----------|
| **EPV** | `load_epv_model()` | path → pannamodels → local | `pannadata/.../epv_model.rds` | **YES** — overhauled 2026-06-19 |
| **WP** | `load_wp_model()` | path → pannamodels → local | `pannadata/.../wp_model.rds` | **YES** — overhauled 2026-06-19 |
| **xG** | `load_xg_model()` | path → pannamodels → local | `pannadata/.../xg_model.rds` | **DEPLOYED 2026-09-12** — season-aware retrain (panna#229); published to BOTH `pannamodels@epv` (production) and `pannadata@models` (fallback) |
| **xGOT** | `load_xgot_model()` | path → pannamodels → local → **NULL** | `pannadata/.../xgot_model.rds` | stable (optional; returns NULL if absent) |
| **xPass** | `load_xpass_model()` | path → pannamodels → local | `pannadata/.../xpass_model.rds` | stable |
| Minutes / Knockout | — | no preloaded model (heuristic / fit on demand) | — | — |

## Published artifact register (verify, don't assume)

Sizes and dates as at **2026-09-03**, EPV and xGOT rows updated **2026-09-24** (model pack, `pannaverse/docs/plans/EPV-RETRAIN-SCOPE.md`), EPV / WP / xG v5 / xGOT v3 rows **2026-09-29** (xG v5.1 release: v5 retrained without goals-only and thin event feeds, `pannaverse/docs/plans/XG-VNEXT-2026-09.md`), xG v5 / xGOT v3 rows **2026-10-06** (v5.2 / v3.2: direct corners out, panna#277). Published = `pannadata/data/opta/models/`,
candidate = `panna/data-raw/cache/epv/` (gitignored). **A candidate is not
production until it is published.** Compare byte sizes: a size difference means
different files, and that is how the xG divergence below went unnoticed.

| Model | Published | bytes | Candidate | Same? |
|---|---|---:|---|---|
| **xG** | **2026-09-12** | **22,988,831** | same bytes | ✅ yes — both releases aligned |
| xG (previous, archived) | 2026-06-18 | 7,771,969 | `_archive/xg_model_PANNAMODELS_PUBLISHED_2026-06-18.rds` | rollback copy |
| **xGOT** | **2026-09-24** | **3,365,021** (md5 5a5fce8b) | `data-raw/cache/epv/pack-2026-09/xgot_model.rds`, same bytes | ✅ both releases (pannamodels `epv`, pannadata `models`), sha256 checked by re-download. 17 inputs: `is_direct_freekick` dropped (R scores by name; the worker JSON still has 18 and moves in step 9). **Local `pannadata/data/opta/models/xgot_model.rds` is still the 07-23 file**, so the bare loader is stale on this machine: pass `xgot_model_override` |
| xGOT (previous) | 2026-07-23 | 5,212,066 | `C:/dev/_model-backups/2026-09-23/` | rollback copy |
| **xPass** (asset `xpass_model.rds`, pannamodels `epv`) | **2026-04-07** | **6,360,629** (sha256 687c96d5) | — | ⚠ **releases differ** (checked 2026-11-27). Every production loader (`03_calculate_player_xmetrics.R`, `10b`, `10c`) calls `load_xpass_model()`, which reads pannamodels `epv` first; the 25 Nov EPV run 45648229961 and predictions run 45676255256 both log "Loaded xPass model from pannamodels". pannadata `models` holds a different file (2026-07-05, 6,273,105 bytes, sha256 013051e6) that only the local fallback and `opta-pipeline.yml`'s download use. The 6,319,289 / 2026-06-18 figure this row used to give matches neither release |
| duel | 2026-06-24 | 368,305 | — | published only |
| **EPV** | **2026-09-29** | **70,384,093** (md5 739407d2) | `data-raw/cache/epv/pack-2026-09/epv_model_v51v0.rds`, same bytes | ✅ both releases, md5 checked by re-download. Labels at the ledger's shot price on xG v5.1; trained only on matches with a full event feed (>= 200 passes); same 14 inputs |
| EPV (v5 pack, withdrawn) | 2026-09-28 | 70,578,310 (md5 e9fe2721) | `epv_model_v5v0.rds`, backup in `C:/dev/_model-backups/2026-09-29/` | priced on the leaky v5; rollback only knowingly |
| EPV (before the xG v5 release) | 2026-09-24 | 70,570,212 (md5 4ca161c1) | `epv_model_pubv0.rds`, backup in `C:/dev/_model-backups/2026-09-28/` | rollback copy |
| **WP** | **2026-09-29** | **107,485** (md5 1e57310d) | `data-raw/cache/epv/pack-2026-09/wp_v51/wp_model.rds`, same bytes | ✅ both releases, md5 checked. The live WP's configuration retrained on the v5.1 pack; passed `pack_gate_wp_v5.R` (PACK_TAG=v51) |
| WP (previous) | 2026-07-16 | 119,875 | `C:/dev/_model-backups/2026-09-28/` | rollback copy (the v5-pack WP of 2026-09-28 is in `2026-09-29/`) |
| **xG v7_nobc** (asset `xg_model_v7_nobc`, **LIVE**) | **2026-12-19** | **1,896,797** (md5 25cba9f4) | `data-raw/cache/epv/xg-vnext/xg_model_v7_nobc.rds` | ✅ published to `pannamodels@epv` (panna#596). Strictly leak-free (`is_big_chance`, `q89`, `q117` dropped): 57 features incl. EB weak-foot `foot_share_eb`, `q328` first-touch, 6 derived assist/cutback/tempo, and 14 stationary `dt >= 1s` rebound/regain/take-on features. 5-fold OOF LL `0.25488` (`-0.00208` vs `v6_nobc`), Player Total `G-xG` YoY `0.0752` (`+17.7%` vs `v5.2`). Pinned in `ci_fetch_models.R` and `03_calculate_player_xmetrics.R`. (`xg_model_v6_nobc` md5 `9c042d37` and `xg_model_v5` md5 `a98df5d1` remain on `epv` for rollback.) |
| **xGOT v5_nobc** (asset `xgot_model_v5_nobc`, **LIVE**) | **2026-12-19** | **1,740,000** (md5 27080691) | `data-raw/cache/epv/xg-vnext/xgot_model_v5_nobc.rds` | ✅ published to `pannamodels@epv` (panna#596). Strictly leak-free: 64 features (57 pre-shot + 7 post-shot incl. `gm_y_abs`, `shot_across_goal`, `gm_z_per_dist`) + physics monotone constraints. 5-fold OOF LL `0.38688` (`-0.00446` vs `v4_nobc`), `0.9955` 2025-26 calibration, GSAA/SOT YoY `0.1897`. Pinned in `ci_fetch_models.R` and `03_calculate_player_xmetrics.R`. (`xgot_model_v4_nobc` md5 `d83379a3` and `xgot_model_v3` md5 `4709ead1` remain on `epv` for rollback.) |
| **xG v5.2** (asset `xg_model_v5`, previous) | **2026-10-06** | **728,355** (md5 a98df5d1) | `data-raw/cache/epv/xg-vnext/xg_model_v5_2.rds` | rollback copy (still carried hindsight-biased `is_big_chance` + `q89`). `xg_model` untouched. |
| **xGOT v3.2** (asset `xgot_model_v3`, previous) | **2026-10-06** | **793,119** (md5 4709ead1) | `data-raw/cache/epv/xg-vnext/xgot_model_v3_2.rds` | rollback copy (still carried hindsight-biased `is_big_chance` + `q89`). |
| **Structural WP** (asset `wp_structural_model.rds`, pannamodels `epv`) | **2026-11-26** | **54,222** (md5 d4c55ee4) | asset only | panna#511: retrained with the `red_home` constraint -1 (05d, all leagues; test log loss 0.48605 vs 0.48823 for the 2026-11-10 model, 2a190fac, which ignored red cards). Pinned in `data-raw/match-predictions-opta/ci_fetch_models.R` (`.wps_md5_pin`, panna#484): a republish must update the pin there and this row together, or the weekly run stops |
| xG v5.1 / xGOT v3.1 (previous) | 2026-09-29 | 786,631 (c2bfd8b8) / 875,984 (7137d9f1) | `C:/dev/_model-backups/2026-10-06/` | rollback copies. EPV labels (row above) still use xG v5.1: Pete kept them (2026-10-06) |

**xG divergence (open, 2026-09-03).** Published is 2026-06-18 (trained on
1,027,139 shots); the local candidate is 2026-07-17 (1,080,653). Neither
reproduces the `xg` column in `opta_shot_events.parquet` — correlations 0.964
and 0.967 — because **that column is Opta's own xG, quantised to 3dp (956
distinct values across 3.3M shots), not ours.** Ours is used everywhere in the
pipeline via SPADL; Opta's is a benchmark only.

**EPV override is redundant as of 2026-09-03**: published `epv_model.rds` and
`epv_model_xg_clean_full.rds` are byte-identical, so the bare default is the
clean model. The override is harmless and still recommended for explicitness.

## Canonical (correct) models — the EPV/WP overhaul (2026-06-19)

The "Rice over-reactivity" overhaul produced **clean** EPV+WP models. Status of
the stale-default warning as of 2026-07-21 (verified by md5 during the explainer
baseline sweep): **EPV is healed** — `pannadata/.../epv_model.rds` is now
byte-identical to the canonical clean artifact, so the bare default is safe.
**WP is still stale** — the bare default remains the pre-overhaul model (old
feature set, no time interactions); the override below is still REQUIRED for WP.
Also note: the WP artifact's stored `cv_logloss` field is a misnomer — since the
`reg:squarederror` objective switch it actually holds **CV RMSE** (confirmed
against the training log); rename when the model is next retrained. Pin via
overrides:

```r
epv_model_override <- readRDS("data-raw/cache/epv/epv_model_xg_clean_full.rds")  # 2026-06-19
wp_model_override  <- readRDS("data-raw/cache/epv/wp_final_d2repl_reg/wp_model.rds")  # 2026-06-19
```

This is exactly what `data-raw/match-predictions-opta/_run_gamelogs_gt.R` does —
**it is the canonical reference for building game-logs.** Any standalone game-logs
/ equity rebuild MUST set both overrides, or it ships the old over-reactive EPV/WP.

## Production call sites (where it matters)

| Script | Models | How it should load them |
|--------|--------|--------------------------|
| `10b_export_game_logs.R` (EPV/WPA/PSV, net goals) | EPV, WP, xPass, xG, xGOT, structural WP | `epv_model_override` + `wp_model_override` set by the caller (else default fallback → STALE); `xg_model_override` / `xgot_model_override` = leak-free xG v7_nobc (`25cba9f4`) / xGOT v5_nobc (`27080691`) fetched and md5-checked via `ci_fetch_models.R`; `wp_structural_model_path` for the WPA ledger |
| `10c_export_equity.R` (chains) | EPV, xPass, xG | `epv_model_override`; `xg_model_override` = leak-free xG v7_nobc (`25cba9f4`), same shot xG as 10b |
| `05_train_wp_model.R` | EPV (for the WP `epv` feature) | already passes explicit `path = "data-raw/cache/epv"` ✓ |
| `03_calculate_player_xmetrics.R` | xG, xGOT | Both md5-pinned against `pannamodels@epv`: leak-free xG v7_nobc (`xg_model_v7_nobc`, md5 `25cba9f4`) and leak-free xGOT v5_nobc (`xgot_model_v5_nobc`, md5 `27080691`), sharing one `.load_shot_foot_history()` call so `placement_added` (`xGOT - xG`), `gsaa`, `xgot_faced`, and 10b/10c game logs are 100% consistent and free of Opta `is_big_chance`/`q89` hindsight leakage |

**Rule of thumb:** for anything that *exports* EPV/WPA to the blog, pass explicit
`epv_model_override`/`wp_model_override`. Never rely on the silent default for the
iterating (EPV/WP) models.

## How to rebuild game-logs correctly (the recipe)

```r
# from panna/  (see the register above)
# since 2026-09-29: the xG v5.1 pack (xG / xGOT rows: v5.2 / v3.2 since 2026-10-06)
epv_model_override  <- readRDS("data-raw/cache/epv/pack-2026-09/epv_model_v51v0.rds")
wp_model_override   <- readRDS("data-raw/cache/epv/pack-2026-09/wp_v51/wp_model.rds")
xg_model_override   <- load_xg_model("data-raw/cache/epv/xg-vnext/xg_model_v5_2.rds")  # or load_xg_model(name = "xg_model_v5")
xgot_model_override <- load_xgot_model("data-raw/cache/epv/xg-vnext/xgot_model_v3_2.rds")
blog_leagues       <- c(... blog leagues ...)
game_log_seasons   <- "2025-2026"   # or a vector for backfill
upload_game_logs   <- FALSE
build_game_logs    <- TRUE
use_skill_ratings  <- TRUE    # what the weekly run uses (predictions-pipeline.yml)
source("data-raw/match-predictions-opta/10b_export_game_logs.R")
```

Watch the log for the provenance line — it must show the **clean** model is in
use (overrides bypass the loader, so you'll see the override taken, not a stale
`epv_model.rds` date).

For a full-history rebuild, `rebuild_game_logs_all_seasons.R` applies this recipe (md5-checked) and
fetches the structural WP model; set `dry_run <- FALSE` to run it.

**Follow this recipe rather than sourcing `10b_export_game_logs.R` directly.**
The step depends on config the runner sets — `use_skill_ratings` above is one —
and sourcing it bare aborts with `object 'use_skill_ratings' not found` after
several minutes of loading. That happened on 2026-09-03, and the same run also
warned the EPV/WP models it had fallen back to were 73 and 48 days old, which is
exactly the failure the overrides exist to prevent. Both were avoidable by
reading this section first.

## When models change

1. Train → write to `data-raw/cache/epv/` (the candidate).
2. Update the override paths in `_run_gamelogs_gt.R` AND this file.
3. Publish to pannamodels + `pannadata/data/opta/models/` so the *default* loader
   also returns the new version (closes the gap between override and default).
4. EPV feature-contract changes require the model + code lockstep — see the
   `EPV_SIMPLE_FEATURE_COLS` gotcha in `CLAUDE.md`.
