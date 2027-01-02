# 03_skill_spm.R
# Fit SPM model using skill-based features (estimated skills)
#
# Reuses fit_spm_opta() and the existing SPM infrastructure, but feeds
# it decay-weighted skill features instead of raw season averages.

# 1. Setup ----

library(dplyr)
devtools::load_all()

# 2. Configuration ----

cache_dir <- file.path("data-raw", "cache-skills")
opta_cache_dir <- file.path("data-raw", "cache-opta")
use_xmetrics_features <- if (exists("use_xmetrics_features")) use_xmetrics_features else TRUE

# League fixed effects in the SPM fit (panna#229 / #220). Plain exists(), never
# inherits = FALSE: driver globals reach a step through source() and would be
# missed otherwise.
#
# DEFAULTS FALSE. Enabling it changes SPM, which is the prior xRAPM shrinks
# toward, so it moves xRAPM, panna and piero in the same step. It is validated
# out-of-sample (5/5 splits, -1.54% RMSE, p = 0.0024) but must be adopted as its
# own arm with a before/after comparison, not switched on silently.
#
# THE BEFORE/AFTER WAS RUN 2026-09-16 AND IT DID NOT PASS -- leave this FALSE
# until someone improves on it. Measured on 5,686 active players:
#   * league residuals vs decayed RAPM got WORSE, mean |residual| 0.144 -> 0.197.
#     The reference level anchors everything, and EPL swung -0.035 -> +0.662.
#   * it does NOT fix the case that motivated it. T. Müller's offence ranks are
#     IDENTICAL either way: off_glmnet 18 before and after, off_xgb 2 before and
#     after. His inflation is not league-blindness.
#   * only overall agreement with decayed RAPM nudged up, +0.572 -> +0.584.
# What the exercise DID find: the XGBoost half is what elevates Müller -- rank 2
# against glmnet's 18 -- so the prior's real problem is in the tree model, not
# the league term. See panna#257.
spm_league_fe <- if (exists("spm_league_fe")) spm_league_fe else FALSE

# Unified Unconstrained Prior + on-ball EPR (panna#619, 3-season strict OOS:
# 33/33 metric-season wins, Player Total r 0.4516 -> 0.4971, Def r 0.2837 ->
# 0.3446, GK Off r 0.4373 -> 0.5121, Match RMSE -0.00360, p_win = 1.0000).
# Plain exists() so driver globals reach this script through source(local=TRUE).
spm_unified_features <- if (exists("spm_unified_features")) spm_unified_features else TRUE
spm_sign_constraints <- if (exists("spm_sign_constraints")) spm_sign_constraints else !isTRUE(spm_unified_features)
spm_use_epr          <- if (exists("spm_use_epr")) spm_use_epr else isTRUE(spm_unified_features)

# Low-memory DuckDB query against the 900 MB opta_epr_weekly.parquet: pulls
# only the single latest (epr_offensive, epr_defensive) snapshot per player_id
# on or before `max_date` (or overall latest when `max_date` is NULL), avoiding
# full-table materialization on 16 GB GHA runners.
.load_epr_asof_duckdb <- function(epr_path, max_date = NULL) {
  if (is.null(epr_path) || !file.exists(epr_path)) return(NULL)
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  p_norm <- normalizePath(epr_path, winslash = "/", mustWork = TRUE)
  where_date <- if (!is.null(max_date) && !is.na(as.Date(max_date))) {
    sprintf("AND snapshot_date <= DATE '%s'", format(as.Date(max_date), "%Y-%m-%d"))
  } else ""
  sql <- sprintf(
    "SELECT player_id, epr_offensive, epr_defensive
     FROM (
       SELECT player_id, epr_offensive, epr_defensive, snapshot_date,
              ROW_NUMBER() OVER (PARTITION BY player_id ORDER BY snapshot_date DESC) AS rn
       FROM '%s'
       WHERE player_id IS NOT NULL %s
     ) WHERE rn = 1",
    p_norm, where_date
  )
  out <- DBI::dbGetQuery(con, sql)
  if (!nrow(out)) return(NULL)
  out$player_id <- as.character(out$player_id)
  out$epr_offensive <- as.numeric(out$epr_offensive)
  out$epr_defensive <- as.numeric(out$epr_defensive)
  out
}

cat(sprintf("Skill-SPM mode: unified_features=%s | sign_constraints=%s | use_epr=%s\n",
            isTRUE(spm_unified_features), isTRUE(spm_sign_constraints), isTRUE(spm_use_epr)))

# 3. Load Data ----

cat("\n=== Loading Data ===\n")

# TRAINING TARGET (panna#257). This model's predictors (skill_features,
# below) are decay-weighted per stat (halflife ~231-347d, 02_estimate_skills.R).
# Until 2026-09-16 the target was `04_rapm.rds` -- an all-history POOLED RAPM
# fit with ZERO decay. Target and features disagreed about what "now" means:
# a player's decayed feature snapshot reflects recent form, but the model was
# taught to map that onto a career-flat RAPM value. This is why a declined
# player (T. Müller) could rank 2nd on the target despite a decayed signal
# that had already fallen -- see docs/OVERNIGHT-2026-09-15.md sec 1.
#
# Fix: `04c_rapm_decayed.rds` applies the SAME decay fit_career_rapm() already
# uses for panna's own signal half (R/career_rapm.R:90-100, halflife 365d,
# tuned via optimize_panna_decay) to the RAPM fit that becomes this target.
# Verified on the motivating case: Müller's offense value 0.1873 (flat, rank 2
# of 36,049) -> 0.1827 (decayed, rank 6 of 36,049) -- moves the right
# direction without a new mechanism. Built by
# data-raw/player-ratings-opta/04c_rapm_decayed.R.
skill_spm_use_decayed_target <- if (exists("skill_spm_use_decayed_target")) {
  skill_spm_use_decayed_target
} else {
  TRUE
}
rapm_target_file <- if (isTRUE(skill_spm_use_decayed_target)) "04c_rapm_decayed.rds" else "04_rapm.rds"
cat(sprintf("Skill-SPM training target: %s\n", rapm_target_file))

# 04c_rapm_decayed.rds is a standalone script, not yet wired into
# run_pipeline_opta.R's step sequence (unlike 04_rapm.R, which step 4 always
# produces) -- a from-scratch pipeline run with the default TRUE flag would
# otherwise die on a bare "cannot open the connection" readRDS error here.
# Fail loudly with the actual fix instead.
rapm_target_path <- file.path(opta_cache_dir, rapm_target_file)
if (!file.exists(rapm_target_path)) {
  cli::cli_abort(c(
    "Skill-SPM training target {.file {rapm_target_path}} not found.",
    "x" = "{.file {rapm_target_file}} is not yet wired into run_pipeline_opta.R -- it must be built manually.",
    "i" = "Run {.file data-raw/player-ratings-opta/04c_rapm_decayed.R} first (needs cache-opta/03_splints.rds), or set skill_spm_use_decayed_target <- FALSE to use the flat 04_rapm.rds target instead."
  ))
}

skill_features <- readRDS(file.path(cache_dir, "02_skill_features.rds"))
rapm_results <- readRDS(rapm_target_path)

rapm_ratings <- rapm_results$ratings
rapm_anchor_date <- rapm_results$reference_date %||% NULL
# Free memory
rm(rapm_results); gc(verbose = FALSE)
cat("Players with skill features:", nrow(skill_features), "\n")
cat("Players with RAPM ratings:", nrow(rapm_ratings), "\n")

# 4. Prepare SPM Training Data ----

cat("\n=== Preparing SPM Training Data ===\n")

# Skill features may span multiple seasons per player; aggregate to single row
# (the features are already decay-weighted at end-of-season, so for all-time SPM
# we use the most recent season's estimates per player)
player_stats <- skill_features %>%
  group_by(player_id) %>%
  slice_max(season_end_year, n = 1, with_ties = FALSE) %>%
  ungroup()

cat("Unique players for SPM:", nrow(player_stats), "\n")

# Attach each player's league in the season the features come from, so
# fit_spm_opta(league_fe = TRUE) has something to key on. 02_skill_features.rds
# carries no league/competition column at all -- only season_end_year -- so
# without this join the league_fe argument silently no-ops.
#
# Why a league term belongs here (panna#229 / #220): SPM maps per-90 box rates
# onto RAPM. RAPM is already opponent-adjusted at PLAYER level (rapm_matrix.R
# builds playerX_off / playerX_def columns with two rows per splint) and
# league-season centred; the box rates it is regressed on are neither. What
# survives is residual stat inflation -- the same per-90 line means less in a
# weaker league. Measured 2026-09-02 on 22,847 players: the fitted league effect
# spans 0.96 SD of RAPM end to end, worth ~3.3% RMSE, and held out at -1.54%
# RMSE across 5 of 5 random splits (p = 0.0024). Without it Saudi Arabia
# supplied 5 of SPM's top 20, as many as the Bundesliga (EPL 9 / Saudi 2 after).
#
# The league is the player's MODAL competition by minutes in that season, taken
# from match stats rather than guessed, and joined on (player_id,
# season_end_year) so it matches the exact season the features describe.
ms_path <- file.path(cache_dir, "01_match_stats.rds")
if (file.exists(ms_path)) {
  .ms <- data.table::as.data.table(readRDS(ms_path))
  .ms[, season_end_year := as.integer(extract_season_end_year(season))]
  .ms <- .ms[!is.na(season_end_year) & !is.na(total_minutes) & total_minutes > 0]
  .lg <- .ms[, .(mins = sum(as.numeric(total_minutes), na.rm = TRUE)),
             by = .(player_id, season_end_year, competition)]
  .lg <- .lg[order(-mins)][, .SD[1L], by = .(player_id, season_end_year)]
  player_stats <- merge(player_stats,
                        as.data.frame(.lg[, .(player_id, season_end_year, competition)]),
                        by = c("player_id", "season_end_year"), all.x = TRUE)
  cat(sprintf("Attached league for %.1f%% of players (%d competitions)\n",
              100 * mean(!is.na(player_stats$competition)),
              length(unique(stats::na.omit(player_stats$competition)))))
  rm(.ms, .lg)
} else {
  cat("01_match_stats.rds absent - no league column; league_fe will no-op\n")
}

# Ensure required columns exist
if (!"player_name" %in% names(player_stats)) {
  player_stats$player_name <- player_stats$player_id
}

# Ensure mins_per_90 exists (needed by fit_spm_model weight logic)
if (!"mins_per_90" %in% names(player_stats)) {
  player_stats$mins_per_90 <- player_stats$total_minutes / 90
}

# Optional on-ball EPR join (panna#619 Unified Unconstrained Prior).
# Mirrors fit_expanding_skill_spm(): 0-imputation + has_epr indicator so
# players without EPR coverage are scored cleanly rather than dropped.
epr_weekly_path <- file.path(opta_data_dir(), "opta_epr_weekly.parquet")
used_epr <- FALSE
if (isTRUE(spm_use_epr)) {
  if (file.exists(epr_weekly_path)) {
    epr_live <- .load_epr_asof_duckdb(epr_weekly_path, max_date = rapm_anchor_date)
    if (!is.null(epr_live) && nrow(epr_live) > 0L) {
      ps_dt <- data.table::as.data.table(player_stats)
      ps_dt[, player_id := as.character(player_id)]
      for (.ec in intersect(c("epr_offensive", "epr_defensive", "has_epr"), names(ps_dt))) {
        ps_dt[, (.ec) := NULL]
      }
      ps_dt <- merge(ps_dt, data.table::as.data.table(epr_live), by = "player_id", all.x = TRUE)
      ps_dt[, `:=`(
        has_epr = as.numeric(is.finite(epr_offensive) & is.finite(epr_defensive)),
        epr_offensive = data.table::fifelse(is.finite(epr_offensive), epr_offensive, 0),
        epr_defensive = data.table::fifelse(is.finite(epr_defensive), epr_defensive, 0)
      )]
      player_stats <- as.data.frame(ps_dt)
      used_epr <- TRUE
      cat(sprintf("Attached on-ball EPR for %.1f%% of players (%d / %d; anchor %s)\n",
                  100 * mean(player_stats$has_epr > 0), sum(player_stats$has_epr > 0),
                  nrow(player_stats), as.character(rapm_anchor_date %||% "latest")))
      rm(epr_live, ps_dt)
    } else {
      cli::cli_warn("spm_use_epr = TRUE but {.file {epr_weekly_path}} returned 0 rows -- proceeding without EPR.")
    }
  } else {
    cli::cli_warn("spm_use_epr = TRUE but {.file {epr_weekly_path}} is missing -- proceeding without EPR.")
  }
}

# Join with RAPM for training
spm_train_data <- player_stats %>%
  inner_join(
    rapm_ratings %>% select(player_id, rapm, offense, defense),
    by = "player_id"
  )

cat("Players for SPM training:", nrow(spm_train_data), "\n")
cat(sprintf("  Match rate: %.1f%% of skill features matched RAPM ratings\n",
            100 * nrow(spm_train_data) / nrow(player_stats)))

if (nrow(spm_train_data) == 0) {
  stop(sprintf(
    "Zero players matched. player_id class: skills=%s (e.g. '%s'), RAPM=%s (e.g. '%s'). Likely a type mismatch.",
    class(player_stats$player_id), player_stats$player_id[1],
    class(rapm_ratings$player_id), rapm_ratings$player_id[1]
  ))
}
if (nrow(spm_train_data) < 100) {
  stop("Too few players for SPM training. Check RAPM/skill feature overlap.")
}

# 5. Fit Elastic Net SPM ----

cat("\n=== Fitting Skill-Based Elastic Net SPM ===\n")

spm_glmnet <- fit_spm_opta(
  spm_train_data,
  alpha = 0.5,
  nfolds = 10,
  weight_by_minutes = TRUE,
  weight_transform = "sqrt",
  league_fe = spm_league_fe
)

# 6. Fit XGBoost SPM ----

cat("\n=== Fitting Skill-Based XGBoost SPM ===\n")

spm_xgb <- fit_spm_xgb(
  spm_train_data,
  nfolds = 10,
  max_depth = 4,
  eta = 0.02,
  subsample = 0.8,
  colsample_bytree = 0.8,
  nrounds = 1000,
  early_stopping_rounds = 20,
  weight_by_minutes = TRUE,
  weight_transform = "sqrt",
  verbose = 0
)

# 7. Model Comparison ----

cat("\n=== Model Comparison ===\n")

cv_rmse_glmnet <- sqrt(spm_glmnet$cvm[spm_glmnet$lambda == spm_glmnet$lambda.min])
cv_rmse_xgb <- spm_xgb$best_cv_rmse

cat(sprintf("Cross-Validation RMSE:\n"))
cat(sprintf("  Elastic Net: %.4f\n", cv_rmse_glmnet))
cat(sprintf("  XGBoost:     %.4f\n", cv_rmse_xgb))

# Get predictions
spm_ratings_glmnet <- calculate_spm_ratings(player_stats, spm_glmnet)
spm_ratings_xgb <- calculate_spm_ratings_xgb(player_stats, spm_xgb)

# Free memory
rm(spm_ratings_glmnet, spm_ratings_xgb); gc(verbose = FALSE)

# 8. Create 50/50 Blend ----

cat("\n=== Creating 50/50 Blend ===\n")

spm_ratings_blend <- calculate_spm_blend(player_stats, spm_glmnet, spm_xgb, weight_glmnet = SPM_BLEND_WEIGHT_GLMNET)
cat("Blended SPM ratings:", nrow(spm_ratings_blend), "players\n")

# Evaluate correlation with RAPM
blend_eval <- spm_ratings_blend %>%
  inner_join(rapm_ratings %>% select(player_id, rapm), by = "player_id")

if (nrow(blend_eval) > 0) {
  cat("\nCorrelation with RAPM:\n")
  cat(sprintf("  Elastic Net: %.3f\n", cor(blend_eval$spm_glmnet, blend_eval$rapm)))
  cat(sprintf("  XGBoost:     %.3f\n", cor(blend_eval$spm_xgb, blend_eval$rapm)))
  cat(sprintf("  50/50 Blend: %.3f\n", cor(blend_eval$spm, blend_eval$rapm)))
} else {
  cat("\n  WARNING: 0 players matched for RAPM correlation eval\n")
}

# Compare with raw-stat SPM if available
opta_spm_path <- file.path(opta_cache_dir, "05_spm.rds")
if (file.exists(opta_spm_path)) {
  opta_spm <- readRDS(opta_spm_path)
  raw_eval <- opta_spm$spm_ratings %>%
    inner_join(rapm_ratings %>% select(player_id, rapm), by = "player_id")
  if (nrow(raw_eval) > 0 && nrow(blend_eval) > 0) {
    raw_corr <- cor(raw_eval$spm, raw_eval$rapm)
    skill_corr <- cor(blend_eval$spm, blend_eval$rapm)
    cat(sprintf("\n*** Skill-based vs Raw-stat SPM ***\n"))
    cat(sprintf("  Raw-stat SPM  r(RAPM): %.3f\n", raw_corr))
    cat(sprintf("  Skill SPM     r(RAPM): %.3f\n", skill_corr))
    cat(sprintf("  Improvement:           %+.3f\n", skill_corr - raw_corr))
  }
}

# 9. Validate ----

cat("\n=== Validation ===\n")
val_blend <- validate_spm_prediction(
  spm_ratings_blend %>% select(-spm_glmnet, -spm_xgb),
  rapm_ratings
)

cat("\n=== SPM Feature Importance (Top 20) ===\n")
importance <- get_spm_feature_importance(spm_glmnet, n = 20)
print(importance)

# 10. Fit O/D Models ----

cat("\n=== Fitting Separate Offense/Defense SPM ===\n")

# Offense
offense_train <- spm_train_data %>% mutate(rapm = offense)

# Column sets live in ONE place (R/spm_opta.R) shared with the expanding-window
# as-of fit (R/spm_asof.R's fit_expanding_skill_spm()) so the two can never
# drift apart. Under panna#619 (spm_unified_features = TRUE), BOTH offense and
# defense use the full unified predictor set (.spm_unified_predictor_cols():
# offense + defense + xMetrics + 4-pillar GK + position dummies + optional EPR)
# without hand-splitting or hard defense sign constraints.
if (isTRUE(spm_unified_features)) {
  offense_cols <- .spm_unified_predictor_cols(spm_train_data, include_epr = used_epr)
} else {
  offense_cols <- .skill_spm_offense_cols(spm_train_data)
}

# LEAGUE FIXED EFFECTS ON THE O/D MODELS (panna#257).
#
# `spm_league_fe` reaches fit_spm_opta() at the combined-model call above, but
# NOTHING downstream uses that model. The prior xRAPM/panna actually shrink
# toward is built from `offense_spm_ratings` / `defense_spm_ratings`, and those
# come from fit_spm_model() below -- which has no `league_fe` argument at all.
# So the flag was wired to the one model nobody reads, and the shipped prior was
# league-blind: verified directly, 44 features and zero `lg_` dummies.
#
# Measured consequence (2026-09-15): against decay-weighted RAPM the prior
# over-rates Saudi +0.280 and MLS +0.221 -- the two leagues
# docs/reference/RATING_CALIBRATION.md names as most under-discounted -- and it
# lifts T. Müller from 6th on the data to 2nd, which is what put a
# Vancouver-era Müller top of panna overall.
#
# fit_spm_model() has no league_fe, but it does take `penalty_factor`, so the
# dummies go in as ordinary predictors with penalty 0. That is exactly what
# fit_spm_opta() does internally (R/spm_opta.R: `unpenalized_cols`) -- controls,
# not skills, and elastic net would otherwise shrink them away precisely in the
# thin leagues where they matter most.
#
# Built ONCE here and shared by both halves so offence and defence can never key
# on different league levels.
lg_cols <- character(0)
if (isTRUE(spm_league_fe)) {
  .dm <- .spm_league_dummies(spm_train_data, levels = NULL, min_n = 50)
  if (length(.dm$cols) == 0) {
    cli::cli_abort(c(
      "spm_league_fe = TRUE but no usable league column on spm_train_data.",
      "x" = "Fitting without it would silently ship a league-blind prior again.",
      "i" = "Check the competition join above (needs 01_match_stats.rds)."
    ))
  }
  lg_cols <- .dm$cols
  lg_levels <- .dm$levels      # keep the REAL levels: cols go through make.names(),
                               # so sub("^lg_","",cols) does not round-trip
                               # ("Ligue 1" -> "lg_Ligue.1" -> "Ligue.1"), which
                               # would silently build all-zero dummies.
  spm_train_data <- .dm$data
  offense_train  <- .spm_league_dummies(offense_train, levels = .dm$levels)$data
  # SCORING frame needs the identical columns on the identical levels, or the
  # predict step silently drops them and serves a league-blind rating from a
  # league-aware model -- the train/serve skew this repo has been bitten by
  # before (see reference_train_serve_skew_source_tables).
  player_stats <- .spm_league_dummies(player_stats, levels = .dm$levels)$data
  stopifnot(all(lg_cols %in% names(player_stats)),
            all(lg_cols %in% names(offense_train)))
  cat(sprintf("League FE: %d levels (reference held out), unpenalized\n",
              length(.dm$levels)))
}
.pf <- function(cols) if (!length(lg_cols)) NULL else
  as.numeric(!(cols %in% lg_cols))   # 0 = unpenalized control, 1 = penalized skill
offense_cols <- c(offense_cols, lg_cols)

cat("\n--- Offense Elastic Net ---\n")
offense_spm_glmnet <- fit_spm_model(offense_train, predictor_cols = offense_cols,
                                     alpha = 0.5, nfolds = 10, weight_by_minutes = TRUE,
                                     penalty_factor = .pf(offense_cols))

cat("\n--- Offense XGBoost ---\n")
offense_spm_xgb <- fit_spm_xgb(offense_train, predictor_cols = offense_cols,
                                 nfolds = 10, max_depth = 4, eta = 0.02,
                                 nrounds = 1000, early_stopping_rounds = 20,
                                 weight_by_minutes = TRUE, weight_transform = "sqrt",
                                 verbose = 0)

# Defense
defense_train <- spm_train_data %>% mutate(rapm = defense)

if (isTRUE(spm_unified_features)) {
  defense_cols <- .spm_unified_predictor_cols(spm_train_data, include_epr = used_epr)
} else {
  defense_cols <- .skill_spm_defense_cols(spm_train_data)
}
# Same league dummies as the offence half, on the same levels (built above).
if (length(lg_cols)) {
  defense_train <- .spm_league_dummies(defense_train, levels = lg_levels)$data
  defense_cols  <- c(defense_cols, lg_cols)
}

cat("\n--- Defense Elastic Net ---\n")
if (isTRUE(spm_sign_constraints)) {
  # Legacy directional sign constraints (opt-in via spm_sign_constraints = TRUE
  # or spm_unified_features = FALSE). sign convention: defense positive = good.
  defense_constraints <- .skill_spm_defense_constraints()
  def_lower <- setNames(rep(0, length(defense_constraints$good)), defense_constraints$good)
  def_upper <- setNames(rep(0, length(defense_constraints$bad)),  defense_constraints$bad)
} else {
  def_lower <- NULL
  def_upper <- NULL
}

defense_spm_glmnet <- fit_spm_model(defense_train, predictor_cols = defense_cols,
                                     alpha = 0.5, nfolds = 10, weight_by_minutes = TRUE,
                                     lower_limits = def_lower,
                                     upper_limits = def_upper,
                                     penalty_factor = .pf(defense_cols))

cat("\n--- Defense XGBoost ---\n")
defense_spm_xgb <- fit_spm_xgb(defense_train, predictor_cols = defense_cols,
                                 nfolds = 10, max_depth = 4, eta = 0.02,
                                 nrounds = 1000, early_stopping_rounds = 20,
                                 weight_by_minutes = TRUE, weight_transform = "sqrt",
                                 verbose = 0)

# O/D Predictions — carry each player's last-active season/date alongside their
# prior so downstream consumers (fit_career_rapm() / decay_prior_by_inactivity())
# can decay frozen priors toward 0 over elapsed inactivity rather than pinning
# retired players at their final season's skill-SPM forever.
.meta_cols <- intersect(c("player_id", "season_end_year", "date"), names(player_stats))
.prior_meta <- player_stats[, .meta_cols, drop = FALSE]
if ("date" %in% names(.prior_meta)) {
  names(.prior_meta)[names(.prior_meta) == "date"] <- "last_date"
}

offense_glmnet_pred <- calculate_spm_ratings(player_stats, offense_spm_glmnet)
offense_xgb_pred <- calculate_spm_ratings_xgb(player_stats, offense_spm_xgb)
offense_spm_ratings <- offense_glmnet_pred %>%
  rename(off_glmnet = spm) %>%
  inner_join(offense_xgb_pred %>% select(player_id, off_xgb = spm), by = "player_id") %>%
  left_join(.prior_meta, by = "player_id") %>%
  mutate(offense_spm = 0.5 * off_glmnet + 0.5 * off_xgb)

defense_glmnet_pred <- calculate_spm_ratings(player_stats, defense_spm_glmnet)
defense_xgb_pred <- calculate_spm_ratings_xgb(player_stats, defense_spm_xgb)
defense_spm_ratings <- defense_glmnet_pred %>%
  rename(def_glmnet = spm) %>%
  inner_join(defense_xgb_pred %>% select(player_id, def_xgb = spm), by = "player_id") %>%
  left_join(.prior_meta, by = "player_id") %>%
  mutate(defense_spm = 0.5 * def_glmnet + 0.5 * def_xgb)

cat("Offense SPM predictions:", nrow(offense_spm_ratings), "\n")
cat("Defense SPM predictions:", nrow(defense_spm_ratings), "\n")

# Free memory
rm(offense_glmnet_pred, offense_xgb_pred, defense_glmnet_pred, defense_xgb_pred)
rm(offense_train, defense_train, spm_train_data); gc(verbose = FALSE)

# 11. Save ----

cat("\n=== Saving Results ===\n")

spm_results <- list(
  spm_glmnet = spm_glmnet,
  spm_xgb = spm_xgb,
  offense_spm_glmnet = offense_spm_glmnet,
  offense_spm_xgb = offense_spm_xgb,
  defense_spm_glmnet = defense_spm_glmnet,
  defense_spm_xgb = defense_spm_xgb,
  spm_ratings = spm_ratings_blend,
  offense_spm_ratings = offense_spm_ratings,
  defense_spm_ratings = defense_spm_ratings,
  player_stats = player_stats,
  importance = importance,
  validation = val_blend,
  model_comparison = list(
    cv_rmse_glmnet = cv_rmse_glmnet,
    cv_rmse_xgb = cv_rmse_xgb,
    blend_weight = 0.5
  ),
  unified_features = isTRUE(spm_unified_features),
  sign_constraints = isTRUE(spm_sign_constraints),
  used_epr = used_epr,
  # Read by .assert_skill_spm_sign_convention() (panna#257).
  sign_convention = CAREER_PANNA_SIGN_CONVENTION
)

saveRDS(spm_results, file.path(cache_dir, "03_skill_spm.rds"))
cat("Saved to cache-skills/03_skill_spm.rds\n")

# 12. Expanding-Window Skill-SPM (as-of consumers) ----
#
# FABLE-ASOF-EXPERIMENTS.md sec 4: the all-history fit above is trained on
# skill features + pooled RAPM through the PRESENT -- hindsight for anything
# claiming point-in-time semantics. This section builds ONE skill-SPM weight
# set per reference year Y, trained ONLY on seasons < Y (features AND the
# pooled RAPM target it's fit against), for 09b_career_panna_asof.R to select
# by snapshot date. Sibling artifact (03_skill_spm_asof.rds) — leaves
# 03_skill_spm.rds and every consumer of it (steps 04-09, all retrospective
# seasonal/career outputs) untouched; sec 3 found those only need relabeling.
#
# Resumable + checkpointed after every year: completed years are cached and
# never refit ("freezing", sec 4 point 3) — a regular pipeline run only fits
# whatever new season just completed (~6-7 min, measured). The one-time
# historical backfill (~13 years) is ~1.5h — run standalone, not as part of
# the scheduled GHA skills pipeline.

build_skill_spm_asof <- if (exists("build_skill_spm_asof")) build_skill_spm_asof else TRUE

if (build_skill_spm_asof) {
  cat("\n=== Expanding-Window Skill-SPM (as-of consumers) ===\n")

  skill_spm_asof_path <- if (exists("skill_spm_asof_path")) skill_spm_asof_path else
    file.path(cache_dir, "03_skill_spm_asof.rds")
  asof_resume <- if (exists("asof_resume")) asof_resume else TRUE
  asof_nfolds <- if (exists("asof_nfolds")) asof_nfolds else 5
  asof_lambda_formula <- if (exists("asof_lambda_formula")) asof_lambda_formula else
    rapm_lambda_from_n
  # Decay on each cutoff year's pooled RAPM target, as 04c_rapm_decayed.R does for
  # the live prior (panna#257). On by default at 365 days since 2026-10-19 (Pete):
  # the predictions backtest in pannaverse docs/plans/DECAY-PORT-ASOF-PRIOR.md
  # was a measured null (log loss +0.00096, noise floor +0.00099), and it fixes
  # past-peak players in the snapshots (Mueller 2nd -> 9th in Oct 2026). Set NULL
  # for the old undecayed target. Plain exists(): a driver global must reach it.
  asof_target_halflife_days <- if (exists("asof_target_halflife_days")) asof_target_halflife_days else 365
  cat(sprintf("  target decay: %s\n", if (is.null(asof_target_halflife_days)) "none" else
    sprintf("half-life %s days", asof_target_halflife_days)))

  all_years <- sort(unique(skill_features$season_end_year))
  # The earliest year has no prior seasons to train on — skip it. 09b's
  # burn-in for pre-coverage dates falls back to the earliest year that DOES
  # get a model here (sec 4: "pool ... labeled retrospective, or accept
  # noisier early weights").
  reference_years <- if (exists("asof_reference_years")) asof_reference_years else all_years[-1]

  skill_spm_asof <- list()
  if (isTRUE(asof_resume) && file.exists(skill_spm_asof_path)) {
    skill_spm_asof <- readRDS(skill_spm_asof_path)
    cat(sprintf("  resume: %d cutoff-year models already in %s\n",
                length(skill_spm_asof), basename(skill_spm_asof_path)))
    # Resumed years are never refit, so an untagged (pre-2026-09-04) year would
    # sit in the file forever beside correctly-signed new ones (panna#257).
    for (.y in names(skill_spm_asof))
      .assert_skill_spm_sign_convention(skill_spm_asof[[.y]],
                                        sprintf("%s, cutoff year %s", basename(skill_spm_asof_path), .y))
    # Same reason for the target decay and Unified Unconstrained mode: a file
    # must not mix decayed/undecayed or legacy-split/unified cutoff years.
    # Untagged years predate the knobs (undecayed, unified_features = FALSE,
    # sign_constraints = TRUE).
    for (.y in names(skill_spm_asof)) {
      .hl <- skill_spm_asof[[.y]]$target_halflife_days
      if (!identical(as.numeric(.hl %||% NA), as.numeric(asof_target_halflife_days %||% NA))) {
        stop(sprintf(paste0("%s cutoff year %s was fitted with target half-life %s, but this run uses %s. ",
                            "Set asof_resume <- FALSE to refit every year."),
                     basename(skill_spm_asof_path), .y, .hl %||% "none", asof_target_halflife_days %||% "none"),
             call. = FALSE)
      }
      .uf <- isTRUE(skill_spm_asof[[.y]]$unified_features)
      .sc <- if (is.null(skill_spm_asof[[.y]]$sign_constraints)) TRUE else isTRUE(skill_spm_asof[[.y]]$sign_constraints)
      if (!identical(.uf, isTRUE(spm_unified_features)) || !identical(.sc, isTRUE(spm_sign_constraints))) {
        stop(sprintf(paste0("%s cutoff year %s was fitted with unified_features=%s/sign_constraints=%s, ",
                            "but this run uses unified_features=%s/sign_constraints=%s. ",
                            "Set asof_resume <- FALSE (or refit_asof_prior=true in workflow_dispatch) to refit every year."),
                     basename(skill_spm_asof_path), .y, .uf, .sc,
                     isTRUE(spm_unified_features), isTRUE(spm_sign_constraints)),
             call. = FALSE)
      }
    }
  }

  todo_years <- reference_years[!as.character(reference_years) %in% names(skill_spm_asof)]
  cat(sprintf("  %d cutoff years to fit: %s\n", length(todo_years),
              paste(todo_years, collapse = ", ")))

  if (length(todo_years) > 0) {
    r4 <- readRDS(file.path(opta_cache_dir, "04_rapm.rds"))
    pooled_rapm_data <- r4$rapm_data
    rm(r4); gc(verbose = FALSE)

    splints03 <- readRDS(file.path(opta_cache_dir, "03_splints.rds"))
    splint_season_map <- splints03$splints[, c("splint_id", "season_end_year", "match_id")]
    rm(splints03); gc(verbose = FALSE)
    if (!is.null(asof_target_halflife_days)) {
      .fx_path <- file.path(opta_data_dir(), "opta_fixtures.parquet")   # honours PANNADATA_DIR on GHA
      if (!file.exists(.fx_path)) stop("Target decay needs match dates: missing ", .fx_path, call. = FALSE)
      .fx <- data.table::as.data.table(arrow::read_parquet(.fx_path, col_select = c("match_id", "match_date")))
      .fx <- unique(.fx[!is.na(match_date), .(match_id, match_date = as.Date(match_date))], by = "match_id")
      splint_season_map <- merge(data.table::as.data.table(splint_season_map), .fx, by = "match_id", all.x = TRUE)
      cat(sprintf("  match dates joined for %.1f%% of %d splints\n",
                  100 * mean(!is.na(splint_season_map$match_date)), nrow(splint_season_map)))
      rm(.fx)
    }

    for (Y in todo_years) {
      cat(sprintf("\n--- cutoff_year %d (train on seasons < %d) ---\n", Y, Y))
      t0 <- Sys.time()

      pooled_fit <- fit_expanding_pooled_rapm(
        pooled_rapm_data, splint_season_map, cutoff_year = Y,
        lambda_formula = asof_lambda_formula, nfolds = asof_nfolds, seed = 20260710L,
        halflife_days = asof_target_halflife_days
      )
      if (is.null(pooled_fit)) next

      epr_cut <- NULL
      if (isTRUE(spm_use_epr) && file.exists(epr_weekly_path)) {
        epr_max_d <- if (!is.null(pooled_fit$anchor_date) && !is.na(pooled_fit$anchor_date)) {
          pooled_fit$anchor_date
        } else {
          as.Date(sprintf("%d-06-30", as.integer(Y) - 1L))
        }
        epr_cut <- .load_epr_asof_duckdb(epr_weekly_path, max_date = epr_max_d)
      }

      skill_fit <- fit_expanding_skill_spm(
        skill_features, pooled_fit$ratings, cutoff_year = Y, nfolds = asof_nfolds,
        unified_features = spm_unified_features,
        sign_constraints = spm_sign_constraints,
        epr_asof = epr_cut
      )
      if (is.null(skill_fit)) next
      skill_fit$target_halflife_days <- asof_target_halflife_days
      skill_fit$target_anchor_date <- pooled_fit$anchor_date

      skill_spm_asof[[as.character(Y)]] <- skill_fit
      saveRDS(skill_spm_asof, skill_spm_asof_path)  # checkpoint after every year
      cat(sprintf("  cutoff_year %d done in %.1f min (n_train=%d, pooled n_obs=%d, lambda.min=%.5f)\n",
                  Y, as.numeric(difftime(Sys.time(), t0, units = "mins")),
                  skill_fit$n_train, pooled_fit$n_obs, pooled_fit$lambda_min))
      gc(verbose = FALSE)
    }
    rm(pooled_rapm_data, splint_season_map); gc(verbose = FALSE)
  }

  cat(sprintf("\nSaved %d expanding-window skill-SPM models to %s\n",
              length(skill_spm_asof), basename(skill_spm_asof_path)))
} else {
  cat("\n(skipping expanding-window skill-SPM — build_skill_spm_asof = FALSE)\n")
}

cat("\n=== COMPLETE ===\n")
