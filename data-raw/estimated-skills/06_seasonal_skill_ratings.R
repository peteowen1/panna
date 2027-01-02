# 06_seasonal_skill_ratings.R
# Fit seasonal RAPM with skill-based SPM prior → seasonal skill-based xRAPM
#
# For each season, computes skill-based SPM predictions using the pre-trained
# skill SPM models (from step 03), then uses those as Bayesian priors for
# seasonal RAPM fitting. Produces output matching cache-opta/07_seasonal_ratings.rds
# so match predictions can swap in skill-based ratings.

# 1. Setup ----

library(dplyr)
devtools::load_all()

# 2. Configuration ----

cache_dir <- file.path("data-raw", "cache-skills")
opta_cache_dir <- file.path("data-raw", "cache-opta")
seasonal_lambda <- "min"

cat(sprintf("Using lambda = %s for seasonal ratings\n", seasonal_lambda))

# Within-position normalization (panna#449): compute weighted_90s-weighted
# role8 means directly from each season's decayed/shrunk skills ("self"),
# avoiding raw-vs-shrunk scale bias and broken/zero era cells in external CSVs.
# Set position_normalize <- FALSE before sourcing to disable.
.psr_position_means <- if (exists("position_normalize") && !isTRUE(position_normalize)) {
  NULL
} else "self"

# extract_season_end_year() is defined in R/utils.R

# 3. Load Data ----

cat("\n=== Loading Data ===\n")

# Splints for seasonal RAPM fitting
splint_data <- readRDS(file.path(opta_cache_dir, "03_splints.rds"))

# Skill features (per player-season from step 02)
skill_features <- readRDS(file.path(cache_dir, "02_skill_features.rds"))

# Computed ONCE here, on the full multi-season population, and passed into
# every compute_player_psr() call below (per-season) instead of letting it
# recompute .detect_gk_rows() fresh on each season's slice. The majority vote
# is NOT scope-invariant -- see compute_player_psv()'s is_gk roxygen (R/psr.R)
# and panna PR #250 -- a player with few total rows can get a different GK
# classification depending on how much of their history a given call sees.
skill_features[, .is_gk_full := .detect_gk_rows(skill_features)]

# 01_match_stats is ~2.1-2.5M rows x 421 columns (7-8 GB); the two lookups below
# need ten of those columns. Both used to read the whole file AND wrap it in
# as.data.table(), which deep-copies an already-data.table object, so this step
# held two full copies (stage 06 peak 14.8 GB on run 43500764784, and an OOM on
# the 16 GB runner once #470 grew the table, run 43686444673). Read it once, keep
# only those columns, free the rest before anything else is built.
ms_narrow <- local({
  x <- readRDS(file.path(cache_dir, "01_match_stats.rds"))
  keep <- intersect(c("player_id", "season", "season_end_year", "match_date", "competition",
                      "league", "total_minutes", "minutes_played", "position", "position_side"),
                    names(x))
  x <- if (data.table::is.data.table(x)) x[, keep, with = FALSE] else
         data.table::as.data.table(x[, keep, drop = FALSE])
  x
})
invisible(gc(verbose = FALSE))
message(sprintf("  01_match_stats narrowed to %d columns x %d rows for the role8 and league lookups",
                ncol(ms_narrow), nrow(ms_narrow)))

# Finer (role8) normalization role. `02_skill_features` carries only the BROAD
# `primary_position` -- already collapsed to GK/DEF/MID/FWD -- so the finer
# bucket has to come from `01_match_stats`, joined on (player_id,
# season_end_year). Keyed on the SEASON, not the career: a full-back who moves
# to centre-back should change bucket between seasons, which a career-wide mode
# would flatten. season_end_year comes from the season LABEL via
# extract_season_end_year(), never from match_date -- three label formats share
# one end year. Only consumed when the means artifact is keyed on role8.
skill_features[, .role8_full := local({
  msr <- data.table::copy(ms_narrow)
  if (!"season_end_year" %in% names(msr)) {
    msr[, season_end_year := as.integer(extract_season_end_year(season))]
  }
  r8 <- .role16_to_role8(classify_role(msr$position, msr$position_side))
  mins <- as.numeric(msr$total_minutes); mins[is.na(mins)] <- 0
  tab <- data.table::data.table(player_id = msr$player_id,
                                season_end_year = msr$season_end_year,
                                role8 = r8, mins = mins)[
    role8 != "OTHER" & !is.na(season_end_year)]
  tab <- tab[, .(mins = sum(mins)), by = .(player_id, season_end_year, role8)]
  data.table::setorder(tab, player_id, season_end_year, -mins)
  lut <- tab[, .SD[1L], by = .(player_id, season_end_year)][
    , .(player_id, season_end_year, role8)]
  key <- paste(skill_features$player_id, skill_features$season_end_year)
  out <- lut$role8[match(key, paste(lut$player_id, lut$season_end_year))]
  out[is.na(out)] <- "OTHER"
  out
})]
cat(sprintf("  role8 resolved for %.1f%% of player-seasons\n",
            100 * mean(skill_features$.role8_full != "OTHER")))

# Skill SPM models (from step 03)
spm_results <- readRDS(file.path(cache_dir, "03_skill_spm.rds"))

cat("Splints:", nrow(splint_data$splints), "\n")
cat("Skill feature rows:", nrow(skill_features), "\n")

# Primary league per player-season -- used in section 6c to ATTACH each player's
# league to the seasonal PSR table so the network league offsets can be joined
# (the offsets themselves are estimated from per-game game logs, not this).
# Seasonal PSR is one row per player-season with no per-game league, so we take
# the league where the player logged the most minutes. Kept as a standalone
# lookup so it survives the skill_features rm() before section 6c.
psr_primary_league <- local({
  ms <- data.table::copy(ms_narrow)
  lg_col <- if ("competition" %in% names(ms)) "competition" else
            if ("league" %in% names(ms)) "league" else NULL
  m_col  <- if ("total_minutes" %in% names(ms)) "total_minutes" else
            if ("minutes_played" %in% names(ms)) "minutes_played" else NULL
  if (is.null(lg_col) || is.null(m_col)) {
    warning("01_match_stats lacks competition/minutes; PSR league offsets disabled.",
            call. = FALSE)
    return(NULL)
  }
  if (!"season_end_year" %in% names(ms)) {
    if ("season" %in% names(ms)) {
      ms[, season_end_year := as.integer(extract_season_end_year(season))]
    } else {
      d <- as.Date(ms$match_date)
      ms[, season_end_year := data.table::fifelse(
        data.table::month(d) >= 7L, data.table::year(d) + 1L, data.table::year(d))]
    }
  }
  pl <- ms[!is.na(get(lg_col)) & !is.na(season_end_year),
           .(mins = sum(as.numeric(get(m_col)), na.rm = TRUE)),
           by = c("player_id", "season_end_year", lg_col)]
  data.table::setnames(pl, lg_col, "league")
  # DOMESTIC ONLY. The league offset prices "the league a player plays in",
  # which must be a domestic competition -- a cross-league cup is where leagues
  # MEET, not one a player belongs to. Taking the plain max-minutes competition
  # assigned a continental comp to 19.1% of player-seasons (24,613 of 128,589:
  # UEL 9,062, Conference 6,770, CAF_CL 3,438, UCL 2,724), because players from
  # UNRATED domestic leagues (Norway, Czechia, Japan ...) appear only in
  # European competition, so that became their "league". They were then priced
  # with the UEL/UCL offset. Adding PANNA_BRIDGE_LEAGUES to this pipeline would
  # have extended the same fault to South American and Asian players.
  #
  # Players with no domestic competition in the data get league = NA and are
  # left un-offset by apply_psr_league_offsets(), which is honest: we cannot
  # price a league we do not observe. Previously they silently received a
  # continental offset instead.
  n_before <- data.table::uniqueN(pl[, .(player_id, season_end_year)])
  # PANNA_DOMESTIC_LEAGUES is coded ("ENG"), but `league` here is whatever
  # lg_col resolved to -- "competition" (display names like "EPL") when
  # present, which it is for every real match_stats cache. Comparing coded
  # constants straight against display-name values matches almost nothing
  # (only the handful where code == display name, e.g. "MLS"): this dropped
  # 142,014 of 149,784 player-seasons (95%) instead of the intended ~19%
  # (24,613) on the first run of this filter. Translate the codes to
  # display names via the same to_opta_league() mapping
  # compute_psr_league_offsets() uses, so both sides speak the same
  # vocabulary regardless of which column lg_col picked.
  domestic_lookup <- if (identical(lg_col, "competition")) {
    vapply(PANNA_DOMESTIC_LEAGUES, function(l)
      tryCatch(to_opta_league(l), error = function(e) l), character(1))
  } else {
    PANNA_DOMESTIC_LEAGUES
  }
  pl <- pl[league %in% domestic_lookup]
  data.table::setorder(pl, player_id, season_end_year, -mins)
  pl <- pl[, .(league = league[1L]), by = .(player_id, season_end_year)]
  cat(sprintf("Primary league lookup: %d player-seasons, %d leagues (domestic only; %d dropped, no domestic comp observed)\n",
              nrow(pl), data.table::uniqueN(pl$league), n_before - nrow(pl)))
  pl
})
rm(ms_narrow); invisible(gc(verbose = FALSE))

# Filter bad xG data (same threshold as Opta pipeline)
filter_result <- filter_bad_xg_data(splint_data, zero_xg_threshold = ZERO_XG_THRESHOLD_OPTA, verbose = TRUE)
splint_data <- filter_result$splint_data

seasons <- sort(unique(splint_data$splints$season_end_year))
cat("\nAvailable seasons:", paste(seasons, collapse = ", "), "\n")

# 4. Load SPM Models ----

cat("\n=== Loading Skill SPM Models ===\n")
cat("Using 50/50 Elastic Net + XGBoost blend\n")

offense_spm_glmnet <- spm_results$offense_spm_glmnet
offense_spm_xgb <- spm_results$offense_spm_xgb
defense_spm_glmnet <- spm_results$defense_spm_glmnet
defense_spm_xgb <- spm_results$defense_spm_xgb

# Free memory
rm(spm_results); gc(verbose = FALSE)

required_models <- list(
  offense_spm_glmnet = offense_spm_glmnet,
  offense_spm_xgb = offense_spm_xgb,
  defense_spm_glmnet = defense_spm_glmnet,
  defense_spm_xgb = defense_spm_xgb
)

missing_models <- names(required_models)[sapply(required_models, is.null)]
if (length(missing_models) > 0) {
  stop(sprintf(
    "Missing required skill SPM models: %s\nRe-run 03_skill_spm.R to generate O/D models.",
    paste(missing_models, collapse = ", ")
  ))
}

# panna#619 Unified Unconstrained + EPR prior compatibility: if 03_skill_spm.rds
# was fitted with on-ball EPR predictors (epr_offensive, epr_defensive, has_epr),
# attach strictly as-of end-of-season EPR per (player_id, season_end_year) via
# DuckDB (low memory) so calculate_spm_ratings() has the exact predictor contract.
.spm_needs_epr <- any(c("epr_offensive", "epr_defensive", "has_epr") %in% c(
  offense_spm_glmnet$panna_metadata$predictor_cols %||% character(0),
  defense_spm_glmnet$panna_metadata$predictor_cols %||% character(0)
))
if (isTRUE(.spm_needs_epr)) {
  epr_weekly_path <- file.path(opta_data_dir(), "opta_epr_weekly.parquet")
  for (.ec in intersect(c("epr_offensive", "epr_defensive", "has_epr"), names(skill_features))) {
    skill_features[, (.ec) := NULL]
  }
  if (file.exists(epr_weekly_path)) {
    epr_by_season <- local({
      con <- DBI::dbConnect(duckdb::duckdb())
      on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
      p_norm <- normalizePath(epr_weekly_path, winslash = "/", mustWork = TRUE)
      max_sey <- max(seasons, na.rm = TRUE)
      data.table::rbindlist(lapply(seasons, function(sy) {
        w_date <- if (sy == max_sey) "" else sprintf("AND snapshot_date <= DATE '%d-06-30'", as.integer(sy))
        sql <- sprintf(
          "SELECT player_id, epr_offensive, epr_defensive
           FROM (
             SELECT player_id, epr_offensive, epr_defensive, snapshot_date,
                    ROW_NUMBER() OVER (PARTITION BY player_id ORDER BY snapshot_date DESC) AS rn
             FROM '%s'
             WHERE player_id IS NOT NULL %s
           ) WHERE rn = 1",
          p_norm, w_date
        )
        dt <- data.table::as.data.table(DBI::dbGetQuery(con, sql))
        if (!nrow(dt)) return(NULL)
        dt[, `:=`(player_id = as.character(player_id),
                  season_end_year = as.integer(sy),
                  epr_offensive = as.numeric(epr_offensive),
                  epr_defensive = as.numeric(epr_defensive))]
        dt
      }), use.names = TRUE, fill = TRUE)
    })
    if (!is.null(epr_by_season) && nrow(epr_by_season) > 0L) {
      skill_features[, player_id := as.character(player_id)]
      skill_features <- merge(skill_features, epr_by_season,
                              by = c("player_id", "season_end_year"), all.x = TRUE)
      skill_features[, `:=`(
        has_epr = as.numeric(is.finite(epr_offensive) & is.finite(epr_defensive)),
        epr_offensive = data.table::fifelse(is.finite(epr_offensive), epr_offensive, 0),
        epr_defensive = data.table::fifelse(is.finite(epr_defensive), epr_defensive, 0)
      )]
      cat(sprintf("Attached per-season EPR to skill_features: %.1f%% non-zero (%d seasons)\n",
                  100 * mean(skill_features$has_epr > 0), length(seasons)))
      rm(epr_by_season)
    } else {
      cli::cli_warn("03_skill_spm expects EPR but {.file {epr_weekly_path}} returned 0 rows -- 0-imputing EPR.")
      skill_features[, `:=`(epr_offensive = 0, epr_defensive = 0, has_epr = 0)]
    }
  } else {
    cli::cli_warn("03_skill_spm expects EPR but {.file {epr_weekly_path}} is missing -- 0-imputing EPR.")
    skill_features[, `:=`(epr_offensive = 0, epr_defensive = 0, has_epr = 0)]
  }
}

# 5. Define Season Processing Function ----

fit_season_skill_ratings <- function(splint_data, skill_features, season,
                                      offense_spm_glmnet, offense_spm_xgb,
                                      defense_spm_glmnet, defense_spm_xgb,
                                      min_minutes_spm = 200, min_minutes_rapm = 200) {
  cat(sprintf("\n--- Season %d ---\n", season))

  # Filter splints to this season
  season_splints <- splint_data$splints[splint_data$splints$season_end_year == season, ]
  season_splint_ids <- season_splints$splint_id
  season_players <- splint_data$players[splint_data$players$splint_id %in% season_splint_ids, ]

  season_splint_data <- list(
    splints = season_splints,
    players = season_players,
    match_info = splint_data$match_info
  )

  cat(sprintf("  Splints: %d, Player-splint records: %d\n",
              nrow(season_splints), nrow(season_players)))

  if (nrow(season_splints) < 100) {
    warning(sprintf("Season %d has only %d splints, skipping", season, nrow(season_splints)))
    return(NULL)
  }

  # Get skill features for this season
  season_skills <- skill_features[skill_features$season_end_year == season, ]

  cat(sprintf("  Players with skill features: %d\n", nrow(season_skills)))

  if (nrow(season_skills) == 0) {
    warning(sprintf("Season %d has no skill features, skipping", season))
    return(NULL)
  }

  # Ensure required columns for SPM prediction
  if (!"mins_per_90" %in% names(season_skills)) {
    season_skills$mins_per_90 <- season_skills$total_minutes / 90
  }

  # Ensure player_name and total_minutes exist for SPM model compatibility
  if (!"player_name" %in% names(season_skills)) {
    season_skills$player_name <- season_skills$player_id
  }
  if (!"total_minutes" %in% names(season_skills)) {
    season_skills$total_minutes <- 0
  }

  # Calculate season-specific SPM predictions using skill SPM models (blended)
  off_glmnet <- calculate_spm_ratings(season_skills, offense_spm_glmnet)
  off_xgb <- calculate_spm_ratings_xgb(season_skills, offense_spm_xgb)

  offense_spm_season <- off_glmnet %>%
    rename(off_glmnet = spm) %>%
    inner_join(off_xgb %>% select(player_id, off_xgb = spm), by = "player_id") %>%
    mutate(offense_spm = 0.5 * off_glmnet + 0.5 * off_xgb)

  def_glmnet <- calculate_spm_ratings(season_skills, defense_spm_glmnet)
  def_xgb <- calculate_spm_ratings_xgb(season_skills, defense_spm_xgb)

  defense_spm_season <- def_glmnet %>%
    rename(def_glmnet = spm) %>%
    inner_join(def_xgb %>% select(player_id, def_xgb = spm), by = "player_id") %>%
    mutate(defense_spm = 0.5 * def_glmnet + 0.5 * def_xgb)

  cat(sprintf("  Season SPM predictions: %d offense, %d defense\n",
              nrow(offense_spm_season), nrow(defense_spm_season)))

  # Create seasonal SPM ratings table
  seasonal_spm <- offense_spm_season %>%
    select(player_id, player_name, total_minutes, offense_spm) %>%
    inner_join(
      defense_spm_season %>% select(player_id, defense_spm),
      by = "player_id"
    ) %>%
    mutate(
      spm = offense_spm + defense_spm,  # defense_spm positive=good since 2026-09-04
      season_end_year = season
    ) %>%
    arrange(desc(spm))

  # Prepare RAPM data for this season
  rapm_data <- prepare_rapm_data(
    season_splint_data,
    min_minutes = min_minutes_rapm,
    include_covariates = TRUE
  )

  cat(sprintf("  Players meeting RAPM min_minutes (%d): %d\n",
              min_minutes_rapm, rapm_data$n_players))

  if (rapm_data$n_players < 50) {
    warning(sprintf("Season %d has only %d players, skipping", season, rapm_data$n_players))
    return(NULL)
  }

  n_folds <- min(10, floor(nrow(rapm_data$X) / 20))
  n_folds <- max(n_folds, 3)

  # Fit base RAPM. parallel = FALSE -- 2-core parallel CV forks rapm_data per
  # worker, doubling peak memory, and this whole block runs inside
  # lapply(seasons, ...) below: 12+ seasons fit sequentially in ONE process, so
  # the peak accumulates across iterations rather than resetting. Mirrors the
  # same fix in player-ratings-opta/07_seasonal_ratings.R, which OOM-killed a
  # 16GB GHA runner on this exact pattern (confirmed live 2026-09-12, season
  # 2025 of 14, xRAPM call specifically -- but this base RAPM call shares the
  # same design matrix and was never given the same treatment either).
  rapm_model <- fit_rapm(rapm_data, alpha = 0, nfolds = n_folds, use_weights = TRUE,
                          parallel = FALSE)
  seasonal_rapm <- extract_rapm_ratings(rapm_model, lambda = seasonal_lambda)
  seasonal_rapm$season_end_year <- season

  cat(sprintf("  Seasonal RAPM ratings: %d players\n", nrow(seasonal_rapm)))

  # Build prior vectors for xRAPM
  player_mapping <- rapm_data$player_mapping

  offense_prior <- build_prior_vector(
    spm_data = offense_spm_season,
    spm_col = "offense_spm",
    player_mapping = player_mapping
  )

  defense_prior <- build_prior_vector(
    spm_data = defense_spm_season,
    spm_col = "defense_spm",
    player_mapping = player_mapping,
    negate = TRUE  # defense_spm is positive=good (trained on the flipped
                   # defense column); fit_rapm_with_prior() needs the raw scale.
  )

  cat(sprintf("  Matched skill SPM priors: %d offense, %d defense\n",
              sum(offense_prior != 0), sum(defense_prior != 0)))

  # Fit xRAPM with skill-based SPM prior. parallel = FALSE for the same reason
  # as the base RAPM fit above -- see its comment.
  xrapm_model <- fit_rapm_with_prior(
    rapm_data,
    offense_prior = offense_prior,
    defense_prior = defense_prior,
    alpha = 0,
    nfolds = n_folds,
    use_weights = TRUE,
    penalize_covariates = FALSE,
    parallel = FALSE
  )

  seasonal_xrapm <- extract_xrapm_ratings(xrapm_model, lambda = seasonal_lambda)
  seasonal_xrapm$season_end_year <- season

  cat(sprintf("  Seasonal xRAPM ratings: %d players\n", nrow(seasonal_xrapm)))

  # Compute PSR/OSR/DSR from season skills using bundled coefficients.
  # Cross-league calibration (transfer-graph offsets) is applied AFTER the loop,
  # once the full multi-season panel exists -- see "Cross-league PSR offsets".
  seasonal_psr <- tryCatch({
    # Within-position normalization (BPM-style): value a player vs their role,
    # not vs all outfielders. Display-only (the RAPM psvf90 target is untouched).
    psr_result <- compute_player_psr(season_skills, center = TRUE,
                                     position_means = .psr_position_means,
                                     is_gk = season_skills$.is_gk_full,
                                     role_override = season_skills$.role8_full)
    if (!is.null(psr_result) && nrow(psr_result) > 0) {
      psr_result$season_end_year <- season
      cat(sprintf("  Seasonal PSR ratings: %d players\n", nrow(psr_result)))
      psr_result
    } else {
      NULL
    }
  }, error = function(e) {
    warning(sprintf("PSR computation failed: %s", e$message), call. = FALSE)
    NULL
  })

  list(
    spm = seasonal_spm,
    rapm = seasonal_rapm,
    xrapm = seasonal_xrapm,
    psr = seasonal_psr
  )
}

# 6. Process All Seasons ----

cat("\n=== Processing All Seasons ===\n")
cat(sprintf("Processing %d seasons: %s\n",
            length(seasons), paste(seasons, collapse = ", ")))

error_messages <- character(0)
seasonal_ratings_list <- lapply(seasons, function(season) {
  tryCatch({
    fit_season_skill_ratings(
      splint_data = splint_data,
      skill_features = skill_features,
      season = season,
      offense_spm_glmnet = offense_spm_glmnet,
      offense_spm_xgb = offense_spm_xgb,
      defense_spm_glmnet = defense_spm_glmnet,
      defense_spm_xgb = defense_spm_xgb,
      min_minutes_spm = 200,
      min_minutes_rapm = 200
    )
  }, error = function(e) {
    error_messages[as.character(season)] <<- e$message
    warning(sprintf("Failed to process season %d: %s", season, e$message))
    NULL
  })
})

# Free memory
rm(splint_data, skill_features); gc(verbose = FALSE)

n_total <- length(seasons)
n_failed <- sum(vapply(seasonal_ratings_list, is.null, logical(1)))
seasonal_ratings_list <- Filter(Negate(is.null), seasonal_ratings_list)

if (length(seasonal_ratings_list) == 0) {
  unique_errors <- unique(error_messages)
  if (length(unique_errors) == 1) {
    stop(sprintf("All %d seasons failed with the same error: %s", n_total, unique_errors))
  }
  stop("All seasons failed to process. Cannot generate seasonal skill ratings.")
}

if (n_failed > 0) {
  pct_failed <- round(100 * n_failed / n_total, 1)
  unique_errors <- unique(error_messages)
  if (length(unique_errors) == 1) {
    warning(sprintf(
      "%d/%d (%.1f%%) seasons failed with same error: %s",
      n_failed, n_total, pct_failed, unique_errors
    ), call. = FALSE)
  } else {
    warning(sprintf(
      "%d/%d (%.1f%%) seasons failed to process. Results may be incomplete.",
      n_failed, n_total, pct_failed
    ), call. = FALSE)
  }
  if (pct_failed > 50) {
    stop(sprintf(
      "%d/%d (%.1f%%) seasons failed. This suggests a systematic issue. Aborting.",
      n_failed, n_total, pct_failed
    ))
  }
}

seasonal_spm <- bind_rows(lapply(seasonal_ratings_list, `[[`, "spm"))
seasonal_rapm <- bind_rows(lapply(seasonal_ratings_list, `[[`, "rapm"))
seasonal_xrapm <- bind_rows(lapply(seasonal_ratings_list, `[[`, "xrapm"))
seasonal_psr <- bind_rows(Filter(Negate(is.null), lapply(seasonal_ratings_list, `[[`, "psr")))
# Requested vs produced (review R061): a season whose PSR failed used to drop
# out with only a deferred warning while the step still succeeded. Say so now;
# the step fails at the very END, after every output is saved.
.psr_missing <- setdiff(unique(seasonal_xrapm$season_end_year),
                        unique(seasonal_psr$season_end_year))
if (length(.psr_missing)) {
  message(sprintf("  !! PSR missing for %d season(s) that have xRAPM: %s",
                  length(.psr_missing), paste(sort(.psr_missing), collapse = ", ")))
}

# 6b. Override total_minutes with box-score minutes (panna#74) ----
#
# The `total_minutes` carried through the seasonal tables above is SPLINT-derived
# (sum of RAPM splint `duration`), so it tracks splint-cache completeness, not
# minutes actually played — e.g. Salah surfaced 511.5 / 3110.65 instead of the
# true ~3058. Override it with box-score minutes (sum of `minsPlayed`) from the
# consolidated opta_player_stats.parquet, keeping the splint value only as a
# fallback for players absent from player_stats (never silently zero anyone).

cat("\n=== Overriding total_minutes with box-score minutes (panna#74) ===\n")

# Read the consolidated opta_player_stats.parquet (the same file the loaders use,
# resolved via the package's own accessor). Pull only the 3 needed columns so we
# don't materialise the ~200-column box-score table.
ps_path <- download_opta_release_file("opta_player_stats.parquet", source = "local")
ps_conn <- DBI::dbConnect(duckdb::duckdb())
opta_player_stats <- tryCatch(
  DBI::dbGetQuery(ps_conn, sprintf(
    "SELECT player_id, season, minsPlayed FROM '%s'",
    normalizePath(ps_path, winslash = "/", mustWork = TRUE))),
  finally = DBI::dbDisconnect(ps_conn, shutdown = TRUE)
)

# Season-label trap guard: NEVER match exact "YYYY-YYYY" strings. Three label
# formats share one end year ("2025-2026" European, "2026" calendar leagues,
# "2026 Canada-Mexico-USA" tournaments); exact-string matching silently drops
# the calendar-league + tournament rows. Always derive end year via the helper.
box_minutes <- opta_player_stats %>%
  # extract_season_end_year() is already vectorized (R/utils.R) - vapply()
  # forces one R call per row instead of one call for the whole column. On
  # this table's 8.9M rows that is the dominant cost of this step (a fresh
  # duckdb read of the same file takes ~2s; the row-wise vapply took most of
  # this step's remaining several minutes). Found 2026-09-04.
  mutate(season_end_year = extract_season_end_year(season)) %>%
  filter(!is.na(season_end_year), !is.na(player_id)) %>%
  group_by(player_id, season_end_year) %>%
  summarise(box_minutes = sum(minsPlayed, na.rm = TRUE), .groups = "drop")

cat(sprintf("Box-minutes table: %d player-seasons from %d player_stats rows\n",
            nrow(box_minutes), nrow(opta_player_stats)))

rm(opta_player_stats); gc(verbose = FALSE)

# Left-join box minutes and prefer them; splint-derived value remains as fallback.
# na_if(box_minutes, 0): some players have anomalous zero-minute box rows in old
# seasons (e.g. Alaba 2014 — 55 rows summing to 0 min while splints have his real
# minutes). coalesce only falls back on NA, so a 0 would silently override a valid
# splint value and zero out a top-50 player. Treat box_minutes == 0 as missing so
# the splint fallback applies. Preserves the panna#74 fix (box preferred when real).
.override_minutes <- function(tbl) {
  if (is.null(tbl) || nrow(tbl) == 0) return(tbl)
  tbl %>%
    left_join(box_minutes, by = c("player_id", "season_end_year")) %>%
    mutate(total_minutes = coalesce(dplyr::na_if(box_minutes, 0), total_minutes)) %>%
    select(-box_minutes)
}

seasonal_xrapm <- .override_minutes(seasonal_xrapm)
seasonal_spm   <- .override_minutes(seasonal_spm)
seasonal_rapm  <- .override_minutes(seasonal_rapm)

n_matched <- seasonal_xrapm %>%
  inner_join(box_minutes, by = c("player_id", "season_end_year")) %>%
  nrow()
cat(sprintf("xRAPM player-seasons with box-minute override: %d / %d (rest keep splint fallback)\n",
            n_matched, nrow(seasonal_xrapm)))

# Hard-stop sanity check: catch a regression like the 511.5 bug. Any top-50
# (by xRAPM) player with < 900 total minutes after the override is a red flag —
# top-rated regulars play far more than 10 full matches in a season.
top50_low_minutes <- seasonal_xrapm %>%
  group_by(season_end_year) %>%
  arrange(desc(xrapm)) %>%
  slice_head(n = 50) %>%
  ungroup() %>%
  filter(total_minutes < 900) %>%
  arrange(season_end_year, total_minutes)

# Scope the HARD-STOP to recent seasons. The check exists to catch a *regression*
# (sudden minutes corruption), which would manifest in current data. Old seasons
# (pre-2016ish) have chronically incomplete minutes — both box (anomalous 0-min
# rows) and splint (only 1-3 matches captured) — so legit stars show 90-270 min
# there; that's a known data limitation, not a regression. Warn on old, stop on
# recent.
current_season <- suppressWarnings(max(seasonal_xrapm$season_end_year, na.rm = TRUE))
recent_floor <- current_season - 3
# The 900-min "full season" expectation only holds for COMPLETED non-tournament
# seasons. Exempt: (a) old seasons (chronically incomplete minutes), and (b) the
# CURRENT/in-progress season — which in a World Cup year (e.g. 2026) is also a
# tournament where top performers legitimately have ~270-630 min (a few matches).
# A real splint-minutes regression corrupts MANY established players in COMPLETED
# recent seasons; that's the only case that hard-stops.
old_bad     <- top50_low_minutes %>% filter(season_end_year <  recent_floor)
current_bad <- top50_low_minutes %>% filter(season_end_year == current_season)
recent_bad  <- top50_low_minutes %>%
  filter(season_end_year >= recent_floor & season_end_year < current_season)

if (nrow(old_bad) > 0 || nrow(current_bad) > 0) {
  warning(sprintf(paste0(
    "%d old-season + %d current-season (%g) top-50-by-xRAPM player-season(s) ",
    "have < 900 min — known incomplete (old data gaps / in-progress or tournament ",
    "season), not a regression. Not blocking."),
    nrow(old_bad), nrow(current_bad), current_season), call. = FALSE)
}
# Tolerance, to match this check's own stated intent. The comment above says a
# real regression "corrupts MANY established players in COMPLETED recent
# seasons" -- but the test was `> 0`, so a SINGLE genuine case hard-stopped the
# pipeline. 2026-09-03: it blocked on Neymar 2024, xRAPM 0.155 on 386 minutes -
# he joined Al Hilal in Aug 2023 and tore his ACL that October, so 386 minutes
# is CORRECT. An elite player with an injury-shortened season is precisely the
# "high rating, low minutes" profile this test trips on without a bug existing.
# He entered the top 50 only because that day's xG and SPM changes moved xRAPM;
# the guard did not start failing, the data moved into its window.
#
# A genuine minutes regression hits many players at once, so 1-2 warns and lists
# them (still visible, still investigable) while 3+ hard-stops. Raise the floor
# rather than delete the check.
RECENT_BAD_TOLERANCE <- if (exists("recent_bad_tolerance")) recent_bad_tolerance else 2L
if (nrow(recent_bad) > 0 && nrow(recent_bad) <= RECENT_BAD_TOLERANCE) {
  cat(sprintf("\n!! %d recent top-50 player-season(s) under 900 min (tolerance %d) -- listing, not blocking:\n",
              nrow(recent_bad), RECENT_BAD_TOLERANCE))
  print(recent_bad %>%
          select(season_end_year, player_id, player_name, xrapm, total_minutes) %>%
          head(20))
  cat("   Check each is a genuine short season (injury, mid-season transfer) before trusting the run.\n")
}
if (nrow(recent_bad) > RECENT_BAD_TOLERANCE) {
  print(recent_bad %>%
          select(season_end_year, player_id, player_name, xrapm, total_minutes) %>%
          head(20))
  stop(sprintf(
    paste0("total_minutes sanity check FAILED: %d RECENT (>= %g) top-50-by-xRAPM ",
           "player-season(s) have < 900 minutes after box-minute override. This ",
           "looks like the splint-minutes regression (panna#74). Investigate."),
    nrow(recent_bad), recent_floor
  ))
}
cat(sprintf("total_minutes sanity check passed (recent >= %g clean; %d old-season gaps warned)\n",
            recent_floor, nrow(old_bad)))

cat(sprintf("\n=== Combined Results ===\n"))
cat(sprintf("Seasons processed: %d\n", length(seasonal_ratings_list)))
cat(sprintf("Seasonal SPM:  %d player-seasons, %d unique players\n",
            nrow(seasonal_spm), n_distinct(seasonal_spm$player_name)))
cat(sprintf("Seasonal RAPM: %d player-seasons, %d unique players\n",
            nrow(seasonal_rapm), n_distinct(seasonal_rapm$player_name)))
cat(sprintf("Seasonal xRAPM: %d player-seasons, %d unique players\n",
            nrow(seasonal_xrapm), n_distinct(seasonal_xrapm$player_name)))
if (nrow(seasonal_psr) > 0) {
  cat(sprintf("Seasonal PSR:  %d player-seasons, %d unique players\n",
              nrow(seasonal_psr), n_distinct(seasonal_psr$player_id)))
}

# 6c. Cross-league PSR offsets (transfer-graph calibration) ----
#
# PSR is built from box-score rates that barely vary by league, so strong
# players in weakly-connected leagues (A-League, Brazil, MLS, ...) post inflated
# PSR. Those leagues can't be reached by Elo / opponent controls (no shared
# matches) -- but each metric's own per-game value, pooled over the full
# same-season co-occurrence network, does. compute_psr_league_offsets() runs
# build_league_network() on per-game PSV (PSR's own analogue, so no rescaling)
# and we ADD the offset so PSR is on a Big-5-equivalent scale. The offset table
# is saved so step 08b (weekly snapshots) applies the identical offsets.
# Game logs come from the predictions pipeline (cache-predictions-opta); if
# absent (fresh clone, predictions not yet run) we skip — offsets are stable, so
# a one-cycle lag is fine.
if (nrow(seasonal_psr) > 0 && !is.null(psr_primary_league)) {
  cat("\n=== Cross-league PSR offsets (PSV 2-year-bucket network) ===\n")
  gl_dir <- file.path("data-raw", "cache-predictions-opta")
  gl_files <- list.files(gl_dir, pattern = "^game_logs_20.*\\.parquet$", full.names = TRUE)
  psr_offsets <- if (length(gl_files) == 0) {
    warning("No game_logs_*.parquet found; PSR league offsets skipped ",
            "(run the predictions pipeline first).", call. = FALSE); NULL
  } else tryCatch({
    gl <- data.table::rbindlist(lapply(gl_files, function(f) {
      d <- arrow::read_parquet(f)
      d[, intersect(c("player_id","season","league","total_minutes","psv","psv_league_offset",
                      "position"), names(d)), with = FALSE]
    }), use.names = TRUE, fill = TRUE)
    # 10b end-adds psv_league_offset INTO psv in these parquets (#162). The
    # calibration must see the offset-free signal: feeding the adjusted psv
    # back into build_league_network() makes each cycle estimate the residual
    # of its own previous output (offset_N ~= true - offset_{N-1}), so the
    # offsets oscillate/decay instead of converging. Parquets predating #162
    # lack the column (rbindlist fills NA -> treated as 0).
    if ("psv_league_offset" %in% names(gl)) {
      gl[, psv := psv - data.table::fcoalesce(as.numeric(psv_league_offset), 0)]
      gl[, psv_league_offset := NULL]
    }
    # PSV position calibration MUST come after the offset strip and BEFORE the
    # network (panna#211). This looks like it contradicts the project's general
    # rule (RATING_CALIBRATION.md: calibrate AFTER additive offsets) -- PSV's
    # case is different because these offsets are DERIVED FROM psv itself
    # (compute_psr_league_offsets -> build_league_network), not a separate
    # additive constant like PSR's. Calibrating after the derivation would leave
    # the offsets estimated on uncalibrated input, exactly what the general rule
    # exists to prevent -- see apply_psv_calibration()'s roxygen for the full
    # argument. Goalkeeper PSV is 3.1x the outfield spread and far less
    # predictive per unit; uncorrected it makes keepers 4.2x over-represented in
    # the PSV top 1%.
    # Effect on the OFFSETS is modest (+4.6% on weak leagues) -- the shipped
    # factors are scale-preserving, so PSV's level is unchanged and only the
    # relative position weighting moves. Do NOT use the raw fitted slopes here:
    # they average 1.48, inflate all of PSV and every offset with it (+55%),
    # which reads as a big correction but is a units artefact, and would break
    # the PSV/PSR unit correspondence these offsets are added at full strength on.
    # NB resolve_position_group() is required: Opta's `position` is the match
    # ROLE, so ~29% of rows read "Substitute" and bucketing on it blends every
    # position together.
    # Calibration gets its OWN tryCatch, distinct from the one this whole block
    # already sits inside (review finding: a calibration bug and a genuine
    # "no game-logs yet" condition previously produced the identical generic
    # "PSR offset estimation failed" warning and the identical effect -- offsets
    # skipped entirely for the run. A calibration regression should be loud and
    # distinguishable, but should NOT be allowed to kill the unrelated,
    # previously-reliable offset computation -- so on failure this falls back to
    # uncalibrated psv (offsets ~4-6% too small on weak leagues, not the ~28%
    # once mis-measured here -- see panna#211/#219) rather than aborting.
    if ("position" %in% names(gl)) {
      psv_cal <- load_psv_calibration()   # load ONCE; a missing-file warning
                                          # firing once per row is as good as none
      gl <- tryCatch({
        gl[, pos_grp := resolve_position_group(gl)]
        out <- apply_psv_calibration(gl, position_col = "pos_grp", calibration = psv_cal)
        cat(sprintf("Applied PSV position calibration to %.1f%% of rows (%.1f%% unresolved -> factor 1)\n",
                    100 * mean(!is.na(out$pos_grp)), 100 * mean(is.na(out$pos_grp))))
        out
      }, error = function(e) {
        warning("PSV position calibration FAILED: ", conditionMessage(e),
                " -- proceeding with UNCALIBRATED psv (offsets biased toward ",
                "GK-heavy leagues; see panna#211).", call. = FALSE)
        gl
      })
    } else {
      warning("game_logs lack `position`; PSV position calibration SKIPPED ",
              "(offsets ~4-6% too small on weak leagues -- see panna#211).", call. = FALSE)
    }
    # bucket_years=2: bridge leagues a player straddles across adjacent seasons,
    # not only within one season. Fixes the same-season network's connectivity
    # starvation for leagues with no UCL co-occurrence (Argentina/Saudi/MLS),
    # widening their offsets toward the mover/EPV evidence; well-connected leagues
    # are ~unchanged (overall spread ~constant, bridges +50%).
    compute_psr_league_offsets(gl, bucket_years = 2L, verbose = TRUE)
  }, error = function(e) {
    warning("PSR offset estimation failed: ", e$message, call. = FALSE); NULL
  })

  if (!is.null(psr_offsets) && nrow(psr_offsets) > 0) {
    off_path <- file.path(cache_dir, "psr_league_offsets.parquet")
    arrow::write_parquet(psr_offsets, off_path)
    write.csv(psr_offsets, sub("\\.parquet$", ".csv", off_path), row.names = FALSE)
    cat(sprintf("  Saved offsets: %s (%d leagues)\n",
                basename(off_path), nrow(psr_offsets)))
    # Attach each player-season's primary league, then add the offset (full).
    psr_dt <- data.table::as.data.table(seasonal_psr)
    if ("league" %in% names(psr_dt)) psr_dt[, league := NULL]
    psr_dt <- merge(psr_dt, psr_primary_league,
                    by = c("player_id", "season_end_year"), all.x = TRUE)
    psr_dt <- apply_psr_league_offsets(psr_dt, psr_offsets, verbose = TRUE)
    if (identical(.psr_position_means, "self")) {
      psr_dt <- .center_psr_offset(psr_dt, offset_col = "psr_league_offset",
                                   weight_col = "weighted_90s", by = "season_end_year")
    }
    psr_dt[, league := NULL]  # don't leak league into the saved seasonal table
    seasonal_psr <- as.data.frame(psr_dt)
  }
}

# 6d. PSR position calibration (panna#202/#214) ----
#
# AFTER the league offsets above, never before: the published rating is
# `psr * factor + offset`, so scaling first leaves the offset uncalibrated and
# dilutes the correction. Same ordering rule as step 08b (weekly snapshots) and
# as RATING_CALIBRATION.md. Unconditional -- outside the offsets block -- because
# a failed offset estimation must not also silently drop the calibration.
#
# Without this, keepers take 50-70% of the top 20 in every season from 2017 on
# against an ~8% population share: PSR centres goalkeepers and outfielders
# separately, leaving the GK spread ~2x the outfield spread. Measured over the
# 13 complete seasons in this table, the position factors cut the
# outfield/GK spread's distance from parity 0.432 -> 0.149 and the keepers'
# top-20 over-representation 42.5 -> 6.2 percentage points.
#
# POSITION AXIS ONLY. `apply_psr_calibration()` also applies the season axis
# whenever `season_end_year` is present -- which it is here -- but the shipped
# calibration table only carries season factors for 2016-2025. Applying it would
# rescale history while leaving 2026 and 2027 (the live seasons) untouched,
# putting a scale discontinuity between the current season and the history it is
# ranked against. Passing a position-only table is what keeps that axis off; the
# season factors are still available to any consumer that wants them via
# `apply_psr_season_calibration()`.

# Anchor check (stats-discipline §1): keepers are ~8% of the eligible pool, so
# they should be ~8% of the top 20, not 50-70%. Compared against the pool rather
# than a hard-coded constant, because the pool share genuinely moves -- a
# part-played season runs ~15%, since keepers accumulate full 90s while
# outfielders rotate.
#
# EVERY season, not just the latest. This table is the whole rating history and
# the fix was measured across 13 complete seasons; a regression confined to older
# ones (a legacy position vocabulary, a calibration key that stops matching for
# part of the range) would leave the newest season looking fine while historical
# leaderboards drifted back to keeper-dominated with no signal.
.psr_keeper_top20_share <- function(d, min_90s = 10) {
  d <- data.table::as.data.table(d)
  if (!all(c("primary_position", "psr", "weighted_90s", "season_end_year") %in% names(d))) {
    return(NULL)
  }
  s <- d[weighted_90s >= min_90s & !is.na(psr) & !is.na(season_end_year)]
  if (nrow(s) == 0L) return(NULL)
  out <- s[, {
    if (.N < 20L) {
      list(top20 = NA_real_, pool = NA_real_, n = .N)
    } else {
      g <- primary_position == "GK"
      list(top20 = 100 * mean(g[order(-psr)][1:20]),
           pool  = 100 * mean(g),
           n     = .N)
    }
  }, by = season_end_year]
  out[, excess := top20 - pool]
  out[]
}

if (!is.null(seasonal_psr) && nrow(seasonal_psr) > 0) {
  cat("\n=== PSR position calibration (panna#202/#214) ===\n")
  .psr_cal <- load_psr_calibration()
  if (is.null(.psr_cal) || nrow(.psr_cal) == 0) {
    warning("PSR calibration table unavailable; seasonal PSR left UNCALIBRATED ",
            "(keepers will dominate the leaderboard -- see panna#202).",
            call. = FALSE)
  } else if (!"primary_position" %in% names(seasonal_psr)) {
    # .calibrate_psr_positions() returns the table unchanged when this column is
    # missing, so without this branch the whole step would be a silent no-op.
    stop("seasonal_psr lacks `primary_position` -- PSR position calibration ",
         "would silently no-op. Fix the upstream build rather than skipping it.")
  } else {
    # A blank cell or renamed level in the CSV silently coerces that position's
    # factor to 1, which is indistinguishable from "correctly uncalibrated" --
    # and calibrating only SOME positions is worse than calibrating none, because
    # it changes the relative ordering between them.
    .want <- c("GK", "DEF", "MID", "FWD")
    .pos_cal <- .psr_cal[.psr_cal$axis == "position", ]
    .have <- .pos_cal[is.finite(.pos_cal$factor) & .pos_cal$factor > 0, ]$level
    if (!all(.want %in% .have)) {
      warning("PSR calibration table is missing a usable factor for: ",
              paste(setdiff(.want, .have), collapse = ", "),
              " -- those positions ship UNCALIBRATED at factor 1 while the others ",
              "are scaled. Check inst/extdata/psr_calibration.csv (see panna#202).",
              call. = FALSE)
    }

    .gk_before <- .psr_keeper_top20_share(seasonal_psr)
    seasonal_psr <- as.data.frame(
      apply_psr_calibration(seasonal_psr, .pos_cal)
    )
    .gk_after <- .psr_keeper_top20_share(seasonal_psr)

    if (is.null(.gk_after) || nrow(.gk_after) == 0L) {
      warning("PSR anchor check could not run (no season had 20+ eligible ",
              "players, or the columns it needs are absent) -- the calibration ",
              "was applied but NOT verified.", call. = FALSE)
    } else {
      .latest <- .gk_after[season_end_year == max(season_end_year)]
      .b <- if (!is.null(.gk_before)) {
        .gk_before[season_end_year == .latest$season_end_year]$top20
      } else NA_real_
      cat(sprintf("  Keeper share of top 20, season %d (n=%d): %.0f%% -> %.0f%% (pool %.0f%%)\n",
                  .latest$season_end_year, .latest$n,
                  if (length(.b)) .b[1] else NA_real_, .latest$top20, .latest$pool))

      # 25pp over the pool is deliberately slack: it clears the observed post-fix
      # range (0-10% against an ~8% pool) while still catching the pre-fix 50-70%.
      # Checked on the WORST season, not the newest -- see the helper's note.
      .worst <- .gk_after[!is.na(excess)][order(-excess)]
      cat(sprintf("  Worst season by keeper over-representation: %s\n",
                  if (nrow(.worst) == 0L) "n/a" else
                    sprintf("%d at %.0f%% vs %.0f%% pool (+%.0fpp)",
                            .worst$season_end_year[1], .worst$top20[1],
                            .worst$pool[1], .worst$excess[1])))

      # Warn rather than stop, matching the PSV calibration path above: 06 is a
      # ~20-minute step and killing it here would also discard the offsets and
      # every rating it just fitted. The check is still worth having loud -- this
      # exact defect shipped to the blog before anyone was looking for it.
      if (nrow(.worst) > 0L && .worst$excess[1] > 25) {
        .bad <- .worst[excess > 25]
        warning(sprintf(
          "PSR anchor FAILED in %d season(s), worst %d: keepers are %.0f%% of the top 20 ",
          nrow(.bad), .worst$season_end_year[1], .worst$top20[1]),
          sprintf("against a %.0f%% pool share, AFTER calibration. ", .worst$pool[1]),
          sprintf("Seasons over the bar: %s. ",
                  paste(.bad$season_end_year, collapse = ", ")),
          "Expect keeper-dominated leaderboards -- do not publish without ",
          "checking the position factors in inst/extdata/psr_calibration.csv ",
          "(see panna#202).", call. = FALSE)
        rm(.bad)
      }
      rm(.latest, .b, .worst)
    }
    rm(.gk_before, .gk_after, .want, .pos_cal, .have)
  }
  rm(.psr_cal)
}

# 7. Summary Statistics ----

cat("\n=== Top Players by Season (Skill xRAPM) ===\n")

for (s in sort(unique(seasonal_xrapm$season_end_year))) {
  cat(sprintf("\nTop 10 xRAPM - Season %d:\n", s))
  print(
    seasonal_xrapm %>%
      filter(season_end_year == s) %>%
      arrange(desc(xrapm)) %>%
      head(10) %>%
      select(player_name, xrapm, offense, defense, off_prior, def_prior, total_minutes)
  )
}

# 8. Compare with Raw Seasonal Ratings ----

cat("\n=== Comparison with Raw-Stat Seasonal Ratings ===\n")

raw_seasonal_path <- file.path(opta_cache_dir, "07_seasonal_ratings.rds")
if (file.exists(raw_seasonal_path)) {
  raw_seasonal <- readRDS(raw_seasonal_path)
  raw_xrapm <- raw_seasonal$seasonal_xrapm

  comp <- seasonal_xrapm %>%
    select(player_id, player_name, season_end_year, skill_xrapm = xrapm) %>%
    inner_join(
      raw_xrapm %>% select(player_id, season_end_year, raw_xrapm = xrapm),
      by = c("player_id", "season_end_year")
    )

  if (nrow(comp) > 0) {
    cat(sprintf("Overlapping player-seasons: %d\n", nrow(comp)))
    cat(sprintf("Skill vs Raw seasonal xRAPM: r = %.3f\n",
                cor(comp$skill_xrapm, comp$raw_xrapm)))

    # Per-season correlations
    for (s in sort(unique(comp$season_end_year))) {
      sc <- comp[comp$season_end_year == s, ]
      if (nrow(sc) > 10) {
        cat(sprintf("  Season %d: r = %.3f (n=%d)\n", s, cor(sc$skill_xrapm, sc$raw_xrapm), nrow(sc)))
      }
    }
  } else {
    cat("  WARNING: 0 player-seasons matched between skill and raw seasonal xRAPM\n")
  }
}

# 9. Player Consistency ----

cat("\n=== Player Consistency Across Seasons (Skill xRAPM) ===\n")

player_season_counts <- seasonal_xrapm %>%
  group_by(player_name) %>%
  summarise(
    n_seasons = n(),
    seasons = paste(season_end_year, collapse = ", "),
    mean_xrapm = mean(xrapm),
    sd_xrapm = sd(xrapm),
    total_minutes = sum(total_minutes),
    .groups = "drop"
  ) %>%
  arrange(desc(n_seasons), desc(mean_xrapm))

cat("\nPlayers with most seasons:\n")
print(head(player_season_counts, 20))

# 10. Save Results ----

cat("\n=== Saving Results ===\n")

seasonal_results <- list(
  seasonal_spm = seasonal_spm,
  seasonal_rapm = seasonal_rapm,
  seasonal_xrapm = seasonal_xrapm,
  seasonal_psr = seasonal_psr,
  player_season_counts = player_season_counts,
  seasons = seasons,
  metadata = list(
    source = "skill_based",
    min_minutes_spm = 200,
    min_minutes_rapm = 200,
    lambda = seasonal_lambda,
    n_seasons = length(seasonal_ratings_list),
    spm_player_seasons = nrow(seasonal_spm),
    rapm_player_seasons = nrow(seasonal_rapm),
    xrapm_player_seasons = nrow(seasonal_xrapm),
    # See the matching note in player-ratings-opta/07_seasonal_ratings.R --
    # step 03's skill-SPM (used here) is likewise fit through the present.
    # career_panna_asof.parquet (09b) is the point-in-time equivalent.
    weights_vintage = "retrospective",
    created = Sys.time()
  )
)

save_cache_with_meta(seasonal_results, file.path(cache_dir, "06_seasonal_ratings.rds"),
                     pipeline = "skills")
cat("Saved to cache-skills/06_seasonal_ratings.rds\n")

# Export CSVs
write.csv(
  seasonal_xrapm %>%
    select(season_end_year, player_name, xrapm, offense, defense,
           any_of(c("off_deviation", "def_deviation")), total_minutes) %>%
    mutate(across(where(is.numeric) & !matches("season|minutes"), ~round(.x, 4))) %>%
    arrange(season_end_year, desc(xrapm)),
  file.path(cache_dir, "seasonal_skill_xrapm.csv"),
  row.names = FALSE
)

if (length(.psr_missing)) {
  txt <- sprintf("Step 06: PSR missing for season(s) %s (outputs above were saved without them).",
                 paste(sort(.psr_missing), collapse = ", "))
  if (nzchar(Sys.getenv("GITHUB_ACTIONS"))) cat("::error::", txt, "\n", sep = "")
  stop(txt, call. = FALSE)
}

cat("\n=== COMPLETE ===\n")
