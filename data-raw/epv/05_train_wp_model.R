# 05_train_wp_model.R
# Train win probability model from historical SPADL + match results
#
# Run from panna directory: Rscript data-raw/epv/05_train_wp_model.R
#
# Requires:
#   - Opta match events and lineups (local data)
#
# Outputs:
#   - pannadata/data/opta/models/wp_model.rds

library(cli)
devtools::load_all()

# .build_match_results_from_events() (own-goal-aware match result/label
# builder, H2-OG-WP) now lives in R/wp_model.R as a shared internal helper --
# see roxygen there. Previously duplicated inline in this script and in
# 06_calculate_wpa.R.

# ============================================================================
# 1. Configuration
# ============================================================================

# Default training scope MUST include the cup + continental competitions —
# they are the ONLY source of extra-time game states (domestic leagues never
# go to ET). Training on Big-5 leagues alone yields ZERO extra-time rows, so
# the is_extra_time feature + 120-min time denominator would have nothing to
# learn from and ET matches would still be mis-scored. The cups below carry
# ~470k ET actions across these seasons (DFB-Pokal/Copa del Rey/FA Cup are the
# richest). Domestic Big-5 still supply the bulk of regulation signal.
LEAGUES <- if (exists("leagues")) leagues else c(
  # Domestic (regulation signal)
  "ENG", "ESP", "GER", "ITA", "FRA",
  # Continental + domestic cups (extra-time + shootout signal)
  "UCL", "UEL", "UECL", "FA_Cup", "League_Cup", "Copa_del_Rey",
  "Coppa_Italia", "DFB_Pokal", "Coupe_de_France", "KNVB_Beker"
)
SEASONS <- if (exists("seasons")) seasons else c("2020-2021", "2021-2022",
                                                   "2022-2023", "2023-2024")

# Allow a custom output dir so variant retrains don't clobber the published model.
MODEL_DIR <- if (exists("model_dir")) model_dir else file.path(opta_data_dir(), "models")
dir.create(MODEL_DIR, recursive = TRUE, showWarnings = FALSE)

cli_h1("Train Win Probability Model")

# ============================================================================
# 2. Load and prepare training data
# ============================================================================

cli_h2("Step 1: Load SPADL + match results")

# #92: the standalone `epv` feature (live in-possession threat) is now part of
# the WP model. spadl_chains carry no EPV (EPV is computed downstream of chains
# in the prediction pipeline), so enrich the chains here with per-action EPV
# before building WP features -- otherwise the new `epv` feature would train on
# all-NA and stay dead. xpass_model is not needed (we only want the `epv`
# column, not credit assignment).
# Prefer the EPV model from THIS pipeline run (01_train_epv_models.R writes it to
# data-raw/cache/epv/) so WP's #92 epv feature trains against the same EPV model
# the run produced — not the older published pannamodels copy. Falls through to
# pannamodels automatically if the local cache file is absent.
epv_model <- if (exists("epv_model_override")) {
  cli_alert_info("Using injected EPV model override (feature_cols: {length(epv_model_override$panna_metadata$feature_cols)})")
  epv_model_override
} else tryCatch(load_epv_model(path = "data-raw/cache/epv"), error = function(e) {
  cli_alert_warning("Could not load EPV model ({e$message}).")
  NULL
})
# R058: a WP model trained without the epv feature is a different model, and
# this script stages it for publishing. Stop unless the driver asks for it.
if (is.null(epv_model) && !isTRUE(if (exists("allow_wp_without_epv")) allow_wp_without_epv)) {
  cli::cli_abort(c("No EPV model, so the WP model would train WITHOUT its #92 epv feature.",
                   "i" = "Set {.code allow_wp_without_epv <- TRUE} before sourcing to do that on purpose."))
}

# xG behind the shots (and so behind `xg_diff` and the EPV at each shot). Unset,
# the default published model. xg_model_override <- load_xg_model(name =
# "xg_model_v5") switches to the context model, which also needs the events and
# each shooter's earlier foot shots (loaded once, all leagues).
wp_xg_model <- if (exists("xg_model_override")) xg_model_override else NULL
wp_foot_history <- if (!is.null(wp_xg_model) && .needs_shot_context(wp_xg_model)) .load_shot_foot_history()

all_wp_features <- list()

for (league in LEAGUES) {
  for (season in SEASONS) {
    cli_alert_info("Loading {league} {season}...")

    tryCatch({
      events <- load_opta_match_events(league, season = season, source = "local")
      lineups <- load_opta_lineups(league, season = season, source = "local")
      # body_part + situation for xG -- see the note in 02.
      shot_lk <- .epv_shot_lookup(league, season)

      spadl <- convert_opta_to_spadl(events)
      spadl_chains <- create_possession_chains(spadl)

      # #92: attach per-action EPV so create_wp_features surfaces the standalone
      # `epv` feature (and a non-degenerate xmargin) rather than the
      # margin_poss-only fallback.
      if (!is.null(epv_model)) {
        spadl_chains <- calculate_action_epv(spadl_chains, features = NULL,
                                             epv_model, xg_model = wp_xg_model,
                                             league = league, season = season,
                                             shot_lookup = shot_lk, events = events,
                                             foot_history = wp_foot_history)
      }

      # #93: re-derive red cards from raw events (type_id 17 + qual 33/32) and
      # flag them onto the chains so red_card_diff becomes a live feature.
      spadl_chains <- add_red_card_to_chains(spadl_chains, events, lineups = lineups)
      if (isTRUE(if (exists("wp_use_man_count")) wp_use_man_count)) {
        spadl_chains <- add_man_count_to_chains(spadl_chains, events, lineups = lineups)
      }
      if (isTRUE(if (exists("wp_use_stoppage_time")) wp_use_stoppage_time)) {
        spadl_chains <- add_stoppage_time_to_chains(spadl_chains, events)
      }

      match_results <- .build_match_results_from_events(events, lineups)
      rm(events); gc(verbose = FALSE)

      wp_feat <- create_wp_features(
        spadl_chains, match_results,
        use_stoppage_time = isTRUE(if (exists("wp_use_stoppage_time")) wp_use_stoppage_time)
      )
      rm(spadl, spadl_chains, match_results); gc(verbose = FALSE)

      wp_feat$league <- league
      wp_feat$season <- season

      all_wp_features[[paste(league, season)]] <- wp_feat
      n_matches <- length(unique(wp_feat$match_id))
      cli_alert_success("  {nrow(wp_feat)} actions from {n_matches} matches")

    }, error = function(e) {
      cli_alert_warning("  Skipping {league} {season}: {e$message}")
    })
  }
}

wp_data <- data.table::rbindlist(all_wp_features, fill = TRUE)
rm(all_wp_features); gc(verbose = FALSE)
# R058: the epv feature must actually be populated, not just present.
if (!is.null(epv_model)) {
  epv_cov <- if ("epv" %in% names(wp_data)) mean(!is.na(wp_data$epv)) else 0
  cli_alert_info("epv feature coverage: {round(100 * epv_cov, 1)}% of {nrow(wp_data)} actions")
  if (epv_cov < 0.95) {
    cli::cli_abort("epv feature is populated on only {round(100 * epv_cov, 1)}% of WP training rows (need 95%).")
  }
}
cli_alert_success("Total: {nrow(wp_data)} actions from {length(unique(wp_data$match_id))} matches")

# ============================================================================
# 3. Train model
# ============================================================================

cli_h2("Step 2: Train XGBoost WP Model")

# Match AFL v3 training harness: eta=0.1, max_depth=4, 5-fold match-grouped CV,
# early_stopping_rounds=20. nrounds=500 is the cap — early stopping typically
# halts well before that (AFL v3 stopped at 172).
# Config-guarded so a driver can opt into the depth-2 time-interacted config
# (validated 2026-06-19). Defaults preserve the #92 production behaviour.
.wp_max_depth <- if (exists("wp_max_depth")) wp_max_depth else 4L
.wp_eta       <- if (exists("wp_eta")) wp_eta else 0.1
.wp_mcw       <- if (exists("wp_min_child_weight")) wp_min_child_weight else 50L
.wp_feats     <- if (exists("wp_feature_names")) wp_feature_names else NULL
.wp_obj       <- if (exists("wp_objective")) wp_objective else "binary:logistic"
wp_model <- train_wp_model(wp_data, nrounds = 500L, max_depth = .wp_max_depth,
                           eta = .wp_eta, min_child_weight = .wp_mcw,
                           feature_names = .wp_feats, objective = .wp_obj)
rm(wp_data); gc(verbose = FALSE)

# ============================================================================
# 4. Save model
# ============================================================================

cli_h2("Step 3: Save Model")

save_wp_model(wp_model, MODEL_DIR)

cli_h1("Complete!")
