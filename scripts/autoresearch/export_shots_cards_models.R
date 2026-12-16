#!/usr/bin/env Rscript
# ==============================================================================
# Export Compact Calibrated Football Cards, Shots & SOT Model JSONs
#
# Serializes the 3 promoted locked-OOS autoresearch champions from
# scripts/autoresearch/candidate_shots_cards.R into compact, self-contained
# JSON artifacts suitable for R2 publishing (inthegame-data/football/):
#   - cards_model_v1.json (cards_h5_direct_szn_drift_offset)
#   - shots_model_v1.json (shots_h2_dual_head_mirrored_enet + embedded sot model)
#   - sot_model_v1.json   (sot_h2_gamestate_hetero_nb_disp)
#
# Usage:
#   Rscript --vanilla scripts/autoresearch/export_shots_cards_models.R [out_dir]
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(glmnet)
  library(jsonlite)
})

args <- commandArgs(trailingOnly = TRUE)
out_dir <- if (length(args) >= 1L && nzchar(args[1])) args[1] else {
  "C:/dev/local_odds_cache/panna_clean_asof/exported_models"
}
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

script_dir <- "C:/dev/pannaverse/panna/scripts/autoresearch"
source(file.path(script_dir, "candidate_shots_cards.R"))

feat_cache <- "C:/dev/local_odds_cache/panna_clean_asof/autoresearch_shots_cards_features_v1.rds"
if (!file.exists(feat_cache)) {
  stop("Feature cache missing; run eval_shots_cards.R first.", call. = FALSE)
}
dt <- as.data.table(readRDS(feat_cache))
dt <- dt[season_end_year <= 2026L & is.finite(tot_cards) & is.finite(tot_shots) & is.finite(tot_sot)]
setorder(dt, match_date, match_id)

extract_nb_glm <- function(m, feat_names) {
  list(
    intercept = round(as.numeric(m$b0), 6),
    features  = as.character(feat_names),
    means     = round(as.numeric(m$xm), 6),
    sds       = round(as.numeric(m$xs), 6),
    weights   = round(as.numeric(m$w), 6)
  )
}

extract_glmnet <- function(gf, lam, feat_names) {
  cf <- as.matrix(stats::coef(gf, s = lam))
  b0 <- as.numeric(cf[1L, 1L])
  w  <- as.numeric(cf[-1L, 1L])
  nz <- which(abs(w) > 1e-8)
  list(
    intercept       = round(b0, 6),
    lambda          = as.numeric(lam),
    n_total         = length(w),
    n_nonzero       = length(nz),
    nonzero_weights = if (length(nz) > 0L) {
      stats::setNames(as.list(round(w[nz], 6)), feat_names[nz])
    } else {
      stats::setNames(list(), character(0))
    }
  )
}

serialize_model <- function(target, mod, tr_df, oos_meta, extra_fields = list()) {
  # Determine feature names from builders
  if (target == "cards") {
    bm_m <- .sc_cards_h2_mats(tr_df[1:5])
    tm_m <- .sc_cards_team_pair_mats(tr_df[1:5], mod$tm_stats)
    sm_m <- .sc_cards_sym_mat(tr_df[1:5], tm_m, mod$sym_stats)
    disp_names <- c("log_mu", "tm_disp", "ref_disp", "abs_elo", "red_prop", "stakes_sm")
    bm_out <- list(
      w_tot_vs_ha = as.numeric(mod$bm_full$w),
      total_glm   = extract_nb_glm(mod$bm_full$mt, colnames(bm_m$X_tot)),
      home_glm    = extract_nb_glm(mod$bm_full$mh, colnames(bm_m$X_h)),
      away_glm    = extract_nb_glm(mod$bm_full$ma, colnames(bm_m$X_a))
    )
  } else if (target == "shots") {
    tm_m <- .sc_shots_team_pair_mats(tr_df[1:5], mod$tm_stats)
    sm_m <- .sc_shots_sym_mat(tr_df[1:5], tm_m, mod$sym_stats)
    disp_names <- NULL
    bm_out <- list(
      w_tot_vs_ha = 0.5,
      total_glm   = extract_nb_glm(mod$bm_full$mt, mod$bm_full$f_tot),
      home_glm    = extract_nb_glm(mod$bm_full$mh, mod$bm_full$f_h),
      away_glm    = extract_nb_glm(mod$bm_full$ma, mod$bm_full$f_a)
    )
  } else {
    tm_m <- .sc_shots_team_pair_mats(tr_df[1:5], mod$tm_stats)
    sm_m <- .sc_sot_sym_mat(tr_df[1:5], tm_m, mod$sym_stats)
    disp_names <- c("log_mu", "abs_elo", "abs_epr", "tm_disp", "tot_opxg", "gk_sum")
    bm_out <- list(
      w_tot_vs_ha = 0.5,
      total_glm   = extract_nb_glm(mod$bm_full$mt, mod$bm_full$f_tot),
      home_glm    = extract_nb_glm(mod$bm_full$mh, mod$bm_full$f_h),
      away_glm    = extract_nb_glm(mod$bm_full$ma, mod$bm_full$f_a)
    )
  }

  tm_names <- colnames(tm_m$Mh)
  sm_names <- colnames(sm_m$X)
  wt <- as.numeric(mod$best_wt)
  ws <- as.numeric(mod$best_ws)
  wb <- 1.0 - wt - ws

  disp_out <- if (!is.null(mod$disp_par) && !is.null(disp_names)) {
    list(
      type      = "heteroscedastic_log_r",
      r_const   = round(as.numeric(mod$r_tot), 4),
      intercept = round(as.numeric(mod$disp_par[1L]), 6),
      features  = disp_names,
      means     = round(as.numeric(mod$disp_stats$cm), 6),
      sds       = round(as.numeric(mod$disp_stats$cs), 6),
      weights   = round(as.numeric(mod$disp_par[-1L]), 6),
      r_clip    = c(4.0, 400.0)
    )
  } else {
    list(
      type    = "constant_mle_r",
      r_const = round(as.numeric(mod$r_tot), 4)
    )
  }

  obj <- list(
    schema_version  = "1.0",
    target          = target,
    model_version   = as.character(mod$name),
    exported_utc    = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    train_seasons   = c("2021-22", "2022-23", "2023-24", "2024-25", "2025-26"),
    train_n         = as.integer(nrow(tr_df)),
    locked_oos_2025_26 = oos_meta,
    blend_weights   = list(w_base = round(wb, 4), w_team_enet = round(wt, 4), w_sym_enet = round(ws, 4)),
    base_nb_glm     = bm_out,
    head1_mirrored_enet = c(
      list(
        alpha    = as.numeric(mod$best_alpha),
        features = tm_names,
        means    = round(as.numeric(mod$tm_stats$med), 6),
        sds      = round(as.numeric(mod$tm_stats$sd_), 6)
      ),
      extract_glmnet(mod$glm_fit, mod$best_lam, tm_names)
    ),
    head2_symmetric_enet = c(
      list(
        alpha       = as.numeric(mod$best_sym_alp),
        keep_base_idx = which(mod$sym_stats$keep),
        extra_means = round(as.numeric(mod$sym_stats$med), 6),
        extra_sds   = round(as.numeric(mod$sym_stats$sd_), 6),
        features    = sm_names
      ),
      extract_glmnet(mod$sym_fit, mod$best_sym_lam, sm_names)
    ),
    nb_dispersion = disp_out
  )
  c(obj, extra_fields)
}

cat("Fitting promoted champions on full 2021-22..2025-26 Euro-10 (n =", nrow(dt), ")...\n")
m_cards <- fit_candidate(copy(dt), target = "cards")
m_shots <- fit_candidate(copy(dt), target = "shots")
m_sot   <- fit_candidate(copy(dt), target = "sot")

cards_json <- serialize_model(
  "cards", m_cards, dt,
  oos_meta = list(
    oos_n = 3450L, baseline_ll = 2.154359, model_ll = 2.135129,
    delta_ll_vs_baseline = -0.019230, dm_t_stat = -6.5114,
    cluster_bootstrap_p = 0.0, dm_p = 0.0,
    ou35_ll = 0.649174, ou45_ll = 0.631462, ou55_ll = 0.518052,
    mae = 1.6741, rmse = 2.1376,
    betfair_close_n = 698L, betfair_delta_ll = 0.019507,
    gate_pass = TRUE
  ),
  extra_fields = list(
    lines = c(2.5, 3.5, 4.5, 5.5),
    booking_points_multiplier = round(mean(dt$booking_pts) / mean(dt$tot_cards), 4),
    direct_season_drift_offset = TRUE
  )
)

sot_json <- serialize_model(
  "sot", m_sot, dt,
  oos_meta = list(
    oos_n = 3450L, baseline_ll = 2.499872, model_ll = 2.499015,
    delta_ll_vs_baseline = -0.000857, dm_t_stat = -3.7407,
    cluster_bootstrap_p = 0.0, dm_p = 0.000590,
    ou75_ll = 0.637540, ou85_ll = 0.668672, ou95_ll = 0.634210,
    mae = 2.3808, rmse = 2.9792,
    gate_pass = TRUE
  ),
  extra_fields = list(lines = c(6.5, 7.5, 8.5, 9.5, 10.5))
)

shots_json <- serialize_model(
  "shots", m_shots, dt,
  oos_meta = list(
    oos_n = 3450L, baseline_ll = 3.136003, model_ll = 3.134526,
    delta_ll_vs_baseline = -0.001477, dm_t_stat = -3.4078,
    cluster_bootstrap_p = 0.0, dm_p = 0.001533,
    ou225_ll = 0.596302, ou245_ll = 0.661566, ou265_ll = 0.645963,
    mae = 4.4232, rmse = 5.5988,
    gate_pass = TRUE
  ),
  extra_fields = list(
    lines = c(21.5, 22.5, 23.5, 24.5, 25.5, 26.5, 27.5),
    sot_submodel = sot_json
  )
)

p_cards <- file.path(out_dir, "cards_model_v1.json")
p_shots <- file.path(out_dir, "shots_model_v1.json")
p_sot   <- file.path(out_dir, "sot_model_v1.json")

jsonlite::write_json(cards_json, p_cards, auto_unbox = TRUE, pretty = TRUE, digits = 6)
jsonlite::write_json(shots_json, p_shots, auto_unbox = TRUE, pretty = TRUE, digits = 6)
jsonlite::write_json(sot_json,   p_sot,   auto_unbox = TRUE, pretty = TRUE, digits = 6)

cat(sprintf("Exported:\n  %s (%d bytes)\n  %s (%d bytes)\n  %s (%d bytes)\n",
            p_cards, file.info(p_cards)$size,
            p_shots, file.info(p_shots)$size,
            p_sot,   file.info(p_sot)$size))
