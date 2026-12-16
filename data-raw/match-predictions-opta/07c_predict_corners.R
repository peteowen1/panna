# 07c_predict_corners.R
# Fit and score the Wave 3 Dual-Head Mirrored Elastic-Net Football Corners model
# (h5_dual_head_sym_tot_enet_residual) on upcoming fixtures.
#
# Combines strictly causal date-batched NB-Kalman corners/shots/fouls/Elo
# features from Football-Data Euro-10 archives (2021-22..2026-27) with strictly
# pre-match Opta lineup/skill features (crosses, opp-box touches, blocks,
# clearances, open-play xG, EPR) from 04_match_dataset.rds (backfilling
# unplayed fixtures with Lag-1 Predicted-XI). Falls back cleanly to
# corners_v2_kalman_nb when glmnet or Opta features are unavailable.

# 1. Setup ----

suppressPackageStartupMessages({
  library(data.table)
})
if (!exists("fit_corners_mirrored_enet", mode = "function")) {
  devtools::load_all(quiet = TRUE)
}

# 2. Configuration ----

if (!exists("cache_dir", inherits = FALSE)) {
  cache_dir <- file.path("data-raw", "cache-predictions-opta")
}
if (!dir.exists(cache_dir)) dir.create(cache_dir, recursive = TRUE)

if (!exists("corners_fd_dir", inherits = FALSE)) {
  corners_fd_dir <- Sys.getenv("PANNA_FOOTBALL_DATA_DIR", "C:/dev/local_odds_cache/football-data")
}
if (!exists("corners_seasons", inherits = FALSE)) {
  corners_seasons <- c("2021-22", "2022-23", "2023-24", "2024-25", "2025-26", "2026-27")
}
if (!exists("corners_leagues", inherits = FALSE)) {
  corners_leagues <- c("ENG", "ENG2", "ESP", "GER", "ITA", "FRA", "NED", "POR", "SCO", "TUR",
                       "UCL", "UEL", "UECL")
}

corners_model_path   <- file.path(cache_dir, "07c_corners_model.rds")
corners_parquet_path <- file.path(cache_dir, "corners_predictions.parquet")
corners_csv_path     <- file.path(cache_dir, "corners_predictions.csv")

FD_MAP <- c(
  E0 = "ENG", E1 = "ENG2", SP1 = "ESP", D1 = "GER", I1 = "ITA",
  F1 = "FRA", N1 = "NED", P1 = "POR", SC0 = "SCO", T1 = "TUR"
)

OPTA_CORNERS_COLS <- c(
  "home_sk_att_crosses", "away_sk_att_crosses",
  "home_sk_att_shots", "away_sk_att_shots",
  "home_sk_att_shots_on_target", "away_sk_att_shots_on_target",
  "home_sk_att_touches_opp_box", "away_sk_att_touches_opp_box",
  "home_sk_def_blocks", "away_sk_def_blocks",
  "home_sk_def_clearances", "away_sk_def_clearances",
  "home_sk_def_aerial_won", "away_sk_def_aerial_won",
  "home_sk_att_composite", "away_sk_att_composite",
  "home_sk_def_composite", "away_sk_def_composite",
  "has_sk_data", "home_sum_epr", "away_sum_epr", "epr_diff",
  "home_sum_panna", "away_sum_panna", "panna_diff",
  "home_roll_op_xg_for", "away_roll_op_xg_for",
  "home_roll_op_xg_ag", "away_roll_op_xg_ag",
  "home_roll_offsides_provoked", "away_roll_offsides_provoked",
  "sum_high_line", "tot_op_xg_matchup"
)

.sim_team_name <- function(a, b) {
  if (!nzchar(a) || !nzchar(b)) return(0.0)
  if (a == b || grepl(a, b, fixed = TRUE) || grepl(b, a, fixed = TRUE)) return(1.0)
  ta <- unique(strsplit(a, " ", fixed = TRUE)[[1]])
  tb <- unique(strsplit(b, " ", fixed = TRUE)[[1]])
  jac <- length(intersect(ta, tb)) / max(1L, length(union(ta, tb)))
  d <- as.numeric(utils::adist(a, b)) / max(nchar(a), nchar(b))
  max(jac, 1.0 - d)
}

message("\n=== Football Corners Mirrored Elastic-Net Pipeline (07c) ===\n")

if (!dir.exists(corners_fd_dir)) {
  stop(sprintf("Football-Data directory not found: %s", corners_fd_dir), call. = FALSE)
}

# 3. Load & Deduplicate Historical Euro-10 Matches (ZERO odds columns) ----

fd_frames <- list()
for (szn in corners_seasons) {
  sdir <- file.path(corners_fd_dir, szn)
  if (!dir.exists(sdir)) next
  syr <- as.integer(substr(szn, 1L, 4L)) + 1L
  fs <- list.files(sdir, pattern = "\\.csv$", full.names = TRUE)
  if (length(fs) == 0L) next
  # Sort oldest -> newest so deduplication keeping last retains freshest scrape
  fs <- fs[order(file.info(fs)$mtime)]
  for (fp in fs) {
    lg_code <- sub("(_.*)?\\.csv$", "", basename(fp))
    lg <- unname(FD_MAP[lg_code])
    if (is.na(lg)) next
    x <- tryCatch(data.table::fread(fp, fill = TRUE, showProgress = FALSE), error = function(e) NULL)
    if (is.null(x) || !all(c("Date", "HomeTeam", "AwayTeam", "HC", "AC") %in% names(x))) next
    dt_p <- suppressWarnings(as.Date(x$Date, format = "%d/%m/%Y"))
    na_i <- is.na(dt_p)
    if (any(na_i)) dt_p[na_i] <- suppressWarnings(as.Date(x$Date[na_i], format = "%d/%m/%y"))
    num_c <- function(cn) if (cn %in% names(x)) suppressWarnings(as.numeric(x[[cn]])) else rep(NA_real_, nrow(x))
    sub_dt <- data.table::data.table(
      match_date      = dt_p,
      season          = szn,
      season_end_year = syr,
      league          = lg,
      home_team       = as.character(x$HomeTeam),
      away_team       = as.character(x$AwayTeam),
      ht_key          = .corners_norm_team(x$HomeTeam),
      at_key          = .corners_norm_team(x$AwayTeam),
      HC              = num_c("HC"),
      AC              = num_c("AC"),
      HS              = num_c("HS"),
      AS              = num_c("AS"),
      HST             = num_c("HST"),
      AST             = num_c("AST"),
      HF              = num_c("HF"),
      AF              = num_c("AF"),
      FTHG            = num_c("FTHG"),
      FTAG            = num_c("FTAG"),
      src_mtime       = as.numeric(file.info(fp)$mtime)
    )
    sub_dt <- sub_dt[!is.na(match_date) & is.finite(HC) & is.finite(AC)]
    if (nrow(sub_dt) > 0L) fd_frames[[length(fd_frames) + 1L]] <- sub_dt
  }
}

if (length(fd_frames) == 0L) {
  stop("0 historical Football-Data matches with HC/AC loaded.", call. = FALSE)
}

hist_dt <- data.table::rbindlist(fd_frames, fill = TRUE)
data.table::setorder(hist_dt, src_mtime, match_date, league, ht_key, at_key)
hist_dt <- unique(hist_dt, by = c("match_date", "league", "ht_key", "at_key"), fromLast = TRUE)
hist_dt[, src_mtime := NULL]
data.table::setorder(hist_dt, match_date, league, ht_key, at_key)
hist_dt[, match_id := sprintf("fd_%s_%s_%05d", season, league, seq_len(.N))]

message(sprintf("  Loaded %d unique Euro-10 matches with corners (%s to %s)",
                nrow(hist_dt), as.character(min(hist_dt$match_date)), as.character(max(hist_dt$match_date))))

# 4. Load Pre-Match Opta Lineup/Skill Features & Upcoming Fixtures ----

md_path <- file.path(cache_dir, "04_match_dataset.rds")
upcoming_fx <- NULL
has_md <- file.exists(md_path)

if (has_md) {
  md_raw <- readRDS(md_path)
  md_all <- as.data.frame(md_raw)
  # Backfill T-24h Lag-1 Predicted-XI features on unplayed fixtures (confirmed XIs untouched)
  md_all <- fill_predicted_xi_for_fixtures(md_all, fixtures_only = TRUE)
  md_dt <- data.table::as.data.table(md_all)
  md_dt[, md_date := suppressWarnings(as.Date(substr(as.character(match_date), 1L, 10L)))]

  # 4a. Join strictly pre-match Opta features onto historical Euro-10 matches
  md_keep <- intersect(OPTA_CORNERS_COLS, names(md_dt))
  if (length(md_keep) > 0L) {
    md_hist <- md_dt[
      season_end_year >= 2022L & league %in% unname(FD_MAP) & !is.na(md_date),
      c("md_date", "league", "home_team", "away_team", md_keep),
      with = FALSE
    ]
    md_hist[, `:=`(md_ht = .corners_norm_team(home_team), md_at = .corners_norm_team(away_team))]
    md_hist[, `:=`(home_team = NULL, away_team = NULL)]

    fd_lk <- hist_dt[, .(match_id, league, match_date, ht_key, at_key)]
    cands <- data.table::rbindlist(lapply(-1:1, function(sh) {
      merge(fd_lk, data.table::copy(md_hist)[, match_date := md_date + sh],
            by = c("league", "match_date"), allow.cartesian = TRUE)
    }))
    if (nrow(cands) > 0L) {
      uph <- unique(cands[, .(ht_key, md_ht)]); uph[, sh := mapply(.sim_team_name, ht_key, md_ht)]
      upa <- unique(cands[, .(at_key, md_at)]); upa[, sa := mapply(.sim_team_name, at_key, md_at)]
      cands <- merge(cands, uph, by = c("ht_key", "md_ht"))
      cands <- merge(cands, upa, by = c("at_key", "md_at"))
      cands[, `:=`(min_sim = pmin(sh, sa), mean_sim = 0.5 * (sh + sa),
                   dgap = abs(as.integer(match_date - md_date)))]
      cands <- cands[min_sim >= 0.50 & mean_sim >= 0.65]
      data.table::setorder(cands, -mean_sim, dgap)
      cands <- unique(cands, by = "match_id")
      hist_dt <- merge(hist_dt, cands[, c("match_id", md_keep), with = FALSE],
                       by = "match_id", all.x = TRUE, sort = FALSE)
      data.table::setorder(hist_dt, match_date, match_id)
      n_matched_opta <- sum(is.finite(hist_dt$home_sum_epr))
      message(sprintf("  Joined Opta pre-match features onto %d/%d historical matches (%.1f%%)",
                      n_matched_opta, nrow(hist_dt), 100 * n_matched_opta / nrow(hist_dt)))
    }
  }

  # 4b. Select upcoming fixtures (today UTC - 1 day onward across Euro-10 + UEFA cups)
  today_utc <- as.Date(format(Sys.time(), "%Y-%m-%d", tz = "UTC"))
  fx_keep <- unique(c(
    intersect(c("match_id", "match_date", "league", "season", "season_end_year",
                "home_team", "away_team", "home_field", "is_neutral_venue"), names(md_dt)),
    md_keep
  ))
  fx_dt <- md_dt[
    split == "fixture" & league %in% corners_leagues &
      !is.na(md_date) & md_date >= (today_utc - 1L),
    ..fx_keep
  ]
  if (nrow(fx_dt) > 0L) {
    fx_dt[, match_date := substr(as.character(match_date), 1L, 10L)]
    data.table::setorder(fx_dt, match_date, league, home_team, away_team)
    fx_dt <- unique(fx_dt, by = "match_id")
    upcoming_fx <- as.data.frame(fx_dt)
    message(sprintf("  Selected %d upcoming fixtures (%s to %s across %d leagues)",
                    nrow(upcoming_fx), min(upcoming_fx$match_date), max(upcoming_fx$match_date),
                    length(unique(upcoming_fx$league))))
  } else {
    message("  No upcoming fixtures found in 04_match_dataset.rds for window.")
  }
} else {
  warning("04_match_dataset.rds not found; running corners model without Opta lineup features (graceful fallback).",
          call. = FALSE)
}

# 5. Build Causal Kalman/Elo/S2C Features & Fit Mirrored Elastic-Net Model ----

feat_res <- build_corners_causal_features(hist_dt, fixtures_df = upcoming_fx)

corners_model <- fit_corners_mirrored_enet(
  feat_res$history,
  min_matches = 8L
)

message(sprintf(
  "  Fitted %s (n_train=%d, enet_active=%s, alpha=%.2f, lam=%.4f, wt=%.2f, sym_alp=%.2f, sym_lam=%.3f, ws=%.2f, r_tot=%.2f, cv_dLL=%+.6f)",
  corners_model$model_version, corners_model$n_train, corners_model$enet_active,
  ifelse(is.finite(corners_model$best_alpha), corners_model$best_alpha, NA_real_),
  ifelse(is.finite(corners_model$best_lam), corners_model$best_lam, NA_real_),
  corners_model$best_wt,
  ifelse(is.finite(corners_model$best_sym_alp), corners_model$best_sym_alp, NA_real_),
  ifelse(is.finite(corners_model$best_sym_lam), corners_model$best_sym_lam, NA_real_),
  corners_model$best_ws,
  corners_model$r_tot, corners_model$cv_delta_ll
))

saveRDS(corners_model, corners_model_path)
message(sprintf("  Saved model: %s", corners_model_path))

# 6. Score Upcoming Fixtures & Validate Invariants ----

if (!is.null(feat_res$fixtures) && nrow(feat_res$fixtures) > 0L) {
  fx_in <- feat_res$fixtures
  preds <- predict_corners_mirrored_enet(corners_model, fx_in)

  # Exact H/A mirror symmetry sentinel on first 25 fixtures
  n_chk <- min(25L, nrow(fx_in))
  chk_o <- predict_corners_mirrored_enet(corners_model, fx_in[seq_len(n_chk), , drop = FALSE])
  chk_m <- predict_corners_mirrored_enet(corners_model, mirror_corners_rows(fx_in[seq_len(n_chk), , drop = FALSE]))
  max_sym_err <- max(
    abs(chk_o$exp_home_corners - chk_m$exp_away_corners),
    abs(chk_o$exp_away_corners - chk_m$exp_home_corners),
    abs(chk_o$exp_total_corners - chk_m$exp_total_corners),
    abs(chk_o$prob_over_95 - chk_m$prob_over_95)
  )
  if (!is.finite(max_sym_err) || max_sym_err > 1e-12) {
    stop(sprintf("H/A mirror symmetry check FAILED: max_err = %.3e > 1e-12", max_sym_err), call. = FALSE)
  }

  # Strict validity gates: zero NaNs, positive means, O/U monotonicity, 3-way simplex
  num_cols <- c("exp_home_corners", "exp_away_corners", "exp_total_corners", "r_tot",
                "prob_over_85", "prob_over_95", "prob_over_105", "prob_over_115", "prob_over_125",
                "prob_3way_u10", "prob_3way_10_12", "prob_3way_o12")
  for (cl in num_cols) {
    if (any(!is.finite(preds[[cl]]))) {
      stop(sprintf("Non-finite value detected in corners output column '%s'", cl), call. = FALSE)
    }
  }
  if (any(preds$exp_home_corners <= 0 | preds$exp_away_corners <= 0 | preds$exp_total_corners <= 0)) {
    stop("Non-positive expected corners detected.", call. = FALSE)
  }
  if (any(preds$prob_over_85 < preds$prob_over_95 - 1e-12 |
          preds$prob_over_95 < preds$prob_over_105 - 1e-12 |
          preds$prob_over_105 < preds$prob_over_115 - 1e-12 |
          preds$prob_over_115 < preds$prob_over_125 - 1e-12)) {
    stop("O/U probability monotonicity violation detected.", call. = FALSE)
  }
  tri_sum_err <- max(abs(preds$prob_3way_u10 + preds$prob_3way_10_12 + preds$prob_3way_o12 - 1.0))
  if (tri_sum_err > 1e-12) {
    stop(sprintf("3-way corner probabilities do not sum to 1 (max err %.3e)", tri_sum_err), call. = FALSE)
  }

  has_opta <- if ("home_sk_att_crosses" %in% names(fx_in) && "away_sk_att_crosses" %in% names(fx_in)) {
    is.finite(fx_in$home_sk_att_crosses) & is.finite(fx_in$away_sk_att_crosses)
  } else {
    rep(FALSE, nrow(fx_in))
  }

  out_df <- data.frame(
    match_id          = as.character(fx_in$match_id),
    match_date        = as.character(fx_in$match_date),
    league            = as.character(fx_in$league),
    season            = if ("season" %in% names(fx_in)) as.character(fx_in$season) else NA_character_,
    home_team         = as.character(fx_in$home_team),
    away_team         = as.character(fx_in$away_team),
    status            = rep("fixture", nrow(fx_in)),
    exp_home_corners  = round(preds$exp_home_corners, 4),
    exp_away_corners  = round(preds$exp_away_corners, 4),
    exp_total_corners = round(preds$exp_total_corners, 4),
    r_tot             = round(preds$r_tot, 4),
    prob_over_85      = round(preds$prob_over_85, 5),
    prob_over_95      = round(preds$prob_over_95, 5),
    prob_over_105     = round(preds$prob_over_105, 5),
    prob_over_115     = round(preds$prob_over_115, 5),
    prob_over_125     = round(preds$prob_over_125, 5),
    prob_3way_u10     = round(preds$prob_3way_u10, 5),
    prob_3way_10_12   = round(preds$prob_3way_10_12, 5),
    prob_3way_o12     = round(preds$prob_3way_o12, 5),
    min_n_c           = as.integer(round(fx_in$min_n_c)),
    has_opta_features = as.logical(has_opta),
    enet_applied      = as.logical(preds$enet_applied),
    model_version     = as.character(preds$model_version),
    generated_utc     = rep(format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), nrow(fx_in)),
    stringsAsFactors  = FALSE
  )

  # Write SNAPPY Parquet (DuckDB-WASM / Hyparquet compatible) + CSV
  arrow::write_parquet(out_df, corners_parquet_path, compression = "snappy")
  utils::write.csv(out_df, corners_csv_path, row.names = FALSE)

  if (exists("publish_files", envir = .GlobalEnv)) {
    publish_files$blog_latest <<- c(publish_files$blog_latest, corners_parquet_path)
  }

  message(sprintf(
    "  Scored %d upcoming fixtures | mirror_err=%.2e | total corners median=%.2f (range %.2f..%.2f) | Opta coverage=%.1f%%",
    nrow(out_df), max_sym_err,
    stats::median(out_df$exp_total_corners),
    min(out_df$exp_total_corners), max(out_df$exp_total_corners),
    100 * mean(out_df$has_opta_features)
  ))
  message(sprintf("  Written Parquet: %s", corners_parquet_path))
  message(sprintf("  Written CSV:     %s", corners_csv_path))
}
