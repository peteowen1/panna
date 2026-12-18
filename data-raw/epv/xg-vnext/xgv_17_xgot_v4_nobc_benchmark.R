# xGOT v4 (strictly leak-free, zero big_chance / zero q89): benchmark & production fit.
# =============================================================================
# Drops hindsight-biased `is_big_chance` (+23.1pp blinded), `q89` (+2.85pp blinded / 22.2x OOB),
# and dead constant `q117` from xgot_model_v3_2, and adds:
#   - 6 pure-derived pre-shot assist/cutback/tempo geometry features (shared with xG v6_nobc)
#   - 3 pure-derived post-shot xGOT geometry features (from existing x, y, gm_y, gm_z, distance_to_goal):
#       gm_y_abs         = abs(gm_y - 50)
#       shot_across_goal = as.integer((y - 50) * (gm_y - 50) < 0)
#       gm_z_per_dist    = gm_z / pmax(distance_to_goal, 1)
# Benchmarks against cached `xgot_prod_cv_2.rds` (v3.2 OOF) on:
#   1. Temporal holdout (2025-26 & 2026-27)
#   2. Multi-season calibration (2021-2026)
#   3. Goalkeeper GSAA (xGOT - Goals Conceded) YoY repeatability & Mean xGOT on Goals
#   4. Saves native `xgot_model_v4_nobc.rds` (`na_is_missing = TRUE`, `penalty_xg`, `penalty_xg_by_season`).
#
# Run from C:\dev\pannaverse\panna:
#   Rscript data-raw/epv/xg-vnext/xgv_17_xgot_v4_nobc_benchmark.R

suppressMessages({
  library(data.table)
  library(arrow)
  library(dplyr)
  library(xgboost)
  devtools::load_all(quiet = TRUE)
})

OD <- "C:/dev/pannaverse/pannadata/data/opta/"
X  <- "data-raw/cache/epv/xg-vnext"
OUT_DIR <- file.path(X, "v4_xgot_nobc")
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)
say <- function(...) { cat(format(Sys.time(), "%H:%M:%S "), ..., "\n", sep = ""); flush.console() }

# ---- 1. Reconstruct exact v3.2 xGOT dataset (aligned to cached xgot_prod_cv_2.rds) ----
sh <- as.data.table(collect(open_dataset(paste0(OD, "opta_shot_events.parquet"))))
sh[, event_id := as.character(event_id)]
ft <- as.data.table(prepare_shots_for_xgot(as.data.frame(sh)))
ft[, event_id := as.character(event_id)]
ft <- ft[is_penalty == 0]

sf <- as.data.table(read_parquet(file.path(X, "shot_features.parquet")))
sf[, event_id := as.character(event_id)]
CTX <- c("season_num", "competition", "season", "period_id", "q23", "q89", "q117", "q215", "q154", "rebound",
         "has_assist", "a2", "a4", "a195", "a155", "a156", "a168", "a1", "a5", "a6", "a107", "a_len", "a_x", "a_y",
         "poss_secs", "poss_passes", "score_diff", "minute", "foot_share")
ft <- merge(ft, sf[, c("match_id", "event_id", CTX), with = FALSE], by = c("match_id", "event_id"))
ft <- ft[period_id %in% 1:4 & !is.na(rebound) & !is.na(season_num)]
cov <- ft[, .(nongoal = sum(is_goal == 0)), by = .(competition, season)]
ft <- ft[!cov[nongoal == 0], on = .(competition, season)]

fp <- read_parquet(file.path(X, "feed_passes.parquet"))
ft <- ft[match_id %in% fp$match_id[fp$full_feed]]

dcf <- read_parquet(file.path(X, "direct_corner_flags.parquet"))
ft[, q263 := paste(match_id, event_id) %in% paste(dcf$match_id, dcf$event_id)]
dc <- .is_direct_corner(ft$x, ft$y, fifelse(ft$is_corner %in% 1, "Corner", ""), ft$q263)
ft <- ft[!dc][, q263 := NULL]
ft[, goal := is_goal]

# Merge team_id for keeper / team-against GSAA evaluation
tm_lk <- unique(sh[, .(match_id = as.character(match_id), event_id, team_id = as.character(team_id))], by = c("match_id", "event_id"))
ft[, match_id := as.character(match_id)]
ft <- merge(ft, tm_lk, by = c("match_id", "event_id"), all.x = TRUE)

# Add 6 pre-shot derived geometry features + 3 post-shot xGOT geometry features
has_a <- ft$has_assist %in% c(1L, TRUE) & !is.na(ft$a_x) & !is.na(ft$a_y)
ft[, `:=`(
  assist_dx           = fifelse(has_a, x - a_x, NA_real_),
  assist_abs_dy       = fifelse(has_a, abs(y - a_y), NA_real_),
  assist_dist_to_goal = fifelse(has_a, sqrt(((100 - a_x) * 1.05)^2 + ((50 - a_y) * 0.68)^2), NA_real_),
  assist_angle_change = fifelse(
    has_a,
    abs(atan2((50 - y) * 0.68, pmax(100 - x, 0.1) * 1.05) -
        atan2((50 - a_y) * 0.68, pmax(100 - a_x, 0.1) * 1.05)),
    NA_real_
  ),
  is_cutback_geom     = as.integer(has_a & a_x > 88 & x < a_x & abs(y - a_y) >= 8),
  poss_tempo          = fifelse(!is.na(poss_secs) & !is.na(poss_passes), poss_passes / pmax(poss_secs, 1), NA_real_),
  gm_y_abs            = abs(gm_y - 50),
  shot_across_goal    = as.integer((y - 50) * (gm_y - 50) < 0),
  gm_z_per_dist       = gm_z / pmax(distance_to_goal, 1)
)]

v3_obj <- readRDS(file.path(X, "xgot_model_v3_2.rds"))
G2_V3 <- v3_obj$feature_names
G2_V4_BASE <- setdiff(G2_V3, c("is_big_chance", "q89", "q117"))
DERIVED_PRE6 <- c("assist_dx", "assist_abs_dy", "assist_dist_to_goal", "assist_angle_change", "is_cutback_geom", "poss_tempo")
DERIVED_POST3 <- c("gm_y_abs", "shot_across_goal", "gm_z_per_dist")
G2_V4_FULL <- c(G2_V4_BASE, DERIVED_PRE6, DERIVED_POST3)

for (v in unique(c(G2_V3, G2_V4_FULL))) {
  if (is.logical(ft[[v]])) set(ft, j = v, value = as.integer(ft[[v]]))
}

say("Clean xGOT dataset: ", format(nrow(ft), big.mark = ","), " on-target shots across ", uniqueN(ft$match_id),
    " matches (", min(ft$season_num), "-", max(ft$season_num), ")")
say("Features: v3.2=", length(G2_V3), " | v4_base=", length(G2_V4_BASE), " | v4_full=", length(G2_V4_FULL))

PAR <- list(
  objective = "binary:logistic", eval_metric = "logloss", tree_method = "hist",
  max_depth = 6L, min_child_weight = 50L, eta = 0.1,
  subsample = 0.8, colsample_bytree = 0.8, nthread = 22
)

ll <- function(y, p) { p <- pmin(pmax(p, 1e-6), 1 - 1e-6); -mean(y * log(p) + (1 - y) * log(1 - p)) }
auc_fast <- function(y, p) {
  r <- frank(p); n1 <- sum(y == 1L); n0 <- sum(y == 0L)
  (sum(r[y == 1L]) - n1 * (n1 + 1) / 2) / (as.numeric(n1) * as.numeric(n0))
}

# ---- 2. Temporal Holdout (Train <= 2024-25 -> Test 2025-26 & 2026-27) ----
tr <- ft[season_num <= 2025]; teA <- ft[season_num == 2026]; teB <- ft[season_num == 2027]
set.seed(2026)
tr_mids <- unique(tr$match_id)
val_mids <- sample(tr_mids, round(0.20 * length(tr_mids)))
is_val <- tr$match_id %chin% val_mids

SETS_T <- list(V3_ref = G2_V3, V4_nobc_base = G2_V4_BASE, V4_nobc_full = G2_V4_FULL)
temp_rows <- list()
for (nm in names(SETS_T)) {
  fs <- SETS_T[[nm]]
  t0 <- Sys.time()
  d_in  <- xgb.DMatrix(as.matrix(tr[!is_val, ..fs]), label = tr$goal[!is_val], missing = NA)
  d_val <- xgb.DMatrix(as.matrix(tr[is_val, ..fs]),  label = tr$goal[is_val],  missing = NA)
  m_es <- xgb.train(params = PAR, data = d_in, nrounds = 2000, evals = list(val = d_val), early_stopping_rounds = 40, verbose = 0)
  best <- m_es$early_stop$best_iteration %||% m_es$best_iteration %||% 600L
  m <- xgb.train(params = PAR, data = xgb.DMatrix(as.matrix(tr[, ..fs]), label = tr$goal, missing = NA), nrounds = best, verbose = 0)
  say("Temporal ", nm, ": rounds=", best, " (", round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1), "s)")
  for (tnm in c("2025-26", "2026-27")) {
    te <- if (tnm == "2025-26") teA else teB
    pr <- predict(m, xgb.DMatrix(as.matrix(te[, ..fs]), missing = NA))
    temp_rows[[length(temp_rows) + 1L]] <- data.table(
      model = nm, test = tnm, n_shots = nrow(te), n_goals = sum(te$goal), n_features = length(fs),
      rounds = best, logloss = round(ll(te$goal, pr), 5), brier = round(mean((te$goal - pr)^2), 5),
      auc = round(auc_fast(te$goal, pr), 4), goals_per_xgot = round(sum(te$goal) / sum(pr), 4),
      mean_xgot_on_goals = round(mean(pr[te$goal == 1L]), 4)
    )
  }
}
temp_dt <- rbindlist(temp_rows)
fwrite(temp_dt, file.path(OUT_DIR, "xgot_temporal_holdout.csv"))
say("=== xGOT TEMPORAL HOLDOUT (2025-26 & 2026-27) ===")
print(temp_dt)

# ---- 3. Full-Data 5-Fold Match-Grouped OOF (both V3_ref & winning V4_nobc) ----
set.seed(2026)
all_mids <- unique(ft$match_id)
fmap <- setNames(sample(rep(1:5, length.out = length(all_mids))), all_mids)
folds <- lapply(1:5, function(k) which(fmap[ft$match_id] == k))

ll_b <- temp_dt[model == "V4_nobc_base" & test == "2025-26", logloss]
ll_f <- temp_dt[model == "V4_nobc_full" & test == "2025-26", logloss]
WIN_V4 <- if (ll_f <= ll_b) "V4_nobc_full" else "V4_nobc_base"
WIN_FEATS <- SETS_T[[WIN_V4]]
say("Winning leak-free xGOT feature set: ", WIN_V4, " (2025-26 LL: base=", ll_b, " vs full=", ll_f, ")")

oof_res <- list()
for (nm in c("V3_ref", WIN_V4)) {
  fs <- SETS_T[[nm]]
  t0 <- Sys.time()
  dm <- xgb.DMatrix(as.matrix(ft[, ..fs]), label = ft$goal, missing = NA)
  cv <- xgb.cv(params = PAR, data = dm, nrounds = 2000, folds = folds, early_stopping_rounds = 40, prediction = TRUE, verbose = 0)
  el <- cv$evaluation_log
  best <- cv$early_stop$best_iteration %||% cv$best_iteration %||% which.min(el$test_logloss_mean)
  oof <- as.numeric(cv$cv_predict$pred %||% cv$pred)
  oof_res[[nm]] <- list(features = fs, best = best, cv_ll = el$test_logloss_mean[best], el = el, oof = oof)
  say("Full 5-fold OOF ", nm, ": rounds=", best, " | ll=", round(oof_res[[nm]]$cv_ll, 5),
      " (", round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1), "s)")
}
ft[, oof_v3 := oof_res[["V3_ref"]]$oof]
ft[, oof_v4 := oof_res[[WIN_V4]]$oof]

# ---- 4. Team-Defense / Keeper GSAA (xGOT_faced - Goals_conceded) YoY Repeatability ----
fx <- as.data.table(read_parquet(paste0(OD, "opta_fixtures.parquet")))[
  , .(match_id = as.character(match_id), home_team_id = as.character(home_team_id), away_team_id = as.character(away_team_id))
]
ft_def <- merge(ft, fx, by = "match_id", all.x = TRUE)
ft_def[, def_team_id := fifelse(team_id == home_team_id, away_team_id, home_team_id)]

# Also check shooter shot-placement / finishing (Goals - xGOT) AND defensive shot-stopping (xGOT_faced - Goals_conceded)
def_s <- ft_def[!is.na(def_team_id), .(
  sot_faced = .N,
  goals_conceded = sum(goal),
  xgot_v3 = sum(oof_v3),
  xgot_v4 = sum(oof_v4)
), by = .(def_team_id, competition, season_num)]
def_s[, `:=`(
  gsaa_rate_v3 = (xgot_v3 - goals_conceded) / sot_faced,
  gsaa_rate_v4 = (xgot_v4 - goals_conceded) / sot_faced,
  gsaa_tot_v3  = xgot_v3 - goals_conceded,
  gsaa_tot_v4  = xgot_v4 - goals_conceded
)]
def_next <- copy(def_s)[, season_num := season_num - 1L]
yoy_gk <- merge(
  def_s[sot_faced >= 80],
  def_next[sot_faced >= 80, .(def_team_id, competition, season_num, sot_next = sot_faced,
                              gsaa_rate_v3_n = gsaa_rate_v3, gsaa_rate_v4_n = gsaa_rate_v4,
                              gsaa_tot_v3_n = gsaa_tot_v3, gsaa_tot_v4_n = gsaa_tot_v4)],
  by = c("def_team_id", "competition", "season_num")
)
g1 <- ft[goal == 1L]
mean_xgot_g_v3 <- mean(g1$oof_v3)
mean_xgot_g_v4 <- mean(g1$oof_v4)
say(sprintf("=== SHOT-STOPPING GSAA REPEATABILITY (n=%d team-season pairs >=80 SOT faced, 2021-2026) ===", nrow(yoy_gk)))
say(sprintf("  GSAA/SOT YoY r:   v3.2 (with BC+q89)=%.4f  |  v4_nobc (leak-free)=%.4f  (delta=%+.4f)",
            cor(yoy_gk$gsaa_rate_v3, yoy_gk$gsaa_rate_v3_n), cor(yoy_gk$gsaa_rate_v4, yoy_gk$gsaa_rate_v4_n),
            cor(yoy_gk$gsaa_rate_v4, yoy_gk$gsaa_rate_v4_n) - cor(yoy_gk$gsaa_rate_v3, yoy_gk$gsaa_rate_v3_n)))
say(sprintf("  Total GSAA YoY r: v3.2 (with BC+q89)=%.4f  |  v4_nobc (leak-free)=%.4f  (delta=%+.4f)",
            cor(yoy_gk$gsaa_tot_v3, yoy_gk$gsaa_tot_v3_n), cor(yoy_gk$gsaa_tot_v4, yoy_gk$gsaa_tot_v4_n),
            cor(yoy_gk$gsaa_tot_v4, yoy_gk$gsaa_tot_v4_n) - cor(yoy_gk$gsaa_tot_v3, yoy_gk$gsaa_tot_v3_n)))
say(sprintf("  Mean xGOT on Goals: v3.2=%.4f | v4_nobc=%.4f (v3.2 inflates xGOT on goals by %+.4f!)",
            mean_xgot_g_v3, mean_xgot_g_v4, mean_xgot_g_v3 - mean_xgot_g_v4))

# ---- 5. Fit & Save Final Production `xgot_model_v4_nobc.rds` ----
win <- oof_res[[WIN_V4]]
dm_prod <- xgb.DMatrix(as.matrix(ft[, ..WIN_FEATS]), label = ft$goal, missing = NA)
m_prod <- xgb.train(params = PAR, data = dm_prod, nrounds = win$best, verbose = 0)
imp_v4 <- as.data.table(xgb.importance(model = m_prod))[, .(Feature, gain = round(100 * Gain, 2))]
say("Top 15 feature importances (xgot_model_v4_nobc):")
print(head(imp_v4, 15))

pr <- fread(file.path(X, "penalty_rates.csv"))
by_season <- unique(pr[, .(season_num, prior)])[order(season_num)]
tab <- setNames(round(by_season$prior, 5), by_season$season_num)
cur <- tab[[as.character(max(as.integer(names(tab))) - 1L)]]

cal_v4 <- rbind(
  ft[, .(cut = "all", shots = .N, goals = sum(goal), goals_per_xgot = sum(goal) / sum(oof_v4)), by = season_num],
  ft[is_header == 1, .(cut = "header", shots = .N, goals = sum(goal), goals_per_xgot = sum(goal) / sum(oof_v4)), by = season_num],
  ft[is_set_piece == 1 | is_corner == 1, .(cut = "set piece", shots = .N, goals = sum(goal), goals_per_xgot = sum(goal) / sum(oof_v4)), by = season_num]
)
bins_v4 <- ft[, .(shots = .N, pred = mean(oof_v4), actual = mean(goal)),
              by = .(bin = cut(oof_v4, c(0, .05, .1, .2, .3, .5, .7, .9, 1)))][order(bin)]

out_rds <- file.path(X, "xgot_model_v4_nobc.rds")
saveRDS(list(
  model = m_prod,
  feature_names = WIN_FEATS,
  best_nrounds = win$best,
  best_logloss = win$cv_ll,
  cv_log = win$el,
  calibration_by_season = cal_v4,
  calibration_bins = bins_v4,
  importance = imp_v4,
  panna_metadata = list(
    type = "xgot_model",
    version = "v4.0-nobc (2026-12-18, leak-free G2 minus is_big_chance/q89/q117 + 6 assist/cutback/tempo + 3 post-shot xGOT geometry features, full feeds, no direct corners)",
    feature_cols = WIN_FEATS,
    na_is_missing = TRUE,
    penalty_xg = cur,
    penalty_xg_by_season = tab,
    n_shots = nrow(ft),
    n_goals = sum(ft$goal),
    goal_rate = mean(ft$goal),
    params = PAR,
    seasons = range(ft$season_num),
    exclude_penalties = TRUE
  )
), out_rds)

summary_j <- list(
  winning_set = WIN_V4,
  n_shots = nrow(ft),
  n_matches = uniqueN(ft$match_id),
  full_oof_ll_v3 = round(oof_res[["V3_ref"]]$cv_ll, 5),
  full_oof_ll_v4 = round(win$cv_ll, 5),
  temporal_holdout = temp_dt,
  gsaa_repeatability = list(
    n_pairs = nrow(yoy_gk),
    rate_r_v3 = round(cor(yoy_gk$gsaa_rate_v3, yoy_gk$gsaa_rate_v3_n), 4),
    rate_r_v4 = round(cor(yoy_gk$gsaa_rate_v4, yoy_gk$gsaa_rate_v4_n), 4),
    tot_r_v3 = round(cor(yoy_gk$gsaa_tot_v3, yoy_gk$gsaa_tot_v3_n), 4),
    tot_r_v4 = round(cor(yoy_gk$gsaa_tot_v4, yoy_gk$gsaa_tot_v4_n), 4),
    mean_xgot_on_goals_v3 = round(mean_xgot_g_v3, 4),
    mean_xgot_on_goals_v4 = round(mean_xgot_g_v4, 4)
  ),
  top15_importance = head(imp_v4, 15)
)
jsonlite::write_json(summary_j, file.path(OUT_DIR, "xgot_v4_nobc_report_card.json"), auto_unbox = TRUE, pretty = TRUE)
say("Saved -> ", out_rds)
say("DONE")
