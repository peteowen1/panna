# xG v6 (strictly leak-free, zero big_chance / zero q89): fast benchmark & production fit.
# =============================================================================
# Reuses cached `prod_cv_2.rds` (v5.2 3.17M-shot 5-fold OOF) and `fits/model_F4_state_foot.rds`
# so we benchmark apples-to-apples against production v5.2 in ~10 minutes total:
#   - Drops leaky `is_big_chance` (+23.1pp blinded leak), `q89` (+2.85pp blinded / 22.2x OOB),
#     and dead constant `q117` (0.00%).
#   - Tests adding 6 pure-derived assist/cutback/tempo geometry features (zero extra event parsing).
#   - Evaluates: (1) Temporal holdout 2025-26 & 2026-27, (2) Multi-season calibration drift 2014-2026,
#     (3) Player finishing-skill YoY repeatability (G - xG, Year N -> N+1),
#     (4) Future team Goal-Diff forecasting (Rolling 10->10 & EPL Split-Half).
#   - Saves native panna production `xg_model_v6_nobc.rds` (`na_is_missing = TRUE`).

suppressMessages({
  library(data.table)
  library(arrow)
  library(xgboost)
})

.is_direct_corner <- local({
  e <- new.env()
  sys.source("R/constants.R", e)
  sys.source("R/xg_model.R", e)
  e$.is_direct_corner
})

X <- "data-raw/cache/epv/xg-vnext"
OUT_DIR <- file.path(X, "v6_nobc")
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)
say <- function(...) { cat(format(Sys.time(), "%H:%M:%S "), ..., "\n", sep = ""); flush.console() }

# ---- 1. Load exact v5.2 clean full-feed dataset (no direct corners) -----------
d <- as.data.table(read_parquet(file.path(X, "shot_features.parquet")))
d <- d[is_penalty == 0 & period_id %in% 1:4 & !is.na(rebound) & !is.na(season_num)]
cov <- d[, .(nongoal = sum(goal == 0)), by = .(competition, season)]
d <- d[!cov[nongoal == 0], on = .(competition, season)]

fp <- read_parquet(file.path(X, "feed_passes.parquet"))
d <- d[match_id %in% fp$match_id[fp$full_feed]]

dcf <- read_parquet(file.path(X, "direct_corner_flags.parquet"))
d[, event_id := as.character(event_id)]
d[, q263 := paste(match_id, event_id) %in% paste(dcf$match_id, dcf$event_id)]
dc <- .is_direct_corner(d$x, d$y, fifelse(d$is_corner %in% 1, "Corner", ""), d$q263)
d <- d[!dc][, q263 := NULL]

# Verify row alignment with cached v5.2 prod_cv_2.rds!
v5_cv <- readRDS(file.path(X, "prod_cv_2.rds"))
stopifnot(length(v5_cv$oof) == nrow(d))
d[, oof_M1_v5_ref := as.numeric(v5_cv$oof)]
say("Loaded cached v5.2 OOF (exact match: ", format(nrow(d), big.mark = ","), " shots, ",
    uniqueN(d$match_id), " matches, best_rounds=", v5_cv$best, ")")

# ---- 2. Add 6 pure-derived leak-free assist/cutback/tempo geometry features ---
has_a <- d$has_assist %in% c(1L, TRUE) & !is.na(d$a_x) & !is.na(d$a_y)
d[, `:=`(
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
  poss_tempo          = fifelse(!is.na(poss_secs) & !is.na(poss_passes), poss_passes / pmax(poss_secs, 1), NA_real_)
)]

V5_FEATS <- readRDS(file.path(X, "xg_model_v5_2.rds"))$feature_names
LEAKY_OR_DEAD <- c("is_big_chance", "q89", "q117")
V6_BASE_FEATS <- setdiff(V5_FEATS, LEAKY_OR_DEAD)
DERIVED_6 <- c("assist_dx", "assist_abs_dy", "assist_dist_to_goal", "assist_angle_change", "is_cutback_geom", "poss_tempo")
V6_GEOM_FEATS <- c(V6_BASE_FEATS, DERIVED_6)
V6_GEOM_NOSEASON <- setdiff(V6_GEOM_FEATS, "season_num")

for (v in unique(c(V5_FEATS, V6_GEOM_FEATS))) {
  if (is.logical(d[[v]])) set(d, j = v, value = as.integer(d[[v]]))
}

PAR <- list(
  objective = "binary:logistic", eval_metric = "logloss", tree_method = "hist",
  max_depth = 4L, min_child_weight = 50L, eta = 0.1,
  subsample = 0.8, colsample_bytree = 0.8, nthread = 22
)

ll <- function(y, p) { p <- pmin(pmax(p, 1e-6), 1 - 1e-6); -mean(y * log(p) + (1 - y) * log(1 - p)) }
auc_fast <- function(y, p) {
  r <- frank(p)
  n1 <- sum(y == 1L); n0 <- sum(y == 0L)
  (sum(r[y == 1L]) - n1 * (n1 + 1) / 2) / (as.numeric(n1) * as.numeric(n0))
}

# ---- 3. Temporal Holdout Benchmark (Train <= 2024-25 -> Test 2025-26 & 2026-27) ----
# Fast 80/20 match-grouped early-stopping split (5x faster than 5-fold CV for ablation!)
tr <- d[season_num <= 2025]
teA <- d[season_num == 2026]
teB <- d[season_num == 2027]
set.seed(2026)
tr_mids <- unique(tr$match_id)
val_mids <- sample(tr_mids, round(0.20 * length(tr_mids)))
is_val <- tr$match_id %chin% val_mids

SETS_TEMP <- list(
  M2_v6_nobc_base     = V6_BASE_FEATS,
  M3_v6_nobc_geom     = V6_GEOM_FEATS,
  M4_v6_nobc_noseason = V6_GEOM_NOSEASON
)

temp_rows <- list()

# Evaluate existing cached temporal v5 model (`fits/model_F4_state_foot.rds`) first
v5_temp <- readRDS(file.path(X, "fits", "model_F4_state_foot.rds"))
for (tnm in c("2025-26", "2026-27")) {
  te <- if (tnm == "2025-26") teA else teB
  fs <- v5_temp$features
  pr <- predict(v5_temp$model, xgb.DMatrix(as.matrix(te[, ..fs]), missing = NA))
  temp_rows[[length(temp_rows) + 1L]] <- data.table(
    model = "M1_v5_ref", test = tnm, n_shots = nrow(te), n_goals = sum(te$goal),
    n_features = length(fs), rounds = v5_temp$cv$best,
    logloss = round(ll(te$goal, pr), 5),
    brier = round(mean((te$goal - pr)^2), 5),
    auc = round(auc_fast(te$goal, pr), 4),
    goals_per_xg = round(sum(te$goal) / sum(pr), 4),
    mean_xg_on_goals = round(mean(pr[te$goal == 1L]), 4)
  )
}

for (nm in names(SETS_TEMP)) {
  fs <- SETS_TEMP[[nm]]
  cpath <- file.path(OUT_DIR, paste0("temp_", nm, ".rds"))
  if (file.exists(cpath)) {
    fit <- readRDS(cpath)
  } else {
    t0 <- Sys.time()
    say("Temporal 80/20 early-stop + refit: ", nm, " (", length(fs), " features)...")
    d_in  <- xgb.DMatrix(as.matrix(tr[!is_val, ..fs]), label = tr$goal[!is_val], missing = NA)
    d_val <- xgb.DMatrix(as.matrix(tr[is_val, ..fs]),  label = tr$goal[is_val],  missing = NA)
    m_es <- xgb.train(params = PAR, data = d_in, nrounds = 2500,
                      evals = list(val = d_val), early_stopping_rounds = 40, verbose = 0)
    best <- m_es$early_stop$best_iteration %||% m_es$best_iteration %||% 1200L
    d_full_tr <- xgb.DMatrix(as.matrix(tr[, ..fs]), label = tr$goal, missing = NA)
    m <- xgb.train(params = PAR, data = d_full_tr, nrounds = best, verbose = 0)
    fit <- list(model = m, features = fs, best = best)
    saveRDS(fit, cpath)
    say("  done ", nm, " | rounds=", best, " (", round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1), "s)")
  }
  for (tnm in c("2025-26", "2026-27")) {
    te <- if (tnm == "2025-26") teA else teB
    pr <- predict(fit$model, xgb.DMatrix(as.matrix(te[, ..fs]), missing = NA))
    temp_rows[[length(temp_rows) + 1L]] <- data.table(
      model = nm, test = tnm, n_shots = nrow(te), n_goals = sum(te$goal),
      n_features = length(fs), rounds = fit$best,
      logloss = round(ll(te$goal, pr), 5),
      brier = round(mean((te$goal - pr)^2), 5),
      auc = round(auc_fast(te$goal, pr), 4),
      goals_per_xg = round(sum(te$goal) / sum(pr), 4),
      mean_xg_on_goals = round(mean(pr[te$goal == 1L]), 4)
    )
  }
}
temp_dt <- rbindlist(temp_rows)
fwrite(temp_dt, file.path(OUT_DIR, "temporal_holdout_report.csv"))
say("=== TEMPORAL HOLDOUT REPORT (Train <= 2024-25 -> Test 2025-26 & 2026-27) ===")
print(temp_dt)

# ---- 4. Full-Data 5-Fold Match-Grouped OOF for winning `M3_v6_nobc_geom` ------
# Uses exact same fold structure & hyperparams as v5.2 (`prod_cv_2.rds`)
set.seed(2026)
all_mids <- unique(d$match_id)
all_fmap <- setNames(sample(rep(1:5, length.out = length(all_mids))), all_mids)
all_folds <- lapply(1:5, function(k) which(all_fmap[d$match_id] == k))

# Pick winning leak-free feature set automatically (M3_v6_nobc_geom if it beats M2 on 2025-26 holdout, else M2)
ll_m2 <- temp_dt[model == "M2_v6_nobc_base" & test == "2025-26", logloss]
ll_m3 <- temp_dt[model == "M3_v6_nobc_geom" & test == "2025-26", logloss]
WIN_NAME <- if (ll_m3 <= ll_m2) "M3_v6_nobc_geom" else "M2_v6_nobc_base"
WIN_FEATS <- SETS_TEMP[[WIN_NAME]]
say("Winning leak-free feature set: ", WIN_NAME, " (2025-26 LL: M2=", ll_m2, " vs M3=", ll_m3, ")")

opath <- file.path(OUT_DIR, paste0("full_oof_", WIN_NAME, ".rds"))
if (file.exists(opath)) {
  win <- readRDS(opath)
} else {
  t0 <- Sys.time()
  say("Running full-data 5-fold match-grouped OOF for ", WIN_NAME, " (", length(WIN_FEATS), " features)...")
  dm_all <- xgb.DMatrix(as.matrix(d[, ..WIN_FEATS]), label = d$goal, missing = NA)
  cv <- xgb.cv(params = PAR, data = dm_all, nrounds = 2500, folds = all_folds,
               early_stopping_rounds = 40, prediction = TRUE, verbose = 1, print_every_n = 400)
  el <- cv$evaluation_log
  best <- cv$early_stop$best_iteration %||% cv$best_iteration %||% which.min(el$test_logloss_mean)
  oof <- as.numeric(cv$cv_predict$pred %||% cv$pred)
  win <- list(features = WIN_FEATS, best = best, cv_ll = el$test_logloss_mean[best], el = el, oof = oof)
  saveRDS(win, opath)
  say("  done full OOF ", WIN_NAME, " | rounds=", best, " | full_oof_ll=", round(win$cv_ll, 5),
      " (", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), " min)")
}
d[, oof_v6 := win$oof]

# ---- 5. Benchmark 2: Multi-Season Calibration Drift (2014-2026) ---------------
cal_rows <- d[season_num >= 2014, .(
  shots = .N,
  goals = sum(goal),
  v5_g_per_xg = round(sum(goal) / sum(oof_M1_v5_ref), 4),
  v6_g_per_xg = round(sum(goal) / sum(oof_v6), 4)
), by = season_num][order(season_num)]
fwrite(cal_rows, file.path(OUT_DIR, "calibration_drift_by_season.csv"))
say("=== MULTI-SEASON CALIBRATION DRIFT (Goals / xG; 1.000 = perfect) ===")
print(cal_rows)
say(sprintf("Season spread (max - min, 2014-2026): v5.2=%.4f | v6_nobc=%.4f",
            max(cal_rows$v5_g_per_xg) - min(cal_rows$v5_g_per_xg),
            max(cal_rows$v6_g_per_xg) - min(cal_rows$v6_g_per_xg)))

# ---- 6. Benchmark 3: Player Finishing-Skill Year-over-Year Repeatability ------
ps <- d[season_num >= 2018 & !is.na(player_id), .(
  shots = .N,
  goals = sum(goal),
  xg_v5 = sum(oof_M1_v5_ref),
  xg_v6 = sum(oof_v6)
), by = .(player_id, player_name, season_num)]
ps[, `:=`(
  fin_v5 = (goals - xg_v5) / shots,
  fin_v6 = (goals - xg_v6) / shots,
  tot_v5 = goals - xg_v5,
  tot_v6 = goals - xg_v6
)]
ps_next <- copy(ps)[, season_num := season_num - 1L]
yoy <- merge(
  ps[shots >= 40],
  ps_next[shots >= 40, .(player_id, season_num, shots_next = shots, goals_next = goals,
                         fin_v5_next = fin_v5, fin_v6_next = fin_v6, tot_v5_next = tot_v5, tot_v6_next = tot_v6)],
  by = c("player_id", "season_num")
)
r_rate_v5 <- cor(yoy$fin_v5, yoy$fin_v5_next)
r_rate_v6 <- cor(yoy$fin_v6, yoy$fin_v6_next)
r_tot_v5  <- cor(yoy$tot_v5, yoy$tot_v5_next)
r_tot_v6  <- cor(yoy$tot_v6, yoy$tot_v6_next)
w_yoy <- 2 * yoy$shots * yoy$shots_next / (yoy$shots + yoy$shots_next)
wcor <- function(a, b, w) {
  ma <- sum(w * a) / sum(w); mb <- sum(w * b) / sum(w)
  sum(w * (a - ma) * (b - mb)) / sqrt(sum(w * (a - ma)^2) * sum(w * (b - mb)^2))
}
wr_v5 <- wcor(yoy$fin_v5, yoy$fin_v5_next, w_yoy)
wr_v6 <- wcor(yoy$fin_v6, yoy$fin_v6_next, w_yoy)
g1 <- d[season_num >= 2018 & goal == 1L]
mean_xg_g_v5 <- mean(g1$oof_M1_v5_ref)
mean_xg_g_v6 <- mean(g1$oof_v6)
say(sprintf("=== PLAYER FINISHING REPEATABILITY (n=%d player-season pairs >=40 shots, 2018-2026) ===", nrow(yoy)))
say(sprintf("  (G-xG)/shot YoY r:   v5.2 (with BC+q89)=%.4f  |  v6_nobc (leak-free)=%.4f  (delta=%+.4f)", r_rate_v5, r_rate_v6, r_rate_v6 - r_rate_v5))
say(sprintf("  Weighted YoY r:      v5.2 (with BC+q89)=%.4f  |  v6_nobc (leak-free)=%.4f  (delta=%+.4f)", wr_v5, wr_v6, wr_v6 - wr_v5))
say(sprintf("  Total (G-xG) YoY r:  v5.2 (with BC+q89)=%.4f  |  v6_nobc (leak-free)=%.4f  (delta=%+.4f)", r_tot_v5, r_tot_v6, r_tot_v6 - r_tot_v5))
say(sprintf("  Mean xG on Goals:    v5.2 (with BC+q89)=%.4f  |  v6_nobc (leak-free)=%.4f  (v5.2 erases %.1f%% finishing credit!)",
            mean_xg_g_v5, mean_xg_g_v6, (mean_xg_g_v5 - mean_xg_g_v6) / (1 - mean_xg_g_v6) * 100))

# ---- 7. Benchmark 4: Future Team Goal-Diff Forecasting (v5.2 vs v6_nobc) ------
fx <- as.data.table(read_parquet("C:/dev/pannaverse/pannadata/data/opta/opta_fixtures.parquet"))[
  , .(match_id = as.character(match_id), competition, season, match_date,
      home_team_id = as.character(home_team_id), away_team_id = as.character(away_team_id))
]
ev_tm <- unique(as.data.table(read_parquet("C:/dev/pannaverse/pannadata/data/opta/opta_shot_events.parquet"))[
  , .(match_id = as.character(match_id), event_id = as.character(event_id), team_id = as.character(team_id))
], by = c("match_id", "event_id"))
BIG_L <- c("EPL", "La_Liga", "Serie_A", "Bundesliga", "Ligue_1", "Championship", "Eredivisie", "Primeira_Liga")
dm_fut <- merge(d[season_num >= 2018 & competition %in% BIG_L,
                  .(match_id = as.character(match_id), event_id, competition, season, goal,
                    oof_v5 = oof_M1_v5_ref, oof_v6 = oof_v6)],
                ev_tm, by = c("match_id", "event_id"), all.x = TRUE)
tm_for <- dm_fut[!is.na(team_id), .(g = sum(goal), v5 = sum(oof_v5), v6 = sum(oof_v6)), by = .(match_id, team_id)]
fx_sub <- fx[match_id %in% unique(dm_fut$match_id)]
grid <- rbind(
  fx_sub[, .(match_id, competition, season, match_date, team_id = home_team_id, opp_id = away_team_id)],
  fx_sub[, .(match_id, competition, season, match_date, team_id = away_team_id, opp_id = home_team_id)]
)
grid <- merge(grid, tm_for, by = c("match_id", "team_id"), all.x = TRUE)
grid <- merge(grid, tm_for[, .(match_id, opp_id = team_id, og = g, ov5 = v5, ov6 = v6)], by = c("match_id", "opp_id"), all.x = TRUE)
for (cc in c("g", "v5", "v6", "og", "ov5", "ov6")) set(grid, which(is.na(grid[[cc]])), cc, 0)
grid[, `:=`(gd = g - og, v5d = v5 - ov5, v6d = v6 - ov6)]
setorder(grid, competition, season, team_id, match_date, match_id)
grid[, `:=`(mn = seq_len(.N), ng = .N), by = .(competition, season, team_id)]

r_list <- list()
for (k in unique(grid[ng >= 20, paste(competition, season, team_id, sep = "|")])) {
  parts <- strsplit(k, "|", fixed = TRUE)[[1]]
  sub <- grid[competition == parts[1] & season == parts[2] & team_id == parts[3]]
  n <- nrow(sub)
  for (i in seq(10L, n - 10L, by = 5L)) {
    r_list[[length(r_list) + 1L]] <- list(
      comp = parts[1], seas = parts[2],
      p_gd = mean(sub$gd[(i - 9L):i]), p_v5 = mean(sub$v5d[(i - 9L):i]), p_v6 = mean(sub$v6d[(i - 9L):i]),
      f_gd = mean(sub$gd[(i + 1L):(i + 10L)])
    )
  }
}
rdt <- rbindlist(r_list)

sh_all <- grid[ng >= 30]
sh_all[, half := fifelse(mn <= ng %/% 2L, 1L, 2L)]
h1a <- sh_all[half == 1L, .(p_gd = mean(gd), p_v5 = mean(v5d), p_v6 = mean(v6d)), by = .(competition, season, team_id)]
h2a <- sh_all[half == 2L, .(f_gd = mean(gd)), by = .(competition, season, team_id)]
all_sh <- merge(h1a, h2a, by = c("competition", "season", "team_id"))
epl_sh <- all_sh[competition == "EPL"]

say("=== FUTURE TEAM GOAL-DIFF FORECAST: v5.2 (WITH BC+q89) vs v6_nobc (LEAK-FREE) ===")
say(sprintf("  Rolling 10->10 (n=%d windows):      Goals r=%.4f | v5.2 r=%.4f | v6_nobc r=%.4f (delta=%+.4f)",
            nrow(rdt), cor(rdt$p_gd, rdt$f_gd), cor(rdt$p_v5, rdt$f_gd), cor(rdt$p_v6, rdt$f_gd),
            cor(rdt$p_v6, rdt$f_gd) - cor(rdt$p_v5, rdt$f_gd)))
say(sprintf("  8-League Split-Half (n=%d seas):   Goals r=%.4f | v5.2 r=%.4f | v6_nobc r=%.4f (delta=%+.4f)",
            nrow(all_sh), cor(all_sh$p_gd, all_sh$f_gd), cor(all_sh$p_v5, all_sh$f_gd), cor(all_sh$p_v6, all_sh$f_gd),
            cor(all_sh$p_v6, all_sh$f_gd) - cor(all_sh$p_v5, all_sh$f_gd)))
say(sprintf("  EPL Split-Half (n=%d seasons):      Goals r=%.4f | v5.2 r=%.4f | v6_nobc r=%.4f (delta=%+.4f)",
            nrow(epl_sh), cor(epl_sh$p_gd, epl_sh$f_gd), cor(epl_sh$p_v5, epl_sh$f_gd), cor(epl_sh$p_v6, epl_sh$f_gd),
            cor(epl_sh$p_v6, epl_sh$f_gd) - cor(epl_sh$p_v5, epl_sh$f_gd)))

# ---- 8. Fit Final Production Model `xg_model_v6_nobc.rds` --------------------
say("Fitting production xg_model_v6_nobc.rds (", length(WIN_FEATS), " features, ", win$best, " rounds)...")
dm_prod <- xgb.DMatrix(as.matrix(d[, ..WIN_FEATS]), label = d$goal, missing = NA)
m_prod <- xgb.train(params = PAR, data = dm_prod, nrounds = win$best, verbose = 0)
imp_v6 <- as.data.table(xgb.importance(model = m_prod))[, .(Feature, gain = round(100 * Gain, 2))]
say("Top 15 feature importances (xg_model_v6_nobc):")
print(head(imp_v6, 15))

v5_obj <- readRDS(file.path(X, "xg_model_v5_2.rds"))
pen_tab <- v5_obj$panna_metadata$penalty_xg_by_season

cal_v6 <- rbind(
  d[, .(cut = "all", shots = .N, goals = sum(goal), goals_per_xg = sum(goal) / sum(oof_v6)), by = season_num],
  d[is_header == 1, .(cut = "header", shots = .N, goals = sum(goal), goals_per_xg = sum(goal) / sum(oof_v6)), by = season_num],
  d[is_set_piece == 1 | is_corner == 1, .(cut = "set piece", shots = .N, goals = sum(goal), goals_per_xg = sum(goal) / sum(oof_v6)), by = season_num]
)
setorder(cal_v6, cut, season_num)
bins_v6 <- d[, .(shots = .N, pred = mean(oof_v6), actual = mean(goal)),
             by = .(bin = cut(oof_v6, c(0, .02, .05, .1, .2, .3, .5, .7, 1)))][order(bin)]

prod_out <- file.path(X, "xg_model_v6_nobc.rds")
saveRDS(list(
  model = m_prod,
  feature_names = WIN_FEATS,
  best_nrounds = win$best,
  best_logloss = win$cv_ll,
  cv_log = win$el,
  calibration_by_season = cal_v6,
  calibration_bins = bins_v6,
  importance = imp_v6,
  panna_metadata = list(
    type = "xg_model",
    version = "v6.0-nobc (2026-12-18, leak-free F4 minus is_big_chance/q89/q117 + 6 assist/cutback/tempo geometry features, full event feeds, no direct corners)",
    feature_cols = WIN_FEATS,
    na_is_missing = TRUE,
    n_shots = nrow(d),
    n_goals = sum(d$goal),
    goal_rate = mean(d$goal),
    params = PAR,
    seasons = range(d$season_num),
    exclude_penalties = TRUE,
    penalty_xg_by_season = pen_tab,
    leakage_audit = "Dropped is_big_chance (+23.1 pp blinded leak), q89 (+2.85 pp blinded / 22.2x OOB leak), and dead constant q117"
  )
), prod_out)

summary_json <- list(
  winning_set = WIN_NAME,
  n_shots = nrow(d),
  n_matches = uniqueN(d$match_id),
  full_oof_logloss_v5 = round(v5_obj$best_logloss, 5),
  full_oof_logloss_v6 = round(win$cv_ll, 5),
  temporal_holdout = temp_dt,
  calibration_spread_2014_2026 = list(
    v5 = round(max(cal_rows$v5_g_per_xg) - min(cal_rows$v5_g_per_xg), 4),
    v6_nobc = round(max(cal_rows$v6_g_per_xg) - min(cal_rows$v6_g_per_xg), 4)
  ),
  finishing_repeatability = list(
    n_pairs = nrow(yoy),
    rate_r_v5 = round(r_rate_v5, 4),
    rate_r_v6 = round(r_rate_v6, 4),
    weighted_r_v5 = round(wr_v5, 4),
    weighted_r_v6 = round(wr_v6, 4),
    total_r_v5 = round(r_tot_v5, 4),
    total_r_v6 = round(r_tot_v6, 4),
    mean_xg_on_goals_v5 = round(mean_xg_g_v5, 4),
    mean_xg_on_goals_v6 = round(mean_xg_g_v6, 4),
    finishing_credit_erased_pct = round((mean_xg_g_v5 - mean_xg_g_v6) / (1 - mean_xg_g_v6) * 100, 2)
  ),
  future_team_gd = list(
    rolling_10_n = nrow(rdt),
    rolling_10_r_goals = round(cor(rdt$p_gd, rdt$f_gd), 4),
    rolling_10_r_v5 = round(cor(rdt$p_v5, rdt$f_gd), 4),
    rolling_10_r_v6 = round(cor(rdt$p_v6, rdt$f_gd), 4),
    all_sh_n = nrow(all_sh),
    all_sh_r_goals = round(cor(all_sh$p_gd, all_sh$f_gd), 4),
    all_sh_r_v5 = round(cor(all_sh$p_v5, all_sh$f_gd), 4),
    all_sh_r_v6 = round(cor(all_sh$p_v6, all_sh$f_gd), 4),
    epl_sh_n = nrow(epl_sh),
    epl_sh_r_goals = round(cor(epl_sh$p_gd, epl_sh$f_gd), 4),
    epl_sh_r_v5 = round(cor(epl_sh$p_v5, epl_sh$f_gd), 4),
    epl_sh_r_v6 = round(cor(epl_sh$p_v6, epl_sh$f_gd), 4)
  ),
  top15_importance = head(imp_v6, 15)
)
jsonlite::write_json(summary_json, file.path(OUT_DIR, "v6_nobc_report_card.json"), auto_unbox = TRUE, pretty = TRUE)
say("Saved production model -> ", prod_out)
say("Saved report card -> ", file.path(OUT_DIR, "v6_nobc_report_card.json"))
say("DONE")
