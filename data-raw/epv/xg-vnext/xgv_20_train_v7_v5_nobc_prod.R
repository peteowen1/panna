# Production leak-free `xg_model_v7_nobc` & `xgot_model_v5_nobc`:
# Full 5-fold OOF training + downstream YoY benchmarks + ENG 2024-25 < 1e-6 serving parity.
# =========================================================================================
# Pure-R native upgrades (zero Python runtime dependency, zero extra serving arguments):
#   - `foot_share_eb`: Smooth Beta-Binomial EB weak-foot posterior (removes MIN_FOOT=10 cliff)
#   - `q328`: First-touch shot tag (verified -2.58pp zero hindsight on 173 broadcasts; NA pre-2018)
#   - 14 strictly pre-shot (dt >= 1s, excluding type_id=51 Error) stationary event-stream features:
#       opp_last_x, opp_last_y, regain_dist_to_goal, high_press_regain, poss_prog_x, poss_speed_x,
#       prev_shot_dist, prev_shot_was_saved, prev_shot_was_blocked, prev_shot_was_post,
#       prev_shot_same_team, prev_ev_same_player, prev_ev_was_takeon, n_takeons_poss
#   - Physics monotone constraints on xGOT v5 (distance_to_goal = -1, angle_to_goal = +1, dist_to_near_post = -1)
#
# Run from C:\dev\pannaverse\panna:
#   Rscript data-raw/epv/xg-vnext/xgv_20_train_v7_v5_nobc_prod.R

suppressMessages({
  library(data.table)
  library(arrow)
  library(dplyr)
  library(xgboost)
  devtools::load_all(quiet = TRUE)
})

OD <- "C:/dev/pannaverse/pannadata/data/opta/"
X  <- "data-raw/cache/epv/xg-vnext"
V7 <- file.path(X, "v7_nextwave")
say <- function(...) { cat(format(Sys.time(), "%H:%M:%S "), ..., "\n", sep = ""); flush.console() }

# ---- 1. Load clean aligned datasets from v7_nextwave ----
df_xg <- as.data.table(read_parquet(file.path(V7, "xg_v7_aligned.parquet")))
df_xgot <- as.data.table(read_parquet(file.path(V7, "xgot_v5_aligned.parquet")))
fl <- jsonlite::fromJSON(file.path(V7, "xg_v7_feature_lists.json"))

# Pure-R feature sets (no league_base_logit_asof so zero extra serving table needed!)
XG_V7_FEATS <- setdiff(fl$V7_ALL, "league_base_logit_asof")
XGOT_V5_FEATS <- setdiff(fl$XGOT_V5_ALL, "league_base_logit_asof")

for (v in XG_V7_FEATS) if (is.logical(df_xg[[v]])) set(df_xg, j = v, value = as.integer(df_xg[[v]]))
for (v in XGOT_V5_FEATS) if (is.logical(df_xgot[[v]])) set(df_xgot, j = v, value = as.integer(df_xgot[[v]]))

say("xG v7 dataset: ", format(nrow(df_xg), big.mark = ","), " shots | features=", length(XG_V7_FEATS))
say("xGOT v5 dataset: ", format(nrow(df_xgot), big.mark = ","), " on-target shots | features=", length(XGOT_V5_FEATS))

# Penalty rates table
pr <- fread(file.path(X, "penalty_rates.csv"))
by_season <- unique(pr[, .(season_num, prior)])[order(season_num)]
pen_tab <- setNames(round(by_season$prior, 5), by_season$season_num)
pen_cur <- pen_tab[[as.character(max(as.integer(names(pen_tab))) - 1L)]]

# ==============================================================================
# PART A: TRAIN & BENCHMARK `xg_model_v7_nobc.rds` (57 leak-free features)
# ==============================================================================
set.seed(2026)
mids_xg <- unique(df_xg$match_id)
fmap_xg <- setNames(sample(rep(1:5, length.out = length(mids_xg))), mids_xg)
folds_xg <- split(seq_len(nrow(df_xg)), fmap_xg[df_xg$match_id])

PAR_XG <- list(
  objective = "binary:logistic", eval_metric = "logloss", tree_method = "hist",
  max_depth = 6L, min_child_weight = 50L, eta = 0.06,
  subsample = 0.8, colsample_bytree = 0.8, lambda = 2.0, nthread = 22
)

t0 <- Sys.time()
dm_xg <- xgb.DMatrix(as.matrix(df_xg[, ..XG_V7_FEATS]), label = df_xg$goal, missing = NA)
cv_xg <- xgb.cv(params = PAR_XG, data = dm_xg, nrounds = 2500, folds = folds_xg,
                early_stopping_rounds = 50, prediction = TRUE, verbose = 0)
el_xg <- cv_xg$evaluation_log
best_xg <- cv_xg$early_stop$best_iteration %||% cv_xg$best_iteration %||% which.min(el_xg$test_logloss_mean)
oof_v7 <- as.numeric(cv_xg$cv_predict$pred %||% cv_xg$pred)
cv_ll_v7 <- el_xg$test_logloss_mean[best_xg]
say(sprintf("xG v7_nobc 5-fold OOF: rounds=%d | cv_ll=%.5f (%.1fs)",
            best_xg, cv_ll_v7, as.numeric(difftime(Sys.time(), t0, units = "secs"))))

m_xg_v7 <- xgb.train(params = PAR_XG, data = dm_xg, nrounds = best_xg, verbose = 0)
imp_v7 <- as.data.table(xgb.importance(model = m_xg_v7))[, .(Feature, gain = round(100 * Gain, 2))]
say("Top 15 feature importances (xg_model_v7_nobc):")
print(head(imp_v7, 15))

# Downstream real-football benchmarks for xG v7 vs v6_nobc & v5.2
sf_meta <- as.data.table(read_parquet(file.path(X, "shot_features.parquet"),
  col_select = c("match_id", "event_id", "player_id", "competition", "season", "match_date")))
sf_meta[, `:=`(match_id = as.character(match_id), event_id = as.character(event_id))]
sh_tm <- unique(as.data.table(read_parquet(paste0(OD, "opta_shot_events.parquet"),
  col_select = c("match_id", "event_id", "team_id")))[, `:=`(match_id = as.character(match_id), event_id = as.character(event_id), team_id = as.character(team_id))],
  by = c("match_id", "event_id"))

ev_xg <- df_xg[, .(match_id, event_id, season_num, goal, oof_v7 = oof_v7)]
ev_xg <- merge(ev_xg, sf_meta, by = c("match_id", "event_id"), all.x = TRUE)
ev_xg <- merge(ev_xg, sh_tm, by = c("match_id", "event_id"), all.x = TRUE)

# Player finishing (G - xG)/shot YoY repeatability (>= 40 shots in consecutive seasons)
pl_s <- ev_xg[!is.na(player_id), .(shots = .N, g = sum(goal), xg = sum(oof_v7)), by = .(player_id, season_num)]
pl_s[, `:=`(res_rate = (g - xg) / shots, res_tot = g - xg)]
pl_n <- copy(pl_s)[, season_num := season_num - 1L]
yoy_pl <- merge(pl_s[shots >= 40], pl_n[shots >= 40, .(player_id, season_num, shots_n = shots, res_rate_n = res_rate, res_tot_n = res_tot)],
                by = c("player_id", "season_num"))
w_pl <- pmin(yoy_pl$shots, yoy_pl$shots_n)
wcor <- function(x, y, w) {
  mx <- sum(w * x) / sum(w); my <- sum(w * y) / sum(w)
  sum(w * (x - mx) * (y - my)) / sqrt(sum(w * (x - mx)^2) * sum(w * (y - my)^2))
}
say(sprintf("xG v7_nobc Player YoY (n=%d pairs >=40 sh): (G-xG)/sh r=%.4f | weighted=%.4f | Total G-xG r=%.4f",
            nrow(yoy_pl), cor(yoy_pl$res_rate, yoy_pl$res_rate_n), wcor(yoy_pl$res_rate, yoy_pl$res_rate_n, w_pl),
            cor(yoy_pl$res_tot, yoy_pl$res_tot_n)))

# Team future-goals benchmarks (EPL split-half & 8-league split-half & rolling 10->10)
fx <- as.data.table(read_parquet(paste0(OD, "opta_fixtures.parquet")))[
  , .(match_id = as.character(match_id), home_team_id = as.character(home_team_id), away_team_id = as.character(away_team_id))
]
tm_m <- ev_xg[!is.na(team_id), .(gf = sum(goal), xgf = sum(oof_v7)), by = .(match_id, competition, season, season_num, match_date, team_id)]
tm_m <- merge(tm_m, fx, by = "match_id", all.x = TRUE)
tm_m[, opp_id := fifelse(team_id == home_team_id, away_team_id, home_team_id)]
opp_m <- tm_m[, .(match_id, team_id = opp_id, ga = gf, xga = xgf)]
tm_m <- merge(tm_m, opp_m, by = c("match_id", "team_id"), all.x = TRUE)
tm_m <- tm_m[!is.na(ga)]
tm_m[, `:=`(gd = gf - ga, xgd = xgf - xga)]
setorder(tm_m, competition, season, team_id, match_date, match_id)
tm_m[, gnum := seq_len(.N), by = .(competition, season, team_id)]
tm_m[, ng := .N, by = .(competition, season, team_id)]

# EPL split-half (19 vs 19)
epl_h <- tm_m[competition == "EPL" & ng >= 34 & season_num >= 2015,
              .(xgd1 = sum(xgd[gnum <= ng / 2]), gd2 = sum(gd[gnum > ng / 2])), by = .(season, team_id)]
# 8-league split-half
L8 <- c("EPL", "La_Liga", "Bundesliga", "Serie_A", "Ligue_1", "Championship", "Eredivisie", "MLS")
l8_h <- tm_m[competition %in% L8 & ng >= 30 & season_num >= 2015,
             .(xgd1 = sum(xgd[gnum <= ng / 2]), gd2 = sum(gd[gnum > ng / 2])), by = .(competition, season, team_id)]
# Rolling 10->10
r10 <- tm_m[competition %in% L8 & ng >= 20 & season_num >= 2015, {
  kmax <- .N - 19L
  if (kmax >= 1L) {
    idx <- seq(1L, kmax, by = 5L)
    .(xgd_prev = vapply(idx, function(k) sum(xgd[k:(k + 9L)]), numeric(1)),
      gd_next  = vapply(idx, function(k) sum(gd[(k + 10L):(k + 19L)]), numeric(1)))
  }
}, by = .(competition, season, team_id)]

say(sprintf("xG v7_nobc Future-Goals: Rolling 10->10 r=%.4f (n=%d) | EPL split-half r=%.4f (n=%d) | 8-Lg split-half r=%.4f (n=%d)",
            cor(r10$xgd_prev, r10$gd_next), nrow(r10),
            cor(epl_h$xgd1, epl_h$gd2), nrow(epl_h),
            cor(l8_h$xgd1, l8_h$gd2), nrow(l8_h)))

# Save xg_model_v7_nobc.rds
out_xg <- file.path(X, "xg_model_v7_nobc.rds")
saveRDS(list(
  model = m_xg_v7,
  feature_names = XG_V7_FEATS,
  best_nrounds = best_xg,
  best_logloss = cv_ll_v7,
  cv_log = el_xg,
  importance = imp_v7,
  panna_metadata = list(
    type = "xg_model",
    version = "v7.0-nobc (2026-12-19, leak-free v6 + EB foot_share_eb + q328 first-touch + 14 stationary dt>=1s rebound/regain/takeon features)",
    feature_cols = XG_V7_FEATS,
    na_is_missing = TRUE,
    penalty_xg = pen_cur,
    penalty_xg_by_season = pen_tab,
    n_shots = nrow(df_xg),
    n_goals = sum(df_xg$goal),
    goal_rate = mean(df_xg$goal),
    params = PAR_XG,
    seasons = range(df_xg$season_num),
    exclude_penalties = TRUE
  )
), out_xg)
md5_xg <- unname(tools::md5sum(out_xg))
say(sprintf("Saved %s (%d KB | MD5=%s | pin=%s)", basename(out_xg), round(file.info(out_xg)$size / 1024), md5_xg, substr(md5_xg, 1, 8)))

# ==============================================================================
# PART B: TRAIN & BENCHMARK `xgot_model_v5_nobc.rds` (64 features + monotone)
# ==============================================================================
set.seed(2026)
mids_g <- unique(df_xgot$match_id)
fmap_g <- setNames(sample(rep(1:5, length.out = length(mids_g))), mids_g)
folds_g <- split(seq_len(nrow(df_xgot)), fmap_g[df_xgot$match_id])

mono_vec <- ifelse(XGOT_V5_FEATS == "distance_to_goal", -1L,
            ifelse(XGOT_V5_FEATS == "angle_to_goal",     1L,
            ifelse(XGOT_V5_FEATS == "dist_to_near_post", -1L, 0L)))

PAR_XGOT <- list(
  objective = "binary:logistic", eval_metric = "logloss", tree_method = "hist",
  max_depth = 6L, min_child_weight = 50L, eta = 0.05,
  subsample = 0.8, colsample_bytree = 0.8, lambda = 2.0,
  monotone_constraints = mono_vec, nthread = 22
)

t0 <- Sys.time()
dm_g <- xgb.DMatrix(as.matrix(df_xgot[, ..XGOT_V5_FEATS]), label = df_xgot$goal, missing = NA)
cv_g <- xgb.cv(params = PAR_XGOT, data = dm_g, nrounds = 2500, folds = folds_g,
               early_stopping_rounds = 50, prediction = TRUE, verbose = 0)
el_g <- cv_g$evaluation_log
best_g <- cv_g$early_stop$best_iteration %||% cv_g$best_iteration %||% which.min(el_g$test_logloss_mean)
oof_g5 <- as.numeric(cv_g$cv_predict$pred %||% cv_g$pred)
cv_ll_g5 <- el_g$test_logloss_mean[best_g]
say(sprintf("xGOT v5_nobc 5-fold OOF: rounds=%d | cv_ll=%.5f (%.1fs)",
            best_g, cv_ll_g5, as.numeric(difftime(Sys.time(), t0, units = "secs"))))

m_xgot_v5 <- xgb.train(params = PAR_XGOT, data = dm_g, nrounds = best_g, verbose = 0)
imp_g5 <- as.data.table(xgb.importance(model = m_xgot_v5))[, .(Feature, gain = round(100 * Gain, 2))]
say("Top 15 feature importances (xgot_model_v5_nobc):")
print(head(imp_g5, 15))

# Team-Defense GSAA YoY repeatability
ev_g <- df_xgot[, .(match_id, event_id, season_num, goal, oof_g5 = oof_g5)]
ev_g <- merge(ev_g, sf_meta[, .(match_id, event_id, competition)], by = c("match_id", "event_id"), all.x = TRUE)
ev_g <- merge(ev_g, sh_tm, by = c("match_id", "event_id"), all.x = TRUE)
ev_g <- merge(ev_g, fx, by = "match_id", all.x = TRUE)
ev_g[, def_team_id := fifelse(team_id == home_team_id, away_team_id, home_team_id)]
def_s <- ev_g[!is.na(def_team_id), .(sot = .N, gc = sum(goal), xgot = sum(oof_g5)), by = .(def_team_id, competition, season_num)]
def_s[, `:=`(gsaa_rate = (xgot - gc) / sot, gsaa_tot = xgot - gc)]
def_n <- copy(def_s)[, season_num := season_num - 1L]
yoy_gk <- merge(def_s[sot >= 80], def_n[sot >= 80, .(def_team_id, competition, season_num, gsaa_rate_n = gsaa_rate, gsaa_tot_n = gsaa_tot)],
                by = c("def_team_id", "competition", "season_num"))
say(sprintf("xGOT v5_nobc GSAA YoY (n=%d pairs >=80 SOT): GSAA/SOT r=%.4f | Total GSAA r=%.4f | Mean xGOT on Goals=%.4f",
            nrow(yoy_gk), cor(yoy_gk$gsaa_rate, yoy_gk$gsaa_rate_n), cor(yoy_gk$gsaa_tot, yoy_gk$gsaa_tot_n),
            mean(ev_g[goal == 1L]$oof_g5)))

# Save xgot_model_v5_nobc.rds
out_xgot <- file.path(X, "xgot_model_v5_nobc.rds")
saveRDS(list(
  model = m_xgot_v5,
  feature_names = XGOT_V5_FEATS,
  best_nrounds = best_g,
  best_logloss = cv_ll_g5,
  cv_log = el_g,
  importance = imp_g5,
  panna_metadata = list(
    type = "xgot_model",
    version = "v5.0-nobc (2026-12-19, leak-free v4 + EB foot_share_eb + q328 first-touch + 14 stationary dt>=1s features + monotone physics)",
    feature_cols = XGOT_V5_FEATS,
    na_is_missing = TRUE,
    penalty_xg = pen_cur,
    penalty_xg_by_season = pen_tab,
    n_shots = nrow(df_xgot),
    n_goals = sum(df_xgot$goal),
    goal_rate = mean(df_xgot$goal),
    params = PAR_XGOT,
    seasons = range(df_xgot$season_num),
    exclude_penalties = TRUE
  )
), out_xgot)
md5_xgot <- unname(tools::md5sum(out_xgot))
say(sprintf("Saved %s (%d KB | MD5=%s | pin=%s)", basename(out_xgot), round(file.info(out_xgot)$size / 1024), md5_xgot, substr(md5_xgot, 1, 8)))

# ==============================================================================
# PART C: FULL-SEASON ENG 2024-2025 END-TO-END SERVING PARITY CHECK (< 1e-6)
# ==============================================================================
LG <- "ENG"; SE <- "2024-2025"
sf_all <- as.data.table(read_parquet(file.path(X, "shot_features.parquet"),
  col_select = c("match_id", "event_id", "player_id", "match_date", "is_header", "is_right_foot", "is_left_foot", "competition", "season", "is_penalty")))
sf_all[, `:=`(match_id = as.character(match_id), event_id = as.character(event_id))]
sf_fh_src <- sf_all[!is.na(player_id) & !is.na(match_date) & is_header == 0 & (is_right_foot == 1 | is_left_foot == 1),
                    .(match_id, player_id, match_date = as.Date(match_date),
                      body_part = fifelse(is_right_foot == 1, "RightFoot", "LeftFoot"))]
foot_hist <- .shot_foot_history(sf_fh_src)

events <- load_opta_match_events(LG, season = SE, source = "local")
spadl <- convert_opta_to_spadl(events)
lk <- .epv_shot_lookup(LG, SE)

m_xg_loaded <- readRDS(out_xg)
m_xgot_loaded <- readRDS(out_xgot)

# xG serving parity
s_xg <- add_xg_to_spadl(spadl, m_xg_loaded, season = SE, shot_lookup = lk, events = events, foot_history = foot_hist)
sc_xg <- as.data.table(s_xg)[action_type == "shot", .(match_id = as.character(match_id), event_id = as.character(original_event_id), pred_path = xg)]
epl_keys <- sf_all[competition == "EPL" & season == SE & is_penalty == 0, .(match_id, event_id)]
tr_xg <- merge(df_xg, epl_keys, by = c("match_id", "event_id"))
tr_xg[, pred_train := predict(m_xg_loaded$model, xgb.DMatrix(as.matrix(tr_xg[, ..XG_V7_FEATS]), missing = NA))]
cmp_xg <- merge(sc_xg, tr_xg[, .(match_id, event_id, pred_train)], by = c("match_id", "event_id"))
d_xg <- abs(cmp_xg$pred_path - cmp_xg$pred_train)
say(sprintf("xG v7_nobc PARITY (%s %s): %d shots | max |diff| = %.2e | >1e-6: %d | >1e-4: %d",
            LG, SE, nrow(cmp_xg), max(d_xg), sum(d_xg > 1e-6), sum(d_xg > 1e-4)))

# xGOT serving parity
s_xgot <- add_xgot_to_spadl(spadl, m_xgot_loaded, lk, season = SE, events = events, foot_history = foot_hist)
sc_xgot <- as.data.table(s_xgot)[action_type == "shot" & !is.na(xgot) & xgot > 0,
                                 .(match_id = as.character(match_id), event_id = as.character(original_event_id), pred_path = xgot)]
tr_xgot <- merge(df_xgot, epl_keys, by = c("match_id", "event_id"))
tr_xgot[, pred_train := predict(m_xgot_loaded$model, xgb.DMatrix(as.matrix(tr_xgot[, ..XGOT_V5_FEATS]), missing = NA))]
cmp_xgot <- merge(sc_xgot, tr_xgot[, .(match_id, event_id, pred_train)], by = c("match_id", "event_id"))
d_xgot <- abs(cmp_xgot$pred_path - cmp_xgot$pred_train)
say(sprintf("xGOT v5_nobc PARITY (%s %s): %d SOT | max |diff| = %.2e | >1e-6: %d | >1e-4: %d",
            LG, SE, nrow(cmp_xgot), max(d_xgot), sum(d_xgot > 1e-6), sum(d_xgot > 1e-4)))

# Invariance check (flipping is_big_chance)
spadl_flip <- spadl
spadl_flip$is_big_chance <- if ("is_big_chance" %in% names(spadl_flip)) ifelse(is.na(spadl_flip$is_big_chance), 1L, 1L - as.integer(spadl_flip$is_big_chance)) else 1L
s_xg2 <- suppressMessages(add_xg_to_spadl(spadl_flip, m_xg_loaded, season = SE, shot_lookup = lk, events = events, foot_history = foot_hist))
s_xgot2 <- suppressMessages(add_xgot_to_spadl(spadl_flip, m_xgot_loaded, lk, season = SE, events = events, foot_history = foot_hist))
say(sprintf("Invariance check (flipping is_big_chance): xG max_diff=%.6f | xGOT max_diff=%.6f",
            max(abs(s_xg$xg - s_xg2$xg), na.rm = TRUE), max(abs(s_xgot$xgot - s_xgot2$xgot), na.rm = TRUE)))
stopifnot(max(abs(s_xg$xg - s_xg2$xg), na.rm = TRUE) == 0, max(abs(s_xgot$xgot - s_xgot2$xgot), na.rm = TRUE) == 0)

# Save clean JSON report card
jsonlite::write_json(list(
  xg_v7_nobc = list(
    n_shots = nrow(df_xg), n_features = length(XG_V7_FEATS), best_nrounds = best_xg,
    cv_ll = round(cv_ll_v7, 5), md5 = md5_xg, pin = substr(md5_xg, 1, 8),
    size_kb = round(file.info(out_xg)$size / 1024),
    player_yoy_n = nrow(yoy_pl),
    player_yoy_rate_r = round(cor(yoy_pl$res_rate, yoy_pl$res_rate_n), 4),
    player_yoy_rate_w = round(wcor(yoy_pl$res_rate, yoy_pl$res_rate_n, w_pl), 4),
    player_yoy_tot_r  = round(cor(yoy_pl$res_tot, yoy_pl$res_tot_n), 4),
    rolling10_r = round(cor(r10$xgd_prev, r10$gd_next), 4),
    epl_splithalf_r = round(cor(epl_h$xgd1, epl_h$gd2), 4),
    l8_splithalf_r = round(cor(l8_h$xgd1, l8_h$gd2), 4),
    parity_n = nrow(cmp_xg), parity_max_diff = max(d_xg)
  ),
  xgot_v5_nobc = list(
    n_shots = nrow(df_xgot), n_features = length(XGOT_V5_FEATS), best_nrounds = best_g,
    cv_ll = round(cv_ll_g5, 5), md5 = md5_xgot, pin = substr(md5_xgot, 1, 8),
    size_kb = round(file.info(out_xgot)$size / 1024),
    gsaa_yoy_n = nrow(yoy_gk),
    gsaa_rate_yoy_r = round(cor(yoy_gk$gsaa_rate, yoy_gk$gsaa_rate_n), 4),
    gsaa_tot_yoy_r = round(cor(yoy_gk$gsaa_tot, yoy_gk$gsaa_tot_n), 4),
    mean_xgot_on_goals = round(mean(ev_g[goal == 1L]$oof_g5), 4),
    parity_n = nrow(cmp_xgot), parity_max_diff = max(d_xgot)
  )
), file.path(V7, "v7_v5_prod_report_card.json"), auto_unbox = TRUE, pretty = TRUE)
say("DONE")
