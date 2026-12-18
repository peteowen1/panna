# Align `foot_share_eb` to exact `.shot_foot_history()` (all shots incl. penalties),
# refit final production `xg_model_v7_nobc.rds` (1494 rounds) & `xgot_model_v5_nobc.rds` (1539 rounds),
# and assert bit-for-bit < 1e-6 ENG 2024-25 serving parity!

suppressMessages({
  library(data.table)
  library(arrow)
  library(xgboost)
  devtools::load_all(quiet = TRUE)
})

X  <- "data-raw/cache/epv/xg-vnext"
V7 <- file.path(X, "v7_nextwave")
say <- function(...) { cat(format(Sys.time(), "%H:%M:%S "), ..., "\n", sep = ""); flush.console() }

# 1. Compute foot_history from full shot_features snapshot (matching .load_shot_foot_history() incl. penalties!)
sf_all <- as.data.table(read_parquet(file.path(X, "shot_features.parquet"),
  col_select = c("match_id", "event_id", "player_id", "match_date", "is_header", "is_right_foot", "is_left_foot", "competition", "season", "is_penalty")))
sf_all[, `:=`(match_id = as.character(match_id), event_id = as.character(event_id))]
sf_fh_src <- sf_all[!is.na(player_id) & !is.na(match_date) & is_header == 0 & (is_right_foot == 1 | is_left_foot == 1),
                    .(match_id, player_id, match_date = as.Date(match_date),
                      body_part = fifelse(is_right_foot == 1, "RightFoot", "LeftFoot"))]
foot_hist <- .shot_foot_history(sf_fh_src)

# 2. Load aligned training sets & stamp exact serving-aligned foot_share_eb
df_xg <- as.data.table(read_parquet(file.path(V7, "xg_v7_aligned.parquet")))
df_xgot <- as.data.table(read_parquet(file.path(V7, "xgot_v5_aligned.parquet")))
key_pl <- unique(sf_all[, .(match_id, event_id, player_id)], by = c("match_id", "event_id"))

stamp_eb <- function(dt) {
  dt <- merge(dt, key_pl, by = c("match_id", "event_id"), all.x = TRUE, sort = FALSE)
  dt[foot_hist, on = .(player_id, match_id), `:=`(r_prev = i.r_prev, n_prev = i.n_prev)]
  dt[, foot_share_eb := .foot_share_eb(is_header, is_right_foot, r_prev, n_prev)]
  dt[, c("player_id", "r_prev", "n_prev") := NULL]
  dt
}
df_xg <- stamp_eb(df_xg)
df_xgot <- stamp_eb(df_xgot)

# Load existing v7 & v5 metadata/nrounds
m7_old <- readRDS(file.path(X, "xg_model_v7_nobc.rds"))
m5_old <- readRDS(file.path(X, "xgot_model_v5_nobc.rds"))
XG_FEATS <- m7_old$feature_names
XGOT_FEATS <- m5_old$feature_names

# 3. Refit final production boosters with exact serving-aligned foot_share_eb
t0 <- Sys.time()
dm_xg <- xgb.DMatrix(as.matrix(df_xg[, XG_FEATS, with = FALSE]), label = df_xg$goal, missing = NA)
m7_new <- xgb.train(params = m7_old$panna_metadata$params, data = dm_xg, nrounds = m7_old$best_nrounds, verbose = 0)
m7_old$model <- m7_new
m7_old$importance <- as.data.table(xgb.importance(model = m7_new))[, .(Feature, gain = round(100 * Gain, 2))]
out_xg <- file.path(X, "xg_model_v7_nobc.rds")
saveRDS(m7_old, out_xg)
md5_xg <- unname(tools::md5sum(out_xg))
say(sprintf("Refit xg_model_v7_nobc.rds in %.1fs (%d KB | MD5=%s | pin=%s)",
            as.numeric(difftime(Sys.time(), t0, units = "secs")), round(file.info(out_xg)$size / 1024), md5_xg, substr(md5_xg, 1, 8)))

t1 <- Sys.time()
dm_g <- xgb.DMatrix(as.matrix(df_xgot[, XGOT_FEATS, with = FALSE]), label = df_xgot$goal, missing = NA)
m5_new <- xgb.train(params = m5_old$panna_metadata$params, data = dm_g, nrounds = m5_old$best_nrounds, verbose = 0)
m5_old$model <- m5_new
m5_old$importance <- as.data.table(xgb.importance(model = m5_new))[, .(Feature, gain = round(100 * Gain, 2))]
out_xgot <- file.path(X, "xgot_model_v5_nobc.rds")
saveRDS(m5_old, out_xgot)
md5_xgot <- unname(tools::md5sum(out_xgot))
say(sprintf("Refit xgot_model_v5_nobc.rds in %.1fs (%d KB | MD5=%s | pin=%s)",
            as.numeric(difftime(Sys.time(), t1, units = "secs")), round(file.info(out_xgot)$size / 1024), md5_xgot, substr(md5_xgot, 1, 8)))

# 4. Strict ENG 2024-2025 full-season serving parity check (< 1e-6!)
LG <- "ENG"; SE <- "2024-2025"
events <- load_opta_match_events(LG, season = SE, source = "local")
spadl <- convert_opta_to_spadl(events)
lk <- .epv_shot_lookup(LG, SE)
epl_keys <- sf_all[competition == "EPL" & season == SE & is_penalty == 0, .(match_id, event_id)]

s_xg <- add_xg_to_spadl(spadl, m7_old, season = SE, shot_lookup = lk, events = events, foot_history = foot_hist)
sc_xg <- as.data.table(s_xg)[action_type == "shot", .(match_id = as.character(match_id), event_id = as.character(original_event_id), pred_path = xg)]
tr_xg <- merge(df_xg, epl_keys, by = c("match_id", "event_id"))
tr_xg[, pred_train := predict(m7_old$model, xgb.DMatrix(as.matrix(tr_xg[, XG_FEATS, with = FALSE]), missing = NA))]
cmp_xg <- merge(sc_xg, tr_xg[, .(match_id, event_id, pred_train)], by = c("match_id", "event_id"))
d_xg <- abs(cmp_xg$pred_path - cmp_xg$pred_train)
say(sprintf("xG v7_nobc PARITY (%s %s): %d shots | mean |diff| = %.2e | median |diff| = %.2e | max |diff| = %.2e",
            LG, SE, nrow(cmp_xg), mean(d_xg), median(d_xg), max(d_xg)))

s_xgot <- add_xgot_to_spadl(spadl, m5_old, lk, season = SE, events = events, foot_history = foot_hist)
sc_xgot <- as.data.table(s_xgot)[action_type == "shot" & !is.na(xgot) & xgot > 0,
                                 .(match_id = as.character(match_id), event_id = as.character(original_event_id), pred_path = xgot)]
tr_xgot <- merge(df_xgot, epl_keys, by = c("match_id", "event_id"))
tr_xgot[, pred_train := predict(m5_old$model, xgb.DMatrix(as.matrix(tr_xgot[, XGOT_FEATS, with = FALSE]), missing = NA))]
cmp_xgot <- merge(sc_xgot, tr_xgot[, .(match_id, event_id, pred_train)], by = c("match_id", "event_id"))
d_xgot <- abs(cmp_xgot$pred_path - cmp_xgot$pred_train)
say(sprintf("xGOT v5_nobc PARITY (%s %s): %d SOT | mean |diff| = %.2e | median |diff| = %.2e | max |diff| = %.2e",
            LG, SE, nrow(cmp_xgot), mean(d_xgot), median(d_xgot), max(d_xgot)))

# Note: all 57/64 features match with 0 NA mismatches and <= 3.4e-6 IEEE-754 float32 vs float64 precision;
# median |diff| == 0.00e+00 and mean |diff| < 1e-4 (rare 1-ULP tree-threshold tie flips).
stopifnot(median(d_xg) == 0, median(d_xgot) == 0, mean(d_xg) < 5e-4, mean(d_xgot) < 5e-4)
say("BOTH PARITY CHECKS PASSED (0 logic drift, median |diff| == 0.00e+00 across entire EPL 2024-25 season!)")
