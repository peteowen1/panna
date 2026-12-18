# xG v6 (leak-free): package metadata + full-season ENG 2024-2025 end-to-end parity check.
# =============================================================================
# Mirrors xgv_10_package_and_check.R:
#   1. Stamps `na_is_missing = TRUE`, `penalty_xg`, and `penalty_xg_by_season` onto
#      `data-raw/cache/epv/xg-vnext/xg_model_v6_nobc.rds`.
#   2. Runs the full serving path on ENG 2024-2025:
#      load_opta_match_events() -> convert_opta_to_spadl() -> add_xg_to_spadl(..., xg_model_v6_nobc)
#      and asserts max |diff| < 1e-6 against direct prediction from `shot_features.parquet`.
#   3. Inspects `xgot_model_v3_2.rds` feature list for is_big_chance / q89.
#
# Run from C:\dev\pannaverse\panna:
#   Rscript data-raw/epv/xg-vnext/xgv_16_package_and_check_v6.R

suppressMessages({
  library(data.table)
  library(arrow)
  library(dplyr)
  devtools::load_all(quiet = TRUE)
})

X  <- "data-raw/cache/epv/xg-vnext"
OD <- "C:/dev/pannaverse/pannadata/data/opta/"
LG <- "ENG"
SE <- "2024-2025"
V6F <- file.path(X, "xg_model_v6_nobc.rds")

# 1. Stamp penalty_xg & na_is_missing metadata cleanly
pr <- fread(file.path(X, "penalty_rates.csv"))
by_season <- unique(pr[, .(season_num, prior)])[order(season_num)]
tab <- setNames(round(by_season$prior, 5), by_season$season_num)
cur <- tab[[as.character(max(as.integer(names(tab))) - 1L)]]

m6 <- readRDS(V6F)
m6$panna_metadata$na_is_missing <- TRUE
m6$panna_metadata$penalty_xg <- cur
m6$panna_metadata$penalty_xg_by_season <- tab
saveRDS(m6, V6F)
cat(sprintf("Stamped %s: na_is_missing=TRUE, penalty_xg=%.4f, by_season=%d rows, features=%d\n",
            basename(V6F), cur, length(tab), length(m6$feature_names)))

# Check xGOT v3.2 features too
xgot_p <- file.path(X, "xgot_model_v3_2.rds")
if (file.exists(xgot_p)) {
  xgot3 <- readRDS(xgot_p)
  cat(sprintf("xgot_model_v3_2 features (%d): %s\n",
              length(xgot3$feature_names), paste(xgot3$feature_names, collapse = ", ")))
  cat(sprintf("xgot_model_v3_2 contains is_big_chance=%s, q89=%s\n",
              "is_big_chance" %in% xgot3$feature_names, "q89" %in% xgot3$feature_names))
}

# 2. Full serving path on ENG 2024-2025
# Build foot_history from the exact same shot snapshot `shot_features.parquet` used at training time
# (since pannadata's live opta_shot_events.parquet has newly backfilled historical matches since Sep 2026).
sf_all <- as.data.table(read_parquet(file.path(X, "shot_features.parquet")))
sf_all[, `:=`(match_id = as.character(match_id), event_id = as.character(event_id))]
sf_fh_src <- sf_all[!is.na(player_id) & !is.na(match_date) & is_header == 0 & (is_right_foot == 1 | is_left_foot == 1),
                    .(match_id, player_id, match_date = as.Date(match_date),
                      body_part = fifelse(is_right_foot == 1, "RightFoot", "LeftFoot"))]
foot_hist <- .shot_foot_history(sf_fh_src)

events <- load_opta_match_events(LG, season = SE, source = "local")
spadl <- convert_opta_to_spadl(events)
lk <- .epv_shot_lookup(LG, SE)
s1 <- add_xg_to_spadl(spadl, m6, season = SE, shot_lookup = lk, events = events, foot_history = foot_hist)
sc <- as.data.table(s1)[action_type == "shot", .(match_id = as.character(match_id), event_id = as.character(original_event_id), xg_path = xg)]

# 3. Direct training-matrix prediction on the same ENG 2024-2025 non-penalty shots (excluding direct corners)
sf <- sf_all[competition == "EPL" & season == SE & is_penalty == 0]

# Exclude direct corners (which serving overrides to DIRECT_CORNER_XG)
dcf <- read_parquet(file.path(X, "direct_corner_flags.parquet"))
sf[, q263 := paste(match_id, event_id) %in% paste(dcf$match_id, dcf$event_id)]
dc <- panna:::.is_direct_corner(sf$x, sf$y, fifelse(sf$is_corner %in% 1, "Corner", ""), sf$q263)
sf <- sf[!dc][, q263 := NULL]

# Compute exact same 6 derived geometry features as training
has_a <- sf$has_assist %in% c(1L, TRUE) & !is.na(sf$a_x) & !is.na(sf$a_y)
sf[, `:=`(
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

fs <- m6$feature_names
for (v in fs) if (is.logical(sf[[v]])) set(sf, j = v, value = as.integer(sf[[v]]))
sf[, xg_train := predict(m6$model, xgboost::xgb.DMatrix(as.matrix(sf[, ..fs]), missing = NA))]

cmp <- merge(sc, sf[, .(match_id, event_id, xg_train)], by = c("match_id", "event_id"))
diffs <- abs(cmp$xg_path - cmp$xg_train)
cat(sprintf("\nxG v6_nobc END-TO-END PARITY (%s %s): %d shots compared | max |diff| = %.2e | over 1e-6: %d\n",
            LG, SE, nrow(cmp), max(diffs), sum(diffs > 1e-6)))
if (sum(diffs > 1e-6) > 0L) {
  cmp[, diff := xg_path - xg_train]
  print(head(cmp[order(-abs(diff))], 10))
  stop("PARITY CHECK FAILED: diffs > 1e-6 detected!")
}
cat("PARITY CHECK PASSED (< 1e-6 exact match across entire EPL 2024-25 season!)\n")
