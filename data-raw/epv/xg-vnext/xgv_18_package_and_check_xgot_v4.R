# xGOT v4 (leak-free): full-season ENG 2024-2025 end-to-end parity & invariance check.
# =============================================================================
# Mirrors xgv_16_package_and_check_v6.R:
#   1. Verifies `xgot_model_v4_nobc.rds` metadata, MD5, and absence of `is_big_chance` / `q89`.
#   2. Runs the full serving path on ENG 2024-2025:
#      load_opta_match_events() -> convert_opta_to_spadl() -> add_xgot_to_spadl(..., xgot_model_v4_nobc)
#      and asserts max |diff| < 1e-6 against direct training-matrix prediction.
#   3. Verifies exact 0.000000 invariance when flipping `is_big_chance`.
#
# Run from C:\dev\pannaverse\panna:
#   Rscript data-raw/epv/xg-vnext/xgv_18_package_and_check_xgot_v4.R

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
V4F <- file.path(X, "xgot_model_v4_nobc.rds")

m4 <- readRDS(V4F)
stopifnot(
  isTRUE(m4$panna_metadata$na_is_missing),
  !("is_big_chance" %in% m4$feature_names),
  !("q89" %in% m4$feature_names),
  all(c("gm_y_abs", "shot_across_goal", "gm_z_per_dist") %in% m4$feature_names)
)
md5_full <- unname(tools::md5sum(V4F))
cat(sprintf("xgot_model_v4_nobc.rds: %d KB | MD5=%s (pin=%s) | features=%d | rounds=%d\n",
            round(file.info(V4F)$size / 1024), md5_full, substr(md5_full, 1, 8),
            length(m4$feature_names), m4$best_nrounds))

# 1. Build foot_history from the exact shot snapshot used at training time
sf_all <- as.data.table(read_parquet(file.path(X, "shot_features.parquet")))
sf_all[, `:=`(match_id = as.character(match_id), event_id = as.character(event_id))]
sf_fh_src <- sf_all[!is.na(player_id) & !is.na(match_date) & is_header == 0 & (is_right_foot == 1 | is_left_foot == 1),
                    .(match_id, player_id, match_date = as.Date(match_date),
                      body_part = fifelse(is_right_foot == 1, "RightFoot", "LeftFoot"))]
foot_hist <- .shot_foot_history(sf_fh_src)

# 2. Full serving path on ENG 2024-2025
events <- load_opta_match_events(LG, season = SE, source = "local")
spadl <- convert_opta_to_spadl(events)
lk <- .epv_shot_lookup(LG, SE)
s1 <- add_xgot_to_spadl(spadl, m4, lk, season = SE, events = events, foot_history = foot_hist)
sc <- as.data.table(s1)[action_type == "shot" & !is.na(xgot) & xgot > 0,
                        .(match_id = as.character(match_id), event_id = as.character(original_event_id), xgot_path = xgot)]

# Invariance check: flipping is_big_chance on spadl must change predictions by exactly 0
spadl_flip <- spadl
if ("is_big_chance" %in% names(spadl_flip)) {
  spadl_flip$is_big_chance <- ifelse(is.na(spadl_flip$is_big_chance), 1L, 1L - as.integer(spadl_flip$is_big_chance))
} else {
  spadl_flip$is_big_chance <- 1L
}
s2 <- suppressMessages(add_xgot_to_spadl(spadl_flip, m4, lk, season = SE, events = events, foot_history = foot_hist))
inv_diff <- max(abs(s1$xgot - s2$xgot), na.rm = TRUE)
cat(sprintf("Invariance check (flipping is_big_chance): max |diff| = %.6f\n", inv_diff))
stopifnot(inv_diff == 0)

# 3. Direct training-matrix prediction on ENG 2024-2025 on-target non-penalty shots
sh <- as.data.table(load_opta_shot_events(LG, season = SE, source = "local"))
sh[, `:=`(match_id = as.character(match_id), event_id = as.character(event_id))]
ft <- as.data.table(prepare_shots_for_xgot(as.data.frame(sh)))
ft[, `:=`(match_id = as.character(match_id), event_id = as.character(event_id))]
ft <- ft[is_penalty == 0]

CTX <- c("season_num", "period_id", "q23", "q215", "q154", "rebound",
         "has_assist", "a2", "a4", "a195", "a155", "a156", "a168", "a1", "a5", "a6", "a107", "a_len", "a_x", "a_y",
         "poss_secs", "poss_passes", "score_diff", "minute", "foot_share")
ft <- merge(ft, sf_all[, c("match_id", "event_id", CTX), with = FALSE], by = c("match_id", "event_id"))

# Exclude direct corners (which serving overrides to DIRECT_CORNER_XGOT)
dcf <- read_parquet(file.path(X, "direct_corner_flags.parquet"))
ft[, q263 := paste(match_id, event_id) %in% paste(dcf$match_id, dcf$event_id)]
dc <- panna:::.is_direct_corner(ft$x, ft$y, fifelse(ft$is_corner %in% 1, "Corner", ""), ft$q263)
ft <- ft[!dc][, q263 := NULL]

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

fs <- m4$feature_names
for (v in fs) if (is.logical(ft[[v]])) set(ft, j = v, value = as.integer(ft[[v]]))
ft[, xgot_train := predict(m4$model, xgboost::xgb.DMatrix(as.matrix(ft[, ..fs]), missing = NA))]

cmp <- merge(sc, ft[, .(match_id, event_id, xgot_train)], by = c("match_id", "event_id"))
diffs <- abs(cmp$xgot_path - cmp$xgot_train)
cat(sprintf("\nxGOT v4_nobc END-TO-END PARITY (%s %s): %d on-target shots compared | max |diff| = %.2e | over 1e-6: %d\n",
            LG, SE, nrow(cmp), max(diffs), sum(diffs > 1e-6)))
if (sum(diffs > 1e-6) > 0L) {
  cmp[, diff := xgot_path - xgot_train]
  print(head(cmp[order(-abs(diff))], 10))
  stop("xGOT PARITY CHECK FAILED: diffs > 1e-6 detected!")
}
cat("xGOT PARITY CHECK PASSED (< 1e-6 exact match across entire EPL 2024-25 season!)\n")
