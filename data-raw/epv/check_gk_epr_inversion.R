## check_gk_epr_inversion.R -- DIAGNOSTIC, not a pipeline step (issue #209).
##
## Why is a keeper's EPR NEGATIVELY related to goal difference? Works from PUBLIC
## release files only, so it runs anywhere:
##
##   Rscript data-raw/epv/check_gk_epr_inversion.R <data_dir>
##
## <data_dir> holds  gl/game_logs_<season>.parquet  (blog-latest),
##                   fixtures.parquet               (opta-latest: opta_fixtures),
##                   epr_weekly.parquet             (opta-latest: opta_epr_weekly; optional, ~0.9 GB).
##
## Part A (needs epr_weekly): leak-free team-level slopes, GD ~ own-minus-opponent
##   minutes-weighted sum of the as-at EPR by position group, starters only, snapshot
##   strictly before the match (lag asserted >= 1, 35-day staleness cap).
## Part B: keeper-vs-keeper prior-form slopes of each per-game EPV component on GD
##   (strictly earlier matches only, >= 900 prior minutes), to find WHICH term inverts.
## Part C: match- and keeper-season-level correlation of the receiver credit
##   (epv_as_receiver, recovered as epv_offensive - passing - shooting - dribbling -
##   aerial_att) with xGOT faced, plus what-if replacements. What-ifs are in-sample
##   diagnostics, not a proposed fix.
suppressMessages({library(arrow); library(data.table)})
args <- commandArgs(trailingOnly = TRUE)
dd <- if (length(args)) args[1] else "/tmp/agent-data"

cols <- c("player_id","match_id","match_date","league","season","team_id","position","pos_grp",
  "total_minutes","epv_offensive","epv_passing","epv_shooting","epv_dribbling","epv_aerial_att",
  "epv_keeping","epv_shot_stopping","epv_defending","epv_aerial","epv_offensive_adj","epv_defensive_adj",
  "epv_total_adj","xgot_faced","goals_conceded","gsaa")
gl <- rbindlist(lapply(list.files(file.path(dd, "gl"), full.names = TRUE), function(p) {
  d <- as.data.table(read_parquet(p)); d[, intersect(cols, names(d)), with = FALSE] }), fill = TRUE)
gl <- unique(gl, by = c("player_id", "match_id"))
gl[, match_date := as.Date(sub("Z$", "", match_date))]
fx <- as.data.table(read_parquet(file.path(dd, "fixtures.parquet")))[, .(match_id,
  home_team_id, away_team_id, home_score = as.numeric(home_score), away_score = as.numeric(away_score))]
fx <- rbind(fx[, .(match_id, team_id = home_team_id, gd = home_score - away_score)],
            fx[, .(match_id, team_id = away_team_id, gd = away_score - home_score)])

## ---- Part A -----------------------------------------------------------------
wf <- file.path(dd, "epr_weekly.parquet")
if (file.exists(wf)) {
  cat("\n=== A. as-at EPR, team-level slopes (own - opponent), starters ===\n")
  W <- as.data.table(dplyr::collect(dplyr::select(dplyr::filter(open_dataset(wf),
        snapshot_date >= as.Date("2016-01-01")),
        player_id, epr, epr_offensive, epr_defensive, wt_games, snapshot_date)))
  W[, snap := snapshot_date]; setkey(W, player_id, snapshot_date)
  st <- gl[pos_grp %in% c("GK","DEF","MID","FWD") & position != "Substitute" & total_minutes > 0 &
           match_date >= "2016-08-01"]
  st[, jd := match_date - 1L]; setkey(st, player_id, jd)
  j <- W[st, roll = 35L]; j[, lag := as.integer(match_date - snap)]
  stopifnot(min(j$lag, na.rm = TRUE) >= 1)
  j[, mins90 := total_minutes / 90]
  fitA <- function(d, v, label) {
    x <- d[!is.na(get(v))]; x[, val := get(v)]
    s <- x[, .(s = sum(val * mins90)), by = .(match_id, team_id, pos_grp)]
    tm <- merge(dcast(s, match_id + team_id ~ pos_grp, value.var = "s", fill = 0), fx, by = c("match_id","team_id"))
    tm <- tm[match_id %in% tm[, .N, by = match_id][N == 2, match_id]]
    o <- tm[, .(match_id, o_team = team_id, oGK = GK, oDEF = DEF, oMID = MID, oFWD = FWD)]
    g <- merge(tm, o, by = "match_id", allow.cartesian = TRUE)[team_id != o_team]
    for (p in c("GK","DEF","MID","FWD")) g[, paste0("d_", p) := get(p) - get(paste0("o", p))]
    co <- summary(lm(gd ~ d_GK + d_DEF + d_MID + d_FWD, g))$coefficients
    data.table(label = label, metric = v, n = nrow(g), GK = round(co["d_GK",1],3), GK_se = round(co["d_GK",2],3),
               DEF = round(co["d_DEF",1],3), MID = round(co["d_MID",1],3), FWD = round(co["d_FWD",1],3),
               vif_GK = round(1 / (1 - summary(lm(d_GK ~ d_DEF + d_MID + d_FWD, g))$r.squared), 3))
  }
  j[, sy := as.integer(format(match_date, "%Y")) + (as.integer(format(match_date, "%m")) >= 7)]
  print(rbindlist(c(lapply(c("epr","epr_offensive","epr_defensive"), function(v) fitA(j, v, "all")),
    list(fitA(j[sy <= 2019], "epr", "2016-19"), fitA(j[sy %in% 2020:2022], "epr", "2020-22"),
         fitA(j[sy >= 2023], "epr", "2023-26")))))
}

## ---- Part B / C --------------------------------------------------------------
gl[, handling := epv_keeping - epv_shot_stopping]
gl[, recv := epv_offensive - epv_passing - epv_shooting - epv_dribbling - epv_aerial_att]
gl[, total_ex_recv := epv_total_adj - recv]
k <- gl[pos_grp == "GK" & position != "Substitute" & total_minutes >= 80 & match_date >= "2015-08-01"]
setorder(k, player_id, match_date)
pf <- function(cc, d0 = k) {
  d <- d0[!is.na(get(cc)), .(player_id, match_id, team_id, match_date, mins = total_minutes, v = get(cc))]
  d[, `:=`(cv = cumsum(v) - v, cm = cumsum(mins) - mins), by = player_id]   # strictly prior matches
  d <- merge(d[cm >= 900, .(match_id, team_id, val = cv / cm * 90)], fx, by = c("match_id","team_id"))
  d <- d[match_id %in% d[, .N, by = match_id][N == 2, match_id]]
  g <- merge(d, d[, .(match_id, o_team = team_id, oval = val)], by = "match_id", allow.cartesian = TRUE)[team_id != o_team]
  g[, dv := val - oval]; co <- summary(lm(gd ~ dv, g))$coefficients
  data.table(component = cc, n = nrow(g), sd = round(sd(g$val), 4), slope = round(co[2,1], 3), se = round(co[2,2], 3))
}
cat("\n=== B. keeper-vs-keeper prior-form slope of each component on goal difference ===\n")
print(rbindlist(lapply(c("epv_passing","epv_shot_stopping","handling","epv_defending","epv_aerial",
  "recv","epv_offensive_adj","epv_defensive_adj","epv_total_adj","total_ex_recv","gsaa","xgot_faced"), pf)))

cat("\n=== C. receiver credit (epv_as_receiver) vs chances faced ===\n")
kc <- k[!is.na(xgot_faced) & total_minutes >= 80]
cat(sprintf("n keeper-matches %d | mean per match: recv %.4f  passing %.4f  shot_stopping %.4f  keeping %.4f\n",
  nrow(kc), mean(kc$recv), mean(kc$epv_passing), mean(kc$epv_shot_stopping), mean(kc$epv_keeping)))
cat(sprintf("cor(recv, xgot_faced) = %.3f | cor(shot_stopping, xgot_faced) = %.3f | cor(recv, goals_conceded) = %.3f\n",
  cor(kc$recv, kc$xgot_faced), cor(kc$epv_shot_stopping, kc$xgot_faced), cor(kc$recv, kc$goals_conceded)))
kc[, sy := as.integer(format(match_date, "%Y")) + (as.integer(format(match_date, "%m")) >= 7)]
ks <- kc[, .(n = .N, recv = mean(recv), ss = mean(epv_shot_stopping), xg = mean(xgot_faced)), by = .(player_id, sy)][n >= 15]
cat(sprintf("keeper-season (n=%d, 15+ starts): cor(recv, xgot_faced) = %.3f | cor(shot_stopping, xgot_faced) = %.3f\n",
  nrow(ks), cor(ks$recv, ks$xg), cor(ks$ss, ks$xg)))
b <- unname(coef(lm(recv ~ xgot_faced, kc))[2]); cat(sprintf("recv per xGOT faced: %.4f\n", b))
cat("\nwhat-if keeper values (in-sample, GK-vs-GK, prior form):\n")
k[, `:=`(w_strip = epv_total_adj - b * xgot_faced, w_gsaa_b = total_ex_recv + b * gsaa, w_gsaa_half = total_ex_recv + 0.5 * gsaa)]
print(rbindlist(lapply(c("epv_total_adj","total_ex_recv","w_strip","w_gsaa_b","w_gsaa_half"), pf)))
