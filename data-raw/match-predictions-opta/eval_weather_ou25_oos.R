# ==============================================================================
# eval_weather_ou25_oos.R
# Strictly Out-of-Sample Benchmark: Pre-Match Weather (wind_kmh, rain_mm,
# wet-ball index) via `sportweather` on Football O/U 2.5 Goals (Big-5 Stadiums)
# vs Bet365 Opening & Pinnacle Closing!
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(arrow)
  library(sportweather)
})

md <- as.data.table(readRDS("C:/dev/pannaverse/panna/data-raw/cache-predictions-opta/04_match_dataset.rds"))
md[, match_date := as.Date(match_date)]
d <- md[match_status == "Played" & !is.na(home_goals) & !is.na(away_goals) & match_date >= as.Date("2022-01-01") & match_date <= as.Date("2026-11-30")]
d[, `:=`(tot_goals = home_goals + away_goals, over25 = as.integer(home_goals + away_goals > 2.5))]

# Map home teams to canonical sportweather football stadiums (zero network if cached, fast Open-Meteo archive if missing!)
team_to_venue <- c(
  "Manchester United" = "Old Trafford", "Man United" = "Old Trafford",
  "Liverpool" = "Anfield",
  "Arsenal" = "Emirates Stadium",
  "Chelsea" = "Stamford Bridge",
  "Manchester City" = "Etihad Stadium", "Man City" = "Etihad Stadium",
  "Tottenham Hotspur" = "Tottenham Hotspur Stadium", "Tottenham" = "Tottenham Hotspur Stadium",
  "Newcastle United" = "St. James' Park", "Newcastle" = "St. James' Park",
  "Aston Villa" = "Villa Park",
  "Real Madrid" = "Santiago Bernabeu",
  "Barcelona" = "Camp Nou",
  "Atletico Madrid" = "Metropolitano",
  "Bayern Munich" = "Allianz Arena", "Bayern München" = "Allianz Arena",
  "Borussia Dortmund" = "Signal Iduna Park",
  "Inter" = "San Siro", "AC Milan" = "San Siro", "Milan" = "San Siro",
  "Juventus" = "Allianz Stadium",
  "Paris Saint-Germain" = "Parc des Princes", "PSG" = "Parc des Princes",
  "Celtic" = "Celtic Park", "Rangers" = "Ibrox Stadium"
)

d[, sw_venue := unname(team_to_venue[home_team])]
sub <- d[!is.na(sw_venue)]
cat(sprintf("Mapped %d played matches (2022-2026) across %d major European stadiums in sportweather\n",
            nrow(sub), length(unique(sub$sw_venue))))

v_tbl <- sw_venues()[grepl("football", sport)]
v_use <- v_tbl[venue %in% unique(sub$sw_venue)]
cat(sprintf("Matched %d stadiums in sw_venues(): %s\n", nrow(v_use), paste(v_use$venue, collapse = ", ")))

# Fetch/load daily weather from Open-Meteo archive (cached to parquet by sportweather!)
wx_list <- list()
for (i in seq_len(nrow(v_use))) {
  vn <- v_use$venue[i]
  w <- tryCatch(
    sw_fetch_daily(lat = v_use$lat[i], lon = v_use$lon[i], start_date = "2022-01-01", end_date = "2026-11-30", mode = "archive"),
    error = function(e) NULL
  )
  if (!is.null(w) && nrow(w) > 0L) {
    wt <- as.data.table(w)
    wt[, sw_venue := vn]
    wt[, match_date := as.Date(date)]
    wx_list[[length(wx_list) + 1L]] <- wt
  }
}
wx <- rbindlist(wx_list, fill = TRUE)
cat(sprintf("Loaded %d daily stadium weather rows (cols: %s)\n", nrow(wx), paste(names(wx), collapse = ", ")))

m <- merge(sub, wx, by = c("sw_venue", "match_date"), all.x = FALSE)
# Add roof awareness (retractable roofs shield rain/wind when closed, e.g. Bernabeu)
m <- merge(m, v_use[, .(sw_venue = venue, roof_type)], by = "sw_venue", all.x = TRUE)
m[, is_open := roof_type == "open"]

# Join Football-Data Bet365 Open & Pinnacle Close O/U 2.5 odds
fd_files <- list.files("C:/dev/local_odds_cache/football-data", pattern = "\\.csv$", full.names = TRUE, recursive = TRUE)
norm_tm <- function(x) tolower(trimws(gsub("[^a-zA-Z0-9]+", " ", as.character(x))))
fd_l <- lapply(fd_files, function(fp) {
  x <- tryCatch(fread(fp, showProgress = FALSE), error = function(e) NULL)
  if (is.null(x) || !all(c("Date", "HomeTeam", "AwayTeam", "FTHG", "FTAG") %in% names(x))) return(NULL)
  dt_p <- suppressWarnings(as.Date(x$Date, format = "%d/%m/%Y"))
  na_i <- is.na(dt_p); if (any(na_i)) dt_p[na_i] <- suppressWarnings(as.Date(x$Date[na_i], format = "%d/%m/%y"))
  num <- function(cn) if (cn %in% names(x)) suppressWarnings(as.numeric(x[[cn]])) else rep(NA_real_, nrow(x))
  data.table(fd_date = dt_p, fd_h = norm_tm(x$HomeTeam), fd_a = norm_tm(x$AwayTeam),
             fd_hg = num("FTHG"), fd_ag = num("FTAG"),
             b365_ov = num("B365>2.5"), b365_un = num("B365<2.5"),
             ps_ov = num("PC>2.5"), ps_un = num("PC<2.5"))
})
fd <- rbindlist(fd_l, fill = TRUE)[!is.na(fd_date) & is.finite(b365_ov) & is.finite(b365_un)]
m[, `:=`(nh = norm_tm(home_team), na = norm_tm(away_team))]
jm <- rbindlist(lapply(-1:1, function(sh) merge(m, copy(fd)[, match_date := fd_date + sh], by = "match_date", allow.cartesian = TRUE)))
jm <- jm[home_goals == fd_hg & away_goals == fd_ag & (nh == fd_h | mapply(grepl, fd_h, nh) | mapply(grepl, nh, fd_h))]
jm <- unique(jm, by = "match_id")
setorder(jm, match_date)

rain_col <- intersect(c("rain_mm", "precipitation_sum", "rain_sum"), names(jm))[1]
wind_col <- intersect(c("wind_max_kmh", "wind_gust_max_kmh", "wind_speed_10m_max"), names(jm))[1]
jm[, `:=`(
  rain_mm_use = fifelse(is_open, pmax(0, as.numeric(get(rain_col))), 0),
  wind_kmh    = fifelse(is_open, pmax(0, as.numeric(get(wind_col))), 0),
  p_b365      = (1 / b365_ov) / (1 / b365_ov + 1 / b365_un),
  p_ps        = fifelse(is.finite(ps_ov) & is.finite(ps_un), (1 / ps_ov) / (1 / ps_ov + 1 / ps_un), NA_real_)
)]
jm <- jm[is.finite(rain_mm_use) & is.finite(wind_kmh) & is.finite(p_b365)]
jm[, rain_mm := rain_mm_use]

cat(sprintf("\n=== FOOTBALL WEATHER O/U 2.5 DIAGNOSTIC (n=%d open-stadium matches, 2022-2026) ===\n", nrow(jm)))
cat("Raw goal totals & Over 2.5 residual (Actual - Bet365 Open) by weather regime:\n")
print(jm[, .(
  n = .N,
  avg_goals = round(mean(tot_goals), 3),
  actual_o25 = round(mean(over25), 3),
  b365_o25 = round(mean(p_b365), 3),
  resid_pp = round(100 * mean(over25 - p_b365), 2)
), by = .(regime = fifelse(wind_kmh >= 35 | rain_mm >= 12, "Severe Wind>=35 OR Rain>=12mm",
                  fifelse(wind_kmh >= 25 | rain_mm >= 5, "Moderate Wind>=25 OR Rain>=5mm", "Calm/Dry")))])

# Strictly OOS temporal split (train first 60%, test last 40%): does weather residual beat Bet365 Open / Pinnacle Close?
cut <- as.integer(0.60 * nrow(jm))
tr <- jm[1:cut]; te <- jm[(cut + 1L):nrow(jm)]
ll_bin <- function(y, p) { p <- pmin(pmax(p, 1e-6), 1 - 1e-6); -mean(y * log(p) + (1 - y) * log(1 - p)) }
fit <- glm(over25 ~ offset(qlogis(p_b365)) + I(log1p(rain_mm)) + I(pmax(0, wind_kmh - 20)), data = tr, family = binomial())
cat("\nTrain GLM weather slopes on top of Bet365 Open logit:\n")
print(round(summary(fit)$coefficients, 4))
p_te <- predict(fit, newdata = te, type = "response")
cat(sprintf("OOS Test (n=%d, %s to %s): Bet365 Open LL=%.5f -> +Weather LL=%.5f (dLL=%+.5f)\n",
            nrow(te), min(te$match_date), max(te$match_date), ll_bin(te$over25, te$p_b365), ll_bin(te$over25, p_te),
            ll_bin(te$over25, p_te) - ll_bin(te$over25, te$p_b365)))
# Simulated Under 2.5 bet on severe weather matches in OOS test
sev_te <- te[wind_kmh >= 35 | rain_mm >= 12]
if (nrow(sev_te) >= 5L) {
  pnl_u <- ifelse(sev_te$over25 == 0L, sev_te$b365_un - 1, -1)
  cat(sprintf("OOS Severe Weather Under 2.5 (n=%d): Actual Under=%.1f%% vs B365=%.1f%% | Flat ROI=%+.1f%%\n",
              nrow(sev_te), 100 * mean(sev_te$over25 == 0), 100 * mean(1 - sev_te$p_b365), 100 * mean(pnl_u)))
}
