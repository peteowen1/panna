# Next-game player stat forecasts using the frozen v1b model (panna d12944eda).
#
# Reuses 03_score_stat_glm_v1.R's exact v1b specification without modifying 03:
#   - 6 frozen v1b stats: shots, shots_on_target, tackles, fouls, clearances, yellow
#   - 8 training leagues: EPL, La_Liga, Serie_A, Bundesliga, Ligue_1, Championship,
#     Eredivisie, Primeira_Liga
#   - Baseline 2 offset: log(pmax(weekly_skill * last5_minutes / 90, 0.01))
#   - v1b terms: league_level + opp_allowed + home + intercept (NO team_for term)
#   - Poisson GLM fitted on all training rows strictly before --as-of; negative
#     binomial dispersion estimated by moments on training residuals
#   - Next-fixture features evaluated in post-last-match state (equivalent to
#     appending each team's next fixture as a last row with strictly-earlier decays)
#
# Forecasts are conditional on playing (1+ min), with last-5 average minutes.
# Holdout rule: when run with --as-of 2026-11-22 (the default), nothing on or after
# 2026-11-22 enters training or skills, and holdout games (>= 2026-11-23 EPL) are
# forecasted only — NEVER scored until the 19 Jan 2027 single-shot holdout evaluation.
#
# Usage (run from panna/ in PowerShell; arrow segfaults under Git Bash R):
#   Rscript data-raw/player-stat-preds/04_forecast_next_game.R --as-of 2026-11-22
# Optional flags:
#   --as-of YYYY-MM-DD         Causal cutoff date (default: 2026-11-22)
#   --out-dir <dir>            Output directory (default: data-raw/cache-player-stat-preds)
#   --stats-path <parquet>     Path to opta_player_stats.parquet
#   --skills-path <parquet>    Path to opta_skills_weekly.parquet
#   --fixtures-path <parquet>  Path to opta_fixtures.parquet
#   --sample-team <name>       Team name to print as a sample table (default: Arsenal FC)

suppressMessages({
  library(arrow)
  library(dplyr)
  library(data.table)
})

# ---- Frozen v1b constants (verbatim from 03_score_stat_glm_v1.R, d12944eda) ----
STAT_COLS <- c(
  shots = "totalScoringAtt",
  shots_on_target = "ontargetScoringAtt",
  tackles = "totalTackle",
  fouls = "fouls",
  clearances = "totalClearance",
  yellow = "yellowCard"
)

SKILL_COLS <- c(
  shots = "shots_p90",
  shots_on_target = "shots_on_target_p90",
  tackles = "tackles_p90",
  fouls = "fouls_p90",
  clearances = "clearances_p90",
  yellow = "yellow_cards_p90"
)

TRAIN_LEAGUES <- c(
  "EPL", "La_Liga", "Serie_A", "Bundesliga",
  "Ligue_1", "Championship", "Eredivisie", "Primeira_Liga"
)

V1B_TERMS <- c("league_level", "opp_allowed", "home")
HL_DAYS <- 60
HL_TEAM <- 10
PSEUDO_TEAM <- 3
PSEUDO_LVL <- 20
GRID_EPOCH <- as.Date("2000-01-03")
MIN_HISTORY_DATE <- "2021-07-01"

FORECAST_SCHEMA <- c(
  "player_id", "player_name", "team_id", "team_name",
  "opponent_id", "opponent_name", "match_id", "match_date",
  "league", "is_home", "pred_minutes", "stat",
  "pred_mean", "nb_size", "p_1plus", "p_2plus", "p_3plus",
  "as_of_date"
)

# ---- Strictly-earlier decay helpers (verbatim from 03_score_stat_glm_v1.R) ----
ew_by_days <- function(dates, x, hl) {
  n <- length(dates)
  out <- numeric(n)
  acc <- 0
  if (n > 1L) {
    for (i in 2:n) {
      acc <- 0.5^(as.numeric(dates[i] - dates[i - 1L]) / hl) * (acc + x[i - 1L])
      out[i] <- acc
    }
  }
  out
}

ew_by_index <- function(x, hl) {
  n <- length(x)
  out <- numeric(n)
  acc <- 0
  dk <- 0.5^(1 / hl)
  for (i in seq_len(n)) {
    out[i] <- acc
    acc <- dk * acc + x[i]
  }
  out
}

nb_size_moments <- function(y, mu) {
  ex <- sum((y - mu)^2 - mu)
  if (is.na(ex) || ex <= 0) Inf else sum(mu^2) / ex
}

prob_ge_k <- function(k, mu, size) {
  p <- if (is.finite(size)) {
    pnbinom(k - 1L, size = pmin(size, 1e8), mu = mu, lower.tail = FALSE)
  } else {
    ppois(k - 1L, lambda = mu, lower.tail = FALSE)
  }
  pmin(pmax(as.numeric(p), 0), 1)
}

euro_season_for_date <- function(d) {
  d <- as.Date(d)
  yr <- as.integer(format(d, "%Y"))
  mo <- as.integer(format(d, "%m"))
  start_yr <- if (mo >= 7L) yr else yr - 1L
  sprintf("%d-%d", start_yr, start_yr + 1L)
}

euro_seasons_range <- function(first_start_yr, last_start_yr) {
  yrs <- seq.int(first_start_yr, last_start_yr)
  sprintf("%d-%d", yrs, yrs + 1L)
}

next_euro_season <- function(s) {
  y <- as.integer(substr(s, 1L, 4L))
  sprintf("%d-%d", y + 1L, y + 2L)
}

# ---- CLI & path resolution ----
resolve_input_path <- function(cli_val, env_var, filename) {
  if (!is.null(cli_val) && nzchar(cli_val)) return(cli_val)
  ev <- Sys.getenv(env_var, "")
  if (nzchar(ev)) return(ev)
  candidates <- c(
    file.path("data-raw", "cache-player-stat-preds", "inputs", filename),
    file.path("..", "pannadata", "data", "opta", filename)
  )
  found <- candidates[file.exists(candidates)]
  if (length(found) > 0L) return(found[1L])
  candidates[1L]
}

parse_cli_args <- function(args = commandArgs(trailingOnly = TRUE)) {
  opts <- list(
    as_of = "2026-11-22",
    out_dir = Sys.getenv("FORECAST_OUT_DIR", file.path("data-raw", "cache-player-stat-preds")),
    stats_path = NULL,
    skills_path = NULL,
    fixtures_path = NULL,
    sample_team = "Arsenal FC"
  )
  i <- 1L
  while (i <= length(args)) {
    key <- args[i]
    if (grepl("^--[^=]+=", key)) {
      parts <- strsplit(sub("^--", "", key), "=", fixed = TRUE)[[1L]]
      flag <- parts[1L]
      val <- paste(parts[-1L], collapse = "=")
      i <- i + 1L
    } else if (startsWith(key, "--") && i < length(args)) {
      flag <- sub("^--", "", key)
      val <- args[i + 1L]
      i <- i + 2L
    } else {
      stop(sprintf("Unexpected argument: %s", key), call. = FALSE)
    }
    flag_key <- gsub("-", "_", flag, fixed = TRUE)
    if (!flag_key %in% names(opts)) {
      stop(sprintf("Unknown flag: --%s", flag), call. = FALSE)
    }
    opts[[flag_key]] <- val
  }
  opts$as_of <- as.Date(opts$as_of)
  if (is.na(opts$as_of)) stop("Invalid --as-of date; expected YYYY-MM-DD", call. = FALSE)
  opts$stats_path <- resolve_input_path(opts$stats_path, "PLAYER_STATS_PARQUET", "opta_player_stats.parquet")
  opts$skills_path <- resolve_input_path(opts$skills_path, "SKILLS_WEEKLY_PARQUET", "opta_skills_weekly.parquet")
  opts$fixtures_path <- resolve_input_path(opts$fixtures_path, "FIXTURES_PARQUET", "opta_fixtures.parquet")
  opts
}

# ---- Core strictly-causal v1b forecast builder ----
forecast_next_game <- function(stats_dt, skills_dt, fixtures_dt, as_of) {
  as_of <- as.Date(as_of)
  stopifnot(!is.na(as_of))

  target_season <- euro_season_for_date(as_of)
  target_start_yr <- as.integer(substr(target_season, 1L, 4L))
  train_seasons <- euro_seasons_range(2022L, target_start_yr)
  hist_seasons <- c("2021-2022", train_seasons)
  seasons_in <- c(hist_seasons, as.character(seq.int(2021L, target_start_yr)))

  # 1. Historical player box-scores: strictly BEFORE as_of
  a <- copy(as.data.table(stats_dt))
  req_stats <- c("match_id", "match_date", "player_id", "team_id", "team_position",
                 "competition", "season", "position", "minsPlayed", unname(STAT_COLS))
  missing_stats <- setdiff(req_stats, names(a))
  if (length(missing_stats) > 0L) {
    stop("stats_dt missing columns: ", paste(missing_stats, collapse = ", "), call. = FALSE)
  }
  if (!"player_name" %in% names(a)) a[, player_name := player_id]
  if (!"team_name" %in% names(a)) a[, team_name := team_id]

  for (w in c("minsPlayed", unname(STAT_COLS))) {
    set(a, j = w, value = suppressWarnings(as.numeric(a[[w]])))
    set(a, which(is.na(a[[w]])), w, 0)
  }
  a[, md := as.Date(substr(as.character(match_date), 1L, 10L))]
  a <- a[!is.na(md) & md >= as.Date(MIN_HISTORY_DATE) & md < as_of &
           !is.na(team_id) & nzchar(as.character(team_id)) &
           !is.na(player_id) & nzchar(as.character(player_id))]
  a <- unique(a, by = c("match_id", "team_id", "player_id"))
  if (nrow(a) == 0L) {
    stop(sprintf("No historical player rows strictly before %s", as_of), call. = FALSE)
  }
  max_train_date <- max(a$md)
  stopifnot(max_train_date < as_of)
  a[, home := as.integer(tolower(as.character(team_position)) == "home")]

  # 2. Target fixtures: each team's single earliest league fixture on/after as_of
  fx <- copy(as.data.table(fixtures_dt))
  req_fx <- c("match_id", "match_date", "match_status", "home_team", "away_team",
              "home_team_id", "away_team_id", "competition", "season")
  missing_fx <- setdiff(req_fx, names(fx))
  if (length(missing_fx) > 0L) {
    stop("fixtures_dt missing columns: ", paste(missing_fx, collapse = ", "), call. = FALSE)
  }
  fx[, md := as.Date(substr(as.character(match_date), 1L, 10L))]
  fx_league_season <- fx[competition %in% TRAIN_LEAGUES & season == target_season]
  if (nrow(fx_league_season) == 0L) {
    stop(sprintf("No fixtures found for season %s in the 8 training leagues", target_season), call. = FALSE)
  }

  # All clubs in the 8 leagues for target_season (excludes national teams for squad mapping)
  league_teams <- unique(rbind(
    fx_league_season[, .(competition, team_id = as.character(home_team_id), team_name = as.character(home_team))],
    fx_league_season[, .(competition, team_id = as.character(away_team_id), team_name = as.character(away_team))]
  ), by = c("competition", "team_id"))

  fx_upcoming <- fx_league_season[
    !is.na(md) & md >= as_of &
      !tolower(as.character(match_status)) %in% c("cancelled", "postponed", "abandoned")
  ]
  if (nrow(fx_upcoming) == 0L) {
    stop(sprintf("No upcoming fixtures on/after %s in season %s", as_of, target_season), call. = FALSE)
  }

  team_fixtures <- rbind(
    fx_upcoming[, .(
      competition,
      match_id = as.character(match_id),
      match_date = md,
      team_id = as.character(home_team_id),
      team_name = as.character(home_team),
      opponent_id = as.character(away_team_id),
      opponent_name = as.character(away_team),
      home = 1L
    )],
    fx_upcoming[, .(
      competition,
      match_id = as.character(match_id),
      match_date = md,
      team_id = as.character(away_team_id),
      team_name = as.character(away_team),
      opponent_id = as.character(home_team_id),
      opponent_name = as.character(home_team),
      home = 0L
    )]
  )
  setorder(team_fixtures, competition, team_id, match_date, match_id)
  next_fix <- team_fixtures[, .SD[1L], by = .(competition, team_id)]
  stopifnot(all(next_fix$match_date >= as_of))

  # 3. Historical played rows & rolling last-5 minutes (all competitions, matching 03)
  d_all <- a[season %in% seasons_in & minsPlayed > 0]
  pos <- d_all[position != "Substitute", .N, by = .(player_id, position)][order(-N)][
    , .SD[1L], by = player_id
  ][, .(player_id, pos = position)]
  d_all <- merge(d_all, pos, by = "player_id", all.x = TRUE)
  d_all[is.na(pos), pos := "Unknown"]

  setorder(d_all, player_id, md, match_id)
  d_all[, m5 := shift(frollmean(minsPlayed, 5L, partial = TRUE)), by = player_id]
  d_all[, prior_apps_season := seq_len(.N) - 1L, by = .(player_id, season)]

  # Post-last-match minutes forecast (equivalent to appending a next row to d_all)
  player_last_m5 <- d_all[, .(
    pred_minutes = mean(tail(minsPlayed, 5L)),
    pos = pos[.N],
    player_name = {
      nm <- player_name[!is.na(player_name) & nzchar(as.character(player_name))]
      if (length(nm) > 0L) as.character(nm[length(nm)]) else as.character(player_id[1L])
    }
  ), by = player_id]

  # Active club roster for target_season (strictly < as_of, club teams in TRAIN_LEAGUES only)
  club_apps <- d_all[season == target_season & team_id %in% league_teams$team_id]
  setorder(club_apps, player_id, md, match_id)
  active_roster <- club_apps[, .(
    team_id = as.character(team_id[.N]),
    apps_this_season = .N
  ), by = player_id]
  active_roster <- merge(active_roster, player_last_m5, by = "player_id", all.x = TRUE)

  # 4. Weekly skills: strictly <= as_of (snapshot S uses matches strictly < S)
  skw <- copy(as.data.table(skills_dt))
  req_sk <- c("snapshot_date", "player_id", unname(SKILL_COLS))
  missing_sk <- setdiff(req_sk, names(skw))
  if (length(missing_sk) > 0L) {
    stop("skills_dt missing columns: ", paste(missing_sk, collapse = ", "), call. = FALSE)
  }
  skw <- skw[, ..req_sk]
  skw[, snapshot_date := as.Date(snapshot_date)]
  skw <- skw[!is.na(snapshot_date) & snapshot_date <= as_of]
  for (s in names(SKILL_COLS)) {
    set(skw, j = SKILL_COLS[[s]], value = as.numeric(skw[[SKILL_COLS[[s]]]]))
  }
  max_skill_date <- if (nrow(skw) > 0L) max(skw$snapshot_date) else as.Date(NA)
  if (!is.na(max_skill_date)) stopifnot(max_skill_date <= as_of)

  # Restrict training player-matches to the 8 leagues & attach weekly skills + prev-season pos means
  d <- d_all[competition %in% TRAIN_LEAGUES & season %in% hist_seasons]
  d[, snapshot_date := GRID_EPOCH + (as.integer(md - GRID_EPOCH) %/% 7L) * 7L]
  d <- merge(d, skw, by = c("player_id", "snapshot_date"), all.x = TRUE)

  pmt <- d[, c(list(n_pm = .N), lapply(.SD, function(x) sum(x) / sum(minsPlayed) * 90)),
           by = .(competition, season, pos), .SDcols = unname(STAT_COLS)]
  setnames(pmt, unname(STAT_COLS), paste0("pm_", unname(STAT_COLS)))
  pmt[, season_next := next_euro_season(season)]

  pmt_lg <- d[, lapply(.SD, function(x) sum(x) / sum(minsPlayed) * 90),
              by = .(competition, season), .SDcols = unname(STAT_COLS)]
  setnames(pmt_lg, unname(STAT_COLS), paste0("pmlg_", unname(STAT_COLS)))
  pmt_lg[, season_next := next_euro_season(season)]

  d <- merge(d, pmt[, !"season"],
             by.x = c("competition", "season", "pos"),
             by.y = c("competition", "season_next", "pos"), all.x = TRUE)
  for (nm in names(STAT_COLS)) {
    s <- STAT_COLS[[nm]]
    k <- SKILL_COLS[[nm]]
    r <- d[[k]]
    miss <- is.na(r)
    r[miss] <- d[[paste0("pm_", s)]][miss]
    set(d, j = paste0("r2_", nm), value = r)
  }

  # 5. Team-match totals, decayed league norms, and opp_allowed (strictly earlier)
  tt <- a[competition %in% TRAIN_LEAGUES & season %in% hist_seasons,
          c(list(md = md[1L], home = home[1L]), lapply(.SD, sum)),
          by = .(match_id, team_id, competition), .SDcols = unname(STAT_COLS)]
  op <- tt[, c("match_id", "team_id", unname(STAT_COLS)), with = FALSE]
  setnames(op, c("match_id", "opp_id", paste0("ag_", unname(STAT_COLS))))
  tt <- merge(tt, op, by = "match_id", allow.cartesian = TRUE)[team_id != opp_id]
  stopifnot(tt[, .N, by = .(match_id, team_id)][, all(N == 1L)])

  setorder(tt, competition, md, match_id)
  post_norm <- unique(next_fix[, .(competition)])
  for (s in unname(STAT_COLS)) {
    daily <- tt[, .(S = sum(get(s)), N = .N), by = .(competition, md)][order(competition, md)]
    # Append one post-last-match sentinel date per league to extract post-history league norm
    last_d <- daily[, .(md = max(md) + 1L, S = 0, N = 0L), by = competition]
    daily_ext <- rbind(daily, last_d)[order(competition, md)]
    daily_ext[, `:=`(
      A = ew_by_days(md, S, HL_DAYS),
      W = ew_by_days(md, N, HL_DAYS)
    ), by = competition]
    daily_ext[, norm := fifelse(W > 0, A / W, NA_real_)]

    # Attach historical league norms to tt
    tt[daily_ext[N > 0L], on = .(competition, md), paste0("norm_", s) := i.norm]
    # Extract post-last-match league norm per competition (decay factor cancels in A/W)
    pn <- daily_ext[N == 0L, .(competition, norm_post = norm)]
    post_norm[pn, on = "competition", paste0("norm_", s) := i.norm_post]
  }

  # Historical opp_allowed on tt (and post-last-match state by appending 1 sentinel row per team-league)
  setorder(tt, team_id, competition, md, match_id)
  sentinel_tt <- tt[, .(
    match_id = "__NEXT__",
    md = as_of,
    home = 0L,
    opp_id = "__NEXT__"
  ), by = .(team_id, competition)]
  for (s in unname(STAT_COLS)) {
    sentinel_tt[, (s) := 0]
    sentinel_tt[, (paste0("ag_", s)) := 0]
    sentinel_tt[, (paste0("norm_", s)) := post_norm[.SD, get(paste0("norm_", s)), on = "competition"]]
  }
  tt_ext <- rbind(tt, sentinel_tt, use.names = TRUE)
  setorder(tt_ext, team_id, competition, md, match_id)

  tt_ext[, w_ew := ew_by_index(rep(1, .N), HL_TEAM), by = .(team_id, competition)]
  for (s in unname(STAT_COLS)) {
    nrm <- tt_ext[[paste0("norm_", s)]]
    sa <- paste0("ag_", s)
    tt_ext[, paste0("ag_ew_", s) := ew_by_index(.SD[[1L]], HL_TEAM),
           by = .(team_id, competition), .SDcols = sa]
    set(tt_ext, j = paste0("allow_", s),
        value = log((tt_ext[[paste0("ag_ew_", s)]] + PSEUDO_TEAM * nrm + 0.05) /
                      ((tt_ext$w_ew + PSEUDO_TEAM) * nrm + 0.05)))
  }

  tt_hist <- tt_ext[match_id != "__NEXT__"]
  oa_hist <- tt_hist[, c("match_id", "team_id", paste0("allow_", unname(STAT_COLS))), with = FALSE]
  setnames(oa_hist, "team_id", "opp_id")
  tt_hist <- merge(tt_hist, oa_hist, by = c("match_id", "opp_id"), suffixes = c("", "_opp"))
  feat_hist <- tt_hist[, c("match_id", "team_id", paste0("allow_", unname(STAT_COLS), "_opp")), with = FALSE]
  d <- merge(d, feat_hist, by = c("match_id", "team_id"), all.x = TRUE)

  # Post-last-match allow_<stat> per (competition, team_id) for target fixtures' opponents
  oa_post <- tt_ext[match_id == "__NEXT__",
                    c("competition", "team_id", paste0("allow_", unname(STAT_COLS))), with = FALSE]
  setnames(oa_post, c("team_id", paste0("allow_", unname(STAT_COLS))),
           c("opponent_id", paste0("allow_", unname(STAT_COLS), "_opp")))

  # 6. League level (historical + appended target fixture dates, strictly earlier)
  fut_dates <- unique(next_fix[, .(competition, md = match_date)])
  lvl_fut <- copy(fut_dates)
  for (nm in names(STAT_COLS)) {
    s <- STAT_COLS[[nm]]
    daily_l <- d[!is.na(get(paste0("r2_", nm))),
                 .(Y = sum(get(s)), E = sum(get(paste0("r2_", nm)) * minsPlayed / 90)),
                 by = .(competition, md)][order(competition, md)]
    # Append future target dates with Y = 0, E = 0 so ew_by_days decays cleanly to each fixture date
    f_add <- fut_dates[, .(competition, md, Y = 0, E = 0)]
    daily_l_ext <- rbind(daily_l[, .(competition, md, Y, E, is_fut = FALSE)],
                         f_add[, .(competition, md, Y, E, is_fut = TRUE)])[order(competition, md)]
    daily_l_ext[, `:=`(
      Ya = ew_by_days(md, Y, HL_DAYS),
      Ea = ew_by_days(md, E, HL_DAYS)
    ), by = competition]
    daily_l_ext[, lvl := log((Ya + PSEUDO_LVL) / (Ea + PSEUDO_LVL))]

    d[daily_l_ext[is_fut == FALSE], on = .(competition, md), paste0("lvl_", nm) := i.lvl]
    lvl_fut[daily_l_ext[is_fut == TRUE], on = .(competition, md), paste0("lvl_", nm) := i.lvl]
  }

  # 7. Training frame (strictly matching 03_score_stat_glm_v1.R v1b)
  base_tr <- d[
    season %in% train_seasons &
      prior_apps_season >= 1L &
      !is.na(m5) &
      !is.na(n_pm) &
      !is.na(allow_totalScoringAtt_opp) &
      !is.na(lvl_shots)
  ]
  if (nrow(base_tr) == 0L) {
    stop("Training frame has 0 rows after filtering", call. = FALSE)
  }
  stopifnot(max(base_tr$md) < as_of)

  # 8. Target player-fixture prediction frame
  pred_base <- merge(
    active_roster,
    next_fix,
    by = "team_id",
    allow.cartesian = FALSE
  )
  # Attach each player's latest causal weekly skill (snapshot_date <= as_of)
  if (nrow(skw) > 0L) {
    skw_latest <- skw[order(player_id, -snapshot_date), .SD[1L], by = player_id]
    pred_base <- merge(pred_base, skw_latest[, !"snapshot_date"], by = "player_id", all.x = TRUE)
  } else {
    for (k in unname(SKILL_COLS)) pred_base[, (k) := NA_real_]
  }

  # Attach previous-season position & league fallback rates for target_season
  pmt_target <- pmt[season_next == target_season, !"season"]
  pmt_lg_target <- pmt_lg[season_next == target_season, !"season"]
  pred_base <- merge(pred_base, pmt_target[, !"season_next"],
                     by = c("competition", "pos"), all.x = TRUE)
  pred_base <- merge(pred_base, pmt_lg_target[, !"season_next"],
                     by = "competition", all.x = TRUE)

  # Global fallback (only if a league itself was absent from the prior season)
  global_rates <- d[, lapply(.SD, function(x) sum(x) / sum(minsPlayed) * 90), .SDcols = unname(STAT_COLS)]
  for (nm in names(STAT_COLS)) {
    s <- STAT_COLS[[nm]]
    k <- SKILL_COLS[[nm]]
    r <- pred_base[[k]]
    miss1 <- is.na(r)
    r[miss1] <- pred_base[[paste0("pm_", s)]][miss1]
    miss2 <- is.na(r)
    r[miss2] <- pred_base[[paste0("pmlg_", s)]][miss2]
    miss3 <- is.na(r)
    if (any(miss3)) r[miss3] <- global_rates[[s]]
    set(pred_base, j = paste0("r2_", nm), value = r)
  }
  skill_fallback_pct <- 100 * mean(is.na(pred_base[[SKILL_COLS[["shots"]]]]))

  # Attach post-last-match opp_allowed and league_level
  pred_base <- merge(pred_base, oa_post, by = c("competition", "opponent_id"), all.x = TRUE)
  for (s in unname(STAT_COLS)) {
    col <- paste0("allow_", s, "_opp")
    # Newly promoted opponent with 0 prior league matches gets neutral 0 log-ratio
    set(pred_base, which(is.na(pred_base[[col]])), col, 0)
  }
  pred_base <- merge(pred_base, lvl_fut,
                     by.x = c("competition", "match_date"),
                     by.y = c("competition", "md"), all.x = TRUE)
  for (nm in names(STAT_COLS)) {
    col <- paste0("lvl_", nm)
    set(pred_base, which(is.na(pred_base[[col]])), col, 0)
  }

  # 9. Fit frozen v1b Poisson GLM + NB moments per stat and predict next game
  out_list <- vector("list", length(STAT_COLS))
  coef_list <- vector("list", length(STAT_COLS))
  size_vec <- numeric(length(STAT_COLS))
  names(size_vec) <- names(STAT_COLS)

  for (idx in seq_along(STAT_COLS)) {
    nm <- names(STAT_COLS)[idx]
    s <- STAT_COLS[[nm]]

    X_tr <- data.table(
      y = base_tr[[s]],
      off = log(pmax(base_tr[[paste0("r2_", nm)]] * base_tr$m5 / 90, 0.01)),
      league_level = base_tr[[paste0("lvl_", nm)]],
      opp_allowed = base_tr[[paste0("allow_", s, "_opp")]],
      home = base_tr$home
    )
    fit <- glm(
      reformulate(c(V1B_TERMS, "offset(off)"), response = "y", intercept = TRUE),
      family = poisson(),
      data = X_tr
    )
    mu_tr <- as.numeric(fitted(fit))
    sz <- nb_size_moments(X_tr$y, mu_tr)
    size_vec[[nm]] <- sz

    coef_list[[idx]] <- data.table(
      stat = nm,
      term = names(coef(fit)),
      est = as.numeric(coef(fit)),
      se = as.numeric(sqrt(diag(vcov(fit))))
    )

    E_pred <- data.table(
      off = log(pmax(pred_base[[paste0("r2_", nm)]] * pred_base$pred_minutes / 90, 0.01)),
      league_level = pred_base[[paste0("lvl_", nm)]],
      opp_allowed = pred_base[[paste0("allow_", s, "_opp")]],
      home = pred_base$home
    )
    mu_pred <- pmax(as.numeric(predict(fit, newdata = E_pred, type = "response")), 1e-6)

    out_list[[idx]] <- data.table(
      player_id = as.character(pred_base$player_id),
      player_name = as.character(pred_base$player_name),
      team_id = as.character(pred_base$team_id),
      team_name = as.character(pred_base$team_name),
      opponent_id = as.character(pred_base$opponent_id),
      opponent_name = as.character(pred_base$opponent_name),
      match_id = as.character(pred_base$match_id),
      match_date = as.Date(pred_base$match_date),
      league = as.character(pred_base$competition),
      is_home = pred_base$home == 1L,
      pred_minutes = as.numeric(pred_base$pred_minutes),
      stat = nm,
      pred_mean = mu_pred,
      nb_size = rep(as.numeric(sz), nrow(pred_base)),
      p_1plus = prob_ge_k(1L, mu_pred, sz),
      p_2plus = prob_ge_k(2L, mu_pred, sz),
      p_3plus = prob_ge_k(3L, mu_pred, sz),
      as_of_date = rep(as_of, nrow(pred_base))
    )
  }

  forecasts <- rbindlist(out_list)
  setorder(forecasts, league, match_date, team_name, -pred_minutes, player_name, stat)

  validate_forecasts(forecasts, as_of = as_of, max_train_date = max_train_date)

  league_counts <- forecasts[, .(
    n_rows = .N,
    n_players = uniqueN(player_id),
    n_teams = uniqueN(team_id),
    n_fixtures = uniqueN(match_id),
    min_match_date = min(match_date),
    max_match_date = max(match_date)
  ), by = league][order(league)]

  list(
    forecasts = forecasts,
    diagnostics = list(
      as_of_date = as_of,
      target_season = target_season,
      max_train_date = max_train_date,
      max_skill_date = max_skill_date,
      min_forecast_date = min(forecasts$match_date),
      max_forecast_date = max(forecasts$match_date),
      n_train_rows = nrow(base_tr),
      n_forecast_rows = nrow(forecasts),
      n_players = uniqueN(forecasts$player_id),
      n_fixtures = uniqueN(forecasts$match_id),
      skill_fallback_pct = skill_fallback_pct,
      nb_sizes = size_vec,
      coefs = rbindlist(coef_list),
      league_counts = league_counts
    )
  )
}

# ---- Strict validation checks ----
validate_forecasts <- function(fc, as_of, max_train_date) {
  as_of <- as.Date(as_of)
  if (!identical(names(fc), FORECAST_SCHEMA)) {
    stop(sprintf("Schema mismatch.\nExpected: %s\nActual:   %s",
                 paste(FORECAST_SCHEMA, collapse = ", "),
                 paste(names(fc), collapse = ", ")), call. = FALSE)
  }
  stopifnot(
    nrow(fc) > 0L,
    as.Date(max_train_date) < as_of,
    all(fc$match_date >= as_of),
    all(fc$as_of_date == as_of),
    all(fc$stat %in% names(STAT_COLS)),
    all(fc$league %in% TRAIN_LEAGUES),
    is.logical(fc$is_home)
  )
  # Zero NAs / NaNs across all 18 columns
  for (col in FORECAST_SCHEMA) {
    v <- fc[[col]]
    if (any(is.na(v))) {
      stop(sprintf("Column '%s' contains %d NA/NaN values", col, sum(is.na(v))), call. = FALSE)
    }
    if (is.numeric(v) && any(is.nan(v))) {
      stop(sprintf("Column '%s' contains NaN values", col), call. = FALSE)
    }
  }
  # Positive means / minutes / NB sizes
  stopifnot(
    all(fc$pred_minutes > 0),
    all(is.finite(fc$pred_minutes)),
    all(fc$pred_mean > 0),
    all(is.finite(fc$pred_mean)),
    all(fc$nb_size > 0)
  )
  # Probabilities in [0, 1] and monotone: p_1plus >= p_2plus >= p_3plus
  stopifnot(
    all(fc$p_1plus >= 0 & fc$p_1plus <= 1),
    all(fc$p_2plus >= 0 & fc$p_2plus <= 1),
    all(fc$p_3plus >= 0 & fc$p_3plus <= 1),
    all(fc$p_1plus >= fc$p_2plus),
    all(fc$p_2plus >= fc$p_3plus)
  )
  # Unique (player_id, match_id, stat) grain
  n_dup <- fc[, .N, by = .(player_id, match_id, stat)][N > 1L, .N]
  if (n_dup > 0L) {
    stop(sprintf("Found %d duplicate (player_id, match_id, stat) rows", n_dup), call. = FALSE)
  }
  invisible(TRUE)
}

# ---- Disk IO wrapper & CLI entrypoint ----
run_forecast_cli <- function(args = commandArgs(trailingOnly = TRUE)) {
  opts <- parse_cli_args(args)
  stopifnot(
    file.exists(opts$stats_path),
    file.exists(opts$skills_path),
    file.exists(opts$fixtures_path)
  )

  cat(sprintf("=== Next-Game Player Stat Forecasts (v1b frozen) ===\n"))
  cat(sprintf("as_of_date    : %s\n", opts$as_of))
  cat(sprintf("stats_path    : %s\n", opts$stats_path))
  cat(sprintf("skills_path   : %s\n", opts$skills_path))
  cat(sprintf("fixtures_path : %s\n", opts$fixtures_path))
  cat(sprintf("out_dir       : %s\n", opts$out_dir))

  ds <- open_dataset(opts$stats_path)
  stats_cols <- intersect(
    c("match_id", "match_date", "player_id", "player_name", "team_id", "team_name",
      "team_position", "competition", "season", "position", "minsPlayed", unname(STAT_COLS)),
    names(ds$schema)
  )
  # Push down date range in arrow; exact causal cutoff < as_of enforced inside forecast_next_game()
  as_of_str <- format(opts$as_of, "%Y-%m-%d")
  stats_dt <- ds |>
    filter(match_date >= MIN_HISTORY_DATE, substr(match_date, 1L, 10L) < as_of_str) |>
    select(all_of(stats_cols)) |>
    collect() |>
    as.data.table()

  skills_dt <- as.data.table(read_parquet(
    opts$skills_path,
    col_select = c("snapshot_date", "player_id", unname(SKILL_COLS))
  ))

  fixtures_dt <- as.data.table(read_parquet(
    opts$fixtures_path,
    col_select = c("match_id", "match_date", "match_status", "home_team", "away_team",
                   "home_team_id", "away_team_id", "competition", "season")
  ))

  res <- forecast_next_game(
    stats_dt = stats_dt,
    skills_dt = skills_dt,
    fixtures_dt = fixtures_dt,
    as_of = opts$as_of
  )
  fc <- res$forecasts
  diag <- res$diagnostics

  dir.create(opts$out_dir, showWarnings = FALSE, recursive = TRUE)
  stamp <- format(opts$as_of, "%Y-%m-%d")
  pq_path <- file.path(opts$out_dir, sprintf("player_stat_forecasts_%s.parquet", stamp))
  csv_path <- file.path(opts$out_dir, sprintf("player_stat_forecasts_%s.csv", stamp))

  write_parquet(fc, pq_path, compression = "snappy")
  fwrite(fc, csv_path)

  cat(sprintf("\nTraining rows      : %s (max_train_date = %s < as_of %s)\n",
              format(diag$n_train_rows, big.mark = ","), diag$max_train_date, diag$as_of_date))
  cat(sprintf("Max skill snapshot : %s (<= as_of %s); skill fallback = %.1f%%\n",
              diag$max_skill_date, diag$as_of_date, diag$skill_fallback_pct))
  cat(sprintf("Forecast rows      : %s (%s players, %d fixtures, %s to %s)\n",
              format(diag$n_forecast_rows, big.mark = ","),
              format(diag$n_players, big.mark = ","),
              diag$n_fixtures, diag$min_forecast_date, diag$max_forecast_date))
  cat(sprintf("Wrote SNAPPY parquet: %s (%s bytes)\n",
              pq_path, format(file.info(pq_path)$size, big.mark = ",")))
  cat(sprintf("Wrote CSV           : %s (%s bytes)\n",
              csv_path, format(file.info(csv_path)$size, big.mark = ",")))

  cat("\n=== Row Counts Across 8 Training Leagues ===\n")
  print(diag$league_counts, nrows = 20)

  cat("\n=== Fitted v1b Coefficients & NB Dispersion (size) ===\n")
  coef_wide <- dcast(diag$coefs, stat ~ term, value.var = "est")
  coef_wide[, nb_size := round(diag$nb_sizes[stat], 3)]
  for (cc in setdiff(names(coef_wide), c("stat", "nb_size"))) {
    coef_wide[, (cc) := round(get(cc), 4)]
  }
  print(coef_wide, nrows = 20)

  cat("\n=== Verification Summary ===\n")
  cat(sprintf("  NA/NaN count       : %d\n", sum(vapply(fc, function(x) sum(is.na(x)), integer(1)))))
  cat(sprintf("  Prob range         : [%.6f, %.6f]\n",
              min(fc$p_1plus, fc$p_2plus, fc$p_3plus),
              max(fc$p_1plus, fc$p_2plus, fc$p_3plus)))
  cat(sprintf("  Monotone violations: %d\n",
              sum(!(fc$p_1plus >= fc$p_2plus & fc$p_2plus >= fc$p_3plus))))
  cat(sprintf("  Causal cutoff      : max_train_date %s < as_of %s (PASS)\n",
              diag$max_train_date, diag$as_of_date))

  # Print one full EPL team's next-game forecast rows
  sample_team <- opts$sample_team
  if (!sample_team %in% fc[league == "EPL", unique(team_name)]) {
    sample_team <- fc[league == "EPL", sort(unique(team_name))[1L]]
  }
  sample_dt <- fc[league == "EPL" & team_name == sample_team]
  if (nrow(sample_dt) > 0L) {
    hdr <- sample_dt[1L]
    cat(sprintf("\n=== Sample EPL Team Next-Game Forecast: %s %s %s (%s, match_id=%s) ===\n",
                hdr$team_name, if (hdr$is_home) "vs" else "@", hdr$opponent_name,
                hdr$match_date, hdr$match_id))
    disp <- sample_dt[, .(
      player_name,
      pred_min = round(pred_minutes, 1),
      stat,
      mean = round(pred_mean, 3),
      size = round(nb_size, 2),
      p1 = round(p_1plus, 3),
      p2 = round(p_2plus, 3),
      p3 = round(p_3plus, 3)
    )]
    print(disp, nrows = 250)
  }

  invisible(res)
}

if (sys.nframe() == 0L) {
  run_forecast_cli()
}
