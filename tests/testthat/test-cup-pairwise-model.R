# Tests for the cup pairwise knockout lookup (R/cup_pairwise_model.R)
#
# Mirrors test-knockout-model.R's synthetic-fixture style: a tiny goals model
# whose output is a known, separable function of home_field and elo_diff, so
# the three header-comment claims (nearest-row state, unnegated home_field,
# unaveraged legs) are directly observable rather than assumed.

.cup_fixture <- function() {
  skip_if_not_installed("xgboost")

  # Rows: A vs B is the only real league-phase pairing needed to seed the
  # team pool. Z vs W is a Jul/Aug "qualifying round" sharing the same league
  # code -- must NOT appear in the team pool.
  #
  # Team A gets THREE rows at different dates/leagues so the "nearest to
  # as_of, any league" rule is distinguishable from "most recent played" and
  # from "this competition only":
  #   UCL league-phase (2025-09-10, elo=1500) -- 127 days from as_of
  #   ENG domestic      (2025-11-01, elo=1600) -- 75 days from as_of
  #   ENG domestic      (2026-01-12, elo=1650) -- 3 days from as_of (nearest)
  as_of <- as.Date("2026-01-15")
  rows <- data.frame(
    league     = c("UCL", "UCL", "UCL", "ENG", "ENG"),
    season     = c("2025-2026", "2025-2026", "2025-2026", "2025-2026", "2025-2026"),
    match_date = as.Date(c("2025-08-01", "2025-09-10", "2025-09-10", "2025-11-01", "2026-01-12")),
    home_team  = c("Z", "A", "C", "A", "A"),
    away_team  = c("W", "B", "D", "Opponent1", "Opponent2"),
    home_elo   = c(1400, 1500, 1520, 1600, 1650),
    away_elo   = c(1410, 1510, 1530, 1300, 1310),
    diff_elo   = c(-10, -10, -10, 300, 340),
    home_field = c(1, 1, 1, 1, 1),
    # Real match_month (= month(match_date)) -- the league-phase template row
    # (A vs B, Sept) carries 9. If build_cup_pairwise_lookup() ever stops
    # overriding this for the knockout prediction, that 9 leaks straight
    # through into every matchup's X row.
    match_month = c(8, 9, 9, 11, 1),
    stringsAsFactors = FALSE
  )
  feature_cols <- c("home_elo", "away_elo", "diff_elo", "home_field", "match_month")

  # Deterministic-enough goals model: home goals = 5 + 3*home_field + match_month
  # (elo_diff deliberately near-constant across training rows so XGBoost's
  # splits on home_field/match_month are the dominant, cleanly-recoverable
  # signal).
  set.seed(11)
  n <- 300L
  hf <- sample(c(-1, 0, 1), n, replace = TRUE)
  mm <- sample(1:12, n, replace = TRUE)
  ed <- stats::rnorm(n, 0, 5)
  X <- cbind(home_elo = 1500, away_elo = 1500, diff_elo = ed, home_field = hf, match_month = mm)
  y_home <- 5 + 3 * hf + mm + 0.01 * ed
  y_away <- 5 - 3 * hf - mm - 0.01 * ed

  fit_reg <- function(target) {
    xgboost::xgb.train(
      params = list(objective = "reg:squarederror", max_depth = 3L, eta = 0.3),
      data = xgboost::xgb.DMatrix(data = X, label = target),
      nrounds = 40L, verbose = 0L)
  }
  gm <- list(home = list(model = fit_reg(y_home)), away = list(model = fit_reg(y_away)))

  aug <- c(feature_cols, "pred_home_goals", "pred_away_goals", "pred_goal_diff", "pred_total_goals")
  hg <- stats::predict(gm$home$model, xgboost::xgb.DMatrix(X))
  ag <- stats::predict(gm$away$model, xgboost::xgb.DMatrix(X))
  Xa <- cbind(X, pred_home_goals = hg, pred_away_goals = ag,
              pred_goal_diff = hg - ag, pred_total_goals = hg + ag)[, aug]
  cls <- as.integer(hf > 0)  # crude but enough to fit a 2-class-ish softprob
  cls[seq(1, n, 41)] <- 2L
  om <- list(model = list(model = xgboost::xgb.train(
    params = list(objective = "multi:softprob", num_class = 3L, max_depth = 3L, eta = 0.3),
    data = xgboost::xgb.DMatrix(data = Xa, label = cls), nrounds = 40L, verbose = 0L)))

  goals_models   <- list(feature_cols = feature_cols, pooled = gm)
  outcome_result <- list(augmented_features = aug, pooled = om)

  list(match_dataset = rows, goals_models = goals_models, outcome_result = outcome_result, as_of = as_of)
}

test_that("qualifying-round rows (month < 9) are excluded from the team pool", {
  fx <- .cup_fixture()
  lk <- build_cup_pairwise_lookup(fx$match_dataset, fx$goals_models, fx$outcome_result,
                                   "UCL", "2025-2026", as_of = fx$as_of, verbose = FALSE)
  expect_setequal(unique(c(lk$probs$t1, lk$probs$t2)), c("A", "B", "C", "D"))
  expect_false(any(c("Z", "W") %in% c(lk$probs$t1, lk$probs$t2)))
})

test_that("January league-phase rows stay in the team pool (review R121)", {
  fx <- .cup_fixture()
  jan <- fx$match_dataset[2, ]
  jan$match_date <- as.Date("2026-01-10")
  jan$home_team <- "E"
  jan$away_team <- "F"
  jan$match_month <- 1
  ds <- rbind(fx$match_dataset, jan)
  lk <- build_cup_pairwise_lookup(ds, fx$goals_models, fx$outcome_result,
                                   "UCL", "2025-2026", as_of = fx$as_of, verbose = FALSE)
  expect_setequal(unique(c(lk$probs$t1, lk$probs$t2)), c("A", "B", "C", "D", "E", "F"))
})

test_that("match_month is overridden to the knockout period, not leaked from the league-phase template", {
  fx <- .cup_fixture()
  lk <- build_cup_pairwise_lookup(fx$match_dataset, fx$goals_models, fx$outcome_result,
                                   "UCL", "2025-2026", as_of = fx$as_of, verbose = FALSE)
  row <- lk$probs[(t1 == "A" & t2 == "B") | (t1 == "B" & t2 == "A")]
  # Training target: home = 5 + 3*home_field + match_month. With the correct
  # override (match_month=3) and home_field=1, A-hosts-B should read close to
  # 5+3+3=11. If match_month instead leaked from the league-phase template
  # row (Sept, month=9 -- the bug this guards against), it would read close
  # to 5+3+9=17. Loose tolerance: XGBoost on a small synthetic fixture, not
  # an exact linear fit.
  expect_lt(abs(row$leg1_home_goals - 11), 3)
  expect_gt(abs(row$leg1_home_goals - 17), 3)
})

test_that("team state is the row NEAREST as_of, any league -- not most-recent-played or cup-only", {
  fx <- .cup_fixture()
  lk <- build_cup_pairwise_lookup(fx$match_dataset, fx$goals_models, fx$outcome_result,
                                   "UCL", "2025-2026", as_of = fx$as_of, verbose = FALSE)
  # The Jan-12 ENG row (3 days from as_of) must win over the Sept UCL
  # participation row (127 days) and the Nov ENG row (75 days).
  expect_identical(lk$team_as_of[["A"]], as.Date("2026-01-12"))
})

test_that("home_field is +1 for whichever team hosts EACH leg -- never negated", {
  fx <- .cup_fixture()
  lk <- build_cup_pairwise_lookup(fx$match_dataset, fx$goals_models, fx$outcome_result,
                                   "UCL", "2025-2026", as_of = fx$as_of, verbose = FALSE)
  row <- lk$probs[(t1 == "A" & t2 == "B") | (t1 == "B" & t2 == "A")]
  expect_equal(nrow(row), 1L)
  # Training target was home = 5 + 3*home_field: home_field=+1 -> ~8,
  # home_field=-1 -> ~2. If leg2 incorrectly negated home_field (the WC
  # host-NATION convention this function deliberately does NOT use), leg2's
  # home-team goals would read near 2 instead of near 8.
  expect_gt(row$leg1_home_goals, 6)
  expect_gt(row$leg2_home_goals, 6)
})

test_that("the two legs are genuinely different predictions, not one averaged into both", {
  fx <- .cup_fixture()
  lk <- build_cup_pairwise_lookup(fx$match_dataset, fx$goals_models, fx$outcome_result,
                                   "UCL", "2025-2026", as_of = fx$as_of, verbose = FALSE)
  row <- lk$probs[(t1 == "A" & t2 == "B") | (t1 == "B" & t2 == "A")]
  # A and B have different elo state, so their two legs' scorelines must
  # differ from each other (leg1 = t1 home, leg2 = t2 home) -- averaging them
  # into one symmetrised number (WC's convention, wrong for a two-legged tie)
  # would make leg1_home_goals == leg2_away_goals exactly, which this is NOT
  # testing for; it's testing that leg1 and leg2 are each their own real
  # prediction rather than trivially mirrored copies.
  expect_false(isTRUE(all.equal(
    c(row$leg1_home_goals, row$leg1_away_goals),
    c(row$leg2_away_goals, row$leg2_home_goals))))
})

test_that("build_cup_pairwise_lookup rejects a non-UEFA-cup league", {
  fx <- .cup_fixture()
  expect_error(
    build_cup_pairwise_lookup(fx$match_dataset, fx$goals_models, fx$outcome_result,
                               "ENG", "2025-2026", as_of = fx$as_of, verbose = FALSE),
    "UCL/UEL/UECL")
})

test_that("build_cup_pairwise_lookup aborts on zero league-phase rows", {
  fx <- .cup_fixture()
  expect_error(
    build_cup_pairwise_lookup(fx$match_dataset, fx$goals_models, fx$outcome_result,
                               "UEL", "2025-2026", as_of = fx$as_of, verbose = FALSE),
    "no league-phase rows")
})

test_that("build_cup_pairwise_lookup resolves creative *_diff features (next_cup4_diff etc.)", {
  fx <- .cup_fixture()
  creative_bases <- c("next_cup4", "rest_days", "short_rest", "m14",
                      "fin_luck", "gk_luck", "promoted", "stakes",
                      "dead", "rel_fight")
  md <- fx$match_dataset
  for (b in creative_bases) {
    md[[paste0("home_", b)]] <- 0.2
    md[[paste0("away_", b)]] <- 0.1
    md[[paste0(b, "_diff")]] <- 0.1
  }
  extra_cols <- c(paste0("home_", creative_bases),
                  paste0("away_", creative_bases),
                  paste0(creative_bases, "_diff"))
  fcols <- c(fx$goals_models$feature_cols, extra_cols)
  tr <- md[seq_len(nrow(md)), ]
  X_tr <- as.matrix(tr[, fcols, drop = FALSE])
  m_h <- xgboost::xgb.train(
    list(objective = "count:poisson", max_depth = 2, eta = 0.3, verbosity = 0),
    xgboost::xgb.DMatrix(X_tr, label = pmax(0.5, 5 + 3 * tr$home_field)),
    nrounds = 10, verbose = 0)
  m_a <- xgboost::xgb.train(
    list(objective = "count:poisson", max_depth = 2, eta = 0.3, verbosity = 0),
    xgboost::xgb.DMatrix(X_tr, label = rep(1.2, nrow(tr))),
    nrounds = 10, verbose = 0)
  aug_cols <- c(fcols, "pred_home_goals", "pred_away_goals", "pred_goal_diff", "pred_total_goals")
  X_aug <- cbind(X_tr, pred_home_goals = 2, pred_away_goals = 1, pred_goal_diff = 1, pred_total_goals = 3)
  m_o <- xgboost::xgb.train(
    list(objective = "multi:softprob", num_class = 3, max_depth = 2, eta = 0.3, verbosity = 0),
    xgboost::xgb.DMatrix(X_aug, label = rep(0:2, length.out = nrow(tr))),
    nrounds = 10, verbose = 0)
  gm <- list(feature_cols = fcols, pooled = list(home = list(model = m_h), away = list(model = m_a)))
  om <- list(augmented_features = aug_cols, pooled = list(model = list(model = m_o)))

  lk <- build_cup_pairwise_lookup(md, gm, om, "UCL", "2025-2026", as_of = fx$as_of, verbose = FALSE)
  expect_equal(nrow(lk$probs), choose(lk$n_teams, 2))
  expect_true(all(is.finite(c(lk$probs$leg1_pH, lk$probs$leg1_pD, lk$probs$leg1_pA))))
})
