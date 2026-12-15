# ==============================================================================
# candidate.R (EDITABLE during overnight autoresearch)
#
# Contract:
#   fit_candidate(train_df) -> returns an arbitrary fitted model object.
#     - train_df contains ONLY strictly pre-holdout Euro-10 seasons
#       (2021-22 through 2024-25, season_end_year <= 2025).
#     - ZERO market/odds columns are present (Principle 0: market-free).
#     - Available targets: result ("H", "D", "A"), actual_gd (home_goals - away_goals),
#       over25, btts.
#     - Available features: champion v7 T-60m Confirmed-XI baseline probs
#       (x_b60_H/D/A), T-24h Predicted-XI probs (x_b24_H/D/A), O/U 2.5 & BTTS
#       probs (o25_b60, btts_b60), strictly as-of R005/R017 team/player ratings
#       (EPR, PSR, OSR, DSR, SPM, Panna, GK, skill composites, open-play xG,
#       high-line offsides, U23 counts, promoted flags, finishing/GK luck,
#       schedule congestion, midweek Euro cup fatigue, and league-table stakes).
#
#   predict_candidate(model, test_x) -> returns data.table with columns:
#     match_id, pH, pD, pA (strictly in (0,1), summing to 1.0), pred_gd (numeric).
#     - test_x has ALL outcome and odds columns stripped.
#     - MUST be strictly row-independent (no transductive test-set peeking;
#       eval_oos.R verifies slice invariance to 1e-8).
#
# Baseline v0: Frozen v7 Regularised Mirrored XGBoost T-60m Confirmed-XI
# probabilities (identity passthrough of x_b60_H/D/A), with expected goal
# difference mapped linearly from (x_b60_H - x_b60_A) fitted strictly on train_df.
# ==============================================================================

fit_candidate <- function(train_df) {
  d_prob <- as.numeric(train_df$x_b60_H) - as.numeric(train_df$x_b60_A)
  gd_fit <- stats::lm(actual_gd ~ d_prob, data = data.frame(actual_gd = train_df$actual_gd, d_prob = d_prob))
  coefs <- stats::coef(gd_fit)
  list(
    name      = "baseline_v0_panna_v7_t60m",
    gd_int    = unname(coefs[1]),
    gd_slope  = unname(coefs[2])
  )
}

predict_candidate <- function(model, test_x) {
  clip_p <- function(p) pmin(1 - 1e-6, pmax(1e-6, as.numeric(p)))
  pH <- clip_p(test_x$x_b60_H)
  pD <- clip_p(test_x$x_b60_D)
  pA <- clip_p(test_x$x_b60_A)
  s  <- pH + pD + pA
  pH <- pH / s; pD <- pD / s; pA <- pA / s
  pred_gd <- model$gd_int + model$gd_slope * (pH - pA)
  data.table::data.table(
    match_id = as.character(test_x$match_id),
    pH       = pH,
    pD       = pD,
    pA       = pA,
    pred_gd  = as.numeric(pred_gd)
  )
}
