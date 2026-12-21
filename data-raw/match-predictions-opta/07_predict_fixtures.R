# 07_predict_fixtures.R
# Predict upcoming match outcomes using fitted models
#
# Loads upcoming fixtures, applies all feature engineering, and runs
# both goals and outcome models to produce predictions.

# 1. Setup ----

library(dplyr)
devtools::load_all()

# 2. Configuration ----

if (!exists("cache_dir")) cache_dir <- file.path("data-raw", "cache-predictions-opta")
output_path <- file.path(cache_dir, "07_predictions.rds")

# 3. Load Models and Data ----

message("\n=== Predicting Fixtures ===\n")

match_dataset <- readRDS(file.path(cache_dir, "04_match_dataset.rds"))
goals_models <- readRDS(file.path(cache_dir, "05_goals_model.rds"))
outcome_result <- readRDS(file.path(cache_dir, "06_outcome_model.rds"))

feature_cols <- goals_models$feature_cols
augmented_features <- outcome_result$augmented_features

# 4. Select matches to predict ----
# Predict ALL matches (played + fixtures) so the blog can show historical
# predictions on Results view alongside upcoming fixtures.
#
# ALL four splits, "val" included. It was omitted here until 2026-08-21, and
# because 04_build_match_dataset.R assigns "val" to a WHOLE season
# (`played$split[played$season_end_year == val_sey] <- "val"`, not a row
# sample), that silently dropped one entire season from every published
# predictions file -- a different season each year as the dataset rolls
# forward. Nothing failed; the row count stayed plausible.
#
# Predicting on val is not a leak: model quality is measured in
# 08_evaluate_model.R on its own splits. Step 07 exists to publish a prediction
# for every match, which is why "train" and "test" were already included.
PREDICT_SPLITS <- c("fixture", "test", "val", "train")
fixtures <- as.data.frame(match_dataset[match_dataset$split %in% PREDICT_SPLITS, ])
# T-24h Pre-Lineup Parity: backfill missing XI strength features on unplayed
# fixtures from each team's strictly causal Lag-1 played XI (confirmed T-60m
# lineups are never overwritten).
fixtures <- fill_predicted_xi_for_fixtures(fixtures, fixtures_only = TRUE)
n_pred_xi <- sum(isTRUE(fixtures$pred_xi_filled) | (!is.na(fixtures$pred_xi_filled) & fixtures$pred_xi_filled))
if (n_pred_xi > 0L) {
  message(sprintf("  T-24h Lag-1 Predicted-XI backfilled on %d pre-lineup fixture(s)", n_pred_xi))
}
n_upcoming <- sum(match_dataset$split == "fixture")
n_played <- nrow(fixtures) - n_upcoming
message(sprintf("  %d matches to predict (%d played + %d upcoming)", nrow(fixtures), n_played, n_upcoming))

# Guard: every season with played matches must survive into the prediction set.
# The bug above was invisible precisely because a missing season leaves a row
# count that still looks reasonable -- so assert on seasons, not on rows.
if ("season_end_year" %in% names(match_dataset)) {
  seasons_in  <- sort(unique(match_dataset$season_end_year[match_dataset$split != "fixture"]))
  seasons_out <- sort(unique(fixtures$season_end_year[fixtures$split != "fixture"]))
  missing_seasons <- setdiff(seasons_in, seasons_out)
  if (length(missing_seasons) > 0) {
    stop(sprintf(
      paste0("Prediction set is missing %d played season(s) present in the match dataset: %s.
",
             "  Splits selected: %s
",
             "  Splits in dataset: %s
",
             "  A split is being excluded -- see PREDICT_SPLITS above."),
      length(missing_seasons), paste(missing_seasons, collapse = ", "),
      paste(PREDICT_SPLITS, collapse = "/"),
      paste(sort(unique(match_dataset$split)), collapse = "/")), call. = FALSE)
  }
  message(sprintf("  Season coverage OK: %d played season(s), none dropped by the split filter",
                  length(seasons_in)))
}

if (nrow(fixtures) == 0) {
  message("  No upcoming fixtures found - skipping predictions.")
  saveRDS(data.frame(), output_path)
} else {

  # 5. Prepare Feature Matrix ----

  X_fix <- as.matrix(fixtures[, feature_cols, drop = FALSE])

  # --- issue #85 detection guard (no-silent-imputation rule) ----------------
  # Step 04 deliberately PRESERVES NAs in team-strength features (Elo, team
  # rating aggregates, their diffs) so a failed strength join stays visible.
  # The zero-fill below is required for train/serve PARITY — the models were
  # trained on zero-filled matrices, so removing the fill would create a
  # train/serve skew. But a blanket fill silently turns a fixture whose
  # strength features fully failed to join into an all-zero row with a
  # confident-looking prediction and no warning.
  #
  # Guard: BEFORE filling, measure per-fixture the fraction of NA cells over
  # the STRENGTH-feature subset of feature_cols (identified the SAME WAY step
  # 04 does in its `skip_zero_fill` block — team-aggregate ratings + Elo +
  # their diffs; we exclude rolling-form cols, which step 04 already imputes,
  # and the home/away_goals/xg outcome cols, which are legitimately NA for
  # unplayed fixtures). Loudly warn on any fixture above the threshold and
  # SOFT-flag it (degraded_features) so downstream steps can grey it out —
  # publish + flag, not a hard drop. The zero-fill itself is kept intact.
  strength_feature_cols <- unique(c(
    grep("^(home|away)_elo$|^elo_diff$", feature_cols, value = TRUE),
    grep("^(home|away)_(sum|avg|max|min|gk|stdev)_", feature_cols, value = TRUE),
    grep("^(home|away)_sk_", feature_cols, value = TRUE),
    grep("_diff$", feature_cols, value = TRUE)
  ))
  DEGRADED_NA_THRESHOLD <- 0.25
  if (length(strength_feature_cols) > 0) {
    Xs <- X_fix[, strength_feature_cols, drop = FALSE]
    strength_na_frac <- rowMeans(is.na(Xs))
  } else {
    strength_na_frac <- rep(0, nrow(X_fix))
  }
  degraded_features <- strength_na_frac > DEGRADED_NA_THRESHOLD
  if (any(degraded_features)) {
    deg_idx <- which(degraded_features)
    warning(sprintf(
      "issue #85: %d fixture(s) have >%.0f%% of strength features missing (failed join). Predictions are published but flagged degraded:\n%s",
      length(deg_idx), 100 * DEGRADED_NA_THRESHOLD,
      paste(sprintf("  %s: %s vs %s (%.0f%% strength NA)",
                    fixtures$match_id[deg_idx],
                    fixtures$home_team[deg_idx], fixtures$away_team[deg_idx],
                    100 * strength_na_frac[deg_idx]),
            collapse = "\n")
    ), call. = FALSE)
  } else {
    message(sprintf("  Strength-feature join OK: 0 fixtures above the %.0f%% NA degraded threshold (issue #85 guard)",
                    100 * DEGRADED_NA_THRESHOLD))
  }
  # --- end issue #85 guard --------------------------------------------------

  # Preserve raw NA matrix for native-NA v7 outcome models (exact train/serve parity);
  # goals models still receive zero-filled matrices matching step 05.
  outcome_native_na <- isTRUE(outcome_result$native_na)
  X_fix_raw <- X_fix
  X_fix[is.na(X_fix)] <- 0

  # Helper: run a segment's goals + outcome models on a feature matrix.
  predict_block <- function(X_goals, X_out_base, gm_seg, om_seg) {
    X_goals[is.na(X_goals)] <- 0
    d <- xgboost::xgb.DMatrix(data = X_goals)
    hg <- stats::predict(gm_seg$home$model, d)
    ag <- stats::predict(gm_seg$away$model, d)
    gf <- cbind(pred_home_goals = hg, pred_away_goals = ag,
                pred_goal_diff = hg - ag, pred_total_goals = hg + ag)
    Xo <- cbind(if (outcome_native_na) X_out_base else X_goals, gf)
    # Structurally empty: augmented_features is feature_cols + the four goal
    # columns (06_fit_outcome_model.R:39) and Xo carries exactly those. A gap
    # means steps 05 and 06 were fitted from different feature_cols vintages.
    # Zero-filling hid that -- predictions stayed plausible while N features
    # silently read as 0. Same guard as R/knockout_model.R:.ko_predict().
    miss <- setdiff(augmented_features, colnames(Xo))
    if (length(miss) > 0) {
      stop(sprintf(
        paste0("Goals and outcome models disagree on the feature set: %d of %d ",
               "outcome-model features absent from the goals-model matrix (%s%s). ",
               "Refit steps 05 and 06 from the same match dataset."),
        length(miss), length(augmented_features),
        paste(utils::head(miss, 10), collapse = ", "),
        if (length(miss) > 10) ", ..." else ""))
    }
    Xo <- Xo[, augmented_features, drop = FALSE]
    pr <- softprob_matrix(
      stats::predict(om_seg$model$model, xgboost::xgb.DMatrix(data = Xo)),
      nrow(Xo)
    )
    list(home_goals = hg, away_goals = ag,
         pH = pr[, 1], pD = pr[, 2], pA = pr[, 3])
  }

  # 6+7. Predict Goals + Outcomes (routed + blended, orientation-symmetrized) ----
  # Routing: domestic fixtures use the pooled (all-data) model; international
  # fixtures use a blend of the pooled model and the international specialist
  # (MATCH_INTL_BLEND_WEIGHT on the specialist). Every fixture is then predicted
  # in BOTH orientations and averaged — the models are trained on mirrored data
  # so they are ~symmetric, and averaging makes the output exactly invariant to
  # which team is arbitrarily listed as home (home advantage is carried by the
  # mirror-negated `home_field`).

  fixtures_mir <- mirror_match_rows(fixtures)
  X_mir_raw <- as.matrix(fixtures_mir[, feature_cols, drop = FALSE])
  X_mir <- X_mir_raw
  X_mir[is.na(X_mir)] <- 0

  w_intl <- MATCH_INTL_BLEND_WEIGHT
  blend_preds <- function(p, i) list(
    home_goals = (1 - w_intl) * p$home_goals + w_intl * i$home_goals,
    away_goals = (1 - w_intl) * p$away_goals + w_intl * i$away_goals,
    pH = (1 - w_intl) * p$pH + w_intl * i$pH,
    pD = (1 - w_intl) * p$pD + w_intl * i$pD,
    pA = (1 - w_intl) * p$pA + w_intl * i$pA)
  predict_routed <- function(X_g, X_raw, is_intl) {
    pooled <- predict_block(X_g, X_raw, goals_models$pooled, outcome_result$pooled)
    if (!is_intl) return(pooled)
    intl <- predict_block(X_g, X_raw, goals_models$international, outcome_result$international)
    blend_preds(pooled, intl)
  }

  is_intl <- match_is_international(fixtures$league)
  pred_home_goals <- numeric(nrow(fixtures))
  pred_away_goals <- numeric(nrow(fixtures))
  probs <- matrix(0, nrow = nrow(fixtures), ncol = 3)

  for (grp in c(FALSE, TRUE)) {
    idx <- which(is_intl == grp)
    if (length(idx) == 0) next
    message(sprintf("  Predicting %d %s fixtures (both orientations, averaged)...",
                    length(idx),
                    if (grp) "international (pooled+specialist blend)" else "domestic (pooled)"))
    orig <- predict_routed(X_fix[idx, , drop = FALSE], X_fix_raw[idx, , drop = FALSE], grp)
    mir  <- predict_routed(X_mir[idx, , drop = FALSE], X_mir_raw[idx, , drop = FALSE], grp)
    # In the mirrored orientation the original home team is the away team.
    # H/A swap under mirroring and get averaged; draw doesn't swap, so the
    # orig draw probability IS the symmetrised value (averaging it with
    # itself is a no-op). Code-review item 17.
    pred_home_goals[idx] <- (orig$home_goals + mir$away_goals) / 2
    pred_away_goals[idx] <- (orig$away_goals + mir$home_goals) / 2
    probs[idx, 1] <- (orig$pH + mir$pA) / 2
    probs[idx, 2] <- (orig$pD + mir$pD) / 2  # == orig$pD; left averaged for symmetry-of-form
    probs[idx, 3] <- (orig$pA + mir$pH) / 2
  }

  # Optional orthogonal 2x H/A mirrored sparse Elastic-Net head (domestic matches)
  # Backward-compatible: skips cleanly if older 06_outcome_model.rds lacks it or
  # if glmnet is unavailable.
  enet_head <- outcome_result$pooled$mirrored_enet_head
  if (!is.null(enet_head) && requireNamespace("glmnet", quietly = TRUE)) {
    dom_idx <- which(!is_intl)
    if (length(dom_idx) > 0L) {
      enet_p <- tryCatch(
        predict_mirrored_enet_head(
          enet_head,
          fixtures[dom_idx, , drop = FALSE],
          probs[dom_idx, 1], probs[dom_idx, 2], probs[dom_idx, 3]
        ),
        error = function(e) {
          warning("Mirrored Elastic-Net head skipped (graceful fallback to XGBoost): ",
                  conditionMessage(e), call. = FALSE)
          NULL
        }
      )
      if (!is.null(enet_p)) {
        probs[dom_idx, 1] <- enet_p$prob_H
        probs[dom_idx, 2] <- enet_p$prob_D
        probs[dom_idx, 3] <- enet_p$prob_A
        message(sprintf(
          "  Applied mirrored Elastic-Net head (alpha=%.2f, lambda=%.4f, w=%.3f) to %d domestic match(es)",
          enet_head$best_alpha, enet_head$best_lam, enet_head$best_w, length(dom_idx)
        ))
      }
    }
  }

  # Optional Mirrored 3-Seed CatBoost Oblivious-Tree head (live upcoming / >=2027 domestic matches)
  # Trained strictly through 2025-26; verified OOS on 2025-26 Euro-10 (n=3,457: 0.988187 LL,
  # -0.000834 vs v7 p=0.0080, -0.000578 vs exp13 p=0.0280). Applied only to upcoming fixtures
  # or 2026-27+ matches so historical <=2026 OOS splits stay untouched. Gracefully skipped if
  # weights, Python, or catboost are unavailable.
  cb_dir <- Sys.getenv("PANNA_CB_MODEL_DIR", "C:/dev/_model-backups/gpu_2026")
  cb_script <- file.path("scripts", "score_mirrored_catboost.py")
  if (!identical(Sys.getenv("PANNA_USE_CB_HEAD", "1"), "0") &&
      file.exists(cb_script) &&
      file.exists(file.path(cb_dir, "panna_mirrored_cb_meta.json")) &&
      nzchar(Sys.which("python"))) {
    live_dom_idx <- which(!is_intl & (fixtures$split == "fixture" |
                          (!is.na(fixtures$season_end_year) & fixtures$season_end_year >= 2027L)))
    if (length(live_dom_idx) > 0L) {
      tryCatch({
        cb_in_df <- fixtures[live_dom_idx, , drop = FALSE]
        cb_in_df$base_H <- probs[live_dom_idx, 1]
        cb_in_df$base_D <- probs[live_dom_idx, 2]
        cb_in_df$base_A <- probs[live_dom_idx, 3]
        f_in <- tempfile(fileext = ".csv")
        f_out <- tempfile(fileext = ".csv")
        on.exit(unlink(c(f_in, f_out)), add = TRUE)
        data.table::fwrite(cb_in_df, f_in)
        rc <- system2("python", c(cb_script, "--in-csv", f_in, "--out-csv", f_out, "--model-dir", cb_dir),
                      stdout = FALSE, stderr = FALSE)
        if (identical(rc, 0L) && file.exists(f_out)) {
          cb_res <- data.table::fread(f_out)
          if (nrow(cb_res) == length(live_dom_idx) &&
              all(is.finite(cb_res$cb_H)) && all(is.finite(cb_res$cb_D)) && all(is.finite(cb_res$cb_A))) {
            clip_cb <- function(p) pmin(1 - 1e-6, pmax(1e-6, as.numeric(p)))
            w_cb <- 0.25
            zH <- (1 - w_cb) * log(clip_cb(probs[live_dom_idx, 1])) + w_cb * log(clip_cb(cb_res$cb_H))
            zD <- (1 - w_cb) * log(clip_cb(probs[live_dom_idx, 2])) + w_cb * log(clip_cb(cb_res$cb_D))
            zA <- (1 - w_cb) * log(clip_cb(probs[live_dom_idx, 3])) + w_cb * log(clip_cb(cb_res$cb_A))
            zm <- pmax(zH, zD, zA)
            eH <- exp(zH - zm); eD <- exp(zD - zm); eA <- exp(zA - zm); es <- eH + eD + eA
            probs[live_dom_idx, 1] <- eH / es
            probs[live_dom_idx, 2] <- eD / es
            probs[live_dom_idx, 3] <- eA / es
            message(sprintf(
              "  Applied Mirrored 3-Seed CatBoost head (w=%.2f) to %d live/2026-27+ domestic match(es)",
              w_cb, length(live_dom_idx)
            ))
          }
        }
      }, error = function(e) {
        message("  Mirrored CatBoost head skipped (graceful fallback): ", conditionMessage(e))
      })
    }
  }

  # Optional antisymmetric 3-way late-season motivation calibration (domestic matches)
  mot_cal <- outcome_result$pooled$motivation_calibrator
  if (!is.null(mot_cal) &&
      all(c("stakes_diff", "dead_diff", "rel_fight_diff") %in% names(fixtures))) {
    dom_idx <- which(!is_intl)
    if (length(dom_idx) > 0L) {
      cal_p <- apply_motivation_calibrator(
        mot_cal, probs[dom_idx, 1], probs[dom_idx, 2], probs[dom_idx, 3],
        fixtures$stakes_diff[dom_idx], fixtures$dead_diff[dom_idx], fixtures$rel_fight_diff[dom_idx]
      )
      probs[dom_idx, 1] <- cal_p$prob_H
      probs[dom_idx, 2] <- cal_p$prob_D
      probs[dom_idx, 3] <- cal_p$prob_A
      message(sprintf("  Applied late-season motivation calibrator to %d domestic match(es)", length(dom_idx)))
    }
  }

  # 7b. Per-League Asymmetric Ridge-DC Expected Goals Blend on Domestic Fixtures ----
  # Fits each domestic league strictly on its own played matches (prevents promoted
  # clubs from carrying 2nd-tier Championship/etc. att/def directly into top flights
  # without a tier offset) with xg_weight = 0.80, lambda_att = 2.5, lambda_def = 5.0.
  # Verified across 6 EPL seasons (2021-22..2026-27): improves both Goals Poisson
  # Deviance and Clean-Sheet LL in every split (21-25: -0.0050/-0.0023; 25-26:
  # -0.0047/-0.0012; 26-27: -0.0010/-0.0041) and cuts fplverse 1-GW & 6-GW error
  # on both 2025-26 OOS and 2026-27.
  fix_dom_idx <- which(fixtures$split == "fixture" & !is_intl)
  if (length(fix_dom_idx) > 0L) {
    tryCatch({
      played_dom <- match_dataset[
        match_dataset$match_status == "Played" &
          !is.na(match_dataset$home_goals) & !is.na(match_dataset$away_goals) &
          !match_is_international(match_dataset$league),
        , drop = FALSE
      ]
      w_rdc <- 0.75
      w_rdc_1x2_raw <- suppressWarnings(as.numeric(Sys.getenv("PANNA_1X2_RDC_WEIGHT", "0.15")))
      w_rdc_1x2 <- if (is.finite(w_rdc_1x2_raw) && w_rdc_1x2_raw >= 0 && w_rdc_1x2_raw <= 1) w_rdc_1x2_raw else 0.15
      n_blended <- 0L
      dom_leagues <- unique(as.character(fixtures$league[fix_dom_idx]))
      for (lg in dom_leagues) {
        lg_idx <- fix_dom_idx[as.character(fixtures$league[fix_dom_idx]) == lg]
        pl_lg <- played_dom[as.character(played_dom$league) == lg, , drop = FALSE]
        if (nrow(pl_lg) < 30L) next
        asof_rdc <- as.Date(min(fixtures$match_date[lg_idx], na.rm = TRUE)) - 1L
        active_lg_teams <- unique(c(as.character(fixtures$home_team[lg_idx]),
                                    as.character(fixtures$away_team[lg_idx])))
        pr_mu0 <- compute_player_rating_priors(
          played_dom, active_teams = active_lg_teams,
          as_of_date = asof_rdc, scale = 0.50
        )
        rdc_fit <- fit_ridge_poisson_strength(
          pl_lg, as_of_date = asof_rdc,
          xg_weight = 0.80, lambda_att = 2.5, lambda_def = 5.0,
          mu0_att = if (!is.null(pr_mu0)) pr_mu0$mu0_att else NULL,
          mu0_def = if (!is.null(pr_mu0)) pr_mu0$mu0_def else NULL
        )
        if (!is.data.frame(rdc_fit$teams) || nrow(rdc_fit$teams) == 0L) next
        tm <- rdc_fit$teams
        lg_int <- unname(rdc_fit$leagues[lg])
        if (!is.finite(lg_int)) lg_int <- rdc_fit$default_league_intercept
        ih <- match(as.character(fixtures$home_team[lg_idx]), tm$team)
        ia <- match(as.character(fixtures$away_team[lg_idx]), tm$team)
        # Promoted clubs with no top-flight matches yet fall back to causal player-rating prior (else 0)
        fb_a <- function(tms) {
          if (is.null(pr_mu0)) return(rep(0, length(tms)))
          v <- unname(pr_mu0$mu0_att[as.character(tms)]); ifelse(is.finite(v), v, 0)
        }
        fb_d <- function(tms) {
          if (is.null(pr_mu0)) return(rep(0, length(tms)))
          v <- unname(pr_mu0$mu0_def[as.character(tms)]); ifelse(is.finite(v), v, 0)
        }
        ah <- ifelse(is.na(ih), fb_a(fixtures$home_team[lg_idx]), tm$att[ih])
        dh <- ifelse(is.na(ih), fb_d(fixtures$home_team[lg_idx]), tm$def[ih])
        aa <- ifelse(is.na(ia), fb_a(fixtures$away_team[lg_idx]), tm$att[ia])
        da <- ifelse(is.na(ia), fb_d(fixtures$away_team[lg_idx]), tm$def[ia])
        vh <- ifelse(is.na(ih), 0.15, tm$att_var[ih]) + ifelse(is.na(ia), 0.15, tm$def_var[ia])
        va <- ifelse(is.na(ia), 0.15, tm$att_var[ia]) + ifelse(is.na(ih), 0.15, tm$def_var[ih])
        hf_ok <- if ("home_field" %in% names(fixtures)) {
          v <- as.numeric(fixtures$home_field[lg_idx]); ifelse(is.finite(v), v, 1.0)
        } else rep(1.0, length(lg_idx))
        dc_g <- dixon_coles_probs_gh(
          lg_int + 0.5 * rdc_fit$home_adv * hf_ok + ah - da,
          lg_int - 0.5 * rdc_fit$home_adv * hf_ok + aa - dh,
          var_h = vh, var_a = va
        )
        pred_home_goals[lg_idx] <- w_rdc * dc_g$exp_hg + (1 - w_rdc) * pred_home_goals[lg_idx]
        pred_away_goals[lg_idx] <- w_rdc * dc_g$exp_ag + (1 - w_rdc) * pred_away_goals[lg_idx]
        # Log-pool pure Ridge-DC 1X2 probabilities into outcome probs (verified on 10 Euro leagues
        # n = 5,137 w/ Pinnacle closing odds: Pin KL -0.0017 to -0.0021, t = -26.7, 10/10 leagues win,
        # ENG 1X2 LL -0.0024). Uses fast pure-DC path (var = 0, sigma_form = 0, rho_form = 0).
        if (w_rdc_1x2 > 0) {
          dc_p <- dixon_coles_probs_gh(
            lg_int + 0.5 * rdc_fit$home_adv * hf_ok + ah - da,
            lg_int - 0.5 * rdc_fit$home_adv * hf_ok + aa - dh,
            var_h = 0, var_a = 0
          )
          clip_p <- function(x) pmin(1 - 1e-6, pmax(1e-6, x))
          zH <- (1 - w_rdc_1x2) * log(clip_p(probs[lg_idx, 1])) + w_rdc_1x2 * log(clip_p(dc_p$prob_H))
          zD <- (1 - w_rdc_1x2) * log(clip_p(probs[lg_idx, 2])) + w_rdc_1x2 * log(clip_p(dc_p$prob_D))
          zA <- (1 - w_rdc_1x2) * log(clip_p(probs[lg_idx, 3])) + w_rdc_1x2 * log(clip_p(dc_p$prob_A))
          zm <- pmax(zH, zD, zA)
          eH <- exp(zH - zm); eD <- exp(zD - zm); eA <- exp(zA - zm); es <- eH + eD + eA
          probs[lg_idx, 1] <- eH / es
          probs[lg_idx, 2] <- eD / es
          probs[lg_idx, 3] <- eA / es
        }
        n_blended <- n_blended + length(lg_idx)
      }
      message(sprintf(
        "  Per-league Asymmetric Ridge-DC (xg=0.80, 2.5/5.0) blended %.0f/%.0f into expected goals and %.0f%% log-pool into 1X2 probs for %d/%d upcoming domestic fixture(s)",
        100 * w_rdc, 100 * (1 - w_rdc), 100 * w_rdc_1x2, n_blended, length(fix_dom_idx)
      ))
    }, error = function(e) {
      message("  WARNING: Per-league Asymmetric Ridge-DC goals blend skipped: ", conditionMessage(e))
    })
  }

  # 7c. Apr-May European Knockout Sandwich Rest-Rotation Adjustment (upcoming domestic fixtures)
  # Verified across 4 Euro-10 seasons (n = 302): teams ahead of an Apr (<=10d) or May (<=14d)
  # UCL/UEL/UECL KO tie win 51.3% vs model 57.7% (t = -2.43 actuals, t = -9.61 vs Pinnacle close).
  euro_ko_beta_raw <- suppressWarnings(as.numeric(Sys.getenv("PANNA_EURO_KO_BETA", "-0.15")))
  euro_ko_beta <- if (is.finite(euro_ko_beta_raw)) euro_ko_beta_raw else -0.15
  if (length(fix_dom_idx) > 0L && euro_ko_beta != 0) {
    tryCatch({
      eko <- apply_euro_ko_sandwich_cal(
        fixtures[fix_dom_idx, , drop = FALSE],
        match_dataset,
        probs[fix_dom_idx, 1], probs[fix_dom_idx, 2], probs[fix_dom_idx, 3],
        beta = euro_ko_beta
      )
      if (eko$n_adjusted > 0L) {
        probs[fix_dom_idx, 1] <- eko$prob_H
        probs[fix_dom_idx, 2] <- eko$prob_D
        probs[fix_dom_idx, 3] <- eko$prob_A
        message(sprintf(
          "  Applied Apr-May Euro-KO sandwich rest-rotation calibrator (beta=%.2f) to %d upcoming domestic fixture(s)",
          euro_ko_beta, eko$n_adjusted
        ))
      }
    }, error = function(e) {
      message("  WARNING: Apr-May Euro-KO sandwich calibrator skipped: ", conditionMessage(e))
    })
  }

  # 8. Build Prediction Table ----
  # Compute calibrated pure Dixon-Coles derivative probabilities (O/U 2.5, BTTS, Asian Handicap)
  deriv_dc <- dixon_coles_probs_gh(
    log(pmax(0.05, pred_home_goals)),
    log(pmax(0.05, pred_away_goals)),
    var_h = 0, var_a = 0
  )

  # Apply validated Euro-10 kickoff-hour weather O/U 2.5 calibration (wind -> Under,
  # rain & temp -> Over; p = 0.0195 MODEL BETTER on n = 3,917 untouched holdout).
  # Fetches live Open-Meteo hourly kickoff forecasts for upcoming fixtures within the
  # 16-day forecast horizon when weather columns are absent, and gracefully falls back
  # to unadjusted Dixon-Coles prob_over25 when weather is absent/NA or out of horizon.
  prob_over25_final <- deriv_dc$prob_over25
  tryCatch({
    wx_in <- fixtures
    wx_in$prob_over25 <- prob_over25_final
    has_wx_vals <- any(vapply(
      c("wind_kmh", "kickoff_wind_kmh", "wind_avg", "rain_mm", "temp_c"),
      function(cl) cl %in% names(wx_in) && any(is.finite(suppressWarnings(as.numeric(wx_in[[cl]])))),
      logical(1L)
    ))
    if (!has_wx_vals) {
      wx_in <- fetch_kickoff_weather_for_fixtures(wx_in)
      wx_meta <- attr(wx_in, "kickoff_weather_meta")
      if (!is.null(wx_meta)) {
        message(sprintf(
          "  Live Open-Meteo kickoff forecast: %d/%d in-horizon fixture(s) fetched (%d geocoded across %d unique stadium(s))",
          wx_meta$n_fetched, wx_meta$n_in_window, wx_meta$n_geocoded, wx_meta$n_locations
        ))
      }
    }
    wx_adj <- apply_kickoff_weather_ou25_df(wx_in, prob_col = "prob_over25")
    n_wx <- sum(wx_adj$weather_applied, na.rm = TRUE)
    if (n_wx > 0L) {
      prob_over25_final <- wx_adj$prob_over25
      shifts <- wx_adj$weather_logit_shift[wx_adj$weather_applied]
      n_roof <- sum(wx_adj$roof_closed[wx_adj$weather_applied], na.rm = TRUE)
      message(sprintf(
        "  Applied kickoff-weather O/U 2.5 calibration to %d/%d match(es) (logit shift: min=%.4f, median=%.4f, max=%.4f; %d retractable roof shielded)",
        n_wx, nrow(fixtures), min(shifts), stats::median(shifts), max(shifts), n_roof
      ))
    } else {
      message("  Kickoff-weather O/U 2.5 calibration: no weather columns/values present (graceful fallback to Dixon-Coles O/U 2.5)")
    }
  }, error = function(e) {
    message("  WARNING: Kickoff-weather O/U 2.5 calibration skipped (graceful fallback): ", conditionMessage(e))
  })

  predictions <- data.frame(
    match_id = fixtures$match_id,
    match_date = fixtures$match_date,
    league = fixtures$league,
    season = fixtures$season,
    home_team = fixtures$home_team,
    away_team = fixtures$away_team,
    pred_home_goals = round(pred_home_goals, 2),
    pred_away_goals = round(pred_away_goals, 2),
    prob_H = round(probs[, 1], 3),
    prob_D = round(probs[, 2], 3),
    prob_A = round(probs[, 3], 3),
    prob_over25 = round(prob_over25_final, 3),
    prob_btts = round(deriv_dc$prob_btts, 3),
    prob_ah_h_m15 = round(deriv_dc$prob_ah_h_m15, 3),
    prob_ah_h_00 = round(probs[, 1] / pmax(1e-9, probs[, 1] + probs[, 3]), 3),
    prob_ah_h_p15 = round(deriv_dc$prob_ah_h_p15, 3),
    model_version = "v7",
    predicted_result = c("H", "D", "A")[apply(probs, 1, which.max)],
    status = ifelse(fixtures$split == "fixture", "fixture", "played"),
    # issue #85: soft flag for fixtures whose strength features largely failed
    # to join (zero-filled for parity, but the prediction is unreliable).
    # Downstream blog steps should grey these out rather than drop them.
    degraded_features = degraded_features,
    # Honest-record columns (pannaverse docs/plans/HONEST-PREDICTIONS-PLAN.md).
    # `split` says whether the models were fitted on this match ("train"): such
    # rows are in-sample and step 10 keeps them off the blog. The score lets a
    # published row be checked without a second join; generated_utc dates the
    # number, since played rows are re-scored on every run.
    split = fixtures$split,
    home_goals = if ("home_goals" %in% names(fixtures)) fixtures$home_goals else NA_real_,
    away_goals = if ("away_goals" %in% names(fixtures)) fixtures$away_goals else NA_real_,
    generated_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    stringsAsFactors = FALSE
  )

  # After-extra-time score + shootout winner (issue #411). home_goals/away_goals
  # stay the 90-minute score: the model is evaluated on it. The aet columns
  # carry what the blog needs for knockout ties settled in extra time.
  predictions <- add_extra_time_scores(
    predictions,
    fixtures = readRDS(file.path(cache_dir, "01_fixture_results.rds")))
  n_aet <- sum(predictions$home_goals_aet != predictions$home_goals |
                 predictions$away_goals_aet != predictions$away_goals, na.rm = TRUE)
  message(sprintf("  Extra time changed the score on %d matches; %d went to a shootout",
                  n_aet, sum(!is.na(predictions$shootout_winner))))

  predictions <- predictions[order(predictions$match_date, predictions$league), ]

  # Which honest-record tier each row is (Pete, 2026-10-25: publish only real
  # pre-match predictions). "forecast" = a fixture, "retrodiction" = played
  # but out-of-fit (val/test), "none" = the models were fitted on this match.
  # The pre-match "locked" tier is assigned downstream by pannadata's
  # lock_predictions.R, which holds the append-only lock record.
  predictions$record <- ifelse(predictions$split == "fixture", "forecast",
                        ifelse(predictions$split == "train", "none", "retrodiction"))

  # 9. Save ----

  # The rds stays complete: steps 11, 12 and the knockout model read it, and
  # it is never published.
  saveRDS(predictions, output_path)

  # The published copies (predictions-latest, predictions-history, and through
  # step 10 the blog) carry no in-sample numbers. The rows stay, because the
  # blog lists matches from this file (ITG, 2026-10-25); only the model's
  # outputs are blanked.
  published <- predictions
  in_sample <- published$split == "train"
  published[in_sample, c("pred_home_goals", "pred_away_goals",
                         "prob_H", "prob_D", "prob_A",
                         "prob_over25", "prob_btts",
                         "prob_ah_h_m15", "prob_ah_h_00", "prob_ah_h_p15")] <- NA_real_
  published$predicted_result[in_sample] <- NA_character_
  if (any(!is.na(published$prob_H[published$split == "train"]))) {
    stop("07: an in-sample (split == 'train') row still carries probabilities in the published copy")
  }
  message(sprintf("  Published copy: %d in-sample rows blanked; %d retrodiction, %d forecast rows keep their numbers",
                  sum(in_sample), sum(published$record == "retrodiction"),
                  sum(published$record == "forecast")))

  # Also save CSV for easy viewing
  csv_path <- file.path(cache_dir, "predictions.csv")
  write.csv(published, csv_path, row.names = FALSE)

  # Save parquet for GitHub release upload (explicit SNAPPY for DuckDB-WASM/Hyparquet compatibility)
  parquet_path <- file.path(cache_dir, "predictions.parquet")
  arrow::write_parquet(published, parquet_path, compression = "snappy")

  # 10. Summary ----

  message("\n========================================")
  message("Match predictions complete!")
  message("========================================")
  message(sprintf("Predictions: %d total (%d played, %d fixtures)",
                  nrow(predictions),
                  sum(predictions$status == "played"),
                  sum(predictions$status == "fixture")))
  message(sprintf("Leagues: %s", paste(unique(predictions$league), collapse = ", ")))

  # Show predictions grouped by league
  for (lg in unique(predictions$league)) {
    lg_preds <- predictions[predictions$league == lg, ]
    message(sprintf("\n%s (%d matches):", lg, nrow(lg_preds)))
    for (i in seq_len(min(nrow(lg_preds), 10))) {
      p <- lg_preds[i, ]
      message(sprintf("  %s: %s vs %s  |  %.0f%% H / %.0f%% D / %.0f%% A  |  %.1f-%.1f",
                      substr(p$match_date, 1, 10),
                      p$home_team, p$away_team,
                      100 * p$prob_H, 100 * p$prob_D, 100 * p$prob_A,
                      p$pred_home_goals, p$pred_away_goals))
    }
    if (nrow(lg_preds) > 10) {
      message(sprintf("  ... and %d more", nrow(lg_preds) - 10))
    }
  }

  message(sprintf("\nSaved to: %s", output_path))
  message(sprintf("CSV: %s", csv_path))
  message(sprintf("Parquet: %s", parquet_path))
}
