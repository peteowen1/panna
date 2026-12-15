# PANNA Football Corners Autoresearch Protocol

Autonomous model-improvement protocol for `panna` Football Total Corners (our #1 live CLV market at `+1.33% CLV`, `74.2%` beat moved), modeled on Karpathy's `autoresearch` loop.

## 1. Locked Evaluation Contract

- **Branch**: `dev` ONLY (never commit to `main`). Remember `pannaverse` submodule pointer rule after committing/pushing `panna`.
- **Editable file**: `scripts/autoresearch_corners/candidate.R` ONLY (`fit_candidate(train_df)` and `predict_candidate(model, test_x)`).
- **Locked harness**: `scripts/autoresearch_corners/eval_oos.R` (DO NOT EDIT during search).
- **Dataset Provenance**: Football-Data Euro-10 non-odds match statistics (`2021-22` to `2025-26`) paired strictly by `(league, match_date, team_name)` with R005/R017 as-of `04_match_dataset.rds` (verified via the 2024-08-16 Man Utd vs Fulham `home_sum_epr == 0.3626` sentinel). ZERO betting odds ever enter features or training.
- **Training / Tuning Split**: `2021-22` through `2024-25` Euro-10 (`season_end_year <= 2025`, `n = 14,136` matches).
- **Locked Holdout**: `2025-26` Euro-10 (`season_end_year == 2026`, `n = 3,450` matches).
- **Strictly Frozen Future**: `2026-27+` season (`season_end_year >= 2027`, never loaded).
- **Primary Metric**: Exact Negative-Binomial total-corners count negative log-likelihood (`-dnbinom(tot_corners, size = r_tot, mu = mu_tot, log = TRUE)`), lower is better.
- **Secondary Metrics**: Binary O/U 9.5 log-loss, Binary O/U 10.5 log-loss, pooled O/U Brier score, Total Corners MAE and RMSE, plus Betfair Exchange Closing Corners O/U (8.5 + 10.5) and 3-Way Corner Odds (`<=9 / 10-12 / >=13`) benchmark diagnostics.
- **Cluster Bootstrap Unit**: ISO `match_week` (4,000 deterministic cluster resamples, seed `20261215`).
- **Strict Acceptance Gate**: `gate_pass == true` ONLY IF ALL FOUR hold:
  1. All 6 leakage checks pass (`r005`, `temporal`, `no_targets`, `no_odds`, `slice_inv`, `valid_out`).
  2. `delta_ll_vs_baseline < -1e-6` (strictly lower count NLL than locked Corners v2 baseline).
  3. `cluster_bootstrap_p_value < 0.05`.
  4. `round(log_loss, 6) < round(best_kept_ll, 6) - 1e-9` (strictly beats the running champion in `experiments.tsv`).

## 2. Exact Run Commands

Quick dry-run without logging:
```powershell
Rscript --vanilla C:/dev/pannaverse/panna/scripts/autoresearch_corners/eval_oos.R
```

Log a candidate trial to `scripts/autoresearch_corners/experiments.tsv`:
```powershell
Rscript --vanilla C:/dev/pannaverse/panna/scripts/autoresearch_corners/eval_oos.R --tag <exp_tag> --log "<concise hypothesis>"
```

## 3. Keep / Revert Loop

1. Verify `git status` is clean on `dev`. Never modify `eval_oos.R`.
2. Formulate one focused market-free hypothesis from Section 4 and implement it in `candidate.R` (tune all regularization/hyperparameters strictly on `train_df` via season-blocked LOSO CV).
3. Run `eval_oos.R --tag <exp_tag> --log "<hypothesis>"`.
4. Parse `AUTORESEARCH_RESULT: {...}`:
   - If `gate_pass == true`: keep `candidate.R`, stage explicitly (`git add scripts/autoresearch_corners/candidate.R scripts/autoresearch_corners/experiments.tsv`), commit on `dev`, and update the `pannaverse` parent pointer when pushing.
   - Else (`gate_pass == false`): revert `candidate.R` immediately (`git checkout -- scripts/autoresearch_corners/candidate.R`) while preserving the `DISCARD` row in `experiments.tsv`.

## 4. High-ROI Football Corners Hypotheses Queue

1. **H1 - Wing/Cross-Rate & Box-Touch Lineup Style Clash**: Confirmed-XI Opta skill profiles from `04_match_dataset.rds` (`home_sk_att_crosses`, `away_sk_att_crosses`, `home_sk_att_touches_opp_box`, `away_sk_att_touches_opp_box`, `home_sk_def_blocks`, `away_sk_def_blocks`, `home_sk_def_clearances`, `away_sk_def_clearances`) capture tactical crossing volume and shot-blocking density directly orthogonal to team-level Kalman corner totals. Add L2-regularized attack-cross x defense-block/clearance style-clash terms to both Direct Total and Separate H/A NB-GLMs via season-blocked LOSO CV.
2. **H2 - Referee Corner & Foul Propensity (EB-Shrunk Causal Residual)**: Referees govern advantage play vs whistle stoppages in the final third; high-foul whistle referees break wing attacks into free kicks rather than deflected corners. Add strictly causal EB-shrunk `ref_c_resid_eb`, `ref_f_resid_eb`, and team foul Kalman channels (`foul_h_att`, `foul_a_def`, `foul_a_att`, `foul_h_def`) plus `h_yc_eb + a_yc_eb`.
3. **H3 - Trailing-Favorite Corner Surge & Game-State Asymmetry**: Heavy favorites (`abs_elo_diff`, `abs(epr_diff)`, `epr_diff`) produce nonlinear corner surges when chasing or pinning deep blocks; furthermore, symmetric mismatches behave differently for home favorites vs away favorites (`pmax(0, epr_diff)` vs `pmax(0, -epr_diff)` and `epr_diff^2`, interacted with opponent `sk_def_blocks` and `sk_def_clearances`).
4. **H4 - Asymmetric Home/Away Negative-Binomial Convolution & Heteroscedastic Dispersion**: Total corners `HC + AC` is the sum of two correlated/overdispersed counts (`r_h ~ 10.5`, `r_a ~ 10.5`), not a single constant-`r` NB. Fit heteroscedastic log-dispersion `log(r_tot) = g0 + g1 * log(mu_tot) + g2 * abs_elo_diff + g3 * (h_c_disp_eb + a_c_disp_eb) + g4 * league_r_eb` (or exact Home/Away NB convolution with league-shrunk `r`) strictly on `train_df` via LOSO CV.
5. **H5 - Mirrored Elastic-Net / Ridge Residual on Full Causal As-Of Feature Matrix**: Mirror all Home/Away team features (swapping `H <-> A` for total-corners symmetry so the model obeys exact exchange invariance up to a single home-advantage indicator) and fit a season-blocked LOSO CV Elastic-Net / Ridge log-rate residual on top of the Corners v2 baseline (`log(mu_base)` offset).
6. **H6 - Shot-to-Corner Conversion Efficiency & High-Line Tempo Interaction**: Combine team causal `h_s2c_eb` / `a_s2c_eb` (corners won per shot attempted, separating wide deflected-cross teams from central through-ball teams) with `sum_high_line`, `tot_op_xg_matchup`, and `home_roll_offsides_provoked + away_roll_offsides_provoked`.
7. **H7 - Weather Wind, Rain & Wet-Pitch Deflection Proxy**: High wind and rain increase goalkeeper parries, miscontrolled clearances, and wide long-ball volume (lifting total corners in exposed outdoor stadiums). Wire pre-match stadium weather forecasts (`sportweather` / historical matchday wind and rain strictly pre-kickoff) into a penalized NB log-rate offset once joined cleanly to Euro-10 fixtures.
8. **H8 - Schedule Congestion, Midweek European Cup Sandwich & Dead-Rubber Run-In**: Midweek UCL/UEL fixtures (`home_next_cup4`, `away_next_cup4`), short rest (`home_rest_days`, `away_rest_days`), and late-season stakes (`home_stakes`, `away_stakes`, `home_dead`, `away_dead`) alter pressing intensity and late chasing behavior. Test L2-penalized congestion and stakes offsets on `log(mu_tot)` via LOSO CV.
9. **H9 - Kalman Uncertainty Shrinkage & Early-Season Promoted-Club Dampening**: When `c_h_att_v + c_a_def_v` is large (early season or promoted clubs `home_promoted`, `away_promoted`, `is_early_season`), the raw Kalman state has higher estimation variance and wider predictive corner spread. Couple `min_n_c` and posterior Kalman variance into both mean shrinkage toward `lg_ewma` and widened NB dispersion `r_tot`.
