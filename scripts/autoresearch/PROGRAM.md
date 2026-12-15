# PANNA (Football) Autoresearch Protocol

Autonomous overnight model-improvement protocol for `panna` (Football), modeled on Karpathy's `autoresearch` loop.

## 1. Locked Evaluation Contract

- **Branch**: `dev` ONLY (never commit to `main`). Remember `pannaverse` submodule pointer rule after committing/pushing `panna`.
- **Editable file**: `scripts/autoresearch/candidate.R` ONLY (`fit_candidate(train_df)` and `predict_candidate(model, test_x)`).
- **Locked harness**: `scripts/autoresearch/eval_oos.R` (DO NOT EDIT during search).
- **Dataset Provenance**: Clean R005/R017 strictly as-of dataset (`04_match_dataset.rds` + `eval_clean_upgrades_oos_v1.rds`, verified via the 2024-08-16 Man Utd vs Fulham `home_sum_epr == 0.3626` sentinel).
- **Training / Tuning Split**: `2021-22` through `2024-25` Euro-10 (`season_end_year <= 2025`).
- **Locked Holdout**: `2025-26` Euro-10 (`season_end_year == 2026`).
- **Strictly Frozen Future**: `2026-27+` season (`season_end_year >= 2027`, never loaded).
- **Primary Metric**: Holdout 3-way 1X2 `log_loss`, paired against frozen v7 T-60m Confirmed-XI baseline (`baseline_v0`).
- **Secondary Metrics**: Multiclass `brier`, goal-difference `margin_mae`, `rmse`, and `delta_ll_vs_market` vs Betfair Exchange Euro-10 Closing 1X2 (primary full-season close, plus Pinnacle Euro-10 Close Aug-Jan secondary).
- **Cluster Bootstrap Unit**: ISO `match_week` (4,000 deterministic cluster resamples, seed `20261215`).
- **Strict Acceptance Gate**: `gate_pass == true` ONLY IF:
  1. All 6 leakage checks pass (`r005`, `temporal`, `no_targets`, `no_odds`, `slice_inv`, `valid_out`).
  2. `delta_ll_vs_baseline < 0` (strictly lower 1X2 holdout log loss than `baseline_v0`).
  3. `cluster_bootstrap_p_value < 0.05`.
  4. Market-free Principle 0 holds: ZERO market odds inputs are ever used in training or prediction.
  5. All hyperparameter / shrinkage tuning occurs strictly inside `fit_candidate(train_df)` via season-blocked CV (`2021-22` to `2024-25`), with zero peeking at `2025-26`.

## 2. Exact Run Commands

Run a quick check without logging:
```powershell
Rscript C:/dev/pannaverse/panna/scripts/autoresearch/eval_oos.R
```

Run and log a candidate experiment to `scripts/autoresearch/experiments.tsv`:
```powershell
Rscript C:/dev/pannaverse/panna/scripts/autoresearch/eval_oos.R --tag <exp_tag> --log "<concise hypothesis>"
```

## 3. Keep / Revert Loop

For each hypothesis in the queue:
1. Formulate a crisp, market-free hypothesis targeting one of `model-card.json`'s known weaknesses.
2. Edit `scripts/autoresearch/candidate.R` (tune all regularization/hyperparameters strictly on `train_df` via season-blocked CV).
3. Run `Rscript scripts/autoresearch/eval_oos.R --tag <exp_tag> --log "<hypothesis>"`.
4. Parse the `AUTORESEARCH_RESULT: {...}` JSON line:
   - If `gate_pass == true` AND `delta_ll_vs_market` improves (or stays strictly non-regressive):
     - Stage explicitly: `git add scripts/autoresearch/candidate.R scripts/autoresearch/experiments.tsv`
     - Commit on `dev` with the exact `delta_ll_vs_baseline`, `delta_ll_vs_market`, and `cluster_bootstrap_p_value`.
   - Else (`gate_pass == false`):
     - Revert immediately: `git checkout -- scripts/autoresearch/candidate.R`
     - Keep the logged `DISCARD` row in `scripts/autoresearch/experiments.tsv`.
5. Never modify production models, `eval_oos.R`, or `04_match_dataset.rds`.

## 4. High-ROI Football Research Hypotheses Queue

1. **Late-Season Run-In (`Mar-Jun`) Stakes & Dead-Rubber Offset**: `model-card.json` flags the Mar-Jun run-in gap (`+0.01239` vs `+0.00638` mid-season). Fit a strongly L2-regularized multinomial logit offset on top of `log(x_b60_*)` using `expB_stakes_diff`, `expB_dead_diff`, `expB_both_dead`, `expB_rel_fight_diff`, `expB_title_diff`, and `expB_season_progress_late` tuned via season-blocked CV.
2. **Confirmed-XI vs Predicted-XI Lineup Shock Amplification (`dxi`)**: Quantify late team-sheet shock `log(x_b60_*) - log(x_b24_*)` plus interaction with `expB_euro_72h_diff` / `next_cup4_diff` (European cup sandwich rotation) to test whether the base tree under-weights confirmed XI rotation shocks.
3. **Promoted & Cold-Start Club Early-Season Shrinkage**: `model-card.json` highlights promoted/cold-start clubs as a top weakness. Test an L2 multinomial offset combining `promoted_diff`, `is_early_season`, and `promoted_diff * exp(-expB_season_frac / tau)` plus `home_n_rated_players - away_n_rated_players`.
4. **League-Specific Draw Temperature & Home-Advantage Calibration**: The 10 Euro leagues have distinct draw rates and home advantages (`ESP` gap `+0.00330` vs `ENG` `+0.01256`). Test a hierarchical James-Stein shrunk league draw-intercept and temperature calibration on `log(x_b60_*)` strictly fit on `<= 2025`.
5. **Midweek European Cup Sandwich & Away-Travel Fatigue**: Test an antisymmetric multinomial logit offset on `expB_euro_72h_diff`, `expB_euro_96h_diff`, `expB_euro_away_96h_diff`, `expB_short_rest_diff`, and `next_cup4_diff` (looking ahead to upcoming midweek UCL/UEL ties).
6. **Finishing Luck & Goalkeeper Overperformance Mean Reversion**: Extreme positive `fin_luck_diff` and `gk_luck_diff` tend to regress toward xG expectations. Test Huber-clipped `fin_luck_diff` and `gk_luck_diff` in a penalized residual head on `log(x_b60_*)`.
7. **Style-Clash Interactions (High-Line Offsides x Pace/Open-Play xG)**: Test whether `tot_op_xg_matchup`, `sum_high_line`, and `sk_att_diff * sk_def_diff` improve draw vs decisive-outcome calibration (suppressing draws in high-tempo clashes, lifting draws in low-tempo matches).
8. **Goalkeeper & Spine-Position Asymmetry**: Test whether `home_gk_epr_def - away_gk_epr_def`, `home_max_fwd_osr - away_max_fwd_osr`, and lineup skill dispersion (`home_stdev_panna - away_stdev_panna`) carry orthogonal residual signal beyond summed team ratings.
9. **Poisson / Dixon-Coles Scoreline Consistency Blend (`o25_b60` + `btts_b60` Anchor)**: Jointly combine `log(x_b60_H/D/A)` with `qlogis(o25_b60)` and `qlogis(btts_b60)` (higher expected total goals reduces draw probability nonlinearly) via penalized multinomial logistic regression.
