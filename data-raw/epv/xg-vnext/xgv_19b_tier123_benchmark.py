"""
xG / xGOT Next-Wave Step 19b: Tier 1 (Event Stream + q328) + Tier 2 (EB + Kalman) + Tier 3 (Monotone + Multi-Family GBDT).
===========================================================================================================================
Uses C:\\Python313\\python.exe (duckdb, pyarrow, xgboost 3.4, catboost 1.2, lightgbm 4.7).

Evaluates every upgrade strictly out-of-time (Train <= 2024-25 with match-grouped 85/15 val -> Test 2025-26 & 2026-27)
on BOTH:
  1. xG   (3.17M full-feed non-penalty non-direct-corner shots)
  2. xGOT (575k full-feed 2021+ on-target non-penalty non-direct-corner shots)

Also saves aligned parquets (`xg_v7_aligned.parquet`, `xgot_v5_aligned.parquet`) and validation/holdout predictions
for downstream RTX 5070 `PossSeqEncoder` Transformer blending (`xgv_19c` + `xgv_19d`).
"""

import json
import os
import time
import duckdb
import numpy as np
import pandas as pd
import pyarrow as pa
import pyarrow.parquet as pq
import xgboost as xgb
from catboost import CatBoostClassifier
import lightgbm as lgb
from scipy.optimize import minimize

XG_CACHE = r"C:\dev\pannaverse\panna\data-raw\cache\epv\xg-vnext"
OPTA_DIR = r"C:\dev\pannaverse\pannadata\data\opta"
V7_DIR = os.path.join(XG_CACHE, "v7_nextwave")
os.makedirs(V7_DIR, exist_ok=True)


def logloss_np(y, p):
    p = np.clip(p, 1e-6, 1.0 - 1e-6)
    return float(-np.mean(y * np.log(p) + (1.0 - y) * np.log(1.0 - p)))


def auc_fast(y, p):
    order = np.argsort(p)
    y_s = y[order]
    n1 = float(y_s.sum())
    n0 = float(len(y_s) - n1)
    ranks = np.arange(1, len(y_s) + 1, dtype=np.float64)
    return float((ranks[y_s == 1].sum() - n1 * (n1 + 1) / 2.0) / (n1 * n0))


def logit_np(p):
    p = np.clip(p, 1e-6, 1.0 - 1e-6)
    return np.log(p / (1.0 - p))


def sigmoid_np(z):
    return 1.0 / (1.0 + np.exp(-np.clip(z, -20.0, 20.0)))


def compute_eb_foot_share(df: pd.DataFrame) -> np.ndarray:
    """Strictly causal Beta-Binomial Empirical Bayes foot_share (zero MIN_FOOT=10 cliff)."""
    foot_mask = (df["is_header"] == 0) & df["player_id"].notna() & df["match_date"].notna() & (
        (df["is_right_foot"] == 1) | (df["is_left_foot"] == 1)
    )
    sub = df.loc[foot_mask, ["player_id", "match_date", "is_right_foot"]].copy()
    sub["match_date"] = pd.to_datetime(sub["match_date"])
    daily = sub.groupby(["player_id", "match_date"], sort=True)["is_right_foot"].agg(["sum", "count"]).reset_index()
    daily["r_prev"] = daily.groupby("player_id")["sum"].cumsum() - daily["sum"]
    daily["n_prev"] = daily.groupby("player_id")["count"].cumsum() - daily["count"]

    key_df = df[["player_id", "match_date"]].copy()
    key_df["match_date"] = pd.to_datetime(key_df["match_date"])
    m = key_df.merge(daily[["player_id", "match_date", "r_prev", "n_prev"]], on=["player_id", "match_date"], how="left")
    r_prev = m["r_prev"].fillna(0.0).to_numpy(dtype=np.float64)
    n_prev = m["n_prev"].fillna(0.0).to_numpy(dtype=np.float64)

    # Prior: right-foot share = 0.665, prior strength M = 12 shots
    p_right_eb = (r_prev + 7.98) / (n_prev + 12.0)
    is_hdr = df["is_header"].to_numpy()
    is_rf = df["is_right_foot"].to_numpy()
    eb = np.where(is_hdr == 1, np.nan, np.where(is_rf == 1, p_right_eb, 1.0 - p_right_eb))
    return eb.astype(np.float32)


def compute_kalman_league_prior(df: pd.DataFrame, p_global: float, half_life_days: float = 365.0, prior_w: float = 500.0) -> np.ndarray:
    """Strictly causal as-of EWMA / 1D Kalman league conversion log-odds (only match_date_prev < match_date)."""
    tmp = df[["competition", "match_date", "goal"]].copy()
    tmp["match_date"] = pd.to_datetime(tmp["match_date"])
    daily = tmp.groupby(["competition", "match_date"], sort=True)["goal"].agg(["sum", "count"]).reset_index()

    prior_vals = np.empty(len(daily), dtype=np.float64)
    for comp, grp in daily.groupby("competition", sort=False):
        idxs = grp.index.to_numpy()
        dates = grp["match_date"].to_numpy("datetime64[D]").astype(np.int64)
        gs = grp["sum"].to_numpy(dtype=np.float64)
        ns = grp["count"].to_numpy(dtype=np.float64)

        w_eff = 0.0
        g_eff = 0.0
        prev_d = dates[0]
        for k in range(len(idxs)):
            dd = max(0, int(dates[k] - prev_d))
            if dd > 0:
                decay = 0.5 ** (dd / half_life_days)
                w_eff *= decay
                g_eff *= decay
            # Record strictly causal prior BEFORE observing today's matches
            p_asof = (g_eff + prior_w * p_global) / (w_eff + prior_w)
            prior_vals[idxs[k]] = np.log(p_asof / (1.0 - p_asof))
            # Update state AFTER today's matches
            w_eff += ns[k]
            g_eff += gs[k]
            prev_d = dates[k]

    daily["league_base_logit_asof"] = prior_vals
    key_df = df[["competition", "match_date"]].copy()
    key_df["match_date"] = pd.to_datetime(key_df["match_date"])
    m = key_df.merge(daily[["competition", "match_date", "league_base_logit_asof"]], on=["competition", "match_date"], how="left")
    return m["league_base_logit_asof"].fillna(np.log(p_global / (1.0 - p_global))).to_numpy(dtype=np.float32)


def fit_blend_weights(y_val, preds_dict):
    names = list(preds_dict.keys())
    L = np.column_stack([logit_np(preds_dict[k]) for k in names])

    def obj(w):
        w = np.maximum(w, 0.0)
        w = w / np.sum(w)
        p = sigmoid_np(L @ w)
        return logloss_np(y_val, p)

    init = np.ones(len(names)) / len(names)
    res = minimize(obj, init, method="SLSQP", bounds=[(0.0, 1.0)] * len(names),
                   constraints={"type": "eq", "fun": lambda w: np.sum(w) - 1.0})
    w = np.maximum(res.x, 0.0)
    w = w / np.sum(w)
    return dict(zip(names, [round(float(x), 4) for x in w]))


def run_benchmark(task_name: str, df: pd.DataFrame, base_cols: list, tier1_cols: list,
                  monotone_map: dict, extra_drop_for_kalman_only: bool = True):
    print(f"\n================ {task_name.upper()} TIER 1+2+3 BENCHMARK (n={len(df):,d}) ================", flush=True)
    y = df["goal"].to_numpy(dtype=np.int32)
    season = df["season_num"].to_numpy(dtype=np.int32)
    mids = df["match_id"].to_numpy()

    tr_all = np.flatnonzero(season <= 2025)
    te26 = np.flatnonzero(season == 2026)
    te27 = np.flatnonzero(season == 2027)

    rng = np.random.default_rng(2026)
    tr_mids = np.unique(mids[tr_all])
    val_mids = set(rng.choice(tr_mids, size=int(0.15 * len(tr_mids)), replace=False))
    is_val = np.array([m in val_mids for m in mids[tr_all]], dtype=bool)
    tr_idx = tr_all[~is_val]
    va_idx = tr_all[is_val]

    print(f"  Train={len(tr_idx):,d} | Val={len(va_idx):,d} | Test26={len(te26):,d} | Test27={len(te27):,d}", flush=True)

    # Feature sets
    f_base = list(base_cols)
    f_t1 = f_base + tier1_cols
    # Tier 2: swap foot_share -> foot_share_eb + add league_base_logit_asof (keep season_num too, and also test dropping season_num)
    f_t2_both = [c if c != "foot_share" else "foot_share_eb" for c in f_t1] + ["league_base_logit_asof"]
    f_t2_kalman_only = [c for c in f_t2_both if c != "season_num"]

    results = []
    val_preds = {}
    te26_preds = {}
    te27_preds = {}

    def eval_and_record(label, p_va, p_26, p_27, n_feat, info=""):
        row = {
            "model": label,
            "n_feat": n_feat,
            "val_ll": round(logloss_np(y[va_idx], p_va), 5),
            "te26_ll": round(logloss_np(y[te26], p_26), 5),
            "te26_auc": round(auc_fast(y[te26], p_26), 5),
            "te26_cal": round(float(y[te26].sum() / p_26.sum()), 4),
            "te27_ll": round(logloss_np(y[te27], p_27), 5),
            "te27_auc": round(auc_fast(y[te27], p_27), 5),
            "info": info,
        }
        results.append(row)
        print(f"  {label:28s} | val={row['val_ll']:.5f} | 25-26 LL={row['te26_ll']:.5f} AUC={row['te26_auc']:.4f} cal={row['te26_cal']:.4f} | 26-27 LL={row['te27_ll']:.5f} | {info}", flush=True)
        return row

    def fit_xgb(label, cols, max_depth=6, eta=0.06, min_child_weight=50, monotone=False, seed=2026):
        t0 = time.time()
        X_tr = df.iloc[tr_idx][cols].to_numpy(dtype=np.float32)
        X_va = df.iloc[va_idx][cols].to_numpy(dtype=np.float32)
        X_26 = df.iloc[te26][cols].to_numpy(dtype=np.float32)
        X_27 = df.iloc[te27][cols].to_numpy(dtype=np.float32)

        dtr = xgb.DMatrix(X_tr, label=y[tr_idx], feature_names=cols)
        dva = xgb.DMatrix(X_va, label=y[va_idx], feature_names=cols)
        d26 = xgb.DMatrix(X_26, feature_names=cols)
        d27 = xgb.DMatrix(X_27, feature_names=cols)

        params = {
            "objective": "binary:logistic",
            "eval_metric": "logloss",
            "tree_method": "hist",
            "device": "cuda",
            "max_depth": max_depth,
            "min_child_weight": min_child_weight,
            "eta": eta,
            "subsample": 0.8,
            "colsample_bytree": 0.8,
            "reg_lambda": 2.0,
            "seed": seed,
        }
        if monotone:
            mc = tuple(monotone_map.get(c, 0) for c in cols)
            params["monotone_constraints"] = mc

        bst = xgb.train(
            params, dtr, num_boost_round=2500,
            evals=[(dva, "val")], early_stopping_rounds=60, verbose_eval=False
        )
        best_it = bst.best_iteration + 1
        p_va = bst.predict(dva, iteration_range=(0, best_it))
        p_26 = bst.predict(d26, iteration_range=(0, best_it))
        p_27 = bst.predict(d27, iteration_range=(0, best_it))
        eval_and_record(label, p_va, p_26, p_27, len(cols), f"it={best_it}, {time.time()-t0:.1f}s")
        return bst, p_va, p_26, p_27

    # 1. Ablation Ladder (XGBoost GPU hist — super fast on RTX 5070!)
    bst_m0, pva0, p260, p270 = fit_xgb("M0_baseline_nobc", f_base, max_depth=6, eta=0.06)
    bst_m1, pva1, p261, p271 = fit_xgb("M1_plus_tier1_events", f_t1, max_depth=6, eta=0.06)
    bst_m2a, pva2a, p262a, p272a = fit_xgb("M2a_tier12_eb_kalman+yr", f_t2_both, max_depth=6, eta=0.06)
    bst_m2b, pva2b, p262b, p272b = fit_xgb("M2b_tier12_kalman_only", f_t2_kalman_only, max_depth=6, eta=0.06)

    # Pick winning Tier 2 feature set based strictly on VAL log-loss
    if logloss_np(y[va_idx], pva2b) <= logloss_np(y[va_idx], pva2a):
        win_cols = f_t2_kalman_only
        win_t2_name = "M2b_kalman_only"
    else:
        win_cols = f_t2_both
        win_t2_name = "M2a_eb_kalman+yr"
    print(f"  -> Winning Tier 1+2 feature set on Val: {win_t2_name} ({len(win_cols)} features)", flush=True)

    # 2. Physics Monotone Constraints
    bst_m3, pva3, p263, p273 = fit_xgb("M3_xgb_d6_monotone", win_cols, max_depth=6, eta=0.05, monotone=True)
    # Pick whether monotone beats unconstrained on Val
    use_mono = logloss_np(y[va_idx], pva3) <= min(logloss_np(y[va_idx], pva2a), logloss_np(y[va_idx], pva2b))
    print(f"  -> Monotone constraints {'WON' if use_mono else 'LOST'} on Val", flush=True)

    # 3. Depth-4 XGBoost (for native R depth-4 + depth-6 blend)
    bst_m4, pva4, p264, p274 = fit_xgb("M4_xgb_d4_monotone" if use_mono else "M4_xgb_d4", win_cols, max_depth=4, eta=0.05, monotone=use_mono)

    # Save top 20 feature gain from winning XGBoost d6
    win_bst = bst_m3 if use_mono else (bst_m2b if win_t2_name == "M2b_kalman_only" else bst_m2a)
    sc_gain = win_bst.get_score(importance_type="total_gain")
    tot_g = sum(sc_gain.values())
    top_imp = sorted([(k, round(100.0 * v / tot_g, 2)) for k, v in sc_gain.items()], key=lambda x: -x[1])[:20]
    print("  Top 20 feature gains (XGB d6):", top_imp[:12], flush=True)

    val_preds["xgb_d6"] = pva3 if use_mono else (pva2b if win_t2_name == "M2b_kalman_only" else pva2a)
    te26_preds["xgb_d6"] = p263 if use_mono else (p262b if win_t2_name == "M2b_kalman_only" else p262a)
    te27_preds["xgb_d6"] = p273 if use_mono else (p272b if win_t2_name == "M2b_kalman_only" else p272a)

    val_preds["xgb_d4"] = pva4
    te26_preds["xgb_d4"] = p264
    te27_preds["xgb_d4"] = p274

    # 4. CatBoost Oblivious Trees (GPU/CPU — symmetric trees!)
    t0 = time.time()
    X_tr = df.iloc[tr_idx][win_cols].to_numpy(dtype=np.float32)
    X_va = df.iloc[va_idx][win_cols].to_numpy(dtype=np.float32)
    X_26 = df.iloc[te26][win_cols].to_numpy(dtype=np.float32)
    X_27 = df.iloc[te27][win_cols].to_numpy(dtype=np.float32)
    cb = CatBoostClassifier(
        iterations=3000,
        learning_rate=0.06,
        depth=6,
        l2_leaf_reg=5.0,
        loss_function="Logloss",
        eval_metric="Logloss",
        random_seed=2026,
        task_type="GPU",
        verbose=False,
    )
    cb.fit(X_tr, y[tr_idx], eval_set=(X_va, y[va_idx]), early_stopping_rounds=80, verbose=False)
    pva_cb = cb.predict_proba(X_va)[:, 1]
    p26_cb = cb.predict_proba(X_26)[:, 1]
    p27_cb = cb.predict_proba(X_27)[:, 1]
    eval_and_record("M5_catboost_oblivious_d6", pva_cb, p26_cb, p27_cb, len(win_cols), f"it={cb.get_best_iteration()}, {time.time()-t0:.1f}s")
    val_preds["catboost"] = pva_cb
    te26_preds["catboost"] = p26_cb
    te27_preds["catboost"] = p27_cb

    # 5. LightGBM (leaf-wise GBDT!)
    t0 = time.time()
    lgb_tr = lgb.Dataset(X_tr, label=y[tr_idx], feature_name=win_cols)
    lgb_va = lgb.Dataset(X_va, label=y[va_idx], feature_name=win_cols, reference=lgb_tr)
    lgb_params = {
        "objective": "binary",
        "metric": "binary_logloss",
        "learning_rate": 0.05,
        "num_leaves": 63,
        "min_child_samples": 100,
        "subsample": 0.8,
        "subsample_freq": 1,
        "colsample_bytree": 0.8,
        "reg_lambda": 2.0,
        "n_jobs": 22,
        "seed": 2026,
        "verbose": -1,
    }
    if use_mono:
        lgb_params["monotone_constraints"] = [monotone_map.get(c, 0) for c in win_cols]
    gbm = lgb.train(
        lgb_params, lgb_tr, num_boost_round=2500,
        valid_sets=[lgb_va], callbacks=[lgb.early_stopping(60, verbose=False)]
    )
    pva_lgb = gbm.predict(X_va, num_iteration=gbm.best_iteration)
    p26_lgb = gbm.predict(X_26, num_iteration=gbm.best_iteration)
    p27_lgb = gbm.predict(X_27, num_iteration=gbm.best_iteration)
    eval_and_record("M6_lightgbm_l63", pva_lgb, p26_lgb, p27_lgb, len(win_cols), f"it={gbm.best_iteration}, {time.time()-t0:.1f}s")
    val_preds["lightgbm"] = pva_lgb
    te26_preds["lightgbm"] = p26_lgb
    te27_preds["lightgbm"] = p27_lgb

    # 6. Validation-tuned Blends
    w_r = fit_blend_weights(y[va_idx], {k: val_preds[k] for k in ["xgb_d6", "xgb_d4"]})
    pva_br = sigmoid_np(sum(w_r[k] * logit_np(val_preds[k]) for k in w_r))
    p26_br = sigmoid_np(sum(w_r[k] * logit_np(te26_preds[k]) for k in w_r))
    p27_br = sigmoid_np(sum(w_r[k] * logit_np(te27_preds[k]) for k in w_r))
    eval_and_record("Blend_R_native_xgb_d6+d4", pva_br, p26_br, p27_br, len(win_cols), f"w={w_r}")

    w_all = fit_blend_weights(y[va_idx], val_preds)
    pva_ba = sigmoid_np(sum(w_all[k] * logit_np(val_preds[k]) for k in w_all))
    p26_ba = sigmoid_np(sum(w_all[k] * logit_np(te26_preds[k]) for k in w_all))
    p27_ba = sigmoid_np(sum(w_all[k] * logit_np(te27_preds[k]) for k in w_all))
    eval_and_record("Blend_All_GBDT_3family", pva_ba, p26_ba, p27_ba, len(win_cols), f"w={w_all}")

    # Save val / te26 / te27 GBDT predictions for Transformer fusion step!
    for split_name, idxs, pd_map in [("val", va_idx, val_preds), ("te26", te26, te26_preds), ("te27", te27, te27_preds)]:
        out_df = pd.DataFrame({
            "match_id": df.iloc[idxs]["match_id"].to_numpy(),
            "event_id": df.iloc[idxs]["event_id"].to_numpy(),
            "goal": y[idxs],
            "p_base": pva0 if split_name == "val" else (p260 if split_name == "te26" else p270),
            "p_xgb_d6": pd_map["xgb_d6"],
            "p_xgb_d4": pd_map["xgb_d4"],
            "p_catboost": pd_map["catboost"],
            "p_lightgbm": pd_map["lightgbm"],
        })
        out_df.to_parquet(os.path.join(V7_DIR, f"{task_name}_gbdt_{split_name}.parquet"), index=False)

    return {
        "task": task_name,
        "winning_features": win_cols,
        "use_monotone": use_mono,
        "top20_gain": top_imp,
        "weights_r_native": w_r,
        "weights_all_gbdt": w_all,
        "results": results,
    }


def main():
    t0 = time.time()
    print("Building clean aligned xG and xGOT master tables via DuckDB...", flush=True)
    con = duckdb.connect()
    con.execute("PRAGMA threads=22")

    # 1. Build clean xG master table (exact match to xgv_15_v6_nobc_benchmark.R)
    xg_sql = f"""
    WITH sf AS (
      SELECT
        CAST(match_id AS VARCHAR) AS match_id,
        CAST(event_id AS VARCHAR) AS event_id,
        CAST(player_id AS VARCHAR) AS player_id,
        competition, season, match_date,
        CAST(season_num AS INTEGER) AS season_num,
        CAST(period_id AS INTEGER) AS period_id,
        CAST(minute AS DOUBLE) AS minute,
        CAST(x AS DOUBLE) AS x, CAST(y AS DOUBLE) AS y,
        CAST(distance_to_goal AS DOUBLE) AS distance_to_goal,
        CAST(angle_to_goal AS DOUBLE) AS angle_to_goal,
        CAST(in_penalty_area AS INTEGER) AS in_penalty_area,
        CAST(in_six_yard_box AS INTEGER) AS in_six_yard_box,
        CAST(is_header AS INTEGER) AS is_header,
        CAST(is_right_foot AS INTEGER) AS is_right_foot,
        CAST(is_left_foot AS INTEGER) AS is_left_foot,
        CAST(is_open_play AS INTEGER) AS is_open_play,
        CAST(is_set_piece AS INTEGER) AS is_set_piece,
        CAST(is_corner AS INTEGER) AS is_corner,
        CAST(q23 AS INTEGER) AS q23,
        CAST(q215 AS INTEGER) AS q215,
        CAST(q154 AS INTEGER) AS q154,
        CASE WHEN season_num >= 2018 THEN CAST(q328 AS DOUBLE) ELSE NULL END AS q328,
        CAST(rebound AS INTEGER) AS rebound,
        CAST(has_assist AS INTEGER) AS has_assist,
        CAST(a2 AS DOUBLE) AS a2, CAST(a4 AS DOUBLE) AS a4, CAST(a195 AS DOUBLE) AS a195,
        CAST(a155 AS DOUBLE) AS a155, CAST(a156 AS DOUBLE) AS a156, CAST(a168 AS DOUBLE) AS a168,
        CAST(a1 AS DOUBLE) AS a1, CAST(a5 AS DOUBLE) AS a5, CAST(a6 AS DOUBLE) AS a6,
        CAST(a107 AS DOUBLE) AS a107, CAST(a_len AS DOUBLE) AS a_len,
        CAST(a_x AS DOUBLE) AS a_x, CAST(a_y AS DOUBLE) AS a_y,
        CAST(poss_secs AS DOUBLE) AS poss_secs,
        CAST(poss_passes AS DOUBLE) AS poss_passes,
        CAST(score_diff AS DOUBLE) AS score_diff,
        CAST(foot_share AS DOUBLE) AS foot_share,
        CAST(goal AS INTEGER) AS goal
      FROM read_parquet('{XG_CACHE}/shot_features.parquet')
      WHERE is_penalty = 0 AND period_id IN (1, 2, 3, 4) AND rebound IS NOT NULL AND season_num IS NOT NULL
    ),
    valid_cs AS (
      SELECT competition, season FROM sf GROUP BY 1, 2 HAVING SUM(CASE WHEN goal = 0 THEN 1 ELSE 0 END) > 0
    ),
    fp AS (
      SELECT DISTINCT CAST(match_id AS VARCHAR) AS match_id
      FROM read_parquet('{XG_CACHE}/feed_passes.parquet') WHERE full_feed = TRUE
    ),
    dcf AS (
      SELECT DISTINCT CAST(match_id AS VARCHAR) AS match_id, CAST(event_id AS VARCHAR) AS event_id
      FROM read_parquet('{XG_CACHE}/direct_corner_flags.parquet')
    ),
    ctx2 AS (
      SELECT * FROM read_parquet('{V7_DIR}/shot_context_v2.parquet')
    )
    SELECT sf.*,
      CASE WHEN sf.has_assist = 1 AND sf.a_x IS NOT NULL AND sf.a_y IS NOT NULL THEN sf.x - sf.a_x ELSE NULL END AS assist_dx,
      CASE WHEN sf.has_assist = 1 AND sf.a_x IS NOT NULL AND sf.a_y IS NOT NULL THEN ABS(sf.y - sf.a_y) ELSE NULL END AS assist_abs_dy,
      CASE WHEN sf.has_assist = 1 AND sf.a_x IS NOT NULL AND sf.a_y IS NOT NULL THEN SQRT(POW((100 - sf.a_x)*1.05, 2) + POW((50 - sf.a_y)*0.68, 2)) ELSE NULL END AS assist_dist_to_goal,
      CASE WHEN sf.has_assist = 1 AND sf.a_x IS NOT NULL AND sf.a_y IS NOT NULL THEN ABS(ATAN2((50 - sf.y)*0.68, GREATEST(100 - sf.x, 0.1)*1.05) - ATAN2((50 - sf.a_y)*0.68, GREATEST(100 - sf.a_x, 0.1)*1.05)) ELSE NULL END AS assist_angle_change,
      CASE WHEN sf.has_assist = 1 AND sf.a_x > 88 AND sf.x < sf.a_x AND ABS(sf.y - sf.a_y) >= 8 THEN 1 ELSE 0 END AS is_cutback_geom,
      CASE WHEN sf.poss_secs IS NOT NULL AND sf.poss_passes IS NOT NULL THEN sf.poss_passes / GREATEST(sf.poss_secs, 1.0) ELSE NULL END AS poss_tempo,
      ctx2.time_since_assist, ctx2.carry_dist, ctx2.carry_dx, ctx2.carry_abs_dy, ctx2.pass_speed,
      ctx2.opp_last_x, ctx2.opp_last_y, ctx2.regain_dist_to_goal, ctx2.high_press_regain,
      ctx2.poss_prog_x, ctx2.poss_speed_x,
      ctx2.prev_shot_dt, ctx2.prev_shot_dist, ctx2.prev_shot_was_saved, ctx2.prev_shot_was_blocked,
      ctx2.prev_shot_was_post, ctx2.prev_shot_same_team,
      ctx2.prev_ev_dt, ctx2.prev_ev_same_player, ctx2.prev_ev_was_takeon, ctx2.n_takeons_poss
    FROM sf
    INNER JOIN valid_cs USING (competition, season)
    INNER JOIN fp USING (match_id)
    LEFT JOIN dcf ON sf.match_id = dcf.match_id AND sf.event_id = dcf.event_id
    INNER JOIN ctx2 ON sf.match_id = ctx2.match_id AND sf.event_id = ctx2.event_id
    WHERE dcf.event_id IS NULL
      AND NOT (sf.is_corner = 1 AND sf.x >= 99.0 AND (sf.y <= 1.0 OR sf.y >= 99.0))
    """
    df_xg = con.execute(xg_sql).df()
    print(f"Loaded clean xG dataset: {len(df_xg):,d} shots in {time.time()-t0:.1f}s", flush=True)

    # Compute Tier 2 EB foot_share + Kalman league conversion prior
    df_xg["foot_share_eb"] = compute_eb_foot_share(df_xg)
    df_xg["league_base_logit_asof"] = compute_kalman_league_prior(df_xg, p_global=0.105, half_life_days=365.0, prior_w=500.0)

    # Build clean xGOT dataset (join goalmouth coords from opta_shot_events.parquet)
    xgot_sql = f"""
    SELECT
      CAST(match_id AS VARCHAR) AS match_id,
      CAST(event_id AS VARCHAR) AS event_id,
      CAST(goalmouth_y AS DOUBLE) AS gm_y,
      CAST(goalmouth_z AS DOUBLE) AS gm_z
    FROM read_parquet('{OPTA_DIR}/opta_shot_events.parquet')
    WHERE type_id IN (15, 16)
      AND COALESCE(is_blocked, FALSE) = FALSE
      AND COALESCE(is_own_goal, FALSE) = FALSE
      AND goalmouth_y IS NOT NULL AND goalmouth_z IS NOT NULL
    QUALIFY ROW_NUMBER() OVER (PARTITION BY CAST(match_id AS VARCHAR), CAST(event_id AS VARCHAR) ORDER BY event_id) = 1
    """
    gm_df = con.execute(xgot_sql).df()
    df_xgot = df_xg[df_xg["season_num"] >= 2021].merge(gm_df, on=["match_id", "event_id"], how="inner")
    df_xgot["dist_to_near_post"] = np.minimum(np.abs(df_xgot["gm_y"] - 45.2), np.abs(df_xgot["gm_y"] - 54.8))
    df_xgot["dist_to_top_corner"] = np.sqrt(df_xgot["dist_to_near_post"] ** 2 + (38.0 - df_xgot["gm_z"]) ** 2)
    df_xgot["gm_y_abs"] = np.abs(df_xgot["gm_y"] - 50.0)
    df_xgot["shot_across_goal"] = (((df_xgot["y"] - 50.0) * (df_xgot["gm_y"] - 50.0)) < 0).astype(np.int8)
    df_xgot["gm_z_per_dist"] = df_xgot["gm_z"] / np.maximum(df_xgot["distance_to_goal"], 1.0)
    # Recompute xGOT-specific as-of Kalman league on-target conversion prior!
    df_xgot["league_base_logit_asof"] = compute_kalman_league_prior(df_xgot, p_global=0.322, half_life_days=365.0, prior_w=300.0)
    print(f"Loaded clean xGOT dataset: {len(df_xgot):,d} on-target shots (2021+)", flush=True)

    # Feature lists
    XG_BASE42 = [
        "x", "y", "distance_to_goal", "angle_to_goal", "in_penalty_area", "in_six_yard_box",
        "is_header", "is_right_foot", "is_left_foot", "is_open_play", "is_set_piece", "is_corner",
        "season_num", "q23", "q215", "q154", "rebound", "has_assist",
        "a2", "a4", "a195", "a155", "a156", "a168", "a1", "a5", "a6", "a107", "a_len", "a_x", "a_y",
        "poss_secs", "poss_passes", "score_diff", "minute", "foot_share",
        "assist_dx", "assist_abs_dy", "assist_dist_to_goal", "assist_angle_change", "is_cutback_geom", "poss_tempo",
    ]
    # Forensically verified stationary, leak-free Tier 1 features (15 features):
    # - EXCLUDES time_since_assist / pass_speed / prev_ev_dt / prev_shot_dt (2021-2024 Opta +0.30s goal-clock artifact)
    # - EXCLUDES carry_dist / carry_dx / carry_abs_dy (Opta 2025-26 auto-snapping of assist end_x==shot_x: 4.9% -> 41.6%)
    TIER1_15 = [
        "q328",
        "opp_last_x", "opp_last_y", "regain_dist_to_goal", "high_press_regain",
        "poss_prog_x", "poss_speed_x",
        "prev_shot_dist", "prev_shot_was_saved", "prev_shot_was_blocked",
        "prev_shot_was_post", "prev_shot_same_team",
        "prev_ev_same_player", "prev_ev_was_takeon", "n_takeons_poss",
    ]
    XGOT_POST7 = ["gm_y", "gm_z", "dist_to_near_post", "dist_to_top_corner", "gm_y_abs", "shot_across_goal", "gm_z_per_dist"]
    XGOT_BASE49 = XG_BASE42 + XGOT_POST7

    # Save aligned parquets for RTX 5070 Transformer script!
    xg_v7_all = [c if c != "foot_share" else "foot_share_eb" for c in (XG_BASE42 + TIER1_15)] + ["league_base_logit_asof"]
    xgot_v5_all = xg_v7_all + XGOT_POST7
    with open(os.path.join(V7_DIR, "xg_v7_feature_lists.json"), "w") as f:
        json.dump({"XG_BASE42": XG_BASE42, "TIER1_15": TIER1_15, "V7_ALL": xg_v7_all, "XGOT_V5_ALL": xgot_v5_all}, f, indent=2)

    xg_save_cols = list(dict.fromkeys(["match_id", "event_id", "season_num", "goal"] + xg_v7_all))
    xgot_save_cols = list(dict.fromkeys(["match_id", "event_id", "season_num", "goal"] + xgot_v5_all))
    df_xg[xg_save_cols].to_parquet(os.path.join(V7_DIR, "xg_v7_aligned.parquet"), index=False)
    df_xgot[xgot_save_cols].to_parquet(os.path.join(V7_DIR, "xgot_v5_aligned.parquet"), index=False)
    print("Saved clean stationary xg_v7_aligned.parquet & xgot_v5_aligned.parquet for Transformer!", flush=True)

    # Run Tier 1+2+3 Benchmarks on BOTH xG and xGOT!
    mono_xg = {"distance_to_goal": -1, "angle_to_goal": 1}
    mono_xgot = {"distance_to_goal": -1, "angle_to_goal": 1, "dist_to_near_post": -1}

    res_xg = run_benchmark("xg", df_xg, XG_BASE42, TIER1_15, mono_xg)
    res_xgot = run_benchmark("xgot", df_xgot, XGOT_BASE49, TIER1_15, mono_xgot)

    with open(os.path.join(V7_DIR, "tier123_benchmark_summary.json"), "w") as f:
        json.dump({"xg": res_xg, "xgot": res_xgot}, f, indent=2)
    print(f"\nALL TIER 1+2+3 BENCHMARKS COMPLETE in {(time.time()-t0)/60:.2f} min!", flush=True)


if __name__ == "__main__":
    main()
