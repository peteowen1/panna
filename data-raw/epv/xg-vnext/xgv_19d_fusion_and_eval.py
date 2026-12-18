"""
xG / xGOT Next-Wave Step 19d: Multi-Family GBDT + RTX 5070 PossSeqEncoder Fusion & Paired Bootstrap Audit.
===========================================================================================================
Joins validation & strict out-of-time holdout predictions (2025-26 & 2026-27) from:
  - Baseline leak-free model (xg_model_v6_nobc / xgot_model_v4_nobc)
  - Tier 1+2+3 XGBoost d6, XGBoost d4, CatBoost Oblivious d6, LightGBM
  - Tier 4 RTX 5070 PossSeqEncoder Pre-Shot Possession Sequence Transformer

Fits blend weights STRICTLY on `val` (<= 2024-25), evaluates blind on `2025-26` & `2026-27`,
and computes paired match-cluster bootstrap 95% CIs + p-values for every upgrade vs baseline.
"""

import json
import os
import numpy as np
import pandas as pd
from scipy.optimize import minimize

XG_CACHE = r"C:\dev\pannaverse\panna\data-raw\cache\epv\xg-vnext"
V7_DIR = os.path.join(XG_CACHE, "v7_nextwave")


def logloss_vec(y, p):
    p = np.clip(p, 1e-6, 1.0 - 1e-6)
    return -(y * np.log(p) + (1.0 - y) * np.log(1.0 - p))


def logit_np(p):
    p = np.clip(p, 1e-6, 1.0 - 1e-6)
    return np.log(p / (1.0 - p))


def sigmoid_np(z):
    return 1.0 / (1.0 + np.exp(-np.clip(z, -20.0, 20.0)))


def auc_fast(y, p):
    order = np.argsort(p)
    y_s = y[order]
    n1 = float(y_s.sum())
    n0 = float(len(y_s) - n1)
    ranks = np.arange(1, len(y_s) + 1, dtype=np.float64)
    return float((ranks[y_s == 1].sum() - n1 * (n1 + 1) / 2.0) / (n1 * n0))


def paired_cluster_bootstrap(y, p_new, p_ref, match_ids, n_boot=1000, seed=2026):
    """Fast match-cluster bootstrap on Delta Log-Loss = LL(new) - LL(ref)."""
    ll_diff = logloss_vec(y, p_new) - logloss_vec(y, p_ref)
    df_m = pd.DataFrame({"m": match_ids, "d": ll_diff, "n": 1})
    g = df_m.groupby("m", sort=False).agg(sum_d=("d", "sum"), cnt=("n", "sum"))
    sd_arr = g["sum_d"].to_numpy(dtype=np.float64)
    cnt_arr = g["cnt"].to_numpy(dtype=np.float64)
    G = len(sd_arr)
    rng = np.random.default_rng(seed)
    idx = rng.integers(0, G, size=(n_boot, G))
    boot = sd_arr[idx].sum(axis=1) / cnt_arr[idx].sum(axis=1)
    obs = float(ll_diff.mean())
    ci_lo, ci_hi = float(np.percentile(boot, 2.5)), float(np.percentile(boot, 97.5))
    p_better = float((boot < 0).mean())
    return obs, ci_lo, ci_hi, p_better


def fit_logit_weights(y_val, logits_dict):
    names = list(logits_dict.keys())
    L = np.column_stack([logits_dict[k] for k in names]).astype(np.float64)
    yv = y_val.astype(np.float64)
    n = float(len(yv))

    def obj_and_grad(w):
        z = np.clip(L @ w, -20.0, 20.0)
        p = 1.0 / (1.0 + np.exp(-z))
        loss = float(-np.mean(yv * np.log(np.clip(p, 1e-7, 1.0 - 1e-7)) + (1.0 - yv) * np.log(np.clip(1.0 - p, 1e-7, 1.0 - 1e-7))))
        grad = (L.T @ (p - yv)) / n
        return loss, grad

    res = minimize(
        obj_and_grad, np.ones(len(names)) / len(names), jac=True, method="SLSQP",
        bounds=[(0.0, 1.0)] * len(names),
        constraints={"type": "eq", "fun": lambda w: np.sum(w) - 1.0, "jac": lambda w: np.ones(len(names))},
        options={"ftol": 1e-12, "maxiter": 200},
    )
    w = np.maximum(res.x, 0.0)
    w = w / np.sum(w)
    return dict(zip(names, [round(float(x), 4) for x in w]))


def eval_task(task: str):
    print(f"\n==================== {task.upper()} FULL FUSION & BOOTSTRAP AUDIT ====================")
    splits = {}
    for sp in ["val", "te26", "te27"]:
        g = pd.read_parquet(os.path.join(V7_DIR, f"{task}_gbdt_{sp}.parquet"))
        t = pd.read_parquet(os.path.join(V7_DIR, f"{task}_transformer_{sp}.parquet"))
        m = g.merge(t, on=["match_id", "event_id"], how="inner")
        splits[sp] = m

    val = splits["val"]
    te26 = splits["te26"]
    te27 = splits["te27"]

    # Fit optimal logit blends strictly on val
    def get_logits(df):
        return {
            "xgb_d6": logit_np(df["p_xgb_d6"].to_numpy()),
            "xgb_d4": logit_np(df["p_xgb_d4"].to_numpy()),
            "catboost": logit_np(df["p_catboost"].to_numpy()),
            "lightgbm": logit_np(df["p_lightgbm"].to_numpy()),
            "transformer": df["seq_logit"].to_numpy(dtype=np.float64),
        }

    L_val = get_logits(val)
    y_val = val["goal"].to_numpy()
    w_r = fit_logit_weights(y_val, {k: L_val[k] for k in ["xgb_d6", "xgb_d4"]})
    w_gbdt = fit_logit_weights(y_val, {k: L_val[k] for k in ["xgb_d6", "xgb_d4", "catboost", "lightgbm"]})
    w_xgb_tr = fit_logit_weights(y_val, {k: L_val[k] for k in ["xgb_d6", "transformer"]})
    w_all = fit_logit_weights(y_val, L_val)

    print(f"  Val-tuned weights (XGB+CatBoost+LGB):        {w_gbdt}")
    print(f"  Val-tuned weights (XGB d6 + Transformer):    {w_xgb_tr}")
    print(f"  Val-tuned weights (All GBDT + Transformer):  {w_all}")

    out_rows = []
    for sp_name, df in [("2025-26", te26), ("2026-27", te27)]:
        y = df["goal"].to_numpy()
        mids = df["match_id"].to_numpy()
        L = get_logits(df)
        p_base = df["p_base"].to_numpy()

        cands = [
            ("0. Baseline (v6_nobc / v4_nobc)", p_base),
            ("1. XGB d6 (Tier 1+2+3)", df["p_xgb_d6"].to_numpy()),
            ("2. CatBoost Oblivious d6", df["p_catboost"].to_numpy()),
            ("3. LightGBM (L63)", df["p_lightgbm"].to_numpy()),
            ("4. PossSeqEncoder Transformer (RTX 5070)", sigmoid_np(L["transformer"])),
            ("5. Pure-R Blend (XGB d6 + d4)", sigmoid_np(sum(w_r[k] * L[k] for k in w_r))),
            ("6. 3-Family GBDT Blend (XGB+CB+LGB)", sigmoid_np(sum(w_gbdt[k] * L[k] for k in w_gbdt))),
            ("7. XGB d6 + PossSeqEncoder Blend", sigmoid_np(sum(w_xgb_tr[k] * L[k] for k in w_xgb_tr))),
            ("8. Full Fusion (3-GBDT + PossSeqEncoder)", sigmoid_np(sum(w_all[k] * L[k] for k in w_all))),
        ]
        print(f"\n--- {task.upper()} Holdout {sp_name} (n={len(y):,d}, goals={int(y.sum()):,d}) ---")
        p_gbdt_ref = cands[6][1]
        for label, p in cands:
            ll = float(logloss_vec(y, p).mean())
            auc = auc_fast(y, p)
            cal = float(y.sum() / p.sum())
            d_base, lo, hi, pb = paired_cluster_bootstrap(y, p, p_base, mids, n_boot=1000)
            extra = ""
            if label.startswith("8."):
                d_tr, lo_t, hi_t, pb_t = paired_cluster_bootstrap(y, p, p_gbdt_ref, mids, n_boot=1000)
                extra = f" | vs 3-GBDT: {d_tr:+.5f} [{lo_t:+.5f}, {hi_t:+.5f}] p_better={pb_t*100:.1f}%"
            print(f"  {label:42s} | LL={ll:.5f} ({d_base:+.5f} [{lo:+.5f},{hi:+.5f}] p={pb*100:5.1f}%) | AUC={auc:.4f} | cal={cal:.4f}{extra}")
            out_rows.append({
                "task": task, "split": sp_name, "model": label, "n": int(len(y)),
                "ll": round(ll, 5), "delta_vs_base": round(d_base, 5),
                "ci_lo": round(lo, 5), "ci_hi": round(hi, 5), "p_better": round(pb, 4),
                "auc": round(auc, 5), "cal": round(cal, 4),
            })

    return {"weights_gbdt": w_gbdt, "weights_xgb_tr": w_xgb_tr, "weights_all": w_all, "rows": out_rows}


def main():
    summary = {
        "xg": eval_task("xg"),
        "xgot": eval_task("xgot"),
    }
    with open(os.path.join(V7_DIR, "fusion_audit_summary.json"), "w") as f:
        json.dump(summary, f, indent=2)
    print("\nSAVED fusion_audit_summary.json cleanly!")


if __name__ == "__main__":
    main()
