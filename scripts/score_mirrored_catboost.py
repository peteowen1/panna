"""Optional Mirrored 3-Seed CatBoost 1X2 Scorer for panna live match predictions.

Loads exported 3-seed CatBoost oblivious-tree models (panna_mirrored_cb_s11/22/33.cbm)
and exact standardization metadata (panna_mirrored_cb_meta.json), constructs both
original (+1) and exact home/away mirrored (-1) feature matrices, and outputs
symmetry-averaged 1X2 probabilities (cb_H, cb_D, cb_A) per match.

Verified OOS on locked 2025-26 Euro-10 (n = 3,457):
  75% mirrored Elastic-Net + 25% Mirrored CatBoost = 0.988187 LL
  (-0.000834 vs v7 p=0.0080, -0.000578 vs exp13 champion p=0.0280).
"""

from __future__ import annotations

import argparse
import json
from pathlib import Path
import numpy as np
import pandas as pd
from catboost import CatBoostClassifier


def build_mirrored_pair(df: pd.DataFrame, meta: dict) -> tuple[np.ndarray, np.ndarray]:
    cols = meta["cols_ord"]
    mu = np.asarray(meta["mean"], dtype=np.float64)
    sd = np.asarray(meta["sd"], dtype=np.float64)
    sd = np.where(np.isfinite(sd) & (sd > 1e-8), sd, 1.0)
    nh = int(meta["n_home_pairs"])
    nd = int(meta["n_diff"])

    n = len(df)
    p = len(cols)
    M = np.empty((n, p), dtype=np.float64)
    for j, c in enumerate(cols):
        if c in df.columns:
            v = pd.to_numeric(df[c], errors="coerce").to_numpy(dtype=np.float64)
            v = np.where(np.isfinite(v), v, mu[j])
        else:
            v = np.full(n, mu[j], dtype=np.float64)
        M[:, j] = v

    M = np.clip((M - mu) / sd, -4.0, 4.0)
    M_sw = M.copy()
    if nh > 0:
        M_sw[:, :nh] = M[:, nh : 2 * nh]
        M_sw[:, nh : 2 * nh] = M[:, :nh]
    if nd > 0:
        M_sw[:, 2 * nh : 2 * nh + nd] = -M[:, 2 * nh : 2 * nh + nd]

    ones = np.ones((n, 1), dtype=np.float64)
    # Trailing 3 features: log baseline probabilities (orig: [H, D, A], mirrored: [A, D, H])
    p_cols = None
    for cand in (("base_H", "base_D", "base_A"), ("x_b60_H", "x_b60_D", "x_b60_A"), ("prob_H", "prob_D", "prob_A")):
        if all(c in df.columns for c in cand):
            p_cols = cand
            break
    if p_cols is None:
        raise ValueError("Input CSV must contain (base_H, base_D, base_A) or (x_b60_H, x_b60_D, x_b60_A)")
    bo = np.log(np.clip(df[list(p_cols)].apply(pd.to_numeric, errors="coerce").fillna(1.0 / 3.0).to_numpy(dtype=np.float64), 1e-6, 1.0 - 1e-6))
    bm = bo[:, [2, 1, 0]].copy()
    return (
        np.hstack([M, ones, bo]).astype(np.float32),
        np.hstack([M_sw, -ones, bm]).astype(np.float32),
    )


def score_df(df: pd.DataFrame, model_dir: Path) -> pd.DataFrame:
    meta_path = model_dir / "panna_mirrored_cb_meta.json"
    if not meta_path.exists():
        raise FileNotFoundError(f"Missing CatBoost metadata: {meta_path}")
    meta = json.loads(meta_path.read_text(encoding="utf-8"))

    model_paths = sorted(model_dir.glob("panna_mirrored_cb_s*.cbm"))
    if not model_paths:
        raise FileNotFoundError(f"No panna_mirrored_cb_s*.cbm weights in {model_dir}")

    X_orig, X_swap = build_mirrored_pair(df, meta)
    acc = np.zeros((len(df), 3), dtype=np.float64)
    for mp in model_paths:
        clf = CatBoostClassifier()
        clf.load_model(str(mp))
        p_o = clf.predict_proba(X_orig)
        p_s = clf.predict_proba(X_swap)
        # Class order: 0=H, 1=D, 2=A -> swap H and A on mirrored input
        acc += 0.5 * (p_o + p_s[:, [2, 1, 0]])
    acc /= len(model_paths)
    acc = np.clip(acc, 1e-6, 1.0 - 1e-6)
    acc /= acc.sum(axis=1, keepdims=True)

    out = pd.DataFrame({
        "match_id": df["match_id"].astype(str).to_numpy() if "match_id" in df.columns else np.arange(len(df)),
        "cb_H": acc[:, 0],
        "cb_D": acc[:, 1],
        "cb_A": acc[:, 2],
    })
    return out


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--in-csv", required=True)
    ap.add_argument("--out-csv", required=True)
    ap.add_argument("--model-dir", default=r"C:\dev\_model-backups\gpu_2026")
    args = ap.parse_args()

    df = pd.read_csv(args.in_csv, low_memory=False)
    out = score_df(df, Path(args.model_dir))
    out.to_csv(args.out_csv, index=False)


if __name__ == "__main__":
    main()
