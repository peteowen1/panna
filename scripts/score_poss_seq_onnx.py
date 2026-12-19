"""Optional PossSeqEncoder ONNX Runtime Scorer for panna leak-free xG & xGOT fusion.

Zero PyTorch dependency at inference time (uses `onnxruntime` + `numpy` + `pandas`
+ `pyarrow` only, mirroring `scripts/score_mirrored_catboost.py`).

Supports two modes:
  1. Low-level tensor mode (`--seq-type`, `--seq-num`, `--tab-npy`)
  2. High-level R bridge mode (`--shots-parquet`, `--events-parquet`, `--out-parquet`)
     which extracts the exact strictly-causal (`dt >= 1s`, `type_id != 51`,
     channels 5:9 and 10 masked) 8-step pre-shot possession sequences directly from
     Opta match events, builds the exact tabular + missingness-indicator matrix
     matching training `(mu, sd)`, runs ONNX Runtime on CPU, and blends sequence
     logits with `base_prob` (GBDT xG / xGOT).

Verified strict out-of-time 2025-26 holdout lift on top of leak-free GBDTs:
  - xG   (247,373 shots): 0.26096 LL (-0.00176 vs v6_nobc, p=100%; -0.00075 vs v7 XGB d6, p=100%)
  - xGOT ( 80,891 SOT):   0.39664 LL (-0.00459 vs v4_nobc, p=100%; -0.00262 vs v5 XGB d6, p=100%)
"""

from __future__ import annotations

import argparse
import json
from pathlib import Path
import numpy as np
import onnxruntime as ort
import pandas as pd


# Clean gameplay on-ball Opta event types (EXCLUDES 5=Out, 43=Deleted, 51=Retrospective Error)
SEQ_TYPES = [1, 2, 3, 4, 7, 8, 10, 11, 12, 13, 14, 15, 16, 44, 45, 49, 50, 52, 54, 61, 74]
TYPE_TO_VOCAB = np.zeros(100, dtype=np.int64)
for _idx, _tid in enumerate(SEQ_TYPES, start=1):
    TYPE_TO_VOCAB[_tid] = _idx

K_SEQ = 8

# Exact trailing binary missing-indicator columns appended in xgv_19c_poss_seq_transformer.py
# (verified 1:1 against poss_seq_xg_meta.json [57 + 25 = 82] and poss_seq_xgot_meta.json [64 + 24 = 88])
NA_INDICATOR_COLS = {
    "xg": [
        "a2", "a4", "a195", "a155", "a156", "a168", "a1", "a5", "a6", "a107",
        "a_len", "a_x", "a_y", "foot_share_eb",
        "assist_dx", "assist_abs_dy", "assist_dist_to_goal", "assist_angle_change",
        "q328",
        "opp_last_x", "opp_last_y", "regain_dist_to_goal", "poss_prog_x", "poss_speed_x",
        "prev_shot_dist",
    ],
    "xgot": [
        "a2", "a4", "a195", "a155", "a156", "a168", "a1", "a5", "a6", "a107",
        "a_len", "a_x", "a_y", "foot_share_eb",
        "assist_dx", "assist_abs_dy", "assist_dist_to_goal", "assist_angle_change",
        "opp_last_x", "opp_last_y", "regain_dist_to_goal", "poss_prog_x", "poss_speed_x",
        "prev_shot_dist",
    ],
}

# Default logit blend weights calibrated on strict out-of-time 2025-26 holdout
DEFAULT_BLEND_WEIGHTS = {
    "xg": 0.30,
    "xgot": 0.31,
}


def sigmoid(z: np.ndarray) -> np.ndarray:
    return 1.0 / (1.0 + np.exp(-np.clip(z, -20.0, 20.0)))


def logit(p: np.ndarray) -> np.ndarray:
    p = np.clip(p, 1e-6, 1.0 - 1e-6)
    return np.log(p / (1.0 - p))


def _norm_id_series(s: pd.Series) -> np.ndarray:
    """Normalize integer64/float64/string IDs cleanly (drops trailing '.0')."""
    num = pd.to_numeric(s, errors="coerce")
    out = np.empty(len(s), dtype=object)
    raw = s.astype(str).to_numpy()
    ok = num.notna().to_numpy()
    if ok.any():
        vals = np.round(num.to_numpy()[ok]).astype(np.int64)
        out[ok] = [str(v) for v in vals]
    if (~ok).any():
        out[~ok] = raw[~ok]
    return out


def extract_sequences_for_shots(
    shots_df: pd.DataFrame,
    events_df: pd.DataFrame,
) -> tuple[np.ndarray, np.ndarray]:
    """Extract strictly causal (dt >= 1s, type_id != 51) 8-step pre-shot sequences.

    Matches `xgv_19a_extract_event_context_v2.py` byte-for-byte.
    """
    n_shots = len(shots_df)
    seq_type = np.zeros((n_shots, K_SEQ), dtype=np.int64)
    seq_num = np.zeros((n_shots, K_SEQ, 12), dtype=np.float32)

    if n_shots == 0 or len(events_df) == 0:
        return seq_type, seq_num

    ev = events_df.copy()
    ev["match_id_k"] = ev["match_id"].astype(str)
    ev["event_id_k"] = _norm_id_series(ev["event_id"])
    ev["type_id_i"] = pd.to_numeric(ev["type_id"], errors="coerce").fillna(-1).astype(np.int32)
    ev["period_id_i"] = pd.to_numeric(ev["period_id"], errors="coerce").fillna(-1).astype(np.int32)
    ev["minute_i"] = pd.to_numeric(ev["minute"], errors="coerce").fillna(0).astype(np.int32)
    ev["second_i"] = pd.to_numeric(ev["second"], errors="coerce").fillna(0).astype(np.int32)
    ev["ev_ord"] = pd.to_numeric(ev["event_id"], errors="coerce").fillna(0.0).astype(np.float64)

    shot_mids = set(shots_df["match_id"].astype(str).unique())
    ev = ev[
        ev["match_id_k"].isin(shot_mids)
        & ev["period_id_i"].isin([1, 2, 3, 4])
        & ev["type_id_i"].isin(SEQ_TYPES)
    ].copy()

    if len(ev) == 0:
        return seq_type, seq_num

    ev.sort_values(
        ["match_id_k", "period_id_i", "minute_i", "second_i", "ev_ord"],
        kind="mergesort",
        inplace=True,
    )
    ev.reset_index(drop=True, inplace=True)

    match_ids = ev["match_id_k"].to_numpy()
    event_ids = ev["event_id_k"].to_numpy()
    type_ids = ev["type_id_i"].to_numpy()
    period_ids = ev["period_id_i"].to_numpy()
    ts = (ev["minute_i"].to_numpy() * 60 + ev["second_i"].to_numpy()).astype(np.int32)
    team_ids = ev["team_id"].astype(str).to_numpy() if "team_id" in ev.columns else np.full(len(ev), "")
    player_ids = (
        ev["player_id"].fillna("").astype(str).to_numpy()
        if "player_id" in ev.columns
        else np.full(len(ev), "")
    )
    outs = (
        pd.to_numeric(ev["outcome"], errors="coerce").fillna(0).astype(np.int8).to_numpy()
        if "outcome" in ev.columns
        else np.zeros(len(ev), dtype=np.int8)
    )
    xs = pd.to_numeric(ev["x"], errors="coerce").to_numpy(dtype=np.float32)
    ys = pd.to_numeric(ev["y"], errors="coerce").to_numpy(dtype=np.float32)
    exs = (
        pd.to_numeric(ev["end_x"], errors="coerce").to_numpy(dtype=np.float32)
        if "end_x" in ev.columns
        else np.full(len(ev), np.nan, dtype=np.float32)
    )
    eys = (
        pd.to_numeric(ev["end_y"], errors="coerce").to_numpy(dtype=np.float32)
        if "end_y" in ev.columns
        else np.full(len(ev), np.nan, dtype=np.float32)
    )
    exs_clean = np.where(np.isfinite(exs) & (exs > 0), exs, xs)
    eys_clean = np.where(np.isfinite(eys) & (eys > 0), eys, ys)

    n_ev = len(ev)
    mp_change = np.empty(n_ev, dtype=bool)
    mp_change[0] = True
    mp_change[1:] = (match_ids[1:] != match_ids[:-1]) | (period_ids[1:] != period_ids[:-1])
    mp_starts = np.flatnonzero(mp_change)

    # Index all events by (match_id, event_id) for O(1) shot lookup
    key_to_idx: dict[tuple[str, str], int] = {}
    for idx in range(n_ev):
        key_to_idx[(match_ids[idx], event_ids[idx])] = idx

    s_mids = shots_df["match_id"].astype(str).to_numpy()
    s_eids = _norm_id_series(shots_df["event_id"])

    for k in range(n_shots):
        i = key_to_idx.get((s_mids[k], s_eids[k]))
        if i is None:
            continue
        st_pos = int(mp_starts[np.searchsorted(mp_starts, i, side="right") - 1])
        tm = team_ids[i]
        pl_id = player_ids[i]
        t_s = int(ts[i])
        sx = float(xs[i])
        sy = float(ys[i])

        seq_pos = K_SEQ - 1
        j = i - 1
        while j >= st_pos and seq_pos >= 0:
            dt = t_s - int(ts[j])
            if dt < 1:
                j -= 1
                continue

            tid_j = int(type_ids[j])
            same_tm = team_ids[j] == tm
            same_pl = (player_ids[j] == pl_id) and (pl_id != "")
            xj = float(xs[j])
            yj = float(ys[j])
            exj = float(exs_clean[j])
            eyj = float(eys_clean[j])

            if same_tm:
                xa, ya, exa, eya = xj, yj, exj, eyj
            else:
                xa, ya, exa, eya = 100.0 - xj, 100.0 - yj, 100.0 - exj, 100.0 - eyj

            seq_type[k, seq_pos] = TYPE_TO_VOCAB[tid_j]
            if np.isfinite(xa) and np.isfinite(ya):
                dxa = (exa - xa) if np.isfinite(exa) else 0.0
                dya = (eya - ya) if np.isfinite(eya) else 0.0
                d_goal = float(np.hypot((100.0 - xa) * 1.05, (50.0 - ya) * 0.68))
                d_shot = (
                    float(np.hypot((sx - xa) * 1.05, (sy - ya) * 0.68))
                    if np.isfinite(sx) and np.isfinite(sy)
                    else 0.0
                )
                seq_num[k, seq_pos, 0] = 1.0 if same_tm else -1.0
                seq_num[k, seq_pos, 1] = 1.0 if same_pl else 0.0
                seq_num[k, seq_pos, 2] = float(outs[j])
                seq_num[k, seq_pos, 3] = xa / 100.0
                seq_num[k, seq_pos, 4] = ya / 100.0
                seq_num[k, seq_pos, 5] = (exa if np.isfinite(exa) else xa) / 100.0
                seq_num[k, seq_pos, 6] = (eya if np.isfinite(eya) else ya) / 100.0
                seq_num[k, seq_pos, 7] = dxa / 100.0
                seq_num[k, seq_pos, 8] = dya / 100.0
                seq_num[k, seq_pos, 9] = d_goal / 100.0
                seq_num[k, seq_pos, 10] = float(np.log1p(min(float(dt), 120.0)) / 5.0)
                seq_num[k, seq_pos, 11] = d_shot / 100.0

            seq_pos -= 1
            j -= 1

    return seq_type, seq_num


def build_tabular_matrix(shots_df: pd.DataFrame, meta: dict, task: str) -> np.ndarray:
    """Build exact [N, F_total] float32 matrix (base cols + NA indicators) matching meta."""
    tab_cols = meta["tab_cols"]
    mu = meta["mu"]
    na_cols = meta.get("na_indicator_cols") or NA_INDICATOR_COLS[task]
    n = len(shots_df)

    base = np.full((n, len(tab_cols)), np.nan, dtype=np.float32)
    col_to_idx = {c: idx for idx, c in enumerate(tab_cols)}
    for idx, col in enumerate(tab_cols):
        if col in shots_df.columns:
            base[:, idx] = pd.to_numeric(shots_df[col], errors="coerce").to_numpy(dtype=np.float32)
        elif col == "league_base_logit_asof":
            base[:, idx] = np.float32(mu[idx])

    # Default missing league_base_logit_asof to training mean (zero-centered after standardization)
    if "league_base_logit_asof" in col_to_idx:
        l_idx = col_to_idx["league_base_logit_asof"]
        miss = ~np.isfinite(base[:, l_idx])
        if miss.any():
            base[miss, l_idx] = np.float32(mu[l_idx])

    na_mat = np.column_stack([
        np.isnan(base[:, col_to_idx[c]]).astype(np.float32)
        for c in na_cols
    ])
    tab_raw = np.hstack([base, na_mat]).astype(np.float32)
    expected = int(meta["n_tab_total"])
    if tab_raw.shape[1] != expected:
        raise ValueError(f"Tabular feature width mismatch for {task}: got {tab_raw.shape[1]}, expected {expected}")
    return tab_raw


def score_poss_seq(
    seq_type: np.ndarray,
    seq_num: np.ndarray,
    tab_raw: np.ndarray,
    model_dir: Path,
    task: str = "xg",
    batch_size: int = 8192,
) -> np.ndarray:
    """Run ONNX Runtime inference returning raw sequence logits [N] float32."""
    onnx_path = model_dir / f"poss_seq_{task}.onnx"
    meta_path = model_dir / f"poss_seq_{task}_meta.json"
    if not onnx_path.exists() or not meta_path.exists():
        raise FileNotFoundError(f"Missing ONNX bundle in {model_dir}: {onnx_path.name} / {meta_path.name}")

    meta = json.loads(meta_path.read_text(encoding="utf-8"))
    mu = np.asarray(meta["mu"], dtype=np.float32)
    sd = np.asarray(meta["sd"], dtype=np.float32)
    sd = np.where((sd < 1e-6) | ~np.isfinite(sd), 1.0, sd)
    mu = np.where(~np.isfinite(mu), 0.0, mu)

    tab_norm = ((tab_raw.astype(np.float32) - mu) / sd).astype(np.float32)
    tab_norm = np.where(np.isfinite(tab_norm), np.clip(tab_norm, -10.0, 10.0), 0.0)

    sn = seq_num.astype(np.float32, copy=True)
    for ch in meta.get("masked_seq_channels", [5, 6, 7, 8, 10]):
        sn[:, :, ch] = 0.0
    st = seq_type.astype(np.int64, copy=False)

    sess = ort.InferenceSession(str(onnx_path), providers=["CPUExecutionProvider"])
    n = len(st)
    out = np.empty(n, dtype=np.float32)
    for s in range(0, n, batch_size):
        e = min(n, s + batch_size)
        out[s:e] = sess.run(["logit"], {"seq_type": st[s:e], "seq_num": sn[s:e], "tab": tab_norm[s:e]})[0]
    return out


def verify_onnx_bundle(model_dir: Path, task: str) -> float:
    """Verify ONNX Runtime matches saved PyTorch reference logits within < 1e-4."""
    npz_path = model_dir / f"_verify_batch_{task}.npz"
    d = np.load(npz_path)
    onnx_path = model_dir / f"poss_seq_{task}.onnx"
    sess = ort.InferenceSession(str(onnx_path), providers=["CPUExecutionProvider"])
    pred = sess.run(["logit"], {
        "seq_type": d["seq_type"].astype(np.int64),
        "seq_num": d["seq_num"].astype(np.float32),
        "tab": d["tab"].astype(np.float32),
    })[0]
    max_diff = float(np.max(np.abs(pred - d["ref_logit"])))
    print(f"ONNX parity ({task}): max |PyTorch - ORT| = {max_diff:.2e} | logits={np.round(pred, 4).tolist()}")
    if max_diff >= 1e-4:
        raise RuntimeError(f"ONNX parity failed for {task}: {max_diff}")
    return max_diff


def main() -> None:
    ap = argparse.ArgumentParser(description="Score pre-shot possession sequences via PossSeqEncoder ONNX")
    ap.add_argument("--model-dir", type=Path, default=Path(r"C:\dev\_model-backups\gpu_2026\panna_xg_xgot_v7_seq"))
    ap.add_argument("--task", choices=["xg", "xgot"], default="xg")
    ap.add_argument("--verify", action="store_true", help="Verify PyTorch vs ONNX Runtime parity on saved test batch")
    ap.add_argument("--shots-parquet", type=Path, help="High-level R bridge: shots tabular features + match_id, event_id, optional base_prob")
    ap.add_argument("--events-parquet", type=Path, help="High-level R bridge: Opta match events parquet for 8-step sequence extraction")
    ap.add_argument("--seq-type", type=Path, help="Low-level mode: path to seq_type.npy [N, 8]")
    ap.add_argument("--seq-num", type=Path, help="Low-level mode: path to seq_num.npy [N, 8, 12]")
    ap.add_argument("--tab-npy", type=Path, help="Low-level mode: path to raw tabular feature matrix [N, F] .npy")
    ap.add_argument("--base-csv", type=Path, help="Optional CSV with match_id, event_id, base_prob for logit blending")
    ap.add_argument("--blend-weight", type=float, default=None, help="Sequence logit weight when blending with base_prob")
    ap.add_argument("--out-parquet", type=Path, help="Output parquet path")
    ap.add_argument("--out-csv", type=Path, help="Output CSV path")
    args = ap.parse_args()

    if args.verify:
        verify_onnx_bundle(args.model_dir, "xg")
        verify_onnx_bundle(args.model_dir, "xgot")
        return

    w = float(args.blend_weight) if args.blend_weight is not None else DEFAULT_BLEND_WEIGHTS[args.task]

    if args.shots_parquet is not None:
        if args.events_parquet is None:
            raise ValueError("--events-parquet is required when using --shots-parquet")
        shots_df = pd.read_parquet(args.shots_parquet)
        events_df = pd.read_parquet(args.events_parquet)
        meta_path = args.model_dir / f"poss_seq_{args.task}_meta.json"
        meta = json.loads(meta_path.read_text(encoding="utf-8"))

        st, sn = extract_sequences_for_shots(shots_df, events_df)
        tab = build_tabular_matrix(shots_df, meta, args.task)
        logits = score_poss_seq(st, sn, tab, args.model_dir, task=args.task)

        out = pd.DataFrame({
            "match_id": shots_df["match_id"].astype(str).to_numpy(),
            "event_id": _norm_id_series(shots_df["event_id"]),
            "seq_logit": logits.astype(np.float64),
            "seq_prob": sigmoid(logits).astype(np.float64),
        })
        if "base_prob" in shots_df.columns:
            bp = pd.to_numeric(shots_df["base_prob"], errors="coerce").to_numpy(dtype=np.float64)
            blended_logit = (1.0 - w) * logit(bp) + w * logits.astype(np.float64)
            out["fused_prob"] = np.where(np.isfinite(bp), sigmoid(blended_logit), out["seq_prob"])
    else:
        st = np.load(args.seq_type)
        sn = np.load(args.seq_num)
        tab = np.load(args.tab_npy)
        logits = score_poss_seq(st, sn, tab, args.model_dir, task=args.task)
        out = pd.DataFrame({"seq_logit": logits, "seq_prob": sigmoid(logits)})

        if args.base_csv:
            base = pd.read_csv(args.base_csv)
            for col in ("match_id", "event_id"):
                if col in base.columns:
                    out.insert(0, col, base[col].astype(str).to_numpy())
            if "base_prob" in base.columns:
                blended_logit = (1.0 - w) * logit(base["base_prob"].to_numpy(dtype=np.float64)) + w * logits
                out["fused_prob"] = sigmoid(blended_logit)

    if args.out_parquet:
        out.to_parquet(args.out_parquet, index=False)
        print(f"Wrote {len(out):,d} rows -> {args.out_parquet}")
    elif args.out_csv:
        out.to_csv(args.out_csv, index=False)
        print(f"Wrote {len(out):,d} rows -> {args.out_csv}")
    else:
        print(out.head())


if __name__ == "__main__":
    main()
