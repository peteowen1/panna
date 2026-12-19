"""Optional PossSeqEncoder ONNX Runtime Scorer for panna leak-free xG & xGOT fusion.

Zero PyTorch dependency at inference time (uses `onnxruntime` + `numpy` + `pandas` only,
mirroring `scripts/score_mirrored_catboost.py`).

Loads exported `poss_seq_{task}.onnx` + `poss_seq_{task}_meta.json` from `--model-dir`,
standardizes tabular inputs strictly using training-fold (mu, sd), enforces the exact
Opta causality masks (channels 5:9 `end_x/end_y/dx/dy` and channel 10 `dt` zeroed), and
outputs per-shot sequence logits & probabilities (`seq_logit`, `seq_prob`) plus optional
blended logit fusion with a base GBDT probability column (`base_prob`).

Verified strict out-of-time 2025-26 holdout lift on top of 3-family GBDT:
  - xG   (247,373 shots): 0.26097 LL (-0.00175 vs v6_nobc, p=100%; -0.00066 vs 3-GBDT, p=100%)
  - xGOT ( 80,891 SOT):   0.39664 LL (-0.00459 vs v4_nobc, p=100%; -0.00112 vs 3-GBDT, p=100%)
"""

from __future__ import annotations

import argparse
import json
from pathlib import Path
import numpy as np
import onnxruntime as ort
import pandas as pd


def sigmoid(z: np.ndarray) -> np.ndarray:
    return 1.0 / (1.0 + np.exp(-np.clip(z, -20.0, 20.0)))


def logit(p: np.ndarray) -> np.ndarray:
    p = np.clip(p, 1e-6, 1.0 - 1e-6)
    return np.log(p / (1.0 - p))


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
    ap.add_argument("--seq-type", type=Path, help="Path to seq_type.npy [N, 8]")
    ap.add_argument("--seq-num", type=Path, help="Path to seq_num.npy [N, 8, 12]")
    ap.add_argument("--tab-npy", type=Path, help="Path to raw tabular feature matrix [N, F] .npy")
    ap.add_argument("--base-csv", type=Path, help="Optional CSV with match_id, event_id, base_prob for logit blending")
    ap.add_argument("--blend-weight", type=float, default=0.35, help="Sequence logit weight when blending with base_prob")
    ap.add_argument("--out-csv", type=Path, help="Output CSV path")
    args = ap.parse_args()

    if args.verify:
        verify_onnx_bundle(args.model_dir, "xg")
        verify_onnx_bundle(args.model_dir, "xgot")
        return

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
            w = float(args.blend_weight)
            blended_logit = (1.0 - w) * logit(base["base_prob"].to_numpy(dtype=np.float64)) + w * logits
            out["fused_prob"] = sigmoid(blended_logit)

    if args.out_csv:
        out.to_csv(args.out_csv, index=False)
        print(f"Wrote {len(out):,d} rows -> {args.out_csv}")
    else:
        print(out.head())


if __name__ == "__main__":
    main()
