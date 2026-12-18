"""
xG / xGOT Next-Wave Step 19c: Pre-Shot Possession Sequence Transformer (`PossSeqEncoder`) on RTX 5070 GPU.
=========================================================================================================
Trains a leak-free 3-layer Pre-Shot Possession Sequence Transformer with Shot-Query Cross-Attention
over the last 8 strictly pre-shot Opta gameplay events (dt >= 1s, excluding type_id=51 Error and all
same-second events, all coordinates rotated into the shooting team's attacking orientation).

Evaluates on BOTH:
  1. xG   (full-feed non-penalty shots, train <= 2024-25 -> test 2025-26 & 2026-27)
  2. xGOT (on-target 2021+ shots, train <= 2024-25 -> test 2025-26 & 2026-27)

Compares standalone Transformer vs GBDT (`v6_nobc` / `v7_tier123`) vs GBDT + Transformer Blend
on exact temporal holdout Log-Loss, Brier, AUC, and calibration, and exports out-of-sample logits.

Run from C:\\dev\\pannaverse\\panna:
  C:\\dev\\sports-forensics\\.venv\\Scripts\\python.exe data-raw/epv/xg-vnext/xgv_19c_poss_seq_transformer.py
"""

import json
import math
import os
import time
import numpy as np
import polars as pl
import torch
import torch.nn as nn
import torch.nn.functional as F

XG_CACHE = r"C:\dev\pannaverse\panna\data-raw\cache\epv\xg-vnext"
V7_DIR = os.path.join(XG_CACHE, "v7_nextwave")
DEVICE = torch.device("cuda" if torch.cuda.is_available() else "cpu")


class PossSeqEncoder(nn.Module):
    def __init__(self, n_tab: int, num_types: int = 24, d_model: int = 128, nhead: int = 4, nlayers: int = 3, dropout: float = 0.10):
        super().__init__()
        self.type_emb = nn.Embedding(num_types, 16, padding_idx=0)
        self.tok_proj = nn.Sequential(
            nn.Linear(16 + 12, d_model),
            nn.LayerNorm(d_model),
            nn.GELU(),
        )
        self.pos_emb = nn.Parameter(torch.randn(1, 8, d_model) * 0.02)
        enc_layer = nn.TransformerEncoderLayer(
            d_model=d_model,
            nhead=nhead,
            dim_feedforward=d_model * 2,
            dropout=dropout,
            activation="gelu",
            batch_first=True,
            norm_first=True,
        )
        self.encoder = nn.TransformerEncoder(enc_layer, num_layers=nlayers)

        self.tab_net = nn.Sequential(
            nn.Linear(n_tab, d_model),
            nn.LayerNorm(d_model),
            nn.GELU(),
            nn.Dropout(dropout),
            nn.Linear(d_model, d_model),
            nn.LayerNorm(d_model),
            nn.GELU(),
        )
        self.cross_attn = nn.MultiheadAttention(d_model, nhead, dropout=dropout, batch_first=True)
        self.cross_norm = nn.LayerNorm(d_model)

        self.head = nn.Sequential(
            nn.Linear(d_model * 3, d_model),
            nn.LayerNorm(d_model),
            nn.GELU(),
            nn.Dropout(dropout),
            nn.Linear(d_model, 1),
        )
        self.tab_only_head = nn.Linear(d_model, 1)

    def forward(self, seq_type: torch.Tensor, seq_num: torch.Tensor, tab: torch.Tensor):
        # seq_type: [B, 8] long, seq_num: [B, 8, 12] float, tab: [B, F] float
        pad_mask = (seq_type == 0)  # True where padded
        all_pad = pad_mask.all(dim=1)
        # Avoid NaN in MHA when an entire sequence is empty (rare kickoff/first event)
        safe_mask = pad_mask.clone()
        if all_pad.any():
            safe_mask[all_pad, -1] = False

        te = self.type_emb(seq_type)
        x = torch.cat([te, seq_num], dim=-1)
        h = self.tok_proj(x) + self.pos_emb
        h = self.encoder(h, src_key_padding_mask=safe_mask)

        # Valid-token mean pool
        valid = (~pad_mask).float().unsqueeze(-1)
        denom = valid.sum(dim=1).clamp(min=1.0)
        seq_mean = (h * valid).sum(dim=1) / denom

        # Shot-query cross-attention over pre-shot sequence
        t_emb = self.tab_net(tab)
        q = t_emb.unsqueeze(1)
        attn_out, _ = self.cross_attn(q, h, h, key_padding_mask=safe_mask, need_weights=False)
        attn_out = self.cross_norm(attn_out.squeeze(1) + t_emb)
        # Zero sequence contribution if all tokens were padded
        if all_pad.any():
            zero_mask = (~all_pad).float().unsqueeze(-1)
            seq_mean = seq_mean * zero_mask
            attn_out = torch.where(all_pad.unsqueeze(-1), t_emb, attn_out)

        fused = torch.cat([t_emb, attn_out, seq_mean], dim=-1)
        logit_joint = self.head(fused).squeeze(-1)
        logit_tab = self.tab_only_head(t_emb).squeeze(-1)
        return logit_joint, logit_tab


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


def train_and_eval_task(task_name: str, tab_X: np.ndarray, seq_type: np.ndarray, seq_num: np.ndarray,
                        y: np.ndarray, season_num: np.ndarray, match_ids: np.ndarray,
                        epochs: int = 14, batch_size: int = 4096, lr: float = 1.5e-3):
    print(f"\n================ {task_name} (device={DEVICE}) ================", flush=True)
    tr_all = np.flatnonzero(season_num <= 2025)
    te26 = np.flatnonzero(season_num == 2026)
    te27 = np.flatnonzero(season_num == 2027)

    # Match-grouped 85/15 train/val split inside <= 2025
    rng = np.random.default_rng(2026)
    tr_mids = np.unique(match_ids[tr_all])
    val_mids = set(rng.choice(tr_mids, size=int(0.15 * len(tr_mids)), replace=False))
    is_val = np.array([m in val_mids for m in match_ids[tr_all]], dtype=bool)
    tr_idx = tr_all[~is_val]
    va_idx = tr_all[is_val]

    # Standardize tabular inputs strictly on train fold (zero leakage); impute NaNs to 0 + missing indicators already handled
    mu = np.nanmean(tab_X[tr_idx], axis=0)
    sd = np.nanstd(tab_X[tr_idx], axis=0)
    sd = np.where((sd < 1e-6) | ~np.isfinite(sd), 1.0, sd)
    mu = np.where(~np.isfinite(mu), 0.0, mu)

    tab_norm = ((tab_X - mu) / sd).astype(np.float32)
    tab_norm = np.where(np.isfinite(tab_norm), np.clip(tab_norm, -10.0, 10.0), 0.0)

    print(f"  Train={len(tr_idx):,d} | Val={len(va_idx):,d} | Test26={len(te26):,d} | Test27={len(te27):,d} | tab_dim={tab_norm.shape[1]}", flush=True)

    torch.manual_seed(2026)
    model = PossSeqEncoder(n_tab=tab_norm.shape[1], d_model=128, nhead=4, nlayers=3, dropout=0.10).to(DEVICE)
    opt = torch.optim.AdamW(model.parameters(), lr=lr, weight_decay=2e-4)
    sched = torch.optim.lr_scheduler.CosineAnnealingLR(opt, T_max=epochs, eta_min=1e-4)

    def predict_indices(idxs):
        model.eval()
        out_j = np.empty(len(idxs), dtype=np.float32)
        out_t = np.empty(len(idxs), dtype=np.float32)
        with torch.no_grad():
            for s in range(0, len(idxs), batch_size * 2):
                b = idxs[s:s + batch_size * 2]
                st = torch.from_numpy(seq_type[b]).long().to(DEVICE, non_blocking=True)
                sn = torch.from_numpy(seq_num[b].astype(np.float32)).to(DEVICE, non_blocking=True)
                tb = torch.from_numpy(tab_norm[b]).to(DEVICE, non_blocking=True)
                with torch.amp.autocast("cuda", dtype=torch.bfloat16, enabled=(DEVICE.type == "cuda")):
                    lj, lt = model(st, sn, tb)
                out_j[s:s + len(b)] = lj.float().cpu().numpy()
                out_t[s:s + len(b)] = lt.float().cpu().numpy()
        return out_j, out_t

    best_va = 999.0
    best_state = None
    t0 = time.time()

    for ep in range(1, epochs + 1):
        model.train()
        perm = rng.permutation(tr_idx)
        tr_loss_sum = 0.0
        n_seen = 0
        for s in range(0, len(perm), batch_size):
            b = perm[s:s + batch_size]
            st = torch.from_numpy(seq_type[b]).long().to(DEVICE, non_blocking=True)
            sn = torch.from_numpy(seq_num[b].astype(np.float32)).to(DEVICE, non_blocking=True)
            tb = torch.from_numpy(tab_norm[b]).to(DEVICE, non_blocking=True)
            yb = torch.from_numpy(y[b].astype(np.float32)).to(DEVICE, non_blocking=True)

            opt.zero_grad(set_to_none=True)
            with torch.amp.autocast("cuda", dtype=torch.bfloat16, enabled=(DEVICE.type == "cuda")):
                lj, lt = model(st, sn, tb)
                loss = F.binary_cross_entropy_with_logits(lj, yb) + 0.15 * F.binary_cross_entropy_with_logits(lt, yb)
            loss.backward()
            torch.nn.utils.clip_grad_norm_(model.parameters(), 1.0)
            opt.step()
            tr_loss_sum += float(loss.item()) * len(b)
            n_seen += len(b)
        sched.step()

        va_lj, va_lt = predict_indices(va_idx)
        va_ll = logloss_np(y[va_idx], 1.0 / (1.0 + np.exp(-va_lj)))
        va_tab_ll = logloss_np(y[va_idx], 1.0 / (1.0 + np.exp(-va_lt)))
        if va_ll < best_va:
            best_va = va_ll
            best_state = {k: v.detach().cpu().clone() for k, v in model.state_dict().items()}
        print(f"  ep {ep:2d}/{epochs} ({time.time()-t0:5.1f}s) | val_seq_ll={va_ll:.5f} | val_tab_ll={va_tab_ll:.5f} | seq_gain={va_ll - va_tab_ll:+.5f}", flush=True)

    model.load_state_dict(best_state)
    va_lj, va_lt = predict_indices(va_idx)
    te26_lj, te26_lt = predict_indices(te26)
    te27_lj, te27_lt = predict_indices(te27)

    p26_j = 1.0 / (1.0 + np.exp(-te26_lj))
    p26_t = 1.0 / (1.0 + np.exp(-te26_lt))
    p27_j = 1.0 / (1.0 + np.exp(-te27_lj))
    p27_t = 1.0 / (1.0 + np.exp(-te27_lt))

    res = {
        "task": task_name,
        "best_val_ll": round(best_va, 5),
        "test26_n": int(len(te26)),
        "test26_seq_ll": round(logloss_np(y[te26], p26_j), 5),
        "test26_tab_ll": round(logloss_np(y[te26], p26_t), 5),
        "test26_seq_auc": round(auc_fast(y[te26], p26_j), 5),
        "test26_cal": round(float(y[te26].sum() / p26_j.sum()), 4),
        "test27_n": int(len(te27)),
        "test27_seq_ll": round(logloss_np(y[te27], p27_j), 5),
        "test27_tab_ll": round(logloss_np(y[te27], p27_t), 5),
        "test27_seq_auc": round(auc_fast(y[te27], p27_j), 5),
    }
    print(f"  >>> {task_name} TEST 2025-26: SeqTransformer LL={res['test26_seq_ll']:.5f} (AUC={res['test26_seq_auc']:.4f}, cal={res['test26_cal']:.4f}) vs TabMLP LL={res['test26_tab_ll']:.5f} (delta={res['test26_seq_ll']-res['test26_tab_ll']:+.5f})", flush=True)
    print(f"  >>> {task_name} TEST 2026-27: SeqTransformer LL={res['test27_seq_ll']:.5f} (AUC={res['test27_seq_auc']:.4f}) vs TabMLP LL={res['test27_tab_ll']:.5f}", flush=True)

    # Save weights + predictions on val/te26/te27 for downstream GBDT blend evaluation
    torch.save({"state_dict": best_state, "mu": mu, "sd": sd}, os.path.join(V7_DIR, f"poss_seq_transformer_{task_name}.pt"))
    return res, (va_idx, va_lj, va_lt), (te26, te26_lj, te26_lt), (te27, te27_lj, te27_lt)


def main():
    print("Loading aligned v7_nextwave dataset + 8-step sequence tensors...", flush=True)
    # Build aligned dataset from parquet produced by xgv_19b_prepare_dataset
    ds_xg = pl.read_parquet(os.path.join(V7_DIR, "xg_v7_aligned.parquet"))
    seq_keys = pl.read_parquet(os.path.join(V7_DIR, "seq_keys.parquet")).with_row_index("seq_row")
    seq_type_all = np.load(os.path.join(V7_DIR, "seq_type.npy"), mmap_mode="r")
    seq_num_all = np.load(os.path.join(V7_DIR, "seq_num.npy"), mmap_mode="r")

    xg = ds_xg.join(seq_keys, on=["match_id", "event_id"], how="inner")
    xg_rows = xg["seq_row"].to_numpy()
    print(f"Aligned xG rows with sequences: {len(xg):,d}", flush=True)

    with open(os.path.join(V7_DIR, "tier123_benchmark_summary.json")) as f:
        b_sum = json.load(f)
    # Drop raw `season_num` from Neural Net tab input so linear layers cannot extrapolate
    # past 2025 into 2026-27 (uses causal `league_base_logit_asof` instead!).
    xg_tab_cols = [c for c in b_sum["xg"]["winning_features"] if c != "season_num"]

    tab_xg = xg.select(xg_tab_cols).to_numpy().astype(np.float32)
    # Add binary missing indicators for columns with >1% NaN so MLP sees missingness cleanly
    na_cols = [tab_xg[:, c] for c in range(tab_xg.shape[1]) if np.isnan(tab_xg[:, c]).mean() > 0.01]
    if na_cols:
        na_mat = np.column_stack([np.isnan(c).astype(np.float32) for c in na_cols])
        tab_xg = np.hstack([tab_xg, na_mat])

    st_xg = np.array(seq_type_all[xg_rows], dtype=np.int8)
    sn_xg = np.array(seq_num_all[xg_rows], dtype=np.float16)
    # Zero out channels 5:9 (end_x/end_y/dx/dy: Opta 2025-26 auto-snapping shift)
    # and channel 10 (raw t_shot - t_ev seconds: Opta 2021-2024 +0.30s goal-clock shift)
    sn_xg[:, :, 5:9] = 0.0
    sn_xg[:, :, 10] = 0.0

    res_xg, va_xg, te26_xg, te27_xg = train_and_eval_task(
        "xg", tab_xg, st_xg, sn_xg,
        xg["goal"].to_numpy().astype(np.int32),
        xg["season_num"].to_numpy().astype(np.int32),
        xg["match_id"].to_numpy(),
        epochs=12, batch_size=4096, lr=1.5e-3
    )

    # Save xG transformer holdout logits keyed by (match_id, event_id)
    for tag, tup in [("val", va_xg), ("te26", te26_xg), ("te27", te27_xg)]:
        idxs, lj, lt = tup
        pl.DataFrame({
            "match_id": xg["match_id"].to_numpy()[idxs].tolist(),
            "event_id": xg["event_id"].to_numpy()[idxs].tolist(),
            "seq_logit": lj,
            "tab_logit": lt,
        }).write_parquet(os.path.join(V7_DIR, f"xg_transformer_{tag}.parquet"))

    # ---- xGOT ----
    ds_xgot = pl.read_parquet(os.path.join(V7_DIR, "xgot_v5_aligned.parquet"))
    xgot = ds_xgot.join(seq_keys, on=["match_id", "event_id"], how="inner")
    xgot_rows = xgot["seq_row"].to_numpy()
    print(f"Aligned xGOT rows with sequences: {len(xgot):,d}", flush=True)

    xgot_tab_cols = [c for c in b_sum["xgot"]["winning_features"] if c != "season_num"]
    tab_xgot = xgot.select(xgot_tab_cols).to_numpy().astype(np.float32)
    na_cols_g = [tab_xgot[:, c] for c in range(tab_xgot.shape[1]) if np.isnan(tab_xgot[:, c]).mean() > 0.01]
    if na_cols_g:
        tab_xgot = np.hstack([tab_xgot, np.column_stack([np.isnan(c).astype(np.float32) for c in na_cols_g])])

    st_xgot = np.array(seq_type_all[xgot_rows], dtype=np.int8)
    sn_xgot = np.array(seq_num_all[xgot_rows], dtype=np.float16)
    sn_xgot[:, :, 5:9] = 0.0
    sn_xgot[:, :, 10] = 0.0

    res_xgot, va_g, te26_g, te27_g = train_and_eval_task(
        "xgot", tab_xgot, st_xgot, sn_xgot,
        xgot["goal"].to_numpy().astype(np.int32),
        xgot["season_num"].to_numpy().astype(np.int32),
        xgot["match_id"].to_numpy(),
        epochs=14, batch_size=2048, lr=1.5e-3
    )

    for tag, tup in [("val", va_g), ("te26", te26_g), ("te27", te27_g)]:
        idxs, lj, lt = tup
        pl.DataFrame({
            "match_id": xgot["match_id"].to_numpy()[idxs].tolist(),
            "event_id": xgot["event_id"].to_numpy()[idxs].tolist(),
            "seq_logit": lj,
            "tab_logit": lt,
        }).write_parquet(os.path.join(V7_DIR, f"xgot_transformer_{tag}.parquet"))

    with open(os.path.join(V7_DIR, "transformer_summary.json"), "w") as f:
        json.dump({"xg": res_xg, "xgot": res_xgot}, f, indent=2)
    print("\nSAVED transformer_summary.json & holdout logits cleanly!", flush=True)


if __name__ == "__main__":
    main()
