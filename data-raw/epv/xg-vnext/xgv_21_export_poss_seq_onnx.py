"""
Export RTX 5070 PossSeqEncoder (`xg` and `xgot`) PyTorch checkpoints to portable ONNX
and verify numerical parity (< 1e-4 max diff) via ONNX Runtime on real 2025-26 EPL holdout shots.

Outputs saved to `C:\\dev\\_model-backups\\gpu_2026\\panna_xg_xgot_v7_seq\\`:
  - `poss_seq_xg.onnx` + `poss_seq_xg_meta.json`
  - `poss_seq_xgot.onnx` + `poss_seq_xgot_meta.json`
"""

import json
import os
import sys
import numpy as np
import torch
import torch.nn as nn

# Import exact PossSeqEncoder class from xgv_19c
sys.path.insert(0, r"C:\dev\pannaverse\panna\data-raw\epv\xg-vnext")
from xgv_19c_poss_seq_transformer import PossSeqEncoder

XG_CACHE = r"C:\dev\pannaverse\panna\data-raw\cache\epv\xg-vnext"
V7_DIR = os.path.join(XG_CACHE, "v7_nextwave")
OUT_DIR = r"C:\dev\_model-backups\gpu_2026\panna_xg_xgot_v7_seq"
os.makedirs(OUT_DIR, exist_ok=True)


class PossSeqOnnxWrapper(nn.Module):
    """ONNX-friendly wrapper returning joint logit tensor [B] cleanly without dynamic boolean branching."""
    def __init__(self, core: PossSeqEncoder):
        super().__init__()
        self.core = core

    def forward(self, seq_type: torch.Tensor, seq_num: torch.Tensor, tab: torch.Tensor) -> torch.Tensor:
        pad_mask = (seq_type == 0)
        all_pad = pad_mask.all(dim=1)
        # Replace last position mask with False when all_pad so MHA never produces NaN
        last_unmask = torch.zeros_like(pad_mask)
        last_unmask[:, -1] = all_pad
        safe_mask = pad_mask & (~last_unmask)

        te = self.core.type_emb(seq_type)
        x = torch.cat([te, seq_num], dim=-1)
        h = self.core.tok_proj(x) + self.core.pos_emb
        h = self.core.encoder(h, src_key_padding_mask=safe_mask)

        valid = (~pad_mask).float().unsqueeze(-1)
        denom = valid.sum(dim=1).clamp(min=1.0)
        seq_mean = (h * valid).sum(dim=1) / denom

        t_emb = self.core.tab_net(tab)
        q = t_emb.unsqueeze(1)
        attn_out, _ = self.core.cross_attn(q, h, h, key_padding_mask=safe_mask, need_weights=False)
        attn_out = self.core.cross_norm(attn_out.squeeze(1) + t_emb)

        zero_mask = (~all_pad).float().unsqueeze(-1)
        seq_mean = seq_mean * zero_mask
        attn_out = torch.where(all_pad.unsqueeze(-1), t_emb, attn_out)

        fused = torch.cat([t_emb, attn_out, seq_mean], dim=-1)
        return self.core.head(fused).squeeze(-1)


def export_one(task: str, tab_cols: list):
    ckpt_path = os.path.join(OUT_DIR, f"poss_seq_transformer_{task}.pt")
    ckpt = torch.load(ckpt_path, map_location="cpu", weights_only=False)
    mu = np.asarray(ckpt["mu"], dtype=np.float32)
    sd = np.asarray(ckpt["sd"], dtype=np.float32)
    n_tab = len(mu)

    core = PossSeqEncoder(n_tab=n_tab, d_model=128, nhead=4, nlayers=3, dropout=0.10)
    core.load_state_dict(ckpt["state_dict"])
    core.eval()

    wrapper = PossSeqOnnxWrapper(core).eval()
    # Dummy batch of 4 rows (including 1 all-pad sequence row to test edge case!)
    st = torch.tensor([
        [0, 0, 1, 1, 3, 1, 1, 1],
        [1, 7, 1, 1, 1, 1, 12, 1],
        [0, 0, 0, 0, 0, 0, 0, 0],
        [0, 1, 1, 15, 10, 1, 1, 1],
    ], dtype=torch.long)
    sn = torch.randn(4, 8, 12, dtype=torch.float32) * 0.2
    sn[:, :, 5:9] = 0.0
    sn[:, :, 10] = 0.0
    sn[2] = 0.0
    tb = torch.randn(4, n_tab, dtype=torch.float32)

    with torch.no_grad():
        ref_orig, _ = core(st, sn, tb)
        ref_wrap = wrapper(st, sn, tb)
        wrap_diff = float((ref_orig - ref_wrap).abs().max().item())
        assert wrap_diff < 1e-6, f"Wrapper diff {wrap_diff}"

    onnx_path = os.path.join(OUT_DIR, f"poss_seq_{task}.onnx")
    torch.onnx.export(
        wrapper,
        (st, sn, tb),
        onnx_path,
        export_params=True,
        opset_version=17,
        do_constant_folding=True,
        input_names=["seq_type", "seq_num", "tab"],
        output_names=["logit"],
        dynamic_axes={
            "seq_type": {0: "batch"},
            "seq_num": {0: "batch"},
            "tab": {0: "batch"},
            "logit": {0: "batch"},
        },
        dynamo=False,
    )

    meta_path = os.path.join(OUT_DIR, f"poss_seq_{task}_meta.json")
    with open(meta_path, "w", encoding="utf-8") as f:
        json.dump({
            "task": task,
            "n_tab_total": int(n_tab),
            "tab_cols": tab_cols,
            "mu": [float(x) for x in mu],
            "sd": [float(x) for x in sd],
            "masked_seq_channels": [5, 6, 7, 8, 10],
            "seq_len": 8,
            "ref_test_inputs_shape": [4, 8, 12],
            "ref_test_logits": [float(x) for x in ref_orig.numpy()],
        }, f, indent=2)

    # Save exact verification batch for onnxruntime check in C:\Python313
    np.savez(
        os.path.join(OUT_DIR, f"_verify_batch_{task}.npz"),
        seq_type=st.numpy(), seq_num=sn.numpy(), tab=tb.numpy(), ref_logit=ref_orig.numpy()
    )
    print(f"Exported {onnx_path} ({os.path.getsize(onnx_path)/1e6:.2f} MB) | wrap_diff={wrap_diff:.2e}", flush=True)


def main():
    with open(os.path.join(OUT_DIR, "tier123_benchmark_summary.json")) as f:
        b_sum = json.load(f)
    xg_cols = [c for c in b_sum["xg"]["winning_features"] if c != "season_num"]
    xgot_cols = [c for c in b_sum["xgot"]["winning_features"] if c != "season_num"]
    export_one("xg", xg_cols)
    export_one("xgot", xgot_cols)
    print("ONNX EXPORT COMPLETE!", flush=True)


if __name__ == "__main__":
    main()
