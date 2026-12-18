"""
xG / xGOT Next-Wave Step 19a: Strictly Leak-Free Tier 1 Event Context + 8-Step Pre-Shot Sequences.
==================================================================================================
Single-pass Polars + NumPy parallel extractor across all 113 Opta `events_*.parquet` files.

Causality & Zero-Leakage Rules (forensically verified on events_EPL.parquet):
  1. Sequence tokens & immediate prior-event features require STRICT `t_ev < t_shot`
     (`dt >= 1s`) to eliminate Opta's same-second (`dt == 0`) outcome-paired events
     (e.g., `type_id == 10` Save at `dt == 0` has 0.02% goal rate; `type_id == 5` Out
     has 0.00% goal rate).
  2. `time_since_assist` is clamped to `max(dt, 1.0)` so trees cannot exploit Opta's
     `0s` vs `1s` goal-timestamping quirk (`0s` had 2.22% goal rate vs `8.33%` at `1s`).
  3. `type_id == 51` ("Error" leading to shot/goal) is EXCLUDED everywhere because it
     is a retrospective Opta human judgement tag (37.3% goal rate even at `dt == 2s`).
  4. All opponent coordinates are rotated into the shooting team's attacking orientation
     (`x_att = 100 - x`, `y_att = 100 - y`).

Outputs under `data-raw/cache/epv/xg-vnext/v7_nextwave/`:
  - `shot_context_v2.parquet`: 21 leak-free Tier 1 event-stream features keyed by (match_id, event_id)
  - `seq_keys.parquet`, `seq_type.npy` [N, 8] int8, `seq_num.npy` [N, 8, 12] float16

Usage:
  python data-raw/epv/xg-vnext/xgv_19a_extract_event_context_v2.py --smoke
  python data-raw/epv/xg-vnext/xgv_19a_extract_event_context_v2.py
"""

import argparse
from concurrent.futures import ProcessPoolExecutor
import glob
import os
import time
import numpy as np
import polars as pl

EVENTS_DIR = r"C:\dev\pannaverse\pannadata\data\opta\events_consolidated"
XG_CACHE = r"C:\dev\pannaverse\panna\data-raw\cache\epv\xg-vnext"
OUT_DIR = os.path.join(XG_CACHE, "v7_nextwave")
os.makedirs(OUT_DIR, exist_ok=True)

# Clean gameplay on-ball types (EXCLUDES 5=Out, 43=Deleted, 51=Retrospective Error, cards, subs)
SEQ_TYPES = [1, 2, 3, 4, 7, 8, 10, 11, 12, 13, 14, 15, 16, 44, 45, 49, 50, 52, 54, 61, 74]
TYPE_TO_VOCAB = np.zeros(100, dtype=np.int8)
for idx_v, tid in enumerate(SEQ_TYPES, start=1):
    TYPE_TO_VOCAB[tid] = idx_v

ONBALL_POSS_SET = {1, 3, 12, 13, 14, 15, 16, 61, 50}
SHOT_TYPES = {13, 14, 15, 16}
K_SEQ = 8


def process_one_file(args_tuple):
    fpath, target_match_ids = args_tuple
    t0 = time.time()
    df = pl.read_parquet(
        fpath,
        columns=[
            "match_id", "event_id", "type_id", "player_id", "team_id",
            "period_id", "minute", "second", "x", "y", "end_x", "end_y",
            "outcome", "qualifier_json"
        ],
    ).with_columns([
        pl.col("match_id").cast(pl.Utf8),
        pl.col("event_id").cast(pl.Int64, strict=False).cast(pl.Utf8).alias("event_id"),
        pl.col("type_id").cast(pl.Int32),
        pl.col("period_id").cast(pl.Int32),
        pl.col("minute").cast(pl.Int32),
        pl.col("second").cast(pl.Int32),
        pl.col("outcome").cast(pl.Int8).fill_null(0),
        pl.col("x").cast(pl.Float32).fill_null(np.nan),
        pl.col("y").cast(pl.Float32).fill_null(np.nan),
        pl.col("end_x").cast(pl.Float32).fill_null(np.nan),
        pl.col("end_y").cast(pl.Float32).fill_null(np.nan),
        pl.col("team_id").cast(pl.Utf8),
        pl.col("player_id").cast(pl.Utf8).fill_null(""),
        pl.col("event_id").cast(pl.Float64, strict=False).fill_null(0.0).alias("ev_ord"),
    ]).filter(
        pl.col("period_id").is_in([1, 2, 3, 4])
        & pl.col("type_id").is_in(SEQ_TYPES)
        & pl.col("match_id").is_in(target_match_ids)
    )

    if len(df) == 0:
        return None

    df = df.with_columns([
        (pl.col("minute") * 60 + pl.col("second")).alias("t"),
        ((pl.col("type_id") == 1) & pl.col("qualifier_json").str.contains('"210":', literal=True).fill_null(False)).alias("is_assist_pass"),
        ((pl.col("type_id") == 15) & pl.col("qualifier_json").str.contains('"82":', literal=True).fill_null(False)).alias("is_blocked_shot"),
    ]).drop("qualifier_json").sort(["match_id", "period_id", "minute", "second", "ev_ord"])

    match_ids = df["match_id"].to_numpy()
    event_ids = df["event_id"].to_numpy()
    type_ids = df["type_id"].to_numpy()
    team_ids = df["team_id"].to_numpy()
    player_ids = df["player_id"].to_numpy()
    period_ids = df["period_id"].to_numpy()
    ts = df["t"].to_numpy()
    xs = df["x"].to_numpy()
    ys = df["y"].to_numpy()
    exs = df["end_x"].to_numpy()
    eys = df["end_y"].to_numpy()
    outs = df["outcome"].to_numpy()
    is_ap = df["is_assist_pass"].to_numpy()
    is_blk = df["is_blocked_shot"].to_numpy()

    exs_clean = np.where(np.isfinite(exs) & (exs > 0), exs, xs)
    eys_clean = np.where(np.isfinite(eys) & (eys > 0), eys, ys)

    shot_mask = (type_ids == 13) | (type_ids == 14) | (type_ids == 15) | (type_ids == 16)
    shot_idxs = np.flatnonzero(shot_mask)
    if len(shot_idxs) == 0:
        return None

    n_out = len(shot_idxs)
    out_match = np.empty(n_out, dtype=object)
    out_event = np.empty(n_out, dtype=object)

    f_time_since_assist = np.full(n_out, np.nan, dtype=np.float32)
    f_carry_dist = np.full(n_out, np.nan, dtype=np.float32)
    f_carry_dx = np.full(n_out, np.nan, dtype=np.float32)
    f_carry_abs_dy = np.full(n_out, np.nan, dtype=np.float32)
    f_pass_speed = np.full(n_out, np.nan, dtype=np.float32)

    f_opp_last_x = np.full(n_out, np.nan, dtype=np.float32)
    f_opp_last_y = np.full(n_out, np.nan, dtype=np.float32)
    f_regain_dist = np.full(n_out, np.nan, dtype=np.float32)
    f_high_press = np.zeros(n_out, dtype=np.int8)
    f_poss_prog_x = np.full(n_out, np.nan, dtype=np.float32)
    f_poss_speed_x = np.full(n_out, np.nan, dtype=np.float32)

    f_prev_shot_dt = np.full(n_out, np.nan, dtype=np.float32)
    f_prev_shot_dist = np.full(n_out, np.nan, dtype=np.float32)
    f_prev_shot_saved = np.zeros(n_out, dtype=np.int8)
    f_prev_shot_blocked = np.zeros(n_out, dtype=np.int8)
    f_prev_shot_post = np.zeros(n_out, dtype=np.int8)
    f_prev_shot_same_team = np.zeros(n_out, dtype=np.int8)

    f_prev_ev_dt = np.full(n_out, np.nan, dtype=np.float32)
    f_prev_ev_same_player = np.zeros(n_out, dtype=np.int8)
    f_prev_ev_was_takeon = np.zeros(n_out, dtype=np.int8)
    f_n_takeons_poss = np.zeros(n_out, dtype=np.int16)

    seq_type = np.zeros((n_out, K_SEQ), dtype=np.int8)
    seq_num = np.zeros((n_out, K_SEQ, 12), dtype=np.float16)

    n_ev = len(match_ids)
    mp_change = np.empty(n_ev, dtype=bool)
    mp_change[0] = True
    mp_change[1:] = (match_ids[1:] != match_ids[:-1]) | (period_ids[1:] != period_ids[:-1])
    mp_starts = np.flatnonzero(mp_change)
    shot_mp_starts = mp_starts[np.searchsorted(mp_starts, shot_idxs, side="right") - 1]

    for k, i in enumerate(shot_idxs):
        st = int(shot_mp_starts[k])
        mid = match_ids[i]
        eid = event_ids[i]
        tm = team_ids[i]
        pl_id = player_ids[i]
        t_s = int(ts[i])
        sx = float(xs[i])
        sy = float(ys[i])

        out_match[k] = mid
        out_event[k] = eid

        # 1. Assist pass (type_id==1 & q210 by shooting team within 20s; clamp dt >= 1s to kill 0s Opta quirk!)
        j = i - 1
        while j >= st:
            dt = t_s - int(ts[j])
            if dt > 20:
                break
            if is_ap[j] and team_ids[j] == tm:
                a_ex = float(exs_clean[j])
                a_ey = float(eys_clean[j])
                a_sx = float(xs[j])
                a_sy = float(ys[j])
                if np.isfinite(a_ex) and np.isfinite(a_ey) and np.isfinite(sx) and np.isfinite(sy):
                    dt_clamped = max(float(dt), 1.0)
                    f_time_since_assist[k] = dt_clamped
                    cdx = sx - a_ex
                    cdy = abs(sy - a_ey)
                    f_carry_dx[k] = cdx
                    f_carry_abs_dy[k] = cdy
                    f_carry_dist[k] = float(np.hypot(cdx * 1.05, cdy * 0.68))
                    plen = float(np.hypot((a_ex - a_sx) * 1.05, (a_ey - a_sy) * 0.68))
                    f_pass_speed[k] = plen / dt_clamped
                break
            j -= 1

        # 2. Strictly earlier clock second (dt >= 1s) for sequence + regain + rebound + take-ons
        seq_pos = K_SEQ - 1
        found_prev_ev = False
        found_prev_shot = False
        found_opp = False
        n_takeons = 0

        j = i - 1
        while j >= st:
            dt = t_s - int(ts[j])
            if dt < 1:
                j -= 1
                continue

            tid_j = int(type_ids[j])
            same_tm = (team_ids[j] == tm)
            same_pl = (player_ids[j] == pl_id and pl_id != "")
            xj = float(xs[j])
            yj = float(ys[j])
            exj = float(exs_clean[j])
            eyj = float(eys_clean[j])

            if same_tm:
                xa, ya, exa, eya = xj, yj, exj, eyj
            else:
                xa, ya, exa, eya = 100.0 - xj, 100.0 - yj, 100.0 - exj, 100.0 - eyj

            if not found_prev_ev:
                found_prev_ev = True
                f_prev_ev_dt[k] = float(min(dt, 30))
                f_prev_ev_same_player[k] = 1 if same_pl else 0

            if dt <= 5 and tid_j == 3 and outs[j] == 1 and same_pl:
                f_prev_ev_was_takeon[k] = 1

            if not found_prev_shot and dt <= 8 and tid_j in SHOT_TYPES:
                found_prev_shot = True
                f_prev_shot_dt[k] = float(dt)
                if np.isfinite(xa) and np.isfinite(ya):
                    f_prev_shot_dist[k] = float(np.hypot((100.0 - xa) * 1.05, (50.0 - ya) * 0.68))
                f_prev_shot_same_team[k] = 1 if same_tm else 0
                if dt <= 5:
                    if tid_j == 15 and not is_blk[j]:
                        f_prev_shot_saved[k] = 1
                    elif tid_j == 15 and is_blk[j]:
                        f_prev_shot_blocked[k] = 1
                    elif tid_j == 14:
                        f_prev_shot_post[k] = 1

            if seq_pos >= 0:
                seq_type[k, seq_pos] = TYPE_TO_VOCAB[tid_j]
                if np.isfinite(xa) and np.isfinite(ya):
                    dxa = (exa - xa) if np.isfinite(exa) else 0.0
                    dya = (eya - ya) if np.isfinite(eya) else 0.0
                    d_goal = np.hypot((100.0 - xa) * 1.05, (50.0 - ya) * 0.68)
                    d_shot = np.hypot((sx - xa) * 1.05, (sy - ya) * 0.68) if np.isfinite(sx) else 0.0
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
                    seq_num[k, seq_pos, 10] = np.log1p(min(float(dt), 120.0)) / 5.0
                    seq_num[k, seq_pos, 11] = d_shot / 100.0
                seq_pos -= 1

            if not found_opp:
                if same_tm and tid_j == 3 and outs[j] == 1:
                    n_takeons += 1
                elif (not same_tm) and (tid_j in ONBALL_POSS_SET):
                    found_opp = True
                    f_n_takeons_poss[k] = n_takeons
                    if np.isfinite(xa) and np.isfinite(ya):
                        f_opp_last_x[k] = xa
                        f_opp_last_y[k] = ya
                        f_regain_dist[k] = float(np.hypot((100.0 - xa) * 1.05, (50.0 - ya) * 0.68))
                        if dt <= 6 and xa >= 70.0:
                            f_high_press[k] = 1
                        if np.isfinite(sx):
                            px = sx - xa
                            f_poss_prog_x[k] = px
                            f_poss_speed_x[k] = px / max(float(dt), 1.0)

            if seq_pos < 0 and found_opp and (found_prev_shot or dt > 8):
                break
            j -= 1

        if not found_opp:
            f_n_takeons_poss[k] = n_takeons

    ctx_df = pl.DataFrame({
        "match_id": out_match.tolist(),
        "event_id": out_event.tolist(),
        "time_since_assist": f_time_since_assist,
        "carry_dist": f_carry_dist,
        "carry_dx": f_carry_dx,
        "carry_abs_dy": f_carry_abs_dy,
        "pass_speed": f_pass_speed,
        "opp_last_x": f_opp_last_x,
        "opp_last_y": f_opp_last_y,
        "regain_dist_to_goal": f_regain_dist,
        "high_press_regain": f_high_press,
        "poss_prog_x": f_poss_prog_x,
        "poss_speed_x": f_poss_speed_x,
        "prev_shot_dt": f_prev_shot_dt,
        "prev_shot_dist": f_prev_shot_dist,
        "prev_shot_was_saved": f_prev_shot_saved,
        "prev_shot_was_blocked": f_prev_shot_blocked,
        "prev_shot_was_post": f_prev_shot_post,
        "prev_shot_same_team": f_prev_shot_same_team,
        "prev_ev_dt": f_prev_ev_dt,
        "prev_ev_same_player": f_prev_ev_same_player,
        "prev_ev_was_takeon": f_prev_ev_was_takeon,
        "n_takeons_poss": f_n_takeons_poss,
    }).with_columns(pl.col(pl.Float32).fill_nan(None))

    elapsed = time.time() - t0
    print(f"  {os.path.basename(fpath):42s} -> {n_out:7,d} shots in {elapsed:5.1f}s", flush=True)
    return ctx_df, seq_type, seq_num


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--smoke", action="store_true", help="Run on events_EPL.parquet only and print causality checks")
    ap.add_argument("--workers", type=int, default=6)
    args = ap.parse_args()

    t_all = time.time()
    print("Loading target match_ids from shot_features.parquet...", flush=True)
    sf = pl.read_parquet(
        os.path.join(XG_CACHE, "shot_features.parquet"),
        columns=["match_id", "event_id", "goal", "is_penalty", "season_num"]
    ).filter(pl.col("is_penalty") == 0).with_columns([
        pl.col("match_id").cast(pl.Utf8),
        pl.col("event_id").cast(pl.Utf8),
    ])
    target_match_ids = sf["match_id"].unique().to_list()
    print(f"Target non-penalty shots: {len(sf):,d} across {len(target_match_ids):,d} matches", flush=True)

    if args.smoke:
        files = [os.path.join(EVENTS_DIR, "events_EPL.parquet")]
    else:
        # Sort largest files first so worker pool stays perfectly balanced
        files = sorted(glob.glob(os.path.join(EVENTS_DIR, "events_*.parquet")), key=os.path.getsize, reverse=True)
    print(f"Scanning {len(files)} consolidated event file(s) with workers={args.workers}...", flush=True)

    ctx_parts = []
    type_parts = []
    num_parts = []
    if args.smoke or args.workers <= 1:
        for f in files:
            res = process_one_file((f, target_match_ids))
            if res is not None:
                ctx_parts.append(res[0])
                type_parts.append(res[1])
                num_parts.append(res[2])
    else:
        tasks = [(f, target_match_ids) for f in files]
        with ProcessPoolExecutor(max_workers=args.workers) as ex:
            for res in ex.map(process_one_file, tasks):
                if res is not None:
                    ctx_parts.append(res[0])
                    type_parts.append(res[1])
                    num_parts.append(res[2])

    ctx_all = pl.concat(ctx_parts, how="vertical")
    seq_type_all = np.concatenate(type_parts, axis=0)
    seq_num_all = np.concatenate(num_parts, axis=0)

    # Filter strictly to unique non-penalty keys in shot_features.parquet
    ctx_all = ctx_all.with_row_index("_row")
    sf_keys = sf.select(["match_id", "event_id"]).unique()
    matched = ctx_all.join(sf_keys, on=["match_id", "event_id"], how="inner").unique(subset=["match_id", "event_id"], keep="first")
    keep_rows = matched["_row"].to_numpy()
    ctx_all = matched.drop("_row")
    seq_type_all = seq_type_all[keep_rows]
    seq_num_all = seq_num_all[keep_rows]

    if args.smoke:
        chk = ctx_all.join(sf.select(["match_id", "event_id", "goal"]), on=["match_id", "event_id"], how="inner")
        print(f"\n=== SMOKE AUDIT (EPL: n={len(chk):,d}, goal_rate={chk['goal'].mean()*100:.2f}%) ===")
        for col in [c for c in ctx_all.columns if c not in ("match_id", "event_id")]:
            nn = chk[col].is_not_null().mean() * 100
            g1 = chk.filter(pl.col("goal") == 1)[col].mean()
            g0 = chk.filter(pl.col("goal") == 0)[col].mean()
            print(f"  {col:22s}: non-null={nn:5.1f}% | Goal={g1:7.3f} | NonGoal={g0:7.3f}")
        print(f"\nRightmost seq token non-pad: {100*(seq_type_all[:,-1] > 0).mean():.2f}%")
        print(f"seq_type={seq_type_all.shape} | seq_num={seq_num_all.shape}")
        return

    out_ctx = os.path.join(OUT_DIR, "shot_context_v2.parquet")
    out_keys = os.path.join(OUT_DIR, "seq_keys.parquet")
    out_st = os.path.join(OUT_DIR, "seq_type.npy")
    out_sn = os.path.join(OUT_DIR, "seq_num.npy")

    ctx_all.write_parquet(out_ctx)
    ctx_all.select(["match_id", "event_id"]).write_parquet(out_keys)
    np.save(out_st, seq_type_all)
    np.save(out_sn, seq_num_all)

    print(f"\nDONE in {(time.time() - t_all)/60:.2f} min! Saved {len(ctx_all):,d} unique non-penalty shots:", flush=True)
    print(f"  {out_ctx} ({os.path.getsize(out_ctx)/1e6:.1f} MB)")
    print(f"  {out_st} ({os.path.getsize(out_st)/1e6:.1f} MB)")
    print(f"  {out_sn} ({os.path.getsize(out_sn)/1e6:.1f} MB)")


if __name__ == "__main__":
    main()
