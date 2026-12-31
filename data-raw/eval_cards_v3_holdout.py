"""Strictly Leak-Free Football Total Match Cards v3 Holdout Benchmark vs Betfair Closing & Opening.

Upgrades Total Match Cards v2 (`eval_cards_v2_holdout.py`) with 4 strictly-causal
(`< match_date`, zero odds input) mechanisms selected strictly on Tune (`date < 2025-07-01`):
  1. Bottom-Up Starting-XI Player Card & Foul Propensities (from Opta `opta_player_stats.parquet`
     warmed up from 2016-07-01, mirroring Player Cards v2 & Player Fouls):
       - T-60m Confirmed-XI: `xi_yc_sum_log`, `xi_ycf_sum_log`, `xi_fl_sum_c`, `xi_wf_sum_c`,
         `xi_tf_sum_c`, `xi_cl_sum_c`, `xi_top3_yc_c`, `xi_matchup_foul_c`, `xi_yc_shock`
       - T-24h Lag-1 Predicted-XI (zero matchday lineup info, valid for Opening benchmark):
         `pxi_yc_sum_log`, `pxi_fl_sum_c`, `pxi_wf_sum_c`, `pxi_tf_sum_c`, `pxi_cl_sum_c`,
         `pxi_top3_yc_c`, `pxi_matchup_foul_c`
  2. Causal Live League-Table Stakes & Dead-Rubber Physics (`early_szn`, `stakes_sum`,
     `both_dead`, `dead_final4`, `releg_6pt`, `title_ucl_6pt`).
  3. Geographic Stadium Derby Proximity (`inv_dist_derby = exp(-dist_km / 35)` from Opta
     venue coordinates).
  4. Within-Season Referee Drift (`ref_szn_eb`).

Verified strictly ONE-SHOT on untouched Locked Holdout (`date >= 2025-07-01`, `n = 973`
binary O/U 2.5+3.5 markets / `614` matches, `n = 548` 3-way `BOOKING_ODDS`):
  - vs v2 Baseline on Betfair Closing Binary O/U:
      * v3 T-60m Confirmed-XI : `-84.4 bps` (`95% CI [-152.6, -17.6]`, `p = 0.0143`),
        slashing Closing gap from `+218 bps -> +134 bps` (1/4-Kelly ROI `-7.68% -> +0.62%`).
      * v3 T-24h Predicted-XI : `-62.1 bps` (`95% CI [-119.5, -6.1]`, `p = 0.0328`;
        `2025-26` full-XI `-83.2 bps`, `p = 0.0198`).
  - vs Betfair Opening Binary O/U (strict T-24h timing integrity):
      * v3 T-24h moves from `MARKET BETTER (+176 bps, p = 0.0085)` to `WITHIN NOISE (+114 bps, p = 0.0640)`.
  - vs Betfair Closing 3-Way `BOOKING_ODDS`:
      * v3 T-60m improves from `-19 bps -> -68 bps` ahead of Close (`a* = 48.9%`, 1/4-Kelly `+10.42%`).
  - Euro-10 FD Holdout Count NLL (`2025-26` full-XI `n = 2,462`):
      * v3 T-60m `-63.3 bps` (`p = 0.0005`), v3 T-24h `-56.3 bps` (`p = 0.0010`).
"""
from __future__ import annotations

import argparse
import json
import math
import pathlib
import sys
import time
from collections import defaultdict
from typing import Any

import numpy as np
import pandas as pd
import pyarrow.parquet as pq
from scipy.stats import nbinom

THIS_DIR = pathlib.Path(__file__).resolve().parent
if str(THIS_DIR) not in sys.path:
    sys.path.insert(0, str(THIS_DIR))

import eval_corners_kalman_betfair as base
import eval_cards_kalman_betfair as cards_v1
import eval_cards_v2_holdout as cards_v2

HOLDOUT_CUTOFF = "2025-07-01"
CACHE_ROOT = base.CACHE_ROOT
OUT_FEAT_PQ = CACHE_ROOT / "betfair_soccer_cards_v3_features.parquet"
OUT_SUMMARY_JSON = CACHE_ROOT / "betfair_soccer_cards_v3_holdout_summary.json"
OUT_PARAMS_JSON = CACHE_ROOT / "betfair_soccer_cards_v3_frozen_params.json"

BFC_FIX_ROOT = cards_v2.BFC_FIX_ROOT
OPTA_PS_PQ = pathlib.Path(r"C:\dev\pannaverse\pannadata\data\opta\opta_player_stats.parquet")

OPTA_TO_FD_LG = {v: k for k, v in cards_v2.FD_TO_OPTA_LG.items()}
KEEP_OPTA_COMPS = set(OPTA_TO_FD_LG.keys())

# Locked feature sets & L2 regularization (selected strictly on Tune < 2025-07-01)
FEAT_STAKES_DEAD = ["early_szn", "stakes_sum", "both_dead", "dead_final4", "releg_6pt", "title_ucl_6pt"]
FEAT_DERBY_REF = ["inv_dist_derby", "ref_szn_eb"]
FEAT_XI_T60 = [
    "xi_yc_sum_log", "xi_ycf_sum_log", "xi_fl_sum_c", "xi_wf_sum_c",
    "xi_tf_sum_c", "xi_cl_sum_c", "xi_top3_yc_c", "xi_matchup_foul_c", "xi_yc_shock",
]
FEAT_XI_T24 = [
    "pxi_yc_sum_log", "pxi_fl_sum_c", "pxi_wf_sum_c", "pxi_tf_sum_c",
    "pxi_cl_sum_c", "pxi_top3_yc_c", "pxi_matchup_foul_c",
]

FEAT_V3_T60 = list(cards_v2.FEAT_V2_FUND) + FEAT_STAKES_DEAD + FEAT_DERBY_REF + FEAT_XI_T60
FEAT_V3_T24 = list(cards_v2.FEAT_V2_FUND) + FEAT_STAKES_DEAD + FEAT_DERBY_REF + FEAT_XI_T24
L2_V3_T60 = 1500.0
L2_V3_T24 = 600.0

POS_PRIORS: dict[str, tuple[float, float, float, float, float, float]] = {
    "Goalkeeper":           (0.06, 0.02, 0.05, 0.01, 0.04, 0.03),
    "Defender":             (0.19, 0.92, 0.65, 0.48, 0.55, 1.59),
    "Wing Back":            (0.18, 0.97, 0.95, 0.56, 0.89, 1.97),
    "Defensive Midfielder": (0.23, 1.32, 1.05, 0.84, 1.04, 2.13),
    "Midfielder":           (0.20, 1.19, 1.15, 0.72, 0.94, 1.83),
    "Attacking Midfielder": (0.15, 1.11, 1.45, 0.63, 0.84, 1.34),
    "Striker":              (0.14, 1.26, 1.35, 0.57, 0.52, 0.79),
}
DEF_POS_PRIOR = (0.18, 1.05, 1.00, 0.55, 0.70, 1.50)

LG_TEAMS = {"E0": 20, "E1": 24, "SC0": 12, "SP1": 20, "D1": 18, "I1": 20, "F1": 18, "N1": 18, "P1": 18, "T1": 19}
LG_TOTG = {"E0": 38, "E1": 46, "SC0": 38, "SP1": 38, "D1": 34, "I1": 38, "F1": 34, "N1": 34, "P1": 34, "T1": 36}


def haversine_km(lat1: float, lon1: float, lat2: float, lon2: float) -> float:
    r = 6371.0
    p1, p2 = math.radians(lat1), math.radians(lat2)
    dp = math.radians(lat2 - lat1)
    dl = math.radians(lon2 - lon1)
    a = math.sin(dp / 2.0) ** 2 + math.cos(p1) * math.cos(p2) * math.sin(dl / 2.0) ** 2
    return 2.0 * r * math.asin(min(1.0, math.sqrt(max(0.0, a))))


def load_stadium_coords() -> dict[tuple[str, str], tuple[float, float]]:
    """Extract canonical home-stadium coordinates per (league, canon_team) from Opta fixtures."""
    frames = []
    want_years = tuple(f"{y}-{y+1}" for y in range(2015, 2027))
    if BFC_FIX_ROOT.exists():
        for fd_lg, opta_lg in cards_v2.FD_TO_OPTA_LG.items():
            cdir = BFC_FIX_ROOT / opta_lg
            if not cdir.exists():
                continue
            for fp in sorted(cdir.glob("*.parquet")):
                if not any(y in fp.name for y in want_years):
                    continue
                d = pd.read_parquet(fp)
                cols = [c for c in ("home_team", "venue_latitude", "venue_longitude") if c in d.columns]
                if len(cols) < 3:
                    continue
                sub = d[cols].copy()
                sub["league"] = fd_lg
                frames.append(sub)
    if not frames:
        return {}
    op = pd.concat(frames, ignore_index=True)
    op["oh"] = op["home_team"].map(cards_v2.canon_opta_team)
    op["vlat"] = pd.to_numeric(op["venue_latitude"], errors="coerce")
    op["vlon"] = pd.to_numeric(op["venue_longitude"], errors="coerce")
    valid = op[op["vlat"].notna() & op["vlon"].notna() & (op["vlat"].abs() <= 90) & (op["vlon"].abs() <= 180)]
    geo_map: dict[tuple[str, str], tuple[float, float]] = {}
    for (lg, tm), g in valid.groupby(["league", "oh"]):
        geo_map[(str(lg), str(tm))] = (float(g["vlat"].median()), float(g["vlon"].median()))
    fallback: dict[str, tuple[float, float]] = {}
    for tm, g in valid.groupby("oh"):
        fallback[str(tm)] = (float(g["vlat"].median()), float(g["vlon"].median()))
    for lg in cards_v2.FD_TO_OPTA_LG:
        for tm, coord in fallback.items():
            geo_map.setdefault((lg, tm), coord)
    return geo_map


def build_causal_opta_xi_features() -> pd.DataFrame:
    """Strictly date-batched (< match_date) pass over Opta player stats (2016-2026) for XI card/foul rates."""
    if not OPTA_PS_PQ.exists():
        raise FileNotFoundError(f"Missing Opta player stats parquet: {OPTA_PS_PQ}")
    t0 = time.time()
    pf = pq.ParquetFile(OPTA_PS_PQ)
    cols = [
        "match_id", "match_date", "competition", "player_id", "position", "team_name", "team_position",
        "gameStarted", "minsPlayed", "yellowCard", "secondYellow", "redCard",
        "fouls", "wasFouled", "attemptedTackleFoul", "challengeLost", "totalTackle",
    ]
    chunks = []
    for rg in range(pf.num_row_groups):
        t = pf.read_row_group(rg, columns=cols).to_pandas()
        t = t[t["competition"].isin(KEEP_OPTA_COMPS)]
        if t.empty:
            continue
        t["d_str"] = t["match_date"].astype(str).str.slice(0, 10)
        t = t[t["d_str"] >= "2016-07-01"]
        if not t.empty:
            chunks.append(t)
    ps = pd.concat(chunks, ignore_index=True)
    ps["league"] = ps["competition"].map(OPTA_TO_FD_LG)
    for c in ("gameStarted", "minsPlayed", "yellowCard", "secondYellow", "redCard",
              "fouls", "wasFouled", "attemptedTackleFoul", "challengeLost", "totalTackle"):
        ps[c] = pd.to_numeric(ps[c], errors="coerce").fillna(0.0)
    ps["any_card"] = ((ps["yellowCard"] > 0) | (ps["redCard"] > 0)).astype(float)
    ps["team_c"] = ps["team_name"].map(cards_v2.canon_opta_team)
    ps = ps.sort_values(["d_str", "match_id", "team_position", "player_id"]).reset_index(drop=True)

    p_st: dict[str, list[float]] = {}
    dec_slow = math.exp(-math.log(2.0) / 80.0)
    dec_fast = math.exp(-math.log(2.0) / 15.0)
    tm_last_xi: dict[tuple[str, str], tuple[float, float, float, float, float, float]] = {}
    tm_ew_xi: dict[tuple[str, str], list[float]] = {}

    d_arr = ps["d_str"].to_numpy()
    breaks = np.flatnonzero(d_arr[1:] != d_arr[:-1]) + 1
    starts = np.concatenate(([0], breaks))
    ends = np.concatenate((breaks, [len(ps)]))

    pid_arr = ps["player_id"].astype(str).to_numpy()
    mid_arr = ps["match_id"].astype(str).to_numpy()
    lg_arr = ps["league"].astype(str).to_numpy()
    tc_arr = ps["team_c"].astype(str).to_numpy()
    tp_arr = ps["team_position"].astype(str).str.lower().to_numpy()
    pos_arr = ps["position"].fillna("").astype(str).to_numpy()
    gs_arr = ps["gameStarted"].to_numpy(float)
    mp_arr = ps["minsPlayed"].to_numpy(float)
    ac_arr = ps["any_card"].to_numpy(float)
    fl_arr = ps["fouls"].to_numpy(float)
    wf_arr = ps["wasFouled"].to_numpy(float)
    tf_arr = ps["attemptedTackleFoul"].to_numpy(float)
    cl_arr = ps["challengeLost"].to_numpy(float)
    tk_arr = ps["totalTackle"].to_numpy(float)

    match_rows = []
    for s_i, e_i in zip(starts.tolist(), ends.tolist()):
        cur_d = str(d_arr[s_i])
        m_groups: dict[str, list[int]] = defaultdict(list)
        for i in range(s_i, e_i):
            m_groups[mid_arr[i]].append(i)

        day_updates: list[tuple[tuple[str, str], tuple[float, float, float, float, float, float]]] = []
        for mid, idxs in m_groups.items():
            lg = lg_arr[idxs[0]]
            h_tc = a_tc = ""
            h_yc = h_fl = h_wf = h_tf = h_cl = h_ycf = 0.0
            a_yc = a_fl = a_wf = a_tf = a_cl = a_ycf = 0.0
            h_st_ycs: list[float] = []
            a_st_ycs: list[float] = []
            n_hs = n_as = 0
            for i in idxs:
                is_h = tp_arr[i] == "home"
                if is_h and not h_tc:
                    h_tc = tc_arr[i]
                elif not is_h and not a_tc:
                    a_tc = tc_arr[i]
                if gs_arr[i] < 0.5:
                    continue
                pid = pid_arr[i]
                pr = POS_PRIORS.get(pos_arr[i], DEF_POS_PRIOR)
                st = p_st.get(pid)
                if st is None:
                    yc_r, fl_r, wf_r, tf_r, cl_r = pr[0], pr[1], pr[2], pr[3], pr[4]
                    ycf_r = yc_r
                else:
                    m90 = st[0]
                    yc_r = (st[1] + 12.0 * pr[0]) / (m90 + 12.0)
                    fl_r = (st[2] + 8.0 * pr[1]) / (m90 + 8.0)
                    wf_r = (st[3] + 8.0 * pr[2]) / (m90 + 8.0)
                    tf_r = (st[4] + 8.0 * pr[3]) / (m90 + 8.0)
                    cl_r = (st[5] + 8.0 * pr[4]) / (m90 + 8.0)
                    ycf_r = (st[8] + 8.0 * yc_r) / (st[7] + 8.0)
                if is_h:
                    h_yc += yc_r; h_fl += fl_r; h_wf += wf_r; h_tf += tf_r; h_cl += cl_r; h_ycf += ycf_r
                    h_st_ycs.append(yc_r); n_hs += 1
                else:
                    a_yc += yc_r; a_fl += fl_r; a_wf += wf_r; a_tf += tf_r; a_cl += cl_r; a_ycf += ycf_r
                    a_st_ycs.append(yc_r); n_as += 1

            if n_hs < 9 or n_as < 9:
                continue
            sh, sa = 11.0 / n_hs, 11.0 / n_as
            h_yc *= sh; h_fl *= sh; h_wf *= sh; h_tf *= sh; h_cl *= sh; h_ycf *= sh
            a_yc *= sa; a_fl *= sa; a_wf *= sa; a_tf *= sa; a_cl *= sa; a_ycf *= sa
            h_top3 = sum(sorted(h_st_ycs, reverse=True)[:3])
            a_top3 = sum(sorted(a_st_ycs, reverse=True)[:3])

            hk, ak = (lg, h_tc), (lg, a_tc)
            ph = tm_last_xi.get(hk, (2.0, 11.5, 11.0, 6.0, 7.5, 0.70))
            pa = tm_last_xi.get(ak, (2.0, 11.5, 11.0, 6.0, 7.5, 0.70))
            ew_h = tm_ew_xi.get(hk)
            ew_a = tm_ew_xi.get(ak)
            h_base_yc = ew_h[0] / ew_h[1] if ew_h and ew_h[1] > 0.5 else h_yc
            a_base_yc = ew_a[0] / ew_a[1] if ew_a and ew_a[1] > 0.5 else a_yc

            if cur_d >= "2021-07-01":
                match_rows.append({
                    "match_id": mid,
                    "opta_d": cur_d,
                    "league": lg,
                    "oh": h_tc,
                    "oa": a_tc,
                    "xi_yc_sum": h_yc + a_yc,
                    "xi_ycf_sum": h_ycf + a_ycf,
                    "xi_fl_sum": h_fl + a_fl,
                    "xi_wf_sum": h_wf + a_wf,
                    "xi_tf_sum": h_tf + a_tf,
                    "xi_cl_sum": h_cl + a_cl,
                    "xi_top3_yc": h_top3 + a_top3,
                    "xi_matchup_foul": (h_wf * a_tf + a_wf * h_tf) / 60.0,
                    "xi_yc_shock": (h_yc - h_base_yc) + (a_yc - a_base_yc),
                    "pxi_yc_sum": ph[0] + pa[0],
                    "pxi_fl_sum": ph[1] + pa[1],
                    "pxi_wf_sum": ph[2] + pa[2],
                    "pxi_tf_sum": ph[3] + pa[3],
                    "pxi_cl_sum": ph[4] + pa[4],
                    "pxi_top3_yc": ph[5] + pa[5],
                    "pxi_matchup_foul": (ph[2] * pa[3] + pa[2] * ph[3]) / 60.0,
                })
            day_updates.append((hk, (h_yc, h_fl, h_wf, h_tf, h_cl, h_top3)))
            day_updates.append((ak, (a_yc, a_fl, a_wf, a_tf, a_cl, a_top3)))

        for tk, tup in day_updates:
            tm_last_xi[tk] = tup
            ew = tm_ew_xi.setdefault(tk, [0.0, 0.0])
            ew[0] = ew[0] * 0.85 + tup[0]
            ew[1] = ew[1] * 0.85 + 1.0

        for i in range(s_i, e_i):
            mp = mp_arr[i]
            if mp <= 0.0:
                continue
            pid = pid_arr[i]
            st = p_st.get(pid)
            m90_i = mp / 90.0
            if st is None:
                p_st[pid] = [m90_i, ac_arr[i], fl_arr[i], wf_arr[i], tf_arr[i], cl_arr[i], tk_arr[i],
                             m90_i, ac_arr[i], fl_arr[i]]
            else:
                st[0] = st[0] * dec_slow + m90_i
                st[1] = st[1] * dec_slow + ac_arr[i]
                st[2] = st[2] * dec_slow + fl_arr[i]
                st[3] = st[3] * dec_slow + wf_arr[i]
                st[4] = st[4] * dec_slow + tf_arr[i]
                st[5] = st[5] * dec_slow + cl_arr[i]
                st[6] = st[6] * dec_slow + tk_arr[i]
                st[7] = st[7] * dec_fast + m90_i
                st[8] = st[8] * dec_fast + ac_arr[i]
                st[9] = st[9] * dec_fast + fl_arr[i]

    print(f"Built causal Opta XI features ({len(match_rows):,} matches) in {time.time() - t0:.1f}s", flush=True)
    return pd.DataFrame(match_rows)


def build_or_load_v3_features(force: bool = False) -> pd.DataFrame:
    if OUT_FEAT_PQ.exists() and not force:
        df = pd.read_parquet(OUT_FEAT_PQ)
        print(f"Loaded cached Cards v3 features ({len(df):,} rows) -> {OUT_FEAT_PQ}", flush=True)
        return df

    geo_map = load_stadium_coords()
    xi_df = build_causal_opta_xi_features()
    fd_raw = cards_v2.load_fd_with_opta_refs(cards_v1.ALL_FD_SEASONS)
    df = cards_v2.build_causal_v2_features(fd_raw, lg_hl=cards_v2.LG_HL_V2)

    xi_df["opta_dt"] = pd.to_datetime(xi_df["opta_d"], format="%Y-%m-%d", errors="coerce")
    df["fh"] = df["HomeTeam"].map(cards_v2.canon_opta_team)
    df["fa"] = df["AwayTeam"].map(cards_v2.canon_opta_team)
    df["fd_dt"] = df["dt"].dt.normalize()

    cands = []
    for sh in (0, -1, 1):
        tmp = df[["fd_idx", "league", "fd_dt", "fh", "fa"]].copy()
        tmp["opta_dt"] = tmp["fd_dt"] + pd.Timedelta(days=sh)
        tmp["dgap"] = abs(sh)
        m = tmp.merge(xi_df, on=["league", "opta_dt"], how="inner")
        if not m.empty:
            cands.append(m)
    cand = pd.concat(cands, ignore_index=True)
    cand["sh"] = [base.team_sim(a, b) for a, b in zip(cand["fh"], cand["oh"])]
    cand["sa"] = [base.team_sim(a, b) for a, b in zip(cand["fa"], cand["oa"])]
    cand["min_sim"] = np.minimum(cand["sh"], cand["sa"])
    cand["mean_sim"] = 0.5 * (cand["sh"] + cand["sa"])
    good = (
        cand[(cand["min_sim"] >= 0.50) & (cand["mean_sim"] >= 0.65)]
        .sort_values(["mean_sim", "min_sim", "dgap"], ascending=[False, False, True])
        .drop_duplicates("fd_idx", keep="first")
        .drop_duplicates("match_id", keep="first")
    )
    xi_cols = [c for c in xi_df.columns if c.startswith(("xi_", "pxi_"))]
    df = df.merge(good[["fd_idx"] + xi_cols], on="fd_idx", how="left")

    # Geographic derby proximity
    n = len(df)
    dist_km = np.full(n, 220.0)
    for i, (lg, ht, at) in enumerate(zip(df["league"], df["fh"], df["fa"])):
        c1 = geo_map.get((str(lg), str(ht)))
        c2 = geo_map.get((str(lg), str(at)))
        if c1 and c2:
            dist_km[i] = haversine_km(c1[0], c1[1], c2[0], c2[1])
    df["dist_km"] = dist_km
    df["inv_dist_derby"] = np.exp(-dist_km / 35.0)

    # Strictly date-batched live league-table stakes, dead rubbers, and within-season ref drift
    slices = cards_v1._day_slices(df["dt"].to_numpy())
    ht_arr = df["fh"].astype(str).tolist()
    at_arr = df["fa"].astype(str).tolist()
    lg_arr = df["league"].astype(str).tolist()
    szn_arr = df["season"].astype(str).tolist()
    ref_arr = df["ref_key"].astype(str).tolist()
    hg_arr = df["FTHG"].to_numpy(float)
    ag_arr = df["FTAG"].to_numpy(float)
    tot_c_arr = df["tot_cards"].to_numpy(float)
    lg_ew_arr = df["lg_ewma_v2"].to_numpy(float)

    tbl_pts: dict[tuple[str, str, str], int] = defaultdict(int)
    tbl_gd: dict[tuple[str, str, str], int] = defaultdict(int)
    tbl_gp: dict[tuple[str, str, str], int] = defaultdict(int)
    lg_szn_teams: dict[tuple[str, str], set[str]] = defaultdict(set)
    lg_szn_c: dict[tuple[str, str], list[float]] = {}
    ref_szn_c: dict[tuple[str, str], list[float]] = {}

    frac_done_v = np.zeros(n)
    stakes_sum_v = np.zeros(n)
    both_dead_v = np.zeros(n)
    dead_final4_v = np.zeros(n)
    releg_6pt_v = np.zeros(n)
    title_ucl_6pt_v = np.zeros(n)
    ref_szn_eb = np.zeros(n)

    for s_i, e_i in slices:
        active_ls = {(lg_arr[i], szn_arr[i]) for i in range(s_i, e_i)}
        standings: dict[tuple[str, str], tuple[int, int, int, int]] = {}
        for lg, szn in active_ls:
            tms = sorted(lg_szn_teams.get((lg, szn), set()))
            nt = max(len(tms), LG_TEAMS.get(lg, 20))
            if len(tms) >= 8:
                ranked = sorted(tms, key=lambda t: (-tbl_pts[(lg, szn, t)], -tbl_gd[(lg, szn, t)]))
                p_list = [tbl_pts[(lg, szn, t)] for t in ranked]
                eur_idx = min(3, len(p_list) - 1)
                rel_idx = max(0, min(len(p_list) - 1, nt - 4))
                drop_idx = min(len(p_list) - 1, rel_idx + 1)
                standings[(lg, szn)] = (p_list[0], p_list[eur_idx], p_list[rel_idx], p_list[drop_idx])

        for i in range(s_i, e_i):
            ht, at, lg, szn, rf = ht_arr[i], at_arr[i], lg_arr[i], szn_arr[i], ref_arr[i]
            tot_g = LG_TOTG.get(lg, 38)
            if lg == "F1" and szn in ("2021-22", "2022-23"):
                tot_g = 38
            if lg == "T1" and szn in ("2021-22", "2022-23", "2023-24"):
                tot_g = 38
            gph, gpa = tbl_gp[(lg, szn, ht)], tbl_gp[(lg, szn, at)]
            pth, pta = tbl_pts[(lg, szn, ht)], tbl_pts[(lg, szn, at)]
            grh, gra = max(0, tot_g - gph), max(0, tot_g - gpa)
            frh, fra = min(1.0, gph / max(1, tot_g)), min(1.0, gpa / max(1, tot_g))
            frac_done_v[i] = 0.5 * (frh + fra)

            st_info = standings.get((lg, szn))
            if st_info is not None and min(gph, gpa) >= 8:
                p1, peur, prel, pdrop = st_info
                rel_mid = 0.5 * (prel + pdrop)
                mrh, mra = max(3.0, 3.0 * grh), max(3.0, 3.0 * gra)
                dh_t, da_t = max(0.0, p1 - pth) / mrh, max(0.0, p1 - pta) / mra
                dh_e, da_e = abs(pth - peur) / mrh, abs(pta - peur) / mra
                dh_r, da_r = abs(pth - rel_mid) / mrh, abs(pta - rel_mid) / mra
                md_h, md_a = min(dh_t, dh_e, dh_r), min(da_t, da_e, da_r)
                lw = max(0.0, (0.5 * (frh + fra) - 0.60) / 0.40)
                stakes_sum_v[i] = lw * (math.exp(-2.5 * md_h) + math.exp(-2.5 * md_a))
                h_dead = (grh <= 7) and (md_h >= 0.45)
                a_dead = (gra <= 7) and (md_a >= 0.45)
                both_dead_v[i] = 1.0 if (h_dead and a_dead) else 0.0
                dead_final4_v[i] = 1.0 if (h_dead and a_dead and min(grh, gra) <= 4) else 0.0
                h_rel = (frh >= 0.55) and (dh_r <= 0.35 or abs(pth - rel_mid) <= 5)
                a_rel = (fra >= 0.55) and (da_r <= 0.35 or abs(pta - rel_mid) <= 5)
                releg_6pt_v[i] = 1.0 if (h_rel and a_rel) else 0.0
                h_tu = (frh >= 0.55) and ((p1 - pth <= 6) or (abs(pth - peur) <= 5))
                a_tu = (fra >= 0.55) and ((p1 - pta <= 6) or (abs(pta - peur) <= 5))
                title_ucl_6pt_v[i] = 1.0 if (h_tu and a_tu) else 0.0

            if rf:
                rss = ref_szn_c.get((rf, szn))
                if rss is not None:
                    ref_szn_eb[i] = math.log((rss[0] + 30.0) / (rss[1] + 30.0))

        for i in range(s_i, e_i):
            ht, at, lg, szn, rf = ht_arr[i], at_arr[i], lg_arr[i], szn_arr[i], ref_arr[i]
            hg, ag = float(hg_arr[i]), float(ag_arr[i])
            if math.isfinite(hg) and math.isfinite(ag):
                lg_szn_teams[(lg, szn)].add(ht); lg_szn_teams[(lg, szn)].add(at)
                tbl_pts[(lg, szn, ht)] += (3 if hg > ag else (1 if hg == ag else 0))
                tbl_pts[(lg, szn, at)] += (3 if ag > hg else (1 if hg == ag else 0))
                tbl_gd[(lg, szn, ht)] += int(hg - ag)
                tbl_gd[(lg, szn, at)] += int(ag - hg)
                tbl_gp[(lg, szn, ht)] += 1
                tbl_gp[(lg, szn, at)] += 1
            tc = float(tot_c_arr[i])
            lcb = float(lg_ew_arr[i])
            if math.isfinite(tc) and math.isfinite(lcb) and lcb > 0.5:
                lsc = lg_szn_c.setdefault((lg, szn), [0.0, 0.0])
                lse = (lsc[0] + 25.0 * lcb) / (lsc[1] + 25.0)
                lsc[0] += tc; lsc[1] += 1.0
                if rf:
                    rss = ref_szn_c.setdefault((rf, szn), [0.0, 0.0])
                    rss[0] += tc; rss[1] += lse

    df["early_szn"] = np.maximum(0.0, 1.0 - frac_done_v / 0.25)
    df["stakes_sum"] = stakes_sum_v
    df["both_dead"] = both_dead_v
    df["dead_final4"] = dead_final4_v
    df["releg_6pt"] = releg_6pt_v
    df["title_ucl_6pt"] = title_ucl_6pt_v
    df["ref_szn_eb"] = ref_szn_eb

    for col, ref_val in [
        ("xi_yc_sum", 4.0), ("xi_ycf_sum", 4.0), ("xi_fl_sum", 23.0),
        ("xi_wf_sum", 22.0), ("xi_tf_sum", 12.0), ("xi_cl_sum", 15.0),
        ("xi_top3_yc", 1.4), ("xi_matchup_foul", 4.4), ("xi_yc_shock", 0.0),
        ("pxi_yc_sum", 4.0), ("pxi_fl_sum", 23.0), ("pxi_wf_sum", 22.0),
        ("pxi_tf_sum", 12.0), ("pxi_cl_sum", 15.0), ("pxi_top3_yc", 1.4),
        ("pxi_matchup_foul", 4.4),
    ]:
        if col in ("xi_yc_sum", "xi_ycf_sum", "pxi_yc_sum"):
            df[col + "_log"] = np.log(np.maximum(0.5, df[col]) / np.maximum(0.5, df["lg_ewma_v2"])).fillna(0.0)
        elif col == "xi_yc_shock":
            df[col] = df[col].fillna(0.0)
        else:
            df[col + "_c"] = (df[col] - ref_val).fillna(0.0)

    OUT_FEAT_PQ.parent.mkdir(parents=True, exist_ok=True)
    df.to_parquet(OUT_FEAT_PQ, index=False)
    print(f"Saved Cards v3 features ({len(df):,} rows) -> {OUT_FEAT_PQ}", flush=True)
    return df


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--recompute-features", action="store_true")
    args = ap.parse_args()

    bf = cards_v2.load_or_parse_betfair_cards_v2(force=False)
    df = build_or_load_v3_features(force=args.recompute_features)

    tr_mask = (df["dt"] < pd.Timestamp(HOLDOUT_CUTOFF)).to_numpy() & (df["min_n"].to_numpy(float) >= 8)
    te_mask = (df["dt"] >= pd.Timestamp(HOLDOUT_CUTOFF)).to_numpy()

    fits: dict[str, dict[str, Any]] = {}
    for tag, fcols, l2 in [
        ("v2frz", list(cards_v2.FEAT_V2_FUND), cards_v2.L2_V2),
        ("v3t24", FEAT_V3_T24, L2_V3_T24),
        ("v3t60", FEAT_V3_T60, L2_V3_T60),
    ]:
        res = cards_v2.fit_and_predict_v2(df, tr_mask, te_mask, feat_cols=fcols, red_cols=cards_v2.FEAT_RED_V2, l2=l2)
        mu_a = np.full(len(df), np.nan)
        r_a = np.full(len(df), np.nan)
        p3_a = np.full((len(df), 3), np.nan)
        mu_a[te_mask] = res["mu_te"]
        r_a[te_mask] = res["r_c"]
        p3_a[te_mask] = res["P3_te"]
        df[f"mu_{tag}"] = mu_a
        df[f"r_{tag}"] = r_a
        for j in range(3):
            df[f"p3_{tag}_{j}"] = p3_a[:, j]
        fits[tag] = {
            "features": fcols,
            "l2": l2,
            "r_c": round(float(res["r_c"]), 6),
            "r_y0": round(float(res["r_y0"]), 6),
            "b0": round(float(res["m_c"]["b0"]), 6),
            "xm": [round(float(x), 6) for x in res["m_c"]["xm"]],
            "xs": [round(float(x), 6) for x in res["m_c"]["xs"]],
            "w": [round(float(x), 6) for x in res["m_c"]["w"]],
            "n_train": int(res["n_train"]),
        }

    OUT_PARAMS_JSON.write_text(json.dumps(fits, indent=2), encoding="utf-8")
    print(f"Exported frozen <{HOLDOUT_CUTOFF} Cards v3 parameters -> {OUT_PARAMS_JSON}", flush=True)

    m, settle = cards_v1.match_betfair_cards_to_fd(bf[bf["bf_date"] >= HOLDOUT_CUTOFF], df)
    m = m[(m["won"].notna()) & (m["closing_ov"].between(0.98, 1.10)) & (m["min_n"] >= 10)].copy()
    for tag in ("v2frz", "v3t24", "v3t60"):
        cards_v1.add_card_probs(m, f"mu_{tag}", f"r_{tag}", (f"p3_{tag}_0", f"p3_{tag}_1", f"p3_{tag}_2"), f"p_{tag}")

    h_bin = m[m["market_type"].isin(["OVER_UNDER_25_CARDS", "OVER_UNDER_35_CARDS"])].copy()
    h_bin26 = h_bin[h_bin["season"] == "2025-26"].copy()
    h_tri = m[m["market_type"] == "BOOKING_ODDS"].copy()

    summary: dict[str, Any] = {
        "holdout_cutoff": HOLDOUT_CUTOFF,
        "holdout_span": [str(m["bf_date"].min()), str(m["bf_date"].max())],
        "holdout_binary_markets": int(len(h_bin)),
        "holdout_3way_markets": int(len(h_tri)),
        "settlement_verification": settle,
    }
    for tag, lbl in [("v2frz", "v2 Baseline"), ("v3t24", "v3 T-24h PredXI+Stakes+Derby"), ("v3t60", "v3 T-60m ConfXI+Stakes+Derby")]:
        summary[f"close_bin_{tag}"] = cards_v2.eval_binary_panel_ref(h_bin, f"HOLDOUT CLOSING BIN | {lbl}", f"p_{tag}_over")
        summary[f"close_bin26_{tag}"] = cards_v2.eval_binary_panel_ref(h_bin26, f"2025-26 CLOSING BIN | {lbl}", f"p_{tag}_over")
        summary[f"close_3way_{tag}"] = cards_v2.eval_3way_panel_ref(h_tri, f"HOLDOUT CLOSING 3WAY | {lbl}", f"p_{tag}")

    for tag, lbl in [("v2frz", "v2 Baseline"), ("v3t24", "v3 T-24h PredXI+Stakes+Derby")]:
        summary[f"open_bin_{tag}"] = cards_v2.eval_binary_panel_ref(
            h_bin, f"HOLDOUT OPENING BIN | {lbl}", f"p_{tag}_over",
            mkt_p_col="open_bal_p0_pow", od0_col="open_bal_ltp_0", od1_col="open_bal_ltp_1", ov_col="open_bal_ov",
        )

    yb = h_bin["won"].to_numpy(float)
    lv2 = base.binary_ll(yb, h_bin["p_v2frz_over"].to_numpy(float))
    for tag in ("v3t24", "v3t60"):
        dl = base.binary_ll(yb, h_bin[f"p_{tag}_over"].to_numpy(float)) - lv2
        summary[f"h2h_{tag}_vs_v2_bin"] = base.paired_bootstrap_ci(dl, h_bin["event_id"].to_numpy(), n_boot=4000, seed=42)

    OUT_SUMMARY_JSON.write_text(json.dumps(summary, indent=2), encoding="utf-8")
    print(f"Saved Cards v3 holdout summary JSON -> {OUT_SUMMARY_JSON}", flush=True)


if __name__ == "__main__":
    main()
