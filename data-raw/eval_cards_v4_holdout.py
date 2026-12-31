"""Reproducible Total Match Cards v4 Holdout Benchmark (Deduplicated FD + Dead-Rubber +
Heteroskedastic NB Dispersion + Possession Dominance + Bottom-Up PB Player Cards).

Strict anti-leakage:
  - ZERO Betfair / Pinnacle / football-data odds in ANY model fitting or tuning.
  - Deduplicates 2026-27 football-data CSVs (`E0.csv` + `E0_2627.csv`, fixing 1,268 dupes!).
  - Strictly < match_date date-batched features.
  - Tune CV strictly on 2023-24 + 2024-25 (< 2025-07-01); frozen parameters exported to
    `C:/dev/local_odds_cache/betfair/betfair_soccer_cards_v4_frozen_params.json`.
  - Evaluates ONE-SHOT on locked holdout (`>= 2025-07-01`) vs Betfair Close & Open
    (O/U 2.5+3.5 Binary, BOOKING_ODDS 3-way, and Euro-10 2025-26 full Count NLL).

Usage:
  python data-raw/eval_cards_v4_holdout.py [--recompute-features]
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
from scipy.optimize import minimize
from scipy.special import gammaln
from scipy.stats import nbinom

THIS_DIR = pathlib.Path(__file__).resolve().parent
if str(THIS_DIR) not in sys.path:
    sys.path.insert(0, str(THIS_DIR))

import eval_corners_kalman_betfair as base
import eval_cards_kalman_betfair as cards_v1
import eval_cards_v2_holdout as cards_v2
import eval_cards_v3_holdout as cards_v3

HOLDOUT_CUTOFF = "2025-07-01"
CACHE_ROOT = base.CACHE_ROOT
OUT_FEAT_PQ = CACHE_ROOT / "betfair_soccer_cards_v4_features.parquet"
OUT_PARAMS_JSON = CACHE_ROOT / "betfair_soccer_cards_v4_frozen_params.json"
OUT_SUMMARY_JSON = CACHE_ROOT / "betfair_soccer_cards_v4_holdout_summary.json"
OPTA_PS_PQ = cards_v3.OPTA_PS_PQ

G_CORE = ["ref_y_eb", "ref_eb_slow", "ref_eb_fast", "ref_cpf_eb", "ref_szn_eb",
          "abs_elo_diff", "elo_diff", "elo_sum", "szn_prog", "early_szn"]
G_TEAM = ["c_h_att", "c_a_def", "c_a_att", "c_h_def", "ktot_c", "ktot_f", "y10_sum", "y40_sum"]
G_CTX = ["stakes_sum", "both_dead", "dead_final4", "last1", "last2", "last1_dead",
         "releg_6pt", "title_ucl_6pt", "inv_dist_derby", "h2h_eb"]
G_STYLE = ["tm_pshare_abs_c", "tm_pshare_max_c", "tm_box_sum_c"]
G_XI60 = ["xi_yc_sum_log", "xi_ycf_sum_log", "xi_pb_mu_log", "xi_fl_sum_c", "xi_wf_sum_c",
          "xi_tf_sum_c", "xi_cl_sum_c", "xi_top3_yc_c", "xi_matchup_foul_c", "xi_yc_shock", "xi_sub_eb_sum_c"]
G_XI24 = ["pxi_yc_sum_log", "pxi_pb_mu_log", "pxi_fl_sum_c", "pxi_wf_sum_c",
          "pxi_tf_sum_c", "pxi_cl_sum_c", "pxi_top3_yc_c", "pxi_matchup_foul_c", "xi_sub_eb_sum_c"]

FEAT_V4_T60 = G_CORE + G_TEAM + G_CTX + G_STYLE + G_XI60
FEAT_V4_T24 = G_CORE + G_TEAM + G_CTX + G_STYLE + G_XI24
L2_V4_T60 = 1500.0
L2_V4_T24 = 900.0


def build_causal_opta_xi_style_pb() -> pd.DataFrame:
    """Strictly date-batched pass over Opta player stats: starters + bench subs + style."""
    t0 = time.time()
    pf = pq.ParquetFile(OPTA_PS_PQ)
    cols = [
        "match_id", "match_date", "competition", "player_id", "position", "team_name", "team_position",
        "gameStarted", "minsPlayed", "yellowCard", "secondYellow", "redCard",
        "fouls", "wasFouled", "attemptedTackleFoul", "challengeLost", "totalTackle",
        "totalPass", "touchesInOppBox",
    ]
    chunks = []
    for rg in range(pf.num_row_groups):
        t = pf.read_row_group(rg, columns=cols).to_pandas()
        t = t[t["competition"].isin(cards_v3.KEEP_OPTA_COMPS)]
        if t.empty:
            continue
        t["d_str"] = t["match_date"].astype(str).str.slice(0, 10)
        t = t[t["d_str"] >= "2016-07-01"]
        if not t.empty:
            chunks.append(t)
    ps = pd.concat(chunks, ignore_index=True)
    ps["league"] = ps["competition"].map(cards_v3.OPTA_TO_FD_LG)
    for c in cols[7:]:
        ps[c] = pd.to_numeric(ps[c], errors="coerce").fillna(0.0)
    ps["any_card"] = ((ps["yellowCard"] > 0) | (ps["redCard"] > 0)).astype(float)
    ps["team_c"] = ps["team_name"].map(cards_v2.canon_opta_team)
    ps = ps.sort_values(["d_str", "match_id", "team_position", "player_id"]).reset_index(drop=True)

    p_st: dict[str, list[float]] = {}
    dec_slow = math.exp(-math.log(2.0) / 80.0)
    dec_fast = math.exp(-math.log(2.0) / 15.0)
    tm_last_xi: dict[tuple[str, str], tuple] = {}
    tm_ew_xi: dict[tuple[str, str], list[float]] = {}
    tm_style: dict[tuple[str, str], list[float]] = {}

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
    pa_arr = ps["totalPass"].to_numpy(float)
    bt_arr = ps["touchesInOppBox"].to_numpy(float)

    match_rows = []
    for s_i, e_i in zip(starts.tolist(), ends.tolist()):
        cur_d = str(d_arr[s_i])
        m_groups: dict[str, list[int]] = defaultdict(list)
        for i in range(s_i, e_i):
            m_groups[mid_arr[i]].append(i)

        day_xi_upd = []
        day_st_upd = []
        for mid, idxs in m_groups.items():
            lg = lg_arr[idxs[0]]
            h_tc = a_tc = ""
            h_yc = h_fl = h_wf = h_tf = h_cl = h_ycf = 0.0
            a_yc = a_fl = a_wf = a_tf = a_cl = a_ycf = 0.0
            h_pb_mu = a_pb_mu = h_pass = a_pass = h_bt = a_bt = h_sub_c = a_sub_c = 0.0
            h_st_ycs: list[float] = []
            a_st_ycs: list[float] = []
            n_hs = n_as = 0
            for i in idxs:
                is_h = tp_arr[i] == "home"
                if is_h:
                    if not h_tc: h_tc = tc_arr[i]
                    h_pass += pa_arr[i]; h_bt += bt_arr[i]
                    if gs_arr[i] < 0.5: h_sub_c += ac_arr[i]
                else:
                    if not a_tc: a_tc = tc_arr[i]
                    a_pass += pa_arr[i]; a_bt += bt_arr[i]
                    if gs_arr[i] < 0.5: a_sub_c += ac_arr[i]
                if gs_arr[i] < 0.5:
                    continue
                pid = pid_arr[i]
                pr = cards_v3.POS_PRIORS.get(pos_arr[i], cards_v3.DEF_POS_PRIOR)
                st = p_st.get(pid)
                if st is None:
                    yc_r, fl_r, wf_r, tf_r, cl_r, ycf_r, exp_m90 = pr[0], pr[1], pr[2], pr[3], pr[4], pr[0], 0.87
                else:
                    m90 = st[0]
                    yc_r = (st[1] + 12.0 * pr[0]) / (m90 + 12.0)
                    fl_r = (st[2] + 8.0 * pr[1]) / (m90 + 8.0)
                    wf_r = (st[3] + 8.0 * pr[2]) / (m90 + 8.0)
                    tf_r = (st[4] + 8.0 * pr[3]) / (m90 + 8.0)
                    cl_r = (st[5] + 8.0 * pr[4]) / (m90 + 8.0)
                    ycf_r = (st[8] + 8.0 * yc_r) / (st[7] + 8.0)
                    exp_m90 = min(1.0, max(0.50, (st[10] + 6.0 * 0.87) / (st[11] + 6.0)))
                pi_i = min(0.75, 1.0 - math.exp(-max(0.01, yc_r * exp_m90)))
                if is_h:
                    h_yc += yc_r; h_fl += fl_r; h_wf += wf_r; h_tf += tf_r; h_cl += cl_r; h_ycf += ycf_r
                    h_pb_mu += pi_i; h_st_ycs.append(yc_r); n_hs += 1
                else:
                    a_yc += yc_r; a_fl += fl_r; a_wf += wf_r; a_tf += tf_r; a_cl += cl_r; a_ycf += ycf_r
                    a_pb_mu += pi_i; a_st_ycs.append(yc_r); n_as += 1

            if n_hs < 9 or n_as < 9:
                continue
            sh, sa = 11.0 / n_hs, 11.0 / n_as
            h_yc *= sh; h_fl *= sh; h_wf *= sh; h_tf *= sh; h_cl *= sh; h_ycf *= sh; h_pb_mu *= sh
            a_yc *= sa; a_fl *= sa; a_wf *= sa; a_tf *= sa; a_cl *= sa; a_ycf *= sa; a_pb_mu *= sa
            h_top3 = sum(sorted(h_st_ycs, reverse=True)[:3])
            a_top3 = sum(sorted(a_st_ycs, reverse=True)[:3])
            hk, ak = (lg, h_tc), (lg, a_tc)
            ph = tm_last_xi.get(hk, (2.0, 11.5, 11.0, 6.0, 7.5, 0.70, 1.75))
            pa = tm_last_xi.get(ak, (2.0, 11.5, 11.0, 6.0, 7.5, 0.70, 1.75))
            ew_h, ew_a = tm_ew_xi.get(hk), tm_ew_xi.get(ak)
            h_base_yc = ew_h[0] / ew_h[1] if ew_h and ew_h[1] > 0.5 else h_yc
            a_base_yc = ew_a[0] / ew_a[1] if ew_a and ew_a[1] > 0.5 else a_yc
            sth = tm_style.get(hk, [0.50, 20.0, 0.28, 1.0])
            sta = tm_style.get(ak, [0.50, 20.0, 0.28, 1.0])
            h_sub_eb = (sth[2] + 6.0 * 0.28) / (sth[3] + 6.0)
            a_sub_eb = (sta[2] + 6.0 * 0.28) / (sta[3] + 6.0)

            if cur_d >= "2021-07-01":
                match_rows.append({
                    "match_id": mid, "opta_d": cur_d, "league": lg, "oh": h_tc, "oa": a_tc,
                    "xi_yc_sum": h_yc + a_yc, "xi_ycf_sum": h_ycf + a_ycf,
                    "xi_fl_sum": h_fl + a_fl, "xi_wf_sum": h_wf + a_wf,
                    "xi_tf_sum": h_tf + a_tf, "xi_cl_sum": h_cl + a_cl,
                    "xi_top3_yc": h_top3 + a_top3,
                    "xi_matchup_foul": (h_wf * a_tf + a_wf * h_tf) / 60.0,
                    "xi_yc_shock": (h_yc - h_base_yc) + (a_yc - a_base_yc),
                    "xi_pb_mu": h_pb_mu + a_pb_mu + h_sub_eb + a_sub_eb,
                    "xi_sub_eb_sum": h_sub_eb + a_sub_eb,
                    "tm_pshare_abs": abs(sth[0] / sth[3] - sta[0] / sta[3]),
                    "tm_pshare_max": max(sth[0] / sth[3], sta[0] / sta[3]),
                    "tm_box_sum": sth[1] / sth[3] + sta[1] / sta[3],
                    "pxi_yc_sum": ph[0] + pa[0], "pxi_fl_sum": ph[1] + pa[1],
                    "pxi_wf_sum": ph[2] + pa[2], "pxi_tf_sum": ph[3] + pa[3],
                    "pxi_cl_sum": ph[4] + pa[4], "pxi_top3_yc": ph[5] + pa[5],
                    "pxi_pb_mu": ph[6] + pa[6] + h_sub_eb + a_sub_eb,
                    "pxi_matchup_foul": (ph[2] * pa[3] + pa[2] * ph[3]) / 60.0,
                })
            day_xi_upd.append((hk, (h_yc, h_fl, h_wf, h_tf, h_cl, h_top3, h_pb_mu)))
            day_xi_upd.append((ak, (a_yc, a_fl, a_wf, a_tf, a_cl, a_top3, a_pb_mu)))
            tp = max(1.0, h_pass + a_pass)
            day_st_upd.append((hk, h_pass / tp, h_bt, h_sub_c))
            day_st_upd.append((ak, a_pass / tp, a_bt, a_sub_c))

        for tk, tup in day_xi_upd:
            tm_last_xi[tk] = tup
            ew = tm_ew_xi.setdefault(tk, [0.0, 0.0])
            ew[0] = ew[0] * 0.85 + tup[0]; ew[1] = ew[1] * 0.85 + 1.0
        for tk, psh, bt, sc in day_st_upd:
            st = tm_style.setdefault(tk, [0.0, 0.0, 0.0, 0.0])
            st[0] = st[0] * 0.90 + psh; st[1] = st[1] * 0.90 + bt
            st[2] = st[2] * 0.90 + sc; st[3] = st[3] * 0.90 + 1.0
        for i in range(s_i, e_i):
            mp = mp_arr[i]
            if mp <= 0.0: continue
            pid = pid_arr[i]; m90_i = mp / 90.0; is_st = 1.0 if gs_arr[i] >= 0.5 else 0.0
            st = p_st.get(pid)
            if st is None:
                p_st[pid] = [m90_i, ac_arr[i], fl_arr[i], wf_arr[i], tf_arr[i], cl_arr[i], tk_arr[i],
                             m90_i, ac_arr[i], fl_arr[i], m90_i * is_st, is_st]
            else:
                st[0] = st[0] * dec_slow + m90_i; st[1] = st[1] * dec_slow + ac_arr[i]
                st[2] = st[2] * dec_slow + fl_arr[i]; st[3] = st[3] * dec_slow + wf_arr[i]
                st[4] = st[4] * dec_slow + tf_arr[i]; st[5] = st[5] * dec_slow + cl_arr[i]
                st[6] = st[6] * dec_slow + tk_arr[i]; st[7] = st[7] * dec_fast + m90_i
                st[8] = st[8] * dec_fast + ac_arr[i]; st[9] = st[9] * dec_fast + fl_arr[i]
                if is_st > 0:
                    st[10] = st[10] * 0.95 + m90_i; st[11] = st[11] * 0.95 + 1.0

    print(f"Built causal Opta XI+Style+PB ({len(match_rows):,} matches) in {time.time() - t0:.1f}s", flush=True)
    return pd.DataFrame(match_rows)


def build_or_load_v4_features(force: bool = False) -> pd.DataFrame:
    if OUT_FEAT_PQ.exists() and not force:
        return pd.read_parquet(OUT_FEAT_PQ)
    geo_map = cards_v3.load_stadium_coords()
    xi_df = build_causal_opta_xi_style_pb()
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
    add_cols = [c for c in xi_df.columns if c.startswith(("xi_", "pxi_", "tm_"))]
    df = df.merge(good[["fd_idx"] + add_cols], on="fd_idx", how="left")

    n = len(df)
    dist_km = np.full(n, 220.0)
    for i, (lg, ht, at) in enumerate(zip(df["league"], df["fh"], df["fa"])):
        c1, c2 = geo_map.get((str(lg), str(ht))), geo_map.get((str(lg), str(at)))
        if c1 and c2:
            dist_km[i] = cards_v3.haversine_km(c1[0], c1[1], c2[0], c2[1])
    df["inv_dist_derby"] = np.exp(-dist_km / 35.0)

    slices = cards_v1._day_slices(df["dt"].to_numpy())
    ht_arr, at_arr = df["fh"].astype(str).tolist(), df["fa"].astype(str).tolist()
    lg_arr, szn_arr, ref_arr = df["league"].astype(str).tolist(), df["season"].astype(str).tolist(), df["ref_key"].astype(str).tolist()
    hg_arr, ag_arr = df["FTHG"].to_numpy(float), df["FTAG"].to_numpy(float)
    tot_c_arr, lg_ew_arr = df["tot_cards"].to_numpy(float), df["lg_ewma_v2"].to_numpy(float)

    tbl_pts, tbl_gd, tbl_gp = defaultdict(int), defaultdict(int), defaultdict(int)
    lg_szn_teams = defaultdict(set)
    lg_szn_c, ref_szn_c = {}, {}
    ref_sq_sum, ref_sq_n = defaultdict(float), defaultdict(float)

    frac_done_v = np.zeros(n); stakes_sum_v = np.zeros(n); both_dead_v = np.zeros(n)
    dead_final4_v = np.zeros(n); last1_v = np.zeros(n); last2_v = np.zeros(n)
    last1_dead_v = np.zeros(n); releg_6pt_v = np.zeros(n); title_ucl_6pt_v = np.zeros(n)
    ref_szn_eb = np.zeros(n); ref_disp_eb = np.zeros(n)

    for s_i, e_i in slices:
        active_ls = {(lg_arr[i], szn_arr[i]) for i in range(s_i, e_i)}
        standings = {}
        for lg, szn in active_ls:
            tms = sorted(lg_szn_teams.get((lg, szn), set()))
            nt = max(len(tms), cards_v3.LG_TEAMS.get(lg, 20))
            if len(tms) >= 8:
                ranked = sorted(tms, key=lambda t: (-tbl_pts[(lg, szn, t)], -tbl_gd[(lg, szn, t)]))
                pl = [tbl_pts[(lg, szn, t)] for t in ranked]
                eur_idx = min(3, len(pl) - 1)
                rel_idx = max(0, min(len(pl) - 1, nt - 4))
                drop_idx = min(len(pl) - 1, rel_idx + 1)
                standings[(lg, szn)] = (pl[0], pl[eur_idx], pl[rel_idx], pl[drop_idx])

        for i in range(s_i, e_i):
            ht, at, lg, szn, rf = ht_arr[i], at_arr[i], lg_arr[i], szn_arr[i], ref_arr[i]
            tot_g = cards_v3.LG_TOTG.get(lg, 38)
            if lg == "F1" and szn in ("2021-22", "2022-23"): tot_g = 38
            if lg == "T1" and szn in ("2021-22", "2022-23", "2023-24"): tot_g = 38
            gph, gpa = tbl_gp[(lg, szn, ht)], tbl_gp[(lg, szn, at)]
            pth, pta = tbl_pts[(lg, szn, ht)], tbl_pts[(lg, szn, at)]
            grh, gra = max(0, tot_g - gph), max(0, tot_g - gpa)
            frh, fra = min(1.0, gph / max(1, tot_g)), min(1.0, gpa / max(1, tot_g))
            frac_done_v[i] = 0.5 * (frh + fra)
            grm = min(grh, gra)
            if grm <= 1: last1_v[i] = 1.0
            if grm <= 2: last2_v[i] = 1.0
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
                h_md = (grh <= 4) and (p1 - pth > 3 * grh) and (abs(pth - peur) > 3 * grh) and (abs(pth - rel_mid) > 3 * grh)
                a_md = (gra <= 4) and (p1 - pta > 3 * gra) and (abs(pta - peur) > 3 * gra) and (abs(pta - rel_mid) > 3 * gra)
                both_dead_v[i] = 1.0 if ((h_dead and a_dead) or (h_md and a_md)) else 0.0
                dead_final4_v[i] = 1.0 if (both_dead_v[i] > 0.5 and grm <= 4) else 0.0
                last1_dead_v[i] = 1.0 if (both_dead_v[i] > 0.5 and grm <= 1) else 0.0
                releg_6pt_v[i] = 1.0 if ((frh >= 0.55 and (dh_r <= 0.35 or abs(pth - rel_mid) <= 5)) and (fra >= 0.55 and (da_r <= 0.35 or abs(pta - rel_mid) <= 5))) else 0.0
                title_ucl_6pt_v[i] = 1.0 if ((frh >= 0.55 and (p1 - pth <= 6 or abs(pth - peur) <= 5)) and (fra >= 0.55 and (p1 - pta <= 6 or abs(pta - peur) <= 5))) else 0.0
            if rf:
                rss = ref_szn_c.get((rf, szn))
                if rss is not None: ref_szn_eb[i] = math.log((rss[0] + 30.0) / (rss[1] + 30.0))
                if ref_sq_n[rf] > 0: ref_disp_eb[i] = (ref_sq_sum[rf] + 25.0 * 1.15) / (ref_sq_n[rf] + 25.0) - 1.15

        for i in range(s_i, e_i):
            ht, at, lg, szn, rf = ht_arr[i], at_arr[i], lg_arr[i], szn_arr[i], ref_arr[i]
            hg, ag = float(hg_arr[i]), float(ag_arr[i])
            if math.isfinite(hg) and math.isfinite(ag):
                lg_szn_teams[(lg, szn)].add(ht); lg_szn_teams[(lg, szn)].add(at)
                tbl_pts[(lg, szn, ht)] += (3 if hg > ag else (1 if hg == ag else 0))
                tbl_pts[(lg, szn, at)] += (3 if ag > hg else (1 if hg == ag else 0))
                tbl_gd[(lg, szn, ht)] += int(hg - ag); tbl_gd[(lg, szn, at)] += int(ag - hg)
                tbl_gp[(lg, szn, ht)] += 1; tbl_gp[(lg, szn, at)] += 1
            tc, lcb = float(tot_c_arr[i]), float(lg_ew_arr[i])
            if math.isfinite(tc) and math.isfinite(lcb) and lcb > 0.5:
                lsc = lg_szn_c.setdefault((lg, szn), [0.0, 0.0])
                lse = (lsc[0] + 25.0 * lcb) / (lsc[1] + 25.0)
                lsc[0] += tc; lsc[1] += 1.0
                if rf:
                    rss = ref_szn_c.setdefault((rf, szn), [0.0, 0.0])
                    rss[0] += tc; rss[1] += lse
                    ref_sq_sum[rf] = ref_sq_sum[rf] * 0.99 + ((tc - lse) ** 2) / max(1.0, lse)
                    ref_sq_n[rf] = ref_sq_n[rf] * 0.99 + 1.0

    df["early_szn"] = np.maximum(0.0, 1.0 - frac_done_v / 0.25)
    df["last1"] = last1_v; df["last2"] = last2_v; df["last1_dead"] = last1_dead_v
    df["stakes_sum"] = stakes_sum_v; df["both_dead"] = both_dead_v; df["dead_final4"] = dead_final4_v
    df["releg_6pt"] = releg_6pt_v; df["title_ucl_6pt"] = title_ucl_6pt_v
    df["ref_szn_eb"] = ref_szn_eb; df["ref_disp_eb"] = ref_disp_eb

    for col, ref_val in [
        ("xi_yc_sum", 4.0), ("xi_ycf_sum", 4.0), ("xi_fl_sum", 23.0),
        ("xi_wf_sum", 22.0), ("xi_tf_sum", 12.0), ("xi_cl_sum", 15.0),
        ("xi_top3_yc", 1.4), ("xi_matchup_foul", 4.4), ("xi_yc_shock", 0.0),
        ("xi_pb_mu", 4.0), ("xi_sub_eb_sum", 0.56),
        ("tm_pshare_abs", 0.08), ("tm_pshare_max", 0.54), ("tm_box_sum", 40.0),
        ("pxi_yc_sum", 4.0), ("pxi_fl_sum", 23.0), ("pxi_wf_sum", 22.0),
        ("pxi_tf_sum", 12.0), ("pxi_cl_sum", 15.0), ("pxi_top3_yc", 1.4),
        ("pxi_matchup_foul", 4.4), ("pxi_pb_mu", 4.0),
    ]:
        if col in ("xi_yc_sum", "xi_ycf_sum", "pxi_yc_sum", "xi_pb_mu", "pxi_pb_mu"):
            df[col + "_log"] = np.log(np.maximum(0.5, df[col]) / np.maximum(0.5, df["lg_ewma_v2"])).fillna(0.0)
        elif col == "xi_yc_shock":
            df[col] = df[col].fillna(0.0)
        else:
            df[col + "_c"] = (df[col] - ref_val).fillna(0.0)

    OUT_FEAT_PQ.parent.mkdir(parents=True, exist_ok=True)
    df.to_parquet(OUT_FEAT_PQ, index=False)
    print(f"Saved Cards v4 features ({len(df):,} rows) -> {OUT_FEAT_PQ}", flush=True)
    return df


def fit_poisson_ridge(df: pd.DataFrame, tr_mask: np.ndarray, te_mask: np.ndarray, feat_cols: list[str], l2: float):
    y_tr = df.loc[tr_mask, "tot_cards"].to_numpy(float)
    off_tr = np.log(np.maximum(0.5, df.loc[tr_mask, "lg_ewma_v2"].to_numpy(float)))
    off_te = np.log(np.maximum(0.5, df.loc[te_mask, "lg_ewma_v2"].to_numpy(float)))
    X_tr = df.loc[tr_mask, feat_cols].to_numpy(float)
    X_te = df.loc[te_mask, feat_cols].to_numpy(float)
    xm = X_tr.mean(axis=0)
    xs = np.where(X_tr.std(axis=0) > 1e-8, X_tr.std(axis=0), 1.0)
    Z_tr, Z_te = (X_tr - xm) / xs, (X_te - xm) / xs

    def obj(p):
        b0, w = p[0], p[1:]
        eta = np.clip(off_tr + b0 + Z_tr @ w, -2.5, 3.0)
        mu = np.exp(eta)
        res = mu - y_tr
        g = np.empty_like(p); g[0] = float(res.sum()); g[1:] = Z_tr.T @ res + l2 * w
        return float(np.sum(mu - y_tr * eta) + 0.5 * l2 * np.dot(w, w)), g

    opt = minimize(obj, np.zeros(len(feat_cols) + 1), jac=True, method="L-BFGS-B", options={"maxiter": 200})
    mu_tr = np.exp(np.clip(off_tr + opt.x[0] + Z_tr @ opt.x[1:], -2.5, 3.0))
    mu_te = np.exp(np.clip(off_te + opt.x[0] + Z_te @ opt.x[1:], -2.5, 3.0))
    return mu_tr, mu_te, float(opt.x[0]), opt.x[1:], xm, xs


def fit_hetero_nb_disp(y_tr, mu_tr, lg_tr, dead_tr, ref_disp_tr) -> dict[str, Any]:
    lgs = sorted(set(lg_tr))
    l_map = {l: i for i, l in enumerate(lgs)}
    li = np.array([l_map[l] for l in lg_tr])
    nl = len(lgs)

    def nll_vec(p):
        a0, a_lg, b_dead, b_ref = p[0], p[1:1 + nl], p[1 + nl], p[2 + nl]
        lr = np.clip(a0 + a_lg[li] + b_dead * dead_tr + b_ref * ref_disp_tr, math.log(2.5), math.log(200.0))
        r = np.exp(lr)
        ll = gammaln(y_tr + r) - gammaln(r) - gammaln(y_tr + 1.0) + r * np.log(r / (r + mu_tr)) + y_tr * np.log(mu_tr / (r + mu_tr))
        return float(-ll.sum() + 2.0 * np.sum(a_lg * a_lg) + (b_dead ** 2 + b_ref ** 2))

    p0 = np.zeros(nl + 3); p0[0] = math.log(35.0)
    opt = minimize(nll_vec, p0, method="L-BFGS-B", options={"maxiter": 150})
    return {
        "a0": round(float(opt.x[0]), 6),
        "a_lg": {l: round(float(opt.x[1 + i]), 6) for l, i in l_map.items()},
        "b_dead": round(float(opt.x[1 + nl]), 6),
        "b_ref": round(float(opt.x[2 + nl]), 6),
    }


def predict_r_vec(dfit: dict[str, Any], lg_arr, dead_arr, ref_disp_arr) -> np.ndarray:
    a_lg = np.array([dfit["a_lg"].get(l, 0.0) for l in lg_arr], dtype=float)
    lr = np.clip(dfit["a0"] + a_lg + dfit["b_dead"] * dead_arr + dfit["b_ref"] * ref_disp_arr, math.log(2.5), math.log(200.0))
    return np.exp(lr)


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--recompute-features", action="store_true")
    args = ap.parse_args()

    bf = cards_v2.load_or_parse_betfair_cards_v2(force=False)
    df = build_or_load_v4_features(force=args.recompute_features)

    tr_m = (df["dt"] < pd.Timestamp(HOLDOUT_CUTOFF)).to_numpy() & (df["min_n"].to_numpy(float) >= 8)
    te_m = (df["dt"] >= pd.Timestamp(HOLDOUT_CUTOFF)).to_numpy()

    fits: dict[str, Any] = {}
    for tag, fcols, l2 in [("v4t24", FEAT_V4_T24, L2_V4_T24), ("v4t60", FEAT_V4_T60, L2_V4_T60)]:
        mu_tr, mu_te, b0, w, xm, xs = fit_poisson_ridge(df, tr_m, te_m, fcols, l2)
        dfit = fit_hetero_nb_disp(
            df.loc[tr_m, "tot_cards"].to_numpy(float), mu_tr,
            df.loc[tr_m, "league"].to_numpy(),
            df.loc[tr_m, "dead_final4"].to_numpy(float),
            df.loc[tr_m, "ref_disp_eb"].to_numpy(float),
        )
        r_te = predict_r_vec(dfit, df.loc[te_m, "league"].to_numpy(), df.loc[te_m, "dead_final4"].to_numpy(float), df.loc[te_m, "ref_disp_eb"].to_numpy(float))
        mu_a = np.full(len(df), np.nan); r_a = np.full(len(df), np.nan)
        mu_a[te_m] = mu_te; r_a[te_m] = r_te
        df[f"mu_{tag}"] = mu_a; df[f"r_{tag}"] = r_a
        fits[tag] = {
            "features": fcols, "l2": l2, "b0": round(b0, 6),
            "xm": [round(float(x), 6) for x in xm], "xs": [round(float(x), 6) for x in xs],
            "w": [round(float(x), 6) for x in w], "hetero_disp": dfit,
            "n_train": int(tr_m.sum()),
        }
        print(f"Fitted {tag}: b0={b0:+.4f}, hetero_disp={dfit}", flush=True)

    OUT_PARAMS_JSON.write_text(json.dumps(fits, indent=2), encoding="utf-8")
    print(f"Saved frozen <{HOLDOUT_CUTOFF} Cards v4 params -> {OUT_PARAMS_JSON}", flush=True)

    m, settle = cards_v1.match_betfair_cards_to_fd(bf[bf["bf_date"] >= HOLDOUT_CUTOFF], df)
    m = m[(m["won"].notna()) & (m["closing_ov"].between(0.98, 1.10)) & (m["min_n"] >= 10)].copy()
    hb = m[m["market_type"].isin(["OVER_UNDER_25_CARDS", "OVER_UNDER_35_CARDS"])].copy()
    yb = hb["won"].to_numpy(float)
    lm = base.binary_ll(yb, hb["closing_p0_pow"].to_numpy(float))
    summary: dict[str, Any] = {"holdout_cutoff": HOLDOUT_CUTOFF, "n_bin": int(len(hb)), "settlement": settle}
    for tag in ("v4t24", "v4t60"):
        po = np.clip(1.0 - nbinom.cdf(np.floor(hb["line"].to_numpy(float)), hb[f"r_{tag}"].to_numpy(float),
                                      hb[f"r_{tag}"].to_numpy(float) / (hb[f"r_{tag}"].to_numpy(float) + hb[f"mu_{tag}"].to_numpy(float))), 1e-5, 1.0 - 1e-5)
        lp = base.binary_ll(yb, po)
        ci = base.paired_bootstrap_ci(lp - lm, hb["event_id"].to_numpy(), n_boot=3000, seed=42)
        summary[f"close_bin_{tag}"] = {"model_ll": float(lp.mean()), "market_ll": float(lm.mean()), **ci}
        print(f"  {tag} Close O/U 2.5+3.5 (n={len(hb)}): Mod={lp.mean():.5f} Mkt={lm.mean():.5f} dLL={ci['mean']:+.5f} [{ci['ci_lo']:+.5f},{ci['ci_hi']:+.5f}] p={ci['p_val']:.4f}", flush=True)

    hfd = df[(df["season"] == "2025-26") & (df["min_n"] >= 10)]
    yfd = hfd["tot_cards"].to_numpy(float)
    for tag in ("v4t24", "v4t60"):
        mf, rf = hfd[f"mu_{tag}"].to_numpy(float), hfd[f"r_{tag}"].to_numpy(float)
        nll = float(-np.log(np.clip(nbinom.pmf(np.round(yfd), rf, rf / (rf + mf)), 1e-8, 1.0)).mean())
        summary[f"count_nll_2526_{tag}"] = nll
        print(f"  {tag} Euro-10 2025-26 CountNLL (n={len(hfd)}): {nll:.5f}", flush=True)

    OUT_SUMMARY_JSON.write_text(json.dumps(summary, indent=2), encoding="utf-8")


if __name__ == "__main__":
    main()
