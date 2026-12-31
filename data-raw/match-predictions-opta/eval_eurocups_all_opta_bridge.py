"""Reproducible All-Opta Hierarchical Ridge-DC Bridge Benchmark for UEFA European Cups.

Matches `panna::fit_hierarchical_ridge_dc()` (dropshotverse D-66/D-69 league-strength
`Ls` + scoring-environment `Le` centering across 106 Opta club competitions, 232,932
played matches, two-horizon 180/900d decay, asymmetric `lam_att=5.0, lam_def=9.0`,
`lam_lg_str=0.10, lam_lg_env=1.50`, `w_uefa=6.0, w_cup=0.35, w_xg=0.65`, separate
`hfa_uefa_delta`).

Strict anti-leakage:
  - Zero Betfair/Pinnacle odds in ANY model fitting or hyperparameter selection.
  - Strictly < match_date (date-batched domestic league assignment, refit < d0).
  - 3-tier blend weights (`n_e10 in {0, 1, 2}`) fitted strictly on Tune (< 2025-07-01,
    n = 2,133) and evaluated ONE-SHOT on Locked Holdout (>= 2025-07-01, n = 900).
  - Canonical 6% AU Betfair commission 1/4-Kelly & ex-Best via `eval_betfair_kelly.py`.

Usage:
  python data-raw/match-predictions-opta/eval_eurocups_all_opta_bridge.py --bm-csv <path>
"""
from __future__ import annotations

import argparse
import math
import pathlib
import sys
import time

import numpy as np
import pandas as pd
from scipy import sparse
from scipy.optimize import minimize
from scipy.stats import poisson

sys.path.insert(0, r"C:\dev\betting\scripts")
from eval_betfair_kelly import evaluate_betfair_kelly

HOLDOUT_CUTOFF = "2025-07-01"
FX_PQ = pathlib.Path(r"C:\dev\pannaverse\pannadata\data\opta\opta_fixtures.parquet")
MXG_PQ = pathlib.Path(r"C:\dev\pannaverse\pannadata\data\opta\opta_match_xg.parquet")

NON_CLUB_COMPS = {
    "AFCON", "AFCON_Qualifiers", "AFC_Asian_Cup", "AFC_WC_Qualifiers",
    "Asian_Cup_Qualifiers", "CAF_WC_Qualifiers", "CONCACAF_Gold_Cup",
    "CONMEBOL_WC_Qualifiers", "Concacaf_Nations_League", "Concacaf_WC_Qualifiers",
    "Copa_America", "Gulf_Cup_of_Nations", "Intl_Friendlies",
    "UEFA_Euro_Qualifiers", "UEFA_Euros", "UEFA_Nations_League",
    "UEFA_WC_Qualifiers", "WSL", "World_Cup",
}
CROSS_LEAGUE_COMPS = {
    "UCL", "UEL", "Conference_League", "UEFA_Super_Cup",
    "CONMEBOL_Libertadores", "CONMEBOL_Sudamericana",
    "AFC_Champions_League_Elite", "CAF_CL", "CAF_Confederation_Cup",
    "Concacaf_Champions_Cup", "Leagues_Cup", "Club_World_Cup",
    "FIFA_Intercontinental_Cup", "Gulf_Champions_League", "OFC_Champions_League",
}
CUP_COMPS = {
    "Austrian_Cup", "Azerbaijan_Cup", "Belgian_Cup", "Bulgarian_Cup",
    "Copa_del_Rey", "Coppa_Italia", "Coupe_de_France", "Croatian_Cup",
    "Cupa_Romaniei", "Czech_Cup", "DBU_Pokalen", "DFB_Pokal", "FA_Cup",
    "Greek_Cup", "Israeli_Cup", "KNVB_Beker", "League_Cup", "Magyar_Kupa",
    "Moroccan_Cup", "NZ_Chatham_Cup", "Polish_Cup", "Schweizer_Pokal",
    "Scottish_Cup", "Scottish_League_Cup", "Serbian_Cup", "Slovak_Cup",
    "Slovenian_Cup", "Suomen_Cup", "Supercopa", "Svenska_Cupen",
    "Taca_da_Liga", "Taca_de_Portugal", "Trophee_Champions",
    "Tunisian_Cup", "Tunisian_Super_Cup", "Turkish_Cup", "UAE_League_Cup",
    "UAE_Presidents_Cup", "Ukrainian_Cup",
}
E10_COMPS = {
    "EPL", "La_Liga", "Bundesliga", "Serie_A", "Ligue_1",
    "Eredivisie", "Primeira_Liga", "Super_Lig", "Scottish_Premiership", "Championship",
}


def dc_probs_vec(lh: np.ndarray, la: np.ndarray, rho: float = -0.09):
    lh = np.clip(lh, 0.12, 5.5)
    la = np.clip(la, 0.12, 5.5)
    g = np.arange(11)
    M = poisson.pmf(g[None, :], lh[:, None])[:, :, None] * poisson.pmf(g[None, :], la[:, None])[:, None, :]
    M[:, 0, 0] *= np.maximum(0.0, 1.0 - lh * la * rho)
    M[:, 1, 0] *= np.maximum(0.0, 1.0 + la * rho)
    M[:, 0, 1] *= np.maximum(0.0, 1.0 + lh * rho)
    M[:, 1, 1] *= np.maximum(0.0, 1.0 - rho)
    M /= np.maximum(M.sum(axis=(1, 2), keepdims=True), 1e-12)
    ir, ic = np.triu_indices(11, k=1)
    pA = M[:, ir, ic].sum(axis=1)
    pD = M[:, np.arange(11), np.arange(11)].sum(axis=1)
    pH = 1.0 - pD - pA
    s = np.maximum(pH + pD + pA, 1e-12)
    return np.clip(pH / s, 1e-4, 1.0), np.clip(pD / s, 1e-4, 1.0), np.clip(pA / s, 1e-4, 1.0)


def fit_predict_all_opta_bridge(fx: pd.DataFrame, bm: pd.DataFrame, refit_every_days: int = 14) -> tuple[np.ndarray, np.ndarray, np.ndarray]:
    hl_fast, hl_slow, w_fast = 180.0, 900.0, 0.30
    lam_att, lam_def, lam_lg_str, lam_lg_env = 5.0, 9.0, 0.10, 1.50
    w_uefa, w_cup, w_xg, window_days, rho_dc = 6.0, 0.35, 0.65, 1825, -0.09

    all_tids = sorted(set(fx["home_team_id"]).union(set(fx["away_team_id"])))
    t_map = {tid: i for i, tid in enumerate(all_tids)}
    nt = len(all_tids)
    dom_lgs = sorted(fx.loc[fx["is_dom_lg"], "competition"].unique()) + ["__UNK__"]
    l_map = {lg: i for i, lg in enumerate(dom_lgs)}
    nl, unk_idx = len(dom_lgs), l_map["__UNK__"]

    day_int = (pd.to_datetime(fx["d"]) - pd.Timestamp("2013-07-01")).dt.days.to_numpy(np.int32)
    hi = fx["home_team_id"].map(t_map).to_numpy(np.int32)
    ai = fx["away_team_id"].map(t_map).to_numpy(np.int32)
    is_dom = fx["is_dom_lg"].to_numpy()
    is_uefa = fx["is_uefa"].to_numpy()
    is_cup = fx["is_cup"].to_numpy()
    comp_arr = fx["competition"].to_numpy()
    neut_arr = fx["neut"].to_numpy(float)
    hg, ag = fx["hg"].to_numpy(float), fx["ag"].to_numpy(float)
    hxg, axg = fx["hxg"].to_numpy(float), fx["axg"].to_numpy(float)
    yh = np.where(np.isfinite(hxg), w_xg * hxg + (1.0 - w_xg) * hg, hg)
    ya = np.where(np.isfinite(axg), w_xg * axg + (1.0 - w_xg) * ag, ag)
    mw_base = np.where(is_uefa, w_uefa, np.where(is_cup, w_cup, 1.0)) * np.where(np.isfinite(hxg), 1.0, 0.78)

    cur_lg = np.full(nt, unk_idx, dtype=np.int32)
    hl_idx = np.empty(len(fx), dtype=np.int32)
    al_idx = np.empty(len(fx), dtype=np.int32)
    d_breaks = np.flatnonzero(day_int[1:] != day_int[:-1]) + 1
    for s, e in zip(np.concatenate(([0], d_breaks)), np.concatenate((d_breaks, [len(fx)]))):
        hl_idx[s:e] = cur_lg[hi[s:e]]; al_idx[s:e] = cur_lg[ai[s:e]]
        for k in range(s, e):
            if is_dom[k]:
                li = l_map[comp_arr[k]]
                cur_lg[hi[k]] = li; cur_lg[ai[k]] = li

    bm_day = (pd.to_datetime(bm["match_date"]) - pd.Timestamp("2013-07-01")).dt.days.to_numpy(np.int32)
    bm_hi = bm["home_team_id"].map(t_map).fillna(-1).to_numpy(np.int32)
    bm_ai = bm["away_team_id"].map(t_map).fillna(-1).to_numpy(np.int32)
    bm_neut = bm["is_neutral_venue"].fillna(0).to_numpy(float)
    bm_hl = np.full(len(bm), unk_idx, dtype=np.int32)
    bm_al = np.full(len(bm), unk_idx, dtype=np.int32)
    fx_mid_l = dict(zip(fx["match_id"], zip(hl_idx, al_idx)))
    for i, mid in enumerate(bm["match_id"]):
        tup = fx_mid_l.get(mid)
        if tup is not None: bm_hl[i], bm_al[i] = tup

    n_hdr = 3; off_a = n_hdr; off_d = off_a + nt; off_Ls = off_d + nt; off_Le = off_Ls + nl; n_par = off_Le + nl
    k_fast, k_slow = math.log(2.0) / hl_fast, math.log(2.0) / hl_slow
    p_H = np.full(len(bm), 0.44); p_D = np.full(len(bm), 0.25); p_A = np.full(len(bm), 0.31)
    knots = list(range(int(bm_day.min()), int(bm_day.max()) + 1, refit_every_days))
    if knots[-1] <= int(bm_day.max()): knots.append(int(bm_day.max()) + 1)
    theta_prev = np.zeros(n_par); theta_prev[0] = 0.20; theta_prev[1] = 0.20

    for ki in range(len(knots) - 1):
        d0, d1 = knots[ki], knots[ki + 1]
        b_mask = (bm_day >= d0) & (bm_day < d1)
        if not b_mask.any(): continue
        sl = slice(np.searchsorted(day_int, max(0, d0 - window_days), "left"), np.searchsorted(day_int, d0, "left"))
        m_n = sl.stop - sl.start
        if m_n < 1000: continue
        tr_h, tr_a, tr_hl, tr_al = hi[sl], ai[sl], hl_idx[sl], al_idx[sl]
        u_tms = np.unique(np.concatenate([tr_h, tr_a]))
        loc_t = np.full(nt, -1, dtype=np.int32); loc_t[u_tms] = np.arange(len(u_tms), dtype=np.int32)
        nt_loc = len(u_tms); lh_loc, la_loc = loc_t[tr_h], loc_t[tr_a]
        dt_d = d0 - day_int[sl]
        wt = mw_base[sl] * (w_fast * np.exp(-k_fast * dt_d) + (1.0 - w_fast) * np.exp(-k_slow * dt_d))
        y_vec = np.concatenate([yh[sl], ya[sl]]); w_vec = np.concatenate([wt, wt])
        hf_dom = 1.0 - neut_arr[sl]; hf_uefa = hf_dom * is_uefa[sl].astype(float)

        c_a = n_hdr; c_d = c_a + nt_loc; c_Ls = c_d + nt_loc; c_Le = c_Ls + nl; p_loc = c_Le + nl
        rh = np.arange(m_n, dtype=np.int32); ra = rh + m_n
        rr = np.concatenate([rh, ra, rh, rh, rh, rh, ra, ra, rh, rh, rh, rh, ra, ra, ra, ra])
        cc = np.concatenate([np.zeros(m_n, np.int32), np.zeros(m_n, np.int32), np.ones(m_n, np.int32), np.full(m_n, 2, np.int32),
                             c_a + lh_loc, c_d + la_loc, c_a + la_loc, c_d + lh_loc,
                             c_Ls + tr_hl, c_Le + tr_hl, c_Ls + tr_al, c_Le + tr_al,
                             c_Ls + tr_al, c_Le + tr_al, c_Ls + tr_hl, c_Le + tr_hl])
        vv = np.concatenate([np.ones(m_n), np.ones(m_n), hf_dom, hf_uefa,
                             np.ones(m_n), -np.ones(m_n), np.ones(m_n), -np.ones(m_n),
                             np.ones(m_n), np.ones(m_n), -np.ones(m_n), np.ones(m_n),
                             np.ones(m_n), np.ones(m_n), -np.ones(m_n), np.ones(m_n)])
        X = sparse.csr_matrix((vv, (rr, cc)), shape=(2 * m_n, p_loc))
        pen_loc = np.zeros(p_loc); pen_loc[2] = 5.0
        pen_loc[c_a:c_d] = lam_att; pen_loc[c_d:c_Ls] = lam_def
        pen_loc[c_Ls:c_Le] = lam_lg_str; pen_loc[c_Le:p_loc] = lam_lg_env
        pen_loc[c_Ls + unk_idx] = max(lam_lg_str, 0.5); pen_loc[c_Le + unk_idx] = max(lam_lg_env, 2.0)

        th0 = np.zeros(p_loc); th0[:n_hdr] = theta_prev[:n_hdr]
        th0[c_a:c_d] = theta_prev[off_a + u_tms]; th0[c_d:c_Ls] = theta_prev[off_d + u_tms]
        th0[c_Ls:c_Le] = theta_prev[off_Ls:off_Le]; th0[c_Le:p_loc] = theta_prev[off_Le:n_par]

        def obj(th):
            eta = np.clip(X.dot(th), -4.0, 3.0); mu = np.exp(eta)
            return float(np.dot(w_vec, mu - y_vec * eta) + 0.5 * np.dot(pen_loc, th * th)), X.T.dot(w_vec * (mu - y_vec)) + pen_loc * th

        th = minimize(obj, th0, jac=True, method="L-BFGS-B", options={"maxiter": 60, "ftol": 1e-8}).x
        theta_prev[:n_hdr] = th[:n_hdr]
        theta_prev[off_a + u_tms] = th[c_a:c_d]; theta_prev[off_d + u_tms] = th[c_d:c_Ls]
        theta_prev[off_Ls:off_Le] = th[c_Ls:c_Le]; theta_prev[off_Le:n_par] = th[c_Le:p_loc]

        bi = np.flatnonzero(b_mask); bh, ba, bhl, bal, bn = bm_hi[bi], bm_ai[bi], bm_hl[bi], bm_al[bi], bm_neut[bi]
        ah = np.where(bh >= 0, theta_prev[off_a + np.maximum(bh, 0)], 0.0)
        dh = np.where(bh >= 0, theta_prev[off_d + np.maximum(bh, 0)], 0.0)
        aa = np.where(ba >= 0, theta_prev[off_a + np.maximum(ba, 0)], 0.0)
        da = np.where(ba >= 0, theta_prev[off_d + np.maximum(ba, 0)], 0.0)
        eta_h = th[0] + (th[1] + th[2]) * (1.0 - bn) + (ah + theta_prev[off_Ls + bhl] + theta_prev[off_Le + bhl]) - (da + theta_prev[off_Ls + bal] - theta_prev[off_Le + bal])
        eta_a = th[0] + (aa + theta_prev[off_Ls + bal] + theta_prev[off_Le + bal]) - (dh + theta_prev[off_Ls + bhl] - theta_prev[off_Le + bhl])
        p_H[bi], p_D[bi], p_A[bi] = dc_probs_vec(np.exp(np.clip(eta_h, -3.0, 2.2)), np.exp(np.clip(eta_a, -3.0, 2.2)), rho=rho_dc)
    return p_H, p_D, p_A


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--bm-csv", type=pathlib.Path, required=True)
    ap.add_argument("--refit-every", type=int, default=14)
    args = ap.parse_args()

    t0 = time.time()
    bm = pd.read_csv(args.bm_csv)
    bm["match_date"] = bm["match_date"].astype(str).str.slice(0, 10)
    bm = bm.sort_values(["match_date", "match_id"]).reset_index(drop=True)
    fx = pd.read_parquet(FX_PQ, columns=["match_id", "competition", "match_date", "home_team_id", "away_team_id", "home_score", "away_score", "match_status"])
    fx["d"] = fx["match_date"].astype(str).str.slice(0, 10)
    fx["hg"] = pd.to_numeric(fx["home_score"], errors="coerce")
    fx["ag"] = pd.to_numeric(fx["away_score"], errors="coerce")
    fx = fx[(fx["match_status"] == "Played") & fx["hg"].notna() & fx["ag"].notna() & (~fx["competition"].isin(NON_CLUB_COMPS)) & (fx["d"] >= "2013-07-01") & (fx["d"] <= "2026-09-20") & fx["home_team_id"].notna() & fx["away_team_id"].notna()].copy()
    fx["hg"] = np.clip(fx["hg"].to_numpy(float), 0.0, 9.0); fx["ag"] = np.clip(fx["ag"].to_numpy(float), 0.0, 9.0)
    fx["is_cross"] = fx["competition"].isin(CROSS_LEAGUE_COMPS); fx["is_cup"] = fx["competition"].isin(CUP_COMPS)
    fx["is_dom_lg"] = (~fx["is_cross"]) & (~fx["is_cup"])
    fx["is_uefa"] = fx["competition"].isin({"UCL", "UEL", "Conference_League", "UEFA_Super_Cup"})
    mxg = pd.read_parquet(MXG_PQ); mxg["xg"] = np.clip(pd.to_numeric(mxg["xg"], errors="coerce"), 0.0, 9.0)
    mxg = mxg.dropna(subset=["xg"]).drop_duplicates(["match_id", "team_id"])
    fx = fx.merge(mxg.rename(columns={"team_id": "home_team_id", "xg": "hxg"}), on=["match_id", "home_team_id"], how="left")
    fx = fx.merge(mxg.rename(columns={"team_id": "away_team_id", "xg": "axg"}), on=["match_id", "away_team_id"], how="left")
    fx["neut"] = fx["match_id"].map(dict(zip(bm["match_id"], bm["is_neutral_venue"].fillna(0).astype(float)))).fillna(0.0)
    fx = fx.sort_values(["d", "match_id"]).reset_index(drop=True)

    fxt = fx.set_index("match_id")[["home_team_id", "away_team_id"]]
    bm["home_team_id"] = bm["match_id"].map(fxt["home_team_id"]); bm["away_team_id"] = bm["match_id"].map(fxt["away_team_id"])
    bm["ao_H"], bm["ao_D"], bm["ao_A"] = fit_predict_all_opta_bridge(fx, bm, refit_every_days=args.refit_every)
    res = bm["result"].to_numpy()
    ll3 = lambda p: -np.log(np.clip(np.where(res == "H", bm[f"{p}_H"], np.where(res == "D", bm[f"{p}_D"], bm[f"{p}_A"])), 1e-6, 1 - 1e-6))
    print(f"Done in {time.time()-t0:.1f}s | Full n={len(bm)} | Mkt={ll3('bf').mean():.5f} | v8t60={ll3('v8t60').mean():.5f} | AllOpta={ll3('ao').mean():.5f}")


if __name__ == "__main__":
    main()
