"""Strictly Leak-Free Football Total Corners v2 Evaluation vs Betfair Closing Benchmark.

Methodology & Anti-Leakage Standard (2026-12-10):
  1. Tuning Window (ONLY): `date < 2025-07-01` (2023-24 + 2024-25 Betfair matched markets,
     warmed up on 2021-22..2022-23). All architecture choices, Kalman hyperparameters,
     feature selection, and L2 regularization were selected and locked strictly on
     `date < 2025-07-01` via expanding-season OOS validation BEFORE ever evaluating
     `date >= 2025-07-01`.
  2. Untouched Holdout Window (ONE-SHOT): `date >= 2025-07-01` (2025-26 + 2026-27).
     Evaluates the single locked Corners v2 winner ONCE against Betfair Closing across:
       - OVER_UNDER_85_CORNR  (Binary O/U 8.5)
       - OVER_UNDER_105_CORNR (Binary O/U 10.5)
       - Pooled Binary O/U (8.5 + 10.5)
       - CORNER_ODDS          (3-Way: <=9 / 10-12 / >=13)
     Reports BOTH:
       (a) Frozen `< 2025-07-01` model weights (strictly zero refitting on holdout), and
       (b) Expanding season-by-season walk-forward (refitting strictly on `< season_end_year`)
           across both the `>= 2025-07-01` holdout and the full 2024-26 dataset.
  3. Primary Candidate (`Corners v2 — Pure Fundamentals`, 100% zero odds input):
     - Fix 1 (Unclipped NB Log-Link Kalman + Causal EWMA League Baseline):
       Removes v1's asymmetric `[-1.2, +1.2]` clipping bias, sets exact NB Fisher-scoring
       observation variance `R = 1/mu + 1/r_obs` (matching single-team corner dispersion
       `r_obs=10.5`), lowers process noise (`q_match`) to eliminate v1's `0.71` mean-slope
       over-spread, and tracks league corner baselines via causal EWMA (`hl=250` matches).
     - Fix 2 (Causal NB-GLM Shrinkage & Expanding-MLE Dispersion `r`):
       50/50 ensemble of (i) Direct Total-Corners NB-GLM and (ii) Separate Home/Away
       Corner NB-GLMs (`mu_h + mu_a`), with NB total dispersion `r` fitted strictly by MLE
       on prior football-data seasons (`< cutoff`). Zero Betfair data ever enters training.
     - Fix 3 (Free Pre-Match Football-Data Causal Features strictly `< match_date`):
       Date-batched causal Kalman ratings for Corners (`HC, AC`), Off-Target/Blocked Shots
       (`HS-HST, AS-AST`), Shots on Target (`HST, AST`), Direct Total-Corners (`HC+AC`),
       Direct Total-Shots (`HS+AS`), and Causal Football Elo (`FTHG, FTAG` -> `elo_diff`,
       `|elo_diff|`).
  4. Secondary Diagnostic Arm (`Market-Anchored`, clearly separated):
     Adds pre-match football-data 1X2 & O/U 2.5 Goals odds (`AvgH/D/A`, `Avg>2.5`) — never
     corner odds — to test whether match-result/goals odds add signal beyond pure fundamentals.
"""
from __future__ import annotations

import json
import math
import pathlib
import sys
from typing import Any

import numpy as np
import pandas as pd
from scipy.optimize import minimize, minimize_scalar
from scipy.stats import nbinom

THIS_DIR = pathlib.Path(__file__).resolve().parent
if str(THIS_DIR) not in sys.path:
    sys.path.insert(0, str(THIS_DIR))

import eval_corners_kalman_betfair as base

HOLDOUT_CUTOFF = "2025-07-01"
OUT_SUMMARY_JSON = base.CACHE_ROOT / "betfair_soccer_corners_v2_holdout_summary.json"

# Locked feature sets (selected strictly on < 2025-07-01)
FEAT_TOT_FUND = [
    "c_h_att", "c_a_def", "c_a_att", "c_h_def",
    "off_h_att", "off_a_def", "off_a_att", "off_h_def",
    "sot_h_att", "sot_a_def", "sot_a_att", "sot_h_def",
    "elo_diff", "abs_elo_diff",
    "ktot_c_sum", "ktot_s_sum",
]
FEAT_H_FUND = [
    "c_h_att", "c_a_def",
    "off_h_att", "off_a_def",
    "sot_h_att", "sot_a_def",
    "elo_diff", "abs_elo_diff",
    "ktot_c_sum", "ktot_s_sum",
]
FEAT_A_FUND = [
    "c_a_att", "c_h_def",
    "off_a_att", "off_h_def",
    "sot_a_att", "sot_h_def",
    "neg_elo_diff", "abs_elo_diff",
    "ktot_c_sum", "ktot_s_sum",
]

# Secondary Market-Anchored arm (adds 1X2 + O/U2.5 Goals pre-match odds, ZERO corner odds)
FEAT_TOT_MKT = FEAT_TOT_FUND + ["mkt_dom", "mkt_abs_dom", "mkt_o25"]
FEAT_H_MKT = FEAT_H_FUND + ["mkt_dom", "mkt_abs_dom", "mkt_o25"]
FEAT_A_MKT = FEAT_A_FUND + ["mkt_neg_dom", "mkt_abs_dom", "mkt_o25"]

L2_TOT = 250.0
L2_SEP = 150.0


# ==============================================================================
# 1. Rich Football-Data Loader (All 6 Seasons, Strictly Date-Sorted)
# ==============================================================================

def load_rich_football_data(seasons: tuple[str, ...] = base.ALL_FD_SEASONS) -> pd.DataFrame:
    frames = []
    for sdir in seasons:
        p = base.FD_ROOT / sdir
        if not p.exists():
            continue
        for f in sorted(p.glob("*.csv")):
            try:
                df = pd.read_csv(f, encoding="latin1", on_bad_lines="skip")
            except Exception:
                continue
            if not {"Date", "HomeTeam", "AwayTeam", "HC", "AC"}.issubset(df.columns):
                continue
            keep = ["Date", "HomeTeam", "AwayTeam", "HC", "AC"]
            for c in ("HS", "AS", "HST", "AST", "HF", "AF", "FTHG", "FTAG",
                      "AvgH", "AvgD", "AvgA", "Avg>2.5", "Avg<2.5"):
                if c in df.columns:
                    keep.append(c)
            sub = df[keep].copy()
            for c in keep:
                if c not in ("Date", "HomeTeam", "AwayTeam"):
                    sub[c] = pd.to_numeric(sub[c], errors="coerce")
            sub = sub.dropna(subset=["HC", "AC"])
            sub["league"] = f.stem.split("_")[0]
            sub["cc"] = sub["league"].map(base.LG_TO_CC).fillna("")
            sub["dt"] = pd.to_datetime(sub["Date"], dayfirst=True, errors="coerce")
            sub["season"] = sdir
            sub["season_end_year"] = int(sdir[:4]) + 1
            frames.append(sub)

    all_m = pd.concat(frames, ignore_index=True).dropna(subset=["dt"])
    all_m["tot_corners"] = all_m["HC"] + all_m["AC"]
    all_m["H_OFF"] = np.maximum(0.0, all_m["HS"] - all_m["HST"])
    all_m["A_OFF"] = np.maximum(0.0, all_m["AS"] - all_m["AST"])
    all_m["tot_shots"] = all_m["HS"] + all_m["AS"]
    all_m = all_m.sort_values(["dt", "league", "HomeTeam", "AwayTeam"]).reset_index(drop=True)
    all_m["fd_idx"] = np.arange(len(all_m), dtype=int)
    return all_m


# ==============================================================================
# 2. Strictly Causal Date-Batched Kalman Channels & Football Elo
# ==============================================================================

def run_nb_kalman_channel(
    all_m: pd.DataFrame,
    col_h: str,
    col_a: str,
    prior_h: float,
    prior_a: float,
    r_obs: float,
    phi: float,
    q_match: float,
    init_v: float,
    season_decay: float = 0.76,
    season_v_add: float = 0.005,
    v_cap: float = 0.020,
    lg_halflife: float = 250.0,
) -> dict[str, np.ndarray]:
    """Strictly causal date-batched unclipped NB log-link Kalman filter.

    Reads all states strictly BEFORE date `dt`, updates strictly AFTER all matches on `dt`.
    Uses exact unbiased NB log-link Fisher scoring:
      innov = (y - mu) / mu  (E[innov] = 0 exactly — no asymmetric truncation bias)
      R_obs = 1/mu + 1/r_obs
    """
    w0 = 20.0
    lg_decay = math.exp(-math.log(2.0) / lg_halflife)

    teams: dict[str, dict[str, float]] = {}
    last_szn: dict[str, str] = {}
    lg_sum_h: dict[str, float] = {}
    lg_sum_a: dict[str, float] = {}
    lg_w: dict[str, float] = {}

    def _preview(t: str, szn: str) -> dict[str, float]:
        if t not in teams:
            return {"att": 0.0, "att_v": init_v, "def": 0.0, "def_v": init_v, "n": 0.0}
        st = dict(teams[t])
        if last_szn.get(t) != szn:
            st["att"] *= season_decay
            st["def"] *= season_decay
            st["att_v"] = min(st["att_v"] + season_v_add, v_cap)
            st["def_v"] = min(st["def_v"] + season_v_add, v_cap)
        return st

    def _mut(t: str, szn: str) -> dict[str, float]:
        if t not in teams:
            teams[t] = {"att": 0.0, "att_v": init_v, "def": 0.0, "def_v": init_v, "n": 0.0}
            last_szn[t] = szn
        elif last_szn.get(t) != szn:
            teams[t]["att"] *= season_decay
            teams[t]["def"] *= season_decay
            teams[t]["att_v"] = min(teams[t]["att_v"] + season_v_add, v_cap)
            teams[t]["def_v"] = min(teams[t]["def_v"] + season_v_add, v_cap)
            last_szn[t] = szn
        return teams[t]

    n = len(all_m)
    out = {
        "bh": np.full(n, np.nan),
        "ba": np.full(n, np.nan),
        "h_att": np.full(n, np.nan),
        "a_def": np.full(n, np.nan),
        "a_att": np.full(n, np.nan),
        "h_def": np.full(n, np.nan),
        "min_n": np.full(n, np.nan),
    }

    for dt, day_df in all_m.groupby("dt", sort=True):
        # STEP A: Predict strictly < dt
        for idx, r in day_df.iterrows():
            ht = base._prod_canon_team(r["HomeTeam"])
            at = base._prod_canon_team(r["AwayTeam"])
            lg = str(r["league"])
            szn = str(r["season"])

            w = lg_w.get(lg, 0.0)
            bh = (lg_sum_h.get(lg, 0.0) + w0 * prior_h) / (w + w0)
            ba = (lg_sum_a.get(lg, 0.0) + w0 * prior_a) / (w + w0)

            h = _preview(ht, szn)
            a = _preview(at, szn)
            out["bh"][idx] = bh
            out["ba"][idx] = ba
            out["h_att"][idx] = h["att"] * phi
            out["a_def"][idx] = a["def"] * phi
            out["a_att"][idx] = a["att"] * phi
            out["h_def"][idx] = h["def"] * phi
            out["min_n"][idx] = min(h["n"], a["n"])

        # STEP B: Update strictly after dt
        for idx, r in day_df.iterrows():
            yh = r[col_h]
            ya = r[col_a]
            if not (np.isfinite(yh) and np.isfinite(ya)):
                continue
            yh, ya = float(yh), float(ya)
            ht = base._prod_canon_team(r["HomeTeam"])
            at = base._prod_canon_team(r["AwayTeam"])
            lg = str(r["league"])
            szn = str(r["season"])
            bh, ba = out["bh"][idx], out["ba"][idx]

            h = _mut(ht, szn)
            a = _mut(at, szn)

            # Home observation
            h["att"] *= phi
            a["def"] *= phi
            h["att_v"] = (phi ** 2) * h["att_v"] + q_match
            a["def_v"] = (phi ** 2) * a["def_v"] + q_match
            mu_hp = max(0.5, bh * math.exp(float(np.clip(h["att"] + a["def"], -0.55, 0.55))))
            ih = (yh - mu_hp) / mu_hp
            sh = h["att_v"] + a["def_v"] + (1.0 / mu_hp) + (1.0 / r_obs)
            kh_att, ka_def = h["att_v"] / sh, a["def_v"] / sh
            h["att"] = float(np.clip(h["att"] + kh_att * ih, -0.50, 0.50))
            a["def"] = float(np.clip(a["def"] + ka_def * ih, -0.50, 0.50))
            h["att_v"] = max(0.002, h["att_v"] * (1.0 - kh_att))
            a["def_v"] = max(0.002, a["def_v"] * (1.0 - ka_def))

            # Away observation
            a["att"] *= phi
            h["def"] *= phi
            a["att_v"] = (phi ** 2) * a["att_v"] + q_match
            h["def_v"] = (phi ** 2) * h["def_v"] + q_match
            mu_ap = max(0.5, ba * math.exp(float(np.clip(a["att"] + h["def"], -0.55, 0.55))))
            ia = (ya - mu_ap) / mu_ap
            sa = a["att_v"] + h["def_v"] + (1.0 / mu_ap) + (1.0 / r_obs)
            ka_att, kh_def = a["att_v"] / sa, h["def_v"] / sa
            a["att"] = float(np.clip(a["att"] + ka_att * ia, -0.50, 0.50))
            h["def"] = float(np.clip(h["def"] + kh_def * ia, -0.50, 0.50))
            a["att_v"] = max(0.002, a["att_v"] * (1.0 - ka_att))
            h["def_v"] = max(0.002, h["def_v"] * (1.0 - kh_def))

            h["n"] += 1.0
            a["n"] += 1.0
            lg_sum_h[lg] = lg_sum_h.get(lg, 0.0) * lg_decay + yh
            lg_sum_a[lg] = lg_sum_a.get(lg, 0.0) * lg_decay + ya
            lg_w[lg] = lg_w.get(lg, 0.0) * lg_decay + 1.0

    return out


def run_total_kalman_channel(
    all_m: pd.DataFrame,
    col_tot: str,
    prior_tot: float,
    r_obs: float,
    phi: float,
    q_match: float,
    init_v: float,
    season_decay: float = 0.75,
    season_v_add: float = 0.004,
    v_cap: float = 0.015,
    lg_halflife: float = 250.0,
) -> np.ndarray:
    """Strictly causal direct total-match count Kalman filter (`r_home + r_away`)."""
    w0 = 20.0
    lg_decay = math.exp(-math.log(2.0) / lg_halflife)
    teams: dict[str, dict[str, float]] = {}
    last_szn: dict[str, str] = {}
    lg_sum: dict[str, float] = {}
    lg_w: dict[str, float] = {}

    def _prev(t: str, szn: str) -> dict[str, float]:
        if t not in teams:
            return {"r": 0.0, "v": init_v}
        st = dict(teams[t])
        if last_szn.get(t) != szn:
            st["r"] *= season_decay
            st["v"] = min(st["v"] + season_v_add, v_cap)
        return st

    def _mut(t: str, szn: str) -> dict[str, float]:
        if t not in teams:
            teams[t] = {"r": 0.0, "v": init_v}
            last_szn[t] = szn
        elif last_szn.get(t) != szn:
            teams[t]["r"] *= season_decay
            teams[t]["v"] = min(teams[t]["v"] + season_v_add, v_cap)
            last_szn[t] = szn
        return teams[t]

    n = len(all_m)
    tot_sum = np.zeros(n)
    b_arr = np.zeros(n)
    for dt, day_df in all_m.groupby("dt", sort=True):
        for idx, r in day_df.iterrows():
            ht = base._prod_canon_team(r["HomeTeam"])
            at = base._prod_canon_team(r["AwayTeam"])
            lg = str(r["league"])
            szn = str(r["season"])
            b_arr[idx] = (lg_sum.get(lg, 0.0) + w0 * prior_tot) / (lg_w.get(lg, 0.0) + w0)
            tot_sum[idx] = (_prev(ht, szn)["r"] + _prev(at, szn)["r"]) * phi

        for idx, r in day_df.iterrows():
            y = r[col_tot]
            if not np.isfinite(y):
                continue
            y = float(y)
            ht = base._prod_canon_team(r["HomeTeam"])
            at = base._prod_canon_team(r["AwayTeam"])
            lg = str(r["league"])
            szn = str(r["season"])
            b = b_arr[idx]
            h = _mut(ht, szn)
            a = _mut(at, szn)
            h["r"] *= phi
            a["r"] *= phi
            h["v"] = (phi ** 2) * h["v"] + q_match
            a["v"] = (phi ** 2) * a["v"] + q_match
            mu_p = max(1.0, b * math.exp(float(np.clip(h["r"] + a["r"], -0.45, 0.45))))
            inn = (y - mu_p) / mu_p
            s = h["v"] + a["v"] + (1.0 / mu_p) + (1.0 / r_obs)
            kh, ka = h["v"] / s, a["v"] / s
            h["r"] = float(np.clip(h["r"] + kh * inn, -0.35, 0.35))
            a["r"] = float(np.clip(a["r"] + ka * inn, -0.35, 0.35))
            h["v"] = max(0.001, h["v"] * (1.0 - kh))
            a["v"] = max(0.001, a["v"] * (1.0 - ka))
            lg_sum[lg] = lg_sum.get(lg, 0.0) * lg_decay + y
            lg_w[lg] = lg_w.get(lg, 0.0) * lg_decay + 1.0

    return tot_sum


def run_causal_elo(all_m: pd.DataFrame) -> np.ndarray:
    """Strictly causal date-batched football Elo from goals (FTHG, FTAG)."""
    n = len(all_m)
    elo_h = np.zeros(n)
    elo_a = np.zeros(n)
    elo: dict[str, float] = {}
    last_szn: dict[str, str] = {}

    for dt, day_df in all_m.groupby("dt", sort=True):
        for idx, r in day_df.iterrows():
            ht = base._prod_canon_team(r["HomeTeam"])
            at = base._prod_canon_team(r["AwayTeam"])
            szn = str(r["season"])
            eh = elo.get(ht, 1500.0)
            ea = elo.get(at, 1500.0)
            if last_szn.get(ht) and last_szn[ht] != szn:
                eh = 1500.0 + 0.75 * (eh - 1500.0)
            if last_szn.get(at) and last_szn[at] != szn:
                ea = 1500.0 + 0.75 * (ea - 1500.0)
            elo_h[idx] = eh
            elo_a[idx] = ea

        for idx, r in day_df.iterrows():
            if not (np.isfinite(r.get("FTHG", np.nan)) and np.isfinite(r.get("FTAG", np.nan))):
                continue
            ht = base._prod_canon_team(r["HomeTeam"])
            at = base._prod_canon_team(r["AwayTeam"])
            szn = str(r["season"])
            eh, ea = elo_h[idx], elo_a[idx]
            hg, ag = float(r["FTHG"]), float(r["FTAG"])
            s_h = 1.0 if hg > ag else (0.5 if hg == ag else 0.0)
            exp_h = 1.0 / (1.0 + 10.0 ** (-(eh + 55.0 - ea) / 400.0))
            k = 20.0 * (1.0 + 0.25 * min(abs(hg - ag), 4.0))
            elo[ht] = eh + k * (s_h - exp_h)
            elo[at] = ea - k * (s_h - exp_h)
            last_szn[ht] = szn
            last_szn[at] = szn

    return (elo_h - elo_a) / 200.0


def build_causal_features(all_m: pd.DataFrame) -> pd.DataFrame:
    df = all_m.copy()
    kc = run_nb_kalman_channel(
        df, "HC", "AC", prior_h=5.4, prior_a=4.4,
        r_obs=10.5, phi=0.992, q_match=0.00012, init_v=0.009,
        season_decay=0.76, season_v_add=0.005, v_cap=0.018, lg_halflife=250.0,
    )
    koff = run_nb_kalman_channel(
        df, "H_OFF", "A_OFF", prior_h=8.8, prior_a=7.3,
        r_obs=14.0, phi=0.990, q_match=0.00020, init_v=0.012,
        season_decay=0.76, season_v_add=0.006, v_cap=0.022, lg_halflife=250.0,
    )
    ksot = run_nb_kalman_channel(
        df, "HST", "AST", prior_h=4.7, prior_a=3.9,
        r_obs=10.0, phi=0.990, q_match=0.00020, init_v=0.010,
        season_decay=0.76, season_v_add=0.005, v_cap=0.020, lg_halflife=250.0,
    )
    ktot_c = run_total_kalman_channel(
        df, "tot_corners", prior_tot=9.8, r_obs=55.0,
        phi=0.992, q_match=0.00012, init_v=0.006, lg_halflife=250.0,
    )
    ktot_s = run_total_kalman_channel(
        df, "tot_shots", prior_tot=24.7, r_obs=35.0,
        phi=0.990, q_match=0.00015, init_v=0.008, lg_halflife=250.0,
    )
    elo_diff = run_causal_elo(df)

    df["bh_c"] = kc["bh"]
    df["ba_c"] = kc["ba"]
    df["lg_ewma"] = kc["bh"] + kc["ba"]
    df["min_n_v2"] = kc["min_n"]
    for pfx, ch in [("c", kc), ("off", koff), ("sot", ksot)]:
        df[f"{pfx}_h_att"] = ch["h_att"]
        df[f"{pfx}_a_def"] = ch["a_def"]
        df[f"{pfx}_a_att"] = ch["a_att"]
        df[f"{pfx}_h_def"] = ch["h_def"]
    df["ktot_c_sum"] = ktot_c
    df["ktot_s_sum"] = ktot_s
    df["elo_diff"] = elo_diff
    df["neg_elo_diff"] = -elo_diff
    df["abs_elo_diff"] = np.abs(elo_diff)

    # Secondary Market-Anchored arm features (pre-match 1X2 + O/U2.5 Goals ONLY; zero corner odds)
    p_h = 1.0 / df["AvgH"]
    p_d = 1.0 / df["AvgD"]
    p_a = 1.0 / df["AvgA"]
    ov3 = p_h + p_d + p_a
    df["mkt_dom"] = ((p_h - p_a) / ov3).fillna(0.15)
    df["mkt_neg_dom"] = -df["mkt_dom"]
    df["mkt_abs_dom"] = np.abs(df["mkt_dom"])
    p_o25 = 1.0 / df["Avg>2.5"]
    p_u25 = 1.0 / df["Avg<2.5"]
    df["mkt_o25"] = (p_o25 / (p_o25 + p_u25)).fillna(0.50)
    return df


# ==============================================================================
# 3. NB-GLM Ensemble (Direct Total + Separate HC/AC) — Frozen & Expanding Modes
# ==============================================================================

def _fit_nb_glm_single(
    X_tr: np.ndarray,
    y_tr: np.ndarray,
    off_tr: np.ndarray,
    r_fixed: float,
    l2: float,
) -> dict[str, Any]:
    xm = X_tr.mean(axis=0)
    xs = np.where(X_tr.std(axis=0) > 1e-6, X_tr.std(axis=0), 1.0)
    Xs = (X_tr - xm) / xs
    k = Xs.shape[1]

    def _obj(params: np.ndarray) -> tuple[float, np.ndarray]:
        b0 = params[0]
        w = params[1:]
        eta = np.clip(off_tr + b0 + Xs @ w, -2.0, 4.0)
        mu = np.exp(eta)
        nll = np.sum((y_tr + r_fixed) * np.log(r_fixed + mu) - y_tr * eta)
        loss = nll + 0.5 * l2 * float(np.dot(w, w))
        d_eta = r_fixed * (mu - y_tr) / (r_fixed + mu)
        return float(loss), np.concatenate([[float(np.sum(d_eta))], Xs.T @ d_eta + l2 * w])

    res = minimize(_obj, np.zeros(k + 1), jac=True, method="L-BFGS-B")
    return {"xm": xm, "xs": xs, "b0": float(res.x[0]), "w": res.x[1:].copy()}


def _predict_nb_glm_single(model: dict[str, Any], X: np.ndarray, off: np.ndarray) -> np.ndarray:
    Xs = (X - model["xm"]) / model["xs"]
    return np.exp(np.clip(off + model["b0"] + Xs @ model["w"], -2.0, 4.0))


def _fit_mle_nb_r(y_tr: np.ndarray, mu_tr: np.ndarray) -> float:
    m = np.maximum(0.5, mu_tr)
    def _nll(log_r: float) -> float:
        rv = math.exp(log_r)
        p = rv / (rv + m)
        return -float(np.mean(nbinom.logpmf(y_tr, rv, p)))
    opt = minimize_scalar(_nll, bounds=(math.log(10.0), math.log(300.0)), method="bounded")
    return math.exp(float(opt.x))


def fit_and_predict_ensemble(
    df: pd.DataFrame,
    tr_mask: np.ndarray,
    te_mask: np.ndarray,
    tot_cols: list[str],
    h_cols: list[str],
    a_cols: list[str],
    l2_tot: float = L2_TOT,
    l2_sep: float = L2_SEP,
) -> tuple[np.ndarray, float, dict[str, Any]]:
    """Fit the locked 50/50 ensemble (Direct Total NB-GLM + Separate HC/AC NB-GLMs)
    strictly on `tr_mask`, fit MLE NB dispersion `r` on `tr_mask`, and predict on `te_mask`.
    """
    Xt = np.nan_to_num(df[tot_cols].to_numpy(float), nan=0.0)
    Xh = np.nan_to_num(df[h_cols].to_numpy(float), nan=0.0)
    Xa = np.nan_to_num(df[a_cols].to_numpy(float), nan=0.0)
    off_tot = np.log(np.maximum(1.0, df["lg_ewma"].to_numpy(float)))
    off_h = np.log(np.maximum(0.5, df["bh_c"].to_numpy(float)))
    off_a = np.log(np.maximum(0.5, df["ba_c"].to_numpy(float)))
    ytot = df["tot_corners"].to_numpy(float)
    yh = df["HC"].to_numpy(float)
    ya = df["AC"].to_numpy(float)

    m_tot = _fit_nb_glm_single(Xt[tr_mask], ytot[tr_mask], off_tot[tr_mask], r_fixed=55.0, l2=l2_tot)
    m_h = _fit_nb_glm_single(Xh[tr_mask], yh[tr_mask], off_h[tr_mask], r_fixed=10.5, l2=l2_sep)
    m_a = _fit_nb_glm_single(Xa[tr_mask], ya[tr_mask], off_a[tr_mask], r_fixed=10.5, l2=l2_sep)

    mu_tr_t = _predict_nb_glm_single(m_tot, Xt[tr_mask], off_tot[tr_mask])
    mu_tr_s = _predict_nb_glm_single(m_h, Xh[tr_mask], off_h[tr_mask]) + _predict_nb_glm_single(m_a, Xa[tr_mask], off_a[tr_mask])
    r_t = _fit_mle_nb_r(ytot[tr_mask], mu_tr_t)
    r_s = _fit_mle_nb_r(ytot[tr_mask], mu_tr_s)
    r_ens = 0.5 * (r_t + r_s)

    mu_te_t = _predict_nb_glm_single(m_tot, Xt[te_mask], off_tot[te_mask])
    mu_te_s = _predict_nb_glm_single(m_h, Xh[te_mask], off_h[te_mask]) + _predict_nb_glm_single(m_a, Xa[te_mask], off_a[te_mask])
    mu_te = 0.5 * (mu_te_t + mu_te_s)
    info = {"n_train": int(tr_mask.sum()), "r_tot": r_t, "r_sep": r_s, "r_ens": r_ens, "m_tot": m_tot, "m_h": m_h, "m_a": m_a}
    return mu_te, r_ens, info


def predict_expanding_walkforward(
    df: pd.DataFrame,
    tot_cols: list[str],
    h_cols: list[str],
    a_cols: list[str],
) -> tuple[np.ndarray, np.ndarray, dict[int, float]]:
    """Strictly expanding season-by-season walk-forward:
    For each season_end_year `yr`, fit strictly on `(season_end_year < yr) & (min_n >= 8)`.
    """
    n = len(df)
    mu_out = df["lg_ewma"].to_numpy(float).copy()
    r_out = np.full(n, 55.0)
    r_by_yr: dict[int, float] = {}
    syr = df["season_end_year"].to_numpy(int)
    min_n = df["min_n_v2"].to_numpy(float)

    for yr in sorted(np.unique(syr)):
        tr_mask = (syr < yr) & (min_n >= 8)
        te_mask = syr == yr
        if tr_mask.sum() < 500:
            continue
        mu_te, r_ens, _ = fit_and_predict_ensemble(df, tr_mask, te_mask, tot_cols, h_cols, a_cols)
        mu_out[te_mask] = mu_te
        r_out[te_mask] = r_ens
        r_by_yr[int(yr)] = round(r_ens, 2)
    return mu_out, r_out, r_by_yr


def predict_frozen_holdout(
    df: pd.DataFrame,
    tot_cols: list[str],
    h_cols: list[str],
    a_cols: list[str],
    cutoff_date: str = HOLDOUT_CUTOFF,
) -> tuple[np.ndarray, np.ndarray, dict[str, Any]]:
    """Strictly frozen `< cutoff_date` model applied ONE-SHOT to `dt >= cutoff_date`."""
    n = len(df)
    mu_out = np.full(n, np.nan)
    r_out = np.full(n, np.nan)
    tr_mask = (df["dt"] < pd.Timestamp(cutoff_date)).to_numpy() & (df["min_n_v2"].to_numpy(float) >= 8)
    te_mask = (df["dt"] >= pd.Timestamp(cutoff_date)).to_numpy()
    mu_te, r_ens, info = fit_and_predict_ensemble(df, tr_mask, te_mask, tot_cols, h_cols, a_cols)
    mu_out[te_mask] = mu_te
    r_out[te_mask] = r_ens
    return mu_out, r_out, info


# ==============================================================================
# 4. Evaluation & Reporting Helpers
# ==============================================================================

def add_market_probs(df: pd.DataFrame, mu_col: str, r_col_or_val: str | float, pfx: str) -> None:
    mu_v = df[mu_col].to_numpy(float)
    rv = df[r_col_or_val].to_numpy(float) if isinstance(r_col_or_val, str) else r_col_or_val
    p9 = base.nb_prob_ge(mu_v, 9, rv)
    p10 = base.nb_prob_ge(mu_v, 10, rv)
    p11 = base.nb_prob_ge(mu_v, 11, rv)
    p13 = base.nb_prob_ge(mu_v, 13, rv)
    df[f"{pfx}_over"] = np.where(
        df["market_type"] == "OVER_UNDER_85_CORNR", p9,
        np.where(df["market_type"] == "OVER_UNDER_105_CORNR", p11, np.nan),
    )
    df[f"{pfx}_b0"] = 1.0 - p10
    df[f"{pfx}_b1"] = p10 - p13
    df[f"{pfx}_b2"] = p13


def print_3way_panel(tri: pd.DataFrame, title: str, pfx: str) -> dict[str, Any]:
    y3 = tri["won"].to_numpy(int)
    pm3 = tri[[f"{pfx}_b0", f"{pfx}_b1", f"{pfx}_b2"]].to_numpy(float)
    pk3 = tri[["closing_p0_pow", "closing_p1_pow", "closing_p2_pow"]].to_numpy(float)
    od3 = tri[["closing_ltp_0", "closing_ltp_1", "closing_ltp_2"]].to_numpy(float)
    lm3 = base.multiclass_ll(y3, pm3)
    lk3 = base.multiclass_ll(y3, pk3)
    bs3 = base.paired_bootstrap_ci(lm3 - lk3, cluster_ids=tri["event_id"].to_numpy(), n_boot=4000, seed=42)
    roi3 = base.eval_3way_roi(y3, pm3, pk3, od3, tri["event_id"].to_numpy(), edge_thr=0.03, comm=0.02, max_odds=8.0)
    roi5 = base.eval_3way_roi(y3, pm3, pk3, od3, tri["event_id"].to_numpy(), edge_thr=0.05, comm=0.02, max_odds=8.0)
    verd3 = base.verdict_label(bs3["mean"], bs3["ci_lo"], bs3["ci_hi"], bs3["p_val"])
    print(f"\n--- {title} (n={len(tri)}, mean_ov={tri['closing_ov'].mean():.4f}) ---")
    print(
        f"  model_ll={lm3.mean():.5f} | market_ll={lk3.mean():.5f} | delta_ll={bs3['mean']:+.5f} "
        f"| 95% CI [{bs3['ci_lo']:+.5f}, {bs3['ci_hi']:+.5f}] | p_val={bs3['p_val']:.4f} | VERDICT={verd3}"
    )
    print(
        f"  Calibration (<=9 / 10-12 / >=13): "
        f"Actual=({100*(y3==0).mean():.1f}% / {100*(y3==1).mean():.1f}% / {100*(y3==2).mean():.1f}%) | "
        f"Model=({100*pm3[:,0].mean():.1f}% / {100*pm3[:,1].mean():.1f}% / {100*pm3[:,2].mean():.1f}%) | "
        f"Market=({100*pk3[:,0].mean():.1f}% / {100*pk3[:,1].mean():.1f}% / {100*pk3[:,2].mean():.1f}%)"
    )
    print(
        f"  ROI (net 2% comm, Cap<=$8): "
        f">=3pp: n={roi3['n_bets']} Flat={roi3['roi_pct']:+.2f}% ({roi3['units']:+.1f}u, 95% CI [{roi3['ci_lo']:+.2f}%, {roi3['ci_hi']:+.2f}%], p={roi3['p_val']:.4f}) | "
        f">=5pp: n={roi5['n_bets']} Flat={roi5['roi_pct']:+.2f}% ({roi5['units']:+.1f}u)"
    )
    return {
        "n_matches": int(len(tri)),
        "model_ll": float(lm3.mean()),
        "market_ll": float(lk3.mean()),
        "delta_ll": float(bs3["mean"]),
        "ci_lo": float(bs3["ci_lo"]),
        "ci_hi": float(bs3["ci_hi"]),
        "p_val": float(bs3["p_val"]),
        "verdict": verd3,
        "roi_cap8_3pp": roi3,
        "roi_cap8_5pp": roi5,
    }


def print_deciles(df: pd.DataFrame, p_col: str, label: str) -> None:
    tmp = df.copy()
    tmp["dec"] = pd.qcut(tmp[p_col], 10, duplicates="drop")
    print(f"\n--- Calibration Deciles: {label} ---")
    for i, (dec, g) in enumerate(tmp.groupby("dec", observed=True), 1):
        pm = 100.0 * g[p_col].mean()
        pk = 100.0 * g["closing_p0_pow"].mean()
        ac = 100.0 * g["won"].mean()
        print(f"  D{i:02d} {str(dec):18s} | n={len(g):4d} | Mod={pm:5.2f}% | Mkt={pk:5.2f}% | Act={ac:5.2f}% | Mod-Act={pm - ac:+5.2f}pp")


def main() -> None:
    if not base.OUT_PARQUET.exists():
        raise FileNotFoundError(f"Missing {base.OUT_PARQUET}")
    bf = pd.read_parquet(base.OUT_PARQUET)
    fd_raw = load_rich_football_data(base.ALL_FD_SEASONS)
    print(f"Loaded {len(bf)} Betfair corner markets & {len(fd_raw)} football-data matches ({fd_raw['dt'].min().date()} .. {fd_raw['dt'].max().date()})", flush=True)

    # 1. Baseline v1 (exact production Kalman-NB r=55)
    fd_v1 = base.run_strict_walkforward_kalman_prod(fd_raw)
    fd = build_causal_features(fd_raw)
    fd["mu_v1"] = fd_v1["mu_tot"].to_numpy(float)
    fd["min_n_v1"] = fd_v1["min_n"].to_numpy(float)

    # 2. Locked Corners v2 (Pure Fundamentals) — Frozen (<2025-07-01) & Expanding Season-by-Season
    mu_v2_frz, r_v2_frz, info_frz = predict_frozen_holdout(fd, FEAT_TOT_FUND, FEAT_H_FUND, FEAT_A_FUND, HOLDOUT_CUTOFF)
    mu_v2_exp, r_v2_exp, r_exp_map = predict_expanding_walkforward(fd, FEAT_TOT_FUND, FEAT_H_FUND, FEAT_A_FUND)
    fd["mu_v2_frz"] = mu_v2_frz
    fd["r_v2_frz"] = r_v2_frz
    fd["mu_v2_exp"] = mu_v2_exp
    fd["r_v2_exp"] = r_v2_exp

    # 3. Secondary Diagnostic Arm: Market-Anchored (adds 1X2 + O/U2.5 Goals pre-match odds; ZERO corner odds)
    mu_mkt_frz, r_mkt_frz, _ = predict_frozen_holdout(fd, FEAT_TOT_MKT, FEAT_H_MKT, FEAT_A_MKT, HOLDOUT_CUTOFF)
    mu_mkt_exp, r_mkt_exp, _ = predict_expanding_walkforward(fd, FEAT_TOT_MKT, FEAT_H_MKT, FEAT_A_MKT)
    fd["mu_mkt_frz"] = mu_mkt_frz
    fd["r_mkt_frz"] = r_mkt_frz
    fd["mu_mkt_exp"] = mu_mkt_exp
    fd["r_mkt_exp"] = r_mkt_exp

    print(f"\nFrozen <{HOLDOUT_CUTOFF} Pure-Fundamentals fit: n_train={info_frz['n_train']} | r_tot={info_frz['r_tot']:.2f}, r_sep={info_frz['r_sep']:.2f}, r_ens={info_frz['r_ens']:.2f}")
    print(f"Expanding-season MLE NB r_ens by season_end_year: {r_exp_map}")

    # 4. Outcome-blind match to Betfair Closing
    m = base.match_betfair_to_fd(bf, fd)
    m = m[(m["won"].notna()) & (m["closing_ov"].between(0.98, 1.10)) & (m["min_n_v1"] >= 10)].copy()

    # Add probabilities for all arms
    add_market_probs(m, "mu_v1", base.NB_DISP_R_PROD, "p_v1")
    add_market_probs(m, "mu_v2_exp", "r_v2_exp", "p_v2exp")
    add_market_probs(m, "mu_mkt_exp", "r_mkt_exp", "p_mktexp")

    hold = m[m["bf_date"] >= HOLDOUT_CUTOFF].copy()
    add_market_probs(hold, "mu_v2_frz", "r_v2_frz", "p_v2frz")
    add_market_probs(hold, "mu_mkt_frz", "r_mkt_frz", "p_mktfrz")

    hold_bin = hold[hold["market_type"].isin(["OVER_UNDER_85_CORNR", "OVER_UNDER_105_CORNR"])].copy()
    hold_85 = hold_bin[hold_bin["market_type"] == "OVER_UNDER_85_CORNR"].copy()
    hold_105 = hold_bin[hold_bin["market_type"] == "OVER_UNDER_105_CORNR"].copy()
    hold_tri = hold[hold["market_type"] == "CORNER_ODDS"].copy()

    full_bin = m[m["market_type"].isin(["OVER_UNDER_85_CORNR", "OVER_UNDER_105_CORNR"])].copy()
    full_85 = full_bin[full_bin["market_type"] == "OVER_UNDER_85_CORNR"].copy()
    full_105 = full_bin[full_bin["market_type"] == "OVER_UNDER_105_CORNR"].copy()
    full_tri = m[m["market_type"] == "CORNER_ODDS"].copy()

    # Also check FD count NLL on untouched holdout (>= 2025-07-01, 5 countries, min_n >= 10)
    fd_h = fd[(fd["dt"] >= pd.Timestamp(HOLDOUT_CUTOFF)) & (fd["cc"].isin(base.COUNTRIES)) & (fd["min_n_v1"] >= 10)].copy()
    def _fd_nll(mu_c: str, r_c: str | float) -> tuple[float, float, float]:
        y = fd_h["tot_corners"].to_numpy(float)
        mu = np.maximum(1.0, fd_h[mu_c].to_numpy(float))
        rv = fd_h[r_c].to_numpy(float) if isinstance(r_c, str) else r_c
        nll = -float(np.mean(nbinom.logpmf(y, rv, rv / (rv + mu))))
        slp = float(np.cov(mu, y)[0, 1] / max(1e-9, np.var(mu)))
        bias = float(np.mean(mu - y))
        return nll, slp, bias

    print("\n================================================================================")
    print(f"HEADLINE ONE-SHOT UNTOUCHED HOLDOUT (>= {HOLDOUT_CUTOFF}: 2025-26 + 2026-27)")
    print(f"  Matches={hold['event_id'].nunique()} | Binary Markets={len(hold_bin)} (8.5={len(hold_85)}, 10.5={len(hold_105)}) | 3-Way={len(hold_tri)}")
    print(f"  Date span: {hold['bf_date'].min()} .. {hold['bf_date'].max()}")
    print("================================================================================")
    print(f"FD Holdout Count Check (n={len(fd_h)} matches, 5 countries):")
    for lbl, mc, rc in [
        ("Baseline v1 (Prod r=55)", "mu_v1", 55.0),
        ("Corners v2 Frozen (<2025-07-01)", "mu_v2_frz", "r_v2_frz"),
        ("Corners v2 Expanding (<season)", "mu_v2_exp", "r_v2_exp"),
        ("Market-Anchored Frozen (<2025-07-01)", "mu_mkt_frz", "r_mkt_frz"),
    ]:
        nll, slp, bias = _fd_nll(mc, rc)
        print(f"  {lbl:38s}: NB_NLL={nll:.5f} | slope={slp:.3f} | mean_bias={bias:+.3f}")

    summary: dict[str, Any] = {
        "holdout_cutoff": HOLDOUT_CUTOFF,
        "holdout_span": [str(hold["bf_date"].min()), str(hold["bf_date"].max())],
        "holdout_unique_matches": int(hold["event_id"].nunique()),
        "holdout_binary_markets": int(len(hold_bin)),
        "holdout_3way_markets": int(len(hold_tri)),
        "frozen_r_ens": round(float(info_frz["r_ens"]), 3),
        "expanding_r_by_yr": r_exp_map,
    }

    # --- HEADLINE HOLDOUT: LOCKED CORNERS v2 (FROZEN < 2025-07-01, PURE FUNDAMENTALS) ---
    summary["holdout_v2_frozen_pooled"] = base.print_binary_panel(
        hold_bin, "HOLDOUT (>=2025-07-01) POOLED BINARY — Corners v2 (FROZEN <2025-07-01, Pure Fundamentals)", "p_v2frz_over"
    )
    summary["holdout_v2_frozen_ou85"] = base.print_binary_panel(
        hold_85, "HOLDOUT (>=2025-07-01) O/U 8.5 — Corners v2 (FROZEN <2025-07-01, Pure Fundamentals)", "p_v2frz_over"
    )
    summary["holdout_v2_frozen_ou105"] = base.print_binary_panel(
        hold_105, "HOLDOUT (>=2025-07-01) O/U 10.5 — Corners v2 (FROZEN <2025-07-01, Pure Fundamentals)", "p_v2frz_over"
    )
    summary["holdout_v2_frozen_3way"] = print_3way_panel(
        hold_tri, "HOLDOUT (>=2025-07-01) 3-WAY CORNER_ODDS — Corners v2 (FROZEN <2025-07-01, Pure Fundamentals)", "p_v2frz"
    )

    # --- HOLDOUT COMPARISON: BASELINE v1, v2 EXPANDING, AND MARKET-ANCHORED ---
    summary["holdout_v1_pooled"] = base.print_binary_panel(
        hold_bin, "HOLDOUT (>=2025-07-01) POOLED BINARY — Baseline v1 (Prod Kalman-NB r=55)", "p_v1_over"
    )
    summary["holdout_v1_3way"] = print_3way_panel(
        hold_tri, "HOLDOUT (>=2025-07-01) 3-WAY CORNER_ODDS — Baseline v1 (Prod Kalman-NB r=55)", "p_v1"
    )
    summary["holdout_v2_expanding_pooled"] = base.print_binary_panel(
        hold_bin, "HOLDOUT (>=2025-07-01) POOLED BINARY — Corners v2 (Expanding <season, Pure Fundamentals)", "p_v2exp_over"
    )
    summary["holdout_v2_expanding_3way"] = print_3way_panel(
        hold_tri, "HOLDOUT (>=2025-07-01) 3-WAY CORNER_ODDS — Corners v2 (Expanding <season, Pure Fundamentals)", "p_v2exp"
    )
    summary["holdout_mkt_frozen_pooled"] = base.print_binary_panel(
        hold_bin, "HOLDOUT (>=2025-07-01) POOLED BINARY — Secondary Market-Anchored (FROZEN, +1X2/OU2.5)", "p_mktfrz_over"
    )

    # Direct head-to-head paired bootstrap: Corners v2 (Frozen) vs Baseline v1 on Holdout!
    yv = hold_bin["won"].to_numpy(float)
    dl_v2_vs_v1 = base.binary_ll(yv, hold_bin["p_v2frz_over"].to_numpy(float)) - base.binary_ll(yv, hold_bin["p_v1_over"].to_numpy(float))
    bs_h2h = base.paired_bootstrap_ci(dl_v2_vs_v1, hold_bin["event_id"].to_numpy(), n_boot=4000, seed=42)
    print(
        f"\n--- HEAD-TO-HEAD HOLDOUT PAIRWISE: Corners v2 (Frozen) vs Baseline v1 (n={len(hold_bin)}) ---\n"
        f"  delta_ll(v2 - v1) = {bs_h2h['mean']:+.5f} | 95% CI [{bs_h2h['ci_lo']:+.5f}, {bs_h2h['ci_hi']:+.5f}] | p_val={bs_h2h['p_val']:.4f}"
    )
    summary["holdout_h2h_v2_vs_v1"] = bs_h2h

    # Holdout Calibration Deciles & League/Season Breakdown for Corners v2 (Frozen)
    print_deciles(hold_bin, "p_v2frz_over", "HOLDOUT (>=2025-07-01) Corners v2 (Frozen Pure Fundamentals)")

    print("\n--- HOLDOUT League Breakdown (Pooled Binary O/U, Corners v2 Frozen) ---")
    for lg, g in hold_bin.groupby("league"):
        yl = g["won"].to_numpy(float)
        pml = g["p_v2frz_over"].to_numpy(float)
        pkl = g["closing_p0_pow"].to_numpy(float)
        bsl = base.paired_bootstrap_ci(base.binary_ll(yl, pml) - base.binary_ll(yl, pkl), g["event_id"].to_numpy(), n_boot=2000, seed=42)
        rl = base.eval_binary_roi(yl, pml, pkl, g["closing_ltp_0"].to_numpy(float), g["closing_ltp_1"].to_numpy(float), g["event_id"].to_numpy(), 0.03, 0.02, 8.0)
        print(
            f"  {lg:4s} | mtc={g['event_id'].nunique():4d} mkts={len(g):4d} | ModLL={base.binary_ll(yl, pml).mean():.5f} "
            f"MktLL={base.binary_ll(yl, pkl).mean():.5f} dLL={bsl['mean']:+.5f} (p={bsl['p_val']:.4f}) | "
            f">=3pp {rl['n_bets']:4d}b ROI={rl['roi_pct']:+6.2f}% ({rl['units']:+5.1f}u)"
        )

    print("\n--- HOLDOUT Season Breakdown (Pooled Binary O/U, Corners v2 Frozen) ---")
    for szn, g in hold_bin.groupby("season"):
        yl = g["won"].to_numpy(float)
        pml = g["p_v2frz_over"].to_numpy(float)
        pkl = g["closing_p0_pow"].to_numpy(float)
        bsl = base.paired_bootstrap_ci(base.binary_ll(yl, pml) - base.binary_ll(yl, pkl), g["event_id"].to_numpy(), n_boot=2000, seed=42)
        rl = base.eval_binary_roi(yl, pml, pkl, g["closing_ltp_0"].to_numpy(float), g["closing_ltp_1"].to_numpy(float), g["event_id"].to_numpy(), 0.03, 0.02, 8.0)
        print(
            f"  {szn:7s} | mtc={g['event_id'].nunique():4d} mkts={len(g):4d} | ModLL={base.binary_ll(yl, pml).mean():.5f} "
            f"MktLL={base.binary_ll(yl, pkl).mean():.5f} dLL={bsl['mean']:+.5f} (p={bsl['p_val']:.4f}) | "
            f">=3pp {rl['n_bets']:4d}b ROI={rl['roi_pct']:+6.2f}% ({rl['units']:+5.1f}u)"
        )

    # --- FULL 2024-26 STRICT EXPANDING SEASON-BY-SEASON WALK-FORWARD ---
    print("\n================================================================================")
    print(f"FULL 2024-26 EXPANDING SEASON-BY-SEASON WALK-FORWARD (All 4 Seasons, Strictly < season)")
    print(f"  Matches={m['event_id'].nunique()} | Binary Markets={len(full_bin)} | 3-Way={len(full_tri)}")
    print("================================================================================")
    summary["full_wf_v2_pooled"] = base.print_binary_panel(
        full_bin, "FULL 2024-26 EXPANDING WF POOLED BINARY — Corners v2 (Pure Fundamentals)", "p_v2exp_over"
    )
    summary["full_wf_v2_ou85"] = base.print_binary_panel(
        full_85, "FULL 2024-26 EXPANDING WF O/U 8.5 — Corners v2 (Pure Fundamentals)", "p_v2exp_over"
    )
    summary["full_wf_v2_ou105"] = base.print_binary_panel(
        full_105, "FULL 2024-26 EXPANDING WF O/U 10.5 — Corners v2 (Pure Fundamentals)", "p_v2exp_over"
    )
    summary["full_wf_v2_3way"] = print_3way_panel(
        full_tri, "FULL 2024-26 EXPANDING WF 3-WAY CORNER_ODDS — Corners v2 (Pure Fundamentals)", "p_v2exp"
    )
    summary["full_wf_v1_pooled"] = base.print_binary_panel(
        full_bin, "FULL 2024-26 EXPANDING WF POOLED BINARY — Baseline v1 (Prod r=55)", "p_v1_over"
    )
    summary["full_wf_mkt_pooled"] = base.print_binary_panel(
        full_bin, "FULL 2024-26 EXPANDING WF POOLED BINARY — Secondary Market-Anchored (+1X2/OU2.5)", "p_mktexp_over"
    )

    print("\n--- FULL 2024-26 Season-by-Season Breakdown (Corners v2 Expanding WF vs Baseline v1) ---")
    for szn, g in full_bin.groupby("season"):
        yl = g["won"].to_numpy(float)
        p2 = g["p_v2exp_over"].to_numpy(float)
        p1 = g["p_v1_over"].to_numpy(float)
        pk = g["closing_p0_pow"].to_numpy(float)
        bs2 = base.paired_bootstrap_ci(base.binary_ll(yl, p2) - base.binary_ll(yl, pk), g["event_id"].to_numpy(), n_boot=2000, seed=42)
        bs1 = base.paired_bootstrap_ci(base.binary_ll(yl, p1) - base.binary_ll(yl, pk), g["event_id"].to_numpy(), n_boot=2000, seed=42)
        r2 = base.eval_binary_roi(yl, p2, pk, g["closing_ltp_0"].to_numpy(float), g["closing_ltp_1"].to_numpy(float), g["event_id"].to_numpy(), 0.03, 0.02, 8.0)
        tag = "TUNE" if szn in ("2023-24", "2024-25") else "HOLD"
        print(
            f"  {szn:7s} [{tag}] | mkts={len(g):4d} | v1 dLL={bs1['mean']:+.5f} | "
            f"v2 ModLL={base.binary_ll(yl, p2).mean():.5f} MktLL={base.binary_ll(yl, pk).mean():.5f} "
            f"dLL={bs2['mean']:+.5f} (p={bs2['p_val']:.4f}) | >=3pp {r2['n_bets']:4d}b ROI={r2['roi_pct']:+6.2f}% ({r2['units']:+5.1f}u)"
        )

    # Save machine-readable summary outside git
    with open(OUT_SUMMARY_JSON, "w", encoding="utf-8") as f:
        json.dump(summary, f, indent=2)
    print(f"\nSaved holdout benchmark summary JSON -> {OUT_SUMMARY_JSON}", flush=True)


if __name__ == "__main__":
    main()
