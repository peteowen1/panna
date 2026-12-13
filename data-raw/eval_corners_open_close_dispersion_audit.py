"""Strictly Leak-Free Football Total Corners Audit vs Betfair Closing & Opening.

Evaluates the exact causal ablation ladder strictly out-of-sample across BOTH:
  - Split A (Mission Primary): Tune <= 2023 (`dt < 2024-01-01`) -> ONE-SHOT Untouched Holdout 2024-2026 (`dt >= 2024-01-01`)
  - Split B (Recent Holdout):  Tune < 2025-07-01 -> ONE-SHOT Untouched Holdout 2025-26..2026-27 (`dt >= 2025-07-01`)

Benchmarks (zero Betfair data ever enters training):
  - Betfair Corners CLOSING (`OVER_UNDER_85_CORNR`, `OVER_UNDER_105_CORNR`, Pooled Binary, 3-Way `CORNER_ODDS`)
  - Betfair Corners OPENING (`open_bal_p0_pow` / power-devigged `open_bal_ltp_*`, same 4 views)
  Note: Betfair Basic Plan historic archives contain 8.5, 10.5, and 3-way CORNER_ODDS (no 9.5).

Pure-Fundamentals Ablation Ladder (100% zero odds input):
  1. `v1_Baseline`            : Production clipped Kalman-NB (`r = 55`)
  2. `v2a_Unclipped_Corners`  : Unclipped NB Kalman + Causal EWMA + Corners-only NB-GLM
  3. `v2b_Shots_SoT_Elo`      : Full v2 (+ causal HS/AS/HST/AST off-target & SoT + |elo_diff| + elo_diff, const MLE r)
  4. `v2c_Hetero_Disp`        : Full v2 + Heteroscedastic/Asymmetric NB dispersion `log(r_i)` fitted by MLE on Tune
  5. `v2d_Copula_Asym_Sum`    : Exact discrete PMF of `HC + AC` via Separate Home/Away NB + Gaussian Copula `rho`
  6. `v2e_Plus_Weather`       : Full v2 + Euro-10 kickoff weather (`wind_kmh`, `rain_mm`, `temp_c`) fitted on Tune

Run:
  python C:/dev/pannaverse/panna/data-raw/eval_corners_open_close_dispersion_audit.py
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
from scipy.special import ndtr, ndtri
from scipy.stats import nbinom

THIS_DIR = pathlib.Path(__file__).resolve().parent
if str(THIS_DIR) not in sys.path:
    sys.path.insert(0, str(THIS_DIR))

import eval_corners_kalman_betfair as base
import eval_corners_v2_holdout as v2
import eval_football_team_corners_shots_oos as tc

WX_PARQUET = pathlib.Path(r"C:\dev\local_odds_cache\football_weather\euro10_matches_with_hourly_weather.parquet")
OUT_JSON = base.CACHE_ROOT / "betfair_soccer_corners_open_close_dispersion_audit.json"

FEAT_TOT_CORNERS_ONLY = ["c_h_att", "c_a_def", "c_a_att", "c_h_def", "ktot_c_sum"]
FEAT_H_CORNERS_ONLY = ["c_h_att", "c_a_def", "ktot_c_sum"]
FEAT_A_CORNERS_ONLY = ["c_a_att", "c_h_def", "ktot_c_sum"]

FEAT_DISP = ["abs_elo_diff", "elo_diff", "log_mu_c", "asym_mu_share"]
FEAT_WX_CORNERS = ["wx_wind_ex15", "wx_log_rain", "wx_temp_c"]


def attach_weather_to_fd(fd: pd.DataFrame) -> pd.DataFrame:
    """Attach kickoff-hour weather strictly by (date_str, league, canon_home, canon_away)."""
    out = fd.copy()
    for c in ("wx_wind_ex15", "wx_log_rain", "wx_temp_c"):
        out[c] = 0.0
    out["has_wx_c"] = False
    if not WX_PARQUET.exists():
        return out
    wx = pd.read_parquet(WX_PARQUET, columns=[
        "date_str", "league", "ht_c", "at_c", "has_wx", "wind_ex15", "log_rain_2h", "temp_c_centered"
    ])
    wx = wx[wx["has_wx"]].drop_duplicates(subset=["date_str", "league", "ht_c", "at_c"], keep="first")
    out["date_str"] = out["dt"].dt.strftime("%Y-%m-%d")
    out["ht_c"] = out["HomeTeam"].map(base._prod_canon_team)
    out["at_c"] = out["AwayTeam"].map(base._prod_canon_team)
    m = out.merge(
        wx[["date_str", "league", "ht_c", "at_c", "wind_ex15", "log_rain_2h", "temp_c_centered"]],
        on=["date_str", "league", "ht_c", "at_c"],
        how="left",
    )
    ok = m["wind_ex15"].notna().to_numpy()
    out["has_wx_c"] = ok
    out["wx_wind_ex15"] = m["wind_ex15"].fillna(0.0).to_numpy(float)
    out["wx_log_rain"] = m["log_rain_2h"].fillna(0.0).to_numpy(float)
    out["wx_temp_c"] = m["temp_c_centered"].fillna(0.0).to_numpy(float)
    return out


def fit_hetero_dispersion(
    y_tr: np.ndarray,
    mu_tr: np.ndarray,
    Z_tr: np.ndarray,
    r0_init: float,
    l2: float = 25.0,
) -> dict[str, Any]:
    """Fit L2-penalized heteroscedastic/asymmetric log-dispersion `log(r_i) = a0 + Z_std @ a` strictly on Tune."""
    zm = Z_tr.mean(axis=0)
    zs = np.where(Z_tr.std(axis=0) > 1e-6, Z_tr.std(axis=0), 1.0)
    Zs = (Z_tr - zm) / zs
    m = np.maximum(0.5, mu_tr)
    k = Zs.shape[1]

    def _obj(par: np.ndarray) -> float:
        log_r = np.clip(par[0] + Zs @ par[1:], math.log(8.0), math.log(400.0))
        rv = np.exp(log_r)
        p = rv / (rv + m)
        nll = -float(np.sum(nbinom.logpmf(y_tr, rv, p)))
        return nll + 0.5 * l2 * float(np.dot(par[1:], par[1:]))

    init = np.zeros(k + 1)
    init[0] = math.log(max(10.0, min(300.0, r0_init)))
    res = minimize(_obj, init, method="BFGS")
    return {"zm": zm, "zs": zs, "a0": float(res.x[0]), "a": res.x[1:].copy()}


def predict_hetero_dispersion(disp_mod: dict[str, Any], Z: np.ndarray) -> np.ndarray:
    Zs = (Z - disp_mod["zm"]) / disp_mod["zs"]
    return np.exp(np.clip(disp_mod["a0"] + Zs @ disp_mod["a"], math.log(8.0), math.log(400.0)))


def copula_sum_tail_probs(
    mu_h: np.ndarray,
    mu_a: np.ndarray,
    r_h: float,
    r_a: float,
    rho: float,
    k_max: int = 26,
) -> dict[str, np.ndarray]:
    """Exact discrete PMF of `HC + AC` via 31-pt Gauss-Hermite bivariate Gaussian copula NB.

    Naturally captures asymmetric variance and skewness when `mu_h != mu_a` and `r_h != r_a`!
    Returns exact P(tot >= 9), P(tot >= 10), P(tot >= 11), P(tot >= 13).
    """
    n = len(mu_h)
    zh_lo, zh_hi = tc._nb_cdf_z_grid(mu_h, r_h, k_max)
    za_lo, za_hi = tc._nb_cdf_z_grid(mu_a, r_a, k_max)
    s = math.sqrt(abs(rho))
    c = math.sqrt(max(1e-8, 1.0 - abs(rho)))
    sgn = 1.0 if rho >= 0.0 else -1.0

    # Accumulate P(tot <= T) for T in {8, 9, 10, 12} via exact discrete convolution at each GH node
    cdf8 = np.zeros(n)
    cdf9 = np.zeros(n)
    cdf10 = np.zeros(n)
    cdf12 = np.zeros(n)

    chunk = 500
    for start in range(0, n, chunk):
        end = min(n, start + chunk)
        m_len = end - start
        zhl, zhh = zh_lo[start:end], zh_hi[start:end]
        zal, zah = za_lo[start:end], za_hi[start:end]
        a8 = np.zeros(m_len); a9 = np.zeros(m_len); a10 = np.zeros(m_len); a12 = np.zeros(m_len)

        for u_val, w_val in zip(tc._GH_U, tc._GH_P):
            ph_u = ndtr((zhh - s * u_val) / c) - ndtr((zhl - s * u_val) / c)
            pa_u = ndtr((zah - sgn * s * u_val) / c) - ndtr((zal - sgn * s * u_val) / c)
            ca_le = np.cumsum(pa_u, axis=1)  # ca_le[:, t] = P(AC <= t | u)

            def _sum_le(T: int) -> np.ndarray:
                acc = np.zeros(m_len)
                for kh in range(min(T + 1, k_max + 1)):
                    acc += ph_u[:, kh] * ca_le[:, T - kh]
                return acc

            a8 += w_val * _sum_le(8)
            a9 += w_val * _sum_le(9)
            a10 += w_val * _sum_le(10)
            a12 += w_val * _sum_le(12)

        cdf8[start:end] = np.clip(a8, 1e-9, 1.0 - 1e-9)
        cdf9[start:end] = np.clip(a9, 1e-9, 1.0 - 1e-9)
        cdf10[start:end] = np.clip(a10, 1e-9, 1.0 - 1e-9)
        cdf12[start:end] = np.clip(a12, 1e-9, 1.0 - 1e-9)

    return {
        "p9": 1.0 - cdf8,
        "p10": 1.0 - cdf9,
        "p11": 1.0 - cdf10,
        "p13": 1.0 - cdf12,
    }


def eval_binary_market(
    df: pd.DataFrame,
    p_col: str,
    mkt_p_col: str,
    od0_col: str,
    od1_col: str,
    comm: float = 0.02,
    max_odds: float = 8.0,
) -> dict[str, Any]:
    sub = df[df[p_col].notna() & df[mkt_p_col].notna() & df[od0_col].notna() & df[od1_col].notna()].copy()
    sub = sub[(sub[mkt_p_col] > 0.01) & (sub[mkt_p_col] < 0.99) & (sub[od0_col] > 1.01) & (sub[od1_col] > 1.01)]
    y = sub["won"].to_numpy(float)
    pm = sub[p_col].to_numpy(float)
    pk = sub[mkt_p_col].to_numpy(float)
    o0 = sub[od0_col].to_numpy(float)
    o1 = sub[od1_col].to_numpy(float)
    cid = sub["event_id"].to_numpy()

    lm = base.binary_ll(y, pm)
    lk = base.binary_ll(y, pk)
    bs = base.paired_bootstrap_ci(lm - lk, cluster_ids=cid, n_boot=4000, seed=42)
    res_a = minimize_scalar(lambda a: float(np.mean(base.binary_ll(y, a * pm + (1.0 - a) * pk))), bounds=(0.0, 1.0), method="bounded")
    r3 = base.eval_binary_roi(y, pm, pk, o0, o1, cid, edge_thr=0.03, comm=comm, max_odds=max_odds)
    r5 = base.eval_binary_roi(y, pm, pk, o0, o1, cid, edge_thr=0.05, comm=comm, max_odds=max_odds)
    return {
        "n_matches": int(sub["event_id"].nunique()),
        "n_markets": int(len(sub)),
        "model_ll": round(float(lm.mean()), 5),
        "market_ll": round(float(lk.mean()), 5),
        "delta_ll": round(float(bs["mean"]), 5),
        "ci_lo": round(float(bs["ci_lo"]), 5),
        "ci_hi": round(float(bs["ci_hi"]), 5),
        "p_val": round(float(bs["p_val"]), 4),
        "verdict": base.verdict_label(bs["mean"], bs["ci_lo"], bs["ci_hi"], bs["p_val"]),
        "a_star": round(float(res_a.x), 4),
        "a_star_ll": round(float(res_a.fun), 5),
        "bets_3pp": int(r3["n_bets"]),
        "roi_3pp": round(float(r3["roi_pct"]), 2) if r3["n_bets"] > 0 else None,
        "roi_3pp_p": round(float(r3["p_val"]), 4) if r3["n_bets"] > 0 else None,
        "bets_5pp": int(r5["n_bets"]),
        "roi_5pp": round(float(r5["roi_pct"]), 2) if r5["n_bets"] > 0 else None,
    }


def eval_3way_market(
    df: pd.DataFrame,
    pfx: str,
    mkt_cols: list[str],
    od_cols: list[str],
    comm: float = 0.02,
    max_odds: float = 8.0,
) -> dict[str, Any]:
    need = [f"{pfx}_b0", f"{pfx}_b1", f"{pfx}_b2"] + mkt_cols + od_cols
    sub = df.dropna(subset=need).copy()
    pm = sub[[f"{pfx}_b0", f"{pfx}_b1", f"{pfx}_b2"]].to_numpy(float)
    pk = sub[mkt_cols].to_numpy(float)
    od = sub[od_cols].to_numpy(float)
    ok = (pk > 0.005).all(axis=1) & (od > 1.01).all(axis=1)
    sub = sub.loc[ok]
    pm, pk, od = pm[ok], pk[ok], od[ok]
    y = sub["won"].to_numpy(int)
    cid = sub["event_id"].to_numpy()
    lm = base.multiclass_ll(y, pm)
    lk = base.multiclass_ll(y, pk)
    bs = base.paired_bootstrap_ci(lm - lk, cluster_ids=cid, n_boot=4000, seed=42)
    res_a = minimize_scalar(lambda a: float(np.mean(base.multiclass_ll(y, a * pm + (1.0 - a) * pk))), bounds=(0.0, 1.0), method="bounded")
    r3 = base.eval_3way_roi(y, pm, pk, od, cid, edge_thr=0.03, comm=comm, max_odds=max_odds)
    r5 = base.eval_3way_roi(y, pm, pk, od, cid, edge_thr=0.05, comm=comm, max_odds=max_odds)
    return {
        "n_matches": int(len(sub)),
        "model_ll": round(float(lm.mean()), 5),
        "market_ll": round(float(lk.mean()), 5),
        "delta_ll": round(float(bs["mean"]), 5),
        "ci_lo": round(float(bs["ci_lo"]), 5),
        "ci_hi": round(float(bs["ci_hi"]), 5),
        "p_val": round(float(bs["p_val"]), 4),
        "verdict": base.verdict_label(bs["mean"], bs["ci_lo"], bs["ci_hi"], bs["p_val"]),
        "a_star": round(float(res_a.x), 4),
        "bets_3pp": int(r3["n_bets"]),
        "roi_3pp": round(float(r3["roi_pct"]), 2) if r3["n_bets"] > 0 else None,
        "roi_3pp_p": round(float(r3["p_val"]), 4) if r3["n_bets"] > 0 else None,
        "bets_5pp": int(r5["n_bets"]),
        "roi_5pp": round(float(r5["roi_pct"]), 2) if r5["n_bets"] > 0 else None,
    }


def add_probs_from_tails(df: pd.DataFrame, tails: dict[str, np.ndarray], pfx: str) -> None:
    df[f"{pfx}_over"] = np.where(
        df["market_type"] == "OVER_UNDER_85_CORNR", tails["p9"],
        np.where(df["market_type"] == "OVER_UNDER_105_CORNR", tails["p11"], np.nan),
    )
    df[f"{pfx}_b0"] = 1.0 - tails["p10"]
    df[f"{pfx}_b1"] = tails["p10"] - tails["p13"]
    df[f"{pfx}_b2"] = tails["p13"]


def run_split_audit(
    fd: pd.DataFrame,
    bf: pd.DataFrame,
    cutoff_date: str,
    split_label: str,
) -> dict[str, Any]:
    print(f"\n================================================================================")
    print(f"  CORNERS STRICT AUDIT [{split_label}] : Tune < {cutoff_date} -> Holdout >= {cutoff_date}")
    print(f"================================================================================", flush=True)

    tr_mask = (fd["dt"] < pd.Timestamp(cutoff_date)).to_numpy() & (fd["min_n_v2"].to_numpy(float) >= 8)
    te_mask = (fd["dt"] >= pd.Timestamp(cutoff_date)).to_numpy()
    print(f"FD matches: Tune n={int(tr_mask.sum())} | Holdout n={int(te_mask.sum())}", flush=True)

    work = fd.copy()

    # Arm 2: v2a_Unclipped_CornersOnly
    mu_2a, r_2a, info_2a = v2.fit_and_predict_ensemble(
        work, tr_mask, te_mask, FEAT_TOT_CORNERS_ONLY, FEAT_H_CORNERS_ONLY, FEAT_A_CORNERS_ONLY
    )
    work["mu_2a"] = np.nan; work.loc[te_mask, "mu_2a"] = mu_2a
    work["r_2a"] = r_2a

    # Arm 3: v2b_Shots_SoT_Elo (Full v2, constant MLE dispersion)
    mu_2b, r_2b, info_2b = v2.fit_and_predict_ensemble(
        work, tr_mask, te_mask, v2.FEAT_TOT_FUND, v2.FEAT_H_FUND, v2.FEAT_A_FUND
    )
    work["mu_2b"] = np.nan; work.loc[te_mask, "mu_2b"] = mu_2b
    work["r_2b"] = r_2b

    # Compute separate Home/Away predictions on Tune & Holdout for Hetero Disp & Copula Asym Sum
    Xh = np.nan_to_num(work[v2.FEAT_H_FUND].to_numpy(float), nan=0.0)
    Xa = np.nan_to_num(work[v2.FEAT_A_FUND].to_numpy(float), nan=0.0)
    Xt = np.nan_to_num(work[v2.FEAT_TOT_FUND].to_numpy(float), nan=0.0)
    oh = np.log(np.maximum(0.5, work["bh_c"].to_numpy(float)))
    oa = np.log(np.maximum(0.5, work["ba_c"].to_numpy(float)))
    ot = np.log(np.maximum(1.0, work["lg_ewma"].to_numpy(float)))

    mu_h_tr = v2._predict_nb_glm_single(info_2b["m_h"], Xh[tr_mask], oh[tr_mask])
    mu_a_tr = v2._predict_nb_glm_single(info_2b["m_a"], Xa[tr_mask], oa[tr_mask])
    mu_t_tr = 0.5 * (v2._predict_nb_glm_single(info_2b["m_tot"], Xt[tr_mask], ot[tr_mask]) + mu_h_tr + mu_a_tr)

    mu_h_te = v2._predict_nb_glm_single(info_2b["m_h"], Xh[te_mask], oh[te_mask])
    mu_a_te = v2._predict_nb_glm_single(info_2b["m_a"], Xa[te_mask], oa[te_mask])
    work["mu_h_2b"] = np.nan; work.loc[te_mask, "mu_h_2b"] = mu_h_te
    work["mu_a_2b"] = np.nan; work.loc[te_mask, "mu_a_2b"] = mu_a_te

    # Arm 4: v2c_Hetero_Disp (Heteroscedastic/Asymmetric log(r_i) fitted strictly on Tune)
    def _disp_mat(df_sub: pd.DataFrame, mu_tot_v: np.ndarray, mh_v: np.ndarray, ma_v: np.ndarray) -> np.ndarray:
        return np.column_stack([
            df_sub["abs_elo_diff"].to_numpy(float),
            df_sub["elo_diff"].to_numpy(float),
            np.log(np.maximum(2.0, mu_tot_v) / 10.0),
            (mh_v - ma_v) / np.maximum(1.0, mh_v + ma_v),
        ])

    Z_tr = _disp_mat(work.loc[tr_mask], mu_t_tr, mu_h_tr, mu_a_tr)
    Z_te = _disp_mat(work.loc[te_mask], mu_2b, mu_h_te, mu_a_te)
    disp_mod = fit_hetero_dispersion(work.loc[tr_mask, "tot_corners"].to_numpy(float), mu_t_tr, Z_tr, r_2b, l2=25.0)
    r_2c_te = predict_hetero_dispersion(disp_mod, Z_te)
    work["r_2c"] = np.nan; work.loc[te_mask, "r_2c"] = r_2c_te
    print(
        f"  Hetero Dispersion Tune fit: base r={math.exp(disp_mod['a0']):.2f} | "
        f"a={dict(zip(FEAT_DISP, np.round(disp_mod['a'], 4)))} | "
        f"Holdout r range=[{r_2c_te.min():.1f}, {r_2c_te.max():.1f}]",
        flush=True,
    )

    # Arm 5: v2d_Copula_Asym_Sum (Separate HC + AC NB with Gaussian copula rho fitted strictly on Tune)
    yh_tr = work.loc[tr_mask, "HC"].to_numpy(float)
    ya_tr = work.loc[tr_mask, "AC"].to_numpy(float)
    r_h_tr = tc.fit_mle_nb_r(yh_tr, mu_h_tr)
    r_a_tr = tc.fit_mle_nb_r(ya_tr, mu_a_tr)
    rho_tr = tc.fit_copula_rho(yh_tr, ya_tr, mu_h_tr, mu_a_tr, r_h_tr, r_a_tr)
    # Rescale (mu_h_te, mu_a_te) proportionally so mu_h + mu_a == mu_2b (isolates asymmetric sum distribution!)
    scale_te = mu_2b / np.maximum(0.5, mu_h_te + mu_a_te)
    work["mu_h_cop"] = np.nan; work.loc[te_mask, "mu_h_cop"] = mu_h_te * scale_te
    work["mu_a_cop"] = np.nan; work.loc[te_mask, "mu_a_cop"] = mu_a_te * scale_te
    print(f"  Copula Asym Sum Tune fit: r_h={r_h_tr:.2f}, r_a={r_a_tr:.2f}, rho={rho_tr:+.4f}", flush=True)

    # Arm 6: v2e_Plus_Weather (add kickoff weather to v2b strictly on Tune)
    mu_2e, r_2e, _ = v2.fit_and_predict_ensemble(
        work, tr_mask, te_mask,
        v2.FEAT_TOT_FUND + FEAT_WX_CORNERS,
        v2.FEAT_H_FUND + FEAT_WX_CORNERS,
        v2.FEAT_A_FUND + FEAT_WX_CORNERS,
    )
    work["mu_2e"] = np.nan; work.loc[te_mask, "mu_2e"] = mu_2e
    work["r_2e"] = r_2e

    # Match to Betfair Closing & Opening
    m = base.match_betfair_to_fd(bf, work)
    hold = m[(m["bf_date"] >= cutoff_date) & (m["won"].notna()) & (m["min_n_v1"] >= 10)].copy()

    # Power-devig 3-way Opening probabilities for CORNER_ODDS
    op0 = np.full(len(hold), np.nan)
    op1 = np.full(len(hold), np.nan)
    op2 = np.full(len(hold), np.nan)
    is_tri = (hold["market_type"] == "CORNER_ODDS").to_numpy()
    o0a = hold["open_bal_ltp_0"].to_numpy(float)
    o1a = hold["open_bal_ltp_1"].to_numpy(float)
    o2a = hold["open_bal_ltp_2"].to_numpy(float)
    for i in np.where(is_tri)[0]:
        if np.isfinite(o0a[i]) and np.isfinite(o1a[i]) and np.isfinite(o2a[i]) and min(o0a[i], o1a[i], o2a[i]) > 1.01:
            ov = 1.0 / o0a[i] + 1.0 / o1a[i] + 1.0 / o2a[i]
            if 0.96 <= ov <= 1.20:
                ps = base.power_devig([o0a[i], o1a[i], o2a[i]])
                if np.all(np.isfinite(ps)):
                    op0[i], op1[i], op2[i] = ps[0], ps[1], ps[2]
    hold["open_p0_3w"] = op0
    hold["open_p1_3w"] = op1
    hold["open_p2_3w"] = op2

    # Add probabilities for all 6 arms
    v2.add_market_probs(hold, "mu_v1", base.NB_DISP_R_PROD, "p_v1")
    v2.add_market_probs(hold, "mu_2a", "r_2a", "p_2a")
    v2.add_market_probs(hold, "mu_2b", "r_2b", "p_2b")
    v2.add_market_probs(hold, "mu_2b", "r_2c", "p_2c")
    v2.add_market_probs(hold, "mu_2e", "r_2e", "p_2e")

    # Copula exact discrete sum probabilities on holdout rows
    cop_tails = copula_sum_tail_probs(
        hold["mu_h_cop"].to_numpy(float), hold["mu_a_cop"].to_numpy(float), r_h_tr, r_a_tr, rho_tr
    )
    add_probs_from_tails(hold, cop_tails, "p_2d")

    hold_close = hold[hold["closing_ov"].between(0.98, 1.10)].copy()
    hold_open = hold[hold["open_bal_ov"].between(0.96, 1.15)].copy()

    arms = [
        ("v1_Baseline", "p_v1"),
        ("v2a_Unclipped_Corners", "p_2a"),
        ("v2b_Shots_SoT_Elo", "p_2b"),
        ("v2c_Hetero_Disp", "p_2c"),
        ("v2d_Copula_Asym_Sum", "p_2d"),
        ("v2e_Plus_Weather", "p_2e"),
    ]

    res: dict[str, Any] = {
        "cutoff": cutoff_date,
        "n_tune_fd": int(tr_mask.sum()),
        "r_2a": round(float(r_2a), 2),
        "r_2b": round(float(r_2b), 2),
        "r_h_cop": round(float(r_h_tr), 2),
        "r_a_cop": round(float(r_a_tr), 2),
        "rho_cop": round(float(rho_tr), 4),
        "hetero_a": {k: round(float(v), 4) for k, v in zip(FEAT_DISP, disp_mod["a"])},
        "benchmarks": {},
        "h2h": {},
    }

    for price_lbl, df_p, mkt_bin_p, od_bin_cols, mkt_3w_cols, od_3w_cols in [
        ("CLOSE", hold_close, "closing_p0_pow", ("closing_ltp_0", "closing_ltp_1"),
         ["closing_p0_pow", "closing_p1_pow", "closing_p2_pow"], ["closing_ltp_0", "closing_ltp_1", "closing_ltp_2"]),
        ("OPEN", hold_open, "open_bal_p0_pow", ("open_bal_ltp_0", "open_bal_ltp_1"),
         ["open_p0_3w", "open_p1_3w", "open_p2_3w"], ["open_bal_ltp_0", "open_bal_ltp_1", "open_bal_ltp_2"]),
    ]:
        b_pool = df_p[df_p["market_type"].isin(["OVER_UNDER_85_CORNR", "OVER_UNDER_105_CORNR"])]
        b_85 = b_pool[b_pool["market_type"] == "OVER_UNDER_85_CORNR"]
        b_105 = b_pool[b_pool["market_type"] == "OVER_UNDER_105_CORNR"]
        tri = df_p[df_p["market_type"] == "CORNER_ODDS"]

        print(f"\n--- {split_label} vs BETFAIR {price_lbl} (Binary n={len(b_pool)}: 8.5={len(b_85)}, 10.5={len(b_105)} | 3-Way n={len(tri)}) ---")
        for view_lbl, vdf, is_3w in [
            (f"{price_lbl}_Pooled_OU", b_pool, False),
            (f"{price_lbl}_OU85", b_85, False),
            (f"{price_lbl}_OU105", b_105, False),
            (f"{price_lbl}_3Way", tri, True),
        ]:
            res["benchmarks"][view_lbl] = {}
            print(f"  [{view_lbl}]")
            for arm_nm, pfx in arms:
                if is_3w:
                    st = eval_3way_market(vdf, pfx, mkt_3w_cols, od_3w_cols)
                else:
                    st = eval_binary_market(vdf, f"{pfx}_over", mkt_bin_p, od_bin_cols[0], od_bin_cols[1])
                res["benchmarks"][view_lbl][arm_nm] = st
                print(
                    f"    {arm_nm:22s} | n={st.get('n_markets', st['n_matches']):4d} | "
                    f"Mod={st['model_ll']:.5f} Mkt={st['market_ll']:.5f} dLL={st['delta_ll']:+.5f} "
                    f"[{st['ci_lo']:+.5f},{st['ci_hi']:+.5f}] p={st['p_val']:.4f} a*={st['a_star']:.3f} ({st['verdict']}) | "
                    f"ROI>=3pp: n={st['bets_3pp']:4d} {str(st['roi_3pp']):>6s}% (p={st['roi_3pp_p']}) | "
                    f">=5pp: n={st['bets_5pp']:4d} {str(st['roi_5pp']):>6s}%",
                    flush=True,
                )

    # Head-to-head paired cluster bootstrap on Close Pooled Binary (all arms vs v1 and vs v2b)
    b_c = hold_close[hold_close["market_type"].isin(["OVER_UNDER_85_CORNR", "OVER_UNDER_105_CORNR"])]
    yv = b_c["won"].to_numpy(float)
    cid = b_c["event_id"].to_numpy()
    ll_v1 = base.binary_ll(yv, b_c["p_v1_over"].to_numpy(float))
    ll_2b = base.binary_ll(yv, b_c["p_2b_over"].to_numpy(float))
    print(f"\n--- {split_label} HEAD-TO-HEAD PAIRED CLUSTER BOOTSTRAP (Pooled Binary, n={len(b_c)}) ---")
    for arm_nm, pfx in arms[1:]:
        ll_m = base.binary_ll(yv, b_c[f"{pfx}_over"].to_numpy(float))
        h_v1 = base.paired_bootstrap_ci(ll_m - ll_v1, cluster_ids=cid, n_boot=4000, seed=42)
        h_2b = base.paired_bootstrap_ci(ll_m - ll_2b, cluster_ids=cid, n_boot=4000, seed=42)
        res["h2h"][arm_nm] = {
            "vs_v1": {k: round(float(v), 5) for k, v in h_v1.items()},
            "vs_v2b": {k: round(float(v), 5) for k, v in h_2b.items()},
        }
        print(
            f"  {arm_nm:22s} | vs v1: dLL={h_v1['mean']:+.5f} [{h_v1['ci_lo']:+.5f},{h_v1['ci_hi']:+.5f}] p={h_v1['p_val']:.4f} | "
            f"vs v2b: dLL={h_2b['mean']:+.5f} [{h_2b['ci_lo']:+.5f},{h_2b['ci_hi']:+.5f}] p={h_2b['p_val']:.4f}",
            flush=True,
        )
    return res


def main() -> None:
    bf = pd.read_parquet(base.OUT_PARQUET)
    fd_raw = v2.load_rich_football_data(base.ALL_FD_SEASONS)
    # Deduplicate overlapping season CSVs cleanly (keep first after sorting)
    fd_raw = fd_raw.drop_duplicates(subset=["dt", "league", "HomeTeam", "AwayTeam"], keep="first").reset_index(drop=True)
    fd_raw["fd_idx"] = np.arange(len(fd_raw), dtype=int)

    fd_v1 = base.run_strict_walkforward_kalman_prod(fd_raw)
    fd = v2.build_causal_features(fd_raw)
    fd["mu_v1"] = fd_v1["mu_tot"].to_numpy(float)
    fd["min_n_v1"] = fd_v1["min_n"].to_numpy(float)
    fd = attach_weather_to_fd(fd)
    print(
        f"Loaded {len(bf)} Betfair corner markets & {len(fd)} deduplicated FD matches "
        f"(weather matched on {int(fd['has_wx_c'].sum())}/{len(fd)} = {100*fd['has_wx_c'].mean():.1f}%)",
        flush=True,
    )

    out = {
        "split_2024_2026": run_split_audit(fd, bf, "2024-01-01", "TUNE<=2023 -> HOLDOUT_2024_2026"),
        "split_2025_2026": run_split_audit(fd, bf, "2025-07-01", "TUNE<2025-07 -> HOLDOUT_2025_2026"),
    }
    OUT_JSON.write_text(json.dumps(out, indent=2), encoding="utf-8")
    print(f"\nSaved full Open/Close & Dispersion Corners audit -> {OUT_JSON}", flush=True)


if __name__ == "__main__":
    main()
