"""Strictly Causal OOS Benchmark for Football Team Corners, Corner Match Bet/Handicap,
and Match Total Shots / Shots on Target.

Reuses the exact unclipped NB-Kalman + NB-GLM architecture from `eval_corners_v2_holdout.py`
and `C:/dev/betting/scripts/price_football_props.py` across 2021-22..2026-27
`C:/dev/local_odds_cache/football-data` (10 European leagues, deduplicated on
`(dt, league, HomeTeam, AwayTeam)`).

Anti-Leakage & Evaluation Protocol:
  1. Training Window (Frozen Holdout): strictly `dt < 2025-07-01` (`min_n >= 8`).
     All NB-GLM weights, MLE NB dispersion parameters `r`, and bivariate Gaussian copula
     correlations `rho` are fitted strictly on `dt < 2025-07-01`.
  2. Untouched Holdout Window: `dt >= 2025-07-01` (`min_n >= 10`, 2025-26 + 2026-27).
     Also reports expanding season-by-season walk-forward (`season_end_year < yr`).
  3. Primary Arm (`Pure Fundamentals`): 100% zero betting-odds input.
     Secondary Diagnostic Arm (`Market-Anchored`): adds pre-match 1X2 & O/U 2.5 Goals
     odds (`AvgH/D/A`, `Avg>2.5/<2.5`) only (zero corner or shot odds).
  4. Historical Odds Check: Betfair Historic `Basic Plan` archives in
     `C:/dev/local_odds_cache/betfair` carry only total-corner markets
     (`OVER_UNDER_85_CORNR`, `OVER_UNDER_105_CORNR`, `CORNER_ODDS`) and zero
     Team Corners, Corner Match Bet, Corner Handicap, or Shots/SoT archives.
     Therefore all new prop families are evaluated strictly OOS against causal
     League-EWMA NB baselines (and Poisson / Independent-NB ablations) using paired
     cluster-bootstrap delta log-loss, calibration slope, mean bias, and 10-bin ECE.

Evaluated Prop Families:
  - Home Team Corners O/U (`HC`, lines 2.5..7.5)
  - Away Team Corners O/U (`AC`, lines 2.5..7.5)
  - Corner Match Bet (3-way Most Corners: Home / Draw / Away)
  - Corner Handicap (3-way: Home / Tie / Away at integer lines h in {-2, -1, +1, +2})
  - Match Total Shots O/U (`HS + AS`, lines 21.5..27.5)
  - Match Total Shots on Target O/U (`HST + AST`, lines 6.5..10.5)
  - Team Most Shots on Target (3-way: Home / Draw / Away)
"""
from __future__ import annotations

import json
import math
import pathlib
import sys
from typing import Any

import numpy as np
import pandas as pd
from numpy.polynomial.hermite import hermgauss
from scipy.optimize import minimize_scalar
from scipy.special import ndtr, ndtri
from scipy.stats import nbinom, poisson

THIS_DIR = pathlib.Path(__file__).resolve().parent
if str(THIS_DIR) not in sys.path:
    sys.path.insert(0, str(THIS_DIR))

import eval_corners_kalman_betfair as base
import eval_corners_v2_holdout as v2

HOLDOUT_CUTOFF = "2025-07-01"
OUT_SUMMARY_JSON = base.CACHE_ROOT / "football_team_corners_shots_oos_summary.json"

# Exact locked Corners v2 separate Home/Away feature sets
FEAT_HC_FUND = list(v2.FEAT_H_FUND)
FEAT_AC_FUND = list(v2.FEAT_A_FUND)
FEAT_HC_MKT = list(v2.FEAT_H_MKT)
FEAT_AC_MKT = list(v2.FEAT_A_MKT)

# Parallel strictly causal feature sets for Shots & Shots on Target
FEAT_SHOTS_TOT_FUND = [
    "s_h_att", "s_a_def", "s_a_att", "s_h_def",
    "c_h_att", "c_a_def", "c_a_att", "c_h_def",
    "sot_h_att", "sot_a_def", "sot_a_att", "sot_h_def",
    "elo_diff", "abs_elo_diff",
    "ktot_s_sum", "ktot_c_sum",
]
FEAT_HS_FUND = [
    "s_h_att", "s_a_def",
    "c_h_att", "c_a_def",
    "sot_h_att", "sot_a_def",
    "elo_diff", "abs_elo_diff",
    "ktot_s_sum", "ktot_c_sum",
]
FEAT_AS_FUND = [
    "s_a_att", "s_h_def",
    "c_a_att", "c_h_def",
    "sot_a_att", "sot_h_def",
    "neg_elo_diff", "abs_elo_diff",
    "ktot_s_sum", "ktot_c_sum",
]
FEAT_SHOTS_TOT_MKT = FEAT_SHOTS_TOT_FUND + ["mkt_dom", "mkt_abs_dom", "mkt_o25"]
FEAT_HS_MKT = FEAT_HS_FUND + ["mkt_dom", "mkt_abs_dom", "mkt_o25"]
FEAT_AS_MKT = FEAT_AS_FUND + ["mkt_neg_dom", "mkt_abs_dom", "mkt_o25"]

FEAT_SOT_TOT_FUND = [
    "sot_h_att", "sot_a_def", "sot_a_att", "sot_h_def",
    "off_h_att", "off_a_def", "off_a_att", "off_h_def",
    "c_h_att", "c_a_def", "c_a_att", "c_h_def",
    "elo_diff", "abs_elo_diff",
    "ktot_sot_sum", "ktot_s_sum",
]
FEAT_HST_FUND = [
    "sot_h_att", "sot_a_def",
    "off_h_att", "off_a_def",
    "c_h_att", "c_a_def",
    "elo_diff", "abs_elo_diff",
    "ktot_sot_sum", "ktot_s_sum",
]
FEAT_AST_FUND = [
    "sot_a_att", "sot_h_def",
    "off_a_att", "off_h_def",
    "c_a_att", "c_h_def",
    "neg_elo_diff", "abs_elo_diff",
    "ktot_sot_sum", "ktot_s_sum",
]
FEAT_SOT_TOT_MKT = FEAT_SOT_TOT_FUND + ["mkt_dom", "mkt_abs_dom", "mkt_o25"]
FEAT_HST_MKT = FEAT_HST_FUND + ["mkt_dom", "mkt_abs_dom", "mkt_o25"]
FEAT_AST_MKT = FEAT_AST_FUND + ["mkt_neg_dom", "mkt_abs_dom", "mkt_o25"]

# 31-point Gauss-Hermite nodes/weights for exact bivariate Gaussian copula integration
_GH_X, _GH_W = hermgauss(31)
_GH_U = math.sqrt(2.0) * _GH_X
_GH_P = _GH_W / math.sqrt(math.pi)


# ==============================================================================
# 1. Deduplicated Football-Data Loader & Strictly Causal Feature Pipeline
# ==============================================================================

def load_dedup_football_data(seasons: tuple[str, ...] = base.ALL_FD_SEASONS) -> pd.DataFrame:
    """Load 2021-22..2026-27 football-data CSVs and deduplicate overlapping season files."""
    frames: list[pd.DataFrame] = []
    for sdir in seasons:
        p = base.FD_ROOT / sdir
        if not p.exists():
            continue
        # Sort by mtime descending so fresher files (e.g. E0.csv vs older E0_2627.csv) win dedup
        csvs = sorted(p.glob("*.csv"), key=lambda fp: fp.stat().st_mtime, reverse=True)
        for f in csvs:
            try:
                df = pd.read_csv(f, encoding="latin1", on_bad_lines="skip")
            except Exception:
                continue
            if not {"Date", "HomeTeam", "AwayTeam", "HC", "AC", "HS", "AS", "HST", "AST"}.issubset(df.columns):
                continue
            keep = ["Date", "HomeTeam", "AwayTeam", "HC", "AC", "HS", "AS", "HST", "AST"]
            for c in ("HF", "AF", "FTHG", "FTAG", "AvgH", "AvgD", "AvgA", "Avg>2.5", "Avg<2.5"):
                if c in df.columns:
                    keep.append(c)
            sub = df[keep].copy()
            for c in keep:
                if c not in ("Date", "HomeTeam", "AwayTeam"):
                    sub[c] = pd.to_numeric(sub[c], errors="coerce")
            sub = sub.dropna(subset=["HC", "AC", "HS", "AS", "HST", "AST"])
            sub["league"] = f.stem.split("_")[0]
            sub["cc"] = sub["league"].map(base.LG_TO_CC).fillna("")
            sub["dt"] = pd.to_datetime(sub["Date"], dayfirst=True, errors="coerce")
            sub["season"] = sdir
            sub["season_end_year"] = int(sdir[:4]) + 1
            frames.append(sub)

    all_m = pd.concat(frames, ignore_index=True).dropna(subset=["dt"])
    n_raw = len(all_m)
    all_m = all_m.drop_duplicates(subset=["dt", "league", "HomeTeam", "AwayTeam"], keep="first")
    n_dedup = len(all_m)
    all_m["tot_corners"] = all_m["HC"] + all_m["AC"]
    all_m["H_OFF"] = np.maximum(0.0, all_m["HS"] - all_m["HST"])
    all_m["A_OFF"] = np.maximum(0.0, all_m["AS"] - all_m["AST"])
    all_m["tot_shots"] = all_m["HS"] + all_m["AS"]
    all_m["tot_sot"] = all_m["HST"] + all_m["AST"]
    all_m = all_m.sort_values(["dt", "league", "HomeTeam", "AwayTeam"]).reset_index(drop=True)
    all_m["fd_idx"] = np.arange(len(all_m), dtype=int)
    print(
        f"Loaded {n_dedup} deduplicated matches (dropped {n_raw - n_dedup} duplicate rows) "
        f"| span {all_m['dt'].min().date()} .. {all_m['dt'].max().date()}",
        flush=True,
    )
    return all_m


def build_all_causal_features(all_m: pd.DataFrame) -> pd.DataFrame:
    """Build exact Corners v2 causal features plus parallel Shots and SoT Kalman channels."""
    df = v2.build_causal_features(all_m)

    # Causal EWMA league baselines for Shots (HS/AS) and SoT (HST/AST) via exact same channel
    ks = v2.run_nb_kalman_channel(
        df, "HS", "AS", prior_h=13.7, prior_a=11.3,
        r_obs=12.0, phi=0.990, q_match=0.00018, init_v=0.011,
        season_decay=0.76, season_v_add=0.005, v_cap=0.020, lg_halflife=250.0,
    )
    ksot_full = v2.run_nb_kalman_channel(
        df, "HST", "AST", prior_h=4.7, prior_a=3.9,
        r_obs=10.0, phi=0.990, q_match=0.00020, init_v=0.010,
        season_decay=0.76, season_v_add=0.005, v_cap=0.020, lg_halflife=250.0,
    )
    ktot_sot = v2.run_total_kalman_channel(
        df, "tot_sot", prior_tot=8.7, r_obs=50.0,
        phi=0.990, q_match=0.00015, init_v=0.008, lg_halflife=250.0,
    )

    df["bh_s"] = ks["bh"]
    df["ba_s"] = ks["ba"]
    df["lg_s_ewma"] = ks["bh"] + ks["ba"]
    df["s_h_att"] = ks["h_att"]
    df["s_a_def"] = ks["a_def"]
    df["s_a_att"] = ks["a_att"]
    df["s_h_def"] = ks["h_def"]

    df["bh_sot"] = ksot_full["bh"]
    df["ba_sot"] = ksot_full["ba"]
    df["lg_sot_ewma"] = ksot_full["bh"] + ksot_full["ba"]
    df["ktot_sot_sum"] = ktot_sot
    return df


# ==============================================================================
# 2. MLE NB Dispersion & Exact Bivariate Gaussian Copula NB
# ==============================================================================

def fit_mle_nb_r(y_tr: np.ndarray, mu_tr: np.ndarray, r_lo: float = 2.0, r_hi: float = 500.0) -> float:
    m = np.maximum(0.25, mu_tr)
    def _nll(log_r: float) -> float:
        rv = math.exp(log_r)
        p = rv / (rv + m)
        return -float(np.mean(nbinom.logpmf(y_tr, rv, p)))
    opt = minimize_scalar(_nll, bounds=(math.log(r_lo), math.log(r_hi)), method="bounded")
    return math.exp(float(opt.x))


def _nb_cdf_z_grid(mu: np.ndarray, r: float, k_max: int) -> tuple[np.ndarray, np.ndarray]:
    """Compute Gaussian-copula z-thresholds (z_lo, z_hi) for integer counts k = 0..k_max.

    Returns arrays of shape (n, k_max + 1) where the last bin k_max absorbs the upper tail >= k_max.
    """
    n = len(mu)
    ks = np.arange(k_max + 1, dtype=float)[None, :]  # (1, K+1)
    m = np.maximum(0.25, mu)[:, None]
    p = r / (r + m)
    cdf = nbinom.cdf(ks, r, p)  # (n, K+1)
    cdf[:, -1] = 1.0
    cdf_lo = np.zeros_like(cdf)
    cdf_lo[:, 1:] = cdf[:, :-1]
    eps = 1e-12
    z_lo = ndtri(np.clip(cdf_lo, eps, 1.0 - eps))
    z_hi = ndtri(np.clip(cdf, eps, 1.0 - eps))
    z_lo[:, 0] = -12.0
    z_hi[:, -1] = 12.0
    return z_lo, z_hi


def copula_nb_joint_loglik(
    yh: np.ndarray,
    ya: np.ndarray,
    mu_h: np.ndarray,
    mu_a: np.ndarray,
    r_h: float,
    r_a: float,
    rho: float,
) -> float:
    """Exact bivariate Gaussian-copula NB log-likelihood for observed pairs (yh, ya)."""
    eps = 1e-12
    mh = np.maximum(0.25, mu_h)
    ma = np.maximum(0.25, mu_a)
    ph = r_h / (r_h + mh)
    pa = r_a / (r_a + ma)

    ch_hi = nbinom.cdf(yh, r_h, ph)
    ch_lo = np.where(yh > 0, nbinom.cdf(yh - 1, r_h, ph), 0.0)
    ca_hi = nbinom.cdf(ya, r_a, pa)
    ca_lo = np.where(ya > 0, nbinom.cdf(ya - 1, r_a, pa), 0.0)

    if abs(rho) < 1e-6:
        pmf = np.maximum(eps, (ch_hi - ch_lo) * (ca_hi - ca_lo))
        return float(np.mean(np.log(pmf)))

    zh_lo = np.where(yh > 0, ndtri(np.clip(ch_lo, eps, 1.0 - eps)), -12.0)
    zh_hi = ndtri(np.clip(ch_hi, eps, 1.0 - eps))
    za_lo = np.where(ya > 0, ndtri(np.clip(ca_lo, eps, 1.0 - eps)), -12.0)
    za_hi = ndtri(np.clip(ca_hi, eps, 1.0 - eps))

    s = math.sqrt(abs(rho))
    c = math.sqrt(max(1e-8, 1.0 - abs(rho)))
    sgn = 1.0 if rho >= 0.0 else -1.0

    # Integrate over 31 Gauss-Hermite nodes
    u = _GH_U[None, :]  # (1, Q)
    w = _GH_P[None, :]  # (1, Q)
    ph_u = ndtr((zh_hi[:, None] - s * u) / c) - ndtr((zh_lo[:, None] - s * u) / c)
    pa_u = ndtr((za_hi[:, None] - sgn * s * u) / c) - ndtr((za_lo[:, None] - sgn * s * u) / c)
    pmf = np.sum(w * ph_u * pa_u, axis=1)
    return float(np.mean(np.log(np.maximum(eps, pmf))))


def fit_copula_rho(
    yh: np.ndarray,
    ya: np.ndarray,
    mu_h: np.ndarray,
    mu_a: np.ndarray,
    r_h: float,
    r_a: float,
) -> float:
    """Fit single Gaussian copula correlation rho strictly by joint MLE on training data."""
    def _neg_ll(rho: float) -> float:
        return -copula_nb_joint_loglik(yh, ya, mu_h, mu_a, r_h, r_a, rho)
    opt = minimize_scalar(_neg_ll, bounds=(-0.60, 0.25), method="bounded")
    return float(opt.x)


def copula_nb_diff_3way_probs(
    mu_h: np.ndarray,
    mu_a: np.ndarray,
    r_h: float,
    r_a: float,
    rho: float,
    handicaps: tuple[int, ...] = (0,),
    k_max: int = 28,
) -> dict[int, np.ndarray]:
    """Compute exact 3-way probabilities [P(HC + h > AC), P(HC + h == AC), P(HC + h < AC)]
    for each integer handicap `h` in `handicaps`, via 31-point Gauss-Hermite quadrature.

    Returns dict mapping h -> array of shape (n, 3): [p_home, p_tie, p_away].
    """
    n = len(mu_h)
    K = k_max + 1
    out = {h: np.zeros((n, 3), dtype=float) for h in handicaps}

    if abs(rho) < 1e-6:
        ks = np.arange(K, dtype=float)[None, :]
        mh = np.maximum(0.25, mu_h)[:, None]
        ma = np.maximum(0.25, mu_a)[:, None]
        ph_arr = nbinom.pmf(ks, r_h, r_h / (r_h + mh))
        pa_arr = nbinom.pmf(ks, r_a, r_a / (r_a + ma))
        ph_arr[:, -1] = np.maximum(0.0, 1.0 - ph_arr[:, :-1].sum(axis=1))
        pa_arr[:, -1] = np.maximum(0.0, 1.0 - pa_arr[:, :-1].sum(axis=1))
        ca_lt = np.zeros_like(pa_arr)
        ca_lt[:, 1:] = np.cumsum(pa_arr[:, :-1], axis=1)
        for h in handicaps:
            p_home = np.zeros(n)
            p_tie = np.zeros(n)
            for kh in range(K):
                ka = kh + h
                if ka < 0:
                    continue
                if ka >= K:
                    p_home += ph_arr[:, kh]
                else:
                    p_home += ph_arr[:, kh] * ca_lt[:, ka]
                    p_tie += ph_arr[:, kh] * pa_arr[:, ka]
            p_away = np.clip(1.0 - p_home - p_tie, 1e-12, 1.0)
            p_home = np.clip(p_home, 1e-12, 1.0)
            p_tie = np.clip(p_tie, 1e-12, 1.0)
            s_tot = p_home + p_tie + p_away
            out[h] = np.column_stack([p_home / s_tot, p_tie / s_tot, p_away / s_tot])
        return out

    zh_lo, zh_hi = _nb_cdf_z_grid(mu_h, r_h, k_max)
    za_lo, za_hi = _nb_cdf_z_grid(mu_a, r_a, k_max)
    s = math.sqrt(abs(rho))
    c = math.sqrt(max(1e-8, 1.0 - abs(rho)))
    sgn = 1.0 if rho >= 0.0 else -1.0

    # Chunk matches to keep peak memory small and vectorized speed high
    chunk = 500
    for start in range(0, n, chunk):
        end = min(n, start + chunk)
        m_len = end - start
        zhl = zh_lo[start:end]  # (m, K)
        zhh = zh_hi[start:end]
        zal = za_lo[start:end]
        zah = za_hi[start:end]

        acc_home = {h: np.zeros(m_len) for h in handicaps}
        acc_tie = {h: np.zeros(m_len) for h in handicaps}

        for u_val, w_val in zip(_GH_U, _GH_P):
            ph_u = ndtr((zhh - s * u_val) / c) - ndtr((zhl - s * u_val) / c)
            pa_u = ndtr((zah - sgn * s * u_val) / c) - ndtr((zal - sgn * s * u_val) / c)
            ca_lt = np.zeros_like(pa_u)
            ca_lt[:, 1:] = np.cumsum(pa_u[:, :-1], axis=1)
            for h in handicaps:
                ph_sum = np.zeros(m_len)
                pt_sum = np.zeros(m_len)
                for kh in range(K):
                    ka = kh + h
                    if ka < 0:
                        continue
                    if ka >= K:
                        ph_sum += ph_u[:, kh]
                    else:
                        ph_sum += ph_u[:, kh] * ca_lt[:, ka]
                        pt_sum += ph_u[:, kh] * pa_u[:, ka]
                acc_home[h] += w_val * ph_sum
                acc_tie[h] += w_val * pt_sum

        for h in handicaps:
            p_home = np.clip(acc_home[h], 1e-12, 1.0)
            p_tie = np.clip(acc_tie[h], 1e-12, 1.0)
            p_away = np.clip(1.0 - p_home - p_tie, 1e-12, 1.0)
            s_tot = p_home + p_tie + p_away
            out[h][start:end] = np.column_stack([p_home / s_tot, p_tie / s_tot, p_away / s_tot])

    return out


# ==============================================================================
# 3. Calibration & Evaluation Metrics
# ==============================================================================

def binary_ece(y: np.ndarray, p: np.ndarray, n_bins: int = 10) -> float:
    """10-bin quantile Expected Calibration Error (weighted mean |pred - actual|)."""
    y = np.asarray(y, dtype=float)
    p = np.asarray(p, dtype=float)
    order = np.argsort(p)
    bins = np.array_split(order, n_bins)
    n = len(y)
    ece = 0.0
    for idx in bins:
        if len(idx) == 0:
            continue
        ece += (len(idx) / n) * abs(float(p[idx].mean()) - float(y[idx].mean()))
    return float(ece)


def multiclass_ece(y_cls: np.ndarray, probs: np.ndarray, n_bins: int = 10) -> float:
    """Class-averaged 10-bin ECE across 3 classes (Home / Draw / Away)."""
    return float(np.mean([binary_ece((y_cls == c).astype(float), probs[:, c], n_bins=n_bins) for c in range(probs.shape[1])]))


def nb_count_nll(y: np.ndarray, mu: np.ndarray, r: float) -> np.ndarray:
    m = np.maximum(0.25, mu)
    return -nbinom.logpmf(y, r, r / (r + m))


def poisson_count_nll(y: np.ndarray, mu: np.ndarray) -> np.ndarray:
    return -poisson.logpmf(y, np.maximum(0.25, mu))


def eval_count_and_ou(
    y: np.ndarray,
    mu_mod: np.ndarray,
    r_mod: float,
    mu_base: np.ndarray,
    r_base: float,
    lines: tuple[float, ...],
    match_ids: np.ndarray,
    label: str,
) -> dict[str, Any]:
    """Evaluate exact NB count NLL, Poisson ablation, and binary O/U across lines."""
    nll_m = nb_count_nll(y, mu_mod, r_mod)
    nll_b = nb_count_nll(y, mu_base, r_base)
    nll_p = poisson_count_nll(y, mu_mod)
    bs_cnt = base.paired_bootstrap_ci(nll_m - nll_b, cluster_ids=match_ids, n_boot=3000, seed=42)
    bs_nb_vs_p = base.paired_bootstrap_ci(nll_m - nll_p, cluster_ids=match_ids, n_boot=3000, seed=42)

    slope = float(np.cov(mu_mod, y)[0, 1] / max(1e-9, np.var(mu_mod)))
    bias = float(np.mean(mu_mod - y))

    # Pooled binary O/U across all lines
    y_pool, pm_pool, pb_pool, pp_pool, cid_pool = [], [], [], [], []
    by_line: dict[str, Any] = {}
    for ln in lines:
        k_min = int(math.floor(ln)) + 1
        yk = (y >= k_min).astype(float)
        pm = base.nb_prob_ge(mu_mod, k_min, r_mod)
        pb = base.nb_prob_ge(mu_base, k_min, r_base)
        pp = 1.0 - poisson.cdf(k_min - 1, np.maximum(0.25, mu_mod))
        lm = base.binary_ll(yk, pm)
        lb = base.binary_ll(yk, pb)
        bs_ln = base.paired_bootstrap_ci(lm - lb, cluster_ids=match_ids, n_boot=2000, seed=42)
        by_line[f"{ln:.1f}"] = {
            "act_pct": round(100.0 * float(yk.mean()), 2),
            "mod_pct": round(100.0 * float(pm.mean()), 2),
            "mod_ll": round(float(lm.mean()), 5),
            "base_ll": round(float(lb.mean()), 5),
            "delta_ll": round(float(bs_ln["mean"]), 5),
            "p_val": round(float(bs_ln["p_val"]), 4),
            "ece_pp": round(100.0 * binary_ece(yk, pm), 3),
        }
        y_pool.append(yk)
        pm_pool.append(pm)
        pb_pool.append(pb)
        pp_pool.append(pp)
        cid_pool.append(match_ids)

    yp = np.concatenate(y_pool)
    pmp = np.concatenate(pm_pool)
    pbp = np.concatenate(pb_pool)
    ppp = np.concatenate(pp_pool)
    cidp = np.concatenate(cid_pool)
    lm_p = base.binary_ll(yp, pmp)
    lb_p = base.binary_ll(yp, pbp)
    lp_p = base.binary_ll(yp, ppp)
    bs_pool = base.paired_bootstrap_ci(lm_p - lb_p, cluster_ids=cidp, n_boot=3000, seed=42)
    bs_pool_p = base.paired_bootstrap_ci(lm_p - lp_p, cluster_ids=cidp, n_boot=3000, seed=42)
    ece_pool = binary_ece(yp, pmp)
    ece_base = binary_ece(yp, pbp)
    ece_pois = binary_ece(yp, ppp)
    brier_m = float(np.mean((yp - pmp) ** 2))
    brier_b = float(np.mean((yp - pbp) ** 2))

    print(f"\n--- {label} (n={len(y)} matches, {len(lines)} lines: {lines}) ---")
    print(
        f"  Count NB_NLL={nll_m.mean():.5f} vs Base={nll_b.mean():.5f} "
        f"(dNLL={bs_cnt['mean']:+.5f}, 95% CI [{bs_cnt['ci_lo']:+.5f}, {bs_cnt['ci_hi']:+.5f}], p={bs_cnt['p_val']:.4f}) "
        f"| vs Pois dNLL={bs_nb_vs_p['mean']:+.5f} (r_mod={r_mod:.2f}, r_base={r_base:.2f})"
    )
    print(f"  Mean slope={slope:.3f} | Mean bias={bias:+.3f} (Act={y.mean():.3f}, Mod={mu_mod.mean():.3f})")
    print(
        f"  Pooled O/U LL={lm_p.mean():.5f} vs Base={lb_p.mean():.5f} "
        f"(dLL={bs_pool['mean']:+.5f}, 95% CI [{bs_pool['ci_lo']:+.5f}, {bs_pool['ci_hi']:+.5f}], p={bs_pool['p_val']:.4f}) "
        f"| vs Pois dLL={bs_pool_p['mean']:+.5f}"
    )
    print(
        f"  Pooled Brier={brier_m:.5f} vs Base={brier_b:.5f} "
        f"| 10-bin ECE: Mod={100*ece_pool:.3f}pp vs Base={100*ece_base:.3f}pp vs Pois={100*ece_pois:.3f}pp"
    )
    for ln_k, st in by_line.items():
        print(
            f"    O/U {ln_k:>4s} | Act={st['act_pct']:5.2f}% Mod={st['mod_pct']:5.2f}% "
            f"| ModLL={st['mod_ll']:.5f} BaseLL={st['base_ll']:.5f} dLL={st['delta_ll']:+.5f} (p={st['p_val']:.4f}) "
            f"| ECE={st['ece_pp']:.2f}pp"
        )

    return {
        "n_matches": int(len(y)),
        "r_mod": round(float(r_mod), 3),
        "r_base": round(float(r_base), 3),
        "count_nb_nll": round(float(nll_m.mean()), 5),
        "count_base_nll": round(float(nll_b.mean()), 5),
        "count_delta_nll": round(float(bs_cnt["mean"]), 5),
        "count_delta_ci": [round(float(bs_cnt["ci_lo"]), 5), round(float(bs_cnt["ci_hi"]), 5)],
        "count_delta_p": round(float(bs_cnt["p_val"]), 4),
        "count_nb_vs_pois_dnll": round(float(bs_nb_vs_p["mean"]), 5),
        "mean_slope": round(slope, 4),
        "mean_bias": round(bias, 4),
        "pooled_ou_ll": round(float(lm_p.mean()), 5),
        "pooled_base_ll": round(float(lb_p.mean()), 5),
        "pooled_delta_ll": round(float(bs_pool["mean"]), 5),
        "pooled_delta_ci": [round(float(bs_pool["ci_lo"]), 5), round(float(bs_pool["ci_hi"]), 5)],
        "pooled_delta_p": round(float(bs_pool["p_val"]), 4),
        "pooled_nb_vs_pois_dll": round(float(bs_pool_p["mean"]), 5),
        "pooled_brier": round(brier_m, 5),
        "pooled_base_brier": round(brier_b, 5),
        "pooled_ece_pp": round(100.0 * ece_pool, 3),
        "pooled_base_ece_pp": round(100.0 * ece_base, 3),
        "pooled_pois_ece_pp": round(100.0 * ece_pois, 3),
        "by_line": by_line,
    }


def eval_3way_diff(
    yh: np.ndarray,
    ya: np.ndarray,
    p_mod: dict[int, np.ndarray],
    p_ind: dict[int, np.ndarray],
    p_base: dict[int, np.ndarray],
    handicaps: tuple[int, ...],
    match_ids: np.ndarray,
    label: str,
) -> dict[str, Any]:
    """Evaluate 3-way Most / Handicap markets: Copula NB vs Indep NB vs League-EWMA Copula Baseline."""
    lm_all, li_all, lb_all, cid_all = [], [], [], []
    y_all, pm_all, pi_all, pb_all = [], [], [], []
    by_h: dict[str, Any] = {}

    for h in handicaps:
        diff = yh + h - ya
        y3 = np.where(diff > 0, 0, np.where(diff == 0, 1, 2))
        pm = p_mod[h]
        pi = p_ind[h]
        pb = p_base[h]
        lm = base.multiclass_ll(y3, pm)
        li = base.multiclass_ll(y3, pi)
        lb = base.multiclass_ll(y3, pb)
        bs_b = base.paired_bootstrap_ci(lm - lb, cluster_ids=match_ids, n_boot=2000, seed=42)
        bs_i = base.paired_bootstrap_ci(lm - li, cluster_ids=match_ids, n_boot=2000, seed=42)
        by_h[f"{h:+d}"] = {
            "mod_ll": round(float(lm.mean()), 5),
            "ind_ll": round(float(li.mean()), 5),
            "base_ll": round(float(lb.mean()), 5),
            "delta_vs_base": round(float(bs_b["mean"]), 5),
            "p_vs_base": round(float(bs_b["p_val"]), 4),
            "delta_vs_ind": round(float(bs_i["mean"]), 5),
            "p_vs_ind": round(float(bs_i["p_val"]), 4),
            "ece_pp": round(100.0 * multiclass_ece(y3, pm), 3),
            "act_shares": [round(100.0 * float((y3 == c).mean()), 2) for c in range(3)],
            "mod_shares": [round(100.0 * float(pm[:, c].mean()), 2) for c in range(3)],
            "ind_shares": [round(100.0 * float(pi[:, c].mean()), 2) for c in range(3)],
        }
        lm_all.append(lm)
        li_all.append(li)
        lb_all.append(lb)
        cid_all.append(match_ids)
        y_all.append(y3)
        pm_all.append(pm)
        pi_all.append(pi)
        pb_all.append(pb)

    lm_p = np.concatenate(lm_all)
    li_p = np.concatenate(li_all)
    lb_p = np.concatenate(lb_all)
    cid_p = np.concatenate(cid_all)
    yp = np.concatenate(y_all)
    pmp = np.vstack(pm_all)
    pip = np.vstack(pi_all)
    pbp = np.vstack(pb_all)

    bs_base = base.paired_bootstrap_ci(lm_p - lb_p, cluster_ids=cid_p, n_boot=3000, seed=42)
    bs_ind = base.paired_bootstrap_ci(lm_p - li_p, cluster_ids=cid_p, n_boot=3000, seed=42)
    ece_m = multiclass_ece(yp, pmp)
    ece_i = multiclass_ece(yp, pip)
    ece_b = multiclass_ece(yp, pbp)

    print(f"\n--- {label} (n={len(yh)} matches, handicaps={handicaps}) ---")
    print(
        f"  Pooled 3-way LL={lm_p.mean():.5f} vs Base={lb_p.mean():.5f} "
        f"(dLL={bs_base['mean']:+.5f}, 95% CI [{bs_base['ci_lo']:+.5f}, {bs_base['ci_hi']:+.5f}], p={bs_base['p_val']:.4f})"
    )
    print(
        f"  Copula vs Indep NB: Indep LL={li_p.mean():.5f} "
        f"(Copula-Indep dLL={bs_ind['mean']:+.5f}, 95% CI [{bs_ind['ci_lo']:+.5f}, {bs_ind['ci_hi']:+.5f}], p={bs_ind['p_val']:.4f})"
    )
    print(
        f"  Class-avg 10-bin ECE: Copula={100*ece_m:.3f}pp | Indep={100*ece_i:.3f}pp | Base={100*ece_b:.3f}pp"
    )
    for hk, st in by_h.items():
        a0, a1, a2 = st["act_shares"]
        m0, m1, m2 = st["mod_shares"]
        i0, i1, i2 = st["ind_shares"]
        print(
            f"    h={hk:>2s} | LL={st['mod_ll']:.5f} vs Base={st['base_ll']:.5f} (dLL={st['delta_vs_base']:+.5f}, p={st['p_vs_base']:.4f}) "
            f"| vs Ind={st['delta_vs_ind']:+.5f} | ECE={st['ece_pp']:.2f}pp "
            f"| H/D/A Act=({a0:.1f}/{a1:.1f}/{a2:.1f}) Cop=({m0:.1f}/{m1:.1f}/{m2:.1f}) Ind=({i0:.1f}/{i1:.1f}/{i2:.1f})"
        )

    return {
        "n_matches": int(len(yh)),
        "handicaps": list(handicaps),
        "pooled_3way_ll": round(float(lm_p.mean()), 5),
        "pooled_ind_ll": round(float(li_p.mean()), 5),
        "pooled_base_ll": round(float(lb_p.mean()), 5),
        "delta_vs_base": round(float(bs_base["mean"]), 5),
        "delta_vs_base_ci": [round(float(bs_base["ci_lo"]), 5), round(float(bs_base["ci_hi"]), 5)],
        "p_vs_base": round(float(bs_base["p_val"]), 4),
        "delta_vs_ind": round(float(bs_ind["mean"]), 5),
        "delta_vs_ind_ci": [round(float(bs_ind["ci_lo"]), 5), round(float(bs_ind["ci_hi"]), 5)],
        "p_vs_ind": round(float(bs_ind["p_val"]), 4),
        "ece_copula_pp": round(100.0 * ece_m, 3),
        "ece_indep_pp": round(100.0 * ece_i, 3),
        "ece_base_pp": round(100.0 * ece_b, 3),
        "by_handicap": by_h,
    }


# ==============================================================================
# 4. Generic Frozen / Expanding NB-GLM Fitters (Separate & 50/50 Total Ensemble)
# ==============================================================================

def fit_predict_separate_pair(
    df: pd.DataFrame,
    tr_mask: np.ndarray,
    te_mask: np.ndarray,
    y_h_col: str,
    y_a_col: str,
    off_h_col: str,
    off_a_col: str,
    h_cols: list[str],
    a_cols: list[str],
    r_fixed: float,
    l2: float = 150.0,
) -> dict[str, Any]:
    Xh = np.nan_to_num(df[h_cols].to_numpy(float), nan=0.0)
    Xa = np.nan_to_num(df[a_cols].to_numpy(float), nan=0.0)
    oh = np.log(np.maximum(0.5, df[off_h_col].to_numpy(float)))
    oa = np.log(np.maximum(0.5, df[off_a_col].to_numpy(float)))
    yh = df[y_h_col].to_numpy(float)
    ya = df[y_a_col].to_numpy(float)

    mh = v2._fit_nb_glm_single(Xh[tr_mask], yh[tr_mask], oh[tr_mask], r_fixed=r_fixed, l2=l2)
    ma = v2._fit_nb_glm_single(Xa[tr_mask], ya[tr_mask], oa[tr_mask], r_fixed=r_fixed, l2=l2)

    mu_h_tr = v2._predict_nb_glm_single(mh, Xh[tr_mask], oh[tr_mask])
    mu_a_tr = v2._predict_nb_glm_single(ma, Xa[tr_mask], oa[tr_mask])
    r_h = fit_mle_nb_r(yh[tr_mask], mu_h_tr)
    r_a = fit_mle_nb_r(ya[tr_mask], mu_a_tr)
    rho = fit_copula_rho(yh[tr_mask], ya[tr_mask], mu_h_tr, mu_a_tr, r_h, r_a)

    # Also fit baseline MLE r and copula rho strictly on training window
    bh_tr = df.loc[tr_mask, off_h_col].to_numpy(float)
    ba_tr = df.loc[tr_mask, off_a_col].to_numpy(float)
    r_h_base = fit_mle_nb_r(yh[tr_mask], bh_tr)
    r_a_base = fit_mle_nb_r(ya[tr_mask], ba_tr)
    rho_base = fit_copula_rho(yh[tr_mask], ya[tr_mask], bh_tr, ba_tr, r_h_base, r_a_base)

    mu_h_te = v2._predict_nb_glm_single(mh, Xh[te_mask], oh[te_mask])
    mu_a_te = v2._predict_nb_glm_single(ma, Xa[te_mask], oa[te_mask])
    return {
        "mu_h": mu_h_te, "mu_a": mu_a_te,
        "r_h": r_h, "r_a": r_a, "rho": rho,
        "r_h_base": r_h_base, "r_a_base": r_a_base, "rho_base": rho_base,
        "mu_h_tr": mu_h_tr, "mu_a_tr": mu_a_tr,
        "m_h": mh, "m_a": ma,
    }


def fit_predict_total_ensemble(
    df: pd.DataFrame,
    tr_mask: np.ndarray,
    te_mask: np.ndarray,
    y_tot_col: str,
    y_h_col: str,
    y_a_col: str,
    off_tot_col: str,
    off_h_col: str,
    off_a_col: str,
    tot_cols: list[str],
    h_cols: list[str],
    a_cols: list[str],
    r_tot_fixed: float,
    r_sep_fixed: float,
    l2_tot: float = 250.0,
    l2_sep: float = 150.0,
) -> dict[str, Any]:
    Xt = np.nan_to_num(df[tot_cols].to_numpy(float), nan=0.0)
    Xh = np.nan_to_num(df[h_cols].to_numpy(float), nan=0.0)
    Xa = np.nan_to_num(df[a_cols].to_numpy(float), nan=0.0)
    ot = np.log(np.maximum(1.0, df[off_tot_col].to_numpy(float)))
    oh = np.log(np.maximum(0.5, df[off_h_col].to_numpy(float)))
    oa = np.log(np.maximum(0.5, df[off_a_col].to_numpy(float)))
    yt = df[y_tot_col].to_numpy(float)
    yh = df[y_h_col].to_numpy(float)
    ya = df[y_a_col].to_numpy(float)

    mt = v2._fit_nb_glm_single(Xt[tr_mask], yt[tr_mask], ot[tr_mask], r_fixed=r_tot_fixed, l2=l2_tot)
    mh = v2._fit_nb_glm_single(Xh[tr_mask], yh[tr_mask], oh[tr_mask], r_fixed=r_sep_fixed, l2=l2_sep)
    ma = v2._fit_nb_glm_single(Xa[tr_mask], ya[tr_mask], oa[tr_mask], r_fixed=r_sep_fixed, l2=l2_sep)

    mu_tr_t = v2._predict_nb_glm_single(mt, Xt[tr_mask], ot[tr_mask])
    mu_tr_h = v2._predict_nb_glm_single(mh, Xh[tr_mask], oh[tr_mask])
    mu_tr_a = v2._predict_nb_glm_single(ma, Xa[tr_mask], oa[tr_mask])
    mu_tr_s = mu_tr_h + mu_tr_a
    r_t = fit_mle_nb_r(yt[tr_mask], mu_tr_t)
    r_s = fit_mle_nb_r(yt[tr_mask], mu_tr_s)
    r_ens = 0.5 * (r_t + r_s)
    r_base = fit_mle_nb_r(yt[tr_mask], df.loc[tr_mask, off_tot_col].to_numpy(float))

    mu_te_t = v2._predict_nb_glm_single(mt, Xt[te_mask], ot[te_mask])
    mu_te_h = v2._predict_nb_glm_single(mh, Xh[te_mask], oh[te_mask])
    mu_te_a = v2._predict_nb_glm_single(ma, Xa[te_mask], oa[te_mask])
    mu_te_ens = 0.5 * (mu_te_t + mu_te_h + mu_te_a)
    return {
        "mu_tot": mu_te_ens,
        "mu_direct": mu_te_t,
        "mu_sep_sum": mu_te_h + mu_te_a,
        "mu_h": mu_te_h,
        "mu_a": mu_te_a,
        "r_ens": r_ens,
        "r_base": r_base,
    }


def main() -> None:
    raw = load_dedup_football_data(base.ALL_FD_SEASONS)
    fd = build_all_causal_features(raw)

    tr_mask = (fd["dt"] < pd.Timestamp(HOLDOUT_CUTOFF)).to_numpy() & (fd["min_n_v2"].to_numpy(float) >= 8)
    te_mask = (fd["dt"] >= pd.Timestamp(HOLDOUT_CUTOFF)).to_numpy() & (fd["min_n_v2"].to_numpy(float) >= 10)
    hold = fd.loc[te_mask].copy().reset_index(drop=True)
    mids = hold["fd_idx"].to_numpy()

    print("\n================================================================================")
    print(f"STRICTLY CAUSAL UNTOUCHED HOLDOUT BENCHMARK (>= {HOLDOUT_CUTOFF}: 2025-26 + 2026-27)")
    print(f"  Train (< {HOLDOUT_CUTOFF}, min_n>=8): n={int(tr_mask.sum())} matches")
    print(
        f"  Holdout (>= {HOLDOUT_CUTOFF}, min_n>=10): n={len(hold)} matches "
        f"| leagues={hold['league'].nunique()} | span {hold['dt'].min().date()} .. {hold['dt'].max().date()}"
    )
    print("================================================================================")

    summary: dict[str, Any] = {
        "holdout_cutoff": HOLDOUT_CUTOFF,
        "n_train": int(tr_mask.sum()),
        "n_holdout": int(len(hold)),
        "holdout_span": [str(hold["dt"].min().date()), str(hold["dt"].max().date())],
        "leagues": sorted(hold["league"].unique().tolist()),
    }

    # --------------------------------------------------------------------------
    # A. TEAM CORNERS (HC, AC) + CORNER MATCH BET (3-way) + CORNER HANDICAP (3-way)
    # --------------------------------------------------------------------------
    c_fund = fit_predict_separate_pair(
        fd, tr_mask, te_mask, "HC", "AC", "bh_c", "ba_c",
        FEAT_HC_FUND, FEAT_AC_FUND, r_fixed=10.5, l2=150.0,
    )
    c_mkt = fit_predict_separate_pair(
        fd, tr_mask, te_mask, "HC", "AC", "bh_c", "ba_c",
        FEAT_HC_MKT, FEAT_AC_MKT, r_fixed=10.5, l2=150.0,
    )
    print(
        f"\n[Corners Separate NB-GLM + Copula Training Fits (<{HOLDOUT_CUTOFF})]\n"
        f"  League-EWMA Base : r_h={c_fund['r_h_base']:.2f}, r_a={c_fund['r_a_base']:.2f}, rho={c_fund['rho_base']:+.4f}\n"
        f"  Pure Fundamentals: r_h={c_fund['r_h']:.2f}, r_a={c_fund['r_a']:.2f}, rho={c_fund['rho']:+.4f}\n"
        f"  Market (+1X2/O25): r_h={c_mkt['r_h']:.2f}, r_a={c_mkt['r_a']:.2f}, rho={c_mkt['rho']:+.4f}"
    )

    yh_c = hold["HC"].to_numpy(float)
    ya_c = hold["AC"].to_numpy(float)
    bh_c = hold["bh_c"].to_numpy(float)
    ba_c = hold["ba_c"].to_numpy(float)

    summary["home_corners_fund"] = eval_count_and_ou(
        yh_c, c_fund["mu_h"], c_fund["r_h"], bh_c, c_fund["r_h_base"],
        lines=(2.5, 3.5, 4.5, 5.5, 6.5, 7.5), match_ids=mids,
        label="HOME TEAM CORNERS O/U - Corners v2 Separate NB-GLM (FROZEN Pure Fundamentals)",
    )
    summary["away_corners_fund"] = eval_count_and_ou(
        ya_c, c_fund["mu_a"], c_fund["r_a"], ba_c, c_fund["r_a_base"],
        lines=(2.5, 3.5, 4.5, 5.5, 6.5, 7.5), match_ids=mids,
        label="AWAY TEAM CORNERS O/U - Corners v2 Separate NB-GLM (FROZEN Pure Fundamentals)",
    )
    summary["home_corners_mkt"] = eval_count_and_ou(
        yh_c, c_mkt["mu_h"], c_mkt["r_h"], bh_c, c_mkt["r_h_base"],
        lines=(2.5, 3.5, 4.5, 5.5, 6.5, 7.5), match_ids=mids,
        label="HOME TEAM CORNERS O/U - Market-Anchored (+1X2/OU2.5)",
    )
    summary["away_corners_mkt"] = eval_count_and_ou(
        ya_c, c_mkt["mu_a"], c_mkt["r_a"], ba_c, c_mkt["r_a_base"],
        lines=(2.5, 3.5, 4.5, 5.5, 6.5, 7.5), match_ids=mids,
        label="AWAY TEAM CORNERS O/U - Market-Anchored (+1X2/OU2.5)",
    )

    # Corner Match Bet (h=0) & Corner Handicap (h in {-2, -1, +1, +2})
    h_grid = (-2, -1, 0, 1, 2)
    p_c_base = copula_nb_diff_3way_probs(bh_c, ba_c, c_fund["r_h_base"], c_fund["r_a_base"], c_fund["rho_base"], h_grid, k_max=28)
    p_c_ind = copula_nb_diff_3way_probs(c_fund["mu_h"], c_fund["mu_a"], c_fund["r_h"], c_fund["r_a"], 0.0, h_grid, k_max=28)
    p_c_cop = copula_nb_diff_3way_probs(c_fund["mu_h"], c_fund["mu_a"], c_fund["r_h"], c_fund["r_a"], c_fund["rho"], h_grid, k_max=28)
    p_c_mkt_ind = copula_nb_diff_3way_probs(c_mkt["mu_h"], c_mkt["mu_a"], c_mkt["r_h"], c_mkt["r_a"], 0.0, h_grid, k_max=28)
    p_c_mkt_cop = copula_nb_diff_3way_probs(c_mkt["mu_h"], c_mkt["mu_a"], c_mkt["r_h"], c_mkt["r_a"], c_mkt["rho"], h_grid, k_max=28)

    summary["corner_match_bet_fund"] = eval_3way_diff(
        yh_c, ya_c, p_c_cop, p_c_ind, p_c_base, handicaps=(0,), match_ids=mids,
        label="CORNER MATCH BET (3-way Most Corners) - Copula NB (FROZEN Pure Fundamentals)",
    )
    summary["corner_handicap_fund"] = eval_3way_diff(
        yh_c, ya_c, p_c_cop, p_c_ind, p_c_base, handicaps=(-2, -1, 1, 2), match_ids=mids,
        label="CORNER HANDICAP (3-way, h=-2,-1,+1,+2) - Copula NB (FROZEN Pure Fundamentals)",
    )
    summary["corner_match_bet_mkt"] = eval_3way_diff(
        yh_c, ya_c, p_c_mkt_cop, p_c_mkt_ind, p_c_base, handicaps=(0,), match_ids=mids,
        label="CORNER MATCH BET (3-way Most Corners) - Market-Anchored (+1X2/OU2.5)",
    )
    summary["corner_handicap_mkt"] = eval_3way_diff(
        yh_c, ya_c, p_c_mkt_cop, p_c_mkt_ind, p_c_base, handicaps=(-2, -1, 1, 2), match_ids=mids,
        label="CORNER HANDICAP (3-way, h=-2,-1,+1,+2) - Market-Anchored (+1X2/OU2.5)",
    )

    # Also compare Total Corners O/U on the exact same holdout set as a reference yardstick!
    mu_tc_fund, r_tc_fund, _ = v2.fit_and_predict_ensemble(
        fd, tr_mask, te_mask, v2.FEAT_TOT_FUND, v2.FEAT_H_FUND, v2.FEAT_A_FUND
    )
    r_tc_base = fit_mle_nb_r(fd.loc[tr_mask, "tot_corners"].to_numpy(float), fd.loc[tr_mask, "lg_ewma"].to_numpy(float))
    summary["total_corners_ref_fund"] = eval_count_and_ou(
        hold["tot_corners"].to_numpy(float), mu_tc_fund, r_tc_fund,
        hold["lg_ewma"].to_numpy(float), r_tc_base,
        lines=(8.5, 9.5, 10.5), match_ids=mids,
        label="REFERENCE: MATCH TOTAL CORNERS O/U - Corners v2 (FROZEN Pure Fundamentals)",
    )

    # --------------------------------------------------------------------------
    # B. MATCH TOTAL SHOTS O/U (HS + AS)
    # --------------------------------------------------------------------------
    sh_fund = fit_predict_total_ensemble(
        fd, tr_mask, te_mask, "tot_shots", "HS", "AS", "lg_s_ewma", "bh_s", "ba_s",
        FEAT_SHOTS_TOT_FUND, FEAT_HS_FUND, FEAT_AS_FUND, r_tot_fixed=65.0, r_sep_fixed=12.0,
    )
    sh_mkt = fit_predict_total_ensemble(
        fd, tr_mask, te_mask, "tot_shots", "HS", "AS", "lg_s_ewma", "bh_s", "ba_s",
        FEAT_SHOTS_TOT_MKT, FEAT_HS_MKT, FEAT_AS_MKT, r_tot_fixed=65.0, r_sep_fixed=12.0,
    )
    summary["total_shots_fund"] = eval_count_and_ou(
        hold["tot_shots"].to_numpy(float), sh_fund["mu_tot"], sh_fund["r_ens"],
        hold["lg_s_ewma"].to_numpy(float), sh_fund["r_base"],
        lines=(21.5, 23.5, 25.5, 27.5), match_ids=mids,
        label="MATCH TOTAL SHOTS O/U - Unclipped NB-Kalman 50/50 Ensemble (FROZEN Pure Fundamentals)",
    )
    summary["total_shots_mkt"] = eval_count_and_ou(
        hold["tot_shots"].to_numpy(float), sh_mkt["mu_tot"], sh_mkt["r_ens"],
        hold["lg_s_ewma"].to_numpy(float), sh_mkt["r_base"],
        lines=(21.5, 23.5, 25.5, 27.5), match_ids=mids,
        label="MATCH TOTAL SHOTS O/U - Market-Anchored (+1X2/OU2.5)",
    )

    # --------------------------------------------------------------------------
    # C. MATCH TOTAL SHOTS ON TARGET O/U (HST + AST) + TEAM MOST SoT (3-way)
    # --------------------------------------------------------------------------
    sot_tot_fund = fit_predict_total_ensemble(
        fd, tr_mask, te_mask, "tot_sot", "HST", "AST", "lg_sot_ewma", "bh_sot", "ba_sot",
        FEAT_SOT_TOT_FUND, FEAT_HST_FUND, FEAT_AST_FUND, r_tot_fixed=50.0, r_sep_fixed=11.0,
    )
    sot_tot_mkt = fit_predict_total_ensemble(
        fd, tr_mask, te_mask, "tot_sot", "HST", "AST", "lg_sot_ewma", "bh_sot", "ba_sot",
        FEAT_SOT_TOT_MKT, FEAT_HST_MKT, FEAT_AST_MKT, r_tot_fixed=50.0, r_sep_fixed=11.0,
    )
    summary["total_sot_fund"] = eval_count_and_ou(
        hold["tot_sot"].to_numpy(float), sot_tot_fund["mu_tot"], sot_tot_fund["r_ens"],
        hold["lg_sot_ewma"].to_numpy(float), sot_tot_fund["r_base"],
        lines=(6.5, 7.5, 8.5, 9.5, 10.5), match_ids=mids,
        label="MATCH TOTAL SHOTS ON TARGET O/U - Unclipped NB-Kalman 50/50 Ensemble (FROZEN Pure Fundamentals)",
    )
    summary["total_sot_mkt"] = eval_count_and_ou(
        hold["tot_sot"].to_numpy(float), sot_tot_mkt["mu_tot"], sot_tot_mkt["r_ens"],
        hold["lg_sot_ewma"].to_numpy(float), sot_tot_mkt["r_base"],
        lines=(6.5, 7.5, 8.5, 9.5, 10.5), match_ids=mids,
        label="MATCH TOTAL SHOTS ON TARGET O/U - Market-Anchored (+1X2/OU2.5)",
    )

    sot_sep_fund = fit_predict_separate_pair(
        fd, tr_mask, te_mask, "HST", "AST", "bh_sot", "ba_sot",
        FEAT_HST_FUND, FEAT_AST_FUND, r_fixed=11.0, l2=150.0,
    )
    sot_sep_mkt = fit_predict_separate_pair(
        fd, tr_mask, te_mask, "HST", "AST", "bh_sot", "ba_sot",
        FEAT_HST_MKT, FEAT_AST_MKT, r_fixed=11.0, l2=150.0,
    )
    yh_sot = hold["HST"].to_numpy(float)
    ya_sot = hold["AST"].to_numpy(float)
    bh_sot = hold["bh_sot"].to_numpy(float)
    ba_sot = hold["ba_sot"].to_numpy(float)
    print(
        f"\n[SoT Separate NB-GLM + Copula Training Fits (<{HOLDOUT_CUTOFF})]\n"
        f"  League-EWMA Base : r_h={sot_sep_fund['r_h_base']:.2f}, r_a={sot_sep_fund['r_a_base']:.2f}, rho={sot_sep_fund['rho_base']:+.4f}\n"
        f"  Pure Fundamentals: r_h={sot_sep_fund['r_h']:.2f}, r_a={sot_sep_fund['r_a']:.2f}, rho={sot_sep_fund['rho']:+.4f}\n"
        f"  Market (+1X2/O25): r_h={sot_sep_mkt['r_h']:.2f}, r_a={sot_sep_mkt['r_a']:.2f}, rho={sot_sep_mkt['rho']:+.4f}"
    )
    p_sot_base = copula_nb_diff_3way_probs(bh_sot, ba_sot, sot_sep_fund["r_h_base"], sot_sep_fund["r_a_base"], sot_sep_fund["rho_base"], (0,), k_max=22)
    p_sot_ind = copula_nb_diff_3way_probs(sot_sep_fund["mu_h"], sot_sep_fund["mu_a"], sot_sep_fund["r_h"], sot_sep_fund["r_a"], 0.0, (0,), k_max=22)
    p_sot_cop = copula_nb_diff_3way_probs(sot_sep_fund["mu_h"], sot_sep_fund["mu_a"], sot_sep_fund["r_h"], sot_sep_fund["r_a"], sot_sep_fund["rho"], (0,), k_max=22)
    p_sot_mkt_ind = copula_nb_diff_3way_probs(sot_sep_mkt["mu_h"], sot_sep_mkt["mu_a"], sot_sep_mkt["r_h"], sot_sep_mkt["r_a"], 0.0, (0,), k_max=22)
    p_sot_mkt_cop = copula_nb_diff_3way_probs(sot_sep_mkt["mu_h"], sot_sep_mkt["mu_a"], sot_sep_mkt["r_h"], sot_sep_mkt["r_a"], sot_sep_mkt["rho"], (0,), k_max=22)

    summary["team_most_sot_fund"] = eval_3way_diff(
        yh_sot, ya_sot, p_sot_cop, p_sot_ind, p_sot_base, handicaps=(0,), match_ids=mids,
        label="TEAM MOST SHOTS ON TARGET (3-way) - Copula NB (FROZEN Pure Fundamentals)",
    )
    summary["team_most_sot_mkt"] = eval_3way_diff(
        yh_sot, ya_sot, p_sot_mkt_cop, p_sot_mkt_ind, p_sot_base, handicaps=(0,), match_ids=mids,
        label="TEAM MOST SHOTS ON TARGET (3-way) - Market-Anchored (+1X2/OU2.5)",
    )

    # --------------------------------------------------------------------------
    # D. EXPANDING SEASON-BY-SEASON WALK-FORWARD CHECK ON HOLDOUT (>= 2025-07-01)
    # --------------------------------------------------------------------------
    print("\n================================================================================")
    print("EXPANDING SEASON-BY-SEASON CHECK ON HOLDOUT (>= 2025-07-01: refit strictly < season)")
    print("================================================================================")
    syr = fd["season_end_year"].to_numpy(int)
    min_n = fd["min_n_v2"].to_numpy(float)
    exp_mu_hc = np.full(len(fd), np.nan)
    exp_mu_ac = np.full(len(fd), np.nan)
    exp_mu_sh = np.full(len(fd), np.nan)
    exp_mu_sot = np.full(len(fd), np.nan)
    exp_r_hc = np.full(len(fd), np.nan)
    exp_r_ac = np.full(len(fd), np.nan)
    exp_r_sh = np.full(len(fd), np.nan)
    exp_r_sot = np.full(len(fd), np.nan)

    for yr in (2026, 2027):
        tr_y = (syr < yr) & (min_n >= 8)
        te_y = (syr == yr) & te_mask
        if te_y.sum() == 0:
            continue
        cy = fit_predict_separate_pair(
            fd, tr_y, te_y, "HC", "AC", "bh_c", "ba_c",
            FEAT_HC_FUND, FEAT_AC_FUND, r_fixed=10.5, l2=150.0,
        )
        sy = fit_predict_total_ensemble(
            fd, tr_y, te_y, "tot_shots", "HS", "AS", "lg_s_ewma", "bh_s", "ba_s",
            FEAT_SHOTS_TOT_FUND, FEAT_HS_FUND, FEAT_AS_FUND, r_tot_fixed=65.0, r_sep_fixed=12.0,
        )
        soty = fit_predict_total_ensemble(
            fd, tr_y, te_y, "tot_sot", "HST", "AST", "lg_sot_ewma", "bh_sot", "ba_sot",
            FEAT_SOT_TOT_FUND, FEAT_HST_FUND, FEAT_AST_FUND, r_tot_fixed=50.0, r_sep_fixed=11.0,
        )
        exp_mu_hc[te_y], exp_r_hc[te_y] = cy["mu_h"], cy["r_h"]
        exp_mu_ac[te_y], exp_r_ac[te_y] = cy["mu_a"], cy["r_a"]
        exp_mu_sh[te_y], exp_r_sh[te_y] = sy["mu_tot"], sy["r_ens"]
        exp_mu_sot[te_y], exp_r_sot[te_y] = soty["mu_tot"], soty["r_ens"]

    def _quick_exp(name: str, yv: np.ndarray, muv: np.ndarray, rv: np.ndarray, bv: np.ndarray, rb: float) -> dict[str, float]:
        lm = -nbinom.logpmf(yv, rv, rv / (rv + np.maximum(0.25, muv)))
        lb = -nbinom.logpmf(yv, rb, rb / (rb + np.maximum(0.25, bv)))
        print(f"  {name:24s}: Expanding Count NB_NLL={lm.mean():.5f} vs Base={lb.mean():.5f} (dNLL={(lm - lb).mean():+.5f})")
        return {"exp_nll": round(float(lm.mean()), 5), "delta_vs_base": round(float((lm - lb).mean()), 5)}

    summary["expanding_check"] = {
        "home_corners": _quick_exp("Home Corners (HC)", yh_c, exp_mu_hc[te_mask], exp_r_hc[te_mask], bh_c, c_fund["r_h_base"]),
        "away_corners": _quick_exp("Away Corners (AC)", ya_c, exp_mu_ac[te_mask], exp_r_ac[te_mask], ba_c, c_fund["r_a_base"]),
        "total_shots": _quick_exp("Total Shots (HS+AS)", hold["tot_shots"].to_numpy(float), exp_mu_sh[te_mask], exp_r_sh[te_mask], hold["lg_s_ewma"].to_numpy(float), sh_fund["r_base"]),
        "total_sot": _quick_exp("Total SoT (HST+AST)", hold["tot_sot"].to_numpy(float), exp_mu_sot[te_mask], exp_r_sot[te_mask], hold["lg_sot_ewma"].to_numpy(float), sot_tot_fund["r_base"]),
    }

    summary["copula_params_train"] = {
        "corners_base": {"r_h": round(c_fund["r_h_base"], 3), "r_a": round(c_fund["r_a_base"], 3), "rho": round(c_fund["rho_base"], 4)},
        "corners_fund": {"r_h": round(c_fund["r_h"], 3), "r_a": round(c_fund["r_a"], 3), "rho": round(c_fund["rho"], 4)},
        "corners_mkt": {"r_h": round(c_mkt["r_h"], 3), "r_a": round(c_mkt["r_a"], 3), "rho": round(c_mkt["rho"], 4)},
        "sot_base": {"r_h": round(sot_sep_fund["r_h_base"], 3), "r_a": round(sot_sep_fund["r_a_base"], 3), "rho": round(sot_sep_fund["rho_base"], 4)},
        "sot_fund": {"r_h": round(sot_sep_fund["r_h"], 3), "r_a": round(sot_sep_fund["r_a"], 3), "rho": round(sot_sep_fund["rho"], 4)},
        "sot_mkt": {"r_h": round(sot_sep_mkt["r_h"], 3), "r_a": round(sot_sep_mkt["r_a"], 3), "rho": round(sot_sep_mkt["rho"], 4)},
    }

    OUT_SUMMARY_JSON.parent.mkdir(parents=True, exist_ok=True)
    with open(OUT_SUMMARY_JSON, "w", encoding="utf-8") as f:
        json.dump(summary, f, indent=2)
    print(f"\nSaved holdout benchmark summary JSON -> {OUT_SUMMARY_JSON}", flush=True)


if __name__ == "__main__":
    main()
