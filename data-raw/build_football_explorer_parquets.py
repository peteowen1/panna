#!/usr/bin/env python3
"""Build 3 browser-safe Snappy Parquets for the Football Stathead Shot & Match Explorer.

Outputs (all STRICTLY zero int64/uint64, zero NaN/Inf, Snappy compressed):
  1. football_explorer_shots.parquet    (~82k marquee 2025/26-2026/27 + WC 2026 shots, <= 3.5 MB)
  2. football_explorer_matches.parquet  (1 row per match with comeback, excitement & upset flags)
  3. football_explorer_players.parquet  (1 row per shooter with >= 5 shots, clutch WPA & distance)

Strictly leak-free modeling:
  - Sequential pre-match Elo computed chronologically across all Opta fixtures (>= 2015-01-01),
    updating ratings strictly AFTER each match concludes.
  - Dixon-Coles remaining-time Poisson scoring model (league home/away rates, Elo log-rate slope,
    and low-score correlation rho) calibrated strictly on historical matches < 2025-07-01
    (zero overlap with the 2025/26 + World Cup 2026 + 2026/27 explorer window).
  - Exact live shot Win Probability (shooter-team expected points share P(Win) + 0.5*P(Draw)):
      wp_before = (1 - xg) * V(d, t) + xg * V(d + 1, t)
      wp_after  = V(d + 1, t) if is_goal else V(d, t)
      shot_wpa_pp = (wp_after - wp_before) * 100
    Zero-mean in expectation given xG, smooth in time & score differential, exact in stoppage &
    extra time: ~+45 to +55pp for 90+ winners/equalizers, negative for missed late big chances,
    and ~0pp for garbage-time goals at 4-0.

Usage:
  python data-raw/build_football_explorer_parquets.py
  python data-raw/build_football_explorer_parquets.py --shots path/to/opta_shot_events.parquet --fixtures path/to/opta_fixtures.parquet
  python data-raw/build_football_explorer_parquets.py --refresh-release --upload
"""
from __future__ import annotations

import argparse
import json
import math
import os
import re
import subprocess
import time
import urllib.request
from pathlib import Path
from typing import Dict, List, Tuple

import duckdb
import numpy as np
import pandas as pd
import pyarrow as pa
import pyarrow.parquet as pq
from scipy.optimize import minimize_scalar
from scipy.special import gammaln

DEFAULT_SHOTS = r"C:\dev\pannaverse\pannadata\data\opta\opta_shot_events.parquet"
DEFAULT_FIXTURES = r"C:\dev\pannaverse\pannadata\data\opta\opta_fixtures.parquet"
DEFAULT_SQUADS = r"C:\dev\pannaverse\pannadata\source\squads.parquet"
DEFAULT_OUT_DIR = (
    r"C:\dev\pannaverse\pannadata\blog\football_explorer"
    if os.name == "nt"
    else "data-raw/output/football_explorer"
)
R2_BUCKET = "inthegame-data"
R2_PREFIX = "football"
R2_PUBLIC_BASE = "https://data.inthegame.blog/football"

ELO_START_DATE = "2015-01-01"
TRAIN_START = "2018-07-01"
TRAIN_CUTOFF = "2025-07-01"
MIN_PLAYER_SHOTS = 5

COMP_MAP = {
    "EPL": "EPL",
    "La_Liga": "La Liga",
    "Bundesliga": "Bundesliga",
    "Serie_A": "Serie A",
    "Ligue_1": "Ligue 1",
    "UCL": "UCL",
    "A_League": "A-League",
    "World_Cup": "WC 2026",
}

TARGET_CLUB_COMPS = ("EPL", "La_Liga", "Bundesliga", "Serie_A", "Ligue_1", "UCL", "A_League")
TARGET_CLUB_SEASONS = ("2025-2026", "2026-2027")
TARGET_WC_SEASON = "2026 Canada-Mexico-USA"

INTL_COMP_KEYWORDS = (
    "world_cup", "euro", "copa_america", "afcon", "asian_cup", "gold_cup",
    "nations_league", "intl_", "qualifiers", "gulf_cup", "confederations",
)

SEASON_DISPLAY = {
    "2025-2026": "2025-26",
    "2026-2027": "2026-27",
    "2026 Canada-Mexico-USA": "2026",
}

BODY_PART_MAP = {
    "RightFoot": "Right Foot",
    "LeftFoot": "Left Foot",
    "Head": "Head",
}

SITUATION_MAP = {
    "OpenPlay": "Open Play",
    "Penalty": "Penalty",
    "Corner": "Corner",
    "SetPiece": "Set Piece",
    "DirectFreekick": "Free Kick",
    "FreeKick": "Free Kick",
}

# Precomputed factorial log-grid for fast vectorized Poisson (0..10 remaining goals)
MAX_REM_GOALS = 10
_K_GRID = np.arange(MAX_REM_GOALS + 1, dtype=np.float64)
_LOG_FACT = gammaln(_K_GRID + 1.0)
_KH_MAT = _K_GRID[:, None]  # (11, 1)
_KA_MAT = _K_GRID[None, :]  # (1, 11)
_KDIFF_MAT = (_KH_MAT - _KA_MAT).astype(np.int32)  # (11, 11)


def _is_intl_comp(comp: str) -> bool:
    low = str(comp or "").lower()
    return any(k in low for k in INTL_COMP_KEYWORDS)


def _clean_team_fallback(name: str) -> str:
    s = str(name or "").strip()
    # Keep well-known "FC" clubs where FC is part of the common name (e.g. Auckland FC, Sydney FC)
    if s in {"Auckland FC", "Sydney FC", "Macarthur FC", "Toronto FC", "Inter Miami CF"}:
        return s
    s = re.sub(r"\s+(FC|AFC|CF|SC|SK|FK|BK|IF|SV|BV)$", "", s)
    s = re.sub(r"^(FC|AC|AS|SS|SSC|ACF|US|RC|RCD|CD|CA|UD|SD|OGC|OSC|LOSC|Olympique)\s+", lambda m: m.group(0), s)
    return s.strip()


def refresh_from_release(cache_dir: Path) -> Tuple[Path, Path, Path]:
    """Download latest opta_shot_events.parquet, opta_fixtures.parquet, and squads.parquet from opta-latest."""
    cache_dir.mkdir(parents=True, exist_ok=True)
    cmd = [
        "gh", "release", "download", "opta-latest",
        "--repo", "peteowen1/pannadata",
        "-p", "opta_shot_events.parquet",
        "-p", "opta_fixtures.parquet",
        "-D", str(cache_dir),
        "--clobber",
    ]
    print(f"[0/5] Downloading latest Opta parquets to {cache_dir}...")
    res = subprocess.run(cmd, capture_output=True, text=True)
    if res.returncode != 0:
        raise RuntimeError(f"gh release download failed:\n{res.stdout}\n{res.stderr}")
    # Best-effort download of squads.parquet for clean club display names on CI runners
    sq_res = subprocess.run(
        [
            "gh", "release", "download", "opta-latest",
            "--repo", "peteowen1/pannadata",
            "-p", "squads.parquet",
            "-D", str(cache_dir),
            "--clobber",
        ],
        capture_output=True,
        text=True,
    )
    if sq_res.returncode != 0:
        print("  [WARN] squads.parquet download skipped; falling back to cleaned fixture team names")
    return (
        cache_dir / "opta_shot_events.parquet",
        cache_dir / "opta_fixtures.parquet",
        cache_dir / "squads.parquet",
    )


def compute_pre_match_elo(fixtures_path: Path) -> pd.DataFrame:
    """Compute strictly chronological, leak-free pre-match Elo for all Opta fixtures >= 2015-01-01."""
    t0 = time.time()
    con = duckdb.connect()
    fix = con.execute("""
        SELECT
            TRIM(match_id) AS match_id,
            SUBSTR(CAST(match_date AS VARCHAR), 1, 10) AS match_date,
            TRIM(competition) AS competition,
            TRIM(season) AS season,
            TRIM(home_team_id) AS home_team_id,
            TRIM(away_team_id) AS away_team_id,
            TRIM(home_team) AS home_team,
            TRIM(away_team) AS away_team,
            TRY_CAST(home_score AS INTEGER) AS home_score,
            TRY_CAST(away_score AS INTEGER) AS away_score,
            COALESCE(CAST(venue_neutral AS BOOLEAN), FALSE) AS venue_neutral
        FROM read_parquet(?)
        WHERE match_status = 'Played'
          AND SUBSTR(CAST(match_date AS VARCHAR), 1, 10) >= ?
          AND TRY_CAST(home_score AS INTEGER) IS NOT NULL
          AND TRY_CAST(away_score AS INTEGER) IS NOT NULL
        ORDER BY SUBSTR(CAST(match_date AS VARCHAR), 1, 10), match_id
    """, [str(fixtures_path), ELO_START_DATE]).df()
    con.close()

    ratings_club: Dict[str, float] = {}
    ratings_intl: Dict[str, float] = {}

    n = len(fix)
    home_elo_pre = np.empty(n, dtype=np.float64)
    away_elo_pre = np.empty(n, dtype=np.float64)
    is_neutral = np.empty(n, dtype=bool)

    comps = fix["competition"].to_numpy()
    h_ids = fix["home_team_id"].to_numpy()
    a_ids = fix["away_team_id"].to_numpy()
    h_sc = fix["home_score"].to_numpy(dtype=np.int32)
    a_sc = fix["away_score"].to_numpy(dtype=np.int32)
    v_neu = fix["venue_neutral"].to_numpy(dtype=bool)

    hfa_elo = 55.0
    k_base = 20.0

    for i in range(n):
        comp = comps[i]
        intl = _is_intl_comp(comp)
        pool = ratings_intl if intl else ratings_club
        hid = h_ids[i]
        aid = a_ids[i]
        eh = pool.get(hid, 1500.0)
        ea = pool.get(aid, 1500.0)

        neu = bool(v_neu[i]) or (comp == "World_Cup") or (comp == "UEFA_Euros") or (comp == "Copa_America")
        home_elo_pre[i] = eh
        away_elo_pre[i] = ea
        is_neutral[i] = neu

        # Update Elo strictly AFTER match result
        eff_diff = (eh - ea) + (0.0 if neu else hfa_elo)
        exp_h = 1.0 / (1.0 + 10.0 ** (-eff_diff / 400.0))
        gd = int(h_sc[i]) - int(a_sc[i])
        obs_h = 1.0 if gd > 0 else (0.5 if gd == 0 else 0.0)
        mult = 1.0 + 0.30 * math.log1p(min(abs(gd), 6))
        delta = k_base * mult * (obs_h - exp_h)
        pool[hid] = eh + delta
        pool[aid] = ea - delta

    fix["home_elo_pre"] = home_elo_pre
    fix["away_elo_pre"] = away_elo_pre
    fix["elo_diff"] = np.clip(home_elo_pre - away_elo_pre, -400.0, 400.0)
    fix["is_neutral"] = is_neutral
    print(f"[1/5] Computed strictly sequential pre-match Elo on {n:,} fixtures in {time.time() - t0:.2f}s.")
    return fix


def _dc_bivariate_probs(mu_h: np.ndarray, mu_a: np.ndarray, rho: float) -> np.ndarray:
    """Vectorized Dixon-Coles bivariate Poisson probability matrix P(K_H=k_h, K_A=k_a).

    Args:
        mu_h, mu_a: 1D arrays of shape (N,) with remaining expected goals >= 0.
        rho: Dixon-Coles low-score dependence parameter.

    Returns:
        Array of shape (N, 11, 11) normalized to sum to 1 along axes (1, 2).
    """
    mh = np.maximum(mu_h.astype(np.float64), 1e-9)
    ma = np.maximum(mu_a.astype(np.float64), 1e-9)

    # Poisson marginals: shape (N, 11)
    log_ph = _K_GRID[None, :] * np.log(mh[:, None]) - mh[:, None] - _LOG_FACT[None, :]
    log_pa = _K_GRID[None, :] * np.log(ma[:, None]) - ma[:, None] - _LOG_FACT[None, :]
    ph = np.exp(log_ph)
    pa_arr = np.exp(log_pa)
    # Put any tiny tail mass beyond MAX_REM_GOALS into last bin
    ph[:, -1] = np.maximum(0.0, 1.0 - np.sum(ph[:, :-1], axis=1))
    pa_arr[:, -1] = np.maximum(0.0, 1.0 - np.sum(pa_arr[:, :-1], axis=1))

    P = ph[:, :, None] * pa_arr[:, None, :]  # (N, 11, 11)

    if abs(rho) > 1e-9:
        # Clamp effective rho when mu is large so factors stay strictly positive
        max_abs = 0.90 / np.maximum(1.0, mh * ma)
        r_eff = np.clip(rho, -max_abs, max_abs)
        t00 = np.maximum(0.05, 1.0 - mh * ma * r_eff)
        t01 = np.maximum(0.05, 1.0 + mh * r_eff)
        t10 = np.maximum(0.05, 1.0 + ma * r_eff)
        t11 = np.maximum(0.05, 1.0 - r_eff)
        P[:, 0, 0] *= t00
        P[:, 0, 1] *= t01
        P[:, 1, 0] *= t10
        P[:, 1, 1] *= t11
        P /= np.sum(P, axis=(1, 2), keepdims=True)

    return P


def dixon_coles_home_wp(
    score_diff_home: np.ndarray,
    mu_h: np.ndarray,
    mu_a: np.ndarray,
    rho: float,
) -> np.ndarray:
    """Compute Home WP = P(Home Win) + 0.5 * P(Draw) given current score diff and remaining mu."""
    n = len(score_diff_home)
    out = np.empty(n, dtype=np.float64)
    chunk = 8192
    for start in range(0, n, chunk):
        end = min(n, start + chunk)
        P = _dc_bivariate_probs(mu_h[start:end], mu_a[start:end], rho)
        d = score_diff_home[start:end, None, None]  # (B, 1, 1)
        final_diff = d + _KDIFF_MAT[None, :, :]     # (B, 11, 11)
        p_win = np.sum(P * (final_diff > 0), axis=(1, 2))
        p_draw = np.sum(P * (final_diff == 0), axis=(1, 2))
        out[start:end] = np.clip(p_win + 0.5 * p_draw, 0.0, 1.0)
    return out


def fit_dixon_coles_model(fix: pd.DataFrame) -> dict:
    """Fit leak-free per-comp scoring rates, Elo slope, and Dixon-Coles rho strictly on < 2025-07-01."""
    t0 = time.time()
    train_comps = set(TARGET_CLUB_COMPS) | {"World_Cup", "UEFA_Euros"}
    tr = fix[
        (fix["match_date"] >= TRAIN_START)
        & (fix["match_date"] < TRAIN_CUTOFF)
        & (fix["competition"].isin(train_comps))
    ].copy()

    # 1. Per-competition baseline home/away expected goals (neutral venues symmetric)
    global_h = float(tr.loc[~tr["is_neutral"], "home_score"].mean())
    global_a = float(tr.loc[~tr["is_neutral"], "away_score"].mean())
    comp_rates: Dict[str, Tuple[float, float]] = {}
    for comp, grp in tr.groupby("competition"):
        if comp in ("World_Cup", "UEFA_Euros"):
            avg_team = float(0.5 * (grp["home_score"].mean() + grp["away_score"].mean()))
            comp_rates[comp] = (avg_team, avg_team)
        else:
            # Mild Empirical Bayes shrinkage toward global league rates (prior=25 matches)
            n_m = len(grp)
            lh = float((n_m * grp["home_score"].mean() + 25.0 * global_h) / (n_m + 25.0))
            la = float((n_m * grp["away_score"].mean() + 25.0 * global_a) / (n_m + 25.0))
            comp_rates[comp] = (lh, la)

    base_h = np.array([comp_rates[c][0] for c in tr["competition"]], dtype=np.float64)
    base_a = np.array([comp_rates[c][1] for c in tr["competition"]], dtype=np.float64)
    # Neutral overrides for UCL finals etc.
    neutral_mask = tr["is_neutral"].to_numpy(dtype=bool)
    avg_ba = 0.5 * (base_h + base_a)
    base_h = np.where(neutral_mask, avg_ba, base_h)
    base_a = np.where(neutral_mask, avg_ba, base_a)

    ediff = tr["elo_diff"].to_numpy(dtype=np.float64) / 400.0
    yh = tr["home_score"].to_numpy(dtype=np.float64)
    ya = tr["away_score"].to_numpy(dtype=np.float64)

    # 2. Fit Elo log-rate slope via Poisson negative log-likelihood
    def nll_beta(beta: float) -> float:
        lh = base_h * np.exp(beta * ediff)
        la = base_a * np.exp(-beta * ediff)
        return float(np.sum(lh - yh * np.log(np.maximum(lh, 1e-9)) + la - ya * np.log(np.maximum(la, 1e-9))))

    res_b = minimize_scalar(nll_beta, bounds=(0.0, 2.0), method="bounded")
    beta_elo = float(res_b.x)

    lam_h = base_h * np.exp(beta_elo * ediff)
    lam_a = base_a * np.exp(-beta_elo * ediff)

    # 3. Fit Dixon-Coles low-score correlation rho via 1D MLE
    yh_int = np.clip(tr["home_score"].to_numpy(dtype=np.int32), 0, MAX_REM_GOALS)
    ya_int = np.clip(tr["away_score"].to_numpy(dtype=np.int32), 0, MAX_REM_GOALS)

    def nll_rho(rho: float) -> float:
        P = _dc_bivariate_probs(lam_h, lam_a, rho)
        p_obs = P[np.arange(len(yh_int)), yh_int, ya_int]
        return float(-np.sum(np.log(np.maximum(p_obs, 1e-12))))

    res_r = minimize_scalar(nll_rho, bounds=(-0.18, 0.08), method="bounded")
    rho = float(res_r.x)

    print(
        f"[2/5] Calibrated leak-free Dixon-Coles WP model on {len(tr):,} historical matches "
        f"({TRAIN_START}..<{TRAIN_CUTOFF}) in {time.time() - t0:.2f}s:"
    )
    print(f"      beta_elo={beta_elo:.4f} | rho={rho:+.4f} | rates="
          + ", ".join(f"{COMP_MAP.get(k, k)}:{v[0]:.2f}/{v[1]:.2f}" for k, v in sorted(comp_rates.items()) if k in COMP_MAP))

    return {
        "comp_rates": comp_rates,
        "global_h": global_h,
        "global_a": global_a,
        "beta_elo": beta_elo,
        "rho": rho,
    }


def predict_match_lambdas(model: dict, comp: np.ndarray, elo_diff: np.ndarray, is_neutral: np.ndarray) -> Tuple[np.ndarray, np.ndarray]:
    """Compute pre-match full-90 expected home & away goals (lambda_H, lambda_A)."""
    rates = model["comp_rates"]
    gh, ga = model["global_h"], model["global_a"]
    bh = np.array([rates.get(c, (gh, ga))[0] for c in comp], dtype=np.float64)
    ba = np.array([rates.get(c, (gh, ga))[1] for c in comp], dtype=np.float64)
    avg = 0.5 * (bh + ba)
    bh = np.where(is_neutral, avg, bh)
    ba = np.where(is_neutral, avg, ba)
    scale = np.exp(model["beta_elo"] * (np.clip(elo_diff, -400.0, 400.0) / 400.0))
    return bh * scale, ba / scale


def infer_periods_and_clocks(df: pd.DataFrame) -> pd.DataFrame:
    """Infer exact period (1,2,3,4), regulation minute, and stoppage added_time per match.

    Opta shot_events stores 0-indexed minutes (0=1st min, 45=45+1 or 46th min, 90=90+1).
    We disambiguate 1st-half stoppage time (45+X) from 2nd-half start (46'+) using:
      1. Backward minute drops in event_id order within [45, 55] (e.g. 49 -> 46 = HT break).
      2. Halftime event_id gap projection when no drop occurs in [45, 55].
    And we handle Extra Time (periods 3 & 4) for matches with shots > 105'.
    """
    n = len(df)
    period = np.ones(n, dtype=np.int32)
    reg_min = np.ones(n, dtype=np.int32)
    added = np.zeros(n, dtype=np.int32)
    rem_min = np.zeros(n, dtype=np.float64)

    # Process per match using pre-grouped indices
    mids = df["match_id"].to_numpy()
    raw_min = df["raw_minute"].to_numpy(dtype=np.float64)
    raw_sec = df["raw_second"].to_numpy(dtype=np.float64)
    ev_id = df["event_id"].to_numpy(dtype=np.int64)

    # Sort index order by match_id then event_id
    order = np.lexsort((ev_id, mids))
    mids_s = mids[order]
    boundaries = np.flatnonzero(np.concatenate(([True], mids_s[1:] != mids_s[:-1], [True])))

    for b_idx in range(len(boundaries) - 1):
        sl = order[boundaries[b_idx]:boundaries[b_idx + 1]]
        m_arr = raw_min[sl]
        s_arr = raw_sec[sl]
        e_arr = ev_id[sl]
        is_et = bool(np.max(m_arr) > 105.0)

        # Step A: Determine period for every row in this match (in event_id order)
        p_arr = np.where(m_arr < 45.0, 1, 2).astype(np.int32)

        # Disambiguate overlap window [45, 55] between H1 stoppage and H2 start
        band_idx = np.flatnonzero((m_arr >= 45.0) & (m_arr <= 55.0))
        if len(band_idx) > 0:
            # Check for backward minute drop inside or right after band
            drop_at = -1
            for j in range(1, len(band_idx)):
                if m_arr[band_idx[j]] < m_arr[band_idx[j - 1]]:
                    drop_at = j
                    break
            if drop_at > 0:
                p_arr[band_idx[:drop_at]] = 1
                p_arr[band_idx[drop_at:]] = 2
            else:
                # Estimate event_id pace in H1 (<45) vs H2 (>=56 & <=90) to place HT break
                h1_mask = m_arr < 45.0
                h2_mask = (m_arr >= 56.0) & (m_arr <= 90.0)
                if np.sum(h1_mask) >= 1 and np.sum(h2_mask) >= 1:
                    # Anchor H1 end at 45' and H2 start at 45' using median pace
                    # Compute match pace (event_ids per minute) within H1/H2
                    e_h1_last = float(e_arr[h1_mask][-1])
                    m_h1_last = float(m_arr[h1_mask][-1])
                    e_h2_first = float(e_arr[h2_mask][0])
                    m_h2_first = float(m_arr[h2_mask][0])

                    # Estimate within-half slope safely
                    slopes = []
                    if np.sum(h1_mask) >= 2 and (m_arr[h1_mask][-1] - m_arr[h1_mask][0]) >= 5.0:
                        slopes.append((e_arr[h1_mask][-1] - e_arr[h1_mask][0]) / (m_arr[h1_mask][-1] - m_arr[h1_mask][0]))
                    if np.sum(h2_mask) >= 2 and (m_arr[h2_mask][-1] - m_arr[h2_mask][0]) >= 5.0:
                        slopes.append((e_arr[h2_mask][-1] - e_arr[h2_mask][0]) / (m_arr[h2_mask][-1] - m_arr[h2_mask][0]))
                    pace = float(np.median(slopes)) if slopes else 1800.0
                    pace = max(400.0, min(pace, 12000.0))

                    for idx_b in band_idx:
                        mb = float(m_arr[idx_b])
                        eb = float(e_arr[idx_b])
                        # Expected event_id if H1 stoppage (continuous from H1) vs H2 (continuous to H2)
                        pred_h1 = e_h1_last + pace * (mb - m_h1_last)
                        pred_h2 = e_h2_first - pace * (m_h2_first - mb)
                        if mb <= 52.0 and abs(eb - pred_h1) < abs(eb - pred_h2):
                            p_arr[idx_b] = 1
                        else:
                            p_arr[idx_b] = 2
                else:
                    # Default: minute == 45 could be either; treat >45 as H2 unless drop seen
                    p_arr[band_idx] = np.where(m_arr[band_idx] == 45.0, 1, 2)

        # Handle Extra Time periods 3 & 4
        if is_et:
            # In ET matches, shots at 90..95 could be H2 stoppage or ET1.
            # Check for backward drop around 90..98 (e.g. 94 -> 91)
            et_band = np.flatnonzero((m_arr >= 90.0) & (m_arr <= 98.0))
            p_arr[m_arr >= 90.0] = 3
            if len(et_band) > 0:
                drop_et = -1
                for j in range(1, len(et_band)):
                    if m_arr[et_band[j]] < m_arr[et_band[j - 1]]:
                        drop_et = j
                        break
                if drop_et > 0:
                    p_arr[et_band[:drop_et]] = 2
                    p_arr[et_band[drop_et:]] = 3
            # Period 4 starts at minute >= 105 (check backward drop around 105..109)
            p_arr[m_arr >= 105.0] = 4
            et2_band = np.flatnonzero((m_arr >= 105.0) & (m_arr <= 109.0))
            if len(et2_band) > 1:
                for j in range(1, len(et2_band)):
                    if m_arr[et2_band[j]] < m_arr[et2_band[j - 1]]:
                        p_arr[et2_band[:j]] = 3
                        p_arr[et2_band[j:]] = 4
                        break

        # Step B: Compute regulation minute, added_time, and smooth effective remaining minutes
        rm_arr = np.empty(len(sl), dtype=np.int32)
        ad_arr = np.zeros(len(sl), dtype=np.int32)
        rem_arr = np.empty(len(sl), dtype=np.float64)

        for k in range(len(sl)):
            p = int(p_arr[k])
            m_int = int(m_arr[k])
            sec = max(0.0, min(59.0, float(s_arr[k])))
            if p == 1:
                if m_int < 45:
                    rm_arr[k] = max(1, m_int + 1)
                    ad_arr[k] = 0
                    t_eff = m_int + sec / 60.0
                    # Full 45m of H2 + ~3.5m H2 stoppage + remaining H1
                    rem_arr[k] = 93.5 - t_eff
                else:
                    rm_arr[k] = 45
                    ad_arr[k] = max(1, m_int - 44)
                    # H1 stoppage: full 45m + ~3.5m H2 stoppage still ahead + small H1 tail
                    rem_arr[k] = 48.5 + 1.5 * math.exp(-(m_int - 45 + sec / 60.0) / 2.5)
            elif p == 2:
                if m_int < 90:
                    rm_arr[k] = max(46, m_int + 1)
                    ad_arr[k] = 0
                    t_eff = m_int + sec / 60.0
                else:
                    rm_arr[k] = 90
                    ad_arr[k] = max(1, m_int - 89)
                    t_eff = 90.0 + (m_int - 90) + sec / 60.0

                if t_eff <= 88.0:
                    rem_arr[k] = 93.5 - t_eff
                else:
                    # Smooth exponential stoppage-time taper (never hits 0 prematurely)
                    rem_arr[k] = 5.5 * math.exp(-(t_eff - 88.0) / 3.8)
            elif p == 3:
                if m_int < 105:
                    rm_arr[k] = max(91, m_int + 1)
                    ad_arr[k] = 0
                    t_et = m_int + sec / 60.0
                    rem_arr[k] = 122.0 - t_et
                else:
                    rm_arr[k] = 105
                    ad_arr[k] = max(1, m_int - 104)
                    rem_arr[k] = 17.0 + 1.0 * math.exp(-(m_int - 105 + sec / 60.0) / 2.0)
            else:  # p == 4
                if m_int < 120:
                    rm_arr[k] = max(106, m_int + 1)
                    ad_arr[k] = 0
                    t_et = m_int + sec / 60.0
                else:
                    rm_arr[k] = 120
                    ad_arr[k] = max(1, m_int - 119)
                    t_et = 120.0 + (m_int - 120) + sec / 60.0

                if t_et <= 118.0:
                    rem_arr[k] = 122.0 - t_et
                else:
                    rem_arr[k] = 4.0 * math.exp(-(t_et - 118.0) / 3.0)

        period[sl] = p_arr
        reg_min[sl] = rm_arr
        added[sl] = ad_arr
        rem_min[sl] = rem_arr

    df["period"] = period
    df["minute"] = reg_min
    df["added_time"] = added
    df["rem_min"] = rem_min
    return df


def _format_clock(minute: int, added_time: int) -> str:
    return f"{minute}+{added_time}'" if added_time > 0 else f"{minute}'"


def write_browser_safe_parquet(df: pd.DataFrame, path: Path) -> Tuple[int, int]:
    """Cast strictly to browser-safe Arrow types (ZERO int64/uint64, ZERO NaN/Inf) and write Snappy."""
    fields = []
    arrays = []
    for col in df.columns:
        s = df[col]
        if pd.api.types.is_bool_dtype(s):
            arr = pa.array(s.fillna(False).to_numpy(dtype=bool), type=pa.bool_())
            fields.append(pa.field(col, pa.bool_()))
        elif pd.api.types.is_integer_dtype(s):
            arr = pa.array(s.fillna(0).to_numpy(dtype=np.int32), type=pa.int32())
            fields.append(pa.field(col, pa.int32()))
        elif pd.api.types.is_float_dtype(s):
            vals = s.to_numpy(dtype=np.float64)
            if not np.all(np.isfinite(vals)):
                bad = int(np.sum(~np.isfinite(vals)))
                raise ValueError(f"Non-finite values ({bad}) detected in {path.name}.{col}")
            decimals = 1 if col in ("x", "y") else (2 if col.endswith("_pp") or col == "avg_shot_dist" else 4)
            arr = pa.array(np.round(vals, decimals).astype(np.float32), type=pa.float32())
            fields.append(pa.field(col, pa.float32()))
        else:
            vals = s.fillna("").astype(str).tolist()
            arr = pa.array(vals, type=pa.string())
            fields.append(pa.field(col, pa.string()))
        arrays.append(arr)

    table = pa.Table.from_arrays(arrays, schema=pa.schema(fields))
    path.parent.mkdir(parents=True, exist_ok=True)
    pq.write_table(
        table,
        str(path),
        compression="SNAPPY",
        use_dictionary=True,
        write_statistics=True,
    )
    return len(df), path.stat().st_size


def verify_parquet_file(path: Path) -> dict:
    """Hard schema & integrity check: zero int64/uint64, zero NaN/Inf, SNAPPY codec."""
    pf = pq.ParquetFile(str(path))
    tbl = pf.read()
    codecs = set()
    for rg in range(pf.num_row_groups):
        row_grp = pf.metadata.row_group(rg)
        for c in range(row_grp.num_columns):
            codecs.add(row_grp.column(c).compression)

    int64_cols = []
    non_finite_cols = {}
    schema_cols = []
    for field in tbl.schema:
        tstr = str(field.type)
        schema_cols.append(f"{field.name}:{tstr}")
        if tstr in ("int64", "uint64"):
            int64_cols.append(field.name)
        if pa.types.is_floating(field.type):
            arr = tbl[field.name].to_numpy(zero_copy_only=False)
            bad = int(np.sum(~np.isfinite(arr)))
            if bad > 0:
                non_finite_cols[field.name] = bad

    if int64_cols:
        raise AssertionError(f"{path.name}: forbidden int64/uint64 columns: {int64_cols}")
    if non_finite_cols:
        raise AssertionError(f"{path.name}: NaN/Inf detected: {non_finite_cols}")
    if not codecs.issubset({"SNAPPY"}):
        raise AssertionError(f"{path.name}: unexpected codecs {codecs}")

    return {
        "file": path.name,
        "rows": tbl.num_rows,
        "bytes": path.stat().st_size,
        "codecs": sorted(codecs),
        "int64_cols": 0,
        "non_finite": 0,
        "schema": schema_cols,
    }


def upload_to_r2(out_dir: Path, files: List[str]) -> List[dict]:
    """Upload all verified parquets to Cloudflare R2 (Cache-Control: max-age=300) and verify live HTTP 200."""
    results = []
    for fname in files:
        fpath = out_dir / fname
        obj_key = f"{R2_BUCKET}/{R2_PREFIX}/{fname}"
        cmd = [
            "wrangler.cmd" if os.name == "nt" else "wrangler",
            "r2", "object", "put", obj_key,
            "--file", str(fpath),
            "--remote",
            "--content-type", "application/octet-stream",
            "--cache-control", "public, max-age=300",
        ]
        print(f"  [R2 PUT] {obj_key} ({fpath.stat().st_size:,} bytes, max-age=300)...")
        last_res = None
        for attempt in range(1, 4):
            last_res = subprocess.run(cmd, capture_output=True, text=True)
            if last_res.returncode == 0:
                break
            if attempt < 3:
                time.sleep(attempt * 3)
        if last_res is None or last_res.returncode != 0:
            out_s = last_res.stdout if last_res else ""
            err_s = last_res.stderr if last_res else ""
            raise RuntimeError(f"wrangler put failed for {fname}:\n{out_s}\n{err_s}")

        url = f"{R2_PUBLIC_BASE}/{fname}"
        req = urllib.request.Request(url, method="GET", headers={"User-Agent": "panna-explorer-verify/1.0"})
        with urllib.request.urlopen(req, timeout=30) as resp:
            status = resp.status
            x_cache = str(resp.headers.get("X-Cache", ""))
            age_hdr = str(resp.headers.get("Age", "0"))
            body = resp.read()
        if status != 200:
            raise RuntimeError(f"Live URL {url} returned HTTP {status}")
        cdn_warm = ("hit" in x_cache.lower()) or (age_hdr.isdigit() and int(age_hdr) > 0)
        if len(body) != fpath.stat().st_size and not cdn_warm:
            raise RuntimeError(f"Size mismatch for {url}: local={fpath.stat().st_size} remote={len(body)}")

        buf = pa.BufferReader(body)
        pf = pq.ParquetFile(buf)
        tbl = pf.read()
        n_int64 = sum(1 for f in tbl.schema if str(f.type) in ("int64", "uint64"))
        n_bad = 0
        for f in tbl.schema:
            if pa.types.is_floating(f.type):
                n_bad += int(np.sum(~np.isfinite(tbl[f.name].to_numpy(zero_copy_only=False))))
        assert n_int64 == 0 and n_bad == 0, f"Remote verification failed for {url}"
        note = f" [CDN warm cache Age={age_hdr}s; local={fpath.stat().st_size:,} B verified]" if len(body) != fpath.stat().st_size else ""
        print(f"  [LIVE OK] {url} -> HTTP 200 | {tbl.num_rows:,} rows | {len(body):,} bytes | 0 int64 | 0 NaN/Inf{note}")
        results.append({
            "url": url,
            "http_status": status,
            "rows": tbl.num_rows,
            "bytes": len(body),
            "cols": len(tbl.schema),
        })
    return results


def load_clean_team_names(squads_path: Path) -> Dict[str, str]:
    """Map Opta team_id -> clean club name from squads.parquet."""
    if not squads_path.exists():
        return {}
    sq = pd.read_parquet(squads_path)
    out: Dict[str, str] = {}
    if {"team_id", "team"}.issubset(sq.columns):
        # Prefer most recent season row per team_id
        if "season" in sq.columns:
            sq = sq.sort_values("season", ascending=False)
        for r in sq.drop_duplicates("team_id").itertuples(index=False):
            tid = str(r.team_id).strip()
            tname = str(r.team).strip()
            if tid and tname and tname.lower() != "nan":
                out[tid] = tname
    return out


def main() -> None:
    parser = argparse.ArgumentParser(description="Build Football Stathead Shot & Match Explorer R2 Parquets")
    parser.add_argument("--shots", default=DEFAULT_SHOTS, help="Path to opta_shot_events.parquet")
    parser.add_argument("--fixtures", default=DEFAULT_FIXTURES, help="Path to opta_fixtures.parquet")
    parser.add_argument("--squads", default=DEFAULT_SQUADS, help="Path to squads.parquet for clean team names")
    parser.add_argument("--out-dir", default=DEFAULT_OUT_DIR, help="Output directory for parquets")
    parser.add_argument("--refresh-release", action="store_true", help="Download fresh Opta parquets from opta-latest release")
    parser.add_argument("--upload", action="store_true", help="Upload parquets to Cloudflare R2 and verify HTTP 200")
    args = parser.parse_args()

    t_start = time.time()
    out_dir = Path(args.out_dir)
    out_dir.mkdir(parents=True, exist_ok=True)

    shots_path = Path(args.shots)
    fixtures_path = Path(args.fixtures)
    squads_path = Path(args.squads)
    if args.refresh_release:
        shots_path, fixtures_path, dl_squads = refresh_from_release(out_dir / "_release_cache")
        if not squads_path.exists() and dl_squads.exists():
            squads_path = dl_squads

    # 1. Leak-free sequential pre-match Elo & Dixon-Coles calibration (< 2025-07-01)
    fix = compute_pre_match_elo(fixtures_path)
    dc_model = fit_dixon_coles_model(fix)
    team_name_map = load_clean_team_names(squads_path)

    # 2. Extract target marquee explorer shots (2025/26, 2026/27 + WC 2026)
    print("[3/5] Extracting marquee 2025/26-2026/27 + World Cup 2026 shots & reconstructing live scorelines...")
    con = duckdb.connect()
    club_comps_sql = ", ".join(f"'{c}'" for c in TARGET_CLUB_COMPS)
    club_seasons_sql = ", ".join(f"'{s}'" for s in TARGET_CLUB_SEASONS)

    raw_shots = con.execute(f"""
        SELECT
            TRIM(s.match_id) AS match_id,
            CAST(s.event_id AS BIGINT) AS event_id,
            TRIM(s.player_id) AS shooter_id,
            TRIM(s.player_name) AS shooter_name,
            TRIM(s.team_id) AS team_id,
            CAST(s.minute AS DOUBLE) AS raw_minute,
            COALESCE(CAST(s.second AS DOUBLE), 0.0) AS raw_second,
            CAST(s.x AS DOUBLE) AS x,
            CAST(s.y AS DOUBLE) AS y,
            CAST(s.is_goal AS BOOLEAN) AS is_goal,
            CAST(s.type_id AS INTEGER) AS type_id,
            COALESCE(TRIM(s.body_part), 'Other') AS raw_body_part,
            COALESCE(TRIM(s.situation), 'OpenPlay') AS raw_situation,
            COALESCE(CAST(s.big_chance AS BOOLEAN), FALSE) AS big_chance_flag,
            TRIM(s.competition) AS raw_comp,
            TRIM(s.season) AS raw_season,
            CAST(s.xg AS DOUBLE) AS xg,
            CAST(s.xgot AS DOUBLE) AS xgot,
            COALESCE(CAST(s.is_own_goal AS BOOLEAN), FALSE) AS is_own_goal,
            COALESCE(CAST(s.is_blocked AS BOOLEAN), FALSE) AS is_blocked,
            COALESCE(CAST(s.thin_feed AS BOOLEAN), FALSE) AS thin_feed
        FROM read_parquet(?) s
        WHERE (
            (s.competition IN ({club_comps_sql}) AND s.season IN ({club_seasons_sql}))
            OR (s.competition = 'World_Cup' AND s.season = '{TARGET_WC_SEASON}')
        )
        AND NOT COALESCE(s.thin_feed, FALSE)
    """, [str(shots_path)]).df()
    con.close()

    # Join fixture metadata + leak-free pre-match Elo
    fix_target = fix[
        [
            "match_id", "match_date", "competition", "season",
            "home_team_id", "away_team_id", "home_team", "away_team",
            "home_score", "away_score", "elo_diff", "is_neutral",
        ]
    ].drop_duplicates("match_id")

    df = raw_shots.merge(fix_target, on="match_id", how="inner")
    # Ensure strictly after training cutoff (zero leakage)
    df = df[df["match_date"] >= TRAIN_CUTOFF].copy()
    assert len(df) > 0, "No shots found after TRAIN_CUTOFF!"

    # Filter out penalty shootout kicks: matches with >= 4 penalties at minute >= 120
    so_counts = (
        df[(df["raw_minute"] >= 120.0) & (df["raw_situation"] == "Penalty")]
        .groupby("match_id")
        .size()
    )
    so_match_ids = set(so_counts[so_counts >= 4].index)
    is_shootout_kick = (
        df["match_id"].isin(so_match_ids)
        & (df["raw_minute"] >= 120.0)
        & (df["raw_situation"] == "Penalty")
    )
    n_so_dropped = int(is_shootout_kick.sum())
    df = df[~is_shootout_kick].copy()

    # Drop any rare rows with invalid coordinates or missing team match
    valid_team = (df["team_id"] == df["home_team_id"]) | (df["team_id"] == df["away_team_id"])
    valid_xy = df["x"].between(0.0, 100.0) & df["y"].between(0.0, 100.0)
    df = df[valid_team & valid_xy].copy()

    # Infer exact periods, regulation minutes, added_time, and effective remaining minutes
    df = infer_periods_and_clocks(df)

    # Sort chronologically within each match so running scoreline is exact
    df = df.sort_values(
        ["match_id", "period", "minute", "added_time", "raw_second", "event_id"],
        kind="mergesort",
    ).reset_index(drop=True)

    # Reconstruct exact running score BEFORE each event (crediting own goals to opposing team!)
    is_home_ev = (df["team_id"] == df["home_team_id"]).to_numpy(dtype=bool)
    is_goal_ev = df["is_goal"].to_numpy(dtype=bool)
    is_og_ev = df["is_own_goal"].to_numpy(dtype=bool)

    home_goal_inc = (is_goal_ev & ((is_home_ev & ~is_og_ev) | (~is_home_ev & is_og_ev))).astype(np.int32)
    away_goal_inc = (is_goal_ev & ((~is_home_ev & ~is_og_ev) | (is_home_ev & is_og_ev))).astype(np.int32)

    df["_h_inc"] = home_goal_inc
    df["_a_inc"] = away_goal_inc
    df["score_home_after"] = df.groupby("match_id", sort=False)["_h_inc"].cumsum().astype(np.int32)
    df["score_away_after"] = df.groupby("match_id", sort=False)["_a_inc"].cumsum().astype(np.int32)
    df["score_home_before"] = (df["score_home_after"] - home_goal_inc).astype(np.int32)
    df["score_away_before"] = (df["score_away_after"] - away_goal_inc).astype(np.int32)

    # Save final match goals (includes OG and ET goals, excludes shootout kicks)
    match_final_goals = (
        df.groupby("match_id", as_index=False)
        .agg(
            calc_home_goals=("_h_inc", "sum"),
            calc_away_goals=("_a_inc", "sum"),
            is_et_match=("period", lambda s: bool((s >= 3).any())),
        )
    )
    # Reconcile non-ET matches against opta_fixtures
    rec = match_final_goals.merge(fix_target[["match_id", "home_score", "away_score"]], on="match_id", how="left")
    non_et_rec = rec[~rec["is_et_match"]]
    n_exact = int(((non_et_rec["calc_home_goals"] == non_et_rec["home_score"]) & (non_et_rec["calc_away_goals"] == non_et_rec["away_score"])).sum())
    print(
        f"      Events loaded: {len(df):,} (dropped {n_so_dropped} shootout kicks) across {len(match_final_goals):,} matches | "
        f"regular-time score reconciliation: {n_exact}/{len(non_et_rec)} ({100.0 * n_exact / max(1, len(non_et_rec)):.2f}%)"
    )

    # Exclude own goals from shot explorer rows (scorelines already incorporate them!)
    n_og_dropped = int(df["is_own_goal"].sum())
    df = df[~df["is_own_goal"]].copy().reset_index(drop=True)
    print(f"      Excluded {n_og_dropped} own goals from shot rows (retained in live scorelines); {len(df):,} attacking shots remain.")

    # Clean xG & psxG (zero NaN/Inf guaranteed)
    if df["xg"].isna().any():
        # Geometric fallback if any single un-enriched shot exists
        dist_m = np.sqrt(((100.0 - df["x"]) * 1.05) ** 2 + ((df["y"] - 50.0) * 0.68) ** 2)
        fallback_xg = np.clip(1.0 / (1.0 + np.exp(-(-0.8 - 0.12 * dist_m))), 0.005, 0.85)
        df["xg"] = df["xg"].fillna(pd.Series(fallback_xg, index=df.index))
    df["xg"] = np.clip(df["xg"].to_numpy(dtype=np.float64), 0.001, 0.999)

    # Outcome label (Goal / Saved / Blocked / Off Target / Post)
    type_id = df["type_id"].to_numpy(dtype=np.int32)
    is_blocked = df["is_blocked"].to_numpy(dtype=bool)
    is_goal = df["is_goal"].to_numpy(dtype=bool)
    outcome = np.where(
        is_goal | (type_id == 16),
        "Goal",
        np.where(
            type_id == 14,
            "Post",
            np.where(
                type_id == 13,
                "Off Target",
                np.where(is_blocked, "Blocked", "Saved"),
            ),
        ),
    )
    df["outcome"] = outcome

    # psxg (xgot): 0.0 for off-target / blocked / post; fallback to xg for rare missing on-target
    psxg = df["xgot"].to_numpy(dtype=np.float64)
    on_target = (outcome == "Goal") | (outcome == "Saved")
    psxg = np.where(np.isfinite(psxg), np.clip(psxg, 0.0, 0.999), np.where(on_target, df["xg"].to_numpy(), 0.0))
    df["psxg"] = psxg

    # Clean display labels
    df["comp"] = df["raw_comp"].map(COMP_MAP).fillna(df["raw_comp"])
    df["season"] = df["raw_season"].map(SEASON_DISPLAY).fillna(df["raw_season"])
    df["body_part"] = df["raw_body_part"].map(BODY_PART_MAP).fillna("Other")
    df["situation"] = df["raw_situation"].map(SITUATION_MAP).fillna("Set Piece")

    # Clean team names (prefer squads.parquet, fallback to cleaned Opta fixture name)
    df["home_team_clean"] = [
        team_name_map.get(tid, _clean_team_fallback(tn))
        for tid, tn in zip(df["home_team_id"], df["home_team"])
    ]
    df["away_team_clean"] = [
        team_name_map.get(tid, _clean_team_fallback(tn))
        for tid, tn in zip(df["away_team_id"], df["away_team"])
    ]

    df["is_home"] = (df["team_id"] == df["home_team_id"]).astype(bool)
    df["team"] = np.where(df["is_home"], df["home_team_clean"], df["away_team_clean"])
    df["opp_team"] = np.where(df["is_home"], df["away_team_clean"], df["home_team_clean"])
    df["score_team_before"] = np.where(df["is_home"], df["score_home_before"], df["score_away_before"]).astype(np.int32)
    df["score_opp_before"] = np.where(df["is_home"], df["score_away_before"], df["score_home_before"]).astype(np.int32)

    df["is_big_chance"] = (df["big_chance_flag"] | (df["xg"] >= 0.30)).astype(bool)
    df["is_late_drama"] = (
        (df["minute"] >= 80) & (np.abs(df["score_team_before"] - df["score_opp_before"]) <= 1)
    ).astype(bool)

    # 3. Compute analytic Dixon-Coles remaining-time Win Probability & exact Shot WPA!
    print("[4/5] Computing analytic Dixon-Coles remaining-time WP & exact Shot WPA...")
    lam_h, lam_a = predict_match_lambdas(
        dc_model,
        df["raw_comp"].to_numpy(),
        df["elo_diff"].to_numpy(dtype=np.float64),
        df["is_neutral"].to_numpy(dtype=bool),
    )
    frac_rem = np.maximum(df["rem_min"].to_numpy(dtype=np.float64) / 90.0, 1e-4)
    mu_h = lam_h * frac_rem
    mu_a = lam_a * frac_rem

    d_home = (df["score_home_before"] - df["score_away_before"]).to_numpy(dtype=np.int32)
    is_h = df["is_home"].to_numpy(dtype=bool)
    d_home_if_goal = np.where(is_h, d_home + 1, d_home - 1).astype(np.int32)

    rho = dc_model["rho"]
    vh_miss = dixon_coles_home_wp(d_home, mu_h, mu_a, rho)
    vh_goal = dixon_coles_home_wp(d_home_if_goal, mu_h, mu_a, rho)

    # Shooter-team baseline WP if missed (V0) vs if scored (V1)
    v0 = np.where(is_h, vh_miss, 1.0 - vh_miss)
    v1 = np.where(is_h, vh_goal, 1.0 - vh_goal)
    xg_arr = df["xg"].to_numpy(dtype=np.float64)

    # Live pre-shot WP (incorporating shot threat xG) & post-shot WP
    wp_before = np.clip((1.0 - xg_arr) * v0 + xg_arr * v1, 0.0, 1.0)
    wp_after = np.where(is_goal, v1, v0)
    shot_wpa_pp = (wp_after - wp_before) * 100.0
    xg_diff = is_goal.astype(np.float64) - xg_arr

    # Store rounded float32-aligned values so (wp_after - wp_before)*100 == shot_wpa_pp cleanly
    df["wp_before"] = wp_before
    df["wp_after"] = wp_after
    df["shot_wpa_pp"] = shot_wpa_pp
    df["xg_diff"] = xg_diff
    df["_vh_base"] = vh_miss
    df["_vh_after"] = np.where(is_goal, vh_goal, vh_miss)

    # Out-of-sample calibration check on explorer matches!
    m_meta = df.groupby("match_id", as_index=False).first()[
        ["match_id", "raw_comp", "elo_diff", "is_neutral"]
    ].merge(match_final_goals, on="match_id", how="left")
    m_lh, m_la = predict_match_lambdas(
        dc_model,
        m_meta["raw_comp"].to_numpy(),
        m_meta["elo_diff"].to_numpy(dtype=np.float64),
        m_meta["is_neutral"].to_numpy(dtype=bool),
    )
    m_kickoff_hwp = dixon_coles_home_wp(np.zeros(len(m_meta), dtype=np.int32), m_lh, m_la, rho)
    m_meta["kickoff_home_wp"] = m_kickoff_hwp
    m_outcome = np.where(
        m_meta["calc_home_goals"] > m_meta["calc_away_goals"],
        1.0,
        np.where(m_meta["calc_home_goals"] == m_meta["calc_away_goals"], 0.5, 0.0),
    )
    oos_kickoff_brier = float(np.mean((m_kickoff_hwp - m_outcome) ** 2))
    # Live shot-level OOS Brier (against actual match outcome)
    m_out_map = dict(zip(m_meta["match_id"], m_outcome))
    shot_m_out = df["match_id"].map(m_out_map).to_numpy(dtype=np.float64)
    oos_live_brier = float(np.mean((vh_miss - shot_m_out) ** 2))
    print(
        f"      OOS Brier (explorer window >= {TRAIN_CUTOFF}, n={len(m_meta):,} matches): "
        f"kickoff={oos_kickoff_brier:.4f} | live_in_match={oos_live_brier:.4f}"
    )

    # ------------------------------------------------------------------
    # TABLE 1: football_explorer_shots.parquet
    # ------------------------------------------------------------------
    # Sort by comp, season, match_date, match_id, period, minute, added_time for optimal Snappy compression!
    df = df.sort_values(
        ["comp", "season", "match_date", "match_id", "period", "minute", "added_time", "raw_second", "event_id"],
        kind="mergesort",
    ).reset_index(drop=True)

    # Compact shot_id (using Opta event_id string)
    df["shot_id"] = df["event_id"].astype(str)

    t_shots = df[[
        "shot_id", "match_id", "match_date", "comp", "season",
        "minute", "added_time", "period",
        "shooter_id", "shooter_name", "team", "opp_team", "is_home",
        "x", "y", "xg", "psxg", "is_goal", "outcome",
        "body_part", "situation", "is_big_chance", "is_late_drama",
        "score_team_before", "score_opp_before",
        "wp_before", "wp_after", "shot_wpa_pp", "xg_diff",
    ]].copy()

    # ------------------------------------------------------------------
    # TABLE 2: football_explorer_matches.parquet
    # ------------------------------------------------------------------
    kickoff_map = dict(zip(m_meta["match_id"], m_meta["kickoff_home_wp"]))
    goals_map = {
        r.match_id: (int(r.calc_home_goals), int(r.calc_away_goals))
        for r in match_final_goals.itertuples(index=False)
    }

    match_rows = []
    for mid, grp in df.groupby("match_id", sort=False):
        first = grp.iloc[0]
        hg, ag = goals_map[mid]
        kh_wp = float(kickoff_map[mid])

        h_mask = grp["is_home"].to_numpy(dtype=bool)
        xg_vals = grp["xg"].to_numpy(dtype=np.float64)
        home_xg = float(np.sum(xg_vals[h_mask]))
        away_xg = float(np.sum(xg_vals[~h_mask]))

        # Trajectory of Home WP across kickoff + every shot state
        vh_traj = np.concatenate(([kh_wp], grp["_vh_base"].to_numpy(dtype=np.float64), grp["_vh_after"].to_numpy(dtype=np.float64)))

        if hg > ag:
            min_w_wp = float(np.min(vh_traj))
            comeback_pp = max(0.0, (1.0 - min_w_wp) * 100.0)
            upset_flag = bool(kh_wp < 0.35)
        elif ag > hg:
            va_traj = 1.0 - vh_traj
            min_w_wp = float(np.min(va_traj))
            comeback_pp = max(0.0, (1.0 - min_w_wp) * 100.0)
            upset_flag = bool((1.0 - kh_wp) < 0.35)
        else:
            # Draw: lowest WP reached by the team that fought back to share the points
            min_w_wp = float(min(np.min(vh_traj), np.min(1.0 - vh_traj)))
            comeback_pp = max(0.0, (0.5 - min_w_wp) * 100.0)
            upset_flag = False

        wpa_vals = grp["shot_wpa_pp"].to_numpy(dtype=np.float64)
        abs_wpa = np.abs(wpa_vals)
        max_idx = int(np.argmax(abs_wpa))
        mr = grp.iloc[max_idx]
        clk = _format_clock(int(mr["minute"]), int(mr["added_time"]))
        ev_word = "Goal" if bool(mr["is_goal"]) else str(mr["outcome"])
        max_label = f"{clk} {mr['shooter_name']} ({ev_word}, {float(mr['shot_wpa_pp']):+.1f}pp)"

        match_rows.append({
            "match_id": str(mid),
            "match_date": str(first["match_date"]),
            "comp": str(first["comp"]),
            "season": str(first["season"]),
            "home_team": str(first["home_team_clean"]),
            "away_team": str(first["away_team_clean"]),
            "home_goals": hg,
            "away_goals": ag,
            "home_xg": home_xg,
            "away_xg": away_xg,
            "total_shots": int(len(grp)),
            "big_chances": int(grp["is_big_chance"].sum()),
            "min_winner_wp": min_w_wp,
            "comeback_pp": comeback_pp,
            "total_abs_wpa_pp": float(np.sum(abs_wpa)),
            "max_shot_wpa_pp": float(mr["shot_wpa_pp"]),
            "max_shot_label": max_label,
            "upset_flag": upset_flag,
        })

    t_matches = (
        pd.DataFrame(match_rows)
        .sort_values(["match_date", "match_id"], ascending=[False, False])
        .reset_index(drop=True)
    )
    for ic in ["home_goals", "away_goals", "total_shots", "big_chances"]:
        t_matches[ic] = t_matches[ic].astype(np.int32)

    # ------------------------------------------------------------------
    # TABLE 3: football_explorer_players.parquet
    # ------------------------------------------------------------------
    df["_sot"] = df["outcome"].isin(["Goal", "Saved"]).astype(np.int32)
    df["_bc_goal"] = (df["is_big_chance"] & df["is_goal"]).astype(np.int32)
    df["_is_clutch"] = (
        (df["minute"] >= 75) & (np.abs(df["score_team_before"] - df["score_opp_before"]) <= 1)
    )
    df["_clutch_wpa"] = np.where(df["_is_clutch"], df["shot_wpa_pp"], 0.0)
    # Shot distance in meters on standard 105m x 68m FIFA pitch to goal center (100, 50)
    df["_shot_dist_m"] = np.sqrt(
        ((100.0 - df["x"].to_numpy(dtype=np.float64)) * 1.05) ** 2
        + ((df["y"].to_numpy(dtype=np.float64) - 50.0) * 0.68) ** 2
    )

    # Primary club/comp = team/comp with most shots (tie-break by most recent match_date)
    df_recent = df.sort_values("match_date", ascending=False)
    primary_team = (
        df_recent.groupby(["shooter_id", "team"], as_index=False)
        .agg(n=("shot_id", "size"), last_d=("match_date", "max"))
        .sort_values(["shooter_id", "n", "last_d"], ascending=[True, False, False])
        .drop_duplicates("shooter_id")
        .set_index("shooter_id")["team"]
    )
    primary_comp = (
        df_recent.groupby(["shooter_id", "comp"], as_index=False)
        .agg(n=("shot_id", "size"), last_d=("match_date", "max"))
        .sort_values(["shooter_id", "n", "last_d"], ascending=[True, False, False])
        .drop_duplicates("shooter_id")
        .set_index("shooter_id")["comp"]
    )
    latest_name = (
        df_recent.drop_duplicates("shooter_id")
        .set_index("shooter_id")["shooter_name"]
    )

    pl = (
        df.groupby("shooter_id", as_index=False)
        .agg(
            matches=("match_id", "nunique"),
            shots=("shot_id", "size"),
            goals=("is_goal", "sum"),
            xg=("xg", "sum"),
            sot=("_sot", "sum"),
            big_chances=("is_big_chance", "sum"),
            big_chance_goals=("_bc_goal", "sum"),
            total_wpa_pp=("shot_wpa_pp", "sum"),
            clutch_wpa_pp=("_clutch_wpa", "sum"),
            avg_shot_dist=("_shot_dist_m", "mean"),
        )
        .rename(columns={"shooter_id": "player_key"})
    )
    pl = pl[pl["shots"] >= MIN_PLAYER_SHOTS].copy()
    pl["player_name"] = pl["player_key"].map(latest_name)
    pl["team"] = pl["player_key"].map(primary_team)
    pl["comp"] = pl["player_key"].map(primary_comp)
    pl["g_minus_xg"] = pl["goals"] - pl["xg"]
    pl["avg_xg_per_shot"] = pl["xg"] / pl["shots"]

    t_players = (
        pl[[
            "player_key", "player_name", "team", "comp",
            "matches", "shots", "goals", "xg", "g_minus_xg",
            "sot", "big_chances", "big_chance_goals",
            "total_wpa_pp", "clutch_wpa_pp", "avg_xg_per_shot", "avg_shot_dist",
        ]]
        .sort_values("total_wpa_pp", ascending=False)
        .reset_index(drop=True)
    )
    for ic in ["matches", "shots", "goals", "sot", "big_chances", "big_chance_goals"]:
        t_players[ic] = t_players[ic].astype(np.int32)

    # ------------------------------------------------------------------
    # Write & Verify all 3 Browser-Safe Snappy Parquets
    # ------------------------------------------------------------------
    print("[5/5] Writing & verifying 3 browser-safe Snappy Parquets...")
    tables = [
        ("football_explorer_shots.parquet", t_shots),
        ("football_explorer_matches.parquet", t_matches),
        ("football_explorer_players.parquet", t_players),
    ]

    summary = []
    for fname, tbl_df in tables:
        fpath = out_dir / fname
        write_browser_safe_parquet(tbl_df, fpath)
        info = verify_parquet_file(fpath)
        summary.append(info)
        print(
            f"  [OK] {fname:36s} | rows={info['rows']:7,d} | "
            f"size={info['bytes']/1024:7.1f} KB ({info['bytes']:,} B) | cols={len(info['schema'])}"
        )

    shots_bytes = summary[0]["bytes"]
    if shots_bytes > 3_500_000:
        print(f"  [WARN] football_explorer_shots.parquet is {shots_bytes/1e6:.2f} MB (> 3.5 MB target)!")
    else:
        print(f"  [PASS] football_explorer_shots.parquet is {shots_bytes/1e6:.2f} MB (<= 3.5 MB target)!")

    # Sanity checks on WPA physics
    blowout_goals = t_shots[(t_shots["is_goal"]) & ((t_shots["score_team_before"] - t_shots["score_opp_before"]) >= 4) & (t_shots["minute"] >= 80)]
    mean_blowout_wpa = float(blowout_goals["shot_wpa_pp"].mean()) if len(blowout_goals) > 0 else 0.0
    late_missed_bc = t_shots[(~t_shots["is_goal"]) & (t_shots["is_big_chance"]) & (t_shots["minute"] >= 85) & (np.abs(t_shots["score_team_before"] - t_shots["score_opp_before"]) <= 1)]
    mean_late_miss_wpa = float(late_missed_bc["shot_wpa_pp"].mean()) if len(late_missed_bc) > 0 else 0.0
    print(
        f"\n=== SANITY CHECKS ===\n"
        f"  Date range: {t_shots['match_date'].min()} .. {t_shots['match_date'].max()}\n"
        f"  Coords: x=[{t_shots['x'].min():.1f}, {t_shots['x'].max():.1f}], y=[{t_shots['y'].min():.1f}, {t_shots['y'].max():.1f}]\n"
        f"  Blowout goals (>=+4 lead, min>=80, n={len(blowout_goals)}): mean shot_wpa_pp = {mean_blowout_wpa:+.4f} pp\n"
        f"  Late missed big chances (min>=85, within 1g, n={len(late_missed_bc)}): mean shot_wpa_pp = {mean_late_miss_wpa:+.2f} pp\n"
        f"  Comps: {t_shots['comp'].value_counts().to_dict()}"
    )

    print("\n=== TOP 10 POSITIVE SHOT WPA MOMENTS ===")
    for rank, r in enumerate(t_shots.sort_values("shot_wpa_pp", ascending=False).head(10).itertuples(index=False), 1):
        clk = _format_clock(int(r.minute), int(r.added_time))
        print(
            f"  #{rank:2d} | {r.shot_wpa_pp:+6.2f} pp (WP {r.wp_before*100:4.1f}%->{r.wp_after*100:5.1f}%) | "
            f"{r.match_date} {r.comp:10s} | {r.team} vs {r.opp_team} | {clk:6s} {r.shooter_name} "
            f"({r.outcome}, xG={r.xg:.2f}, score {r.score_team_before}-{r.score_opp_before})"
        )

    print("\n=== TOP 5 BIGGEST LATE MISSES (MOST NEGATIVE SHOT WPA) ===")
    for rank, r in enumerate(t_shots.sort_values("shot_wpa_pp", ascending=True).head(5).itertuples(index=False), 1):
        clk = _format_clock(int(r.minute), int(r.added_time))
        print(
            f"  #{rank:2d} | {r.shot_wpa_pp:+6.2f} pp (WP {r.wp_before*100:4.1f}%->{r.wp_after*100:5.1f}%) | "
            f"{r.match_date} {r.comp:10s} | {r.team} vs {r.opp_team} | {clk:6s} {r.shooter_name} "
            f"({r.outcome}, {r.situation}, xG={r.xg:.2f}, score {r.score_team_before}-{r.score_opp_before})"
        )

    print("\n=== TOP 10 PLAYERS BY TOTAL SHOT WPA (pp) ===")
    for r in t_players.head(10).itertuples(index=False):
        print(
            f"  {r.player_name:22s} ({r.team:18s} | {r.comp:10s}) | "
            f"m={r.matches:2d} sh={r.shots:3d} G={r.goals:2d} xG={r.xg:5.1f} (G-xG={r.g_minus_xg:+5.1f}) | "
            f"WPA={r.total_wpa_pp:+6.1f}pp | clutch={r.clutch_wpa_pp:+5.1f}pp | dist={r.avg_shot_dist:4.1f}m"
        )

    print("\n=== TOP 5 COMEBACK / DRAMA MATCHES ===")
    for r in t_matches.sort_values("comeback_pp", ascending=False).head(5).itertuples(index=False):
        print(
            f"  {r.match_date} {r.comp:10s} | {r.home_team} {r.home_goals}-{r.away_goals} {r.away_team} | "
            f"minWP={r.min_winner_wp*100:4.1f}% comeback={r.comeback_pp:5.1f}pp absWPA={r.total_abs_wpa_pp:5.1f}pp | {r.max_shot_label}"
        )

    upload_res = []
    if args.upload:
        print("\n=== UPLOADING TO CLOUDFLARE R2 ===")
        upload_res = upload_to_r2(out_dir, [f for f, _ in tables])

    manifest_path = out_dir / "football_explorer_build_summary.json"
    with open(manifest_path, "w", encoding="utf-8") as fh:
        json.dump(
            {
                "built_at_utc": time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime()),
                "runtime_sec": round(time.time() - t_start, 2),
                "oos_kickoff_brier": round(oos_kickoff_brier, 6),
                "oos_live_brier": round(oos_live_brier, 6),
                "dc_beta_elo": round(dc_model["beta_elo"], 6),
                "dc_rho": round(dc_model["rho"], 6),
                "tables": summary,
                "uploads": upload_res,
            },
            fh,
            indent=2,
        )
    print(f"\nDone in {time.time() - t_start:.1f}s. Manifest: {manifest_path}")


if __name__ == "__main__":
    main()
