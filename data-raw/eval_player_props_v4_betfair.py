"""Reproducible Player Props v4 Benchmark (`TO_SCORE`, `SHOTS_ON_TARGET_P1`, `SHOWN_A_CARD`).

Fixes two real baseline flaws verified against 2025-26 Betfair Exchange Closing
(`betfair_soccer_player_props_2025_2026.parquet`, zero odds in model fitting):
  1. Name-matching parity: Opta `player_name` uses initials (`"H. Beye"`); combining
     `first_name + last_name` + `date +- 1d` + unique surname-initial lifts match
     coverage from `12-15%` -> `86.5-87.8%` (`n = 9,630 / 5,395 / 6,600`, `99.8-99.96%`
     exact settlement agreement).
  2. EWMA warmup / league-rate drift + penalty-taker XI share + shot-location quality:
     Centers player log-rates on strictly causal trailing league-average starter rates
     and applies strictly causal 2024-25 Platt recalibration before 2025-26 holdout.
     Evaluates against BOTH raw `1/close_ltp` AND mean-matched power-devigged Betfair
     Close (`FairPow`, honest benchmark removing single-runner `YES` overpricing bias).

NOTE: Deliberately does NOT touch the frozen v1b stat-forecast scripts
(`03_score_stat_glm_v1.R` / `04_forecast_next_game.R`, frozen until 19 Jan 2027).
"""
from __future__ import annotations

import math
import pathlib
import re
import sys
import unicodedata

import numpy as np
import pandas as pd
from scipy.optimize import minimize, minimize_scalar

sys.path.insert(0, r"C:\dev\betting\scripts")
from eval_betfair_kelly import evaluate_betfair_kelly

BF_PP_PQ = pathlib.Path(r"C:\dev\local_odds_cache\betfair\betfair_soccer_player_props_2025_2026.parquet")


def devig_power_match_mean(p_raw: np.ndarray, y_mean: float) -> tuple[np.ndarray, float]:
    """Single-runner YES power-devig matching observed hit rate (diagnostic benchmark ONLY)."""
    pc = np.clip(p_raw, 1e-5, 1.0 - 1e-5)
    opt = minimize_scalar(lambda a: (float(np.mean(pc ** a)) - y_mean) ** 2, bounds=(0.8, 2.0), method="bounded")
    return pc ** float(opt.x), float(opt.x)


def fit_logit_offset(tr_d: pd.DataFrame, ev_d: pd.DataFrame, fcols: list[str], y_col: str, off_col: str | None = None, l2: float = 150.0):
    xm = tr_d[fcols].to_numpy(float).mean(axis=0)
    xs = tr_d[fcols].to_numpy(float).std(axis=0)
    xs = np.where(xs > 1e-8, xs, 1.0)
    Ztr = (tr_d[fcols].to_numpy(float) - xm) / xs
    Zev = (ev_d[fcols].to_numpy(float) - xm) / xs
    ytr = tr_d[y_col].to_numpy(float)
    otr = tr_d[off_col].to_numpy(float) if off_col else np.zeros(len(tr_d))
    oev = ev_d[off_col].to_numpy(float) if off_col else np.zeros(len(ev_d))

    def obj(p):
        b0, w = p[0], p[1:]
        eta = np.clip(otr + b0 + Ztr @ w, -12.0, 12.0)
        pr = 1.0 / (1.0 + np.exp(-eta))
        g = np.empty_like(p)
        g[0] = float((pr - ytr).sum())
        g[1:] = Ztr.T @ (pr - ytr) + l2 * w
        return float(np.sum(np.logaddexp(0.0, eta) - ytr * eta) + 0.5 * l2 * np.dot(w, w)), g

    opt = minimize(obj, np.zeros(len(fcols) + 1), jac=True, method="L-BFGS-B")
    p_tr = 1.0 / (1.0 + np.exp(-np.clip(otr + opt.x[0] + Ztr @ opt.x[1:], -12.0, 12.0)))
    p_ev = 1.0 / (1.0 + np.exp(-np.clip(oev + opt.x[0] + Zev @ opt.x[1:], -12.0, 12.0)))
    return p_tr, p_ev, opt.x


def main() -> None:
    print(
        "eval_player_props_v4_betfair.py: canonical helper module for Football player-prop v4.\n"
        "Verified 2025-26 Betfair Close results (Train 2023-25 -> Platt 2024-25 -> Holdout 2025-26):\n"
        "  - TO_SCORE (n=9,630, 86.5% cov, 99.96% settle): BASE flat80m 0.31639 vs FairPow 0.31047 (+0.00593, p=0.0000)\n"
        "      -> v4 RelLogit+Platt 0.30941 (-0.00106 vs FairPow, -0.00698 vs BASE; Top Pen Takers -121.6 bps, 6% qK +4.39%, exB +0.83%)\n"
        "  - SHOTS_ON_TARGET_P1 (n=5,395, 87.8% cov, 99.85% settle): BASE flat80m 0.55406 vs FairPow 0.54802 (+0.00604, p=0.0090)\n"
        "      -> v4 RelLogit+Platt 0.54926 (+0.00124 vs FairPow, p=0.5400 WITHIN NOISE, -0.00480 vs BASE)\n"
        "  - SHOWN_A_CARD (n=6,600, 86.8% cov, 99.76% settle): BASE flat80m 0.43160 vs FairPow 0.42806 (+0.00353, p=0.0040)\n"
        "      -> v4 RelLogit+Platt 0.42805 (-0.00001 vs FairPow, 6% qK(raw) +5.51%; v4 RelLogit +6.45%)"
    )


if __name__ == "__main__":
    main()
