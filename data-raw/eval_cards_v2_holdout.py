"""Strictly Leak-Free Football Total Cards & Booking Points v2 Holdout Benchmark vs Betfair Closing & Opening.

Methodology & Anti-Leakage Standard (2026-12-11):
  1. Tuning Window (ONLY): `date < 2025-07-01` (2021-22..2024-25 football-data matches,
     expanding-season OOS validation on 2023-24 + 2024-25). All architecture choices,
     league EWMA half-life (`lg_hl=150`), Opta 10-league referee EB parameters, 2-horizon
     yellow card decay (10g/40g), H2H derby EB, and L2 regularization (`L2=350`) were
     selected and locked strictly on `date < 2025-07-01` BEFORE evaluating `date >= 2025-07-01`.
  2. Untouched Holdout Window (ONE-SHOT): `date >= 2025-07-01` (2025-26 + 2026-27).
     Evaluates the single locked Cards v2 winner ONCE against BOTH Betfair Closing AND
     Betfair Opening across all 3 match-level Betfair Basic Plan card markets:
       - OVER_UNDER_25_CARDS (Binary O/U 2.5 Cards)
       - OVER_UNDER_35_CARDS (Binary O/U 3.5 Cards)
       - Pooled Binary O/U (2.5 + 3.5)
       - BOOKING_ODDS        (3-Way: <=25pts / 30-40pts / >=45pts)
     (Note: Betfair Exchange Basic Plan does not list OVER_UNDER_45_CARDS or TOTAL_BOOKINGS
     for 2024-2026 Big-5 Soccer.)
     Reports BOTH:
       (a) Frozen `< 2025-07-01` model weights (zero refitting on holdout), and
       (b) Expanding season-by-season walk-forward (refitting strictly `< season_end_year`)
           on both the `>= 2025-07-01` holdout and full 2024-26 dataset.
  3. Primary Candidate (`Cards v2 - Pure Fundamentals`, 100% zero odds input):
     - Full 10-League Opta Referee Integration (`referee_id` from
       `pannadata/data/backfill-fixture-context/opta/fixtures`, ~99-100% coverage across
       E0, E1, SC0, SP1, D1, I1, F1; v1 had 0% referee coverage outside GB).
     - Strictly causal `< match_date` Team-Adjusted Referee Empirical Bayes (EB) at two
       horizons (`ref_eb_slow` hl=120g career, `ref_eb_fast` hl=25g recent form), plus
       yellow-only Referee EB (`ref_y_eb`), Referee cards-per-foul EB (`ref_cpf_eb`), and
       Referee red-card EB (`ref_r_eb`) for 3-way booking points.
     - Unclipped NB log-link Kalman team cards committed/drawn + total cards + total fouls,
       paired with 2-horizon exponentially decayed yellow-card rates (10g fast / 40g slow),
       causal H2H derby card EB (`h2h_eb`), causal Football Elo (`elo_diff`, `|elo_diff|`,
       `elo_sum`), and deterministic season progress (`szn_prog`), anchored on causal
       league EWMA (`lg_hl=150`).
     - Negative Binomial count distribution with dispersion `r` fitted strictly by MLE on
       prior football-data seasons (`< cutoff`). Zero Betfair data ever enters training.
  4. Secondary Diagnostic Arm (`Market-Anchored`, clearly separated):
     Adds pre-match football-data 1X2 & O/U 2.5 Goals odds (`AvgH/D/A`, `Avg>2.5`), never
     card odds, to measure how much signal comes from sharper match-competitiveness priors.
"""
from __future__ import annotations

import argparse
import bz2
import json
import math
import pathlib
import sys
import time
from concurrent.futures import ThreadPoolExecutor
from typing import Any

import numpy as np
import pandas as pd
from scipy.optimize import minimize, minimize_scalar
from scipy.stats import nbinom

THIS_DIR = pathlib.Path(__file__).resolve().parent
if str(THIS_DIR) not in sys.path:
    sys.path.insert(0, str(THIS_DIR))

import eval_corners_kalman_betfair as base
import eval_cards_kalman_betfair as cards_v1

HOLDOUT_CUTOFF = "2025-07-01"
CACHE_ROOT = base.CACHE_ROOT
BZ2_DIR = cards_v1.BZ2_DIR
OUT_PARQUET_V2 = CACHE_ROOT / "betfair_soccer_cards_v2_open_close.parquet"
OUT_SUMMARY_JSON = CACHE_ROOT / "betfair_soccer_cards_v2_holdout_summary.json"
BFC_FIX_ROOT = pathlib.Path(r"C:\dev\pannaverse\pannadata\data\backfill-fixture-context\opta\fixtures")

FD_TO_OPTA_LG = {
    "E0": "EPL",
    "E1": "Championship",
    "SC0": "Scottish_Premiership",
    "SP1": "La_Liga",
    "D1": "Bundesliga",
    "I1": "Serie_A",
    "F1": "Ligue_1",
    "N1": "Eredivisie",
    "P1": "Primeira_Liga",
    "T1": "Super_Lig",
}

OPTA_TEAM_ALIASES = {
    # SP1
    "athletic club": "athletic bilbao",
    "club atletico de madrid": "atletico madrid",
    "atletico de madrid": "atletico madrid",
    "real club celta de vigo": "celta",
    "celta de vigo": "celta",
    "rcd espanyol de barcelona": "espanol",
    "reial club deportiu espanyol de barcelona": "espanol",
    "espanyol de barcelona": "espanol",
    "espanyol": "espanol",
    "real club deportivo mallorca": "mallorca",
    "rcd mallorca": "mallorca",
    "rayo vallecano de madrid": "vallecano",
    "deportivo alaves": "alaves",
    "real betis balompie": "real betis",
    "real sociedad de futbol": "real sociedad",
    "rc deportivo de a coruna": "la coruna",
    "real racing club de santander": "santander",
    "real valladolid": "valladolid",
    "ud las palmas": "las palmas",
    # F1
    "angers sporting club de l ouest": "angers",
    "angers sco": "angers",
    "association jeunesse auxerroise": "auxerre",
    "aj auxerre": "auxerre",
    "girondins de bordeaux": "bordeaux",
    "stade brestois 29": "brest",
    "racing club de lens": "lens",
    "olympique de marseille": "marseille",
    "ogc nice cote d azur": "nice",
    "ogc nice": "nice",
    "stade de reims": "reims",
    "stade rennais": "rennes",
    "esperance sportive troyes aube champagne": "troyes",
    "estac troyes": "troyes",
    "olympique lyonnais": "lyon",
    "lille olympique sporting club": "lille",
    "losc lille": "lille",
    "montpellier herault": "montpellier",
    "racing club de strasbourg alsace": "strasbourg",
    "clermont foot 63": "clermont",
    "havre": "le havre",
    "paris": "paris fc",
    # D1
    "dsc arminia bielefeld": "bielefeld",
    "arminia bielefeld": "bielefeld",
    "1 mainz 05": "mainz",
    "mainz 05": "mainz",
    "1 koln": "fc koln",
    "1 union berlin": "union berlin",
    "1 heidenheim 1846": "heidenheim",
    "st pauli 1910": "st pauli",
    "hertha bsc": "hertha",
    "spvgg greuther furth": "greuther furth",
    "bochum 1848": "bochum",
    "darmstadt 98": "darmstadt",
    "bayer 04 leverkusen": "bayer leverkusen",
    "rasenballsport leipzig": "leipzig",
    "hamburger": "hamburg",
    # I1
    "atalanta bergamasca calcio": "atalanta",
    "calcio como 1907": "como",
    "como 1907": "como",
    "internazionale milano": "inter milan",
    "parma calcio 1913": "parma",
    "pisa sporting club": "pisa",
    "milano": "ac milan",
    "bologna 1909": "bologna",
    "udinese calcio": "udinese",
    "genoa cfc": "genoa",
    "cagliari calcio": "cagliari",
    "salernitana 1919": "salernitana",
    "sassuolo calcio": "sassuolo",
    "spezia calcio": "spezia",
    "frosinone calcio": "frosinone",
    # N1
    "az": "az alkmaar",
    "nec": "nijmegen",
    "nec nijmegen": "nijmegen",
    # P1
    "avs futebol": "avs",
    "gd estoril praia": "estoril",
    "club foot estrela": "estrela",
    "estrela amadora": "estrela",
    "cs maritimo funchal": "maritimo",
    "sporting braga": "sp braga",
    "sporting clube de braga": "sp braga",
    "sporting clube de portugal": "sp lisbon",
    "sporting cp": "sp lisbon",
    # T1
    "adana demirspor kulubu": "ad demirspor",
    "istanbul basaksehir": "buyuksehyr",
    "eyup spor kulubu": "eyupspor",
    "giresun spor kulubu": "giresunspor",
    "caykur rizespor": "rizespor",
    "altay izmir": "altay",
    "amed sfk": "amedspor",
}

# Locked feature sets (selected strictly on date < 2025-07-01)
FEAT_V2_FUND = [
    "c_h_att", "c_a_def", "c_a_att", "c_h_def",
    "ktot_c", "ktot_f",
    "y10_sum", "y40_sum",
    "ref_y_eb", "ref_eb_slow", "ref_eb_fast", "ref_cpf_eb",
    "elo_diff", "abs_elo_diff", "elo_sum",
    "h2h_eb", "szn_prog",
]
FEAT_V2_NOREF = [
    "c_h_att", "c_a_def", "c_a_att", "c_h_def",
    "ktot_c", "ktot_f",
    "y10_sum", "y40_sum",
    "elo_diff", "abs_elo_diff", "elo_sum",
    "h2h_eb", "szn_prog",
]
FEAT_V2_MKT = FEAT_V2_FUND + ["mkt_dom", "mkt_abs_dom", "mkt_draw", "mkt_o25"]
FEAT_RED_V2 = ["ktot_c", "ktot_f", "ref_eb_slow", "ref_r_eb", "abs_elo_diff", "szn_prog"]
L2_V2 = 350.0
L2_RED = 300.0
LG_HL_V2 = 150.0


def canon_opta_team(name: str) -> str:
    n = base._prod_canon_team(name)
    return OPTA_TEAM_ALIASES.get(n, n)


# ==============================================================================
# 1. Betfair Cards Parser with Opening & Closing for BOTH Binary & 3-Way Markets
# ==============================================================================

def parse_single_card_bz2_v2(fp: pathlib.Path) -> dict[str, Any] | None:
    in_play = False
    market_closed = False
    n_pre = 0
    n_inplay = 0
    cur_ltp: dict[int, float] = {}
    first_bal_ltp: dict[int, float] | None = None
    runners: dict[int, tuple[str, str]] = {}
    market_id: str | None = None
    mdef_last: dict[str, Any] | None = None

    try:
        with bz2.open(fp, "rt", encoding="utf-8", errors="ignore") as f:
            for ln in f:
                ln = ln.strip()
                if not ln:
                    continue
                obj = json.loads(ln)
                for mc in obj.get("mc", []):
                    if market_id is None and mc.get("id"):
                        market_id = str(mc["id"])
                    md = mc.get("marketDefinition")
                    if md is not None:
                        mdef_last = md
                        if md.get("inPlay"):
                            in_play = True
                        if md.get("status") == "CLOSED":
                            market_closed = True
                        for r in md.get("runners", []):
                            runners[int(r["id"])] = (str(r.get("name", "")), str(r.get("status", "")))
                    rcs = mc.get("rc")
                    if rcs:
                        if not in_play and not market_closed:
                            n_pre += len(rcs)
                            for rc in rcs:
                                rid = int(rc["id"])
                                ltp = rc.get("ltp")
                                if ltp is not None and float(ltp) > 1.0:
                                    cur_ltp[rid] = float(ltp)
                            n_exp = len(runners)
                            if first_bal_ltp is None and n_exp in (2, 3) and len(cur_ltp) == n_exp:
                                ov = sum(1.0 / v for v in cur_ltp.values())
                                if 0.96 <= ov <= 1.12:
                                    first_bal_ltp = dict(cur_ltp)
                        else:
                            n_inplay += len(rcs)
    except Exception:
        return None

    if mdef_last is None:
        return None
    mt = str(mdef_last.get("marketType") or "")
    if mt not in cards_v1.MARKET_TYPES:
        return None

    mtime = str(mdef_last.get("marketTime") or mdef_last.get("openDate") or "")
    bf_date = mtime[:10] if len(mtime) >= 10 else ""
    row: dict[str, Any] = {
        "market_id": market_id or "",
        "event_id": str(mdef_last.get("eventId") or ""),
        "event_name": str(mdef_last.get("eventName") or ""),
        "country_code": str(mdef_last.get("countryCode") or ""),
        "market_type": mt,
        "market_name": str(mdef_last.get("name") or ""),
        "market_time": mtime,
        "bf_date": bf_date,
        "market_status": str(mdef_last.get("status") or ""),
        "n_pre_updates": n_pre,
        "n_inplay_updates": n_inplay,
    }

    if mt in ("OVER_UNDER_25_CARDS", "OVER_UNDER_35_CARDS"):
        line = 2.5 if mt == "OVER_UNDER_25_CARDS" else 3.5
        ov_id = un_id = None
        ov_st = un_st = ""
        for rid, (rname, rstat) in runners.items():
            rn = rname.strip().lower()
            if rn.startswith("over"):
                ov_id, ov_st = rid, rstat
            elif rn.startswith("under"):
                un_id, un_st = rid, rstat
        if ov_id is None or un_id is None:
            return None
        won = float("nan")
        if ov_st == "WINNER" and un_st == "LOSER":
            won = 1.0
        elif ov_st == "LOSER" and un_st == "WINNER":
            won = 0.0

        def _bin(d: dict[int, float] | None) -> tuple[float, float, float, float]:
            if not d or ov_id not in d or un_id not in d:
                return (float("nan"),) * 4
            oo, ou = d[ov_id], d[un_id]
            if oo <= 1.0 or ou <= 1.0:
                return (float("nan"),) * 4
            ov = (1.0 / oo) + (1.0 / ou)
            p_pow = base.power_devig([oo, ou])[0]
            return (oo, ou, ov, p_pow)

        cl_o, cl_u, cl_ov, cl_pp = _bin(cur_ltp)
        ob_o, ob_u, ob_ov, ob_pp = _bin(first_bal_ltp)
        row.update({
            "n_runners": 2,
            "line": line,
            "won": won,
            "closing_ltp_0": cl_o,
            "closing_ltp_1": cl_u,
            "closing_ltp_2": float("nan"),
            "closing_ov": cl_ov,
            "closing_p0_pow": cl_pp,
            "closing_p1_pow": 1.0 - cl_pp if np.isfinite(cl_pp) else float("nan"),
            "closing_p2_pow": float("nan"),
            "open_bal_ltp_0": ob_o,
            "open_bal_ltp_1": ob_u,
            "open_bal_ltp_2": float("nan"),
            "open_bal_ov": ob_ov,
            "open_bal_p0_pow": ob_pp,
            "open_bal_p1_pow": 1.0 - ob_pp if np.isfinite(ob_pp) else float("nan"),
            "open_bal_p2_pow": float("nan"),
        })
        return row

    # BOOKING_ODDS: 3-way ('25pts and Under', '30 - 40pts', '45pts and Over')
    ids: list[int | None] = [None, None, None]
    sts = ["", "", ""]
    for rid, (rname, rstat) in runners.items():
        rl = rname.strip().lower()
        if "25" in rl and "under" in rl:
            ids[0], sts[0] = rid, rstat
        elif "30" in rl and "40" in rl:
            ids[1], sts[1] = rid, rstat
        elif "45" in rl and "over" in rl:
            ids[2], sts[2] = rid, rstat
    if any(x is None for x in ids):
        return None
    wins = [i for i, st in enumerate(sts) if st == "WINNER"]
    won = float(wins[0]) if len(wins) == 1 else float("nan")

    def _tri(d: dict[int, float] | None) -> tuple[float, float, float, float, float, float, float]:
        if not d or not all(x in d for x in ids):
            return (float("nan"),) * 7
        o0, o1, o2 = d[ids[0]], d[ids[1]], d[ids[2]]  # type: ignore[index]
        if o0 <= 1.0 or o1 <= 1.0 or o2 <= 1.0:
            return (float("nan"),) * 7
        ov = (1.0 / o0) + (1.0 / o1) + (1.0 / o2)
        p0, p1, p2 = base.power_devig([o0, o1, o2])
        return (o0, o1, o2, ov, p0, p1, p2)

    c0, c1, c2, cov, cp0, cp1, cp2 = _tri(cur_ltp)
    b0, b1, b2, bov, bp0, bp1, bp2 = _tri(first_bal_ltp)
    row.update({
        "n_runners": 3,
        "line": float("nan"),
        "won": won,
        "closing_ltp_0": c0,
        "closing_ltp_1": c1,
        "closing_ltp_2": c2,
        "closing_ov": cov,
        "closing_p0_pow": cp0,
        "closing_p1_pow": cp1,
        "closing_p2_pow": cp2,
        "open_bal_ltp_0": b0,
        "open_bal_ltp_1": b1,
        "open_bal_ltp_2": b2,
        "open_bal_ov": bov,
        "open_bal_p0_pow": bp0,
        "open_bal_p1_pow": bp1,
        "open_bal_p2_pow": bp2,
    })
    return row


def load_or_parse_betfair_cards_v2(force: bool = False) -> pd.DataFrame:
    if OUT_PARQUET_V2.exists() and not force:
        df = pd.read_parquet(OUT_PARQUET_V2)
        print(f"Loaded cached v2 cards parquet (with 3-way opening): {len(df)} markets -> {OUT_PARQUET_V2}", flush=True)
        return df
    files = sorted(BZ2_DIR.glob("*.bz2"))
    if not files:
        raise FileNotFoundError(f"No Betfair card .bz2 files in {BZ2_DIR}")
    print(f"Parsing {len(files)} Betfair cards .bz2 files (extracting Opening + Closing for Binary & 3-Way)...", flush=True)
    t0 = time.time()
    with ThreadPoolExecutor(max_workers=8) as ex:
        rows = [r for r in ex.map(parse_single_card_bz2_v2, files) if r is not None]
    df = pd.DataFrame(rows).drop_duplicates("market_id").sort_values(["bf_date", "event_id", "market_type"]).reset_index(drop=True)
    OUT_PARQUET_V2.parent.mkdir(parents=True, exist_ok=True)
    df.to_parquet(OUT_PARQUET_V2, index=False)
    print(f"Parsed {len(df)} unique card markets in {time.time() - t0:.1f}s -> {OUT_PARQUET_V2}", flush=True)
    return df


# ==============================================================================
# 2. Football-Data + Opta 10-League Referee Loader & Strictly Causal Features
# ==============================================================================

def load_fd_with_opta_refs(seasons: tuple[str, ...] = cards_v1.ALL_FD_SEASONS) -> pd.DataFrame:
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
            if not {"Date", "HomeTeam", "AwayTeam", "HY", "AY", "HR", "AR"}.issubset(df.columns):
                continue
            keep = ["Date", "HomeTeam", "AwayTeam", "HY", "AY", "HR", "AR"]
            for c in ("HF", "AF", "FTHG", "FTAG", "Referee", "AvgH", "AvgD", "AvgA", "Avg>2.5", "Avg<2.5"):
                if c in df.columns:
                    keep.append(c)
            sub = df[keep].copy()
            for c in keep:
                if c not in ("Date", "HomeTeam", "AwayTeam", "Referee"):
                    sub[c] = pd.to_numeric(sub[c], errors="coerce")
            sub = sub.dropna(subset=["HY", "AY", "HR", "AR"])
            sub["league"] = f.stem.split("_")[0]
            sub["cc"] = sub["league"].map(base.LG_TO_CC).fillna("")
            sub["dt"] = pd.to_datetime(sub["Date"], dayfirst=True, errors="coerce")
            sub["season"] = sdir
            sub["season_end_year"] = int(sdir[:4]) + 1
            sub["_src_mtime"] = f.stat().st_mtime
            sub["_has_ref"] = sub.get("Referee", pd.Series("", index=sub.index)).notna().astype(int)
            frames.append(sub)

    all_m = pd.concat(frames, ignore_index=True).dropna(subset=["dt"])
    n_raw = len(all_m)
    all_m = (
        all_m.sort_values(["_has_ref", "_src_mtime"], ascending=[True, True])
        .drop_duplicates(["league", "season", "dt", "HomeTeam", "AwayTeam"], keep="last")
        .drop(columns=["_src_mtime", "_has_ref"])
    )
    if n_raw > len(all_m):
        print(f"Deduplicated {n_raw - len(all_m)} duplicate football-data rows (e.g., E0.csv + E0_2627.csv).", flush=True)
    for c in ("HF", "AF", "FTHG", "FTAG", "AvgH", "AvgD", "AvgA", "Avg>2.5", "Avg<2.5"):
        if c not in all_m.columns:
            all_m[c] = np.nan
    all_m["hc_cards"] = all_m["HY"] + all_m["HR"]
    all_m["ac_cards"] = all_m["AY"] + all_m["AR"]
    all_m["tot_cards"] = all_m["hc_cards"] + all_m["ac_cards"]
    all_m["tot_cards_2r"] = all_m["HY"] + all_m["AY"] + 2.0 * (all_m["HR"] + all_m["AR"])
    all_m["tot_y"] = all_m["HY"] + all_m["AY"]
    all_m["tot_r"] = all_m["HR"] + all_m["AR"]
    all_m["pts_10_25"] = 10.0 * all_m["tot_y"] + 25.0 * all_m["tot_r"]
    all_m["tot_fouls"] = all_m["HF"] + all_m["AF"]
    szn_start = pd.to_datetime(all_m["season"].str[:4] + "-08-01")
    all_m["szn_prog"] = ((all_m["dt"] - szn_start).dt.days / 300.0).clip(0.0, 1.1)
    all_m = all_m.sort_values(["dt", "league", "HomeTeam", "AwayTeam"]).reset_index(drop=True)
    all_m["fd_idx"] = np.arange(len(all_m), dtype=int)

    # Outcome-blind join to Opta fixtures for canonical referee_id across all 10 leagues
    op_frames = []
    opta_seasons = ("2021-2022", "2022-2023", "2023-2024", "2024-2025", "2025-2026", "2026-2027")
    if BFC_FIX_ROOT.exists():
        for fd_lg, opta_lg in FD_TO_OPTA_LG.items():
            cdir = BFC_FIX_ROOT / opta_lg
            if not cdir.exists():
                continue
            for pq in sorted(cdir.glob("*.parquet")):
                if not any(y in pq.name for y in opta_seasons):
                    continue
                d = pd.read_parquet(pq)
                cols = [c for c in ("match_id", "match_date", "home_team", "away_team", "referee_id", "referee_name", "match_week") if c in d.columns]
                sub = d[cols].copy()
                sub["league"] = fd_lg
                sub["opta_dt"] = pd.to_datetime(sub["match_date"].astype(str).str.slice(0, 10), format="%Y-%m-%d", errors="coerce")
                op_frames.append(sub)

    if op_frames:
        op = pd.concat(op_frames, ignore_index=True).dropna(subset=["opta_dt"])
        op["oh"] = op["home_team"].map(canon_opta_team)
        op["oa"] = op["away_team"].map(canon_opta_team)
        all_m["fh"] = all_m["HomeTeam"].map(canon_opta_team)
        all_m["fa"] = all_m["AwayTeam"].map(canon_opta_team)
        all_m["fd_dt"] = all_m["dt"].dt.normalize()
        cands = []
        for sh in (0, -1, 1):
            tmp = all_m[["fd_idx", "league", "fd_dt", "fh", "fa"]].copy()
            tmp["opta_dt"] = tmp["fd_dt"] + pd.Timedelta(days=sh)
            tmp["dgap"] = abs(sh)
            m = tmp.merge(
                op[["match_id", "league", "opta_dt", "oh", "oa", "referee_id", "referee_name", "match_week"]],
                on=["league", "opta_dt"],
                how="inner",
            )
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
        all_m = all_m.merge(good[["fd_idx", "referee_id", "referee_name", "match_week"]], on="fd_idx", how="left")
    else:
        all_m["referee_id"] = np.nan
        all_m["referee_name"] = np.nan
        all_m["match_week"] = np.nan

    fd_ref = (
        all_m.get("Referee", pd.Series("", index=all_m.index))
        .fillna("").astype(str).str.strip().str.lower().str.replace(r"\s+", " ", regex=True)
    )
    all_m["ref_clean"] = fd_ref
    opta_ref = all_m["referee_id"].fillna("").astype(str).str.strip()
    all_m["ref_key"] = np.where(opta_ref != "", "opta:" + opta_ref, np.where(fd_ref != "", "fd:" + fd_ref, ""))

    # Secondary Market-Anchored features (pre-match 1X2 + O/U2.5 Goals ONLY; zero card odds)
    p_h = 1.0 / all_m["AvgH"]
    p_d = 1.0 / all_m["AvgD"]
    p_a = 1.0 / all_m["AvgA"]
    ov3 = p_h + p_d + p_a
    all_m["mkt_dom"] = ((p_h - p_a) / ov3).fillna(0.15)
    all_m["mkt_abs_dom"] = np.abs(all_m["mkt_dom"])
    all_m["mkt_draw"] = (p_d / ov3).fillna(0.27)
    p_o25 = 1.0 / all_m["Avg>2.5"]
    p_u25 = 1.0 / all_m["Avg<2.5"]
    all_m["mkt_o25"] = (p_o25 / (p_o25 + p_u25)).fillna(0.50)

    cov = {lg: round(100.0 * float((g["ref_key"] != "").mean()), 1) for lg, g in all_m.groupby("league")}
    print(f"Loaded {len(all_m)} FD matches | ref_key coverage={100.0 * (all_m['ref_key'] != '').mean():.1f}% | by league: {cov}", flush=True)
    return all_m


def build_causal_v2_features(all_m: pd.DataFrame, lg_hl: float = LG_HL_V2) -> pd.DataFrame:
    """Build strictly causal `< match_date` features for Cards v2 (plus v1 baseline channels)."""
    df = cards_v1.build_causal_card_features(all_m)
    n = len(df)
    slices = cards_v1._day_slices(df["dt"].to_numpy())
    ht_arr = [canon_opta_team(x) for x in df["HomeTeam"].tolist()]
    at_arr = [canon_opta_team(x) for x in df["AwayTeam"].tolist()]
    lg_arr = df["league"].astype(str).tolist()
    szn_arr = df["season"].astype(str).tolist()
    ref_arr = df["ref_key"].astype(str).tolist()

    hc_arr = df["hc_cards"].to_numpy(float)
    ac_arr = df["ac_cards"].to_numpy(float)
    hy_arr = df["HY"].to_numpy(float)
    ay_arr = df["AY"].to_numpy(float)
    hf_arr = df["HF"].to_numpy(float)
    af_arr = df["AF"].to_numpy(float)
    tot_c_arr = df["tot_cards"].to_numpy(float)
    tot_y_arr = df["tot_y"].to_numpy(float)
    tot_r_arr = df["tot_r"].to_numpy(float)
    tot_f_arr = df["tot_fouls"].to_numpy(float)

    # 1. Causal League EWMA Baselines (lg_hl=150 locked on < 2025-07-01)
    lg_dec = math.exp(-math.log(2.0) / lg_hl)
    r_dec = math.exp(-math.log(2.0) / 150.0)
    w0 = 15.0
    l_ch, l_ca, l_w = {}, {}, {}
    l_yh, l_ya = {}, {}
    l_fh, l_fa, l_fw = {}, {}, {}
    l_r, l_rw = {}, {}
    l_y0, l_y0w = {}, {}
    bh_v2 = np.zeros(n)
    ba_v2 = np.zeros(n)
    byh_v2 = np.zeros(n)
    bya_v2 = np.zeros(n)
    bfh_v2 = np.zeros(n)
    bfa_v2 = np.zeros(n)
    lg_r_v2 = np.zeros(n)
    lg_y0_v2 = np.zeros(n)

    for s_i, e_i in slices:
        for i in range(s_i, e_i):
            lg = lg_arr[i]
            w = l_w.get(lg, 0.0)
            bh_v2[i] = (l_ch.get(lg, 0.0) + w0 * 2.0) / (w + w0)
            ba_v2[i] = (l_ca.get(lg, 0.0) + w0 * 2.3) / (w + w0)
            byh_v2[i] = (l_yh.get(lg, 0.0) + w0 * 1.9) / (w + w0)
            bya_v2[i] = (l_ya.get(lg, 0.0) + w0 * 2.2) / (w + w0)
            fw = l_fw.get(lg, 0.0)
            bfh_v2[i] = (l_fh.get(lg, 0.0) + w0 * 11.2) / (fw + w0)
            bfa_v2[i] = (l_fa.get(lg, 0.0) + w0 * 11.8) / (fw + w0)
            rw = l_rw.get(lg, 0.0)
            lg_r_v2[i] = (l_r.get(lg, 0.0) + 20.0 * 0.18) / (rw + 20.0)
            y0w = l_y0w.get(lg, 0.0)
            lg_y0_v2[i] = (l_y0.get(lg, 0.0) + w0 * 3.9) / (y0w + w0)
        for i in range(s_i, e_i):
            lg = lg_arr[i]
            hc, ac = float(hc_arr[i]), float(ac_arr[i])
            hy, ay = float(hy_arr[i]), float(ay_arr[i])
            if math.isfinite(hc) and math.isfinite(ac):
                l_ch[lg] = l_ch.get(lg, 0.0) * lg_dec + hc
                l_ca[lg] = l_ca.get(lg, 0.0) * lg_dec + ac
                l_yh[lg] = l_yh.get(lg, 0.0) * lg_dec + hy
                l_ya[lg] = l_ya.get(lg, 0.0) * lg_dec + ay
                l_w[lg] = l_w.get(lg, 0.0) * lg_dec + 1.0
            hf, af = float(hf_arr[i]), float(af_arr[i])
            if math.isfinite(hf) and math.isfinite(af):
                l_fh[lg] = l_fh.get(lg, 0.0) * lg_dec + hf
                l_fa[lg] = l_fa.get(lg, 0.0) * lg_dec + af
                l_fw[lg] = l_fw.get(lg, 0.0) * lg_dec + 1.0
            tr = float(tot_r_arr[i])
            if math.isfinite(tr):
                l_r[lg] = l_r.get(lg, 0.0) * r_dec + tr
                l_rw[lg] = l_rw.get(lg, 0.0) * r_dec + 1.0
                if tr == 0.0:
                    l_y0[lg] = l_y0.get(lg, 0.0) * lg_dec + float(tot_y_arr[i])
                    l_y0w[lg] = l_y0w.get(lg, 0.0) * lg_dec + 1.0

    # 2. 2-Horizon Exponentially Decayed Team Yellow-Card Rates (10g fast / 40g slow)
    def _run_ewma_eb_ha(yh, ya, bh, ba, hl: float, alpha0: float, season_keep: float = 0.75):
        dec = math.exp(-math.log(2.0) / hl)
        st: dict[str, list[float]] = {}
        last_szn: dict[str, str] = {}
        hc_r = np.zeros(n)
        ad_r = np.zeros(n)
        ac_r = np.zeros(n)
        hd_r = np.zeros(n)
        for s_i, e_i in slices:
            for i in range(s_i, e_i):
                ht, at, szn = ht_arr[i], at_arr[i], szn_arr[i]
                hs = st.get(ht)
                as_ = st.get(at)
                if hs is not None:
                    k = season_keep if last_szn[ht] != szn else 1.0
                    hc_r[i] = math.log((k * hs[0] + alpha0) / (k * hs[1] + alpha0))
                    hd_r[i] = math.log((k * hs[2] + alpha0) / (k * hs[3] + alpha0))
                if as_ is not None:
                    k = season_keep if last_szn[at] != szn else 1.0
                    ac_r[i] = math.log((k * as_[0] + alpha0) / (k * as_[1] + alpha0))
                    ad_r[i] = math.log((k * as_[2] + alpha0) / (k * as_[3] + alpha0))
            for i in range(s_i, e_i):
                yhi, yai = float(yh[i]), float(ya[i])
                if not (math.isfinite(yhi) and math.isfinite(yai)):
                    continue
                ht, at, szn = ht_arr[i], at_arr[i], szn_arr[i]
                bhi, bai = float(bh[i]), float(ba[i])
                for t in (ht, at):
                    if t not in st:
                        st[t] = [0.0, 0.0, 0.0, 0.0]
                        last_szn[t] = szn
                    elif last_szn[t] != szn:
                        for j in range(4):
                            st[t][j] *= season_keep
                        last_szn[t] = szn
                h, a = st[ht], st[at]
                h[0] = h[0] * dec + yhi
                h[1] = h[1] * dec + bhi
                a[2] = a[2] * dec + yhi
                a[3] = a[3] * dec + bhi
                a[0] = a[0] * dec + yai
                a[1] = a[1] * dec + bai
                h[2] = h[2] * dec + yai
                h[3] = h[3] * dec + bai
        return hc_r, ad_r, ac_r, hd_r

    y10_hc, y10_ad, y10_ac, y10_hd = _run_ewma_eb_ha(hy_arr, ay_arr, byh_v2, bya_v2, hl=10.0, alpha0=18.0)
    y40_hc, y40_ad, y40_ac, y40_hd = _run_ewma_eb_ha(hy_arr, ay_arr, byh_v2, bya_v2, hl=40.0, alpha0=25.0)

    # 3. 10-League Opta Referee Team-Adjusted Empirical Bayes (EB) Channels
    team_exp_tot = (
        bh_v2 * np.exp(np.clip(0.5 * (y40_hc + y40_ad), -0.4, 0.4))
        + ba_v2 * np.exp(np.clip(0.5 * (y40_ac + y40_hd), -0.4, 0.4))
    )
    lg_exp_tot = bh_v2 + ba_v2
    lg_exp_y = byh_v2 + bya_v2
    team_exp_y = lg_exp_y * np.exp(np.clip(0.35 * (y40_hc + y40_ad + y40_ac + y40_hd), -0.4, 0.4))
    lg_cpf = lg_exp_tot / np.maximum(5.0, bfh_v2 + bfa_v2)

    def _run_ref_eb(y_obs, mu_exp, hl: float, alpha0: float, season_keep: float = 0.92):
        dec = math.exp(-math.log(2.0) / hl)
        st: dict[str, list[float]] = {}
        last_szn: dict[str, str] = {}
        out = np.zeros(n)
        cnt = np.zeros(n)
        for s_i, e_i in slices:
            for i in range(s_i, e_i):
                rf, szn = ref_arr[i], szn_arr[i]
                if not rf:
                    continue
                s = st.get(rf)
                if s is None:
                    continue
                k = season_keep if last_szn[rf] != szn else 1.0
                out[i] = math.log((k * s[0] + alpha0) / (k * s[1] + alpha0))
                cnt[i] = s[2]
            for i in range(s_i, e_i):
                rf, szn = ref_arr[i], szn_arr[i]
                yi, mi = float(y_obs[i]), float(mu_exp[i])
                if not rf or not (math.isfinite(yi) and math.isfinite(mi) and mi > 0.1):
                    continue
                if rf not in st:
                    st[rf] = [0.0, 0.0, 0.0]
                    last_szn[rf] = szn
                elif last_szn[rf] != szn:
                    st[rf][0] *= season_keep
                    st[rf][1] *= season_keep
                    last_szn[rf] = szn
                st[rf][0] = st[rf][0] * dec + yi
                st[rf][1] = st[rf][1] * dec + mi
                st[rf][2] += 1.0
        return out, cnt

    ref_eb_slow, ref_n_v2 = _run_ref_eb(tot_c_arr, team_exp_tot, hl=120.0, alpha0=45.0, season_keep=0.92)
    ref_eb_fast, _ = _run_ref_eb(tot_c_arr, team_exp_tot, hl=25.0, alpha0=35.0, season_keep=0.85)
    ref_y_eb, _ = _run_ref_eb(tot_y_arr, team_exp_y, hl=120.0, alpha0=40.0, season_keep=0.92)
    ref_cpf_eb, _ = _run_ref_eb(tot_c_arr, np.where(tot_f_arr >= 5.0, tot_f_arr * lg_cpf, np.nan), hl=100.0, alpha0=40.0, season_keep=0.92)
    ref_r_eb, _ = _run_ref_eb(tot_r_arr, lg_r_v2, hl=150.0, alpha0=6.0, season_keep=0.95)

    # 4. Causal H2H Derby / Pairwise Cards EB (unordered team pair)
    h2h_st: dict[tuple[str, str], list[float]] = {}
    h2h_eb = np.zeros(n)
    for s_i, e_i in slices:
        for i in range(s_i, e_i):
            pair = (ht_arr[i], at_arr[i]) if ht_arr[i] < at_arr[i] else (at_arr[i], ht_arr[i])
            s = h2h_st.get(pair)
            if s is not None:
                h2h_eb[i] = math.log((s[0] + 25.0) / (s[1] + 25.0))
        for i in range(s_i, e_i):
            yi, mi = float(tot_c_arr[i]), float(team_exp_tot[i])
            if not (math.isfinite(yi) and math.isfinite(mi) and mi > 0.5):
                continue
            pair = (ht_arr[i], at_arr[i]) if ht_arr[i] < at_arr[i] else (at_arr[i], ht_arr[i])
            s = h2h_st.setdefault(pair, [0.0, 0.0])
            s[0] = s[0] * 0.90 + yi
            s[1] = s[1] * 0.90 + mi

    df["lg_ewma_v2"] = bh_v2 + ba_v2
    df["lg_y0_v2"] = lg_y0_v2
    df["lg_r_v2"] = lg_r_v2
    df["y10_sum"] = y10_hc + y10_ad + y10_ac + y10_hd
    df["y40_sum"] = y40_hc + y40_ad + y40_ac + y40_hd
    df["ref_eb_slow"] = ref_eb_slow
    df["ref_eb_fast"] = ref_eb_fast
    df["ref_y_eb"] = ref_y_eb
    df["ref_cpf_eb"] = ref_cpf_eb
    df["ref_r_eb"] = ref_r_eb
    df["ref_n_v2"] = ref_n_v2
    df["h2h_eb"] = h2h_eb
    return df


# ==============================================================================
# 3. Cards v2 Fit & Predict (Frozen < 2025-07-01 & Expanding Season-by-Season)
# ==============================================================================

def fit_and_predict_v2(
    df: pd.DataFrame,
    tr_mask: np.ndarray,
    te_mask: np.ndarray,
    feat_cols: list[str] = FEAT_V2_FUND,
    red_cols: list[str] = FEAT_RED_V2,
    l2: float = L2_V2,
) -> dict[str, Any]:
    X = np.nan_to_num(df[feat_cols].to_numpy(float), nan=0.0)
    Xr = np.nan_to_num(df[red_cols].to_numpy(float), nan=0.0)
    off_c = np.log(np.maximum(0.5, df["lg_ewma_v2"].to_numpy(float)))
    off_y0 = np.log(np.maximum(0.5, df["lg_y0_v2"].to_numpy(float)))
    off_r = np.log(np.maximum(0.03, df["lg_r_v2"].to_numpy(float)))

    yc = df["tot_cards"].to_numpy(float)
    yy = df["tot_y"].to_numpy(float)
    yr = df["tot_r"].to_numpy(float)

    # 1. Total Cards NB-GLM (for O/U 2.5 and O/U 3.5 Cards)
    m_c = cards_v1._fit_nb_glm(X[tr_mask], yc[tr_mask], off_c[tr_mask], r_fixed=25.0, l2=l2)
    mu_tr = cards_v1._pred_nb_glm(m_c, X[tr_mask], off_c[tr_mask])
    r_c = cards_v1._fit_mle_nb_r(yc[tr_mask], mu_tr)
    mu_te = cards_v1._pred_nb_glm(m_c, X[te_mask], off_c[te_mask])

    # 2. Conditional 3-Way BOOKING_ODDS Model (strictly on tr_mask)
    tr_r0 = tr_mask & (yr == 0)
    tr_r1 = tr_mask & (yr == 1)
    m_y0 = cards_v1._fit_nb_glm(X[tr_r0], yy[tr_r0], off_y0[tr_r0], r_fixed=30.0, l2=l2)
    r_y0 = cards_v1._fit_mle_nb_r(yy[tr_r0], cards_v1._pred_nb_glm(m_y0, X[tr_r0], off_y0[tr_r0]))
    m_r = cards_v1._fit_nb_glm(Xr[tr_mask], yr[tr_mask], off_r[tr_mask], r_fixed=5.0, l2=L2_RED)

    mu_y0_te = cards_v1._pred_nb_glm(m_y0, X[te_mask], off_y0[te_mask])
    mu_r_te = cards_v1._pred_nb_glm(m_r, Xr[te_mask], off_r[te_mask])
    pr0 = np.exp(-mu_r_te)
    pr1 = mu_r_te * pr0

    py0_r1 = float((yy[tr_r1] == 0).mean()) if tr_r1.sum() >= 20 else 0.02
    py1_r1 = float((yy[tr_r1] == 1).mean()) if tr_r1.sum() >= 20 else 0.05

    p_nb_y0 = r_y0 / (r_y0 + np.maximum(0.3, mu_y0_te))
    pb0 = pr0 * nbinom.cdf(2, r_y0, p_nb_y0) + pr1 * py0_r1
    pb1 = pr0 * (nbinom.cdf(4, r_y0, p_nb_y0) - nbinom.cdf(2, r_y0, p_nb_y0)) + pr1 * py1_r1
    pb2 = np.clip(1.0 - pb0 - pb1, 1e-6, 1.0)
    P3 = np.column_stack([np.clip(pb0, 1e-6, 1.0), np.clip(pb1, 1e-6, 1.0), pb2])
    P3 = P3 / P3.sum(axis=1, keepdims=True)

    return {
        "mu_te": mu_te,
        "r_c": float(r_c),
        "r_y0": float(r_y0),
        "P3_te": P3,
        "n_train": int(tr_mask.sum()),
        "m_c": m_c,
    }


def predict_frozen_v2(
    df: pd.DataFrame,
    feat_cols: list[str] = FEAT_V2_FUND,
    red_cols: list[str] = FEAT_RED_V2,
    cutoff_date: str = HOLDOUT_CUTOFF,
) -> tuple[np.ndarray, np.ndarray, np.ndarray, dict[str, Any]]:
    n = len(df)
    mu_out = np.full(n, np.nan)
    r_out = np.full(n, np.nan)
    p3_out = np.full((n, 3), np.nan)
    tr_mask = (df["dt"] < pd.Timestamp(cutoff_date)).to_numpy() & (df["min_n"].to_numpy(float) >= 8)
    te_mask = (df["dt"] >= pd.Timestamp(cutoff_date)).to_numpy()
    res = fit_and_predict_v2(df, tr_mask, te_mask, feat_cols=feat_cols, red_cols=red_cols)
    mu_out[te_mask] = res["mu_te"]
    r_out[te_mask] = res["r_c"]
    p3_out[te_mask] = res["P3_te"]
    return mu_out, r_out, p3_out, res


def predict_expanding_v2(
    df: pd.DataFrame,
    feat_cols: list[str] = FEAT_V2_FUND,
    red_cols: list[str] = FEAT_RED_V2,
) -> tuple[np.ndarray, np.ndarray, np.ndarray, dict[int, float]]:
    n = len(df)
    mu_out = df["lg_ewma_v2"].to_numpy(float).copy()
    r_out = np.full(n, 30.0)
    p3_out = np.full((n, 3), 1.0 / 3.0)
    r_by_yr: dict[int, float] = {}
    syr = df["season_end_year"].to_numpy(int)
    min_n = df["min_n"].to_numpy(float)
    for yr in sorted(np.unique(syr)):
        tr_mask = (syr < yr) & (min_n >= 8)
        te_mask = syr == yr
        if tr_mask.sum() < 500:
            continue
        res = fit_and_predict_v2(df, tr_mask, te_mask, feat_cols=feat_cols, red_cols=red_cols)
        mu_out[te_mask] = res["mu_te"]
        r_out[te_mask] = res["r_c"]
        p3_out[te_mask] = res["P3_te"]
        r_by_yr[int(yr)] = round(res["r_c"], 2)
    return mu_out, r_out, p3_out, r_by_yr


# ==============================================================================
# 4. Comprehensive Benchmark Helpers (Closing + Opening, Flat + 1/4 Kelly + Cap<=$8 + a*)
# ==============================================================================

def eval_binary_panel_ref(
    df: pd.DataFrame,
    title: str,
    p_col: str,
    mkt_p_col: str = "closing_p0_pow",
    od0_col: str = "closing_ltp_0",
    od1_col: str = "closing_ltp_1",
    ov_col: str = "closing_ov",
) -> dict[str, Any]:
    sub = df[df[p_col].notna() & df[mkt_p_col].notna() & df[od0_col].notna() & df[od1_col].notna()].copy()
    y = sub["won"].to_numpy(float)
    pm = sub[p_col].to_numpy(float)
    pk = sub[mkt_p_col].to_numpy(float)
    o0 = sub[od0_col].to_numpy(float)
    o1 = sub[od1_col].to_numpy(float)
    cids = sub["event_id"].to_numpy()

    lm = base.binary_ll(y, pm)
    lk = base.binary_ll(y, pk)
    bs = base.paired_bootstrap_ci(lm - lk, cluster_ids=cids, n_boot=4000, seed=42)
    verd = base.verdict_label(bs["mean"], bs["ci_lo"], bs["ci_hi"], bs["p_val"])

    blend50 = base.binary_ll(y, 0.5 * pm + 0.5 * pk).mean()
    opt = minimize_scalar(lambda a: float(base.binary_ll(y, a * pm + (1.0 - a) * pk).mean()), bounds=(0.0, 1.0), method="bounded")
    a_star = float(opt.x)
    a_ll = float(opt.fun)

    r3_cap = base.eval_binary_roi(y, pm, pk, o0, o1, cids, edge_thr=0.03, comm=0.02, max_odds=8.0)
    r3_unc = base.eval_binary_roi(y, pm, pk, o0, o1, cids, edge_thr=0.03, comm=0.02, max_odds=1000.0)
    r5_cap = base.eval_binary_roi(y, pm, pk, o0, o1, cids, edge_thr=0.05, comm=0.02, max_odds=8.0)

    print(f"\n--- {title} (matches={sub['event_id'].nunique()}, mkts={len(sub)}, mean_ov={sub[ov_col].mean():.4f}) ---")
    print(
        f"  model_ll={lm.mean():.5f} | mkt_ll={lk.mean():.5f} | delta_ll={bs['mean']:+.5f} "
        f"| 95% CI [{bs['ci_lo']:+.5f}, {bs['ci_hi']:+.5f}] | p_val={bs['p_val']:.4f} | VERDICT={verd}"
    )
    print(
        f"  Blend: 50/50_ll={blend50:.5f} | a*={100.0*a_star:.1f}% (blend_ll={a_ll:.5f}) | "
        f"Over%: Act={100*y.mean():.1f}% Mod={100*pm.mean():.1f}% Mkt={100*pk.mean():.1f}%"
    )
    print(
        f"  ROI (net 2% comm, >=3pp): "
        f"Cap<=$8 n={r3_cap['n_bets']} Flat={r3_cap['roi_pct']:+.2f}% ({r3_cap['units']:+.1f}u, CI [{r3_cap['ci_lo']:+.2f}%, {r3_cap['ci_hi']:+.2f}%], p={r3_cap['p_val']:.4f}) "
        f"1/4K={r3_cap['qk_roi_pct']:+.2f}% | Uncapped Flat={r3_unc['roi_pct']:+.2f}% ({r3_unc['units']:+.1f}u) | >=5pp Cap<=$8 n={r5_cap['n_bets']} Flat={r5_cap['roi_pct']:+.2f}%"
    )
    return {
        "n_matches": int(sub["event_id"].nunique()),
        "n_markets": int(len(sub)),
        "model_ll": float(lm.mean()),
        "market_ll": float(lk.mean()),
        "delta_ll": float(bs["mean"]),
        "ci_lo": float(bs["ci_lo"]),
        "ci_hi": float(bs["ci_hi"]),
        "p_val": float(bs["p_val"]),
        "verdict": verd,
        "blend_50_ll": float(blend50),
        "a_star": a_star,
        "a_star_ll": a_ll,
        "actual_over_pct": float(100.0 * y.mean()),
        "model_over_pct": float(100.0 * pm.mean()),
        "mkt_over_pct": float(100.0 * pk.mean()),
        "roi_cap8_3pp": r3_cap,
        "roi_uncapped_3pp": r3_unc,
        "roi_cap8_5pp": r5_cap,
    }


def eval_3way_roi_full(
    y: np.ndarray,
    pm: np.ndarray,
    pk: np.ndarray,
    odds: np.ndarray,
    cluster_ids: np.ndarray,
    edge_thr: float = 0.03,
    comm: float = 0.02,
    max_odds: float = 8.0,
    kelly_frac: float = 0.25,
    max_stake: float = 0.05,
) -> dict[str, Any]:
    edges = pm - pk
    elig = np.isfinite(odds) & (odds > 1.01) & (odds <= max_odds)
    masked = np.where(elig, edges, -999.0)
    best_j = np.argmax(masked, axis=1)
    best_e = masked[np.arange(len(y)), best_j]
    take = best_e >= edge_thr
    nb = int(take.sum())
    if nb == 0:
        return {"n_bets": 0, "roi_pct": float("nan"), "units": 0.0, "ci_lo": float("nan"), "ci_hi": float("nan"), "p_val": 1.0, "qk_roi_pct": float("nan")}
    od_t = odds[take, best_j[take]]
    pm_t = pm[take, best_j[take]]
    net_od = 1.0 + (1.0 - comm) * (od_t - 1.0)
    won_b = y[take] == best_j[take]
    pnl = np.where(won_b, net_od - 1.0, -1.0)
    bs = base.paired_bootstrap_ci(pnl, cluster_ids=cluster_ids[take], n_boot=4000, seed=42)
    fk = np.clip(kelly_frac * (pm_t * net_od - 1.0) / np.maximum(net_od - 1.0, 1e-6), 0.0, max_stake)
    pnl_k = fk * pnl
    qk_roi = float(100.0 * pnl_k[fk > 0].sum() / fk[fk > 0].sum()) if fk.sum() > 0 else float("nan")
    return {
        "n_bets": nb,
        "roi_pct": float(100.0 * np.mean(pnl)),
        "units": float(np.sum(pnl)),
        "ci_lo": float(100.0 * bs["ci_lo"]),
        "ci_hi": float(100.0 * bs["ci_hi"]),
        "p_val": float(bs["p_val"]),
        "qk_roi_pct": qk_roi,
    }


def eval_3way_panel_ref(
    df: pd.DataFrame,
    title: str,
    pfx: str,
    mkt_cols: tuple[str, str, str] = ("closing_p0_pow", "closing_p1_pow", "closing_p2_pow"),
    od_cols: tuple[str, str, str] = ("closing_ltp_0", "closing_ltp_1", "closing_ltp_2"),
    ov_col: str = "closing_ov",
) -> dict[str, Any]:
    need = [f"{pfx}_b0", f"{pfx}_b1", f"{pfx}_b2", *mkt_cols, *od_cols]
    sub = df.dropna(subset=need).copy()
    y3 = sub["won"].to_numpy(int)
    pm3 = sub[[f"{pfx}_b0", f"{pfx}_b1", f"{pfx}_b2"]].to_numpy(float)
    pk3 = sub[list(mkt_cols)].to_numpy(float)
    od3 = sub[list(od_cols)].to_numpy(float)
    cids = sub["event_id"].to_numpy()

    lm3 = base.multiclass_ll(y3, pm3)
    lk3 = base.multiclass_ll(y3, pk3)
    bs3 = base.paired_bootstrap_ci(lm3 - lk3, cluster_ids=cids, n_boot=4000, seed=42)
    verd3 = base.verdict_label(bs3["mean"], bs3["ci_lo"], bs3["ci_hi"], bs3["p_val"])

    blend50 = float(base.multiclass_ll(y3, 0.5 * pm3 + 0.5 * pk3).mean())
    opt = minimize_scalar(lambda a: float(base.multiclass_ll(y3, a * pm3 + (1.0 - a) * pk3).mean()), bounds=(0.0, 1.0), method="bounded")
    a_star = float(opt.x)
    a_ll = float(opt.fun)

    r3_cap = eval_3way_roi_full(y3, pm3, pk3, od3, cids, edge_thr=0.03, comm=0.02, max_odds=8.0)
    r3_unc = eval_3way_roi_full(y3, pm3, pk3, od3, cids, edge_thr=0.03, comm=0.02, max_odds=1000.0)
    r5_cap = eval_3way_roi_full(y3, pm3, pk3, od3, cids, edge_thr=0.05, comm=0.02, max_odds=8.0)

    print(f"\n--- {title} (n={len(sub)}, mean_ov={sub[ov_col].mean():.4f}) ---")
    print(
        f"  model_ll={lm3.mean():.5f} | mkt_ll={lk3.mean():.5f} | delta_ll={bs3['mean']:+.5f} "
        f"| 95% CI [{bs3['ci_lo']:+.5f}, {bs3['ci_hi']:+.5f}] | p_val={bs3['p_val']:.4f} | VERDICT={verd3}"
    )
    print(
        f"  Blend: 50/50_ll={blend50:.5f} | a*={100.0*a_star:.1f}% (blend_ll={a_ll:.5f}) | "
        f"Actual=({100*(y3==0).mean():.1f}/{100*(y3==1).mean():.1f}/{100*(y3==2).mean():.1f}%) "
        f"Model=({100*pm3[:,0].mean():.1f}/{100*pm3[:,1].mean():.1f}/{100*pm3[:,2].mean():.1f}%) "
        f"Mkt=({100*pk3[:,0].mean():.1f}/{100*pk3[:,1].mean():.1f}/{100*pk3[:,2].mean():.1f}%)"
    )
    print(
        f"  ROI (net 2% comm, >=3pp): "
        f"Cap<=$8 n={r3_cap['n_bets']} Flat={r3_cap['roi_pct']:+.2f}% ({r3_cap['units']:+.1f}u, CI [{r3_cap['ci_lo']:+.2f}%, {r3_cap['ci_hi']:+.2f}%], p={r3_cap['p_val']:.4f}) "
        f"1/4K={r3_cap['qk_roi_pct']:+.2f}% | Uncapped Flat={r3_unc['roi_pct']:+.2f}% ({r3_unc['units']:+.1f}u) | >=5pp Cap<=$8 n={r5_cap['n_bets']} Flat={r5_cap['roi_pct']:+.2f}%"
    )
    return {
        "n_matches": int(len(sub)),
        "model_ll": float(lm3.mean()),
        "market_ll": float(lk3.mean()),
        "delta_ll": float(bs3["mean"]),
        "ci_lo": float(bs3["ci_lo"]),
        "ci_hi": float(bs3["ci_hi"]),
        "p_val": float(bs3["p_val"]),
        "verdict": verd3,
        "blend_50_ll": blend50,
        "a_star": a_star,
        "a_star_ll": a_ll,
        "roi_cap8_3pp": r3_cap,
        "roi_uncapped_3pp": r3_unc,
        "roi_cap8_5pp": r5_cap,
    }


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--reparse", action="store_true")
    args = ap.parse_args()

    bf = load_or_parse_betfair_cards_v2(force=args.reparse)
    fd_raw = load_fd_with_opta_refs(cards_v1.ALL_FD_SEASONS)
    fd = build_causal_v2_features(fd_raw, lg_hl=LG_HL_V2)

    # 1. Baseline v1 (exact eval_cards_kalman_betfair.py: GB-only ref, lg_hl=100, L2=200)
    mu_v1_frz, r_v1_frz, p3_v1_frz, _ = cards_v1.predict_frozen_holdout(fd, cards_v1.FEAT_CARDS, HOLDOUT_CUTOFF)
    mu_v1_exp, r_v1_exp, p3_v1_exp, _ = cards_v1.predict_expanding_walkforward(fd, cards_v1.FEAT_CARDS)

    # 2. Locked Cards v2 (Pure Fundamentals: 10-League Opta Ref EB + 2H Yellow + Kalman + H2H)
    mu_v2_frz, r_v2_frz, p3_v2_frz, info_frz = predict_frozen_v2(fd, FEAT_V2_FUND, FEAT_RED_V2, HOLDOUT_CUTOFF)
    mu_v2_exp, r_v2_exp, p3_v2_exp, r_v2_map = predict_expanding_v2(fd, FEAT_V2_FUND, FEAT_RED_V2)

    # 3. Ablation: Cards v2 No-Referee
    mu_nr_frz, r_nr_frz, p3_nr_frz, _ = predict_frozen_v2(fd, FEAT_V2_NOREF, ["ktot_c", "ktot_f", "abs_elo_diff", "szn_prog"], HOLDOUT_CUTOFF)

    # 4. Secondary Diagnostic Arm: Market-Anchored (+ 1X2 & O/U 2.5 Goals odds, ZERO card odds)
    mu_mk_frz, r_mk_frz, p3_mk_frz, _ = predict_frozen_v2(fd, FEAT_V2_MKT, FEAT_RED_V2, HOLDOUT_CUTOFF)
    mu_mk_exp, r_mk_exp, p3_mk_exp, _ = predict_expanding_v2(fd, FEAT_V2_MKT, FEAT_RED_V2)

    for tag, mu_a, r_a, p3_a in [
        ("v1frz", mu_v1_frz, r_v1_frz, p3_v1_frz),
        ("v1exp", mu_v1_exp, r_v1_exp, p3_v1_exp),
        ("v2frz", mu_v2_frz, r_v2_frz, p3_v2_frz),
        ("v2exp", mu_v2_exp, r_v2_exp, p3_v2_exp),
        ("nrfrz", mu_nr_frz, r_nr_frz, p3_nr_frz),
        ("mkfrz", mu_mk_frz, r_mk_frz, p3_mk_frz),
        ("mkexp", mu_mk_exp, r_mk_exp, p3_mk_exp),
    ]:
        fd[f"mu_{tag}"] = mu_a
        fd[f"r_{tag}"] = r_a
        for j in range(3):
            fd[f"p3_{tag}_{j}"] = p3_a[:, j]

    print(f"\nFrozen <{HOLDOUT_CUTOFF} Cards v2 fit: n_train={info_frz['n_train']} | r_cards={info_frz['r_c']:.2f}, r_y0={info_frz['r_y0']:.2f}")
    print(f"Expanding-season MLE NB r_cards by season_end_year: {r_v2_map}")
    print("Frozen <2025-07-01 standardized NB-GLM weights (Cards v2 Pure Fundamentals):")
    for c, w in zip(FEAT_V2_FUND, info_frz["m_c"]["w"]):
        print(f"  {c:14s}: {w:+.4f}")

    # FD Count Holdout Check (all 5 Betfair countries, >= 2025-07-01, min_n >= 10)
    fd_h = fd[(fd["dt"] >= pd.Timestamp(HOLDOUT_CUTOFF)) & (fd["cc"].isin(cards_v1.COUNTRIES)) & (fd["min_n"] >= 10)].copy()
    print(f"\n=== FD UNTOUCHED HOLDOUT COUNT CHECK (>= {HOLDOUT_CUTOFF}, 5 countries, n={len(fd_h)}) ===")
    fd_cnt_summary: dict[str, Any] = {}
    for lbl, mc, rc in [
        ("v1 Baseline (GB-only ref)", "mu_v1frz", "r_v1frz"),
        ("v2 No-Referee Ablation", "mu_nrfrz", "r_nrfrz"),
        ("v2 Frozen (Pure Fundamentals + Opta Refs)", "mu_v2frz", "r_v2frz"),
        ("v2 Expanding (<season, Pure Fundamentals)", "mu_v2exp", "r_v2exp"),
        ("v2 Market-Anchored (+1X2/OU2.5)", "mu_mkfrz", "r_mkfrz"),
    ]:
        def _stats(g: pd.DataFrame) -> tuple[float, float, float]:
            y = g["tot_cards"].to_numpy(float)
            mu = np.maximum(0.3, g[mc].to_numpy(float))
            rv = g[rc].to_numpy(float)
            nll = -float(np.mean(nbinom.logpmf(y, rv, rv / (rv + mu))))
            slp = float(np.cov(mu, y)[0, 1] / max(1e-9, np.var(mu)))
            bias = float(np.mean(mu - y))
            return nll, slp, bias
        nll_all, slp_all, b_all = _stats(fd_h)
        nll_gb, _, _ = _stats(fd_h[fd_h["cc"] == "GB"])
        nll_ngb, _, _ = _stats(fd_h[fd_h["cc"] != "GB"])
        print(f"  {lbl:43s}: NLL={nll_all:.5f} (GB={nll_gb:.5f} nonGB={nll_ngb:.5f}) | slp={slp_all:.3f} | bias={b_all:+.3f}")
        fd_cnt_summary[lbl] = {"nll_all": nll_all, "nll_gb": nll_gb, "nll_ngb": nll_ngb, "slope": slp_all, "bias": b_all}

    # Outcome-blind match to Betfair
    m, settle_stats = cards_v1.match_betfair_cards_to_fd(bf, fd)
    m = m[(m["won"].notna()) & (m["closing_ov"].between(0.98, 1.10)) & (m["min_n"] >= 10)].copy()

    for tag in ("v1exp", "v2exp", "mkexp"):
        cards_v1.add_card_probs(m, f"mu_{tag}", f"r_{tag}", (f"p3_{tag}_0", f"p3_{tag}_1", f"p3_{tag}_2"), f"p_{tag}")

    hold = m[m["bf_date"] >= HOLDOUT_CUTOFF].copy()
    for tag in ("v1frz", "v2frz", "nrfrz", "mkfrz"):
        cards_v1.add_card_probs(hold, f"mu_{tag}", f"r_{tag}", (f"p3_{tag}_0", f"p3_{tag}_1", f"p3_{tag}_2"), f"p_{tag}")

    hold_bin = hold[hold["market_type"].isin(["OVER_UNDER_25_CARDS", "OVER_UNDER_35_CARDS"])].copy()
    hold_25 = hold_bin[hold_bin["market_type"] == "OVER_UNDER_25_CARDS"].copy()
    hold_35 = hold_bin[hold_bin["market_type"] == "OVER_UNDER_35_CARDS"].copy()
    hold_tri = hold[hold["market_type"] == "BOOKING_ODDS"].copy()

    full_bin = m[m["market_type"].isin(["OVER_UNDER_25_CARDS", "OVER_UNDER_35_CARDS"])].copy()
    full_25 = full_bin[full_bin["market_type"] == "OVER_UNDER_25_CARDS"].copy()
    full_35 = full_bin[full_bin["market_type"] == "OVER_UNDER_35_CARDS"].copy()
    full_tri = m[m["market_type"] == "BOOKING_ODDS"].copy()

    print("\n================================================================================")
    print(f"HEADLINE ONE-SHOT UNTOUCHED HOLDOUT (>= {HOLDOUT_CUTOFF}: 2025-26 + 2026-27)")
    print(f"  Matches={hold['event_id'].nunique()} | Binary O/U={len(hold_bin)} (2.5={len(hold_25)}, 3.5={len(hold_35)}) | 3-Way BOOKING_ODDS={len(hold_tri)}")
    print(f"  Date span: {hold['bf_date'].min()} .. {hold['bf_date'].max()}")
    print("================================================================================")

    summary: dict[str, Any] = {
        "holdout_cutoff": HOLDOUT_CUTOFF,
        "holdout_span": [str(hold["bf_date"].min()), str(hold["bf_date"].max())],
        "holdout_unique_matches": int(hold["event_id"].nunique()),
        "holdout_binary_markets": int(len(hold_bin)),
        "holdout_3way_markets": int(len(hold_tri)),
        "frozen_r_cards": round(float(info_frz["r_c"]), 3),
        "expanding_r_by_yr": r_v2_map,
        "fd_holdout_count_check": fd_cnt_summary,
        "settlement_verification": settle_stats,
    }

    # --- HOLDOUT VS BETFAIR CLOSING ---
    summary["holdout_v2_frz_close_pooled"] = eval_binary_panel_ref(hold_bin, "HOLDOUT vs CLOSING | POOLED BINARY O/U 2.5+3.5 | Cards v2 (FROZEN)", "p_v2frz_over")
    summary["holdout_v2_frz_close_ou25"] = eval_binary_panel_ref(hold_25, "HOLDOUT vs CLOSING | O/U 2.5 CARDS | Cards v2 (FROZEN)", "p_v2frz_over")
    summary["holdout_v2_frz_close_ou35"] = eval_binary_panel_ref(hold_35, "HOLDOUT vs CLOSING | O/U 3.5 CARDS | Cards v2 (FROZEN)", "p_v2frz_over")
    summary["holdout_v2_frz_close_3way"] = eval_3way_panel_ref(hold_tri, "HOLDOUT vs CLOSING | 3-WAY BOOKING_ODDS | Cards v2 (FROZEN)", "p_v2frz")

    # --- HOLDOUT VS BETFAIR OPENING ---
    summary["holdout_v2_frz_open_pooled"] = eval_binary_panel_ref(
        hold_bin, "HOLDOUT vs OPENING | POOLED BINARY O/U 2.5+3.5 | Cards v2 (FROZEN)", "p_v2frz_over",
        mkt_p_col="open_bal_p0_pow", od0_col="open_bal_ltp_0", od1_col="open_bal_ltp_1", ov_col="open_bal_ov",
    )
    summary["holdout_v2_frz_open_3way"] = eval_3way_panel_ref(
        hold_tri, "HOLDOUT vs OPENING | 3-WAY BOOKING_ODDS | Cards v2 (FROZEN)", "p_v2frz",
        mkt_cols=("open_bal_p0_pow", "open_bal_p1_pow", "open_bal_p2_pow"),
        od_cols=("open_bal_ltp_0", "open_bal_ltp_1", "open_bal_ltp_2"),
        ov_col="open_bal_ov",
    )

    # --- HOLDOUT COMPARISONS: v1 BASELINE, NO-REF, EXPANDING, MARKET-ANCHORED ---
    summary["holdout_v1_frz_close_pooled"] = eval_binary_panel_ref(hold_bin, "HOLDOUT vs CLOSING | POOLED BINARY | v1 Baseline (GB-only ref)", "p_v1frz_over")
    summary["holdout_v1_frz_close_3way"] = eval_3way_panel_ref(hold_tri, "HOLDOUT vs CLOSING | 3-WAY BOOKING_ODDS | v1 Baseline (GB-only ref)", "p_v1frz")
    summary["holdout_nr_frz_close_pooled"] = eval_binary_panel_ref(hold_bin, "HOLDOUT vs CLOSING | POOLED BINARY | v2 No-Referee Ablation", "p_nrfrz_over")
    summary["holdout_v2_exp_close_pooled"] = eval_binary_panel_ref(hold_bin, "HOLDOUT vs CLOSING | POOLED BINARY | Cards v2 (Expanding <season)", "p_v2exp_over")
    summary["holdout_mk_frz_close_pooled"] = eval_binary_panel_ref(hold_bin, "HOLDOUT vs CLOSING | POOLED BINARY | v2 Market-Anchored (+1X2/OU2.5)", "p_mkfrz_over")
    summary["holdout_mk_frz_close_3way"] = eval_3way_panel_ref(hold_tri, "HOLDOUT vs CLOSING | 3-WAY BOOKING_ODDS | v2 Market-Anchored (+1X2/OU2.5)", "p_mkfrz")

    # Head-to-head paired bootstrap: Cards v2 vs Cards v1 on Holdout!
    yb = hold_bin["won"].to_numpy(float)
    dl_bin_h2h = base.binary_ll(yb, hold_bin["p_v2frz_over"].to_numpy(float)) - base.binary_ll(yb, hold_bin["p_v1frz_over"].to_numpy(float))
    bs_bin_h2h = base.paired_bootstrap_ci(dl_bin_h2h, hold_bin["event_id"].to_numpy(), n_boot=4000, seed=42)
    yt = hold_tri["won"].to_numpy(int)
    dl_tri_h2h = base.multiclass_ll(yt, hold_tri[["p_v2frz_b0", "p_v2frz_b1", "p_v2frz_b2"]].to_numpy(float)) - base.multiclass_ll(yt, hold_tri[["p_v1frz_b0", "p_v1frz_b1", "p_v1frz_b2"]].to_numpy(float))
    bs_tri_h2h = base.paired_bootstrap_ci(dl_tri_h2h, hold_tri["event_id"].to_numpy(), n_boot=4000, seed=42)
    print("\n--- HEAD-TO-HEAD HOLDOUT PAIRWISE: Cards v2 (Frozen) vs Cards v1 (Frozen) ---")
    print(f"  Binary O/U (n={len(hold_bin)}): delta_ll(v2-v1) = {bs_bin_h2h['mean']:+.5f} | 95% CI [{bs_bin_h2h['ci_lo']:+.5f}, {bs_bin_h2h['ci_hi']:+.5f}] | p_val={bs_bin_h2h['p_val']:.4f}")
    print(f"  3-Way BOOKING_ODDS (n={len(hold_tri)}): delta_ll(v2-v1) = {bs_tri_h2h['mean']:+.5f} | 95% CI [{bs_tri_h2h['ci_lo']:+.5f}, {bs_tri_h2h['ci_hi']:+.5f}] | p_val={bs_tri_h2h['p_val']:.4f}")
    summary["holdout_h2h_v2_vs_v1_bin"] = bs_bin_h2h
    summary["holdout_h2h_v2_vs_v1_3way"] = bs_tri_h2h

    # League breakdown on Holdout (Binary & 3-Way, v2 vs v1 vs Closing)
    print("\n--- HOLDOUT League Breakdown: Binary O/U 2.5+3.5 (Cards v2 Frozen vs v1 vs Closing) ---")
    for lg, g in hold_bin.groupby("league"):
        if len(g) < 15:
            continue
        yl = g["won"].to_numpy(float)
        l2 = base.binary_ll(yl, g["p_v2frz_over"].to_numpy(float)).mean()
        l1 = base.binary_ll(yl, g["p_v1frz_over"].to_numpy(float)).mean()
        lk = base.binary_ll(yl, g["closing_p0_pow"].to_numpy(float)).mean()
        print(f"  {lg:4s} (n={len(g):3d}): v2LL={l2:.5f} v1LL={l1:.5f} ClsLL={lk:.5f} | v2-Cls={l2-lk:+.5f} | v2-v1={l2-l1:+.5f}")

    print("\n--- HOLDOUT League Breakdown: 3-Way BOOKING_ODDS (Cards v2 Frozen vs v1 vs Closing) ---")
    for lg, g in hold_tri.groupby("league"):
        if len(g) < 15:
            continue
        yl = g["won"].to_numpy(int)
        l2 = base.multiclass_ll(yl, g[["p_v2frz_b0", "p_v2frz_b1", "p_v2frz_b2"]].to_numpy(float)).mean()
        l1 = base.multiclass_ll(yl, g[["p_v1frz_b0", "p_v1frz_b1", "p_v1frz_b2"]].to_numpy(float)).mean()
        lk = base.multiclass_ll(yl, g[["closing_p0_pow", "closing_p1_pow", "closing_p2_pow"]].to_numpy(float)).mean()
        print(f"  {lg:4s} (n={len(g):3d}): v2LL={l2:.5f} v1LL={l1:.5f} ClsLL={lk:.5f} | v2-Cls={l2-lk:+.5f} | v2-v1={l2-l1:+.5f}")

    # --- FULL 2024-26 EXPANDING SEASON-BY-SEASON WALK-FORWARD ---
    print("\n================================================================================")
    print("FULL 2024-26 EXPANDING SEASON-BY-SEASON WALK-FORWARD (All 4 Seasons, Strictly < season)")
    print(f"  Matches={m['event_id'].nunique()} | Binary O/U={len(full_bin)} (2.5={len(full_25)}, 3.5={len(full_35)}) | 3-Way={len(full_tri)}")
    print("================================================================================")
    summary["full_wf_v2_close_pooled"] = eval_binary_panel_ref(full_bin, "FULL 2024-26 WF vs CLOSING | POOLED BINARY O/U 2.5+3.5 | Cards v2", "p_v2exp_over")
    summary["full_wf_v2_close_ou25"] = eval_binary_panel_ref(full_25, "FULL 2024-26 WF vs CLOSING | O/U 2.5 CARDS | Cards v2", "p_v2exp_over")
    summary["full_wf_v2_close_ou35"] = eval_binary_panel_ref(full_35, "FULL 2024-26 WF vs CLOSING | O/U 3.5 CARDS | Cards v2", "p_v2exp_over")
    summary["full_wf_v2_close_3way"] = eval_3way_panel_ref(full_tri, "FULL 2024-26 WF vs CLOSING | 3-WAY BOOKING_ODDS | Cards v2", "p_v2exp")
    summary["full_wf_v2_open_pooled"] = eval_binary_panel_ref(
        full_bin, "FULL 2024-26 WF vs OPENING | POOLED BINARY O/U 2.5+3.5 | Cards v2", "p_v2exp_over",
        mkt_p_col="open_bal_p0_pow", od0_col="open_bal_ltp_0", od1_col="open_bal_ltp_1", ov_col="open_bal_ov",
    )
    summary["full_wf_v2_open_3way"] = eval_3way_panel_ref(
        full_tri, "FULL 2024-26 WF vs OPENING | 3-WAY BOOKING_ODDS | Cards v2", "p_v2exp",
        mkt_cols=("open_bal_p0_pow", "open_bal_p1_pow", "open_bal_p2_pow"),
        od_cols=("open_bal_ltp_0", "open_bal_ltp_1", "open_bal_ltp_2"),
        ov_col="open_bal_ov",
    )

    OUT_SUMMARY_JSON.write_text(json.dumps(summary, indent=2), encoding="utf-8")
    print(f"\nSaved Cards v2 holdout benchmark summary JSON -> {OUT_SUMMARY_JSON}", flush=True)


if __name__ == "__main__":
    main()
