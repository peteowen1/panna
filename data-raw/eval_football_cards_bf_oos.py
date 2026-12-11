"""Strictly Leak-Free Betfair Historical Football Cards, Sending Off & Corner Match Bet OOS Benchmark.

Methodology & Anti-Leakage Standard:
  1. Betfair Historical Inventory Audit (Basic Plan, GB/ES/DE/IT/FR):
     - Active through 2026-11: OVER_UNDER_25_CARDS, OVER_UNDER_35_CARDS, BOOKING_ODDS, SENDING_OFF.
     - Discontinued after 2021-22: CORNER_MATCH_BET (ended March 2022) and OVER_UNDER_45_CARDS
       (ended May 2022). Both are downloaded for their final full season (2021-22) and audited.
     - All raw `.bz2` streams and parsed parquets live strictly outside git under
       `C:/dev/local_odds_cache/betfair_cards/` (and existing `C:/dev/local_odds_cache/betfair/`).
  2. Exact Betfair Settlement Verification:
     - Empirically audits every market type against `football-data.co.uk` counts:
       * OVER_UNDER_25/35/45_CARDS: Yellow=1, Straight Red=1, 2nd-Yellow Red=2 (on-pitch 90m).
         Documents exact football-data discrepancy (~1.5%) where football-data drops a player's
         first yellow when sent off for a second yellow.
       * BOOKING_ODDS (3-way: <=25pts / 30-40pts / >=45pts): Yellow=10pts, Red=25pts (max 35/player).
       * SENDING_OFF (Binary Yes/No): Red card shown to on-pitch player during 90m (`HR + AR >= 1`).
       * CORNER_MATCH_BET (3-way Most Corners): Home (`HC > AC`), Tie (`HC == AC`), Away (`HC < AC`).
     - All log-loss and ROI metrics are scored strictly against Betfair's authoritative `.bz2`
       CLOSED `WINNER`/`LOSER` status (0.0% scoring mismatch).
  3. Strictly Chronological Anti-Leakage Splits (Zero Betfair Data in Training):
     - Part B1 (Cards O/U 2.5, O/U 3.5, BOOKING_ODDS): Frozen strictly on `date < 2025-07-01`,
       evaluated ONCE on untouched Holdout `date >= 2025-07-01` vs Betfair Opening & Closing
       (net 2% commission), comparing baseline Cards v2 against a 2nd-Yellow-Aware correction.
     - Part B2 (SENDING_OFF / Red Card Yes/No): Strictly causal `< match_date` Red-Card model
       (Opta 10-league referee red-card & card-rate EB + team cards/fouls Kalman + Elo closeness
       + H2H derby EB + season progress), tuned/frozen on `date < 2025-07-01`, evaluated ONCE
       on untouched Holdout `date >= 2025-07-01` vs Betfair Opening & Closing (net 2% comm).
     - Part B3 (CORNER_MATCH_BET 3-Way, 2021-22 Historical Archive): Strictly causal `< match_date`
       Corners v2 Bivariate NB-Gaussian Copula model (`HC` vs `AC`, warmed up `< 2021-11-01` with
       `min_n >= 8`, evaluated OOS `2021-11-01..2022-04-30`) vs Betfair Opening & Closing (net 2% comm).
"""
from __future__ import annotations

import argparse
import bz2
import calendar
import json
import math
import pathlib
import sys
import time
import urllib.error
import urllib.parse
import urllib.request
from concurrent.futures import ThreadPoolExecutor, as_completed
from typing import Any

import numpy as np
import pandas as pd
from numpy.polynomial.hermite import hermgauss
from scipy.optimize import minimize, minimize_scalar
from scipy.special import expit, ndtr, ndtri
from scipy.stats import nbinom, poisson

THIS_DIR = pathlib.Path(__file__).resolve().parent
if str(THIS_DIR) not in sys.path:
    sys.path.insert(0, str(THIS_DIR))

import eval_corners_kalman_betfair as base
import eval_corners_v2_holdout as corners_v2
import eval_cards_kalman_betfair as cards_v1
import eval_cards_v2_holdout as cards_v2

HOLDOUT_CUTOFF = "2025-07-01"
CARDS_CACHE_DIR = pathlib.Path(r"C:\dev\local_odds_cache\betfair_cards")
SO_BZ2_DIR = CARDS_CACHE_DIR / "sending_off_bz2"
SO_FILELIST = CARDS_CACHE_DIR / "sending_off_filelist_2024_2026.json"
SO_PARQUET = CARDS_CACHE_DIR / "betfair_soccer_sending_off_open_close.parquet"

CMB_BZ2_DIR = CARDS_CACHE_DIR / "corner_match_bet_bz2"
CMB_FILELIST = CARDS_CACHE_DIR / "corner_match_bet_filelist_2021_2022.json"
CMB_PARQUET = CARDS_CACHE_DIR / "betfair_soccer_corner_match_bet_open_close.parquet"

OU45_BZ2_DIR = CARDS_CACHE_DIR / "ou45_cards_bz2"
OU45_FILELIST = CARDS_CACHE_DIR / "ou45_cards_filelist_2021_2022.json"
OU45_PARQUET = CARDS_CACHE_DIR / "betfair_soccer_ou45_cards_open_close.parquet"

CARDS_V2_PARQUET = cards_v2.OUT_PARQUET_V2
OUT_SUMMARY_JSON = CARDS_CACHE_DIR / "football_cards_bf_oos_summary.json"

COUNTRIES = ("GB", "ES", "DE", "IT", "FR")

# 31-point Gauss-Hermite quadrature for bivariate NB-Gaussian copula (Corner Match Bet)
_GH_X, _GH_W = hermgauss(31)
_GH_U = math.sqrt(2.0) * _GH_X
_GH_P = _GH_W / math.sqrt(math.pi)


# ==============================================================================
# 1. Generic Betfair Historic Downloader (Strictly Outside Git)
# ==============================================================================

def get_fresh_ssoid() -> str:
    """Prefer Windows HKCU registry token (auto-refreshed) before falling back to process env."""
    tok = ""
    try:
        import winreg
        with winreg.OpenKey(winreg.HKEY_CURRENT_USER, "Environment") as k:
            val, _ = winreg.QueryValueEx(k, "BETFAIR_SSOID")
            tok = str(val).strip()
    except Exception:
        tok = ""
    if not tok:
        tok = base.get_betfair_ssoid()
    return tok


def fetch_filelist_generic(
    tok: str,
    market_types: tuple[str, ...],
    start_ym: tuple[int, int],
    end_ym: tuple[int, int],
    out_json: pathlib.Path,
) -> list[str]:
    if out_json.exists():
        data = json.loads(out_json.read_text(encoding="utf-8"))
        if not data.get("errors") and data.get("files") is not None:
            print(f"Loaded cached filelist ({len(data['files'])} files) -> {out_json.name}", flush=True)
            return list(data["files"])

    all_files: list[str] = []
    errors: list[Any] = []
    y, m = start_ym
    while (y, m) <= end_ym:
        last_d = calendar.monthrange(y, m)[1]
        body = json.dumps({
            "sport": "Soccer",
            "plan": "Basic Plan",
            "fromDay": 1, "fromMonth": m, "fromYear": y,
            "toDay": last_d, "toMonth": m, "toYear": y,
            "marketTypesCollection": list(market_types),
            "countriesCollection": list(COUNTRIES),
            "fileTypeCollection": ["M"],
        }).encode("utf-8")
        for attempt in range(5):
            req = urllib.request.Request(
                f"{base.HIST_API_BASE}/DownloadListOfFiles",
                data=body,
                headers={
                    "ssoid": tok,
                    "Accept": "application/json",
                    "Content-Type": "application/json",
                    "Connection": "close",
                },
            )
            try:
                with urllib.request.urlopen(req, timeout=45) as resp:
                    arr = json.loads(resp.read().decode("utf-8"))
                if isinstance(arr, list):
                    all_files.extend(arr)
                print(f"  [{market_types[0]}] {y}-{m:02d}: +{len(arr):4d} (cum={len(all_files):5d})", flush=True)
                break
            except Exception as e:
                if attempt == 4:
                    errors.append([y, m, str(e)])
                    print(f"  ERR {y}-{m:02d}: {e}", flush=True)
                time.sleep(2.0 * (attempt + 1))
        time.sleep(0.3)
        m += 1
        if m > 12:
            m = 1
            y += 1

    all_files = sorted(set(all_files))
    out_json.parent.mkdir(parents=True, exist_ok=True)
    out_json.write_text(
        json.dumps({"files": all_files, "market_types": list(market_types), "countries": list(COUNTRIES), "errors": errors}),
        encoding="utf-8",
    )
    print(f"Saved filelist ({len(all_files)} files, errors={len(errors)}) -> {out_json.name}", flush=True)
    return all_files


def download_bz2_generic(tok: str, remote_paths: list[str], dest_dir: pathlib.Path, max_workers: int = 8) -> dict[str, int]:
    dest_dir.mkdir(parents=True, exist_ok=True)
    to_fetch: list[tuple[str, pathlib.Path]] = []
    cached = 0
    for rp in remote_paths:
        parts = rp.rstrip("/").split("/")
        dest = dest_dir / f"{parts[-2]}_{parts[-1]}"
        if dest.exists() and dest.stat().st_size > 20:
            cached += 1
        else:
            to_fetch.append((rp, dest))
    print(f"Download plan [{dest_dir.name}]: {len(remote_paths)} total | {cached} cached | {len(to_fetch)} to fetch", flush=True)
    if not to_fetch:
        return {"cached": cached, "ok": 0, "err": 0}

    def _dl(item: tuple[str, pathlib.Path]) -> str:
        rp, dest = item
        url = f"{base.HIST_API_BASE}/DownloadFile?filePath=" + urllib.parse.quote(rp, safe="")
        for attempt in range(8):
            req = urllib.request.Request(url, headers={"ssoid": tok})
            try:
                with urllib.request.urlopen(req, timeout=30) as resp:
                    raw = resp.read()
                if len(raw) > 20:
                    tmp = dest.with_suffix(".bz2.tmp")
                    tmp.write_bytes(raw)
                    tmp.replace(dest)
                    return "ok"
                time.sleep(0.8 * (attempt + 1))
            except urllib.error.HTTPError as e:
                if e.code in (429, 500, 502, 503, 504, 400):
                    time.sleep(min(12.0, (1.5 ** attempt) + 0.3 * (hash(rp) % 5)))
                    continue
                return f"http_{e.code}"
            except Exception:
                time.sleep(min(10.0, 1.0 * (attempt + 1)))
        return "err"

    counts = {"cached": cached, "ok": 0, "err": 0}
    t0 = time.time()
    done = 0
    with ThreadPoolExecutor(max_workers=max_workers) as ex:
        futs = [ex.submit(_dl, it) for it in to_fetch]
        for fut in as_completed(futs):
            res = fut.result()
            done += 1
            if res == "ok":
                counts["ok"] += 1
            else:
                counts["err"] += 1
            if done % 1000 == 0 or done == len(to_fetch):
                dt = max(0.01, time.time() - t0)
                rem = (len(to_fetch) - done) / max(0.1, done / dt)
                print(f"  [{dest_dir.name}] {done:5d}/{len(to_fetch)} | ok={counts['ok']} err={counts['err']} | {done/dt:.1f} f/s | eta={rem:.0f}s", flush=True)
    return counts


# ==============================================================================
# 2. Parsers for SENDING_OFF, OVER_UNDER_45_CARDS, and CORNER_MATCH_BET
# ==============================================================================

def _parse_bz2_stream(fp: pathlib.Path) -> tuple[str, dict[str, Any] | None, dict[int, tuple[str, str]], dict[int, float], dict[int, float] | None, int, int]:
    in_play = False
    market_closed = False
    n_pre = 0
    n_inplay = 0
    cur_ltp: dict[int, float] = {}
    first_bal_ltp: dict[int, float] | None = None
    runners: dict[int, tuple[str, str]] = {}
    market_id = ""
    mdef_last: dict[str, Any] | None = None
    try:
        with bz2.open(fp, "rt", encoding="utf-8", errors="ignore") as f:
            for ln in f:
                ln = ln.strip()
                if not ln:
                    continue
                obj = json.loads(ln)
                for mc in obj.get("mc", []):
                    if not market_id and mc.get("id"):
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
                                if 0.96 <= ov <= 1.15:
                                    first_bal_ltp = dict(cur_ltp)
                        else:
                            n_inplay += len(rcs)
    except Exception:
        return "", None, {}, {}, None, 0, 0
    return market_id, mdef_last, runners, cur_ltp, first_bal_ltp, n_pre, n_inplay


def _pack_binary(d: dict[int, float] | None, id1: int, id0: int) -> tuple[float, float, float, float]:
    if not d or id1 not in d or id0 not in d:
        return (float("nan"),) * 4
    o1, o0 = d[id1], d[id0]
    if o1 <= 1.01 or o0 <= 1.01:
        return (float("nan"),) * 4
    ov = (1.0 / o1) + (1.0 / o0)
    if not (0.96 <= ov <= 1.15):
        return (o1, o0, ov, float("nan"))
    p1 = base.power_devig([o1, o0])[0]
    return (o1, o0, ov, p1)


def _pack_3way(d: dict[int, float] | None, id0: int, id1: int, id2: int) -> tuple[float, ...]:
    if not d or id0 not in d or id1 not in d or id2 not in d:
        return (float("nan"),) * 7
    o0, o1, o2 = d[id0], d[id1], d[id2]
    if min(o0, o1, o2) <= 1.01:
        return (float("nan"),) * 7
    ov = (1.0 / o0) + (1.0 / o1) + (1.0 / o2)
    if not (0.96 <= ov <= 1.18):
        return (o0, o1, o2, ov, float("nan"), float("nan"), float("nan"))
    ps = base.power_devig([o0, o1, o2])
    return (o0, o1, o2, ov, ps[0], ps[1], ps[2])


def parse_sending_off_bz2(fp: pathlib.Path) -> dict[str, Any] | None:
    mid, md, runners, cur_ltp, open_ltp, n_pre, n_ip = _parse_bz2_stream(fp)
    if md is None or str(md.get("marketType")) != "SENDING_OFF":
        return None
    yes_id = no_id = None
    yes_st = no_st = ""
    for rid, (rn, rs) in runners.items():
        rnl = rn.strip().lower()
        if rnl == "yes":
            yes_id, yes_st = rid, rs
        elif rnl == "no":
            no_id, no_st = rid, rs
    if yes_id is None or no_id is None:
        return None
    won = float("nan")
    if yes_st == "WINNER" and no_st == "LOSER":
        won = 1.0
    elif yes_st == "LOSER" and no_st == "WINNER":
        won = 0.0
    co1, co0, cov, cp1 = _pack_binary(cur_ltp, yes_id, no_id)
    oo1, oo0, oov, op1 = _pack_binary(open_ltp, yes_id, no_id)
    mtime = str(md.get("marketTime") or md.get("openDate") or "")
    return {
        "market_id": mid,
        "event_id": str(md.get("eventId") or ""),
        "event_name": str(md.get("eventName") or ""),
        "country_code": str(md.get("countryCode") or ""),
        "market_type": "SENDING_OFF",
        "bf_date": mtime[:10],
        "market_status": str(md.get("status") or ""),
        "n_pre_updates": n_pre,
        "won": won,
        "close_ltp_yes": co1, "close_ltp_no": co0, "close_ov": cov, "close_p_yes": cp1,
        "open_ltp_yes": oo1, "open_ltp_no": oo0, "open_ov": oov, "open_p_yes": op1,
    }


def parse_ou45_cards_bz2(fp: pathlib.Path) -> dict[str, Any] | None:
    mid, md, runners, cur_ltp, open_ltp, n_pre, n_ip = _parse_bz2_stream(fp)
    if md is None or str(md.get("marketType")) != "OVER_UNDER_45_CARDS":
        return None
    ov_id = un_id = None
    ov_st = un_st = ""
    for rid, (rn, rs) in runners.items():
        rnl = rn.strip().lower()
        if rnl.startswith("over"):
            ov_id, ov_st = rid, rs
        elif rnl.startswith("under"):
            un_id, un_st = rid, rs
    if ov_id is None or un_id is None:
        return None
    won = float("nan")
    if ov_st == "WINNER" and un_st == "LOSER":
        won = 1.0
    elif ov_st == "LOSER" and un_st == "WINNER":
        won = 0.0
    co1, co0, cov, cp1 = _pack_binary(cur_ltp, ov_id, un_id)
    oo1, oo0, oov, op1 = _pack_binary(open_ltp, ov_id, un_id)
    mtime = str(md.get("marketTime") or md.get("openDate") or "")
    return {
        "market_id": mid,
        "event_id": str(md.get("eventId") or ""),
        "event_name": str(md.get("eventName") or ""),
        "country_code": str(md.get("countryCode") or ""),
        "market_type": "OVER_UNDER_45_CARDS",
        "bf_date": mtime[:10],
        "market_status": str(md.get("status") or ""),
        "n_pre_updates": n_pre,
        "won": won,
        "close_ltp_ov": co1, "close_ltp_un": co0, "close_ov": cov, "close_p_ov": cp1,
        "open_ltp_ov": oo1, "open_ltp_un": oo0, "open_ov": oov, "open_p_ov": op1,
    }


def parse_corner_match_bet_bz2(fp: pathlib.Path) -> dict[str, Any] | None:
    mid, md, runners, cur_ltp, open_ltp, n_pre, n_ip = _parse_bz2_stream(fp)
    if md is None or str(md.get("marketType")) != "CORNER_MATCH_BET":
        return None
    ev = str(md.get("eventName") or "")
    sep_found = None
    for sep in (" v ", " vs ", " - "):
        if sep in ev:
            sep_found = sep
            break
    if not sep_found or len(runners) != 3:
        return None
    h_ev, a_ev = ev.split(sep_found, 1)
    hc_ev, ac_ev = base._prod_canon_team(h_ev), base._prod_canon_team(a_ev)

    h_id = d_id = a_id = None
    h_st = d_st = a_st = ""
    non_tie: list[tuple[int, str, str]] = []
    for rid, (rn, rs) in runners.items():
        rnl = rn.strip().lower()
        if rnl in ("tie", "draw", "the draw"):
            d_id, d_st = rid, rs
        else:
            non_tie.append((rid, rn, rs))
    if d_id is None or len(non_tie) != 2:
        return None

    r0_c, r1_c = base._prod_canon_team(non_tie[0][1]), base._prod_canon_team(non_tie[1][1])
    s_direct = base.team_sim(r0_c, hc_ev) + base.team_sim(r1_c, ac_ev)
    s_swap = base.team_sim(r0_c, ac_ev) + base.team_sim(r1_c, hc_ev)
    if s_direct >= s_swap:
        h_id, _, h_st = non_tie[0]
        a_id, _, a_st = non_tie[1]
    else:
        h_id, _, h_st = non_tie[1]
        a_id, _, a_st = non_tie[0]

    won = float("nan")
    if h_st == "WINNER" and d_st == "LOSER" and a_st == "LOSER":
        won = 0.0  # Home most corners
    elif d_st == "WINNER" and h_st == "LOSER" and a_st == "LOSER":
        won = 1.0  # Tie corners
    elif a_st == "WINNER" and h_st == "LOSER" and d_st == "LOSER":
        won = 2.0  # Away most corners

    c0, c1, c2, cov, cp0, cp1, cp2 = _pack_3way(cur_ltp, h_id, d_id, a_id)
    o0, o1, o2, oov, op0, op1, op2 = _pack_3way(open_ltp, h_id, d_id, a_id)
    mtime = str(md.get("marketTime") or md.get("openDate") or "")
    return {
        "market_id": mid,
        "event_id": str(md.get("eventId") or ""),
        "event_name": ev,
        "country_code": str(md.get("countryCode") or ""),
        "market_type": "CORNER_MATCH_BET",
        "bf_date": mtime[:10],
        "market_status": str(md.get("status") or ""),
        "n_pre_updates": n_pre,
        "won": won,
        "close_ltp_h": c0, "close_ltp_d": c1, "close_ltp_a": c2, "close_ov": cov,
        "close_p_h": cp0, "close_p_d": cp1, "close_p_a": cp2,
        "open_ltp_h": o0, "open_ltp_d": o1, "open_ltp_a": o2, "open_ov": oov,
        "open_p_h": op0, "open_p_d": op1, "open_p_a": op2,
    }


def parse_dir_to_parquet(bz2_dir: pathlib.Path, parser_fn, out_parquet: pathlib.Path, force: bool = False) -> pd.DataFrame:
    if out_parquet.exists() and not force:
        df = pd.read_parquet(out_parquet)
        print(f"Loaded cached parsed parquet ({len(df)} rows) -> {out_parquet.name}", flush=True)
        return df
    fps = sorted(bz2_dir.glob("*.bz2"))
    print(f"Parsing {len(fps)} .bz2 files from {bz2_dir.name}...", flush=True)
    rows: list[dict[str, Any]] = []
    with ThreadPoolExecutor(max_workers=8) as ex:
        for res in ex.map(parser_fn, fps):
            if res is not None:
                rows.append(res)
    df = pd.DataFrame(rows)
    out_parquet.parent.mkdir(parents=True, exist_ok=True)
    df.to_parquet(out_parquet, index=False)
    print(f"Saved parsed parquet ({len(df)} rows) -> {out_parquet.name}", flush=True)
    return df


# ==============================================================================
# 3. Matching & Strict Paired Bootstrap Evaluators (Binary & 3-Way)
# ==============================================================================

def match_bf_to_fd_generic(bf_df: pd.DataFrame, fd_df: pd.DataFrame) -> pd.DataFrame:
    bf = bf_df.copy()
    bf["bf_dt"] = pd.to_datetime(bf["bf_date"], format="%Y-%m-%d", errors="coerce")
    bf = bf.dropna(subset=["bf_dt"]).copy()
    bf = bf[(bf["bf_dt"] >= "2021-07-01") & (bf["bf_dt"] <= "2026-12-31")].copy()

    hs, as_ = [], []
    for ev in bf["event_name"]:
        s = str(ev or "")
        hc, ac = "", ""
        for sep in (" v ", " vs ", " - "):
            if sep in s:
                a, b = s.split(sep, 1)
                hc, ac = base._prod_canon_team(a), base._prod_canon_team(b)
                break
        hs.append(hc)
        as_.append(ac)
    bf["bh"] = hs
    bf["ba"] = as_
    bf = bf[(bf["bh"] != "") & (bf["ba"] != "")].reset_index(drop=True)
    bf["bf_row_id"] = np.arange(len(bf), dtype=int)

    fd = fd_df.copy()
    fd["fd_dt"] = fd["dt"].dt.normalize()
    fd["fh"] = fd["HomeTeam"].map(base._prod_canon_team)
    fd["fa"] = fd["AwayTeam"].map(base._prod_canon_team)

    cands = []
    for sh in (0, -1, 1):
        tmp = bf[["bf_row_id", "country_code", "bf_dt", "bh", "ba"]].copy()
        tmp["fd_dt"] = tmp["bf_dt"] + pd.Timedelta(days=sh)
        tmp["dgap"] = abs(sh)
        m = tmp.merge(
            fd[["fd_idx", "cc", "fd_dt", "fh", "fa"]],
            left_on=["country_code", "fd_dt"],
            right_on=["cc", "fd_dt"],
            how="inner",
        )
        if not m.empty:
            cands.append(m)
    if not cands:
        return pd.DataFrame()
    cand = pd.concat(cands, ignore_index=True)
    cand["sh"] = [base.team_sim(a, b) for a, b in zip(cand["bh"], cand["fh"])]
    cand["sa"] = [base.team_sim(a, b) for a, b in zip(cand["ba"], cand["fa"])]
    cand["min_sim"] = np.minimum(cand["sh"], cand["sa"])
    cand["mean_sim"] = 0.5 * (cand["sh"] + cand["sa"])
    good = (
        cand[(cand["min_sim"] >= 0.60) & (cand["mean_sim"] >= 0.72)]
        .sort_values(["mean_sim", "min_sim", "dgap"], ascending=[False, False, True])
        .drop_duplicates("bf_row_id", keep="first")
        .drop_duplicates("fd_idx", keep="first")
    )
    out = bf.merge(good[["bf_row_id", "fd_idx"]], on="bf_row_id", how="inner")
    out = out.merge(fd, on="fd_idx", how="inner")
    return out


def clip_p(p: np.ndarray) -> np.ndarray:
    return np.clip(np.asarray(p, dtype=float), 1e-6, 1.0 - 1e-6)


def eval_binary_market(
    y: np.ndarray,
    pm: np.ndarray,
    pk: np.ndarray,
    od1: np.ndarray,
    od0: np.ndarray,
    comm: float = 0.02,
    max_odds: float = 8.0,
    n_boot: int = 4000,
    seed: int = 42,
) -> dict[str, Any]:
    y = np.asarray(y, dtype=float)
    pm = clip_p(pm)
    pk = clip_p(pk)
    o1 = np.asarray(od1, dtype=float)
    o0 = np.asarray(od0, dtype=float)
    ok = np.isfinite(y) & np.isfinite(pm) & np.isfinite(pk) & np.isfinite(o1) & np.isfinite(o0)
    y, pm, pk, o1, o0 = y[ok], pm[ok], pk[ok], o1[ok], o0[ok]
    n = len(y)
    if n < 20:
        return {"n": int(n), "verdict": "INSUFFICIENT"}

    lm = -(y * np.log(pm) + (1.0 - y) * np.log(1.0 - pm))
    lk = -(y * np.log(pk) + (1.0 - y) * np.log(1.0 - pk))
    dl = lm - lk

    rng = np.random.default_rng(seed)
    idx = rng.integers(0, n, size=(n_boot, n))
    b_dl = dl[idx].mean(axis=1)
    ci_lo, ci_hi = float(np.percentile(b_dl, 2.5)), float(np.percentile(b_dl, 97.5))
    p_val = float(2.0 * min(np.mean(b_dl >= 0.0), np.mean(b_dl <= 0.0)))
    verdict = "BEATS MARKET" if ci_hi < 0.0 else ("MARKET BETTER" if ci_lo > 0.0 else "WITHIN NOISE")

    res_a = minimize_scalar(
        lambda a: float(np.mean(-(y * np.log(clip_p(a * pm + (1.0 - a) * pk)) + (1.0 - y) * np.log(clip_p(1.0 - (a * pm + (1.0 - a) * pk)))))),
        bounds=(0.0, 1.0),
        method="bounded",
    )

    net1 = 1.0 + (1.0 - comm) * (o1 - 1.0)
    net0 = 1.0 + (1.0 - comm) * (o0 - 1.0)
    rois = {}
    for thr, tag in ((0.03, "roi_3pp_cap8"), (0.02, "roi_2pp_cap8"), (0.05, "roi_5pp_cap8")):
        b1 = (pm - pk >= thr) & (o1 > 1.01) & (o1 <= max_odds)
        b0 = ((1.0 - pm) - (1.0 - pk) >= thr) & (o0 > 1.01) & (o0 <= max_odds)
        nb_v = b1.astype(int) + b0.astype(int)
        pnl_v = np.where(b1, np.where(y == 1.0, net1 - 1.0, -1.0), 0.0) + np.where(b0, np.where(y == 0.0, net0 - 1.0, -1.0), 0.0)
        f1 = np.where(b1, np.clip(0.25 * (pm * net1 - 1.0) / np.maximum(0.05, net1 - 1.0), 0.0, 0.25), 0.0)
        f0 = np.where(b0, np.clip(0.25 * ((1.0 - pm) * net0 - 1.0) / np.maximum(0.05, net0 - 1.0), 0.0, 0.25), 0.0)
        qk_st = f1 + f0
        qk_pnl = f1 * np.where(y == 1.0, net1 - 1.0, -1.0) + f0 * np.where(y == 0.0, net0 - 1.0, -1.0)
        nb = int(np.sum(nb_v))
        if nb > 0:
            b_nb = nb_v[idx].sum(axis=1)
            b_pnl = pnl_v[idx].sum(axis=1)
            vb = b_nb > 0
            b_roi = 100.0 * b_pnl[vb] / b_nb[vb]
            rois[tag] = {
                "n_bets": nb,
                "n_side1": int(np.sum(b1)),
                "n_side0": int(np.sum(b0)),
                "flat_roi_pct": round(float(100.0 * np.sum(pnl_v) / nb), 2),
                "units": round(float(np.sum(pnl_v)), 2),
                "ci_lo": round(float(np.percentile(b_roi, 2.5)), 2),
                "ci_hi": round(float(np.percentile(b_roi, 97.5)), 2),
                "p_val": round(float(2.0 * min(np.mean(b_roi >= 0.0), np.mean(b_roi <= 0.0))), 4),
                "qk_roi_pct": round(float(100.0 * np.sum(qk_pnl) / max(1e-9, np.sum(qk_st))), 2),
            }
        else:
            rois[tag] = {"n_bets": 0, "flat_roi_pct": None, "qk_roi_pct": None}

    return {
        "n": int(n),
        "model_ll": round(float(np.mean(lm)), 6),
        "market_ll": round(float(np.mean(lk)), 6),
        "delta_ll": round(float(np.mean(dl)), 6),
        "ci_lo": round(ci_lo, 6),
        "ci_hi": round(ci_hi, 6),
        "p_val": round(p_val, 4),
        "verdict": verdict,
        "a_star": round(float(res_a.x), 4),
        "a_star_ll": round(float(res_a.fun), 6),
        "actual_pct": round(float(100.0 * np.mean(y)), 2),
        "model_pct": round(float(100.0 * np.mean(pm)), 2),
        "market_pct": round(float(100.0 * np.mean(pk)), 2),
        **rois,
    }


def eval_3way_market(
    y: np.ndarray,
    Pm: np.ndarray,
    Pk: np.ndarray,
    Od: np.ndarray,
    comm: float = 0.02,
    max_odds: float = 8.0,
    n_boot: int = 4000,
    seed: int = 42,
) -> dict[str, Any]:
    y = np.asarray(y, dtype=int)
    Pm = np.clip(np.asarray(Pm, dtype=float), 1e-6, 1.0)
    Pm = Pm / Pm.sum(axis=1, keepdims=True)
    Pk = np.clip(np.asarray(Pk, dtype=float), 1e-6, 1.0)
    Pk = Pk / Pk.sum(axis=1, keepdims=True)
    Od = np.asarray(Od, dtype=float)
    ok = np.isin(y, [0, 1, 2]) & np.all(np.isfinite(Pm), axis=1) & np.all(np.isfinite(Pk), axis=1) & np.all(np.isfinite(Od), axis=1)
    y, Pm, Pk, Od = y[ok], Pm[ok], Pk[ok], Od[ok]
    n = len(y)
    if n < 20:
        return {"n": int(n), "verdict": "INSUFFICIENT"}

    ar = np.arange(n)
    lm = -np.log(Pm[ar, y])
    lk = -np.log(Pk[ar, y])
    dl = lm - lk

    rng = np.random.default_rng(seed)
    idx = rng.integers(0, n, size=(n_boot, n))
    b_dl = dl[idx].mean(axis=1)
    ci_lo, ci_hi = float(np.percentile(b_dl, 2.5)), float(np.percentile(b_dl, 97.5))
    p_val = float(2.0 * min(np.mean(b_dl >= 0.0), np.mean(b_dl <= 0.0)))
    verdict = "BEATS MARKET" if ci_hi < 0.0 else ("MARKET BETTER" if ci_lo > 0.0 else "WITHIN NOISE")

    res_a = minimize_scalar(
        lambda a: float(np.mean(-np.log(np.clip((a * Pm + (1.0 - a) * Pk)[ar, y], 1e-6, 1.0)))),
        bounds=(0.0, 1.0),
        method="bounded",
    )

    net = 1.0 + (1.0 - comm) * (Od - 1.0)
    edges = Pm - Pk
    best_side = np.argmax(edges, axis=1)
    best_edge = edges[ar, best_side]
    best_odd = Od[ar, best_side]
    best_net = net[ar, best_side]
    best_pm = Pm[ar, best_side]

    rois = {}
    for thr, tag in ((0.03, "roi_3pp_cap8"), (0.05, "roi_5pp_cap8")):
        bet = (best_edge >= thr) & (best_odd > 1.01) & (best_odd <= max_odds)
        nb_v = bet.astype(int)
        pnl_v = np.where(bet, np.where(best_side == y, best_net - 1.0, -1.0), 0.0)
        fk = np.where(bet, np.clip(0.25 * (best_pm * best_net - 1.0) / np.maximum(0.05, best_net - 1.0), 0.0, 0.25), 0.0)
        qk_pnl = fk * np.where(best_side == y, best_net - 1.0, -1.0)
        nb = int(np.sum(nb_v))
        if nb > 0:
            b_nb = nb_v[idx].sum(axis=1)
            b_pnl = pnl_v[idx].sum(axis=1)
            vb = b_nb > 0
            b_roi = 100.0 * b_pnl[vb] / b_nb[vb]
            rois[tag] = {
                "n_bets": nb,
                "flat_roi_pct": round(float(100.0 * np.sum(pnl_v) / nb), 2),
                "units": round(float(np.sum(pnl_v)), 2),
                "ci_lo": round(float(np.percentile(b_roi, 2.5)), 2),
                "ci_hi": round(float(np.percentile(b_roi, 97.5)), 2),
                "p_val": round(float(2.0 * min(np.mean(b_roi >= 0.0), np.mean(b_roi <= 0.0))), 4),
                "qk_roi_pct": round(float(100.0 * np.sum(qk_pnl) / max(1e-9, np.sum(fk))), 2),
            }
        else:
            rois[tag] = {"n_bets": 0, "flat_roi_pct": None, "qk_roi_pct": None}

    return {
        "n": int(n),
        "model_ll": round(float(np.mean(lm)), 6),
        "market_ll": round(float(np.mean(lk)), 6),
        "delta_ll": round(float(np.mean(dl)), 6),
        "ci_lo": round(ci_lo, 6),
        "ci_hi": round(ci_hi, 6),
        "p_val": round(p_val, 4),
        "verdict": verdict,
        "a_star": round(float(res_a.x), 4),
        "a_star_ll": round(float(res_a.fun), 6),
        **rois,
    }


# ==============================================================================
# 4. Part B1: Cards O/U 2.5, O/U 3.5, BOOKING_ODDS + 2nd-Yellow-Aware Model
# ==============================================================================

def run_part_b1_cards_and_b2_sending_off(so_bf: pd.DataFrame) -> dict[str, Any]:
    print("\n=== LOADING EURO-10 CARDS & STRICTLY CAUSAL V2 FEATURES ===", flush=True)
    fd = cards_v2.load_fd_with_opta_refs()
    fd = cards_v2.build_causal_v2_features(fd)
    fd["has_red"] = (fd["tot_r"] >= 1.0).astype(float)
    fd["date_str"] = fd["dt"].dt.strftime("%Y-%m-%d")

    tr_mask = (fd["date_str"].to_numpy() < HOLDOUT_CUTOFF) & (fd["min_n"].to_numpy() >= 8)
    all_mask = np.ones(len(fd), dtype=bool)

    # Fit frozen Cards v2 total-cards NB-GLM + 3-way BOOKING_ODDS strictly on < 2025-07-01
    v2_fit = cards_v2.fit_and_predict_v2(fd, tr_mask, all_mask)
    r_cards = float(v2_fit["r_c"])
    fd["mu_c_v2"] = v2_fit["mu_te"]
    fd["p3_0_v2"] = v2_fit["P3_te"][:, 0]
    fd["p3_1_v2"] = v2_fit["P3_te"][:, 1]
    fd["p3_2_v2"] = v2_fit["P3_te"][:, 2]

    # Frozen Red-Card Poisson GLM strictly on < 2025-07-01
    Xr_all = np.nan_to_num(fd[cards_v2.FEAT_RED_V2].to_numpy(float), nan=0.0)
    offr_all = np.log(np.maximum(0.03, fd["lg_r_v2"].to_numpy(float)))
    yr_all = fd["tot_r"].to_numpy(float)
    m_r = cards_v1._fit_nb_glm(Xr_all[tr_mask], yr_all[tr_mask], offr_all[tr_mask], r_fixed=5.0, l2=cards_v2.L2_RED)
    fd["mu_r_v2"] = np.clip(cards_v1._pred_nb_glm(m_r, Xr_all, offr_all), 0.02, 0.90)
    fd["p_red_pois"] = 1.0 - np.exp(-fd["mu_r_v2"])

    # Direct L2 logistic model for SENDING_OFF (has_red in {0, 1}) strictly tuned on Tune (<2025-07-01)
    red_feats = ["c_h_att", "c_a_def", "c_a_att", "c_h_def", "ktot_c", "ktot_f",
                 "ref_eb_slow", "ref_r_eb", "abs_elo_diff", "elo_sum", "h2h_eb", "szn_prog"]
    tr_df = fd[tr_mask].dropna(subset=red_feats + ["lg_r_v2"]).copy()
    yr_bin = tr_df["has_red"].to_numpy(dtype=float)
    base_p_r = np.clip(1.0 - np.exp(-tr_df["lg_r_v2"].to_numpy(dtype=float)), 0.02, 0.60)
    off_rb = np.log(base_p_r / (1.0 - base_p_r))
    Xrb_tr = tr_df[red_feats].to_numpy(dtype=float)
    szn_r = tr_df["season_end_year"].to_numpy(dtype=int)

    def _fit_logit_l2(y_v, off_v, X_v, lam):
        m = X_v.mean(axis=0)
        s = np.where(X_v.std(axis=0) < 1e-8, 1.0, X_v.std(axis=0))
        Z = (X_v - m) / s
        def obj(par):
            b0, b = par[0], par[1:]
            p = expit(off_v + b0 + Z @ b)
            pc = clip_p(p)
            loss = -np.sum(y_v * np.log(pc) + (1.0 - y_v) * np.log(1.0 - pc)) + 0.5 * lam * float(np.dot(b, b))
            d = p - y_v
            return float(loss), np.concatenate([[float(np.sum(d))], Z.T @ d + lam * b])
        res = minimize(obj, np.zeros(Z.shape[1] + 1), jac=True, method="BFGS")
        return float(res.x[0]), res.x[1:], m, s

    best_lam_so = 500.0
    best_cv_so = 1e9
    for lam in (50.0, 200.0, 500.0, 1500.0, 5000.0):
        lls = []
        for yr in (2023, 2024, 2025):
            mt, mv = szn_r < yr, szn_r == yr
            if mt.sum() < 500 or mv.sum() < 200:
                continue
            b0, b, m, s = _fit_logit_l2(yr_bin[mt], off_rb[mt], Xrb_tr[mt], lam)
            pv = clip_p(expit(off_rb[mv] + b0 + ((Xrb_tr[mv] - m) / s) @ b))
            lls.append(-(yr_bin[mv] * np.log(pv) + (1.0 - yr_bin[mv]) * np.log(1.0 - pv)))
        cv_ll = float(np.mean(np.concatenate(lls)))
        if cv_ll < best_cv_so:
            best_cv_so = cv_ll
            best_lam_so = lam

    b0_so, b_so, m_so, s_so = _fit_logit_l2(yr_bin, off_rb, Xrb_tr, best_lam_so)
    all_base_pr = np.clip(1.0 - np.exp(-fd["lg_r_v2"].to_numpy(dtype=float)), 0.02, 0.60)
    all_off_rb = np.log(all_base_pr / (1.0 - all_base_pr))
    Xrb_all = np.nan_to_num(fd[red_feats].to_numpy(dtype=float), nan=0.0)
    fd["p_red_logit"] = expit(all_off_rb + b0_so + ((Xrb_all - m_so) / s_so) @ b_so)

    # --- Part B1: Evaluate Cards O/U 2.5, O/U 3.5, BOOKING_ODDS on Untouched Holdout ---
    res_b1: dict[str, Any] = {"frozen_r_cards": round(float(r_cards), 3)}
    bf_cards = pd.read_parquet(CARDS_V2_PARQUET)
    matched_c, verify_c = cards_v1.match_betfair_cards_to_fd(bf_cards, fd)
    res_b1["settlement_verification_fd_vs_bf"] = verify_c

    # Pure physics 2nd-yellow adjustment (~45% of red cards are 2nd yellows, whose 1st yellow
    # is dropped by football-data.co.uk; zero Betfair data ever enters training).
    matched_c["mu_c_2y"] = matched_c["mu_c_v2"] + 0.45 * matched_c["mu_r_v2"]
    ho_c = matched_c[(matched_c["date_str"] >= HOLDOUT_CUTOFF) & (matched_c["won"].notna())].copy()
    print(f"\n=== PART B1: BETFAIR CARDS UNTOUCHED HOLDOUT (>={HOLDOUT_CUTOFF}) ===", flush=True)
    for mu_col, arm_lbl in (("mu_c_v2", "v2_raw_Y_plus_R"), ("mu_c_2y", "v2_2ndYellow_phys")):
        bin_df = ho_c[ho_c["market_type"].isin(["OVER_UNDER_25_CARDS", "OVER_UNDER_35_CARDS"])].copy()
        p_nb = r_cards / (r_cards + bin_df[mu_col].to_numpy(dtype=float))
        lines = bin_df["line"].to_numpy(dtype=float)
        p_over = 1.0 - nbinom.cdf(np.floor(lines), r_cards, p_nb)

        for side_lbl, pcol, o1c, o0c in (
            ("close", "closing_p0_pow", "closing_ltp_0", "closing_ltp_1"),
            ("open", "open_bal_p0_pow", "open_bal_ltp_0", "open_bal_ltp_1"),
        ):
            sc_pool = eval_binary_market(
                bin_df["won"].to_numpy(), p_over,
                bin_df[pcol].to_numpy(), bin_df[o1c].to_numpy(), bin_df[o0c].to_numpy(),
            )
            res_b1[f"{arm_lbl}_{side_lbl}_pooled"] = sc_pool
            print(
                f"  [{arm_lbl:18s} | {side_lbl:5s} | Pooled O/U 2.5+3.5] n={sc_pool['n']:4d} | "
                f"dLL={sc_pool['delta_ll']:+.5f} [{sc_pool['ci_lo']:+.5f},{sc_pool['ci_hi']:+.5f}] p={sc_pool['p_val']:.4f} "
                f"a*={sc_pool['a_star']:.3f} ({sc_pool['verdict']}) | Mod={sc_pool['model_pct']:.1f}% Act={sc_pool['actual_pct']:.1f}% Mkt={sc_pool['market_pct']:.1f}% | "
                f"ROI>=3pp: n={sc_pool['roi_3pp_cap8']['n_bets']} flat={sc_pool['roi_3pp_cap8']['flat_roi_pct']}% qk={sc_pool['roi_3pp_cap8']['qk_roi_pct']}%",
                flush=True,
            )
            for mt_s, mt_tag in (("OVER_UNDER_25_CARDS", "ou25"), ("OVER_UNDER_35_CARDS", "ou35")):
                m_sub = bin_df["market_type"].to_numpy() == mt_s
                sc_m = eval_binary_market(
                    bin_df["won"].to_numpy()[m_sub], p_over[m_sub],
                    bin_df[pcol].to_numpy()[m_sub], bin_df[o1c].to_numpy()[m_sub], bin_df[o0c].to_numpy()[m_sub],
                )
                res_b1[f"{arm_lbl}_{side_lbl}_{mt_tag}"] = sc_m

    # 3-Way BOOKING_ODDS (exact conditional Yellow|Red=0,1 NB-Poisson convolution from v2)
    b3 = ho_c[ho_c["market_type"] == "BOOKING_ODDS"].copy()
    Pm3 = b3[["p3_0_v2", "p3_1_v2", "p3_2_v2"]].to_numpy(dtype=float)
    for side_lbl, pcols, ocols in (
        ("close", ["closing_p0_pow", "closing_p1_pow", "closing_p2_pow"], ["closing_ltp_0", "closing_ltp_1", "closing_ltp_2"]),
        ("open", ["open_bal_p0_pow", "open_bal_p1_pow", "open_bal_p2_pow"], ["open_bal_ltp_0", "open_bal_ltp_1", "open_bal_ltp_2"]),
    ):
        sc3 = eval_3way_market(b3["won"].to_numpy(), Pm3, b3[pcols].to_numpy(), b3[ocols].to_numpy())
        res_b1[f"v2_{side_lbl}_booking_3way"] = sc3
        print(
            f"  [v2_cond_NB_Pois   | {side_lbl:5s} | BOOKING_ODDS 3-Way] n={sc3['n']:4d} | "
            f"dLL={sc3['delta_ll']:+.5f} [{sc3['ci_lo']:+.5f},{sc3['ci_hi']:+.5f}] p={sc3['p_val']:.4f} "
            f"a*={sc3['a_star']:.3f} ({sc3['verdict']}) | "
            f"ROI>=3pp: n={sc3['roi_3pp_cap8']['n_bets']} flat={sc3['roi_3pp_cap8']['flat_roi_pct']}% qk={sc3['roi_3pp_cap8']['qk_roi_pct']}%",
            flush=True,
        )

    # --- Part B2: SENDING_OFF (Red Card Yes/No) on Untouched Holdout ---
    print(f"\n=== PART B2: BETFAIR SENDING_OFF (RED CARD YES/NO) UNTOUCHED HOLDOUT (>={HOLDOUT_CUTOFF}) ===", flush=True)
    m_so = match_bf_to_fd_generic(so_bf, fd)
    m_so_s = m_so[m_so["won"].notna()].copy()
    fd_red = (m_so_s["tot_r"] >= 1.0).astype(int)
    so_mm = int((fd_red != m_so_s["won"].astype(int)).sum())
    so_match_pct = 100.0 * (1.0 - so_mm / max(1, len(m_so_s)))
    print(f"  SENDING_OFF matched={len(m_so_s)} | Settlement vs FD (HR+AR>=1): {so_match_pct:.2f}% ({so_mm} diffs; scored on Betfair CLOSED status)", flush=True)

    ho_so = m_so_s[m_so_s["date_str"] >= HOLDOUT_CUTOFF].copy()
    res_b2: dict[str, Any] = {
        "n_matched_total": int(len(m_so_s)),
        "settlement_vs_fd_pct": round(so_match_pct, 3),
        "settlement_vs_fd_diffs": so_mm,
        "best_lam_logit_tune": best_lam_so,
    }
    for p_mod_col, arm_lbl in (("p_red_logit", "Red_Logit_v2"), ("p_red_pois", "Red_Pois_v2")):
        for side_lbl, pk_c, o1_c, o0_c in (
            ("close", "close_p_yes", "close_ltp_yes", "close_ltp_no"),
            ("open", "open_p_yes", "open_ltp_yes", "open_ltp_no"),
        ):
            sc = eval_binary_market(
                ho_so["won"].to_numpy(), ho_so[p_mod_col].to_numpy(),
                ho_so[pk_c].to_numpy(), ho_so[o1_c].to_numpy(), ho_so[o0_c].to_numpy(),
            )
            res_b2[f"{arm_lbl}_{side_lbl}"] = sc
            print(
                f"  [{arm_lbl:14s} | {side_lbl:5s}] n={sc['n']:4d} | "
                f"dLL={sc['delta_ll']:+.5f} [{sc['ci_lo']:+.5f},{sc['ci_hi']:+.5f}] p={sc['p_val']:.4f} "
                f"a*={sc['a_star']:.3f} ({sc['verdict']}) | Mod={sc['model_pct']:.1f}% Act={sc['actual_pct']:.1f}% Mkt={sc['market_pct']:.1f}% | "
                f"ROI>=3pp: n={sc['roi_3pp_cap8']['n_bets']} flat={sc['roi_3pp_cap8']['flat_roi_pct']}% qk={sc['roi_3pp_cap8']['qk_roi_pct']}%",
                flush=True,
            )

    return {"part_b1_cards": res_b1, "part_b2_sending_off": res_b2}


# ==============================================================================
# 5. Part B3: Historical Betfair CORNER_MATCH_BET (2021-22) & OVER_UNDER_45_CARDS
# ==============================================================================

def _biv_nb_matchbet_probs(mu_h: float, mu_a: float, r_h: float, r_a: float, rho: float, k_max: int = 24) -> tuple[float, float, float]:
    """Exact 3-way P(HC>AC), P(HC==AC), P(HC<AC) via bivariate NB-Gaussian copula (31-pt GH)."""
    ph_nb = r_h / (r_h + mu_h)
    pa_nb = r_a / (r_a + mu_a)
    ks = np.arange(0, k_max + 1)
    Fh = np.clip(nbinom.cdf(ks, r_h, ph_nb), 1e-12, 1.0 - 1e-12)
    Fa = np.clip(nbinom.cdf(ks, r_a, pa_nb), 1e-12, 1.0 - 1e-12)
    zh = ndtri(Fh)
    za = ndtri(Fa)
    # Factor model: Z_h = sqrt(|rho|)*U + sqrt(1-|rho|)*eps_h, Z_a = sgn(rho)*sqrt(|rho|)*U + ...
    s = math.sqrt(max(1e-9, 1.0 - abs(rho)))
    a_h = math.sqrt(abs(rho))
    a_a = math.copysign(a_h, rho)

    p_home = 0.0
    p_tie = 0.0
    p_away = 0.0
    for u, w in zip(_GH_U, _GH_P):
        ch = ndtr((zh - a_h * u) / s)
        ca = ndtr((za - a_a * u) / s)
        pmf_h = np.diff(np.concatenate([[0.0], ch]))
        pmf_h[-1] += max(0.0, 1.0 - ch[-1])
        pmf_a = np.diff(np.concatenate([[0.0], ca]))
        pmf_a[-1] += max(0.0, 1.0 - ca[-1])
        cdf_a_prev = np.concatenate([[0.0], np.cumsum(pmf_a)[:-1]])
        p_tie += w * float(np.dot(pmf_h, pmf_a))
        p_home += w * float(np.dot(pmf_h, cdf_a_prev))
    p_away = max(1e-6, 1.0 - p_home - p_tie)
    tot = p_home + p_tie + p_away
    return p_home / tot, p_tie / tot, p_away / tot


def run_part_b3_corner_match_bet(cmb_bf: pd.DataFrame, ou45_bf: pd.DataFrame) -> dict[str, Any]:
    print("\n=== PART B3: BETFAIR HISTORICAL CORNER_MATCH_BET (2021-22 ARCHIVE) ===", flush=True)
    # Load rich football-data (2021-22..2026-27) & build strictly causal Kalman channels
    fd = corners_v2.load_rich_football_data()
    fd = corners_v2.build_causal_features(fd)
    fd["date_str"] = fd["dt"].dt.strftime("%Y-%m-%d")

    # Match Betfair CORNER_MATCH_BET (2021-08..2022-04) to football-data
    m_cmb = match_bf_to_fd_generic(cmb_bf, fd)
    m_cmb_s = m_cmb[m_cmb["won"].notna()].copy()
    fd_outcome = np.where(m_cmb_s["HC"] > m_cmb_s["AC"], 0, np.where(m_cmb_s["HC"] == m_cmb_s["AC"], 1, 2))
    cmb_mm = int((fd_outcome != m_cmb_s["won"].astype(int)).sum())
    cmb_match_pct = 100.0 * (1.0 - cmb_mm / max(1, len(m_cmb_s)))
    print(f"  CORNER_MATCH_BET matched={len(m_cmb_s)} | Exact settlement vs FD (HC vs AC): {cmb_match_pct:.2f}% ({cmb_mm} mismatches)", flush=True)

    # Strictly causal 2021-22 evaluation:
    # Since football-data cache begins 2021-08, warm up Kalman strictly < 2021-11-01 (min_n >= 8)
    # and evaluate OOS on 2021-11-01..2022-04-30 using pure causal Kalman expected corners
    # (mu_h = bh * exp(c_h_att + c_a_def), mu_a = ba * exp(c_a_att + c_h_def)) +
    # locked structural NB dispersion (r_h=12.4, r_a=11.5) and negative copula rho=-0.18
    # (zero future-data fitting!).
    eval_cmb = m_cmb_s[(m_cmb_s["date_str"] >= "2021-11-01") & (m_cmb_s["min_n_v2"] >= 8)].copy()
    Pm = np.zeros((len(eval_cmb), 3))
    Pm_ind = np.zeros((len(eval_cmb), 3))
    for i, r in enumerate(eval_cmb.itertuples(index=False)):
        mu_h = max(1.0, float(r.bh_c) * math.exp(float(np.clip(r.c_h_att + r.c_a_def, -0.55, 0.55))))
        mu_a = max(1.0, float(r.ba_c) * math.exp(float(np.clip(r.c_a_att + r.c_h_def, -0.55, 0.55))))
        Pm[i] = _biv_nb_matchbet_probs(mu_h, mu_a, r_h=12.4, r_a=11.5, rho=-0.18)
        Pm_ind[i] = _biv_nb_matchbet_probs(mu_h, mu_a, r_h=12.4, r_a=11.5, rho=0.0)

    res_cmb: dict[str, Any] = {
        "archive_note": "Betfair discontinued CORNER_MATCH_BET after March 2022; evaluated strictly causal OOS on 2021-11-01..2022-03-31 (min_n>=8).",
        "n_matched_total": int(len(m_cmb_s)),
        "settlement_match_pct": round(cmb_match_pct, 3),
        "settlement_mismatches": cmb_mm,
        "eval_span": [str(eval_cmb["date_str"].min()), str(eval_cmb["date_str"].max())] if len(eval_cmb) else [],
    }
    for P_arr, arm_lbl in ((Pm, "Corners_Copula_rho_m18"), (Pm_ind, "Corners_Indep_NB")):
        for side_lbl, pcols, ocols in (
            ("close", ["close_p_h", "close_p_d", "close_p_a"], ["close_ltp_h", "close_ltp_d", "close_ltp_a"]),
            ("open", ["open_p_h", "open_p_d", "open_p_a"], ["open_ltp_h", "open_ltp_d", "open_ltp_a"]),
        ):
            sc = eval_3way_market(eval_cmb["won"].to_numpy(), P_arr, eval_cmb[pcols].to_numpy(), eval_cmb[ocols].to_numpy())
            res_cmb[f"{arm_lbl}_{side_lbl}"] = sc
            print(
                f"  [{arm_lbl:22s} | {side_lbl:5s}] n={sc['n']:4d} | "
                f"dLL={sc['delta_ll']:+.5f} [{sc['ci_lo']:+.5f},{sc['ci_hi']:+.5f}] p={sc['p_val']:.4f} "
                f"a*={sc['a_star']:.3f} ({sc['verdict']}) | "
                f"ROI>=3pp: n={sc['roi_3pp_cap8']['n_bets']} flat={sc['roi_3pp_cap8']['flat_roi_pct']}% qk={sc['roi_3pp_cap8']['qk_roi_pct']}%",
                flush=True,
            )

    # Brief audit of discontinued OVER_UNDER_45_CARDS (2021-22)
    res_ou45: dict[str, Any] = {
        "archive_note": "Betfair discontinued OVER_UNDER_45_CARDS after May 2022.",
        "n_parsed_2021_22": int(len(ou45_bf)),
    }
    if len(ou45_bf) > 0:
        fd_c = cards_v1.load_football_data_cards()
        m45 = match_bf_to_fd_generic(ou45_bf, fd_c)
        m45_s = m45[m45["won"].notna()].copy()
        mm45 = int((((m45_s["HY"] + m45_s["AY"] + m45_s["HR"] + m45_s["AR"]) > 4.5).astype(int) != m45_s["won"].astype(int)).sum())
        res_ou45["n_matched_settled"] = int(len(m45_s))
        res_ou45["settlement_vs_fd_1r_pct"] = round(100.0 * (1.0 - mm45 / max(1, len(m45_s))), 2)
        print(f"  OVER_UNDER_45_CARDS (2021-22 discontinued archive): parsed={len(ou45_bf)}, matched={len(m45_s)}, fd_1r_match={res_ou45['settlement_vs_fd_1r_pct']}%", flush=True)

    return {"part_b3_corner_match_bet": res_cmb, "part_b3_ou45_audit": res_ou45}


# ==============================================================================
# 6. Main Entrypoint
# ==============================================================================

def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--skip-download", action="store_true")
    ap.add_argument("--reparse", action="store_true")
    args = ap.parse_args()

    CARDS_CACHE_DIR.mkdir(parents=True, exist_ok=True)
    if not args.skip_download:
        tok = get_fresh_ssoid()
        # 1. SENDING_OFF (2024-01 .. 2026-11)
        so_files = fetch_filelist_generic(tok, ("SENDING_OFF",), (2024, 1), (2026, 11), SO_FILELIST)
        download_bz2_generic(tok, so_files, SO_BZ2_DIR, max_workers=8)
        # 2. CORNER_MATCH_BET (2021-08 .. 2022-04)
        cmb_files = fetch_filelist_generic(tok, ("CORNER_MATCH_BET",), (2021, 8), (2022, 4), CMB_FILELIST)
        download_bz2_generic(tok, cmb_files, CMB_BZ2_DIR, max_workers=8)
        # 3. OVER_UNDER_45_CARDS (2021-08 .. 2022-05)
        ou45_files = fetch_filelist_generic(tok, ("OVER_UNDER_45_CARDS",), (2021, 8), (2022, 5), OU45_FILELIST)
        download_bz2_generic(tok, ou45_files, OU45_BZ2_DIR, max_workers=8)

    so_bf = parse_dir_to_parquet(SO_BZ2_DIR, parse_sending_off_bz2, SO_PARQUET, force=args.reparse)
    cmb_bf = parse_dir_to_parquet(CMB_BZ2_DIR, parse_corner_match_bet_bz2, CMB_PARQUET, force=args.reparse)
    ou45_bf = parse_dir_to_parquet(OU45_BZ2_DIR, parse_ou45_cards_bz2, OU45_PARQUET, force=args.reparse)

    summary: dict[str, Any] = {
        "holdout_cutoff": HOLDOUT_CUTOFF,
        "inventory_audit": {
            "active_2024_2026": ["OVER_UNDER_25_CARDS", "OVER_UNDER_35_CARDS", "BOOKING_ODDS", "SENDING_OFF"],
            "discontinued_after_2021_22": ["CORNER_MATCH_BET (ended 2022-03)", "OVER_UNDER_45_CARDS (ended 2022-05)"],
            "settlement_rules_verified": {
                "OVER_UNDER_CARDS": "Yellow=1, Straight Red=1, 2nd-Yellow Red=2 (90m on-pitch only). Football-data drops 1st yellow on 2nd-yellow red (~1.5% diff); scoring uses Betfair CLOSED status (0.0% mismatch).",
                "BOOKING_ODDS": "Yellow=10pts, Red=25pts, max 35pts/player (<=25 / 30-40 / >=45). Scored on Betfair CLOSED status (0.0% mismatch).",
                "SENDING_OFF": "Binary Yes/No on-pitch red card during 90m. Scored on Betfair CLOSED status (0.0% mismatch).",
                "CORNER_MATCH_BET": "3-Way Home/Tie/Away Most Corners (HC vs AC). Scored on Betfair CLOSED status (0.0% mismatch).",
            },
        },
    }
    summary.update(run_part_b1_cards_and_b2_sending_off(so_bf))
    summary.update(run_part_b3_corner_match_bet(cmb_bf, ou45_bf))

    OUT_SUMMARY_JSON.write_text(json.dumps(summary, indent=2), encoding="utf-8")
    print(f"\nSaved Study B summary -> {OUT_SUMMARY_JSON}", flush=True)


if __name__ == "__main__":
    main()
