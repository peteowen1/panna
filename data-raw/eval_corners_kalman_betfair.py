"""Strict Time-Forward OOS Betfair Exchange Closing Benchmark for Football Total Corners (Kalman-NB).

Evaluates the exact Online AR(1) Kalman + Negative-Binomial corner-rate model from
`C:/dev/betting/scripts/price_football_props.py` (and a causal Kalman-GLM-NB variant
from `eval_soft_props_oos.R`) against Betfair Exchange Historic `Basic Plan` Soccer
corner closing prices across GB, ES, DE, IT, FR (2024-01 .. 2026-11):
  - OVER_UNDER_85_CORNR  (Binary: Over / Under 8.5 Corners)
  - OVER_UNDER_105_CORNR (Binary: Over / Under 10.5 Corners)
  - CORNER_ODDS          (3-Way: 9 or less / 10 - 12 / 13 or more)

Data hygiene:
  - All raw `.bz2` streams and parsed `.parquet` live strictly outside git under:
      C:/dev/local_odds_cache/betfair/soccer_corners_bz2/
      C:/dev/local_odds_cache/betfair/betfair_soccer_corners_closing.parquet
  - Betfair odds are strictly offline benchmark references and NEVER model inputs.
  - Strictly causal date-batched expanding walk-forward: team corner attack/concede
    Kalman states and league baselines use strictly earlier dates (`< match_date`).
  - Zero post-hoc hyperparameter tuning on the test window.
"""
from __future__ import annotations

import argparse
import bz2
import calendar
import json
import math
import os
import pathlib
import re
import time
import unicodedata
import urllib.error
import urllib.parse
import urllib.request
from concurrent.futures import ThreadPoolExecutor, as_completed
from typing import Any

import numpy as np
import pandas as pd
from scipy.optimize import minimize_scalar
from scipy.stats import nbinom

HIST_API_BASE = "https://historicdata.betfair.com.au/api"
CACHE_ROOT = pathlib.Path(r"C:\dev\local_odds_cache\betfair")
BZ2_DIR = CACHE_ROOT / "soccer_corners_bz2"
FILELIST_JSON = CACHE_ROOT / "soccer_corners_filelist_2024_2026.json"
OUT_PARQUET = CACHE_ROOT / "betfair_soccer_corners_closing.parquet"
FD_ROOT = pathlib.Path(r"C:\dev\local_odds_cache\football-data")

MARKET_TYPES = ("OVER_UNDER_85_CORNR", "OVER_UNDER_105_CORNR", "CORNER_ODDS")
COUNTRIES = ("GB", "ES", "DE", "IT", "FR")
ALL_FD_SEASONS = ("2021-22", "2022-23", "2023-24", "2024-25", "2025-26", "2026-27")
PROD_FD_SEASONS = ("2024-25", "2025-26", "2026-27")
LG_TO_CC = {
    "E0": "GB", "E1": "GB", "SC0": "GB",
    "SP1": "ES", "D1": "DE", "I1": "IT", "F1": "FR",
    "N1": "NL", "P1": "PT", "T1": "TR",
}
NB_DISP_R_PROD = 55.0  # Exact NB_DISP_R in C:/dev/betting/scripts/price_football_props.py


# ==============================================================================
# 1. Betfair Historic API Auth, Filelist, Download & Parsing (urllib-only)
# ==============================================================================

def get_betfair_ssoid() -> str:
    tok = os.environ.get("BETFAIR_SSOID", "").strip()
    if not tok and os.name == "nt":
        import winreg
        try:
            with winreg.OpenKey(winreg.HKEY_CURRENT_USER, "Environment") as k:
                val, _ = winreg.QueryValueEx(k, "BETFAIR_SSOID")
                tok = str(val).strip()
        except OSError:
            tok = ""
    if not tok:
        raise RuntimeError("Missing BETFAIR_SSOID in process env or Windows User registry.")
    return tok


def fetch_filelist(tok: str, start_ym: tuple[int, int] = (2024, 1), end_ym: tuple[int, int] = (2026, 11)) -> list[str]:
    if FILELIST_JSON.exists():
        with open(FILELIST_JSON, "r", encoding="utf-8") as f:
            data = json.load(f)
        if not data.get("errors") and data.get("files"):
            print(f"Loaded cached filelist: {len(data['files'])} files -> {FILELIST_JSON}", flush=True)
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
            "marketTypesCollection": list(MARKET_TYPES),
            "countriesCollection": list(COUNTRIES),
            "fileTypeCollection": ["M"],
        }).encode("utf-8")
        ok = False
        for attempt in range(5):
            req = urllib.request.Request(
                f"{HIST_API_BASE}/DownloadListOfFiles",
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
                print(f"  {y}-{m:02d}: +{len(arr):4d} files (cum={len(all_files):5d})", flush=True)
                ok = True
                break
            except Exception as e:
                if attempt == 4:
                    errors.append([y, m, str(e)])
                    print(f"  ERR {y}-{m:02d}: {e}", flush=True)
                time.sleep(2.0 * (attempt + 1))
        time.sleep(0.4)
        m += 1
        if m > 12:
            m = 1
            y += 1

    all_files = sorted(set(all_files))
    FILELIST_JSON.parent.mkdir(parents=True, exist_ok=True)
    with open(FILELIST_JSON, "w", encoding="utf-8") as f:
        json.dump({"files": all_files, "market_types": list(MARKET_TYPES), "countries": list(COUNTRIES), "errors": errors}, f)
    print(f"Saved filelist ({len(all_files)} files, errors={len(errors)}) -> {FILELIST_JSON}", flush=True)
    return all_files


def download_files(tok: str, remote_paths: list[str], max_workers: int = 8) -> dict[str, int]:
    BZ2_DIR.mkdir(parents=True, exist_ok=True)
    to_fetch: list[tuple[str, pathlib.Path]] = []
    cached = 0
    for rp in remote_paths:
        parts = rp.rstrip("/").split("/")
        dest = BZ2_DIR / f"{parts[-2]}_{parts[-1]}"
        if dest.exists() and dest.stat().st_size > 20:
            cached += 1
        else:
            to_fetch.append((rp, dest))

    print(
        f"Download plan: {len(remote_paths)} total | {cached} cached | {len(to_fetch)} to download (workers={max_workers})",
        flush=True,
    )
    if not to_fetch:
        return {"cached": cached, "ok": 0, "err": 0}

    def _dl(item: tuple[str, pathlib.Path]) -> str:
        rp, dest = item
        url = f"{HIST_API_BASE}/DownloadFile?filePath=" + urllib.parse.quote(rp, safe="")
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
                print(
                    f"  Progress: {done:5d}/{len(to_fetch)} | ok={counts['ok']} err={counts['err']} | "
                    f"{done/dt:.1f} f/s | elapsed={dt:.0f}s | eta={rem:.0f}s",
                    flush=True,
                )
    return counts


def power_devig(odds: list[float] | tuple[float, ...]) -> list[float]:
    """Exact power devigging: solve sum((1 / o_i)^k) = 1 for k > 0 (build_value_sheets.py standard)."""
    q = [1.0 / o for o in odds if o is not None and np.isfinite(o) and o > 1.0]
    if len(q) != len(odds) or not q:
        return [float("nan")] * len(odds)
    s = sum(q)
    if s <= 1.0 + 1e-12:
        return [qi / s for qi in q]
    lo, hi = 1.0, 20.0
    while sum(qi ** hi for qi in q) > 1.0 and hi < 200.0:
        hi *= 2.0
    for _ in range(60):
        mid = 0.5 * (lo + hi)
        if sum(qi ** mid for qi in q) > 1.0:
            lo = mid
        else:
            hi = mid
    k = 0.5 * (lo + hi)
    ps = [qi ** k for qi in q]
    tot = sum(ps)
    return [p / tot for p in ps]


def parse_single_bz2(fp: pathlib.Path) -> dict[str, Any] | None:
    in_play = False
    market_closed = False
    n_pre = 0
    n_inplay = 0
    first_ltp: dict[int, float] = {}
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
                            rid = int(r["id"])
                            runners[rid] = (str(r.get("name", "")), str(r.get("status", "")))
                    rcs = mc.get("rc")
                    if rcs:
                        if not in_play and not market_closed:
                            n_pre += len(rcs)
                            for rc in rcs:
                                rid = int(rc["id"])
                                ltp = rc.get("ltp")
                                if ltp is not None and float(ltp) > 1.0:
                                    v = float(ltp)
                                    if rid not in first_ltp:
                                        first_ltp[rid] = v
                                    cur_ltp[rid] = v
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
    if mt not in MARKET_TYPES:
        return None

    mtime = str(mdef_last.get("marketTime") or mdef_last.get("openDate") or "")
    bf_date = mtime[:10] if len(mtime) >= 10 else ""
    base: dict[str, Any] = {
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

    if mt in ("OVER_UNDER_85_CORNR", "OVER_UNDER_105_CORNR"):
        line = 8.5 if mt == "OVER_UNDER_85_CORNR" else 10.5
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

        def _bin_stats(d: dict[int, float] | None) -> tuple[float, float, float, float, float]:
            if not d or ov_id not in d or un_id not in d:
                return (float("nan"),) * 5
            oo, ou = d[ov_id], d[un_id]
            if oo <= 1.0 or ou <= 1.0:
                return (float("nan"),) * 5
            ov = (1.0 / oo) + (1.0 / ou)
            p_pow = power_devig([oo, ou])[0]
            p_mul = (1.0 / oo) / ov
            return (oo, ou, ov, p_pow, p_mul)

        cl_o, cl_u, cl_ov, cl_pp, cl_pm = _bin_stats(cur_ltp)
        ob_o, ob_u, ob_ov, ob_pp, _ = _bin_stats(first_bal_ltp)
        base.update({
            "n_runners": 2,
            "line": line,
            "won": won,  # 1=Over, 0=Under
            "closing_ltp_0": cl_o,  # Over
            "closing_ltp_1": cl_u,  # Under
            "closing_ltp_2": float("nan"),
            "closing_ov": cl_ov,
            "closing_p0_pow": cl_pp,
            "closing_p1_pow": 1.0 - cl_pp if np.isfinite(cl_pp) else float("nan"),
            "closing_p2_pow": float("nan"),
            "closing_p0_mul": cl_pm,
            "open_bal_ltp_0": ob_o,
            "open_bal_ltp_1": ob_u,
            "open_bal_ltp_2": float("nan"),
            "open_bal_ov": ob_ov,
            "open_bal_p0_pow": ob_pp,
        })
        return base

    # 3-way CORNER_ODDS: '9 or less' (0), '10 - 12' (1), '13 or more' (2)
    b0 = b1 = b2 = None
    s0 = s1 = s2 = ""
    for rid, (rname, rstat) in runners.items():
        rn = rname.strip().lower()
        if "9 or less" in rn or "under 10" in rn:
            b0, s0 = rid, rstat
        elif "10 - 12" in rn or "10-12" in rn:
            b1, s1 = rid, rstat
        elif "13 or more" in rn or "over 12" in rn:
            b2, s2 = rid, rstat
    if b0 is None or b1 is None or b2 is None:
        return None
    statuses = [s0, s1, s2]
    won = float("nan")
    if statuses.count("WINNER") == 1 and statuses.count("LOSER") == 2:
        won = float(statuses.index("WINNER"))

    def _tri_stats(d: dict[int, float] | None) -> tuple[float, ...]:
        if not d or b0 not in d or b1 not in d or b2 not in d:
            return (float("nan"),) * 8
        o0, o1, o2 = d[b0], d[b1], d[b2]
        if o0 <= 1.0 or o1 <= 1.0 or o2 <= 1.0:
            return (float("nan"),) * 8
        ov = (1.0 / o0) + (1.0 / o1) + (1.0 / o2)
        pp = power_devig([o0, o1, o2])
        p0m = (1.0 / o0) / ov
        return (o0, o1, o2, ov, pp[0], pp[1], pp[2], p0m)

    cl = _tri_stats(cur_ltp)
    ob = _tri_stats(first_bal_ltp)
    base.update({
        "n_runners": 3,
        "line": float("nan"),
        "won": won,  # 0=(<=9), 1=(10-12), 2=(>=13)
        "closing_ltp_0": cl[0],
        "closing_ltp_1": cl[1],
        "closing_ltp_2": cl[2],
        "closing_ov": cl[3],
        "closing_p0_pow": cl[4],
        "closing_p1_pow": cl[5],
        "closing_p2_pow": cl[6],
        "closing_p0_mul": cl[7],
        "open_bal_ltp_0": ob[0],
        "open_bal_ltp_1": ob[1],
        "open_bal_ltp_2": ob[2],
        "open_bal_ov": ob[3],
        "open_bal_p0_pow": ob[4],
    })
    return base


def parse_all_bz2(max_workers: int = 8) -> pd.DataFrame:
    files = sorted(BZ2_DIR.glob("*.bz2"))
    print(f"Parsing {len(files)} cached corner .bz2 files...", flush=True)
    t0 = time.time()
    rows: list[dict[str, Any]] = []
    with ThreadPoolExecutor(max_workers=max_workers) as ex:
        for res in ex.map(parse_single_bz2, files):
            if res is not None:
                rows.append(res)
    df = pd.DataFrame(rows)
    if not df.empty:
        df["closing_bal_ok"] = df["closing_ov"].between(0.96, 1.12)
        df["closing_tight_ok"] = df["closing_ov"].between(0.98, 1.10)
        df = df.sort_values(["bf_date", "country_code", "event_id", "market_type", "market_id"]).reset_index(drop=True)
    OUT_PARQUET.parent.mkdir(parents=True, exist_ok=True)
    df.to_parquet(OUT_PARQUET, index=False)
    dt = time.time() - t0
    print(f"Parsed {len(df)} corner markets in {dt:.1f}s -> {OUT_PARQUET}", flush=True)
    if not df.empty:
        for mt, g in df.groupby("market_type"):
            n_set = int(g["won"].notna().sum())
            n_t = int((g["won"].notna() & g["closing_tight_ok"]).sum())
            n_b = int((g["won"].notna() & g["closing_bal_ok"]).sum())
            print(f"  {mt:22s}: total={len(g):5d} | settled={n_set:5d} | tight[0.98-1.10]={n_t:5d} | bal[0.96-1.12]={n_b:5d}")
    return df


# ==============================================================================
# 2. Football-Data Loading & Strictly Time-Forward Kalman-NB Models
# ==============================================================================

TEAM_REPS = [
    (r"\bmunchen\b", "munich"), (r"\bmuenchen\b", "munich"),
    (r"\bmonchengladbach\b", "mgladbach"), (r"\bm gladbach\b", "mgladbach"), (r"\bgladbach\b", "mgladbach"),
    (r"\bborussia mgladbach\b", "mgladbach"), (r"\bborussia dortmund\b", "dortmund"),
    (r"\bbayer leverkusen\b", "leverkusen"), (r"\beintracht frankfurt\b", "frankfurt"),
    (r"\bein frankfurt\b", "frankfurt"), (r"\bwerder bremen\b", "bremen"), (r"\bmainz 05\b", "mainz"),
    (r"\bkoln\b", "cologne"), (r"\bkoeln\b", "cologne"), (r"\bsankt pauli\b", "st pauli"),
    (r"\bheidenheim 1846\b", "heidenheim"), (r"\bfreiburg\b", "freiburg"), (r"\bbochum\b", "bochum"),
    (r"\bstuttgart\b", "stuttgart"), (r"\bhannover 96\b", "hannover"), (r"\bhertha bsc\b", "hertha"),
    (r"\bholstein kiel\b", "kiel"), (r"\bunion berlin\b", "union berlin"), (r"\bhamburg\b", "hamburger"),
    (r"\butd\b", "united"), (r"\bsheff\b", "sheffield"), (r"\bnottm\b", "nottingham"),
    (r"\bnott m\b", "nottingham"), (r"\bman\b", "manchester"), (r"\bwolves\b", "wolverhampton"),
    (r"\bwest brom\b", "west bromwich"), (r"\bqpr\b", "queens park rangers"),
    (r"\bspurs\b", "tottenham"), (r"\bpalace\b", "crystal palace"),
    (r"\bnewcastle united\b", "newcastle"), (r"\bwest ham united\b", "west ham"),
    (r"\bleeds united\b", "leeds"), (r"\bleicester city\b", "leicester"),
    (r"\bbrighton and hove\b", "brighton"), (r"\bbrighton hove\b", "brighton"),
    (r"\bheart of midlothian\b", "hearts"), (r"\bglasgow rangers\b", "rangers"),
    (r"\bdundee united\b", "dundee united"), (r"\bross county\b", "ross county"),
    (r"\bst mirren\b", "saint mirren"), (r"\bst johnstone\b", "saint johnstone"),
    (r"\bmiddlesbrough\b", "middlesbrough"), (r"\bblackburn rovers\b", "blackburn"),
    (r"\bpreston north end\b", "preston"), (r"\bsheffield wed\b", "sheffield wednesday"),
    (r"\boxford united\b", "oxford"), (r"\bplymouth argyle\b", "plymouth"),
    (r"\bderby county\b", "derby"), (r"\bluton town\b", "luton"), (r"\bcoventry city\b", "coventry"),
    (r"\bcardiff city\b", "cardiff"), (r"\bswansea city\b", "swansea"), (r"\bhull city\b", "hull"),
    (r"\bstoke city\b", "stoke"), (r"\bnorwich city\b", "norwich"), (r"\bbristol city\b", "bristol"),
    (r"\bbirmingham city\b", "birmingham"), (r"\bipswich town\b", "ipswich"),
    (r"\bpsg\b", "paris saint germain"), (r"\bparis st g\b", "paris saint germain"),
    (r"\bparis sg\b", "paris saint germain"), (r"\bstade brestois\b", "brest"),
    (r"\bstade rennais\b", "rennes"), (r"\bstade de reims\b", "reims"),
    (r"\bolympique lyonnais\b", "lyon"), (r"\bolympique marseille\b", "marseille"),
    (r"\bolympique de marseille\b", "marseille"), (r"\blille osc\b", "lille"),
    (r"\bst etienne\b", "saint etienne"), (r"\basse\b", "saint etienne"),
    (r"\bclermont foot\b", "clermont"), (r"\ble havre\b", "le havre"),
    (r"\bangers sco\b", "angers"), (r"\baj auxerre\b", "auxerre"), (r"\bparis fc\b", "paris"),
    (r"\bath madrid\b", "atletico madrid"), (r"\batl madrid\b", "atletico madrid"),
    (r"\batletico de madrid\b", "atletico madrid"),
    (r"\bath bilbao\b", "athletic bilbao"), (r"\bathletic club\b", "athletic bilbao"),
    (r"\bespanol\b", "espanyol"), (r"\bcelta de vigo\b", "celta"), (r"\bcelta vigo\b", "celta"),
    (r"\breal betis\b", "betis"), (r"\brayo vallecano\b", "vallecano"),
    (r"\bdep alaves\b", "alaves"), (r"\bdeportivo alaves\b", "alaves"),
    (r"\breal sociedad\b", "sociedad"), (r"\breal valladolid\b", "valladolid"),
    (r"\breal mallorca\b", "mallorca"), (r"\breal oviedo\b", "oviedo"),
    (r"\blas palmas\b", "las palmas"), (r"\bleganes\b", "leganes"),
    (r"\binternazionale\b", "inter"), (r"\binter milan\b", "inter"),
    (r"\bac milan\b", "milan"), (r"\bhellas verona\b", "verona"),
    (r"\bcomo 1907\b", "como"), (r"\bparma calcio\b", "parma"),
    (r"\bgenoa cfc\b", "genoa"), (r"\bvenezia fc\b", "venezia"),
    (r"\b1 fc\b", ""), (r"\bfc\b", ""), (r"\bcf\b", ""), (r"\bsc\b", ""), (r"\bsv\b", ""),
    (r"\bac\b", ""), (r"\bas\b", ""), (r"\bus\b", ""), (r"\bud\b", ""), (r"\bcd\b", ""),
    (r"\brc\b", ""), (r"\bsd\b", ""), (r"\brcd\b", ""), (r"\bscf\b", ""), (r"\btsv\b", ""),
    (r"\bvfb\b", ""), (r"\bvfl\b", ""), (r"\bssc\b", ""), (r"\bogc\b", ""), (r"\baj\b", ""),
    (r"\bosc\b", ""), (r"\bsco\b", ""), (r"\bfk\b", ""), (r"\bsk\b", ""), (r"\bsl\b", ""),
    (r"\bafc\b", ""), (r"\btsg\b", ""), (r"\bfsv\b", ""), (r"\brb\b", ""), (r"\bcalcio\b", ""),
    (r"\balbion\b", ""), (r"\bhotspur\b", ""), (r"\bwanderers\b", ""), (r"\brovers\b", ""),
    (r"\b04\b", ""), (r"\b1899\b", ""), (r"\bde\b", ""), (r"\bst\b", "saint"),
]


def norm_team(s: str) -> str:
    s = unicodedata.normalize("NFKD", str(s or "")).encode("ascii", "ignore").decode("ascii").lower()
    s = re.sub(r"[^a-z0-9 ]+", " ", s)
    s = re.sub(r"\s+", " ", s).strip()
    for pat, rep in TEAM_REPS:
        s = re.sub(pat, rep, s)
    s = re.sub(r"\s+", " ", s).strip()
    return s


def team_sim(a: str, b: str) -> float:
    if not a or not b:
        return 0.0
    if a == b:
        return 1.0
    # Careful substring match: avoid matching 'milan' inside 'inter milan' or 'united' inside 'manchester united'
    if (len(a) >= 5 and len(b) >= 5) and (a in b or b in a):
        # ensure token boundary
        ta, tb = set(a.split()), set(b.split())
        if ta.issubset(tb) or tb.issubset(ta):
            # Penalize ambiguous short city/club clashes like 'manchester' vs 'manchester united'
            if abs(len(ta) - len(tb)) <= 1 and min(len(ta), len(tb)) >= 1:
                if a not in {"united", "city", "real", "inter", "milan", "madrid", "manchester", "sheffield", "dundee", "bristol", "paris"} and \
                   b not in {"united", "city", "real", "inter", "milan", "madrid", "manchester", "sheffield", "dundee", "bristol", "paris"}:
                    return 0.92
    ta, tb = set(a.split()), set(b.split())
    jac = len(ta & tb) / max(1, len(ta | tb))
    # Character bigram dice similarity
    ba = {a[i:i+2] for i in range(max(0, len(a) - 1))}
    bb = {b[i:i+2] for i in range(max(0, len(b) - 1))}
    dice = (2.0 * len(ba & bb) / max(1, len(ba) + len(bb))) if (ba and bb) else 0.0
    return max(jac, dice)


def _prod_canon_team(s: str) -> str:
    """Exact team canonicalizer from C:/dev/betting/scripts/price_football_props.py."""
    s = unicodedata.normalize("NFKD", str(s or "")).encode("ascii", "ignore").decode("ascii")
    s = re.sub(r"\b(fc|cf|afc|sc|ac|as|us|ss|rc|cd|ud|sd|sv|vfl|vfb|tsg|fsv|rb|fk|sk|bk|if)\b", " ", s.lower())
    n = re.sub(r"[^a-z0-9]+", " ", s).strip()
    aliases = {
        "man united": "manchester united", "man utd": "manchester united", "man city": "manchester city",
        "nottm forest": "nottingham forest", "nott m forest": "nottingham forest",
        "wolves": "wolverhampton", "wolverhampton wanderers": "wolverhampton",
        "spurs": "tottenham", "tottenham hotspur": "tottenham",
        "west ham united": "west ham", "newcastle united": "newcastle",
        "brighton and hove albion": "brighton", "leeds united": "leeds",
        "leicester city": "leicester", "sheffield utd": "sheffield united",
        "west bromwich albion": "west brom", "qpr": "queens park rangers",
        "ath madrid": "atletico madrid", "ath bilbao": "athletic bilbao",
        "betis": "real betis", "sociedad": "real sociedad",
        "ein frankfurt": "eintracht frankfurt", "m gladbach": "borussia monchengladbach",
        "monchengladbach": "borussia monchengladbach", "dortmund": "borussia dortmund",
        "leverkusen": "bayer leverkusen", "bayern munich": "bayern munchen",
        "psg": "paris saint germain", "paris sg": "paris saint germain",
        "st etienne": "saint etienne", "inter": "inter milan",
        "internazionale": "inter milan", "milan": "ac milan", "verona": "hellas verona",
    }
    return aliases.get(n, n)


def load_football_data(seasons: tuple[str, ...] = ALL_FD_SEASONS) -> pd.DataFrame:
    frames = []
    for sdir in seasons:
        p = FD_ROOT / sdir
        if not p.exists():
            continue
        for f in sorted(p.glob("*.csv")):
            try:
                df = pd.read_csv(f, encoding="latin1", on_bad_lines="skip")
            except Exception:
                continue
            if not {"Date", "HomeTeam", "AwayTeam", "HC", "AC"}.issubset(df.columns):
                continue
            cols = ["Date", "HomeTeam", "AwayTeam", "HC", "AC"]
            for opt in ("HS", "AS", "FTHG", "FTAG"):
                if opt in df.columns:
                    cols.append(opt)
            sub = df[cols].copy()
            for c in ("HC", "AC", "HS", "AS", "FTHG", "FTAG"):
                if c in sub.columns:
                    sub[c] = pd.to_numeric(sub[c], errors="coerce")
            sub = sub.dropna(subset=["HC", "AC"])
            sub["league"] = f.stem.split("_")[0]
            sub["cc"] = sub["league"].map(LG_TO_CC).fillna("")
            sub["dt"] = pd.to_datetime(sub["Date"], dayfirst=True, errors="coerce")
            sub["season"] = sdir
            sub["season_end_year"] = int(sdir[:4]) + 1
            frames.append(sub)

    all_m = pd.concat(frames, ignore_index=True).dropna(subset=["dt"])
    all_m["tot_corners"] = all_m["HC"] + all_m["AC"]
    all_m = all_m.sort_values(["dt", "league", "HomeTeam", "AwayTeam"]).reset_index(drop=True)
    all_m["fd_idx"] = np.arange(len(all_m), dtype=int)
    return all_m


def run_strict_walkforward_kalman_prod(all_m: pd.DataFrame) -> pd.DataFrame:
    """Strictly time-forward date-batched reproduction of `price_football_props.py` Kalman-NB.

    Guarantees ZERO future data:
      - League baselines (bh, ba) are strictly causal expanding means from dates `< dt`
        with prior-free shrinkage `(15 * 5.4, 15 * 4.4)`.
      - Team Kalman states (`att`, `def`, `att_v`, `def_v`) are read strictly BEFORE
        any match on date `dt` is observed, and updated strictly AFTER all matches on `dt`.
      - Uses exact hyperparameters from `price_football_props.py`:
        `phi=0.975, q_match=0.0012, init_v=0.03, season_decay=0.65, season_v_add=0.015 (cap 0.04)`,
        `NB_DISP_R=55.0`.
      - Also tracks strictly causal expanding MLE NB dispersion `r_mle` fit ONLY on prior
        seasons (`< season_end_year`) as a zero-lookahead diagnostic arm.
    """
    phi = 0.975
    q_match = 0.0012
    w0 = 15.0
    prior_h, prior_a = 5.4, 4.4

    teams: dict[str, dict[str, float]] = {}
    last_season: dict[str, str] = {}
    lg_sum_h: dict[str, float] = {}
    lg_sum_a: dict[str, float] = {}
    lg_cnt: dict[str, float] = {}

    # Also track a strictly causal rolling-10 baseline for internal sanity comparison
    rb_for: dict[str, list[float]] = {}
    rb_ag: dict[str, list[float]] = {}

    def _preview_team(t: str, season: str) -> dict[str, float]:
        if t not in teams:
            return {"att": 0.0, "att_v": 0.03, "def": 0.0, "def_v": 0.03, "n": 0.0}
        st = dict(teams[t])
        if last_season.get(t) != season:
            st["att"] *= 0.65
            st["def"] *= 0.65
            st["att_v"] = min(st["att_v"] + 0.015, 0.04)
            st["def_v"] = min(st["def_v"] + 0.015, 0.04)
        return st

    def _get_mut_team(t: str, season: str) -> dict[str, float]:
        if t not in teams:
            teams[t] = {"att": 0.0, "att_v": 0.03, "def": 0.0, "def_v": 0.03, "n": 0.0}
            last_season[t] = season
        elif last_season.get(t) != season:
            teams[t]["att"] *= 0.65
            teams[t]["def"] *= 0.65
            teams[t]["att_v"] = min(teams[t]["att_v"] + 0.015, 0.04)
            teams[t]["def_v"] = min(teams[t]["def_v"] + 0.015, 0.04)
            last_season[t] = season
        return teams[t]

    n = len(all_m)
    mu_tot_pred = np.full(n, np.nan)
    mu_h_arr = np.full(n, np.nan)
    mu_a_arr = np.full(n, np.nan)
    min_n_arr = np.full(n, np.nan)
    ep_sd_arr = np.full(n, np.nan)
    lg_tot_arr = np.full(n, np.nan)
    roll10_arr = np.full(n, np.nan)

    # Group strictly by date (zero same-day leakage!)
    for dt, day_df in all_m.groupby("dt", sort=True):
        # --- STEP A: Predict ALL matches on date `dt` strictly from states < dt ---
        for idx, r in day_df.iterrows():
            ht = _prod_canon_team(r["HomeTeam"])
            at = _prod_canon_team(r["AwayTeam"])
            lg = str(r["league"])
            sdir = str(r["season"])

            bh = (lg_sum_h.get(lg, 0.0) + w0 * prior_h) / (lg_cnt.get(lg, 0.0) + w0)
            ba = (lg_sum_a.get(lg, 0.0) + w0 * prior_a) / (lg_cnt.get(lg, 0.0) + w0)
            lg_tot_arr[idx] = bh + ba

            h = _preview_team(ht, sdir)
            a = _preview_team(at, sdir)
            # Apply one-step AR(1) prior decay matching fit_kalman_corner_ratings
            h_att = h["att"] * phi
            a_def = a["def"] * phi
            a_att = a["att"] * phi
            h_def = h["def"] * phi
            mu_h = float(np.clip(bh * math.exp(float(np.clip(h_att + a_def, -0.55, 0.55))), 2.2, 10.5))
            mu_a = float(np.clip(ba * math.exp(float(np.clip(a_att + h_def, -0.55, 0.55))), 1.8, 9.5))

            mu_h_arr[idx] = mu_h
            mu_a_arr[idx] = mu_a
            mu_tot_pred[idx] = mu_h + mu_a
            min_n_arr[idx] = min(h["n"], a["n"])
            ep_sd_arr[idx] = math.sqrt(h["att_v"] + a["def_v"] + a["att_v"] + h["def_v"])

            # Rolling-10 causal baseline
            hf = rb_for.get(ht, [])[-10:]
            ha = rb_ag.get(ht, [])[-10:]
            af = rb_for.get(at, [])[-10:]
            aa = rb_ag.get(at, [])[-10:]
            h_for_r = (sum(hf) + 3.0 * bh) / (len(hf) + 3.0)
            h_ag_r = (sum(ha) + 3.0 * ba) / (len(ha) + 3.0)
            a_for_r = (sum(af) + 3.0 * ba) / (len(af) + 3.0)
            a_ag_r = (sum(aa) + 3.0 * bh) / (len(aa) + 3.0)
            m_avg = max(0.5, 0.5 * (bh + ba))
            roll10_arr[idx] = 0.5 * (h_for_r + a_ag_r) * (bh / m_avg) + 0.5 * (a_for_r + h_ag_r) * (ba / m_avg)

        # --- STEP B: Update states AFTER all matches on date `dt` ---
        for idx, r in day_df.iterrows():
            ht = _prod_canon_team(r["HomeTeam"])
            at = _prod_canon_team(r["AwayTeam"])
            lg = str(r["league"])
            sdir = str(r["season"])
            hc = float(r["HC"])
            ac = float(r["AC"])

            bh = (lg_sum_h.get(lg, 0.0) + w0 * prior_h) / (lg_cnt.get(lg, 0.0) + w0)
            ba = (lg_sum_a.get(lg, 0.0) + w0 * prior_a) / (lg_cnt.get(lg, 0.0) + w0)

            h = _get_mut_team(ht, sdir)
            a = _get_mut_team(at, sdir)

            # Home corners observation (exact price_football_props.py update)
            h["att"] *= phi
            a["def"] *= phi
            h["att_v"] = (phi ** 2) * h["att_v"] + q_match
            a["def_v"] = (phi ** 2) * a["def_v"] + q_match
            mu_h_pred = float(np.clip(bh * math.exp(float(np.clip(h["att"] + a["def"], -0.35, 0.35))), 2.5, 9.5))
            ih = float(np.clip((hc - mu_h_pred) / max(mu_h_pred, 2.0), -1.2, 1.2))
            sh = h["att_v"] + a["def_v"] + (1.0 / max(mu_h_pred, 2.0) + 0.06)
            kh_att = h["att_v"] / sh
            ka_def = a["def_v"] / sh
            h["att"] = float(np.clip(h["att"] + kh_att * ih, -0.30, 0.30))
            a["def"] = float(np.clip(a["def"] + ka_def * ih, -0.30, 0.30))
            h["att_v"] = max(0.004, h["att_v"] * (1.0 - kh_att))
            a["def_v"] = max(0.004, a["def_v"] * (1.0 - ka_def))

            # Away corners observation (exact price_football_props.py update)
            a["att"] *= phi
            h["def"] *= phi
            a["att_v"] = (phi ** 2) * a["att_v"] + q_match
            h["def_v"] = (phi ** 2) * h["def_v"] + q_match
            mu_a_pred = float(np.clip(ba * math.exp(float(np.clip(a["att"] + h["def"], -0.35, 0.35))), 2.0, 9.0))
            ia = float(np.clip((ac - mu_a_pred) / max(mu_a_pred, 2.0), -1.2, 1.2))
            sa = a["att_v"] + h["def_v"] + (1.0 / max(mu_a_pred, 2.0) + 0.06)
            ka_att = a["att_v"] / sa
            kh_def = h["def_v"] / sa
            a["att"] = float(np.clip(a["att"] + ka_att * ia, -0.30, 0.30))
            h["def"] = float(np.clip(h["def"] + kh_def * ia, -0.30, 0.30))
            a["att_v"] = max(0.004, a["att_v"] * (1.0 - ka_att))
            h["def_v"] = max(0.004, h["def_v"] * (1.0 - kh_def))

            h["n"] += 1.0
            a["n"] += 1.0

            lg_sum_h[lg] = lg_sum_h.get(lg, 0.0) + hc
            lg_sum_a[lg] = lg_sum_a.get(lg, 0.0) + ac
            lg_cnt[lg] = lg_cnt.get(lg, 0.0) + 1.0

            rb_for.setdefault(ht, []).append(hc)
            rb_ag.setdefault(ht, []).append(ac)
            rb_for.setdefault(at, []).append(ac)
            rb_ag.setdefault(at, []).append(hc)

    out = all_m.copy()
    out["mu_h"] = mu_h_arr
    out["mu_a"] = mu_a_arr
    out["mu_tot"] = mu_tot_pred
    out["min_n"] = min_n_arr
    out["ep_sd"] = ep_sd_arr
    out["lg_tot"] = lg_tot_arr
    out["mu_roll10"] = roll10_arr

    # Strictly causal expanding-season MLE NB dispersion `r_mle` (fit strictly on < season_end_year)
    r_mle = np.full(n, NB_DISP_R_PROD)
    for yr in sorted(out["season_end_year"].unique()):
        tr = out[(out["season_end_year"] < yr) & (out["min_n"] >= 5)]
        if len(tr) >= 500:
            y_tr = tr["tot_corners"].to_numpy(dtype=float)
            m_tr = np.maximum(0.5, tr["mu_tot"].to_numpy(dtype=float))
            def _nll(log_r: float) -> float:
                rv = math.exp(log_r)
                p = rv / (rv + m_tr)
                return -float(np.mean(nbinom.logpmf(y_tr, rv, p)))
            opt = minimize_scalar(_nll, bounds=(math.log(5.0), math.log(500.0)), method="bounded")
            r_fit = math.exp(float(opt.x))
            r_mle[out["season_end_year"].to_numpy() == yr] = r_fit
    out["r_mle"] = r_mle
    return out


def nb_prob_ge(mu: np.ndarray | float, k_min: int, r: np.ndarray | float = NB_DISP_R_PROD) -> np.ndarray:
    mu_a = np.maximum(np.asarray(mu, dtype=float), 0.1)
    r_a = np.asarray(r, dtype=float)
    p_nb = r_a / (r_a + mu_a)
    return 1.0 - nbinom.cdf(k_min - 1, r_a, p_nb)


# ==============================================================================
# 3. Matching Betfair Corners -> Football-Data (Strictly Outcome-Blind + Verified)
# ==============================================================================

def match_betfair_to_fd(bf: pd.DataFrame, fd: pd.DataFrame) -> pd.DataFrame:
    """Match Betfair events to football-data purely on (country, date+-1d, team names),
    NEVER using outcome/settlement to filter, then verify settlement across every market!
    """
    bf_ev = bf[["event_id", "event_name", "country_code", "bf_date"]].drop_duplicates("event_id").copy()
    sp = bf_ev["event_name"].astype(str).str.split(" v ", n=1, expand=True)
    bf_ev["ev_home"] = sp[0].str.strip()
    bf_ev["ev_away"] = sp[1].str.strip() if sp.shape[1] > 1 else ""
    bf_ev = bf_ev[bf_ev["ev_home"].ne("") & bf_ev["ev_away"].ne("")].copy()
    bf_ev["bf_dt"] = pd.to_datetime(bf_ev["bf_date"], errors="coerce")
    bf_ev = bf_ev.dropna(subset=["bf_dt"])
    bf_ev["bh"] = bf_ev["ev_home"].map(norm_team)
    bf_ev["ba"] = bf_ev["ev_away"].map(norm_team)

    min_dt = bf_ev["bf_dt"].min() - pd.Timedelta(days=2)
    max_dt = bf_ev["bf_dt"].max() + pd.Timedelta(days=2)
    fd_win = fd[(fd["dt"] >= min_dt) & (fd["dt"] <= max_dt) & fd["cc"].isin(COUNTRIES)].copy()
    fd_win["fh"] = fd_win["HomeTeam"].map(norm_team)
    fd_win["fa"] = fd_win["AwayTeam"].map(norm_team)

    cands = []
    for sh in (-1, 0, 1):
        tmp = bf_ev.copy()
        tmp["dt"] = tmp["bf_dt"] + pd.Timedelta(days=sh)
        tmp["dgap"] = abs(sh)
        m = tmp.merge(fd_win[["fd_idx", "cc", "dt", "league", "season", "HomeTeam", "AwayTeam", "fh", "fa", "HC", "AC", "tot_corners"]],
                      left_on=["country_code", "dt"], right_on=["cc", "dt"], how="inner")
        if not m.empty:
            cands.append(m)
    if not cands:
        return pd.DataFrame()
    cand = pd.concat(cands, ignore_index=True)

    # Compute pairwise team similarities
    sh_vals = [team_sim(a, b) for a, b in zip(cand["bh"], cand["fh"])]
    sa_vals = [team_sim(a, b) for a, b in zip(cand["ba"], cand["fa"])]
    cand["sh"] = sh_vals
    cand["sa"] = sa_vals
    cand["min_sim"] = np.minimum(cand["sh"], cand["sa"])
    cand["mean_sim"] = 0.5 * (cand["sh"] + cand["sa"])

    good_ev = cand[(cand["min_sim"] >= 0.55) & (cand["mean_sim"] >= 0.70)].copy()
    good_ev = good_ev.sort_values(["mean_sim", "min_sim", "dgap"], ascending=[False, False, True])
    good_ev = good_ev.drop_duplicates("event_id", keep="first")
    good_ev = good_ev.drop_duplicates("fd_idx", keep="first")

    # Join all corner markets for matched events
    merged = bf.merge(
        good_ev[["event_id", "fd_idx", "mean_sim", "min_sim", "dgap"]],
        on="event_id",
        how="inner",
    ).merge(fd, on="fd_idx", how="inner")

    # Verify exact settlement on EVERY matched settled market!
    def _expected_won(row: pd.Series) -> float:
        tc = float(row["tot_corners"])
        mt = row["market_type"]
        if mt == "OVER_UNDER_85_CORNR":
            return 1.0 if tc > 8.5 else 0.0
        if mt == "OVER_UNDER_105_CORNR":
            return 1.0 if tc > 10.5 else 0.0
        if mt == "CORNER_ODDS":
            if tc <= 9:
                return 0.0
            if tc <= 12:
                return 1.0
            return 2.0
        return float("nan")

    merged["exp_won"] = merged.apply(_expected_won, axis=1)
    settled = merged[merged["won"].notna()].copy()
    mism = settled[settled["won"] != settled["exp_won"]].copy()

    def _dist_to_boundary(row: pd.Series) -> float:
        tc = float(row["tot_corners"])
        mt = row["market_type"]
        if mt == "OVER_UNDER_85_CORNR":
            return abs(tc - 8.5)
        if mt == "OVER_UNDER_105_CORNR":
            return abs(tc - 10.5)
        if mt == "CORNER_ODDS":
            return min(abs(tc - 9.5), abs(tc - 12.5))
        return 99.0

    mism_ge2 = 0
    if len(mism) > 0:
        mism["bdist"] = mism.apply(_dist_to_boundary, axis=1)
        mism_ge2 = int((mism["bdist"] > 1.5).sum())

    print(
        f"\n=== MATCHING & SETTLEMENT VERIFICATION ===\n"
        f"  Matched unique events: {merged['event_id'].nunique()} / {len(fd_win)} football-data matches "
        f"({100.0 * merged['event_id'].nunique() / max(1, len(fd_win)):.1f}%)\n"
        f"  Matched corner markets (total): {len(merged)} | settled: {len(settled)}\n"
        f"  EXACT SETTLEMENT AGREEMENT vs football-data (HC + AC): {len(settled) - len(mism)} / {len(settled)} "
        f"({100.0 * (1.0 - len(mism) / max(1, len(settled))):.3f}%)\n"
        f"  Discrepancies: total={len(mism)} | +-1 corner Opta-vs-FD boundary feed diffs={len(mism) - mism_ge2} | "
        f">=2 corner / true fixture mismatches={mism_ge2}",
        flush=True,
    )
    if len(mism) > 0:
        print("  Sample settlement diffs (first 10):")
        for _, r in mism.head(10).iterrows():
            print(
                f"    {r['bf_date']} {r['league']} | BF='{r['event_name']}' vs FD='{r['HomeTeam']} v {r['AwayTeam']}' | "
                f"{r['market_type']} HC={int(r['HC'])} AC={int(r['AC'])} tot={int(r['tot_corners'])} | "
                f"bf_won={r['won']} exp_won={r['exp_won']} bdist={r['bdist']:.1f} sim={r['min_sim']:.2f}"
            )
    return merged


# ==============================================================================
# 4. Statistical Evaluation (Log-Loss, Clustered Paired Bootstrap, Net-2% ROI)
# ==============================================================================

def binary_ll(y: np.ndarray, p: np.ndarray) -> np.ndarray:
    pc = np.clip(p, 1e-6, 1.0 - 1e-6)
    return -(y * np.log(pc) + (1.0 - y) * np.log(1.0 - pc))


def multiclass_ll(y_idx: np.ndarray, probs: np.ndarray) -> np.ndarray:
    yi = y_idx.astype(int)
    p = np.clip(probs[np.arange(len(yi)), yi], 1e-6, 1.0 - 1e-6)
    return -np.log(p)


def paired_bootstrap_ci(
    diff: np.ndarray,
    cluster_ids: np.ndarray | None = None,
    n_boot: int = 4000,
    seed: int = 42,
) -> dict[str, float]:
    """Paired bootstrap 95% CI and two-sided p-value (match-clustered if cluster_ids provided)."""
    diff = np.asarray(diff, dtype=float)
    ok = np.isfinite(diff)
    diff = diff[ok]
    if cluster_ids is not None:
        cids = np.asarray(cluster_ids)[ok]
        # Aggregate sums & counts per cluster (match) so resampling clusters preserves within-match correlation
        df_c = pd.DataFrame({"c": cids, "d": diff})
        grp = df_c.groupby("c", sort=False)["d"].agg(["sum", "count"])
        sums = grp["sum"].to_numpy(dtype=float)
        cnts = grp["count"].to_numpy(dtype=float)
        nc = len(sums)
        if nc < 10:
            return {"mean": float(np.mean(diff)), "ci_lo": float("nan"), "ci_hi": float("nan"), "p_val": 1.0}
        rng = np.random.default_rng(seed)
        idx = rng.integers(0, nc, size=(n_boot, nc))
        bmeans = sums[idx].sum(axis=1) / cnts[idx].sum(axis=1)
    else:
        n = len(diff)
        if n < 10:
            return {"mean": float(np.mean(diff)), "ci_lo": float("nan"), "ci_hi": float("nan"), "p_val": 1.0}
        rng = np.random.default_rng(seed)
        idx = rng.integers(0, n, size=(n_boot, n))
        bmeans = diff[idx].mean(axis=1)

    dm = float(np.mean(diff))
    ci_lo, ci_hi = float(np.percentile(bmeans, 2.5)), float(np.percentile(bmeans, 97.5))
    # Two-sided p-value via centered bootstrap distribution
    p_val = float(np.mean(np.abs(bmeans - dm) >= abs(dm)))
    return {"mean": dm, "ci_lo": ci_lo, "ci_hi": ci_hi, "p_val": p_val}


def eval_binary_roi(
    y: np.ndarray,
    pm: np.ndarray,
    pk: np.ndarray,
    od_over: np.ndarray,
    od_under: np.ndarray,
    cluster_ids: np.ndarray,
    edge_thr: float = 0.03,
    comm: float = 0.02,
    max_odds: float = 8.0,
    kelly_frac: float = 0.25,
    max_stake: float = 0.05,
) -> dict[str, Any]:
    net_o = 1.0 + (1.0 - comm) * (od_over - 1.0)
    net_u = 1.0 + (1.0 - comm) * (od_under - 1.0)
    b_o = (pm - pk >= edge_thr) & np.isfinite(od_over) & (od_over > 1.01) & (od_over <= max_odds)
    b_u = ((1.0 - pm) - (1.0 - pk) >= edge_thr) & np.isfinite(od_under) & (od_under > 1.01) & (od_under <= max_odds)

    pnl = np.concatenate([
        np.where(y[b_o] == 1, net_o[b_o] - 1.0, -1.0),
        np.where(y[b_u] == 0, net_u[b_u] - 1.0, -1.0),
    ])
    bet_cids = np.concatenate([cluster_ids[b_o], cluster_ids[b_u]])
    nb = len(pnl)
    if nb == 0:
        return {"n_bets": 0, "roi_pct": float("nan"), "units": 0.0, "ci_lo": float("nan"), "ci_hi": float("nan"), "p_val": 1.0, "qk_roi_pct": float("nan")}

    bs = paired_bootstrap_ci(pnl, cluster_ids=bet_cids, n_boot=4000, seed=42)
    # Quarter-Kelly (net 2% comm, capped at 5% bankroll)
    fk_o = np.clip(kelly_frac * (pm[b_o] * net_o[b_o] - 1.0) / np.maximum(net_o[b_o] - 1.0, 1e-6), 0.0, max_stake)
    fk_u = np.clip(kelly_frac * ((1.0 - pm[b_u]) * net_u[b_u] - 1.0) / np.maximum(net_u[b_u] - 1.0, 1e-6), 0.0, max_stake)
    st = np.concatenate([fk_o, fk_u])
    pnl_k = np.concatenate([
        fk_o * np.where(y[b_o] == 1, net_o[b_o] - 1.0, -1.0),
        fk_u * np.where(y[b_u] == 0, net_u[b_u] - 1.0, -1.0),
    ])
    ok_k = st > 0
    qk_roi = float(100.0 * pnl_k[ok_k].sum() / st[ok_k].sum()) if st[ok_k].sum() > 0 else float("nan")
    return {
        "n_bets": nb,
        "n_over_bets": int(b_o.sum()),
        "n_under_bets": int(b_u.sum()),
        "roi_pct": float(100.0 * np.mean(pnl)),
        "units": float(np.sum(pnl)),
        "ci_lo": float(100.0 * bs["ci_lo"]),
        "ci_hi": float(100.0 * bs["ci_hi"]),
        "p_val": float(bs["p_val"]),
        "qk_roi_pct": qk_roi,
    }


def eval_3way_roi(
    y: np.ndarray,
    pm: np.ndarray,
    pk: np.ndarray,
    odds: np.ndarray,
    cluster_ids: np.ndarray,
    edge_thr: float = 0.03,
    comm: float = 0.02,
    max_odds: float = 8.0,
) -> dict[str, Any]:
    """Evaluate 3-way CORNER_ODDS flat ROI (best-edge runner per market with edge >= edge_thr, odds <= 8.0)."""
    edges = pm - pk
    # Mask ineligible odds
    elig = np.isfinite(odds) & (odds > 1.01) & (odds <= max_odds)
    masked_edges = np.where(elig, edges, -999.0)
    best_j = np.argmax(masked_edges, axis=1)
    best_e = masked_edges[np.arange(len(y)), best_j]
    take = best_e >= edge_thr
    if int(take.sum()) == 0:
        return {"n_bets": 0, "roi_pct": float("nan"), "units": 0.0, "ci_lo": float("nan"), "ci_hi": float("nan"), "p_val": 1.0}
    od_t = odds[take, best_j[take]]
    net_od = 1.0 + (1.0 - comm) * (od_t - 1.0)
    pnl = np.where(y[take] == best_j[take], net_od - 1.0, -1.0)
    bs = paired_bootstrap_ci(pnl, cluster_ids=cluster_ids[take], n_boot=4000, seed=42)
    return {
        "n_bets": int(take.sum()),
        "roi_pct": float(100.0 * np.mean(pnl)),
        "units": float(np.sum(pnl)),
        "ci_lo": float(100.0 * bs["ci_lo"]),
        "ci_hi": float(100.0 * bs["ci_hi"]),
        "p_val": float(bs["p_val"]),
    }


def compute_ece(y: np.ndarray, p: np.ndarray, n_bins: int = 10) -> float:
    qs = np.unique(np.quantile(p, np.linspace(0, 1, n_bins + 1)))
    if len(qs) < 3:
        return float(abs(np.mean(y) - np.mean(p)))
    bins = np.digitize(p, qs[1:-1], right=True)
    ece = 0.0
    n = len(y)
    for b in range(len(qs) - 1):
        m = bins == b
        if m.any():
            ece += (m.sum() / n) * abs(float(np.mean(y[m])) - float(np.mean(p[m])))
    return float(ece)


def verdict_label(delta_ll: float, ci_lo: float, ci_hi: float, p_val: float) -> str:
    if delta_ll < 0 and ci_hi < 0 and p_val < 0.05:
        return "BEATS MARKET"
    if delta_ll > 0 and ci_lo > 0 and p_val < 0.05:
        return "MARKET BETTER"
    return "WITHIN NOISE"


def print_binary_panel(
    df: pd.DataFrame,
    title: str,
    p_model_col: str,
    p_mkt_col: str = "closing_p0_pow",
) -> dict[str, Any]:
    y = df["won"].to_numpy(dtype=float)
    pm = df[p_model_col].to_numpy(dtype=float)
    pk = df[p_mkt_col].to_numpy(dtype=float)
    cids = df["event_id"].to_numpy()
    lm = binary_ll(y, pm)
    lk = binary_ll(y, pk)
    dl = lm - lk
    bs = paired_bootstrap_ci(dl, cluster_ids=cids, n_boot=4000, seed=42)
    roi3 = eval_binary_roi(
        y, pm, pk,
        df["closing_ltp_0"].to_numpy(dtype=float),
        df["closing_ltp_1"].to_numpy(dtype=float),
        cids, edge_thr=0.03, comm=0.02, max_odds=8.0,
    )
    roi2 = eval_binary_roi(
        y, pm, pk,
        df["closing_ltp_0"].to_numpy(dtype=float),
        df["closing_ltp_1"].to_numpy(dtype=float),
        cids, edge_thr=0.02, comm=0.02, max_odds=8.0,
    )
    roi5 = eval_binary_roi(
        y, pm, pk,
        df["closing_ltp_0"].to_numpy(dtype=float),
        df["closing_ltp_1"].to_numpy(dtype=float),
        cids, edge_thr=0.05, comm=0.02, max_odds=8.0,
    )
    ece_m = compute_ece(y, pm)
    ece_k = compute_ece(y, pk)
    # 50/50 logit blend & optimal blend weight a* in [0, 1]
    lgt = lambda v: np.log(np.clip(v, 1e-6, 1.0 - 1e-6) / (1.0 - np.clip(v, 1e-6, 1.0 - 1e-6)))
    sig = lambda z: 1.0 / (1.0 + np.exp(-np.clip(z, -20.0, 20.0)))
    lm_s, lk_s = lgt(pm), lgt(pk)
    ll_50 = float(np.mean(binary_ll(y, sig(0.5 * lm_s + 0.5 * lk_s))))
    opt_a = minimize_scalar(lambda w: float(np.mean(binary_ll(y, sig(w * lm_s + (1.0 - w) * lk_s)))), bounds=(0.0, 1.0), method="bounded")
    a_star = float(opt_a.x)
    ll_astar = float(opt_a.fun)
    verd = verdict_label(bs["mean"], bs["ci_lo"], bs["ci_hi"], bs["p_val"])
    n_matches = int(df["event_id"].nunique())
    n_mkts = len(df)
    print(f"\n--- {title} (matches={n_matches}, markets={n_mkts} | mean_ov={df['closing_ov'].mean():.4f}) ---")
    print(
        f"  model_ll={lm.mean():.5f} | market_ll={lk.mean():.5f} | delta_ll={bs['mean']:+.5f} "
        f"| 95% CI [{bs['ci_lo']:+.5f}, {bs['ci_hi']:+.5f}] | p_val={bs['p_val']:.4f} | VERDICT={verd}"
    )
    print(
        f"  Blend Check: 50/50 LL={ll_50:.5f} (vs Mkt={ll_50 - lk.mean():+.5f}) | "
        f"Optimal a*={a_star:.3f} (LL={ll_astar:.5f}, vs Mkt={ll_astar - lk.mean():+.5f})"
    )
    print(
        f"  Calibration: Actual Over={100*y.mean():.2f}% | Model Over={100*pm.mean():.2f}% (err={100*(pm.mean()-y.mean()):+.2f}pp, ECE={100*ece_m:.2f}pp) "
        f"| Market Over={100*pk.mean():.2f}% (err={100*(pk.mean()-y.mean()):+.2f}pp, ECE={100*ece_k:.2f}pp)"
    )
    print(
        f"  ROI (net 2% comm, Cap<=$8): "
        f">=3pp: n={roi3['n_bets']} ({roi3.get('n_over_bets',0)}O/{roi3.get('n_under_bets',0)}U) "
        f"Flat={roi3['roi_pct']:+.2f}% ({roi3['units']:+.1f}u, 95% CI [{roi3['ci_lo']:+.2f}%, {roi3['ci_hi']:+.2f}%], p={roi3['p_val']:.4f}) QK={roi3['qk_roi_pct']:+.2f}%"
    )
    print(
        f"    Ladder: >=2pp n={roi2['n_bets']} Flat={roi2['roi_pct']:+.2f}% ({roi2['units']:+.1f}u) | "
        f">=5pp n={roi5['n_bets']} Flat={roi5['roi_pct']:+.2f}% ({roi5['units']:+.1f}u)"
    )
    return {
        "n_matches": n_matches,
        "n_markets": n_mkts,
        "model_ll": float(lm.mean()),
        "market_ll": float(lk.mean()),
        "delta_ll": float(bs["mean"]),
        "ci_lo": float(bs["ci_lo"]),
        "ci_hi": float(bs["ci_hi"]),
        "p_val": float(bs["p_val"]),
        "verdict": verd,
        "blend_50_ll": ll_50,
        "a_star": a_star,
        "a_star_ll": ll_astar,
        "actual_over_pct": float(100.0 * y.mean()),
        "model_over_pct": float(100.0 * pm.mean()),
        "mkt_over_pct": float(100.0 * pk.mean()),
        "model_ece_pp": float(100.0 * ece_m),
        "mkt_ece_pp": float(100.0 * ece_k),
        "roi_cap8_3pp": roi3,
        "roi_cap8_2pp": roi2,
        "roi_cap8_5pp": roi5,
    }


def run_evaluation(ov_lo: float = 0.98, ov_hi: float = 1.10) -> None:
    if not OUT_PARQUET.exists():
        raise FileNotFoundError(f"Missing {OUT_PARQUET}. Run with --download --parse first.")
    bf = pd.read_parquet(OUT_PARQUET)
    print(f"Loaded {len(bf)} parsed Betfair corner markets ({bf['bf_date'].min()} .. {bf['bf_date'].max()})", flush=True)

    # 1. Run strictly causal walk-forward on ALL football-data seasons (2021-22..2026-27 warmup)
    fd_all = load_football_data(ALL_FD_SEASONS)
    print(f"Loaded {len(fd_all)} football-data matches across {fd_all['league'].nunique()} leagues ({fd_all['dt'].min().date()} .. {fd_all['dt'].max().date()})", flush=True)
    fd_wf = run_strict_walkforward_kalman_prod(fd_all)

    # Also check sensitivity with exact PROD_FD_SEASONS (2024-25..2026-27)
    fd_prod_only = run_strict_walkforward_kalman_prod(load_football_data(PROD_FD_SEASONS))
    fd_wf = fd_wf.merge(
        fd_prod_only[["dt", "league", "HomeTeam", "AwayTeam", "mu_tot", "min_n"]].rename(
            columns={"mu_tot": "mu_tot_2427", "min_n": "min_n_2427"}
        ),
        on=["dt", "league", "HomeTeam", "AwayTeam"],
        how="left",
    )

    print("Expanding-MLE NB dispersion by season (strictly < season_end_year):")
    print(fd_wf.groupby("season")["r_mle"].first().to_dict())

    # 2. Outcome-blind match + exact settlement check
    m = match_betfair_to_fd(bf, fd_wf)
    if m.empty:
        raise RuntimeError("No matched markets!")

    # Filter to settled (scoring against official Betfair settlement `won`, excluding only any >=2 corner true mismatch),
    # liquid closing prices, and production min_n >= 10
    m = m[m["won"].notna()].copy()
    m_liq = m[m["closing_ov"].between(ov_lo, ov_hi) & (m["min_n"] >= 10)].copy()

    # Compute model probabilities (Production Kalman-NB r=55, Expanding-MLE r, and Rolling-10 NB r=55)
    for col_mu, r_col_or_val, pfx in [
        ("mu_tot", NB_DISP_R_PROD, "p_kal55"),
        ("mu_tot", "r_mle", "p_kalmle"),
        ("mu_roll10", NB_DISP_R_PROD, "p_roll55"),
        ("lg_tot", NB_DISP_R_PROD, "p_lg55"),
        ("mu_tot_2427", NB_DISP_R_PROD, "p_kal2427"),
    ]:
        mu_v = m_liq[col_mu].to_numpy(dtype=float)
        rv = m_liq[r_col_or_val].to_numpy(dtype=float) if isinstance(r_col_or_val, str) else r_col_or_val
        p_ge9 = nb_prob_ge(mu_v, 9, rv)
        p_ge10 = nb_prob_ge(mu_v, 10, rv)
        p_ge11 = nb_prob_ge(mu_v, 11, rv)
        p_ge13 = nb_prob_ge(mu_v, 13, rv)
        # Binary Over prob
        m_liq[f"{pfx}_over"] = np.where(
            m_liq["market_type"] == "OVER_UNDER_85_CORNR", p_ge9,
            np.where(m_liq["market_type"] == "OVER_UNDER_105_CORNR", p_ge11, np.nan),
        )
        # 3-way bin probs
        m_liq[f"{pfx}_b0"] = 1.0 - p_ge10
        m_liq[f"{pfx}_b1"] = p_ge10 - p_ge13
        m_liq[f"{pfx}_b2"] = p_ge13

    print(f"\n==========================================================================")
    print(f"STRICT TIME-FORWARD OOS BETFAIR CLOSING BENCHMARK: FOOTBALL TOTAL CORNERS")
    print(f"  Liquidity filter: {ov_lo:.2f} <= closing_ov <= {ov_hi:.2f} | min_matches >= 10 | zero lookahead")
    print(f"  Date span: {m_liq['bf_date'].min()} .. {m_liq['bf_date'].max()}")
    print(f"  Unique matches: {m_liq['event_id'].nunique()} | Total corner markets: {len(m_liq)}")
    print(f"==========================================================================")

    bin_df = m_liq[m_liq["market_type"].isin(["OVER_UNDER_85_CORNR", "OVER_UNDER_105_CORNR"])].copy()
    ou85 = bin_df[bin_df["market_type"] == "OVER_UNDER_85_CORNR"].copy()
    ou105 = bin_df[bin_df["market_type"] == "OVER_UNDER_105_CORNR"].copy()
    tri = m_liq[m_liq["market_type"] == "CORNER_ODDS"].copy()

    summary: dict[str, Any] = {
        "ov_band": [ov_lo, ov_hi],
        "date_min": str(m_liq["bf_date"].min()),
        "date_max": str(m_liq["bf_date"].max()),
        "total_unique_matches": int(m_liq["event_id"].nunique()),
        "total_markets": int(len(m_liq)),
    }

    # --- PRIMARY: Exact Production Kalman-NB (r=55.0, causal 2021-27) ---
    summary["pooled_binary_kal55"] = print_binary_panel(bin_df, "POOLED BINARY O/U (8.5 + 10.5) — Kalman-NB (Prod r=55)", "p_kal55_over")
    summary["ou85_kal55"] = print_binary_panel(ou85, "OVER/UNDER 8.5 CORNERS — Kalman-NB (Prod r=55)", "p_kal55_over")
    summary["ou105_kal55"] = print_binary_panel(ou105, "OVER/UNDER 10.5 CORNERS — Kalman-NB (Prod r=55)", "p_kal55_over")

    # --- SENSITIVITY ARMS on Pooled Binary O/U ---
    summary["pooled_binary_kalmle"] = print_binary_panel(bin_df, "POOLED BINARY O/U — Kalman-NB (Expanding-MLE r)", "p_kalmle_over")
    summary["pooled_binary_roll55"] = print_binary_panel(bin_df, "POOLED BINARY O/U — Rolling-10 NB (r=55)", "p_roll55_over")
    summary["pooled_binary_lg55"] = print_binary_panel(bin_df, "POOLED BINARY O/U — Causal League Mean NB (r=55)", "p_lg55_over")

    bin_2427 = bin_df[bin_df["min_n_2427"].fillna(0) >= 10].copy()
    if len(bin_2427) >= 50:
        summary["pooled_binary_2427_only"] = print_binary_panel(
            bin_2427, "POOLED BINARY O/U — Kalman-NB (2024-27 Warmup Only, min_n>=10)", "p_kal2427_over"
        )

    # --- 3-WAY CORNER_ODDS (9 or less / 10-12 / 13 or more) ---
    if len(tri) >= 30:
        y3 = tri["won"].to_numpy(dtype=int)
        pm3 = tri[["p_kal55_b0", "p_kal55_b1", "p_kal55_b2"]].to_numpy(dtype=float)
        pk3 = tri[["closing_p0_pow", "closing_p1_pow", "closing_p2_pow"]].to_numpy(dtype=float)
        od3 = tri[["closing_ltp_0", "closing_ltp_1", "closing_ltp_2"]].to_numpy(dtype=float)
        lm3 = multiclass_ll(y3, pm3)
        lk3 = multiclass_ll(y3, pk3)
        bs3 = paired_bootstrap_ci(lm3 - lk3, cluster_ids=tri["event_id"].to_numpy(), n_boot=4000, seed=42)
        roi3w = eval_3way_roi(y3, pm3, pk3, od3, tri["event_id"].to_numpy(), edge_thr=0.03, comm=0.02, max_odds=8.0)
        verd3 = verdict_label(bs3["mean"], bs3["ci_lo"], bs3["ci_hi"], bs3["p_val"])
        print(f"\n--- 3-WAY CORNER_ODDS (<=9 / 10-12 / >=13) — Kalman-NB (Prod r=55) (n={len(tri)}, mean_ov={tri['closing_ov'].mean():.4f}) ---")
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
            f"  ROI (net 2% comm, Cap<=$8, >=3pp best-edge): n={roi3w['n_bets']} "
            f"Flat={roi3w['roi_pct']:+.2f}% ({roi3w['units']:+.1f}u, 95% CI [{roi3w['ci_lo']:+.2f}%, {roi3w['ci_hi']:+.2f}%], p={roi3w['p_val']:.4f})"
        )
        summary["tri_corner_odds_kal55"] = {
            "n_matches": int(len(tri)),
            "model_ll": float(lm3.mean()),
            "market_ll": float(lk3.mean()),
            "delta_ll": float(bs3["mean"]),
            "ci_lo": float(bs3["ci_lo"]),
            "ci_hi": float(bs3["ci_hi"]),
            "p_val": float(bs3["p_val"]),
            "verdict": verd3,
            "roi_cap8_3pp": roi3w,
        }

    # --- LEAGUE & SEASON BREAKDOWN (Pooled Binary O/U, Prod Kalman-NB) ---
    print("\n--- League-by-League Breakdown (Pooled Binary O/U 8.5 + 10.5, Kalman-NB r=55) ---")
    print(f"  {'Lg':4s} | {'Mtc':4s} | {'Mkt':4s} | {'ModLL':7s} | {'MktLL':7s} | {'dLL':8s} | {'p_val':6s} | {'ActO%':6s} | {'ModO%':6s} | {'MktO%':6s} | {'>=3pp Bets & ROI':20s}")
    for lg, g in bin_df.groupby("league"):
        yl = g["won"].to_numpy(dtype=float)
        pml = g["p_kal55_over"].to_numpy(dtype=float)
        pkl = g["closing_p0_pow"].to_numpy(dtype=float)
        lm_l = binary_ll(yl, pml)
        lk_l = binary_ll(yl, pkl)
        bsl = paired_bootstrap_ci(lm_l - lk_l, cluster_ids=g["event_id"].to_numpy(), n_boot=2000, seed=42)
        rl = eval_binary_roi(yl, pml, pkl, g["closing_ltp_0"].to_numpy(float), g["closing_ltp_1"].to_numpy(float), g["event_id"].to_numpy(), 0.03, 0.02, 8.0)
        print(
            f"  {lg:4s} | {g['event_id'].nunique():4d} | {len(g):4d} | {lm_l.mean():.5f} | {lk_l.mean():.5f} | "
            f"{bsl['mean']:+.5f} | {bsl['p_val']:.4f} | {100*yl.mean():5.2f}% | {100*pml.mean():5.2f}% | {100*pkl.mean():5.2f}% | "
            f"{rl['n_bets']:4d}b {rl['roi_pct']:+6.2f}% ({rl['units']:+5.1f}u)"
        )

    print("\n--- Season-by-Season Breakdown (Pooled Binary O/U 8.5 + 10.5, Kalman-NB r=55) ---")
    for szn, g in bin_df.groupby("season"):
        yl = g["won"].to_numpy(dtype=float)
        pml = g["p_kal55_over"].to_numpy(dtype=float)
        pkl = g["closing_p0_pow"].to_numpy(dtype=float)
        lm_l = binary_ll(yl, pml)
        lk_l = binary_ll(yl, pkl)
        bsl = paired_bootstrap_ci(lm_l - lk_l, cluster_ids=g["event_id"].to_numpy(), n_boot=2000, seed=42)
        rl = eval_binary_roi(yl, pml, pkl, g["closing_ltp_0"].to_numpy(float), g["closing_ltp_1"].to_numpy(float), g["event_id"].to_numpy(), 0.03, 0.02, 8.0)
        print(
            f"  {szn:7s} | mtc={g['event_id'].nunique():4d} mkts={len(g):4d} | ModLL={lm_l.mean():.5f} MktLL={lk_l.mean():.5f} "
            f"dLL={bsl['mean']:+.5f} (p={bsl['p_val']:.4f}) | >=3pp: {rl['n_bets']:4d}b {rl['roi_pct']:+6.2f}% ({rl['units']:+5.1f}u)"
        )

    # --- LIQUIDITY SENSITIVITY CHECK (Tight [0.99-1.05] & Broad [0.95-1.15] + n_pre>=10) ---
    print("\n--- Liquidity & Pre-Off Activity Sensitivity (Pooled Binary O/U, Kalman-NB r=55) ---")
    for lbl, sub_m in [
        ("Tight ov [0.99, 1.05]", m[m["market_type"].isin(["OVER_UNDER_85_CORNR", "OVER_UNDER_105_CORNR"]) & m["closing_ov"].between(0.99, 1.05) & (m["min_n"] >= 10)]),
        ("Active n_pre >= 10 & ov [0.98, 1.10]", bin_df[bin_df["n_pre_updates"] >= 10]),
        ("Broad ov [0.95, 1.15]", m[m["market_type"].isin(["OVER_UNDER_85_CORNR", "OVER_UNDER_105_CORNR"]) & m["closing_ov"].between(0.95, 1.15) & (m["min_n"] >= 10)]),
    ]:
        if len(sub_m) < 30:
            continue
        sub_m = sub_m.copy()
        mu_v = sub_m["mu_tot"].to_numpy(dtype=float)
        pm_s = np.where(sub_m["market_type"] == "OVER_UNDER_85_CORNR", nb_prob_ge(mu_v, 9, NB_DISP_R_PROD), nb_prob_ge(mu_v, 11, NB_DISP_R_PROD))
        ys = sub_m["won"].to_numpy(dtype=float)
        pks = sub_m["closing_p0_pow"].to_numpy(dtype=float)
        bs_s = paired_bootstrap_ci(binary_ll(ys, pm_s) - binary_ll(ys, pks), cluster_ids=sub_m["event_id"].to_numpy(), n_boot=2000, seed=42)
        rs = eval_binary_roi(ys, pm_s, pks, sub_m["closing_ltp_0"].to_numpy(float), sub_m["closing_ltp_1"].to_numpy(float), sub_m["event_id"].to_numpy(), 0.03, 0.02, 8.0)
        print(
            f"  {lbl:36s}: mtc={sub_m['event_id'].nunique():4d} mkts={len(sub_m):4d} | "
            f"dLL={bs_s['mean']:+.5f} [{bs_s['ci_lo']:+.5f}, {bs_s['ci_hi']:+.5f}] (p={bs_s['p_val']:.4f}) | "
            f">=3pp: {rs['n_bets']:4d}b {rs['roi_pct']:+6.2f}%"
        )

    # --- CALIBRATION DECILE TABLE (Pooled Binary O/U, Kalman-NB r=55) ---
    print("\n--- Calibration Deciles (Pooled Binary O/U, Kalman-NB r=55 vs Market) ---")
    bin_df["dec"] = pd.qcut(bin_df["p_kal55_over"], 10, duplicates="drop")
    for dec, g in bin_df.groupby("dec", observed=True):
        print(
            f"  {str(dec):18s} | n={len(g):4d} | Model={100*g['p_kal55_over'].mean():5.2f}% "
            f"| Market={100*g['closing_p0_pow'].mean():5.2f}% | Actual={100*g['won'].mean():5.2f}% "
            f"| Mod-Act={100*(g['p_kal55_over'].mean()-g['won'].mean()):+5.2f}pp"
        )

    # --- BETFAIR OPENING (FIRST-BALANCED) DIAGNOSTIC PANEL ---
    m_open = m[
        m["market_type"].isin(["OVER_UNDER_85_CORNR", "OVER_UNDER_105_CORNR"])
        & m["open_bal_ov"].between(ov_lo, ov_hi)
        & m["open_bal_p0_pow"].notna()
        & (m["min_n"] >= 10)
    ].copy()
    if len(m_open) >= 50:
        mu_o = m_open["mu_tot"].to_numpy(dtype=float)
        m_open["p_kal55_over"] = np.where(
            m_open["market_type"] == "OVER_UNDER_85_CORNR",
            nb_prob_ge(mu_o, 9, NB_DISP_R_PROD),
            nb_prob_ge(mu_o, 11, NB_DISP_R_PROD),
        )
        # Temporarily alias open_bal columns so print_binary_panel scores against Opening odds
        m_open_eval = m_open.copy()
        m_open_eval["closing_ov"] = m_open_eval["open_bal_ov"]
        m_open_eval["closing_ltp_0"] = m_open_eval["open_bal_ltp_0"]
        m_open_eval["closing_ltp_1"] = m_open_eval["open_bal_ltp_1"]
        summary["pooled_binary_opening_kal55"] = print_binary_panel(
            m_open_eval, "POOLED BINARY O/U (8.5 + 10.5) vs BETFAIR OPENING (First-Bal) — Kalman-NB (Prod r=55)",
            "p_kal55_over", p_mkt_col="open_bal_p0_pow",
        )

    # --- EXACT SETTLEMENT-MATCHED SENSITIVITY (won == exp_won) ---
    bin_exact = bin_df[bin_df["won"] == bin_df["exp_won"]]
    if len(bin_exact) < len(bin_df):
        ye = bin_exact["won"].to_numpy(float)
        pme = bin_exact["p_kal55_over"].to_numpy(float)
        pke = bin_exact["closing_p0_pow"].to_numpy(float)
        bse = paired_bootstrap_ci(binary_ll(ye, pme) - binary_ll(ye, pke), cluster_ids=bin_exact["event_id"].to_numpy(), n_boot=2000, seed=42)
        print(
            f"\n--- Exact HC+AC Settlement-Verified Subset (n_mkts={len(bin_exact)}/{len(bin_df)}) ---\n"
            f"  model_ll={binary_ll(ye, pme).mean():.5f} | market_ll={binary_ll(ye, pke).mean():.5f} | "
            f"delta_ll={bse['mean']:+.5f} [{bse['ci_lo']:+.5f}, {bse['ci_hi']:+.5f}] (p={bse['p_val']:.4f})"
        )

    # Save machine-readable summary outside git
    out_json = CACHE_ROOT / "betfair_soccer_corners_benchmark_summary.json"
    with open(out_json, "w", encoding="utf-8") as f:
        json.dump(summary, f, indent=2)
    print(f"\nSaved benchmark summary JSON -> {out_json}", flush=True)


def main() -> None:
    ap = argparse.ArgumentParser(description="Strict OOS Betfair Exchange Closing Benchmark for Football Total Corners (Kalman-NB)")
    ap.add_argument("--download", action="store_true", help="Fetch filelist and download Betfair corner .bz2 files.")
    ap.add_argument("--parse", action="store_true", help="Parse cached .bz2 files into betfair_soccer_corners_closing.parquet.")
    ap.add_argument("--eval", action="store_true", help="Run strict walk-forward OOS evaluation.")
    ap.add_argument("--workers", type=int, default=8, help="Parallel workers for download/parse (default 8; avoid >12 for Betfair 429).")
    ap.add_argument("--ov-lo", type=float, default=0.98, help="Min closing overround filter (default 0.98).")
    ap.add_argument("--ov-hi", type=float, default=1.10, help="Max closing overround filter (default 1.10).")
    args = ap.parse_args()

    do_dl, do_parse, do_eval = args.download, args.parse, args.eval
    if not (do_dl or do_parse or do_eval):
        do_eval = True
        if not OUT_PARQUET.exists():
            do_dl = True
            do_parse = True

    if do_dl:
        tok = get_betfair_ssoid()
        fl = fetch_filelist(tok)
        download_files(tok, fl, max_workers=args.workers)
    if do_parse:
        parse_all_bz2(max_workers=args.workers)
    if do_eval:
        run_evaluation(ov_lo=args.ov_lo, ov_hi=args.ov_hi)


if __name__ == "__main__":
    main()
