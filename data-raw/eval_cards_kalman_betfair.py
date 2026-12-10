"""Strictly Leak-Free Football Total Cards & Booking Points Evaluation vs Betfair Closing Benchmark.

Methodology & Anti-Leakage Standard (2026-12-10):
  1. Data Hygiene:
     - Pulls Betfair Exchange Historic `Basic Plan` Soccer `OVER_UNDER_25_CARDS`,
       `OVER_UNDER_35_CARDS`, and `BOOKING_ODDS` (`GB, ES, DE, IT, FR`, `2024-01 .. 2026-11`)
       into `C:/dev/local_odds_cache/betfair/soccer_cards_bz2/` and parses to
       `C:/dev/local_odds_cache/betfair/betfair_soccer_cards_closing.parquet` (strictly outside git).
     - Zero Betfair odds ever enter model training or feature generation.
  2. Exact Settlement Verification:
     - Verifies Betfair binary O/U 2.5 / 3.5 settlement against `football-data.co.uk`
       `HY + AY + HR + AR` (straight red = 1 card, yellow+red = 2 cards) vs `HY + AY + 2*(HR + AR)`
       and `BOOKING_ODDS` (`<=25pts / 30-40pts / >=45pts`) against `10*(HY+AY) + 25*(HR+AR)`.
  3. Tuning Window (ONLY): `date < 2025-07-01` (`2021-22..2024-25`, expanding OOS on
     `2023-24 + 2024-25`). All Kalman hyperparameters, feature selection, and L2 regularization
     were selected and locked strictly on `date < 2025-07-01` BEFORE evaluating `date >= 2025-07-01`.
  4. Untouched Holdout Window (ONE-SHOT): `date >= 2025-07-01` (`2025-26 + 2026-27`).
     Evaluates the locked strictly-causal `< match_date` Kalman-NB Cards model ONCE vs
     Betfair Closing (both Frozen `< 2025-07-01` weights and Expanding season-by-season WF),
     plus the full 2024-26 expanding season-by-season walk-forward.
  5. Strictly Causal Free Features (`football-data.co.uk`, `< match_date`):
     - Team Cards Committed & Drawn unclipped NB log-link Kalman (`HY+HR`, `AY+AR`) +
       causal EWMA (`hl=100`) league baselines.
     - Direct Total-Cards tempo Kalman (`HY+AY+HR+AR`).
     - Direct Total-Fouls tempo Kalman (`HF+AF`).
     - Referee strictly-causal Card-Rate & Card-Per-Foul NB Kalman (`Referee` column — 100%
       populated in GB leagues `E0/E1/SC0`, neutral `0.0` where unavailable).
     - Causal Football Elo (`FTHG, FTAG` -> `elo_diff`, `|elo_diff|` closeness, `elo_sum` tier).
     - Deterministic season progress (`szn_prog`: early-season crackdown -> late-season decline).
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
from scipy.optimize import minimize, minimize_scalar
from scipy.stats import nbinom

THIS_DIR = pathlib.Path(__file__).resolve().parent
if str(THIS_DIR) not in sys.path:
    sys.path.insert(0, str(THIS_DIR))

import eval_corners_kalman_betfair as base

HIST_API_BASE = base.HIST_API_BASE
CACHE_ROOT = base.CACHE_ROOT
BZ2_DIR = CACHE_ROOT / "soccer_cards_bz2"
FILELIST_JSON = CACHE_ROOT / "soccer_cards_filelist_2024_2026.json"
OUT_PARQUET = CACHE_ROOT / "betfair_soccer_cards_closing.parquet"
OUT_SUMMARY_JSON = CACHE_ROOT / "betfair_soccer_cards_holdout_summary.json"

MARKET_TYPES = ("OVER_UNDER_25_CARDS", "OVER_UNDER_35_CARDS", "BOOKING_ODDS")
COUNTRIES = base.COUNTRIES
ALL_FD_SEASONS = base.ALL_FD_SEASONS
HOLDOUT_CUTOFF = "2025-07-01"

# Locked feature sets & regularization (selected strictly on date < 2025-07-01)
FEAT_CARDS = [
    "c_h_att", "c_a_def", "c_a_att", "c_h_def",
    "ktot_c", "ktot_f",
    "ref_c", "ref_cpf",
    "elo_diff", "abs_elo_diff", "elo_sum",
    "szn_prog",
]
FEAT_CARDS_NOREF = [
    "c_h_att", "c_a_def", "c_a_att", "c_h_def",
    "ktot_c", "ktot_f",
    "elo_diff", "abs_elo_diff", "elo_sum",
    "szn_prog",
]
FEAT_RED = ["ktot_c", "ktot_f", "ref_c", "abs_elo_diff", "szn_prog"]
L2_CARDS = 200.0
L2_RED = 300.0


# ==============================================================================
# 1. Betfair Historic Download & Parsing (urllib-only, strictly outside git)
# ==============================================================================

def fetch_cards_filelist(
    tok: str,
    start_ym: tuple[int, int] = (2024, 1),
    end_ym: tuple[int, int] = (2026, 11),
) -> list[str]:
    if FILELIST_JSON.exists():
        data = json.loads(FILELIST_JSON.read_text(encoding="utf-8"))
        if not data.get("errors") and data.get("files"):
            print(f"Loaded cached cards filelist: {len(data['files'])} files -> {FILELIST_JSON}", flush=True)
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
                break
            except Exception as e:
                if attempt == 4:
                    errors.append([y, m, str(e)])
                    print(f"  ERR {y}-{m:02d}: {e}", flush=True)
                time.sleep(2.0 * (attempt + 1))
        time.sleep(0.35)
        m += 1
        if m > 12:
            m = 1
            y += 1

    all_files = sorted(set(all_files))
    FILELIST_JSON.parent.mkdir(parents=True, exist_ok=True)
    FILELIST_JSON.write_text(
        json.dumps({"files": all_files, "market_types": list(MARKET_TYPES), "countries": list(COUNTRIES), "errors": errors}),
        encoding="utf-8",
    )
    print(f"Saved cards filelist ({len(all_files)} files, errors={len(errors)}) -> {FILELIST_JSON}", flush=True)
    return all_files


def download_cards_files(tok: str, remote_paths: list[str], max_workers: int = 8) -> dict[str, int]:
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
    print(f"Download plan: {len(remote_paths)} total | {cached} cached | {len(to_fetch)} to download", flush=True)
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


def parse_single_card_bz2(fp: pathlib.Path) -> dict[str, Any] | None:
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
    if mt not in MARKET_TYPES:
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

        def _bin(d: dict[int, float] | None) -> tuple[float, float, float, float, float]:
            if not d or ov_id not in d or un_id not in d:
                return (float("nan"),) * 5
            oo, ou = d[ov_id], d[un_id]
            if oo <= 1.0 or ou <= 1.0:
                return (float("nan"),) * 5
            ov = (1.0 / oo) + (1.0 / ou)
            p_pow = base.power_devig([oo, ou])[0]
            p_mul = (1.0 / oo) / ov
            return (oo, ou, ov, p_pow, p_mul)

        cl_o, cl_u, cl_ov, cl_pp, cl_pm = _bin(cur_ltp)
        ob_o, ob_u, ob_ov, ob_pp, _ = _bin(first_bal_ltp)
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
            "closing_p0_mul": cl_pm,
            "open_bal_ltp_0": ob_o,
            "open_bal_ltp_1": ob_u,
            "open_bal_ov": ob_ov,
            "open_bal_p0_pow": ob_pp,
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
    if all(x in cur_ltp for x in ids):
        o0, o1, o2 = cur_ltp[ids[0]], cur_ltp[ids[1]], cur_ltp[ids[2]]  # type: ignore[index]
        ov = (1.0 / o0) + (1.0 / o1) + (1.0 / o2)
        p0, p1, p2 = base.power_devig([o0, o1, o2])
        pm0 = (1.0 / o0) / ov
    else:
        o0 = o1 = o2 = ov = p0 = p1 = p2 = pm0 = float("nan")
    row.update({
        "n_runners": 3,
        "line": float("nan"),
        "won": won,  # 0=<=25pts, 1=30-40pts, 2=>=45pts
        "closing_ltp_0": o0,
        "closing_ltp_1": o1,
        "closing_ltp_2": o2,
        "closing_ov": ov,
        "closing_p0_pow": p0,
        "closing_p1_pow": p1,
        "closing_p2_pow": p2,
        "closing_p0_mul": pm0,
        "open_bal_ltp_0": float("nan"),
        "open_bal_ltp_1": float("nan"),
        "open_bal_ov": float("nan"),
        "open_bal_p0_pow": float("nan"),
    })
    return row


def parse_all_cards_bz2(force: bool = False) -> pd.DataFrame:
    if OUT_PARQUET.exists() and not force:
        df = pd.read_parquet(OUT_PARQUET)
        print(f"Loaded cached cards parquet: {len(df)} markets -> {OUT_PARQUET}", flush=True)
        return df

    files = sorted(BZ2_DIR.glob("*.bz2"))
    print(f"Parsing {len(files)} Betfair cards .bz2 files...", flush=True)
    t0 = time.time()
    with ThreadPoolExecutor(max_workers=8) as ex:
        rows = [r for r in ex.map(parse_single_card_bz2, files) if r is not None]
    df = pd.DataFrame(rows).drop_duplicates("market_id").sort_values(["bf_date", "event_id", "market_type"]).reset_index(drop=True)
    OUT_PARQUET.parent.mkdir(parents=True, exist_ok=True)
    df.to_parquet(OUT_PARQUET, index=False)
    print(f"Parsed {len(df)} unique card markets in {time.time() - t0:.1f}s -> {OUT_PARQUET}", flush=True)
    return df


# ==============================================================================
# 2. Football-Data Loader & Strictly Causal Feature Engine (< match_date)
# ==============================================================================

def load_football_data_cards(seasons: tuple[str, ...] = ALL_FD_SEASONS) -> pd.DataFrame:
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
            for c in ("HF", "AF", "FTHG", "FTAG", "Referee"):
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
            frames.append(sub)

    all_m = pd.concat(frames, ignore_index=True).dropna(subset=["dt"])
    for c in ("HF", "AF", "FTHG", "FTAG"):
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
    all_m["ref_clean"] = (
        all_m.get("Referee", pd.Series("", index=all_m.index))
        .fillna("")
        .astype(str)
        .str.strip()
        .str.lower()
        .str.replace(r"\s+", " ", regex=True)
    )
    szn_start = pd.to_datetime(all_m["season"].str[:4] + "-08-01")
    all_m["szn_prog"] = ((all_m["dt"] - szn_start).dt.days / 300.0).clip(0.0, 1.1)
    all_m = all_m.sort_values(["dt", "league", "HomeTeam", "AwayTeam"]).reset_index(drop=True)
    all_m["fd_idx"] = np.arange(len(all_m), dtype=int)
    return all_m


def _day_slices(dt_arr: np.ndarray) -> list[tuple[int, int]]:
    breaks = np.flatnonzero(dt_arr[1:] != dt_arr[:-1]) + 1
    starts = np.concatenate(([0], breaks))
    ends = np.concatenate((breaks, [len(dt_arr)]))
    return list(zip(starts.tolist(), ends.tolist()))


def build_causal_card_features(all_m: pd.DataFrame) -> pd.DataFrame:
    """Build strictly causal `< match_date` Kalman channels & Elo features for cards."""
    df = all_m.copy()
    n = len(df)
    slices = _day_slices(df["dt"].to_numpy())
    ht_arr = [base._prod_canon_team(x) for x in df["HomeTeam"].tolist()]
    at_arr = [base._prod_canon_team(x) for x in df["AwayTeam"].tolist()]
    lg_arr = df["league"].astype(str).tolist()
    szn_arr = df["season"].astype(str).tolist()
    ref_arr = df["ref_clean"].tolist()

    # 1. Home/Away Team Cards Committed & Drawn NB Kalman
    def _run_ha(yh_arr: np.ndarray, ya_arr: np.ndarray, prior_h: float, prior_a: float,
                r_obs: float, phi: float, q_match: float, init_v: float,
                season_decay: float = 0.72, season_v_add: float = 0.005, v_cap: float = 0.025,
                lg_hl: float = 100.0) -> dict[str, np.ndarray]:
        w0 = 20.0
        lg_dec = math.exp(-math.log(2.0) / lg_hl)
        phi2 = phi * phi
        inv_r = 1.0 / r_obs
        teams: dict[str, list[float]] = {}
        last_szn: dict[str, str] = {}
        lsh: dict[str, float] = {}
        lsa: dict[str, float] = {}
        lw: dict[str, float] = {}
        bh_o = np.full(n, np.nan)
        ba_o = np.full(n, np.nan)
        h_att = np.full(n, np.nan)
        a_def = np.full(n, np.nan)
        a_att = np.full(n, np.nan)
        h_def = np.full(n, np.nan)
        min_n = np.full(n, np.nan)
        for s_i, e_i in slices:
            for i in range(s_i, e_i):
                ht, at, lg, szn = ht_arr[i], at_arr[i], lg_arr[i], szn_arr[i]
                w = lw.get(lg, 0.0)
                bh_o[i] = (lsh.get(lg, 0.0) + w0 * prior_h) / (w + w0)
                ba_o[i] = (lsa.get(lg, 0.0) + w0 * prior_a) / (w + w0)
                hs = teams.get(ht)
                as_ = teams.get(at)
                ha, hd, hn = (0.0, 0.0, 0.0) if hs is None else (
                    (hs[0] * season_decay, hs[2] * season_decay, hs[4]) if last_szn[ht] != szn else (hs[0], hs[2], hs[4])
                )
                aa, ad, an = (0.0, 0.0, 0.0) if as_ is None else (
                    (as_[0] * season_decay, as_[2] * season_decay, as_[4]) if last_szn[at] != szn else (as_[0], as_[2], as_[4])
                )
                h_att[i], a_def[i], a_att[i], h_def[i] = ha * phi, ad * phi, aa * phi, hd * phi
                min_n[i] = hn if hn < an else an
            for i in range(s_i, e_i):
                yh, ya = float(yh_arr[i]), float(ya_arr[i])
                if not (math.isfinite(yh) and math.isfinite(ya)):
                    continue
                ht, at, lg, szn = ht_arr[i], at_arr[i], lg_arr[i], szn_arr[i]
                bh, ba = bh_o[i], ba_o[i]
                for t in (ht, at):
                    if t not in teams:
                        teams[t] = [0.0, init_v, 0.0, init_v, 0.0]
                        last_szn[t] = szn
                    elif last_szn[t] != szn:
                        teams[t][0] *= season_decay
                        teams[t][2] *= season_decay
                        teams[t][1] = min(teams[t][1] + season_v_add, v_cap)
                        teams[t][3] = min(teams[t][3] + season_v_add, v_cap)
                        last_szn[t] = szn
                h, a = teams[ht], teams[at]
                h[0] *= phi
                a[2] *= phi
                h[1] = phi2 * h[1] + q_match
                a[3] = phi2 * a[3] + q_match
                mu_h = max(0.3, bh * math.exp(max(-0.55, min(0.55, h[0] + a[2]))))
                ih = (yh - mu_h) / mu_h
                sh = h[1] + a[3] + (1.0 / mu_h) + inv_r
                kh, ka = h[1] / sh, a[3] / sh
                h[0] = max(-0.50, min(0.50, h[0] + kh * ih))
                a[2] = max(-0.50, min(0.50, a[2] + ka * ih))
                h[1] = max(0.001, h[1] * (1.0 - kh))
                a[3] = max(0.001, a[3] * (1.0 - ka))

                a[0] *= phi
                h[2] *= phi
                a[1] = phi2 * a[1] + q_match
                h[3] = phi2 * h[3] + q_match
                mu_a = max(0.3, ba * math.exp(max(-0.55, min(0.55, a[0] + h[2]))))
                ia = (ya - mu_a) / mu_a
                sa = a[1] + h[3] + (1.0 / mu_a) + inv_r
                ka2, kh2 = a[1] / sa, h[3] / sa
                a[0] = max(-0.50, min(0.50, a[0] + ka2 * ia))
                h[2] = max(-0.50, min(0.50, h[2] + kh2 * ia))
                a[1] = max(0.001, a[1] * (1.0 - ka2))
                h[3] = max(0.001, h[3] * (1.0 - kh2))

                h[4] += 1.0
                a[4] += 1.0
                lsh[lg] = lsh.get(lg, 0.0) * lg_dec + yh
                lsa[lg] = lsa.get(lg, 0.0) * lg_dec + ya
                lw[lg] = lw.get(lg, 0.0) * lg_dec + 1.0
        return {"bh": bh_o, "ba": ba_o, "h_att": h_att, "a_def": a_def, "a_att": a_att, "h_def": h_def, "min_n": min_n}

    # 2. Direct Total Match Count Kalman
    def _run_tot(y_arr: np.ndarray, prior_tot: float, r_obs: float, phi: float,
                 q_match: float, init_v: float, season_decay: float = 0.72,
                 season_v_add: float = 0.004, v_cap: float = 0.020, lg_hl: float = 100.0) -> tuple[np.ndarray, np.ndarray]:
        w0 = 20.0
        lg_dec = math.exp(-math.log(2.0) / lg_hl)
        phi2 = phi * phi
        inv_r = 1.0 / r_obs
        teams: dict[str, list[float]] = {}
        last_szn: dict[str, str] = {}
        ls: dict[str, float] = {}
        lw: dict[str, float] = {}
        out = np.zeros(n)
        b_o = np.zeros(n)
        for s_i, e_i in slices:
            for i in range(s_i, e_i):
                ht, at, lg, szn = ht_arr[i], at_arr[i], lg_arr[i], szn_arr[i]
                b_o[i] = (ls.get(lg, 0.0) + w0 * prior_tot) / (lw.get(lg, 0.0) + w0)
                hs = teams.get(ht)
                as_ = teams.get(at)
                hr = 0.0 if hs is None else (hs[0] * season_decay if last_szn[ht] != szn else hs[0])
                ar = 0.0 if as_ is None else (as_[0] * season_decay if last_szn[at] != szn else as_[0])
                out[i] = (hr + ar) * phi
            for i in range(s_i, e_i):
                y = float(y_arr[i])
                if not math.isfinite(y):
                    continue
                ht, at, lg, szn = ht_arr[i], at_arr[i], lg_arr[i], szn_arr[i]
                for t in (ht, at):
                    if t not in teams:
                        teams[t] = [0.0, init_v]
                        last_szn[t] = szn
                    elif last_szn[t] != szn:
                        teams[t][0] *= season_decay
                        teams[t][1] = min(teams[t][1] + season_v_add, v_cap)
                        last_szn[t] = szn
                h, a = teams[ht], teams[at]
                h[0] *= phi
                a[0] *= phi
                h[1] = phi2 * h[1] + q_match
                a[1] = phi2 * a[1] + q_match
                mu = max(0.5, b_o[i] * math.exp(max(-0.5, min(0.5, h[0] + a[0]))))
                inn = (y - mu) / mu
                s = h[1] + a[1] + (1.0 / mu) + inv_r
                kh, ka = h[1] / s, a[1] / s
                h[0] = max(-0.4, min(0.4, h[0] + kh * inn))
                a[0] = max(-0.4, min(0.4, a[0] + ka * inn))
                h[1] = max(0.001, h[1] * (1.0 - kh))
                a[1] = max(0.001, a[1] * (1.0 - ka))
                ls[lg] = ls.get(lg, 0.0) * lg_dec + y
                lw[lg] = lw.get(lg, 0.0) * lg_dec + 1.0
        return out, b_o

    # 3. Referee Strictly-Causal Card-Rate & Card-Per-Foul NB Kalman
    def _run_ref(y_cards: np.ndarray, y_fouls: np.ndarray) -> tuple[np.ndarray, np.ndarray, np.ndarray]:
        phi = 0.994
        phi2 = phi * phi
        q_match = 0.00010
        init_v = 0.030
        season_decay = 0.90
        inv_r = 1.0 / 14.0
        w0 = 15.0
        lg_dec = math.exp(-math.log(2.0) / 80.0)
        refs: dict[str, list[float]] = {}
        last_szn: dict[str, str] = {}
        lg_c: dict[str, float] = {}
        lg_f: dict[str, float] = {}
        lg_w: dict[str, float] = {}
        o_rc = np.zeros(n)
        o_cpf = np.zeros(n)
        o_rn = np.zeros(n)
        for s_i, e_i in slices:
            for i in range(s_i, e_i):
                rf, szn = ref_arr[i], szn_arr[i]
                if not rf:
                    continue
                st = refs.get(rf)
                if st is None:
                    continue
                dec = season_decay if last_szn[rf] != szn else 1.0
                o_rc[i] = st[0] * dec * phi
                o_cpf[i] = st[2] * dec * phi
                o_rn[i] = st[4]
            for i in range(s_i, e_i):
                yc, yf = float(y_cards[i]), float(y_fouls[i])
                rf, lg, szn = ref_arr[i], lg_arr[i], szn_arr[i]
                w = lg_w.get(lg, 0.0)
                bc = (lg_c.get(lg, 0.0) + w0 * 4.0) / (w + w0)
                bf = (lg_f.get(lg, 0.0) + w0 * 22.0) / (w + w0)
                bcpf = bc / max(1.0, bf)
                if rf and math.isfinite(yc):
                    st = refs.get(rf)
                    if st is None:
                        st = [0.0, init_v, 0.0, init_v, 0.0]
                        refs[rf] = st
                        last_szn[rf] = szn
                    elif last_szn[rf] != szn:
                        st[0] *= season_decay
                        st[2] *= season_decay
                        st[1] = min(st[1] + 0.004, 0.045)
                        st[3] = min(st[3] + 0.004, 0.045)
                        last_szn[rf] = szn
                    st[0] *= phi
                    st[1] = phi2 * st[1] + q_match
                    mu_c = max(0.5, bc * math.exp(max(-0.55, min(0.55, st[0]))))
                    ic = (yc - mu_c) / mu_c
                    sc = st[1] + (1.0 / mu_c) + inv_r
                    kc_g = st[1] / sc
                    st[0] = max(-0.55, min(0.55, st[0] + kc_g * ic))
                    st[1] = max(0.001, st[1] * (1.0 - kc_g))
                    if math.isfinite(yf) and yf >= 5.0:
                        st[2] *= phi
                        st[3] = phi2 * st[3] + q_match
                        mu_cpf = max(0.5, yf * bcpf * math.exp(max(-0.55, min(0.55, st[2]))))
                        icpf = (yc - mu_cpf) / mu_cpf
                        scpf = st[3] + (1.0 / mu_cpf) + inv_r
                        kcpf = st[3] / scpf
                        st[2] = max(-0.55, min(0.55, st[2] + kcpf * icpf))
                        st[3] = max(0.001, st[3] * (1.0 - kcpf))
                    st[4] += 1.0
                if math.isfinite(yc):
                    lg_c[lg] = lg_c.get(lg, 0.0) * lg_dec + yc
                    lg_w[lg] = lg_w.get(lg, 0.0) * lg_dec + 1.0
                if math.isfinite(yf):
                    lg_f[lg] = lg_f.get(lg, 0.0) * lg_dec + yf
        return o_rc, o_cpf, o_rn

    # 4. Causal Football Elo
    eh_o = np.zeros(n)
    ea_o = np.zeros(n)
    elo: dict[str, float] = {}
    elo_szn: dict[str, str] = {}
    hg_arr = df["FTHG"].to_numpy(float)
    ag_arr = df["FTAG"].to_numpy(float)
    for s_i, e_i in slices:
        for i in range(s_i, e_i):
            ht, at, szn = ht_arr[i], at_arr[i], szn_arr[i]
            eh = elo.get(ht, 1500.0)
            ea = elo.get(at, 1500.0)
            if ht in elo_szn and elo_szn[ht] != szn:
                eh = 1500.0 + 0.75 * (eh - 1500.0)
            if at in elo_szn and elo_szn[at] != szn:
                ea = 1500.0 + 0.75 * (ea - 1500.0)
            eh_o[i], ea_o[i] = eh, ea
        for i in range(s_i, e_i):
            hg, ag = float(hg_arr[i]), float(ag_arr[i])
            if not (math.isfinite(hg) and math.isfinite(ag)):
                continue
            ht, at, szn = ht_arr[i], at_arr[i], szn_arr[i]
            eh, ea = eh_o[i], ea_o[i]
            sh = 1.0 if hg > ag else (0.5 if hg == ag else 0.0)
            ex = 1.0 / (1.0 + 10.0 ** (-(eh + 55.0 - ea) / 400.0))
            k = 20.0 * (1.0 + 0.25 * min(abs(hg - ag), 4.0))
            elo[ht] = eh + k * (sh - ex)
            elo[at] = ea - k * (sh - ex)
            elo_szn[ht] = szn
            elo_szn[at] = szn

    kc = _run_ha(
        df["hc_cards"].to_numpy(float), df["ac_cards"].to_numpy(float),
        prior_h=2.0, prior_a=2.3, r_obs=20.0, phi=0.992, q_match=0.00015, init_v=0.012, lg_hl=100.0,
    )
    ktot_c, _ = _run_tot(
        df["tot_cards"].to_numpy(float),
        prior_tot=4.3, r_obs=14.0, phi=0.992, q_match=0.00015, init_v=0.010, lg_hl=100.0,
    )
    ktot_f, _ = _run_tot(
        df["tot_fouls"].to_numpy(float),
        prior_tot=23.0, r_obs=30.0, phi=0.990, q_match=0.00018, init_v=0.010, lg_hl=100.0,
    )
    _, lg_y0 = _run_tot(
        np.where(df["tot_r"].to_numpy(float) == 0, df["tot_y"].to_numpy(float), np.nan),
        prior_tot=3.9, r_obs=25.0, phi=0.992, q_match=0.00015, init_v=0.010, lg_hl=100.0,
    )
    _, lg_r = _run_tot(
        df["tot_r"].to_numpy(float),
        prior_tot=0.18, r_obs=3.0, phi=0.995, q_match=0.00005, init_v=0.005, lg_hl=200.0,
    )
    ref_c, ref_cpf, ref_n = _run_ref(df["tot_cards"].to_numpy(float), df["tot_fouls"].to_numpy(float))

    df["bh_c"] = kc["bh"]
    df["ba_c"] = kc["ba"]
    df["lg_ewma"] = kc["bh"] + kc["ba"]
    df["lg_y0"] = lg_y0
    df["lg_r"] = lg_r
    df["min_n"] = kc["min_n"]
    df["c_h_att"] = kc["h_att"]
    df["c_a_def"] = kc["a_def"]
    df["c_a_att"] = kc["a_att"]
    df["c_h_def"] = kc["h_def"]
    df["ktot_c"] = ktot_c
    df["ktot_f"] = ktot_f
    df["ref_c"] = ref_c
    df["ref_cpf"] = ref_cpf
    df["ref_n"] = ref_n
    df["elo_diff"] = (eh_o - ea_o) / 200.0
    df["abs_elo_diff"] = np.abs(df["elo_diff"])
    df["elo_sum"] = (eh_o + ea_o - 3000.0) / 200.0
    return df


# ==============================================================================
# 3. NB-GLM & Conditional Booking-Points Models (Frozen & Expanding Modes)
# ==============================================================================

def _fit_nb_glm(X_tr: np.ndarray, y_tr: np.ndarray, off_tr: np.ndarray, r_fixed: float, l2: float) -> dict[str, Any]:
    xm = X_tr.mean(axis=0)
    xs = np.where(X_tr.std(axis=0) > 1e-6, X_tr.std(axis=0), 1.0)
    Xs = (X_tr - xm) / xs

    def _obj(params: np.ndarray) -> tuple[float, np.ndarray]:
        b0 = params[0]
        w = params[1:]
        eta = np.clip(off_tr + b0 + Xs @ w, -3.5, 4.0)
        mu = np.exp(eta)
        nll = np.sum((y_tr + r_fixed) * np.log(r_fixed + mu) - y_tr * eta)
        d_eta = r_fixed * (mu - y_tr) / (r_fixed + mu)
        return float(nll + 0.5 * l2 * np.dot(w, w)), np.concatenate([[float(np.sum(d_eta))], Xs.T @ d_eta + l2 * w])

    res = minimize(_obj, np.zeros(X_tr.shape[1] + 1), jac=True, method="L-BFGS-B")
    return {"xm": xm, "xs": xs, "b0": float(res.x[0]), "w": res.x[1:].copy()}


def _pred_nb_glm(model: dict[str, Any], X: np.ndarray, off: np.ndarray) -> np.ndarray:
    Xs = (X - model["xm"]) / model["xs"]
    return np.exp(np.clip(off + model["b0"] + Xs @ model["w"], -3.5, 4.0))


def _fit_mle_nb_r(y_tr: np.ndarray, mu_tr: np.ndarray) -> float:
    m = np.maximum(0.3, mu_tr)

    def _nll(log_r: float) -> float:
        rv = math.exp(log_r)
        p = rv / (rv + m)
        return -float(np.mean(nbinom.logpmf(y_tr, rv, p)))

    opt = minimize_scalar(_nll, bounds=(math.log(3.0), math.log(200.0)), method="bounded")
    return math.exp(float(opt.x))


def fit_and_predict_cards(
    df: pd.DataFrame,
    tr_mask: np.ndarray,
    te_mask: np.ndarray,
    feat_cols: list[str] = FEAT_CARDS,
    l2: float = L2_CARDS,
) -> dict[str, Any]:
    """Fit Total-Cards NB-GLM + Conditional Booking-Points model strictly on `tr_mask`."""
    X = np.nan_to_num(df[feat_cols].to_numpy(float), nan=0.0)
    Xr = np.nan_to_num(df[FEAT_RED].to_numpy(float), nan=0.0)
    off_c = np.log(np.maximum(0.5, df["lg_ewma"].to_numpy(float)))
    off_y0 = np.log(np.maximum(0.5, df["lg_y0"].to_numpy(float)))
    off_r = np.log(np.maximum(0.03, df["lg_r"].to_numpy(float)))

    yc = df["tot_cards"].to_numpy(float)
    yy = df["tot_y"].to_numpy(float)
    yr = df["tot_r"].to_numpy(float)

    # 1. Total Cards NB-GLM (for O/U 2.5 and O/U 3.5 Cards)
    m_c = _fit_nb_glm(X[tr_mask], yc[tr_mask], off_c[tr_mask], r_fixed=14.0, l2=l2)
    mu_tr = _pred_nb_glm(m_c, X[tr_mask], off_c[tr_mask])
    r_c = _fit_mle_nb_r(yc[tr_mask], mu_tr)
    mu_te = _pred_nb_glm(m_c, X[te_mask], off_c[te_mask])

    # 2. Conditional Booking Points 3-Way Model (strictly on tr_mask!)
    #    P(pts<=25) = P(R=0)*P(Y<=2|R=0) + P(R=1)*P(Y=0|R=1)
    #    P(30-40)   = P(R=0)*P(Y in {3,4}|R=0) + P(R=1)*P(Y=1|R=1)
    tr_r0 = tr_mask & (yr == 0)
    tr_r1 = tr_mask & (yr == 1)
    m_y0 = _fit_nb_glm(X[tr_r0], yy[tr_r0], off_y0[tr_r0], r_fixed=25.0, l2=l2)
    r_y0 = _fit_mle_nb_r(yy[tr_r0], _pred_nb_glm(m_y0, X[tr_r0], off_y0[tr_r0]))
    m_r = _fit_nb_glm(Xr[tr_mask], yr[tr_mask], off_r[tr_mask], r_fixed=5.0, l2=L2_RED)

    mu_y0_te = _pred_nb_glm(m_y0, X[te_mask], off_y0[te_mask])
    mu_r_te = _pred_nb_glm(m_r, Xr[te_mask], off_r[te_mask])
    pr0 = np.exp(-mu_r_te)
    pr1 = mu_r_te * pr0

    # Empirical P(Y=0|R=1) and P(Y=1|R=1) strictly from tr_mask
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


def predict_frozen_holdout(
    df: pd.DataFrame,
    feat_cols: list[str] = FEAT_CARDS,
    cutoff_date: str = HOLDOUT_CUTOFF,
) -> tuple[np.ndarray, np.ndarray, np.ndarray, dict[str, Any]]:
    n = len(df)
    mu_out = np.full(n, np.nan)
    r_out = np.full(n, np.nan)
    p3_out = np.full((n, 3), np.nan)
    tr_mask = (df["dt"] < pd.Timestamp(cutoff_date)).to_numpy() & (df["min_n"].to_numpy(float) >= 8)
    te_mask = (df["dt"] >= pd.Timestamp(cutoff_date)).to_numpy()
    res = fit_and_predict_cards(df, tr_mask, te_mask, feat_cols=feat_cols)
    mu_out[te_mask] = res["mu_te"]
    r_out[te_mask] = res["r_c"]
    p3_out[te_mask] = res["P3_te"]
    return mu_out, r_out, p3_out, res


def predict_expanding_walkforward(
    df: pd.DataFrame,
    feat_cols: list[str] = FEAT_CARDS,
) -> tuple[np.ndarray, np.ndarray, np.ndarray, dict[int, float]]:
    n = len(df)
    mu_out = df["lg_ewma"].to_numpy(float).copy()
    r_out = np.full(n, 25.0)
    p3_out = np.full((n, 3), 1.0 / 3.0)
    r_by_yr: dict[int, float] = {}
    syr = df["season_end_year"].to_numpy(int)
    min_n = df["min_n"].to_numpy(float)

    for yr in sorted(np.unique(syr)):
        tr_mask = (syr < yr) & (min_n >= 8)
        te_mask = syr == yr
        if tr_mask.sum() < 500:
            continue
        res = fit_and_predict_cards(df, tr_mask, te_mask, feat_cols=feat_cols)
        mu_out[te_mask] = res["mu_te"]
        r_out[te_mask] = res["r_c"]
        p3_out[te_mask] = res["P3_te"]
        r_by_yr[int(yr)] = round(res["r_c"], 2)
    return mu_out, r_out, p3_out, r_by_yr


# ==============================================================================
# 4. Outcome-Blind Matching & Exact Settlement Verification
# ==============================================================================

def match_betfair_cards_to_fd(bf: pd.DataFrame, fd: pd.DataFrame) -> tuple[pd.DataFrame, dict[str, Any]]:
    bf_ev = bf[["event_id", "event_name", "country_code", "bf_date"]].drop_duplicates("event_id").copy()
    sp = bf_ev["event_name"].astype(str).str.split(" v ", n=1, expand=True)
    bf_ev["ev_home"] = sp[0].str.strip()
    bf_ev["ev_away"] = sp[1].str.strip() if sp.shape[1] > 1 else ""
    bf_ev = bf_ev[bf_ev["ev_home"].ne("") & bf_ev["ev_away"].ne("")].copy()
    bf_ev["bf_dt"] = pd.to_datetime(bf_ev["bf_date"], errors="coerce")
    bf_ev = bf_ev.dropna(subset=["bf_dt"])
    bf_ev["bh"] = bf_ev["ev_home"].map(base.norm_team)
    bf_ev["ba"] = bf_ev["ev_away"].map(base.norm_team)

    min_dt = bf_ev["bf_dt"].min() - pd.Timedelta(days=2)
    max_dt = bf_ev["bf_dt"].max() + pd.Timedelta(days=2)
    fd_win = fd[(fd["dt"] >= min_dt) & (fd["dt"] <= max_dt) & fd["cc"].isin(COUNTRIES)].copy()
    fd_win["fh"] = fd_win["HomeTeam"].map(base.norm_team)
    fd_win["fa"] = fd_win["AwayTeam"].map(base.norm_team)

    cands = []
    for sh in (-1, 0, 1):
        tmp = bf_ev.copy()
        tmp["dt"] = tmp["bf_dt"] + pd.Timedelta(days=sh)
        tmp["dgap"] = abs(sh)
        m = tmp.merge(
            fd_win[["fd_idx", "cc", "dt", "fh", "fa"]],
            left_on=["country_code", "dt"],
            right_on=["cc", "dt"],
            how="inner",
        )
        if not m.empty:
            cands.append(m)
    cand = pd.concat(cands, ignore_index=True)
    cand["sh"] = [base.team_sim(a, b) for a, b in zip(cand["bh"], cand["fh"])]
    cand["sa"] = [base.team_sim(a, b) for a, b in zip(cand["ba"], cand["fa"])]
    cand["min_sim"] = np.minimum(cand["sh"], cand["sa"])
    cand["mean_sim"] = 0.5 * (cand["sh"] + cand["sa"])

    good_ev = (
        cand[(cand["min_sim"] >= 0.55) & (cand["mean_sim"] >= 0.70)]
        .sort_values(["mean_sim", "min_sim", "dgap"], ascending=[False, False, True])
        .drop_duplicates("event_id", keep="first")
        .drop_duplicates("fd_idx", keep="first")
    )
    merged = bf.merge(
        good_ev[["event_id", "fd_idx", "mean_sim", "min_sim", "dgap"]],
        on="event_id",
        how="inner",
    ).merge(fd, on="fd_idx", how="inner")

    # Verify exact settlement rules across ALL matched settled markets
    settled = merged[merged["won"].notna()].copy()
    settle_stats: dict[str, Any] = {
        "matched_unique_events": int(merged["event_id"].nunique()),
        "fd_window_matches": int(len(fd_win)),
        "matched_markets_total": int(len(merged)),
        "matched_markets_settled": int(len(settled)),
    }
    print("\n=== MATCHING & EXACT SETTLEMENT RULE VERIFICATION ===")
    print(
        f"  Matched unique events: {merged['event_id'].nunique()} / {len(fd_win)} football-data matches "
        f"({100.0 * merged['event_id'].nunique() / max(1, len(fd_win)):.1f}%)"
    )
    for mt, thr in (("OVER_UNDER_25_CARDS", 2.5), ("OVER_UNDER_35_CARDS", 3.5)):
        sub = settled[settled["market_type"] == mt]
        if sub.empty:
            continue
        has_red = (sub["tot_r"] > 0).to_numpy()
        eq_1r = (sub["won"].to_numpy(float) == (sub["tot_cards"].to_numpy(float) > thr).astype(float))
        eq_2r = (sub["won"].to_numpy(float) == (sub["tot_cards_2r"].to_numpy(float) > thr).astype(float))
        eq_y = (sub["won"].to_numpy(float) == (sub["tot_y"].to_numpy(float) > thr).astype(float))
        print(
            f"  {mt:20s} (n={len(sub):4d}, red_matches={int(has_red.sum()):3d}): "
            f"cards_1r(Y+R)={100*eq_1r.mean():.2f}% (red:{100*eq_1r[has_red].mean():.2f}%) | "
            f"cards_2r(Y+2R)={100*eq_2r.mean():.2f}% (red:{100*eq_2r[has_red].mean():.2f}%) | "
            f"y_only={100*eq_y.mean():.2f}%"
        )
        settle_stats[mt] = {
            "n_settled": int(len(sub)),
            "n_red": int(has_red.sum()),
            "pct_cards_1r": round(100.0 * float(eq_1r.mean()), 3),
            "pct_cards_1r_red": round(100.0 * float(eq_1r[has_red].mean()), 3),
            "pct_cards_2r": round(100.0 * float(eq_2r.mean()), 3),
            "pct_cards_2r_red": round(100.0 * float(eq_2r[has_red].mean()), 3),
        }

    sub_b = settled[settled["market_type"] == "BOOKING_ODDS"]
    if not sub_b.empty:
        pts = sub_b["pts_10_25"].to_numpy(float)
        exp_b = np.where(pts <= 25, 0.0, np.where(pts <= 40, 1.0, 2.0))
        eq_b = (sub_b["won"].to_numpy(float) == exp_b)
        has_red = (sub_b["tot_r"] > 0).to_numpy()
        print(
            f"  {'BOOKING_ODDS':20s} (n={len(sub_b):4d}, red_matches={int(has_red.sum()):3d}): "
            f"pts_10_25={100*eq_b.mean():.2f}% (red:{100*eq_b[has_red].mean():.2f}%)"
        )
        settle_stats["BOOKING_ODDS"] = {
            "n_settled": int(len(sub_b)),
            "n_red": int(has_red.sum()),
            "pct_pts_10_25": round(100.0 * float(eq_b.mean()), 3),
            "pct_pts_10_25_red": round(100.0 * float(eq_b[has_red].mean()), 3),
        }
    return merged, settle_stats


# ==============================================================================
# 5. Evaluation & Reporting
# ==============================================================================

def add_card_probs(df: pd.DataFrame, mu_col: str, r_col: str, p3_cols: tuple[str, str, str], pfx: str) -> None:
    mu_v = df[mu_col].to_numpy(float)
    rv = df[r_col].to_numpy(float)
    p25 = base.nb_prob_ge(mu_v, 3, rv)
    p35 = base.nb_prob_ge(mu_v, 4, rv)
    df[f"{pfx}_over"] = np.where(
        df["market_type"] == "OVER_UNDER_25_CARDS", p25,
        np.where(df["market_type"] == "OVER_UNDER_35_CARDS", p35, np.nan),
    )
    df[f"{pfx}_b0"] = df[p3_cols[0]].to_numpy(float)
    df[f"{pfx}_b1"] = df[p3_cols[1]].to_numpy(float)
    df[f"{pfx}_b2"] = df[p3_cols[2]].to_numpy(float)


def print_booking_3way_panel(tri: pd.DataFrame, title: str, pfx: str) -> dict[str, Any]:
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
        f"  Calibration (<=25 / 30-40 / >=45): "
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


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--skip-download", action="store_true")
    ap.add_argument("--reparse", action="store_true")
    args = ap.parse_args()

    if not args.skip_download:
        tok = base.get_betfair_ssoid()
        files = fetch_cards_filelist(tok)
        download_cards_files(tok, files, max_workers=8)

    bf = parse_all_cards_bz2(force=args.reparse)
    fd_raw = load_football_data_cards(ALL_FD_SEASONS)
    print(
        f"Loaded {len(bf)} Betfair card markets & {len(fd_raw)} football-data matches "
        f"({fd_raw['dt'].min().date()} .. {fd_raw['dt'].max().date()})",
        flush=True,
    )

    fd = build_causal_card_features(fd_raw)

    # 1. Primary Locked Model (Cards + Fouls + Referee + Elo + SznProg)
    mu_frz, r_frz, p3_frz, info_frz = predict_frozen_holdout(fd, FEAT_CARDS, HOLDOUT_CUTOFF)
    mu_exp, r_exp, p3_exp, r_exp_map = predict_expanding_walkforward(fd, FEAT_CARDS)
    fd["mu_frz"] = mu_frz
    fd["r_frz"] = r_frz
    for j in range(3):
        fd[f"p3_frz_{j}"] = p3_frz[:, j]
        fd[f"p3_exp_{j}"] = p3_exp[:, j]
    fd["mu_exp"] = mu_exp
    fd["r_exp"] = r_exp

    # 2. No-Referee Ablation (to isolate Referee Kalman contribution)
    mu_nr_frz, r_nr_frz, p3_nr_frz, _ = predict_frozen_holdout(fd, FEAT_CARDS_NOREF, HOLDOUT_CUTOFF)
    mu_nr_exp, r_nr_exp, p3_nr_exp, _ = predict_expanding_walkforward(fd, FEAT_CARDS_NOREF)
    fd["mu_nr_frz"] = mu_nr_frz
    fd["r_nr_frz"] = r_nr_frz
    fd["mu_nr_exp"] = mu_nr_exp
    fd["r_nr_exp"] = r_nr_exp
    for j in range(3):
        fd[f"p3_nr_frz_{j}"] = p3_nr_frz[:, j]
        fd[f"p3_nr_exp_{j}"] = p3_nr_exp[:, j]

    print(
        f"\nFrozen <{HOLDOUT_CUTOFF} fit: n_train={info_frz['n_train']} | r_cards={info_frz['r_c']:.2f}, r_y0={info_frz['r_y0']:.2f}\n"
        f"Expanding-season MLE NB r_cards by season_end_year: {r_exp_map}",
        flush=True,
    )
    print("Frozen <2025-07-01 standardized NB-GLM weights:")
    for c, w in zip(FEAT_CARDS, info_frz["m_c"]["w"]):
        print(f"  {c:14s}: {w:+.4f}")

    # 3. Outcome-blind match + settlement verification
    m, settle_stats = match_betfair_cards_to_fd(bf, fd)
    m = m[(m["won"].notna()) & (m["closing_ov"].between(0.98, 1.10)) & (m["min_n"] >= 10)].copy()

    add_card_probs(m, "mu_exp", "r_exp", ("p3_exp_0", "p3_exp_1", "p3_exp_2"), "p_exp")
    add_card_probs(m, "mu_nr_exp", "r_nr_exp", ("p3_nr_exp_0", "p3_nr_exp_1", "p3_nr_exp_2"), "p_nrexp")

    hold = m[m["bf_date"] >= HOLDOUT_CUTOFF].copy()
    add_card_probs(hold, "mu_frz", "r_frz", ("p3_frz_0", "p3_frz_1", "p3_frz_2"), "p_frz")
    add_card_probs(hold, "mu_nr_frz", "r_nr_frz", ("p3_nr_frz_0", "p3_nr_frz_1", "p3_nr_frz_2"), "p_nrfrz")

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
    print(
        f"  Matches={hold['event_id'].nunique()} | Binary O/U={len(hold_bin)} "
        f"(2.5={len(hold_25)}, 3.5={len(hold_35)}) | 3-Way BOOKING_ODDS={len(hold_tri)}"
    )
    print(f"  Date span: {hold['bf_date'].min()} .. {hold['bf_date'].max()}")
    print(f"  Holdout Binary O/U leagues: {hold_bin['league'].value_counts().to_dict()}")
    print(f"  Holdout 3-Way BOOKING_ODDS leagues: {hold_tri['league'].value_counts().to_dict()}")
    print("================================================================================")

    summary: dict[str, Any] = {
        "holdout_cutoff": HOLDOUT_CUTOFF,
        "holdout_span": [str(hold["bf_date"].min()), str(hold["bf_date"].max())],
        "holdout_unique_matches": int(hold["event_id"].nunique()),
        "holdout_binary_markets": int(len(hold_bin)),
        "holdout_3way_markets": int(len(hold_tri)),
        "frozen_r_cards": round(float(info_frz["r_c"]), 3),
        "expanding_r_by_yr": r_exp_map,
        "settlement_verification": settle_stats,
    }

    summary["holdout_frozen_pooled"] = base.print_binary_panel(
        hold_bin, "HOLDOUT (>=2025-07-01) POOLED BINARY O/U 2.5+3.5 — Cards Kalman-NB (FROZEN <2025-07-01)", "p_frz_over"
    )
    summary["holdout_frozen_ou25"] = base.print_binary_panel(
        hold_25, "HOLDOUT (>=2025-07-01) O/U 2.5 CARDS — Cards Kalman-NB (FROZEN <2025-07-01)", "p_frz_over"
    )
    summary["holdout_frozen_ou35"] = base.print_binary_panel(
        hold_35, "HOLDOUT (>=2025-07-01) O/U 3.5 CARDS — Cards Kalman-NB (FROZEN <2025-07-01)", "p_frz_over"
    )
    summary["holdout_frozen_3way"] = print_booking_3way_panel(
        hold_tri, "HOLDOUT (>=2025-07-01) 3-WAY BOOKING_ODDS — Conditional (Y|R=0, R) (FROZEN <2025-07-01)", "p_frz"
    )
    summary["holdout_expanding_pooled"] = base.print_binary_panel(
        hold_bin, "HOLDOUT (>=2025-07-01) POOLED BINARY O/U 2.5+3.5 — Cards Kalman-NB (Expanding <season)", "p_exp_over"
    )
    summary["holdout_noref_frozen_pooled"] = base.print_binary_panel(
        hold_bin, "HOLDOUT (>=2025-07-01) POOLED BINARY O/U 2.5+3.5 — Ablation NO-REFEREE (FROZEN)", "p_nrfrz_over"
    )

    print("\n================================================================================")
    print("FULL 2024-26 EXPANDING SEASON-BY-SEASON WALK-FORWARD (All 4 Seasons, Strictly < season)")
    print(f"  Matches={m['event_id'].nunique()} | Binary O/U={len(full_bin)} (2.5={len(full_25)}, 3.5={len(full_35)}) | 3-Way={len(full_tri)}")
    print("================================================================================")
    summary["full_wf_pooled"] = base.print_binary_panel(
        full_bin, "FULL 2024-26 EXPANDING WF POOLED BINARY O/U 2.5+3.5 — Cards Kalman-NB", "p_exp_over"
    )
    summary["full_wf_ou25"] = base.print_binary_panel(
        full_25, "FULL 2024-26 EXPANDING WF O/U 2.5 CARDS — Cards Kalman-NB", "p_exp_over"
    )
    summary["full_wf_ou35"] = base.print_binary_panel(
        full_35, "FULL 2024-26 EXPANDING WF O/U 3.5 CARDS — Cards Kalman-NB", "p_exp_over"
    )
    summary["full_wf_3way"] = print_booking_3way_panel(
        full_tri, "FULL 2024-26 EXPANDING WF 3-WAY BOOKING_ODDS — Conditional (Y|R=0, R)", "p_exp"
    )
    summary["full_wf_noref_pooled"] = base.print_binary_panel(
        full_bin, "FULL 2024-26 EXPANDING WF POOLED BINARY O/U 2.5+3.5 — Ablation NO-REFEREE", "p_nrexp_over"
    )

    print("\n--- FULL 2024-26 Season-by-Season Breakdown (Pooled Binary O/U 2.5+3.5) ---")
    for szn, g in full_bin.groupby("season"):
        yl = g["won"].to_numpy(float)
        pm = g["p_exp_over"].to_numpy(float)
        pk = g["closing_p0_pow"].to_numpy(float)
        bs = base.paired_bootstrap_ci(base.binary_ll(yl, pm) - base.binary_ll(yl, pk), g["event_id"].to_numpy(), n_boot=2000, seed=42)
        r3 = base.eval_binary_roi(yl, pm, pk, g["closing_ltp_0"].to_numpy(float), g["closing_ltp_1"].to_numpy(float), g["event_id"].to_numpy(), 0.03, 0.02, 8.0)
        tag = "TUNE" if szn in ("2023-24", "2024-25") else "HOLD"
        print(
            f"  {szn:7s} [{tag}] | mtc={g['event_id'].nunique():3d} mkts={len(g):4d} | "
            f"ModLL={base.binary_ll(yl, pm).mean():.5f} MktLL={base.binary_ll(yl, pk).mean():.5f} "
            f"dLL={bs['mean']:+.5f} (p={bs['p_val']:.4f}) | >=3pp {r3['n_bets']:3d}b ROI={r3['roi_pct']:+6.2f}% ({r3['units']:+5.1f}u)"
        )

    print("\n--- FULL 2024-26 League Breakdown (3-Way BOOKING_ODDS, Expanding WF) ---")
    for lg, g in full_tri.groupby("league"):
        if len(g) < 20:
            continue
        y3 = g["won"].to_numpy(int)
        pm3 = g[["p_exp_b0", "p_exp_b1", "p_exp_b2"]].to_numpy(float)
        pk3 = g[["closing_p0_pow", "closing_p1_pow", "closing_p2_pow"]].to_numpy(float)
        od3 = g[["closing_ltp_0", "closing_ltp_1", "closing_ltp_2"]].to_numpy(float)
        lm3 = base.multiclass_ll(y3, pm3)
        lk3 = base.multiclass_ll(y3, pk3)
        bs3 = base.paired_bootstrap_ci(lm3 - lk3, g["event_id"].to_numpy(), n_boot=2000, seed=42)
        r3 = base.eval_3way_roi(y3, pm3, pk3, od3, g["event_id"].to_numpy(), 0.03, 0.02, 8.0)
        print(
            f"  {lg:4s} | n={len(g):4d} | ModLL={lm3.mean():.5f} MktLL={lk3.mean():.5f} "
            f"dLL={bs3['mean']:+.5f} (p={bs3['p_val']:.4f}) | >=3pp {r3['n_bets']:3d}b ROI={r3['roi_pct']:+6.2f}% ({r3['units']:+5.1f}u)"
        )

    OUT_SUMMARY_JSON.write_text(json.dumps(summary, indent=2), encoding="utf-8")
    print(f"\nSaved cards holdout benchmark summary JSON -> {OUT_SUMMARY_JSON}", flush=True)


if __name__ == "__main__":
    main()
