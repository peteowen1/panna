"""Download & parse Betfair Exchange Historic Basic Plan BTTS markets (2024-08..2026-11).

Caches raw `.bz2` stream files outside git under:
  C:/dev/local_odds_cache/betfair/soccer_btts_bz2/
and writes the parsed pre-off Opening & Closing table to:
  C:/dev/local_odds_cache/betfair/soccer_btts_parsed.parquet

Read-only import of C:/dev/betting/scripts/betfair_sso.py for BETFAIR_SSOID lookup.
Strictly offline benchmark data ONLY — Betfair odds are NEVER model inputs.
"""
from __future__ import annotations

import argparse
import bz2
import calendar
import json
import os
import pathlib
import sys
import time
from concurrent.futures import ThreadPoolExecutor, as_completed
from typing import Any

import pandas as pd
import requests

HIST_API_BASE = "https://historicdata.betfair.com.au/api"
CACHE_ROOT = pathlib.Path("C:/dev/local_odds_cache/betfair")
BZ2_DIR = CACHE_ROOT / "soccer_btts_bz2"
FILELIST_JSON = CACHE_ROOT / "soccer_btts_filelist_2024_2026.json"
OPTA_BIG5_EIDS_CSV = CACHE_ROOT / "opta_big5_event_ids_2024_2026.csv"
OPTA_NPT_DATES_TXT = CACHE_ROOT / "opta_npt_dates_2024_2026.txt"
OUT_PARQUET = CACHE_ROOT / "soccer_btts_parsed.parquet"

MONTH_MAP = {
    "Jan": 1, "Feb": 2, "Mar": 3, "Apr": 4, "May": 5, "Jun": 6,
    "Jul": 7, "Aug": 8, "Sep": 9, "Oct": 10, "Nov": 11, "Dec": 12,
}


def get_betfair_token() -> str:
    sys.path.insert(0, "C:/dev/betting/scripts")
    import betfair_sso as bfs  # type: ignore  # read-only import

    tok = bfs._get_win_user_env("BETFAIR_SSOID") or os.environ.get("BETFAIR_SSOID", "").strip()
    if not tok:
        raise RuntimeError("Missing BETFAIR_SSOID in Windows User environment.")
    return tok


def fetch_filelist(tok: str, start_ym: tuple[int, int] = (2024, 8), end_ym: tuple[int, int] = (2026, 11)) -> dict[str, list[str]]:
    if FILELIST_JSON.exists():
        with open(FILELIST_JSON, "r", encoding="utf-8") as f:
            data = json.load(f)
        print(f"Loaded cached filelist: BIG5={len(data.get('big5', []))}, NL/PT/TR={len(data.get('npt', []))}")
        return data

    sess = requests.Session()
    sess.headers.update({"ssoid": tok, "Accept": "application/json"})
    all_big5: list[str] = []
    all_npt: list[str] = []

    y, m = start_ym
    while (y, m) <= end_ym:
        last_d = calendar.monthrange(y, m)[1]
        for grp, countries, target in [
            ("BIG5", ["GB", "DE", "ES", "IT", "FR"], all_big5),
            ("NPT", ["NL", "PT", "TR"], all_npt),
        ]:
            body = {
                "sport": "Soccer",
                "plan": "Basic Plan",
                "fromDay": 1, "fromMonth": m, "fromYear": y,
                "toDay": last_d, "toMonth": m, "toYear": y,
                "marketTypesCollection": ["BOTH_TEAMS_TO_SCORE"],
                "countriesCollection": countries,
                "fileTypeCollection": ["M"],
            }
            for attempt in range(3):
                r = sess.post(f"{HIST_API_BASE}/DownloadListOfFiles", json=body, timeout=45)
                if r.status_code == 200:
                    payload = r.json()
                    if isinstance(payload, list):
                        target.extend(payload)
                    break
                time.sleep(1.5 * (attempt + 1))
            time.sleep(0.25)
        print(f"  {y}-{m:02d}: cum BIG5={len(all_big5):5d} | cum NL/PT/TR={len(all_npt):4d}", flush=True)
        m += 1
        if m > 12:
            m = 1
            y += 1

    data = {"big5": sorted(set(all_big5)), "npt": sorted(set(all_npt))}
    FILELIST_JSON.parent.mkdir(parents=True, exist_ok=True)
    with open(FILELIST_JSON, "w", encoding="utf-8") as f:
        json.dump(data, f)
    return data


def path_date_str(remote_path: str) -> str:
    parts = remote_path.strip("/").split("/")
    # xds_nfs/edp_processed/BASIC/2025/Oct/4/34751279/1.247963713.bz2
    return f"{int(parts[3]):04d}-{MONTH_MAP.get(parts[4], 0):02d}-{int(parts[5]):02d}"


def select_target_paths(fl: dict[str, list[str]], include_npt: bool = True) -> list[str]:
    targets: list[str] = []

    if OPTA_BIG5_EIDS_CSV.exists():
        opta_eids = set(pd.read_csv(OPTA_BIG5_EIDS_CSV)["event_id"].astype(str))
        b5 = [p for p in fl.get("big5", []) if p.rstrip("/").split("/")[-2] in opta_eids]
        print(f"Selected {len(b5)} Big-5/ENG2/SCO BTTS files matching Opta eventIds.")
        targets.extend(b5)
    else:
        # Fallback: intersect with local soccer_big5(_derivs)_bz2 eventIds
        local_eids: set[str] = set()
        for sub in ("soccer_big5_bz2", "soccer_big5_derivs_bz2"):
            d = CACHE_ROOT / sub
            if d.exists():
                for fn in os.listdir(d):
                    if fn.endswith(".bz2") and "_" in fn:
                        local_eids.add(fn.split("_", 1)[0])
        b5 = [p for p in fl.get("big5", []) if p.rstrip("/").split("/")[-2] in local_eids]
        print(f"Selected {len(b5)} Big-5 BTTS files matching local eventIds.")
        targets.extend(b5)

    if include_npt:
        if OPTA_NPT_DATES_TXT.exists():
            npt_dates = {ln.strip() for ln in OPTA_NPT_DATES_TXT.read_text(encoding="utf-8").splitlines() if ln.strip()}
            npt = [p for p in fl.get("npt", []) if path_date_str(p) in npt_dates]
            print(f"Selected {len(npt)} NL/PT/TR BTTS files on exact Opta NED/POR/TUR match dates.")
            targets.extend(npt)
        else:
            npt = fl.get("npt", [])
            print(f"Selected all {len(npt)} NL/PT/TR BTTS files.")
            targets.extend(npt)

    return sorted(set(targets))


def download_files(tok: str, remote_paths: list[str], max_workers: int = 8) -> dict[str, int]:
    BZ2_DIR.mkdir(parents=True, exist_ok=True)
    sess = requests.Session()
    adapter = requests.adapters.HTTPAdapter(pool_connections=max_workers * 2, pool_maxsize=max_workers * 2)
    sess.mount("https://", adapter)
    sess.headers.update({"ssoid": tok})

    to_fetch: list[tuple[str, pathlib.Path]] = []
    cached = 0
    for rp in remote_paths:
        parts = rp.rstrip("/").split("/")
        dest = BZ2_DIR / f"{parts[-2]}_{parts[-1]}"
        if dest.exists() and dest.stat().st_size > 50:
            cached += 1
        else:
            to_fetch.append((rp, dest))

    print(f"Download plan: {len(remote_paths)} total | {cached} already cached | {len(to_fetch)} to download (workers={max_workers})", flush=True)
    if not to_fetch:
        return {"cached": cached, "ok": 0, "err": 0}

    def _dl(item: tuple[str, pathlib.Path]) -> str:
        rp, dest = item
        for attempt in range(3):
            try:
                r = sess.get(f"{HIST_API_BASE}/DownloadFile", params={"filePath": rp}, timeout=30)
                if r.status_code == 200 and len(r.content) > 20:
                    tmp = dest.with_suffix(".bz2.tmp")
                    tmp.write_bytes(r.content)
                    tmp.replace(dest)
                    return "ok"
                if r.status_code in (429, 500, 502, 503, 504):
                    time.sleep(1.0 * (attempt + 1))
                    continue
                return f"http_{r.status_code}"
            except Exception:
                time.sleep(1.0 * (attempt + 1))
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
            if done % 500 == 0 or done == len(to_fetch):
                dt = max(0.01, time.time() - t0)
                print(f"  Progress: {done:5d}/{len(to_fetch)} | ok={counts['ok']} err={counts['err']} | {done/dt:.1f} files/s | elapsed={dt:.0f}s", flush=True)
    return counts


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
                            if first_bal_ltp is None and len(cur_ltp) == 2:
                                vals = list(cur_ltp.values())
                                ov = (1.0 / vals[0]) + (1.0 / vals[1])
                                if 0.98 <= ov <= 1.10:
                                    first_bal_ltp = dict(cur_ltp)
                        else:
                            n_inplay += len(rcs)
    except Exception:
        return None

    if mdef_last is None or str(mdef_last.get("marketType", "")) != "BOTH_TEAMS_TO_SCORE":
        return None

    yes_id = no_id = None
    yes_status = no_status = ""
    for rid, (rname, rstat) in runners.items():
        rn = rname.strip().lower()
        if rn == "yes":
            yes_id, yes_status = rid, rstat
        elif rn == "no":
            no_id, no_status = rid, rstat

    if yes_id is None or no_id is None:
        return None

    won: float = float("nan")
    if yes_status == "WINNER" and no_status == "LOSER":
        won = 1.0
    elif yes_status == "LOSER" and no_status == "WINNER":
        won = 0.0

    def _pair_metrics(d: dict[int, float] | None) -> tuple[float, float, float, float]:
        if not d or yes_id not in d or no_id not in d:
            return (float("nan"), float("nan"), float("nan"), float("nan"))
        oy, on = d[yes_id], d[no_id]
        if oy <= 1.0 or on <= 1.0:
            return (float("nan"), float("nan"), float("nan"), float("nan"))
        py_raw = 1.0 / oy
        pn_raw = 1.0 / on
        ov = py_raw + pn_raw
        return (oy, on, ov, py_raw / ov)

    op_y, op_n, op_ov, op_p = _pair_metrics(first_ltp)
    ob_y, ob_n, ob_ov, ob_p = _pair_metrics(first_bal_ltp)
    cl_y, cl_n, cl_ov, cl_p = _pair_metrics(cur_ltp)

    mtime = str(mdef_last.get("marketTime") or mdef_last.get("openDate") or "")
    bf_date = mtime[:10] if len(mtime) >= 10 else ""

    return {
        "market_id": market_id or "",
        "event_id": str(mdef_last.get("eventId") or ""),
        "event_name": str(mdef_last.get("eventName") or ""),
        "country_code": str(mdef_last.get("countryCode") or ""),
        "market_time": mtime,
        "bf_date": bf_date,
        "market_status": str(mdef_last.get("status") or ""),
        "yes_status": yes_status,
        "no_status": no_status,
        "won": won,
        "n_pre_updates": n_pre,
        "n_inplay_updates": n_inplay,
        "open_ltp_yes": op_y,
        "open_ltp_no": op_n,
        "open_ov": op_ov,
        "open_fair_p_yes": op_p,
        "open_bal_ltp_yes": ob_y,
        "open_bal_ltp_no": ob_n,
        "open_bal_ov": ob_ov,
        "open_bal_fair_p_yes": ob_p,
        "closing_ltp_yes": cl_y,
        "closing_ltp_no": cl_n,
        "closing_ov": cl_ov,
        "closing_fair_p_yes": cl_p,
    }


def parse_all_bz2(max_workers: int = 8) -> pd.DataFrame:
    files = sorted(BZ2_DIR.glob("*.bz2"))
    print(f"Parsing {len(files)} cached BTTS .bz2 files...", flush=True)
    t0 = time.time()
    rows: list[dict[str, Any]] = []
    with ThreadPoolExecutor(max_workers=max_workers) as ex:
        for res in ex.map(parse_single_bz2, files):
            if res is not None:
                rows.append(res)
    df = pd.DataFrame(rows)
    if not df.empty:
        df["closing_bal_ok"] = df["closing_ov"].between(0.98, 1.10)
        df["open_raw_bal_ok"] = df["open_ov"].between(0.98, 1.10)
        df["open_bal_ok"] = df["open_bal_ov"].between(0.98, 1.10)
        df = df.sort_values(["bf_date", "country_code", "event_id", "market_id"]).reset_index(drop=True)
    OUT_PARQUET.parent.mkdir(parents=True, exist_ok=True)
    df.to_parquet(OUT_PARQUET, index=False)
    dt = time.time() - t0
    n_settled = int(df["won"].notna().sum()) if not df.empty else 0
    n_cl_ok = int((df["won"].notna() & df["closing_bal_ok"]).sum()) if not df.empty else 0
    n_op_ok = int((df["won"].notna() & df["open_raw_bal_ok"]).sum()) if not df.empty else 0
    n_ob_ok = int((df["won"].notna() & df["open_bal_ok"]).sum()) if not df.empty else 0
    print(
        f"Parsed {len(df)} BTTS markets in {dt:.1f}s -> {OUT_PARQUET}\n"
        f"  Settled: {n_settled} | Closing [0.98..1.10]: {n_cl_ok} | "
        f"Raw Open [0.98..1.10]: {n_op_ok} | First Balanced Open [0.98..1.10]: {n_ob_ok}",
        flush=True,
    )
    if not df.empty:
        print("  By country_code (settled & closing_bal_ok):")
        print(df[df["won"].notna() & df["closing_bal_ok"]]["country_code"].value_counts().to_dict())
    return df


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--parse-only", action="store_true", help="Skip download and parse already-cached bz2 files.")
    ap.add_argument("--big5-only", action="store_true", help="Only download Big-5/ENG2/SCO Opta-matched eventIds.")
    ap.add_argument("--workers", type=int, default=8, help="Parallel download/parse workers (default 8).")
    args = ap.parse_args()

    if not args.parse_only:
        tok = get_betfair_token()
        fl = fetch_filelist(tok)
        targets = select_target_paths(fl, include_npt=not args.big5_only)
        download_files(tok, targets, max_workers=args.workers)
    parse_all_bz2(max_workers=args.workers)


if __name__ == "__main__":
    main()
