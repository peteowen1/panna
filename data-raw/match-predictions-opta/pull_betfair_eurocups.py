"""Download & parse Betfair Exchange Historic Basic Plan MATCH_ODDS for UEFA European Cups.

UEFA Champions League (UCL), UEFA Europa League (UEL), and UEFA Conference League (UECL)
matches carry an empty countryCode on Betfair Historic Data. We isolate all empty-countryCode
MATCH_ODDS markets per month using the set difference:
    DownloadListOfFiles(countriesCollection=[]) - DownloadListOfFiles(countriesCollection=<all non-empty CCs>)
filtered to dates within +-1 day of played Opta UCL/UEL/UECL fixtures (2021-08..2026-09).

Raw `.bz2` files are cached outside git under:
    C:/dev/local_odds_cache/betfair/soccer_eurocups_bz2/
and parsed with C:/dev/oddsdata/inst/scripts/parse_betfair_bz2_fast.py into:
    C:/dev/local_odds_cache/betfair/betfair_soccer_eurocups_closing.parquet

Strictly offline benchmark data ONLY -- Betfair odds are NEVER model inputs.
"""
from __future__ import annotations

import argparse
import calendar
import http.client
import json
import os
import pathlib
import random
import subprocess
import sys
import threading
import time
import urllib.error
import urllib.parse
import urllib.request
import winreg
from concurrent.futures import ThreadPoolExecutor, as_completed

HIST_API_BASE = "https://historicdata.betfair.com.au/api"
HIST_HOST = "historicdata.betfair.com.au"
CACHE_ROOT = pathlib.Path("C:/dev/local_odds_cache/betfair")
BZ2_DIR = CACHE_ROOT / "soccer_eurocups_bz2"
FILELIST_JSON = CACHE_ROOT / "soccer_eurocups_filelist_2021_2026.json"
DATES_TXT = CACHE_ROOT / "eurocups_dates_exact.txt"
OUT_PARQUET = CACHE_ROOT / "betfair_soccer_eurocups_closing.parquet"
FAST_PARSER = pathlib.Path("C:/dev/oddsdata/inst/scripts/parse_betfair_bz2_fast.py")

MONTH_MAP = {
    "Jan": 1, "Feb": 2, "Mar": 3, "Apr": 4, "May": 5, "Jun": 6,
    "Jul": 7, "Aug": 8, "Sep": 9, "Oct": 10, "Nov": 11, "Dec": 12,
}


def get_betfair_token() -> str:
    try:
        with winreg.OpenKey(winreg.HKEY_CURRENT_USER, "Environment") as k:
            v, _ = winreg.QueryValueEx(k, "BETFAIR_SSOID")
            if v and str(v).strip():
                return str(v).strip()
    except Exception:
        pass
    tok = os.environ.get("BETFAIR_SSOID", "").strip()
    if not tok:
        raise RuntimeError("Missing BETFAIR_SSOID in Windows User registry or environment.")
    return tok


def post_json(tok: str, endpoint: str, body: dict) -> object:
    payload = json.dumps(body).encode("utf-8")
    url = f"{HIST_API_BASE}/{endpoint}"
    for att in range(6):
        try:
            req = urllib.request.Request(
                url,
                data=payload,
                headers={
                    "ssoid": tok,
                    "Content-Type": "application/json",
                    "Accept": "application/json",
                },
                method="POST",
            )
            with urllib.request.urlopen(req, timeout=60) as resp:
                return json.loads(resp.read().decode("utf-8"))
        except urllib.error.HTTPError as e:
            if e.code in (429, 500, 502, 503, 504):
                wait = min(30.0, 2.0 * (att + 1))
                print(f"  [retry {att+1}] {endpoint} HTTP {e.code}, sleeping {wait:.0f}s...", flush=True)
                time.sleep(wait)
                continue
            raise
        except Exception as e:
            wait = min(20.0, 1.5 * (att + 1))
            print(f"  [retry {att+1}] {endpoint} err={e}, sleeping {wait:.0f}s...", flush=True)
            time.sleep(wait)
    raise RuntimeError(f"Failed POST {endpoint} after retries")


def path_date_str(remote_path: str) -> str:
    parts = remote_path.strip("/").split("/")
    # /xds_nfs/edp_processed/BASIC/2024/Sep/17/33516900/1.232127417.bz2
    return f"{int(parts[3]):04d}-{MONTH_MAP.get(parts[4], 0):02d}-{int(parts[5]):02d}"


def fetch_empty_cc_filelist(
    tok: str,
    start_ym: tuple[int, int] = (2021, 8),
    end_ym: tuple[int, int] = (2026, 9),
    refresh: bool = False,
) -> list[str]:
    if FILELIST_JSON.exists() and not refresh:
        data = json.loads(FILELIST_JSON.read_text(encoding="utf-8"))
        paths = data.get("empty_cc_paths", [])
        print(f"Loaded cached empty-CC filelist: {len(paths):,} files from {FILELIST_JSON}", flush=True)
        return paths

    # Check which months actually have target dates so we skip off-season months (e.g. June if no matches)
    target_months: set[tuple[int, int]] | None = None
    if DATES_TXT.exists():
        dates = {ln.strip() for ln in DATES_TXT.read_text(encoding="utf-8").splitlines() if ln.strip()}
        target_months = {(int(d[:4]), int(d[5:7])) for d in dates if len(d) >= 7}
        print(f"Loaded {len(dates)} padded Euro Cup dates across {len(target_months)} active months.", flush=True)

    all_empty: list[str] = []
    y, m = start_ym
    while (y, m) <= end_ym:
        if target_months is not None and (y, m) not in target_months:
            m += 1
            if m > 12:
                m = 1
                y += 1
            continue
        last_d = calendar.monthrange(y, m)[1]
        base_body = {
            "sport": "Soccer",
            "plan": "Basic Plan",
            "fromDay": 1, "fromMonth": m, "fromYear": y,
            "toDay": last_d, "toMonth": m, "toYear": y,
            "marketTypesCollection": ["MATCH_ODDS"],
            "countriesCollection": [],
            "fileTypeCollection": ["M"],
        }
        opts = post_json(tok, "GetCollectionOptions", base_body)
        time.sleep(0.35)
        ccs = [x["name"] for x in opts.get("countriesCollection", []) if x.get("name")]
        n_emp_opt = sum(x.get("count", 0) for x in opts.get("countriesCollection", []) if not x.get("name"))
        if n_emp_opt == 0:
            print(f"  {y}-{m:02d}: empty_cc=0 (skipping)", flush=True)
        else:
            fl_all = post_json(tok, "DownloadListOfFiles", base_body)
            time.sleep(0.35)
            body_ne = dict(base_body, countriesCollection=ccs)
            fl_ne = post_json(tok, "DownloadListOfFiles", body_ne) if ccs else []
            time.sleep(0.35)
            emp = sorted(set(fl_all) - set(fl_ne))
            all_empty.extend(emp)
            print(
                f"  {y}-{m:02d}: all={len(fl_all):5d} | non_empty={len(fl_ne):5d} | "
                f"empty_cc={len(emp):4d} (opt={n_emp_opt:4d}) | cum={len(all_empty):6d}",
                flush=True,
            )
        m += 1
        if m > 12:
            m = 1
            y += 1

    all_empty = sorted(set(all_empty))
    FILELIST_JSON.parent.mkdir(parents=True, exist_ok=True)
    FILELIST_JSON.write_text(json.dumps({"empty_cc_paths": all_empty}), encoding="utf-8")
    print(f"Saved {len(all_empty):,} empty-CC file paths -> {FILELIST_JSON}", flush=True)
    return all_empty


def download_files(tok: str, remote_paths: list[str], max_workers: int = 4) -> dict[str, int]:
    BZ2_DIR.mkdir(parents=True, exist_ok=True)
    to_fetch: list[tuple[str, pathlib.Path]] = []
    cached = 0
    for rp in remote_paths:
        parts = rp.rstrip("/").split("/")
        dest = BZ2_DIR / f"{parts[-2]}_{parts[-1]}"
        if dest.exists() and dest.stat().st_size > 40:
            cached += 1
        else:
            to_fetch.append((rp, dest))

    print(
        f"Download plan: {len(remote_paths):,} total | {cached:,} cached | "
        f"{len(to_fetch):,} to download (workers={max_workers})",
        flush=True,
    )
    if not to_fetch:
        return {"cached": cached, "ok": 0, "err": 0}

    tls = threading.local()

    def _get_conn() -> http.client.HTTPSConnection:
        c = getattr(tls, "conn", None)
        if c is None:
            c = http.client.HTTPSConnection(HIST_HOST, timeout=30)
            tls.conn = c
        return c

    def _reset_conn() -> None:
        c = getattr(tls, "conn", None)
        if c is not None:
            try:
                c.close()
            except Exception:
                pass
            tls.conn = None

    def _dl(item: tuple[str, pathlib.Path]) -> str:
        rp, dest = item
        path_q = "/api/DownloadFile?" + urllib.parse.urlencode({"filePath": rp})
        headers = {"ssoid": tok, "Connection": "keep-alive"}
        for att in range(7):
            try:
                conn = _get_conn()
                conn.request("GET", path_q, headers=headers)
                resp = conn.getresponse()
                raw = resp.read()
                code = resp.status
                if code == 200 and len(raw) > 20:
                    tmp = dest.with_suffix(".bz2.tmp")
                    tmp.write_bytes(raw)
                    tmp.replace(dest)
                    return "ok"
                if code in (429, 500, 502, 503, 504):
                    time.sleep(min(25.0, (1.2 * (att + 1)) + random.uniform(0.1, 0.8)))
                    continue
                return f"http_{code}"
            except Exception:
                _reset_conn()
                time.sleep(min(15.0, (1.0 * (att + 1)) + random.uniform(0.1, 0.5)))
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
            if done % 250 == 0 or done == len(to_fetch):
                dt = max(0.01, time.time() - t0)
                print(
                    f"  Progress: {done:5d}/{len(to_fetch)} | ok={counts['ok']} err={counts['err']} | "
                    f"{done/dt:.1f} files/s | elapsed={dt:.0f}s",
                    flush=True,
                )
    return counts


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--parse-only", action="store_true")
    ap.add_argument("--refresh-filelist", action="store_true")
    ap.add_argument("--workers", type=int, default=4)
    args = ap.parse_args()

    if not args.parse_only:
        tok = get_betfair_token()
        all_empty = fetch_empty_cc_filelist(tok, refresh=args.refresh_filelist)
        if DATES_TXT.exists():
            dates = {ln.strip() for ln in DATES_TXT.read_text(encoding="utf-8").splitlines() if ln.strip()}
            targets = [p for p in all_empty if path_date_str(p) in dates]
            print(f"Filtered empty-CC files to Euro Cup dates (+-1d): {len(targets):,} / {len(all_empty):,}", flush=True)
        else:
            targets = all_empty
        counts = download_files(tok, targets, max_workers=args.workers)
        print(f"Download summary: {counts}", flush=True)

    print(f"Running fast parser: {FAST_PARSER} {BZ2_DIR} {OUT_PARQUET}", flush=True)
    subprocess.run([sys.executable, str(FAST_PARSER), str(BZ2_DIR), str(OUT_PARQUET)], check=True)


if __name__ == "__main__":
    main()
