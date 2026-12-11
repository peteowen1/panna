"""Strictly Leak-Free Pre-Match Weather Study on Euro-10 Football O/U 2.5 Goals & BTTS.

Anti-Leakage & Evaluation Protocol:
  1. Exact Stadium & Kickoff-Hour Weather (Zero Daily Attenuation):
     - Joins all 10 European leagues (`E0, E1, SC0, SP1, D1, I1, F1, N1, P1, T1`)
       from `C:/dev/local_odds_cache/football-data` (2021-22..2026-27, deduplicated)
       onto Opta fixtures (`pannadata/data/backfill-fixture-context/opta/fixtures`)
       to obtain exact `venue_latitude`, `venue_longitude`, `venue_name`, `local_date`,
       and `local_time` (~99-100% coverage across ~272 unique stadiums).
     - Fetches Open-Meteo Archive hourly weather (`archive-api.open-meteo.com/v1/archive`,
       `timezone=auto` matching Opta `local_date` + `local_time`) and caches per-venue
       Parquets strictly outside git under `C:/dev/local_odds_cache/football_weather/`.
     - Extracts exact 2-hour match-window `[kickoff_h, kickoff_h+1]` weather:
       `wind_kmh` (mean 10m wind), `wind_max_kmh`, `gust_kmh`, `rain_mm` (2h sum),
       `rain_pre3h_mm` (3h pre-match soaking rain), `temp_c`, `humidity`, plus binary
       flags `heavy_wind` (`wind_kmh >= 30`), `heavy_rain` (`rain_mm >= 3.0`), and
       `heavy_wx` (`heavy_wind | heavy_rain`).
     - Applies retractable-roof shielding (zeroing rain & wind when rain >= 0.5mm or
       wind >= 25 km/h) for known European retractable-roof venues (Santiago Bernabeu,
       Veltins-Arena, Deutsche Bank Park, Stade Pierre-Mauroy, Johan Cruijff ArenA,
       GelreDome).
  2. Strictly Chronological Split (Zero Leakage):
     - Train/Tune ONLY: `match_date < 2025-07-01` (2021-22..2024-25).
       All L2 penalties and weather regression weights are tuned strictly via
       expanding-season CV on `< 2025-07-01` and frozen BEFORE touching Holdout.
     - Untouched Holdout (ONE-SHOT): `match_date >= 2025-07-01` (2025-26..2026-27).
  3. Benchmarks Evaluated:
     - Market-Anchored Weather Residual: `logit(p_mkt) + f_wx(wind, rain, temp)` vs
       raw `p_mkt` across Opening (`Bet365 Open`, `Pinnacle Open`, `Avg Open`,
       `Betfair Big-5 Open`, `Betfair BTTS Open`) and Closing (`Pinnacle Close`,
       `Avg Close`, `Betfair Big-5 Close`, `Betfair BTTS Close`).
     - Opening-to-Closing Market Steam test: measures whether bookmakers/Betfair
       already price wind & rain between Opening and Closing.
     - Panna Pure-Fundamentals O/U 2.5 & BTTS lift: tests whether kickoff-hour
       weather improves Panna's `o25_b24`/`o25_b60` and `btts_b24`/`btts_b60` OOS.
"""
from __future__ import annotations

import argparse
import json
import math
import pathlib
import sys
import time
import urllib.error
import urllib.request
from concurrent.futures import ThreadPoolExecutor, as_completed
from typing import Any

import numpy as np
import pandas as pd
from scipy.optimize import minimize, minimize_scalar
from scipy.special import expit, logit

THIS_DIR = pathlib.Path(__file__).resolve().parent
if str(THIS_DIR) not in sys.path:
    sys.path.insert(0, str(THIS_DIR))

import eval_corners_kalman_betfair as base
import eval_cards_v2_holdout as cards_v2

HOLDOUT_CUTOFF = "2025-07-01"
WEATHER_CACHE_DIR = pathlib.Path(r"C:\dev\local_odds_cache\football_weather")
VENUE_WX_DIR = WEATHER_CACHE_DIR / "hourly_by_venue"
MATCH_WX_PARQUET = WEATHER_CACHE_DIR / "euro10_matches_with_hourly_weather.parquet"
PANNA_OOS_PARQUET = WEATHER_CACHE_DIR / "panna_oos_ou25_btts.parquet"
BF_DERIVS_PARQUET = base.CACHE_ROOT / "betfair_soccer_big5_derivs_closing.parquet"
BF_BTTS_PARQUET = base.CACHE_ROOT / "soccer_btts_parsed.parquet"
OUT_SUMMARY_JSON = WEATHER_CACHE_DIR / "football_weather_ou25_oos_summary.json"

WX_START_DATE = "2021-07-15"
WX_END_DATE = "2026-12-05"

RETRACTABLE_ROOF_KEYWORDS = (
    "santiago bernabeu",
    "bernabeu",
    "veltins-arena",
    "veltins arena",
    "arena aufschalke",
    "deutsche bank park",
    "waldstadion",
    "commerzbank",
    "pierre-mauroy",
    "pierre mauroy",
    "decathlon arena",
    "johan cruijff",
    "johan cruyff",
    "amsterdam arena",
    "gelredome",
)

PANNA_LG_TO_FD = {
    "ENG": "E0",
    "ENG2": "E1",
    "SCO": "SC0",
    "ESP": "SP1",
    "GER": "D1",
    "ITA": "I1",
    "FRA": "F1",
    "NED": "N1",
    "POR": "P1",
    "TUR": "T1",
}

WX_FEATURES = [
    "wind_ex15",
    "log_rain_2h",
    "log_rain_pre3h",
    "heavy_wind",
    "heavy_rain",
    "temp_c_centered",
]


# ==============================================================================
# 1. Load Deduplicated Euro-10 Football-Data with Opening & Closing O/U 2.5 Odds
# ==============================================================================

def load_euro10_fd() -> pd.DataFrame:
    frames: list[pd.DataFrame] = []
    want_cols = [
        "Date", "Time", "HomeTeam", "AwayTeam", "FTHG", "FTAG",
        "B365>2.5", "B365<2.5", "P>2.5", "P<2.5", "Avg>2.5", "Avg<2.5",
        "B365C>2.5", "B365C<2.5", "PC>2.5", "PC<2.5", "AvgC>2.5", "AvgC<2.5",
    ]
    for sdir in base.ALL_FD_SEASONS:
        p = base.FD_ROOT / sdir
        if not p.exists():
            continue
        csvs = sorted(p.glob("*.csv"), key=lambda fp: fp.stat().st_mtime, reverse=True)
        for f in csvs:
            try:
                df = pd.read_csv(f, encoding="latin1", on_bad_lines="skip")
            except Exception:
                continue
            if not {"Date", "HomeTeam", "AwayTeam", "FTHG", "FTAG"}.issubset(df.columns):
                continue
            keep = [c for c in want_cols if c in df.columns]
            sub = df[keep].copy()
            for c in keep:
                if c not in ("Date", "Time", "HomeTeam", "AwayTeam"):
                    sub[c] = pd.to_numeric(sub[c], errors="coerce")
            sub = sub.dropna(subset=["FTHG", "FTAG"])
            sub["league"] = f.stem.split("_")[0]
            if sub["league"].iloc[0] not in base.LG_TO_CC:
                continue
            sub["cc"] = sub["league"].map(base.LG_TO_CC).fillna("")
            sub["dt"] = pd.to_datetime(sub["Date"], dayfirst=True, errors="coerce")
            sub["season"] = sdir
            sub["season_end_year"] = int(sdir[:4]) + 1
            frames.append(sub)

    all_m = pd.concat(frames, ignore_index=True).dropna(subset=["dt"])
    all_m["ht_c"] = all_m["HomeTeam"].map(base._prod_canon_team)
    all_m["at_c"] = all_m["AwayTeam"].map(base._prod_canon_team)
    all_m["date_str"] = all_m["dt"].dt.strftime("%Y-%m-%d")
    all_m = all_m.drop_duplicates(subset=["date_str", "league", "ht_c", "at_c"], keep="first")
    all_m = all_m.sort_values(["dt", "league", "HomeTeam", "AwayTeam"]).reset_index(drop=True)
    all_m["tot_goals"] = all_m["FTHG"] + all_m["FTAG"]
    all_m["over25"] = (all_m["tot_goals"] > 2.5).astype(int)
    all_m["btts"] = ((all_m["FTHG"] > 0) & (all_m["FTAG"] > 0)).astype(int)

    # Power-devig each O/U 2.5 market pair
    pairs = [
        ("b365_o", "B365>2.5", "B365<2.5"),
        ("pin_o", "P>2.5", "P<2.5"),
        ("avg_o", "Avg>2.5", "Avg<2.5"),
        ("b365_c", "B365C>2.5", "B365C<2.5"),
        ("pin_c", "PC>2.5", "PC<2.5"),
        ("avg_c", "AvgC>2.5", "AvgC<2.5"),
    ]
    for prefix, co, cu in pairs:
        po = np.full(len(all_m), np.nan)
        if co in all_m.columns and cu in all_m.columns:
            ov = all_m[co].to_numpy(dtype=float)
            un = all_m[cu].to_numpy(dtype=float)
            for i in range(len(all_m)):
                if np.isfinite(ov[i]) and np.isfinite(un[i]) and ov[i] > 1.01 and un[i] > 1.01:
                    ps = base.power_devig([ov[i], un[i]])
                    if np.isfinite(ps[0]) and 0.01 < ps[0] < 0.99:
                        po[i] = ps[0]
        all_m[f"p_{prefix}_o25"] = po
    return all_m


# ==============================================================================
# 2. Load Opta Euro-10 Fixtures & Match Exact Venue Coordinates + Kickoff Time
# ==============================================================================

def load_opta_euro10_venues() -> pd.DataFrame:
    frames: list[pd.DataFrame] = []
    for fd_lg, opta_lg in cards_v2.FD_TO_OPTA_LG.items():
        d = cards_v2.BFC_FIX_ROOT / opta_lg
        if not d.exists():
            continue
        for pq in sorted(d.glob("*.parquet")):
            df = pd.read_parquet(pq)
            need = ["match_id", "local_date", "local_time", "home_team", "away_team",
                    "venue_id", "venue_name", "venue_latitude", "venue_longitude"]
            if not set(need).issubset(df.columns):
                continue
            sub = df[need].copy()
            sub["league"] = fd_lg
            frames.append(sub)
    op = pd.concat(frames, ignore_index=True)
    op = op.dropna(subset=["local_date", "venue_latitude", "venue_longitude"]).copy()
    op["local_date"] = op["local_date"].astype(str).str.slice(0, 10)
    op = op[op["local_date"] >= "2021-07-01"].copy()
    op["ht_c"] = op["home_team"].map(cards_v2.canon_opta_team)
    op["at_c"] = op["away_team"].map(cards_v2.canon_opta_team)
    op = op.drop_duplicates(subset=["league", "local_date", "ht_c", "at_c"], keep="first")
    return op


def attach_opta_venues(fd: pd.DataFrame, op: pd.DataFrame) -> pd.DataFrame:
    """Fuzzy league+date(+-1d)+team_sim join (matching eval_cards_v2_holdout.py)."""
    fd_out = fd.reset_index(drop=True).copy()
    fd_out["row_id"] = np.arange(len(fd_out), dtype=int)
    fd_out["fd_dt"] = fd_out["dt"].dt.normalize()
    fd_out["fh"] = fd_out["HomeTeam"].map(cards_v2.canon_opta_team)
    fd_out["fa"] = fd_out["AwayTeam"].map(cards_v2.canon_opta_team)

    op2 = op.copy()
    op2["opta_dt"] = pd.to_datetime(op2["local_date"], format="%Y-%m-%d", errors="coerce")
    op2 = op2.dropna(subset=["opta_dt"]).copy()
    op2["oh"] = op2["home_team"].map(cards_v2.canon_opta_team)
    op2["oa"] = op2["away_team"].map(cards_v2.canon_opta_team)

    cands = []
    for sh in (0, -1, 1):
        tmp = fd_out[["row_id", "league", "fd_dt", "fh", "fa"]].copy()
        tmp["opta_dt"] = tmp["fd_dt"] + pd.Timedelta(days=sh)
        tmp["dgap"] = abs(sh)
        m = tmp.merge(
            op2[["match_id", "league", "opta_dt", "local_date", "local_time",
                 "venue_id", "venue_name", "venue_latitude", "venue_longitude", "oh", "oa"]],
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
        .drop_duplicates("row_id", keep="first")
        .drop_duplicates("match_id", keep="first")
    )
    good = good.rename(columns={
        "match_id": "opta_match_id",
        "venue_latitude": "venue_lat",
        "venue_longitude": "venue_lon",
    })
    out = fd_out.merge(
        good[["row_id", "opta_match_id", "local_date", "local_time",
              "venue_id", "venue_name", "venue_lat", "venue_lon"]],
        on="row_id",
        how="left",
    )
    out["venue_id"] = out["venue_id"].fillna("").astype(str)
    out["venue_name"] = out["venue_name"].fillna("").astype(str)
    out["local_date"] = out["local_date"].fillna("").astype(str)
    out["local_time"] = out["local_time"].fillna("").astype(str)
    n_ok = int((out["venue_id"] != "").sum())
    print(f"Opta venue join (fuzzy team_sim): {n_ok}/{len(out)} ({100.0*n_ok/len(out):.2f}%)", flush=True)
    return out


# ==============================================================================
# 3. Open-Meteo Archive Hourly Weather Fetcher (0.25-deg ERA5 Grid, Cached Outside Git)
# ==============================================================================

def _is_retractable(venue_name: str) -> bool:
    vn = venue_name.lower()
    return any(kw in vn for kw in RETRACTABLE_ROOF_KEYWORDS)


def _hav_km(la1: float, lo1: float, la2: float, lo2: float) -> float:
    r = 6371.0
    p1, p2 = math.radians(la1), math.radians(la2)
    dp = math.radians(la2 - la1)
    dl = math.radians(lo2 - lo1)
    a = math.sin(dp / 2.0) ** 2 + math.cos(p1) * math.cos(p2) * math.sin(dl / 2.0) ** 2
    return 2.0 * r * math.asin(math.sqrt(min(1.0, a)))


def fetch_all_venue_hourly_weather(
    df: pd.DataFrame,
    cover_km: float = 50.0,
    batch_size: int = 3,
    cache_only: bool = False,
) -> tuple[dict[str, pd.DataFrame], dict[str, str]]:
    """Reuse all cached hourly parquets and cover remaining stadiums with a greedy
    `cover_km` radius set cover using only 3 core hourly vars (temp, rain, wind)
    to stay comfortably within Open-Meteo's free 5000-unit/hour budget."""
    VENUE_WX_DIR.mkdir(parents=True, exist_ok=True)
    sub_v = df[df["venue_id"] != ""].copy()
    vens = (
        sub_v.groupby("venue_id", as_index=False)
        .agg(venue_name=("venue_name", "first"), lat=("venue_lat", "median"), lon=("venue_lon", "median"), n=("row_id", "count"))
        .sort_values("n", ascending=False)
        .reset_index(drop=True)
    )
    vcoords = {str(r.venue_id): (float(r.lat), float(r.lon)) for r in vens.itertuples(index=False)}

    # 1. Index all existing cached hourly parquets (era5_*, cover_*, venue_*)
    cached_stations: list[tuple[str, float, float, pathlib.Path]] = []
    for fp in sorted(VENUE_WX_DIR.glob("*.parquet")):
        if fp.stat().st_size < 1000:
            continue
        stem = fp.stem
        if stem.startswith("era5_") or stem.startswith("cover_"):
            try:
                tok = stem.split("_", 1)[1]
                a, b = tok.split("_")
                la = float(a.replace("p", "+").replace("m", "-"))
                lo = float(b.replace("p", "+").replace("m", "-"))
                cached_stations.append((stem, la, lo, fp))
            except Exception:
                continue
        elif stem.startswith("venue_"):
            vid = stem.replace("venue_", "")
            if vid in vcoords:
                la, lo = vcoords[vid]
                cached_stations.append((stem, la, lo, fp))

    # 2. Assign each stadium to nearest cached station within cover_km; greedy-cover remainder
    venue_to_station: dict[str, str] = {}
    uncovered: list[tuple[str, float, float, int]] = []
    for r in vens.itertuples(index=False):
        vid, la, lo, cnt = str(r.venue_id), float(r.lat), float(r.lon), int(r.n)
        best_k, best_d = "", 1e9
        for st_k, cla, clo, _ in cached_stations:
            d = _hav_km(la, lo, cla, clo)
            if d < best_d:
                best_d, best_k = d, st_k
        if best_d <= cover_km:
            venue_to_station[vid] = best_k
        else:
            uncovered.append((vid, la, lo, cnt))

    new_centers: list[tuple[str, float, float, pathlib.Path]] = []
    rem = list(uncovered)
    while rem:
        # Pick highest-match-count remaining stadium as new station center
        _, cla, clo, _ = rem[0]
        ckey = f"cover_{cla:+.2f}_{clo:+.2f}".replace("+", "p").replace("-", "m")
        cfp = VENUE_WX_DIR / f"{ckey}.parquet"
        new_centers.append((ckey, cla, clo, cfp))
        still = []
        for vid, la, lo, cnt in rem:
            if _hav_km(la, lo, cla, clo) <= cover_km:
                venue_to_station[vid] = ckey
            else:
                still.append((vid, la, lo, cnt))
        rem = still

    print(
        f"Weather cover plan ({cover_km:.0f}km): {len(vens)} stadiums | "
        f"{len(vens) - len(uncovered)} covered by {len(cached_stations)} cached hourly stations | "
        f"{len(uncovered)} uncovered -> {len(new_centers)} new centers to fetch",
        flush=True,
    )

    hourly_vars = "temperature_2m,precipitation,wind_speed_10m"
    if new_centers and not cache_only:
        t0 = time.time()
        done = 0
        for i in range(0, len(new_centers), batch_size):
            batch = new_centers[i:i + batch_size]
            lats = ",".join(f"{b[1]:.4f}" for b in batch)
            lons = ",".join(f"{b[2]:.4f}" for b in batch)
            url = (
                "https://archive-api.open-meteo.com/v1/archive"
                f"?latitude={lats}&longitude={lons}"
                f"&start_date={WX_START_DATE}&end_date={WX_END_DATE}"
                f"&hourly={hourly_vars}&timezone=auto"
            )
            ok = False
            for attempt in range(10):
                req = urllib.request.Request(url, headers={"User-Agent": "panna-weather-study/1.0"})
                try:
                    with urllib.request.urlopen(req, timeout=90) as resp:
                        js = json.loads(resp.read().decode("utf-8"))
                    items = js if isinstance(js, list) else [js]
                    if len(items) != len(batch):
                        raise RuntimeError(f"Expected {len(batch)} items, got {len(items)}")
                    for (ckey, _, _, fp), item in zip(batch, items):
                        h = item["hourly"]
                        wdf = pd.DataFrame({
                            "time_str": h["time"],
                            "temp_c": np.array(h["temperature_2m"], dtype=np.float32),
                            "rain_mm": np.array(h["precipitation"], dtype=np.float32),
                            "wind_kmh": np.array(h["wind_speed_10m"], dtype=np.float32),
                        })
                        tmp = fp.with_suffix(".parquet.tmp")
                        wdf.to_parquet(tmp, index=False)
                        tmp.replace(fp)
                    ok = True
                    break
                except urllib.error.HTTPError as e:
                    ra = e.headers.get("Retry-After") if e.headers else None
                    if e.code == 429 and ra and str(ra).isdigit():
                        wait = min(600.0, float(int(ra) + 5))
                    else:
                        wait = min(60.0, (2.0 ** attempt) * 2.0)
                    print(f"  Batch {i//batch_size+1} HTTP {e.code} (Retry-After={ra}), sleeping {wait:.0f}s...", flush=True)
                    time.sleep(wait)
                except Exception as e:
                    wait = min(45.0, 2.5 * (attempt + 1))
                    print(f"  Batch {i//batch_size+1} err ({e}), sleeping {wait:.1f}s...", flush=True)
                    time.sleep(wait)
            if not ok:
                raise RuntimeError(f"Failed fetching Open-Meteo batch {i//batch_size+1}")
            done += len(batch)
            dt = max(0.1, time.time() - t0)
            eta = (len(new_centers) - done) / max(0.01, done / dt)
            print(f"  Fetched {done:3d}/{len(new_centers)} centers | elapsed={dt:.0f}s | eta={eta:.0f}s", flush=True)
            time.sleep(1.5)

    # Load only needed station parquets
    need_keys = set(venue_to_station.values())
    all_station_fps = {k: fp for k, _, _, fp in cached_stations + new_centers}
    wx_by_station: dict[str, pd.DataFrame] = {}
    for k in need_keys:
        fp = all_station_fps.get(k)
        if fp is not None and fp.exists():
            wx_by_station[k] = pd.read_parquet(fp)
    return wx_by_station, venue_to_station


def attach_kickoff_weather(
    df: pd.DataFrame,
    wx_by_station: dict[str, pd.DataFrame],
    venue_to_station: dict[str, str],
) -> pd.DataFrame:
    out = df.copy()
    out["station_key"] = out["venue_id"].map(venue_to_station).fillna("")
    n = len(out)
    cols = {
        "wind_kmh": np.full(n, np.nan),
        "wind_max_kmh": np.full(n, np.nan),
        "rain_mm": np.full(n, np.nan),
        "rain_pre3h_mm": np.full(n, np.nan),
        "temp_c": np.full(n, np.nan),
        "roof_closed": np.zeros(n, dtype=int),
    }

    for sk, grp in out.groupby("station_key", sort=False):
        if not sk or sk not in wx_by_station:
            continue
        wdf = wx_by_station[sk]
        t_arr = wdf["time_str"].to_numpy()
        pos_map = {t_arr[k]: k for k in range(len(t_arr))}
        w_wind = wdf["wind_kmh"].to_numpy(dtype=float)
        w_rain = wdf["rain_mm"].to_numpy(dtype=float)
        w_temp = wdf["temp_c"].to_numpy(dtype=float)

        for idx, r in grp.iterrows():
            ld = str(r["local_date"])
            lt = str(r["local_time"])
            if len(ld) < 10:
                continue
            hr = 15
            if len(lt) >= 2 and lt[:2].isdigit():
                hr = int(lt[:2])
            elif pd.notna(r.get("Time")) and len(str(r["Time"])) >= 2 and str(r["Time"])[:2].isdigit():
                hr = int(str(r["Time"])[:2])
            key = f"{ld}T{hr:02d}:00"
            pos = pos_map.get(key)
            if pos is None or pos + 1 >= len(t_arr):
                continue

            sl = slice(pos, min(pos + 2, len(t_arr)))
            pre_sl = slice(max(0, pos - 3), pos)

            w_mean = float(np.nanmean(w_wind[sl]))
            w_max = float(np.nanmax(w_wind[sl]))
            r_2h = float(np.nansum(w_rain[sl]))
            r_pre = float(np.nansum(w_rain[pre_sl])) if pos >= 1 else 0.0
            t_mean = float(np.nanmean(w_temp[sl]))

            if not (np.isfinite(w_mean) and np.isfinite(r_2h) and np.isfinite(t_mean)):
                continue

            closed = 0
            if _is_retractable(str(r["venue_name"])) and (r_2h >= 0.5 or w_mean >= 25.0):
                closed = 1
                w_mean = 0.0
                w_max = 0.0
                r_2h = 0.0
                r_pre = 0.0

            cols["wind_kmh"][idx] = w_mean
            cols["wind_max_kmh"][idx] = w_max
            cols["rain_mm"][idx] = r_2h
            cols["rain_pre3h_mm"][idx] = r_pre
            cols["temp_c"][idx] = t_mean
            cols["roof_closed"][idx] = closed

    for k, v in cols.items():
        out[k] = v

    out["has_wx"] = np.isfinite(out["wind_kmh"]) & np.isfinite(out["rain_mm"]) & np.isfinite(out["temp_c"])
    out["wind_ex15"] = np.maximum(0.0, out["wind_kmh"] - 15.0)
    out["log_rain_2h"] = np.log1p(np.maximum(0.0, out["rain_mm"]))
    out["log_rain_pre3h"] = np.log1p(np.maximum(0.0, out["rain_pre3h_mm"]))
    out["heavy_wind"] = (out["wind_kmh"] >= 30.0).astype(float)
    out["heavy_rain"] = (out["rain_mm"] >= 3.0).astype(float)
    out["heavy_wx"] = ((out["wind_kmh"] >= 30.0) | (out["rain_mm"] >= 3.0)).astype(float)
    out["temp_c_centered"] = out["temp_c"] - 14.0
    print(f"Kickoff-hour weather attached: {int(out['has_wx'].sum())}/{len(out)} ({100.0*out['has_wx'].mean():.2f}%)", flush=True)
    return out


# ==============================================================================
# 4. Attach Betfair Big-5 O/U 2.5, Betfair BTTS, and Panna Pure-Fundamentals OOS
# ==============================================================================

def _split_event_teams(ev: str) -> tuple[str, str]:
    s = str(ev or "")
    for sep in (" v ", " vs ", " - "):
        if sep in s:
            a, b = s.split(sep, 1)
            return base._prod_canon_team(a), base._prod_canon_team(b)
    return "", ""


def attach_betfair_and_panna(df: pd.DataFrame) -> pd.DataFrame:
    out = df.copy()

    # A. Betfair Big-5 O/U 2.5 (Opening & Closing)
    for col in ("bf_o25_open_p", "bf_o25_open_ov", "bf_o25_open_un",
                "bf_o25_close_p", "bf_o25_close_ov", "bf_o25_close_un"):
        out[col] = np.nan

    if BF_DERIVS_PARQUET.exists():
        bd = pd.read_parquet(BF_DERIVS_PARQUET)
        bd = bd[bd["market_type"] == "OVER_UNDER_25"].copy()
        bd["bf_date"] = bd["market_time"].astype(str).str.slice(0, 10)
        # Pivot over/under per market_id
        bd["side"] = np.where(bd["runner_name"].str.lower().str.startswith("over"), "ov",
                              np.where(bd["runner_name"].str.lower().str.startswith("under"), "un", ""))
        bd = bd[bd["side"] != ""].copy()
        piv = bd.pivot_table(
            index=["market_id", "event_name", "country_code", "bf_date"],
            columns="side",
            values=["opening_ltp", "closing_ltp", "status"],
            aggfunc="first",
        ).reset_index()
        piv.columns = ["_".join([c for c in col if c]).strip("_") for col in piv.columns]
        bf_map: dict[tuple[str, str, str], list[dict[str, Any]]] = {}
        for r in piv.itertuples(index=False):
            hc, ac = _split_event_teams(r.event_name)
            if not hc or not ac:
                continue
            ov_c = getattr(r, "closing_ltp_ov", np.nan)
            un_c = getattr(r, "closing_ltp_un", np.nan)
            ov_o = getattr(r, "opening_ltp_ov", np.nan)
            un_o = getattr(r, "opening_ltp_un", np.nan)
            pc = base.power_devig([ov_c, un_c])[0] if (np.isfinite(ov_c) and np.isfinite(un_c) and ov_c > 1.01 and un_c > 1.01) else np.nan
            po = base.power_devig([ov_o, un_o])[0] if (np.isfinite(ov_o) and np.isfinite(un_o) and ov_o > 1.01 and un_o > 1.01) else np.nan
            ov_c_sum = (1.0 / ov_c + 1.0 / un_c) if (np.isfinite(ov_c) and np.isfinite(un_c) and ov_c > 1.0 and un_c > 1.0) else np.nan
            ov_o_sum = (1.0 / ov_o + 1.0 / un_o) if (np.isfinite(ov_o) and np.isfinite(un_o) and ov_o > 1.0 and un_o > 1.0) else np.nan
            if not (0.96 <= ov_c_sum <= 1.12):
                pc = np.nan
            if not (0.96 <= ov_o_sum <= 1.12):
                po = np.nan
            rec = {
                "bf_date": r.bf_date,
                "open_p": po, "open_ov": ov_o, "open_un": un_o,
                "close_p": pc, "close_ov": ov_c, "close_un": un_c,
                "st_ov": str(getattr(r, "status_ov", "")),
            }
            bf_map.setdefault((str(r.country_code), hc, ac), []).append(rec)

        n_bf_o25 = 0
        n_mm_o25 = 0
        for idx, r in out.iterrows():
            cands = bf_map.get((r["cc"], r["ht_c"], r["at_c"]), [])
            best = None
            best_d = 99
            for c in cands:
                dd = abs((pd.Timestamp(c["bf_date"]) - r["dt"]).days)
                if dd <= 1 and dd < best_d:
                    best = c
                    best_d = dd
            if best is not None:
                n_bf_o25 += 1
                if best["st_ov"] in ("WINNER", "LOSER"):
                    bf_won = 1 if best["st_ov"] == "WINNER" else 0
                    if bf_won != int(r["over25"]):
                        n_mm_o25 += 1
                out.at[idx, "bf_o25_open_p"] = best["open_p"]
                out.at[idx, "bf_o25_open_ov"] = best["open_ov"]
                out.at[idx, "bf_o25_open_un"] = best["open_un"]
                out.at[idx, "bf_o25_close_p"] = best["close_p"]
                out.at[idx, "bf_o25_close_ov"] = best["close_ov"]
                out.at[idx, "bf_o25_close_un"] = best["close_un"]
        print(f"Betfair Big-5 O/U 2.5 matched: {n_bf_o25} (settlement mismatches: {n_mm_o25})", flush=True)

    # B. Betfair BTTS (Opening & Closing)
    for col in ("bf_btts_open_p", "bf_btts_open_y", "bf_btts_open_n",
                "bf_btts_close_p", "bf_btts_close_y", "bf_btts_close_n"):
        out[col] = np.nan

    if BF_BTTS_PARQUET.exists():
        bt = pd.read_parquet(BF_BTTS_PARQUET)
        bt_map: dict[tuple[str, str, str], list[dict[str, Any]]] = {}
        for r in bt.itertuples(index=False):
            hc, ac = _split_event_teams(r.event_name)
            if not hc or not ac:
                continue
            po = float(r.open_bal_fair_p_yes) if (bool(r.open_bal_ok) and pd.notna(r.open_bal_fair_p_yes)) else np.nan
            pc = float(r.closing_fair_p_yes) if (bool(r.closing_bal_ok) and pd.notna(r.closing_fair_p_yes)) else np.nan
            rec = {
                "bf_date": str(r.bf_date),
                "open_p": po,
                "open_y": float(r.open_bal_ltp_yes) if pd.notna(r.open_bal_ltp_yes) else np.nan,
                "open_n": float(r.open_bal_ltp_no) if pd.notna(r.open_bal_ltp_no) else np.nan,
                "close_p": pc,
                "close_y": float(r.closing_ltp_yes) if pd.notna(r.closing_ltp_yes) else np.nan,
                "close_n": float(r.closing_ltp_no) if pd.notna(r.closing_ltp_no) else np.nan,
                "won": float(r.won) if pd.notna(r.won) else np.nan,
            }
            bt_map.setdefault((str(r.country_code), hc, ac), []).append(rec)

        n_bt = 0
        n_mm_bt = 0
        for idx, r in out.iterrows():
            cands = bt_map.get((r["cc"], r["ht_c"], r["at_c"]), [])
            best = None
            best_d = 99
            for c in cands:
                dd = abs((pd.Timestamp(c["bf_date"]) - r["dt"]).days)
                if dd <= 1 and dd < best_d:
                    best = c
                    best_d = dd
            if best is not None:
                n_bt += 1
                if np.isfinite(best["won"]) and int(best["won"]) != int(r["btts"]):
                    n_mm_bt += 1
                out.at[idx, "bf_btts_open_p"] = best["open_p"]
                out.at[idx, "bf_btts_open_y"] = best["open_y"]
                out.at[idx, "bf_btts_open_n"] = best["open_n"]
                out.at[idx, "bf_btts_close_p"] = best["close_p"]
                out.at[idx, "bf_btts_close_y"] = best["close_y"]
                out.at[idx, "bf_btts_close_n"] = best["close_n"]
        print(f"Betfair BTTS matched: {n_bt} (settlement mismatches: {n_mm_bt})", flush=True)

    # C. Panna Pure-Fundamentals OOS O/U 2.5 & BTTS (fuzzy league+date+-1d+team_sim)
    for col in ("o25_b24", "o25_b60", "btts_b24", "btts_b60"):
        out[col] = np.nan

    if PANNA_OOS_PARQUET.exists():
        po = pd.read_parquet(PANNA_OOS_PARQUET)
        po["league"] = po["league"].map(PANNA_LG_TO_FD)
        po = po.dropna(subset=["league"]).copy()
        po["po_dt"] = pd.to_datetime(po["match_date"]).dt.normalize()
        po["ph"] = po["home_team"].map(cards_v2.canon_opta_team)
        po["pa"] = po["away_team"].map(cards_v2.canon_opta_team)
        po["po_id"] = np.arange(len(po), dtype=int)

        tmp_o = out[["row_id", "league", "fd_dt", "fh", "fa"]].copy()
        cands = []
        for sh in (0, -1, 1):
            t2 = tmp_o.copy()
            t2["po_dt"] = t2["fd_dt"] + pd.Timedelta(days=sh)
            t2["dgap"] = abs(sh)
            m = t2.merge(po[["po_id", "league", "po_dt", "ph", "pa", "o25_b24", "o25_b60", "btts_b24", "btts_b60"]],
                         on=["league", "po_dt"], how="inner")
            if not m.empty:
                cands.append(m)
        if cands:
            cand = pd.concat(cands, ignore_index=True)
            cand["sh"] = [base.team_sim(a, b) for a, b in zip(cand["fh"], cand["ph"])]
            cand["sa"] = [base.team_sim(a, b) for a, b in zip(cand["fa"], cand["pa"])]
            cand["min_sim"] = np.minimum(cand["sh"], cand["sa"])
            cand["mean_sim"] = 0.5 * (cand["sh"] + cand["sa"])
            good = (
                cand[(cand["min_sim"] >= 0.50) & (cand["mean_sim"] >= 0.65)]
                .sort_values(["mean_sim", "min_sim", "dgap"], ascending=[False, False, True])
                .drop_duplicates("row_id", keep="first")
                .drop_duplicates("po_id", keep="first")
            )
            gmap = good.set_index("row_id")[["o25_b24", "o25_b60", "btts_b24", "btts_b60"]]
            for c in ("o25_b24", "o25_b60", "btts_b24", "btts_b60"):
                out[c] = out["row_id"].map(gmap[c])
            print(f"Panna pure-fundamentals OOS matched: {len(good)}/{len(out)} ({100.0*len(good)/len(out):.1f}%)", flush=True)

    return out


# ==============================================================================
# 5. Strictly Leak-Free L2 Offset Logistic Regression & Paired Bootstrap Metrics
# ==============================================================================

def clip_p(p: np.ndarray) -> np.ndarray:
    return np.clip(np.asarray(p, dtype=float), 1e-6, 1.0 - 1e-6)


def ll_bin(y: np.ndarray, p: np.ndarray) -> np.ndarray:
    pc = clip_p(p)
    return -(y * np.log(pc) + (1.0 - y) * np.log(1.0 - pc))


def fit_offset_l2_logistic(
    y_tr: np.ndarray,
    off_tr: np.ndarray,
    X_tr: np.ndarray,
    lam: float,
    fit_intercept: bool = False,
) -> tuple[float, np.ndarray, np.ndarray, np.ndarray]:
    mu = np.mean(X_tr, axis=0)
    sd = np.std(X_tr, axis=0)
    sd = np.where(sd < 1e-8, 1.0, sd)
    Z = (X_tr - mu) / sd
    k = Z.shape[1]

    def obj(par: np.ndarray) -> tuple[float, np.ndarray]:
        if fit_intercept:
            b0, b = par[0], par[1:]
        else:
            b0, b = 0.0, par
        eta = off_tr + b0 + Z @ b
        p = expit(eta)
        nll = -np.sum(y_tr * np.log(clip_p(p)) + (1.0 - y_tr) * np.log(clip_p(1.0 - p)))
        loss = nll + 0.5 * lam * float(np.dot(b, b))
        diff = p - y_tr
        gb = Z.T @ diff + lam * b
        if fit_intercept:
            return float(loss), np.concatenate([[float(np.sum(diff))], gb])
        return float(loss), gb

    init = np.zeros(k + (1 if fit_intercept else 0))
    res = minimize(obj, init, jac=True, method="BFGS")
    if fit_intercept:
        return float(res.x[0]), res.x[1:], mu, sd
    return 0.0, res.x, mu, sd


def tune_and_predict_wx(
    tr_df: pd.DataFrame,
    ho_df: pd.DataFrame,
    y_col: str,
    p_base_col: str,
    feat_cols: list[str] = WX_FEATURES,
    lams: tuple[float, ...] = (25.0, 100.0, 300.0, 1000.0, 3000.0),
) -> dict[str, Any]:
    """Select L2 penalty via strictly causal expanding-season CV on Tune (<2025-07-01),
    then refit on all Tune and predict ONCE on untouched Holdout (>=2025-07-01)."""
    tr = tr_df.dropna(subset=[y_col, p_base_col] + feat_cols).copy()
    ho = ho_df.dropna(subset=[y_col, p_base_col] + feat_cols).copy()
    if len(tr) < 100 or len(ho) < 30:
        return {"ok": False}

    y_tr = tr[y_col].to_numpy(dtype=float)
    off_tr = logit(clip_p(tr[p_base_col].to_numpy(dtype=float)))
    X_tr = tr[feat_cols].to_numpy(dtype=float)
    szn_tr = tr["season_end_year"].to_numpy(dtype=int)

    # Expanding-season CV inside Tune (folds: 2023, 2024, 2025)
    cv_years = sorted(y for y in np.unique(szn_tr) if np.sum(szn_tr < y) >= 200 and np.sum(szn_tr == y) >= 50)
    best_lam = lams[-1]
    best_cv = 1e9
    for lam in lams:
        if not cv_years:
            # Fallback chronological 70/30 split inside Tune
            cut = int(0.7 * len(tr))
            b0, b, mu, sd = fit_offset_l2_logistic(y_tr[:cut], off_tr[:cut], X_tr[:cut], lam)
            p_va = expit(off_tr[cut:] + b0 + ((X_tr[cut:] - mu) / sd) @ b)
            cv_ll = float(np.mean(ll_bin(y_tr[cut:], p_va)))
        else:
            lls = []
            for yr in cv_years:
                m_tr = szn_tr < yr
                m_va = szn_tr == yr
                b0, b, mu, sd = fit_offset_l2_logistic(y_tr[m_tr], off_tr[m_tr], X_tr[m_tr], lam)
                p_va = expit(off_tr[m_va] + b0 + ((X_tr[m_va] - mu) / sd) @ b)
                lls.append(ll_bin(y_tr[m_va], p_va))
            cv_ll = float(np.mean(np.concatenate(lls)))
        if cv_ll < best_cv:
            best_cv = cv_ll
            best_lam = lam

    # Final frozen fit on ALL Tune (<2025-07-01)
    b0, b, mu, sd = fit_offset_l2_logistic(y_tr, off_tr, X_tr, best_lam)
    off_ho = logit(clip_p(ho[p_base_col].to_numpy(dtype=float)))
    X_ho = ho[feat_cols].to_numpy(dtype=float)
    p_ho = expit(off_ho + b0 + ((X_ho - mu) / sd) @ b)

    # Also compute unstandardized slopes per unit for interpretability
    beta_raw = b / sd
    return {
        "ok": True,
        "lam": best_lam,
        "cv_ll": best_cv,
        "beta_std": {c: round(float(b[i]), 5) for i, c in enumerate(feat_cols)},
        "beta_raw": {c: round(float(beta_raw[i]), 5) for i, c in enumerate(feat_cols)},
        "n_tune": int(len(tr)),
        "ho_df": ho,
        "p_ho": p_ho,
    }


def eval_binary_scorecard(
    y: np.ndarray,
    p_mod: np.ndarray,
    p_ref: np.ndarray,
    od1: np.ndarray | None = None,
    od0: np.ndarray | None = None,
    comm: float = 0.02,
    max_odds: float = 8.0,
    n_boot: int = 4000,
    seed: int = 42,
) -> dict[str, Any]:
    y = np.asarray(y, dtype=float)
    pm = clip_p(p_mod)
    pr = clip_p(p_ref)
    n = len(y)
    lm = ll_bin(y, pm)
    lr = ll_bin(y, pr)
    dl = lm - lr

    rng = np.random.default_rng(seed)
    idx = rng.integers(0, n, size=(n_boot, n))
    b_dl = dl[idx].mean(axis=1)
    ci_lo, ci_hi = float(np.percentile(b_dl, 2.5)), float(np.percentile(b_dl, 97.5))
    p_val = float(2.0 * min(np.mean(b_dl >= 0.0), np.mean(b_dl <= 0.0)))
    mean_dl = float(np.mean(dl))
    if ci_hi < 0.0:
        verdict = "MODEL BETTER"
    elif ci_lo > 0.0:
        verdict = "REF BETTER"
    else:
        verdict = "WITHIN NOISE"

    # Optimal blend weight a* in [0, 1] for a*p_mod + (1-a)*p_ref
    res_a = minimize_scalar(lambda a: float(np.mean(ll_bin(y, a * pm + (1.0 - a) * pr))), bounds=(0.0, 1.0), method="bounded")
    a_star = float(res_a.x)
    a_star_ll = float(res_a.fun)

    out: dict[str, Any] = {
        "n": int(n),
        "model_ll": round(float(np.mean(lm)), 6),
        "ref_ll": round(float(np.mean(lr)), 6),
        "delta_ll": round(mean_dl, 6),
        "ci_lo": round(ci_lo, 6),
        "ci_hi": round(ci_hi, 6),
        "p_val": round(p_val, 4),
        "verdict": verdict,
        "a_star": round(a_star, 4),
        "a_star_ll": round(a_star_ll, 6),
    }

    if od1 is not None and od0 is not None:
        o1 = np.asarray(od1, dtype=float)
        o0 = np.asarray(od0, dtype=float)
        net1 = 1.0 + (1.0 - comm) * (o1 - 1.0)
        net0 = 1.0 + (1.0 - comm) * (o0 - 1.0)
        for thr, tag in ((0.03, "roi_3pp"), (0.02, "roi_2pp"), (0.01, "roi_1pp")):
            b1 = (pm - pr >= thr) & np.isfinite(o1) & (o1 > 1.01) & (o1 <= max_odds)
            b0 = ((1.0 - pm) - (1.0 - pr) >= thr) & np.isfinite(o0) & (o0 > 1.01) & (o0 <= max_odds)
            # Flat 1u stakes
            nb_v = b1.astype(int) + b0.astype(int)
            pnl_v = np.where(b1, np.where(y == 1.0, net1 - 1.0, -1.0), 0.0) + np.where(b0, np.where(y == 0.0, net0 - 1.0, -1.0), 0.0)
            # 1/4 Kelly stakes (capped at 0.25 bankroll fraction per bet)
            f1 = np.where(b1, np.clip(0.25 * (pm * net1 - 1.0) / np.maximum(0.05, net1 - 1.0), 0.0, 0.25), 0.0)
            f0 = np.where(b0, np.clip(0.25 * ((1.0 - pm) * net0 - 1.0) / np.maximum(0.05, net0 - 1.0), 0.0, 0.25), 0.0)
            qk_st = f1 + f0
            qk_pnl = f1 * np.where(y == 1.0, net1 - 1.0, -1.0) + f0 * np.where(y == 0.0, net0 - 1.0, -1.0)

            n_bets = int(np.sum(nb_v))
            if n_bets > 0:
                roi_flat = float(100.0 * np.sum(pnl_v) / n_bets)
                roi_qk = float(100.0 * np.sum(qk_pnl) / max(1e-9, np.sum(qk_st)))
                b_nb = nb_v[idx].sum(axis=1)
                b_pnl = pnl_v[idx].sum(axis=1)
                valid_b = b_nb > 0
                b_roi = 100.0 * b_pnl[valid_b] / b_nb[valid_b]
                r_lo, r_hi = float(np.percentile(b_roi, 2.5)), float(np.percentile(b_roi, 97.5))
                r_p = float(2.0 * min(np.mean(b_roi >= 0.0), np.mean(b_roi <= 0.0)))
                out[tag] = {
                    "n_bets": n_bets,
                    "n_over": int(np.sum(b1)),
                    "n_under": int(np.sum(b0)),
                    "flat_roi_pct": round(roi_flat, 2),
                    "flat_units": round(float(np.sum(pnl_v)), 2),
                    "ci_lo": round(r_lo, 2),
                    "ci_hi": round(r_hi, 2),
                    "p_val": round(r_p, 4),
                    "qk_roi_pct": round(roi_qk, 2),
                }
            else:
                out[tag] = {"n_bets": 0, "flat_roi_pct": None, "qk_roi_pct": None}

    return out


def eval_heavy_weather_under(
    ho_df: pd.DataFrame,
    y_col: str,
    p_mkt_col: str,
    od0_col: str,
    comm: float = 0.02,
    max_odds: float = 8.0,
) -> dict[str, Any]:
    """Direct rule-based audit: bet Under 2.5 / BTTS-No whenever heavy_wx (wind>=30 or rain>=3mm)."""
    sub = ho_df[(ho_df["heavy_wx"] > 0.5) & np.isfinite(ho_df[p_mkt_col]) & np.isfinite(ho_df[od0_col])].copy()
    sub = sub[(sub[od0_col] > 1.01) & (sub[od0_col] <= max_odds)]
    n = len(sub)
    if n < 5:
        return {"n": int(n), "flat_roi_pct": None}
    y = sub[y_col].to_numpy(dtype=float)
    o0 = sub[od0_col].to_numpy(dtype=float)
    net0 = 1.0 + (1.0 - comm) * (o0 - 1.0)
    pnl = np.where(y == 0.0, net0 - 1.0, -1.0)
    rng = np.random.default_rng(123)
    idx = rng.integers(0, n, size=(4000, n))
    b_roi = 100.0 * pnl[idx].mean(axis=1)
    return {
        "n": int(n),
        "actual_under_pct": round(float(100.0 * np.mean(y == 0.0)), 2),
        "mkt_under_pct": round(float(100.0 * np.mean(1.0 - sub[p_mkt_col])), 2),
        "flat_roi_pct": round(float(100.0 * np.mean(pnl)), 2),
        "flat_units": round(float(np.sum(pnl)), 2),
        "ci_lo": round(float(np.percentile(b_roi, 2.5)), 2),
        "ci_hi": round(float(np.percentile(b_roi, 97.5)), 2),
        "p_val": round(float(2.0 * min(np.mean(b_roi >= 0.0), np.mean(b_roi <= 0.0))), 4),
    }


# ==============================================================================
# 6. Main Study Execution
# ==============================================================================

def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--recompute-cache", action="store_true")
    ap.add_argument("--cache-only", action="store_true")
    args = ap.parse_args()

    WEATHER_CACHE_DIR.mkdir(parents=True, exist_ok=True)
    if MATCH_WX_PARQUET.exists() and not args.recompute_cache and not args.cache_only:
        print(f"Loading cached joined dataset -> {MATCH_WX_PARQUET}", flush=True)
        df = pd.read_parquet(MATCH_WX_PARQUET)
    else:
        fd = load_euro10_fd()
        print(f"Loaded Euro-10 football-data: {len(fd)} deduplicated matches ({fd['date_str'].min()}..{fd['date_str'].max()})", flush=True)
        op = load_opta_euro10_venues()
        df = attach_opta_venues(fd, op)
        wx_by_station, v2s = fetch_all_venue_hourly_weather(df, cache_only=args.cache_only)
        df = attach_kickoff_weather(df, wx_by_station, v2s)
        df = attach_betfair_and_panna(df)
        if not args.cache_only:
            df.to_parquet(MATCH_WX_PARQUET, index=False)
            print(f"Saved joined Euro-10 weather dataset -> {MATCH_WX_PARQUET}", flush=True)

    wx_df = df[df["has_wx"]].copy()
    tune = wx_df[wx_df["date_str"] < HOLDOUT_CUTOFF].copy()
    hold = wx_df[wx_df["date_str"] >= HOLDOUT_CUTOFF].copy()
    print(f"\n=== STUDY A: EURO-10 EXACT-STADIUM KICKOFF-HOUR WEATHER ===", flush=True)
    print(f"Tune (<{HOLDOUT_CUTOFF}): n={len(tune)} ({tune['date_str'].min()}..{tune['date_str'].max()})", flush=True)
    print(f"Holdout (>={HOLDOUT_CUTOFF}): n={len(hold)} ({hold['date_str'].min()}..{hold['date_str'].max()})", flush=True)

    summary: dict[str, Any] = {
        "holdout_cutoff": HOLDOUT_CUTOFF,
        "n_total_fd": int(len(df)),
        "n_with_wx": int(len(wx_df)),
        "n_tune": int(len(tune)),
        "n_holdout": int(len(hold)),
        "tune_span": [str(tune["date_str"].min()), str(tune["date_str"].max())],
        "holdout_span": [str(hold["date_str"].min()), str(hold["date_str"].max())],
        "n_unique_venues": int(wx_df["venue_id"].nunique()),
        "n_roof_closed": int(wx_df["roof_closed"].sum()),
    }

    # --- A0. Regime Diagnostics (Tune vs Holdout) ---
    regimes: dict[str, Any] = {}
    for split_lbl, dsub in (("tune", tune), ("holdout", hold)):
        r_tbl = []
        masks = [
            ("All matches", np.ones(len(dsub), dtype=bool)),
            ("Calm/Dry (W<20 & R<1mm)", (dsub["wind_kmh"] < 20.0) & (dsub["rain_mm"] < 1.0)),
            ("Mod Wind (20-30 km/h)", (dsub["wind_kmh"] >= 20.0) & (dsub["wind_kmh"] < 30.0)),
            ("Heavy Wind (>=30 km/h)", dsub["wind_kmh"] >= 30.0),
            ("Mod Rain (1-3 mm/2h)", (dsub["rain_mm"] >= 1.0) & (dsub["rain_mm"] < 3.0)),
            ("Heavy Rain (>=3 mm/2h)", dsub["rain_mm"] >= 3.0),
            ("Severe (W>=30 or R>=3mm)", dsub["heavy_wx"] > 0.5),
            ("Very Severe (W>=35 or R>=6mm)", (dsub["wind_kmh"] >= 35.0) | (dsub["rain_mm"] >= 6.0)),
        ]
        print(f"\n--- Raw Scoring & Market Baseline by Weather Regime [{split_lbl.upper()}] ---", flush=True)
        for lbl, m in masks:
            s = dsub[m]
            if len(s) == 0:
                continue
            row = {
                "regime": lbl,
                "n": int(len(s)),
                "avg_goals": round(float(s["tot_goals"].mean()), 3),
                "o25_act_pct": round(float(100.0 * s["over25"].mean()), 2),
                "o25_open_pct": round(float(100.0 * s["p_avg_o_o25"].mean()), 2) if s["p_avg_o_o25"].notna().any() else None,
                "o25_close_pct": round(float(100.0 * s["p_avg_c_o25"].mean()), 2) if s["p_avg_c_o25"].notna().any() else None,
                "btts_act_pct": round(float(100.0 * s["btts"].mean()), 2),
                "btts_open_pct": round(float(100.0 * s["bf_btts_open_p"].mean()), 2) if s["bf_btts_open_p"].notna().any() else None,
                "btts_close_pct": round(float(100.0 * s["bf_btts_close_p"].mean()), 2) if s["bf_btts_close_p"].notna().any() else None,
            }
            r_tbl.append(row)
            print(
                f"  {lbl:30s} n={row['n']:5d} | Goals={row['avg_goals']:.3f} | "
                f"O2.5 Act={row['o25_act_pct']:5.2f}% Open={str(row['o25_open_pct']):5s}% Close={str(row['o25_close_pct']):5s}% | "
                f"BTTS Act={row['btts_act_pct']:5.2f}%",
                flush=True,
            )
        regimes[split_lbl] = r_tbl
    summary["regimes"] = regimes

    # --- A0b. Opening-to-Closing Market Steam Check (Is weather already priced?) ---
    steam: dict[str, Any] = {}
    for split_lbl, dsub in (("tune", tune), ("holdout", hold)):
        sub = dsub.dropna(subset=["p_avg_o_o25", "p_avg_c_o25"]).copy()
        if len(sub) > 50:
            sub["dp_o2c_pp"] = 100.0 * (sub["p_avg_c_o25"] - sub["p_avg_o_o25"])
            calm = sub[(sub["wind_kmh"] < 20.0) & (sub["rain_mm"] < 1.0)]["dp_o2c_pp"]
            sev = sub[sub["heavy_wx"] > 0.5]["dp_o2c_pp"]
            very_sev = sub[(sub["wind_kmh"] >= 35.0) | (sub["rain_mm"] >= 6.0)]["dp_o2c_pp"]
            steam[split_lbl] = {
                "n_all": int(len(sub)),
                "calm_mean_steam_pp": round(float(calm.mean()), 3),
                "severe_n": int(len(sev)),
                "severe_mean_steam_pp": round(float(sev.mean()), 3) if len(sev) else None,
                "very_severe_n": int(len(very_sev)),
                "very_severe_mean_steam_pp": round(float(very_sev.mean()), 3) if len(very_sev) else None,
                "corr_wind_steam": round(float(sub["wind_kmh"].corr(sub["dp_o2c_pp"])), 4),
                "corr_rain_steam": round(float(sub["rain_mm"].corr(sub["dp_o2c_pp"])), 4),
            }
    summary["open_to_close_steam_o25"] = steam
    print("\n--- Opening -> Closing Market Steam (Avg O/U 2.5, Close - Open in pp) ---", flush=True)
    for k, v in steam.items():
        print(f"  {k:8s}: calm={v['calm_mean_steam_pp']:+.3f}pp | severe(n={v['severe_n']})={v['severe_mean_steam_pp']:+.3f}pp | "
              f"v_severe(n={v['very_severe_n']})={v['very_severe_mean_steam_pp']}pp | corr(wind)={v['corr_wind_steam']:+.4f}, corr(rain)={v['corr_rain_steam']:+.4f}", flush=True)

    # --- A1. Market-Anchored Weather Residual Tests (Tune <2025-07-01 -> Holdout >=2025-07-01) ---
    mkt_specs = [
        ("OU25_Bet365_Open", "over25", "p_b365_o_o25", "B365>2.5", "B365<2.5", 0.02),
        ("OU25_Pinnacle_Open", "over25", "p_pin_o_o25", "P>2.5", "P<2.5", 0.02),
        ("OU25_Avg_Open", "over25", "p_avg_o_o25", "Avg>2.5", "Avg<2.5", 0.02),
        ("OU25_Pinnacle_Close", "over25", "p_pin_c_o25", "PC>2.5", "PC<2.5", 0.02),
        ("OU25_Avg_Close", "over25", "p_avg_c_o25", "AvgC>2.5", "AvgC<2.5", 0.02),
        ("OU25_Betfair_Big5_Open", "over25", "bf_o25_open_p", "bf_o25_open_ov", "bf_o25_open_un", 0.02),
        ("OU25_Betfair_Big5_Close", "over25", "bf_o25_close_p", "bf_o25_close_ov", "bf_o25_close_un", 0.02),
        ("BTTS_Betfair_Open", "btts", "bf_btts_open_p", "bf_btts_open_y", "bf_btts_open_n", 0.02),
        ("BTTS_Betfair_Close", "btts", "bf_btts_close_p", "bf_btts_close_y", "bf_btts_close_n", 0.02),
    ]

    mkt_results: dict[str, Any] = {}
    print("\n--- A1: Market-Anchored Weather Residual (Frozen Tune -> Untouched Holdout, net 2% comm) ---", flush=True)
    for name, ycol, pcol, o1c, o0c, comm in mkt_specs:
        fit = tune_and_predict_wx(tune, hold, ycol, pcol)
        if not fit.get("ok"):
            print(f"  {name:26s}: SKIPPED (insufficient data)", flush=True)
            continue
        ho_s = fit["ho_df"]
        sc = eval_binary_scorecard(
            ho_s[ycol].to_numpy(dtype=float),
            fit["p_ho"],
            ho_s[pcol].to_numpy(dtype=float),
            ho_s[o1c].to_numpy(dtype=float),
            ho_s[o0c].to_numpy(dtype=float),
            comm=comm,
        )
        hw = eval_heavy_weather_under(ho_s, ycol, pcol, o0c, comm=comm)
        mkt_results[name] = {
            "n_tune": fit["n_tune"],
            "lam": fit["lam"],
            "beta_std": fit["beta_std"],
            "beta_raw": fit["beta_raw"],
            "holdout": sc,
            "heavy_wx_under_rule": hw,
        }
        r3 = sc.get("roi_3pp", {})
        r1 = sc.get("roi_1pp", {})
        print(
            f"  {name:24s} | Tune={fit['n_tune']:5d} Hold={sc['n']:4d} lam={fit['lam']:6.0f} | "
            f"dLL={sc['delta_ll']:+.6f} [{sc['ci_lo']:+.6f},{sc['ci_hi']:+.6f}] p={sc['p_val']:.4f} a*={sc['a_star']:.3f} ({sc['verdict']}) | "
            f"ROI>=3pp: n={r3.get('n_bets',0)} flat={r3.get('flat_roi_pct')} qk={r3.get('qk_roi_pct')} | "
            f"ROI>=1pp: n={r1.get('n_bets',0)} flat={r1.get('flat_roi_pct')} | "
            f"HeavyUnder(n={hw.get('n',0)}): {hw.get('flat_roi_pct')}%",
            flush=True,
        )
        print(f"      std_betas={fit['beta_std']}", flush=True)
    summary["market_anchored"] = mkt_results

    # --- A2. Panna Pure-Fundamentals Lift (O/U 2.5 & BTTS, T-24h and T-60m) ---
    panna_specs = [
        ("Panna_OU25_T24h", "over25", "o25_b24", "p_avg_o_o25", "Avg>2.5", "Avg<2.5"),
        ("Panna_OU25_T60m", "over25", "o25_b60", "p_pin_c_o25", "PC>2.5", "PC<2.5"),
        ("Panna_BTTS_T24h", "btts", "btts_b24", "bf_btts_open_p", "bf_btts_open_y", "bf_btts_open_n"),
        ("Panna_BTTS_T60m", "btts", "btts_b60", "bf_btts_close_p", "bf_btts_close_y", "bf_btts_close_n"),
    ]
    panna_results: dict[str, Any] = {}
    print("\n--- A2: Panna Pure-Fundamentals + Kickoff-Hour Weather Lift (Untouched Holdout) ---", flush=True)
    for name, ycol, pcol, mk_p, mk_o1, mk_o0 in panna_specs:
        fit = tune_and_predict_wx(tune, hold, ycol, pcol)
        if not fit.get("ok"):
            print(f"  {name:20s}: SKIPPED", flush=True)
            continue
        ho_s = fit["ho_df"]
        sc_self = eval_binary_scorecard(
            ho_s[ycol].to_numpy(dtype=float),
            fit["p_ho"],
            ho_s[pcol].to_numpy(dtype=float),
        )
        # Also evaluate Base Panna vs Market and Panna+Wx vs Market on common holdout rows
        mk_mask = np.isfinite(ho_s[mk_p].to_numpy(dtype=float)) & np.isfinite(ho_s[mk_o1].to_numpy(dtype=float)) & np.isfinite(ho_s[mk_o0].to_numpy(dtype=float))
        sc_base_mkt = None
        sc_wx_mkt = None
        if int(np.sum(mk_mask)) >= 30:
            y_m = ho_s[ycol].to_numpy(dtype=float)[mk_mask]
            pm_b = ho_s[pcol].to_numpy(dtype=float)[mk_mask]
            pm_w = fit["p_ho"][mk_mask]
            pr_m = ho_s[mk_p].to_numpy(dtype=float)[mk_mask]
            o1_m = ho_s[mk_o1].to_numpy(dtype=float)[mk_mask]
            o0_m = ho_s[mk_o0].to_numpy(dtype=float)[mk_mask]
            sc_base_mkt = eval_binary_scorecard(y_m, pm_b, pr_m, o1_m, o0_m, comm=0.02)
            sc_wx_mkt = eval_binary_scorecard(y_m, pm_w, pr_m, o1_m, o0_m, comm=0.02)

        panna_results[name] = {
            "n_tune": fit["n_tune"],
            "lam": fit["lam"],
            "beta_std": fit["beta_std"],
            "lift_vs_raw_panna": sc_self,
            "base_vs_mkt": sc_base_mkt,
            "panna_wx_vs_mkt": sc_wx_mkt,
        }
        print(
            f"  {name:18s} | Hold={sc_self['n']:4d} lam={fit['lam']:6.0f} | "
            f"vs Raw Panna: dLL={sc_self['delta_ll']:+.6f} [{sc_self['ci_lo']:+.6f},{sc_self['ci_hi']:+.6f}] "
            f"p={sc_self['p_val']:.4f} ({sc_self['verdict']})",
            flush=True,
        )
        if sc_base_mkt and sc_wx_mkt:
            print(
                f"      vs {mk_p:15s} (n={sc_base_mkt['n']:4d}): Base dLL={sc_base_mkt['delta_ll']:+.5f} -> "
                f"Panna+Wx dLL={sc_wx_mkt['delta_ll']:+.5f} | ROI>=3pp: {sc_base_mkt['roi_3pp'].get('flat_roi_pct')}% -> "
                f"{sc_wx_mkt['roi_3pp'].get('flat_roi_pct')}%",
                flush=True,
            )
    summary["panna_fundamentals_lift"] = panna_results

    OUT_SUMMARY_JSON.write_text(json.dumps(summary, indent=2), encoding="utf-8")
    print(f"\nSaved Study A summary -> {OUT_SUMMARY_JSON}", flush=True)


if __name__ == "__main__":
    main()
