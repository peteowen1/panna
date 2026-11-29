"""Fail when a published panna file falls behind what has been played (panna#504).

Every run can be green while a published file goes stale: on 2026-11-15 career_panna.parquet
was 28 days old, the newest EPR snapshot 9 days old and MLS/ARG/BRA game logs 46 days behind.
This reads each file's own date column where it has one (DuckDB over HTTP range requests, so
the 900 MB weekly files are not downloaded), or the release asset's upload time where it has
none, and compares it with an allowed lag. Game logs are checked per league against the newest
Played fixture of the same competition in opta_fixtures.parquet. A league with a Played fixture
on/after GAME_LOG_SINCE must have rows in some season file and keep up with its fixtures; a league
played at any time with no rows in any season file is missing.

Usage (from panna/):  python data-raw/check_published_freshness.py [--today YYYY-MM-DD]
  --today  pretend today is this date (to test the failure path)
Exit 1 when any file is past its allowed lag, a game-log league trails its fixtures, or a league
that has played has no game-log rows in any season file.
Allowed lags follow each file's schedule (daily nightly, weekly Wed/Mon jobs, monthly as-of);
change them in CHECKS / GAME_LOG_LAG_DAYS.
"""
import argparse
import datetime as dt
import json
import re
import subprocess
import sys
from pathlib import Path

import duckdb

BASE = "https://github.com/peteowen1/pannadata/releases/download"
GAME_LOG_LAG_DAYS = 3        # a league's newest game-log match vs its newest Played fixture
GAME_LOG_SINCE = dt.date(2025, 7, 1)  # a league with a Played fixture on/after this must keep up
GAME_LOG_FILE = re.compile(r"game_logs_\d{4}-\d{4}\.parquet")  # every season file in blog-latest

# (release, file, date column or None for the asset upload time, allowed lag in days, why)
CHECKS = [
    ("opta-latest", "opta_fixtures.parquet", "match_date", 3, "daily scrape; newest Played fixture anywhere"),
    ("opta-latest", "opta_epr_weekly.parquet", "snapshot_date", 8, "epr-weekly-snapshot.yml, Wednesdays"),
    ("opta-latest", "opta_psr_weekly.parquet", "snapshot_date", 8, "psr-weekly-snapshot.yml, Wednesdays"),
    ("ratings-data", "career_panna.parquet", None, 8, "career-panna.yml, Mondays"),
    ("ratings-data", "career_panna_asof.parquet", "ref_date", 40, "career-panna-asof.yml, 2nd of the month"),
    ("ratings-data", "seasonal_xrapm.parquet", None, 3, "opta-pipeline.yml, nightly"),
    ("blog-latest", "team_strength.parquet", None, 3, "predictions nightly"),
    ("blog-latest", "match_predictions.parquet", None, 3, "predictions nightly"),
]


def league_map():
    """panna league code -> Opta competition name, read from R/opta_loaders.R (one source)."""
    src = (Path(__file__).resolve().parent.parent / "R" / "opta_loaders.R").read_text(encoding="utf-8")
    block = src[src.index("OPTA_LEAGUES <- c("):]
    block = block[: block.index("\n)")]
    return dict(re.findall(r'^\s*(\w+)\s*=\s*"([^"]+)"', block, flags=re.M))


def game_log_leagues():
    """The leagues 10b builds game logs for: PANNA_LEAGUE_GROUPS in R/constants.R
    (resolve_blog_leagues() in data-raw/pipeline_utils.R takes exactly these)."""
    src = (Path(__file__).resolve().parent.parent / "R" / "constants.R").read_text(encoding="utf-8")
    block = src[src.index("PANNA_LEAGUE_GROUPS <- list("):]
    block = block[: block.index("\n)")]
    codes = re.findall(r'"([^"]+)"', block)
    if len(codes) < 10:
        raise SystemExit(f"could not read PANNA_LEAGUE_GROUPS from R/constants.R (got {codes})")
    return codes


def asset_times(release):
    out = subprocess.run(["gh", "release", "view", release, "-R", "peteowen1/pannadata", "--json", "assets"],
                         capture_output=True, text=True, check=True).stdout
    return {a["name"]: dt.datetime.fromisoformat(a["updatedAt"].replace("Z", "+00:00")).date()
            for a in json.loads(out)["assets"]}


def as_date(v):
    if isinstance(v, dt.datetime):
        return v.date()
    if isinstance(v, dt.date):
        return v
    return dt.date.fromisoformat(str(v)[:10])


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--today")
    a = ap.parse_args()
    today = dt.date.fromisoformat(a.today) if a.today else dt.datetime.now(dt.timezone.utc).date()
    con = duckdb.connect()
    con.execute("INSTALL httpfs; LOAD httpfs;")
    fx = {comp: as_date(d) for comp, d in con.execute(
        f"SELECT competition, max(match_date) FROM read_parquet('{BASE}/opta-latest/opta_fixtures.parquet') "
        "WHERE match_status = 'Played' GROUP BY 1").fetchall()}
    fx_all = max(fx.values(), default=None)  # newest Played fixture in any league
    times = {}
    fails = []

    print(f"freshness check, today {today} (UTC); newest Played fixture in any league {fx_all}\n")
    print(f"{'file':34} {'newest':>10} {'days':>5} {'behind':>6} {'allowed':>7}  source")
    for rel, f, col, lag, why in CHECKS:
        if col:
            v = con.execute(f"SELECT max({col}) FROM read_parquet('{BASE}/{rel}/{f}')"
                            + (" WHERE match_status = 'Played'" if f == "opta_fixtures.parquet" else "")).fetchone()[0]
            newest, src = (as_date(v) if v is not None else None), col
        else:
            if rel not in times:
                times[rel] = asset_times(rel)
            newest, src = times[rel].get(f), "upload time"
        if newest is None:
            print(f"{f:34} {'MISSING':>10} {'':>5} {'':>6} {lag:>7}  {why}")
            fails.append(f"{f}: missing or empty")
            continue
        age = (today - newest).days  # what the allowed lag is checked against
        behind = (fx_all - newest).days if fx_all else ""  # info: file date vs newest Played fixture
        flag = "  <-- STALE" if age > lag else ""
        print(f"{f:34} {newest.isoformat():>10} {age:>5} {behind!s:>6} {lag:>7}  {src}; {why}{flag}")
        if age > lag:
            fails.append(f"{f}: {age} days old, allowed {lag}")

    # Game logs per league vs the newest Played fixture of the same competition.
    lm = league_map()
    blog = times.get("blog-latest") or asset_times("blog-latest")
    # Every season file, not a fixed list: a league's rows can sit in any of them (AFCON 2025
    # is in game_logs_2024-2025, not in the 2025-26 file).
    files = sorted(n for n in blog if GAME_LOG_FILE.fullmatch(n))
    if files:
        union = " UNION ALL ".join(f"SELECT league, match_date FROM read_parquet('{BASE}/blog-latest/{g}')"
                                   for g in files)
        gl = {lg: (n, as_date(newest)) for lg, n, newest in
              con.execute(f"SELECT league, count(*), max(match_date) FROM ({union}) GROUP BY 1").fetchall()}
    else:
        fails.append("game logs: no game_logs_<season>.parquet in blog-latest")
        gl = {}
    print(f"\ngame logs per league (rows and newest match across {len(files)} season files vs newest Played "
          f"fixture; allowed lag {GAME_LOG_LAG_DAYS} days; a league with a Played fixture on/after {GAME_LOG_SINCE} "
          f"is checked)")
    print(f"{'league':7} {'competition':28} {'rows':>7} {'game logs':>10} {'fixtures':>10} {'behind':>6}")
    n_checked = 0
    n_dormant = 0
    # Every league 10b should build, not only those already in the files: a league
    # that has played and has NO game-log rows is the worst kind of stale.
    expected = game_log_leagues()
    comps = set(lm.values())
    for lg in sorted(set(expected) | set(gl)):
        # A code is an OPTA_LEAGUES key (ENG -> EPL), or already the competition
        # name (intl codes like Copa_America).
        comp = lm.get(lg) or (lg if lg in comps else None)
        if comp is None:
            print(f"{lg:7} {'(no Opta mapping)':28}")
            fails.append(f"game logs league {lg}: not in OPTA_LEAGUES")
            continue
        f = fx.get(comp)
        if f is None:
            n_dormant += 1  # never played in Opta: nothing to hold it to
            continue
        if lg not in gl:
            print(f"{lg:7} {comp:28} {0:>7} {'NONE':>10} {f.isoformat():>10} {'':>6}  <-- NO GAME LOGS")
            fails.append(f"game logs {lg}: no rows in any season file, but {comp} played until {f}")
            continue
        if f < GAME_LOG_SINCE:
            n_dormant += 1  # played only before the window: having rows is enough, no lag check
            continue
        n_checked += 1
        n, g = gl[lg]
        behind = (f - g).days
        flag = "  <-- BEHIND" if behind > GAME_LOG_LAG_DAYS else ""
        print(f"{lg:7} {comp:28} {n:>7} {g.isoformat():>10} {f.isoformat():>10} {behind:>6}{flag}")
        if behind > GAME_LOG_LAG_DAYS:
            fails.append(f"game logs {lg}: {behind} days behind its fixtures")
    print(f"{n_dormant} leagues not checked for lag (no Played fixture on or after {GAME_LOG_SINCE})")
    if n_checked == 0:
        fails.append(f"game logs: no league was checked (no Played fixture on or after {GAME_LOG_SINCE})")

    if fails:
        print(f"\nFAIL ({len(fails)}):")
        for x in fails:
            print(f"  - {x}")
        sys.exit(1)
    print(f"\nOK: {len(CHECKS)} files and {n_checked} game-log leagues within their allowed lag")


if __name__ == "__main__":
    main()
