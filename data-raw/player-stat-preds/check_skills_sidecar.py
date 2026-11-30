"""Check a weekly skills sidecar file (08b PSR_SKILLS_SIDECAR, player-stat model P1).

Usage (any directory):  python check_skills_sidecar.py <skills_weekly_sidecar.parquet> [<opta_player_stats.parquet>]
  (the second file adds EPL coverage per season; fails if non-debutant gaps exceed 2%)
Get the file:  gh run download <run_id> -R peteowen1/panna -n skills-weekly-sidecar -D <dir>

Prints: size, date grid (gaps over 7 days are listed), rows and players per date,
non-NA share and median of every skill column, and the latest values for a few
known players. Exit 1 if a date is duplicated, a (date, player) key repeats, a
skill column is entirely NA, or the grid has a gap over 7 days.
"""
import os
import sys

import duckdb

f = sys.argv[1] if len(sys.argv) > 1 else "skills_weekly_sidecar.parquet"
c = duckdb.connect()
src = f"read_parquet('{f}')"
fails = []

cols = [r[0] for r in c.execute(f"DESCRIBE SELECT * FROM {src}").fetchall()]
skills = [x for x in cols if x.endswith("_p90")]
n, ndates, nplayers, d0, d1 = c.execute(
    f"SELECT count(*), count(DISTINCT snapshot_date), count(DISTINCT player_id), min(snapshot_date), max(snapshot_date) FROM {src}").fetchone()
print(f"{f}: {os.path.getsize(f) / 1e6:.1f} MB, {n:,} rows, {ndates} dates ({d0} to {d1}), {nplayers:,} players, {len(skills)} skill columns")

dates = [r[0] for r in c.execute(f"SELECT DISTINCT snapshot_date FROM {src} ORDER BY 1").fetchall()]
gaps = [(a, b) for a, b in zip(dates, dates[1:]) if (b - a).days > 7]
if gaps:
    fails.append(f"{len(gaps)} gap(s) over 7 days, first {gaps[0]}")
dup = c.execute(f"SELECT count(*) FROM (SELECT snapshot_date, player_id FROM {src} GROUP BY 1, 2 HAVING count(*) > 1)").fetchone()[0]
if dup:
    fails.append(f"{dup} repeated (snapshot_date, player_id) keys")

per = c.execute(f"SELECT snapshot_date, count(*) FROM {src} GROUP BY 1 ORDER BY 1").fetchall()
vals = sorted(x[1] for x in per)
print(f"rows per date: min {vals[0]:,}, median {vals[len(vals) // 2]:,}, max {vals[-1]:,} (last date {per[-1][0]}: {per[-1][1]:,}, keeps everyone)")

print("\nskill column: non-NA share, median per 90 (rows with weighted_90s >= 5)")
for s in skills:
    share, med = c.execute(
        f"SELECT avg(CASE WHEN {s} IS NULL OR isnan({s}) THEN 0 ELSE 1 END), median({s}) FILTER (WHERE weighted_90s >= 5) FROM {src}").fetchone()
    print(f"  {s:24} {100 * share:6.1f}%  {med:.3f}")
    if share == 0:
        fails.append(f"{s} entirely NA")

print("\nlatest snapshot, known players (per 90):")
show = ", ".join(f"round({s}, 2) AS {s.replace('_p90', '')}" for s in
                 ["shots_p90", "shots_on_target_p90", "tackles_p90", "fouls_p90", "clearances_p90", "saves_p90", "yellow_cards_p90"] if s in skills)
for r in c.execute(f"""SELECT player_name, primary_position, round(weighted_90s, 1) AS w90, {show} FROM {src}
                       WHERE snapshot_date = (SELECT max(snapshot_date) FROM {src})
                         AND player_name IN ('E. Haaland', 'V. van Dijk', 'B. Verbruggen', 'B. Saka', 'D. Rice')
                         AND weighted_90s >= 5 ORDER BY player_name""").fetchall():
    print("  ", r)

ps = sys.argv[2] if len(sys.argv) > 2 else ""
if ps:
    # Coverage of the rows the model scores: EPL player-matches with 1+ minute,
    # matched to the snapshot whose week [d, d+7) holds the match. Debutants
    # (no earlier match) can never have a row; everything else should.
    print(f"\nEPL coverage (player-matches with 1+ min; {ps}):")
    rows = c.execute(f"""
      WITH m AS (SELECT player_id, season, CAST(substr(CAST(match_date AS VARCHAR), 1, 10) AS DATE) AS md
                 FROM read_parquet('{ps}') WHERE competition = 'EPL' AND minsPlayed > 0),
           g AS (SELECT DISTINCT snapshot_date AS d FROM {src}),
           mg AS (SELECT m.*, g.d FROM m JOIN g ON g.d <= m.md AND m.md < g.d + 7),
           s AS (SELECT snapshot_date, player_id FROM {src}),
           first AS (SELECT player_id, min(CAST(substr(CAST(match_date AS VARCHAR), 1, 10) AS DATE)) AS f
                     FROM read_parquet('{ps}') WHERE minsPlayed > 0 GROUP BY 1)
      SELECT mg.season, count(*) AS n, count(s.player_id) AS covered,
             count(*) FILTER (WHERE s.player_id IS NULL AND fi.f >= mg.d) AS debut
      FROM mg LEFT JOIN s ON s.snapshot_date = mg.d AND s.player_id = mg.player_id
              LEFT JOIN first fi ON fi.player_id = mg.player_id
      GROUP BY 1 ORDER BY 1""").fetchall()
    for season, n, cov, deb in rows:
        other = n - cov - deb
        print(f"  {season}: {cov:,} of {n:,} ({100 * cov / n:.1f}%); missing {n - cov:,} = {deb:,} debutants + {other:,} other")
        if n and other / n > 0.02:
            fails.append(f"EPL {season}: {other:,} non-debutant player-matches without a skills row ({100 * other / n:.1f}%)")

if fails:
    print("\nFAIL: " + "; ".join(fails))
    sys.exit(1)
print("\nOK")
