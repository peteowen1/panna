#!/usr/bin/env bash
# Download a game-logs-rebuild.yml run's part artifacts plus the published blog-latest
# copies of the same seasons, join the parts, and run the coverage and column checks.
# Everything lands under <dest>; nothing is uploaded anywhere.
#
# Usage (from panna/):  bash data-raw/epv/fetch_rebuild_parts.sh <run_id> <dest> [season ...]
#   season  default: every season the run built
# Then, if the checks read right:
#   GL_PACK_DIR=<dest>/pack GL_SEASONS="<seasons>" Rscript data-raw/epv/pack_publish_game_logs.R   (dry run)
#   add PACK_PUBLISH=1 to publish.
set -euo pipefail
# arrow segfaults when R starts under Git Bash (global CLAUDE.md), so R runs through PowerShell.
R() { powershell.exe -NoProfile -Command "Rscript $*; exit \$LASTEXITCODE"; }
run_id=${1:?usage: fetch_rebuild_parts.sh <run_id> <dest> [season ...]}
dest=${2:?usage: fetch_rebuild_parts.sh <run_id> <dest> [season ...]}
shift 2
mkdir -p "$dest/parts" "$dest/pack" "$dest/published"

concl=$(gh run view "$run_id" -R peteowen1/panna --json conclusion -q .conclusion)
[ "$concl" = "success" ] || { echo "run $run_id conclusion is '$concl', not success: stop"; exit 1; }

if [ $# -gt 0 ]; then seasons="$*"; else
  seasons=$(gh api "repos/peteowen1/panna/actions/runs/$run_id/artifacts?per_page=100" --paginate \
    -q '.artifacts[].name | select(startswith("game-logs-")) | capture("game-logs-(?<s>[0-9]{4}-[0-9]{4})").s' | sort -u | tr '\n' ' ')
fi
[ -n "${seasons// /}" ] || { echo "no seasons resolved for run $run_id: stop"; exit 1; }
for s in $seasons; do [[ "$s" =~ ^[0-9]{4}-[0-9]{4}$ ]] || { echo "bad season label '$s': stop"; exit 1; }; done
echo "seasons: $seasons"
for s in $seasons; do
  # gh refuses to overwrite, so a re-run into the same <dest> starts each season clean.
  rm -rf "$dest/parts/$s"
  gh run download "$run_id" -R peteowen1/panna -p "game-logs-$s-*" -D "$dest/parts/$s"
  # Fail loudly here: a hidden 503 once read as "not published" (gh release download 2>/dev/null).
  gh release download blog-latest -R peteowen1/pannadata -p "game_logs_$s.parquet" -D "$dest/published" --clobber
done

R data-raw/epv/join_rebuild_parts.R "$dest/parts" "$dest/pack"

xm="$dest/published/opta_xmetrics_bymatch.parquet"
gh release download opta-latest -R peteowen1/pannadata -p opta_xmetrics_bymatch.parquet -D "$dest/published" --clobber
cov_fail=""
for s in $seasons; do
  for f in "$dest/pack/game_logs_$s.parquet" "$dest/published/game_logs_$s.parquet"; do
    [ -s "$f" ] || { echo "missing $f: stop"; exit 1; }
  done
  echo "== coverage $s"
  R data-raw/match-predictions-opta/check_game_logs_coverage.R \
    --new "$dest/pack/game_logs_$s.parquet" --old "$dest/published/game_logs_$s.parquet" --xmetrics "$xm" \
    || cov_fail="$cov_fail $s"
done

R data-raw/epv/compare_rebuilt_game_logs.R "$dest/pack" "$dest/published" $seasons
[ -z "$cov_fail" ] || { echo "COVERAGE FAILED:$cov_fail"; exit 1; }
echo "all seasons joined, coverage OK; read the column table above before packing"
