#!/usr/bin/env bash
# HRU re-weighting feasibility test on the accelerator (decision 2 of the SWAT+ redesign, findings doc).
#
# 1 copies the template SWAT+ setup (TxtInOut + Rev_61_0_1_64rel.exe) from the project drive to local disk
# 2 builds the reference run folder (make_runs.py: weather read from the template copy, 1985-SIM_END_YEAR, nyskip 0)
#   and the re-weighted test folder from it (reweight.py: units A, B, C; changes.json)
# 3 runs both under wine64 at the same time, timed
# 4 copies logs, the average-annual HRU / landscape-unit / routing-unit / basin outputs and a checksum manifest
#   to a new folder on the project drive, then compares the runs (compare.py)
# The project drive is write-once, so the output folder carries the job ID.
set -euo pipefail

: "${WORK_DIR:?WORK_DIR not set}"
: "${SIM_END_YEAR:?SIM_END_YEAR not set}"
SRC="$WORK_DIR/00_inputs/swatplus_assets/default_hru_shp"
EXE_NAME="Rev_61_0_1_64rel.exe"
HERE="$(cd "$(dirname "$0")" && pwd)"

if [[ "${HOSTNAME:-}" =~ ^([0-9]+)--[0-9]+-[a-z0-9]+$ ]]; then
  JOB_ID="${BASH_REMATCH[1]}"
else
  echo "ERROR: hostname '${HOSTNAME:-}' is not a WKUBE pod name; no job ID for the output folder" >&2; exit 1
fi
OUT="$WORK_DIR/03_outputs/swatplus_feasibility/job$JOB_ID"
[ -e "$OUT" ] && { echo "ERROR: $OUT exists" >&2; exit 1; }
LOCAL=/tmp/swat_feasibility
rm -rf "$LOCAL"; mkdir -p "$LOCAL" "$OUT"
log() { echo "$(date -u +%FT%TZ) $*" | tee -a "$OUT/job.log"; }

log "job $JOB_ID; source $SRC; simulated 1985-$SIM_END_YEAR; build $(cat /app/.build_id 2>/dev/null || echo unknown)"
[ -f "$SRC/$EXE_NAME" ] && [ -d "$SRC/TxtInOut" ] || { log "ERROR: setup not found under $SRC"; exit 1; }

# Input files only: the template TxtInOut also holds 122 output files of an earlier SWAT+ run (*.txt, *.csv,
# checker.out; file.cio references none of them). Job 28746 lost 1.5 h on a plain cp -a and then failed on five of
# those files (Input/output error on /mnt/wdrv), so every file is copied on its own, retried and size-checked.
copy_file() {  # $1 source, $2 target; 3 attempts of at most 5 minutes, size must match
  local a
  for a in 1 2 3; do
    if timeout 300 cp "$1" "$2" 2>>"$OUT/copy_errors.log" && [ "$(stat -c%s "$1")" = "$(stat -c%s "$2")" ]; then return 0; fi
    echo "$(date -u +%FT%TZ) attempt $a failed: $1" >> "$OUT/copy_errors.log"; sleep 10
  done
  return 1
}
mkdir -p "$LOCAL/TxtInOut_ref"
( cd "$SRC/TxtInOut" && find . -maxdepth 1 -type f ! -name '*.txt' ! -name '*.csv' ! -name '*.out' -printf '%f\n' | sort ) > "$LOCAL/inputs.lst"
n_src=$(wc -l < "$LOCAL/inputs.lst"); n_old=$(cd "$SRC/TxtInOut" && find . -maxdepth 1 -type f \( -name '*.txt' -o -name '*.csv' -o -name '*.out' \) | wc -l)
log "copying $n_src input files to local disk (leaving out $n_old old output files)"
failed=(); i=0
while read -r f; do
  copy_file "$SRC/TxtInOut/$f" "$LOCAL/TxtInOut_ref/$f" || failed+=("$f")
  i=$((i + 1)); [ $((i % 1000)) = 0 ] && log "copied $i of $n_src files"
done < "$LOCAL/inputs.lst"
copy_file "$SRC/$EXE_NAME" "$LOCAL/$EXE_NAME" || failed+=("$EXE_NAME")
[ ${#failed[@]} = 0 ] || { log "ERROR: ${#failed[@]} files not copied: ${failed[*]}"; exit 1; }
log "copied $n_src files and the exe ($(du -sh "$LOCAL/TxtInOut_ref" | cut -f1))"

# provenance: sha256 of the exe and every non-weather file, size of every weather file
( cd "$LOCAL" && sha256sum "$EXE_NAME" && find TxtInOut_ref -type f ! -regex '.*\.\(pcp\|tmp\|slr\|hmd\|wnd\)$' -print0 | sort -z | xargs -0 sha256sum ) > "$OUT/manifest_sha256.txt"
( cd "$LOCAL" && find TxtInOut_ref -type f -regex '.*\.\(pcp\|tmp\|slr\|hmd\|wnd\)$' -printf '%s %p\n' | sort -k2 ) > "$OUT/manifest_weather_sizes.txt"
cp "$HERE"/*.py "$HERE"/run.sh "$OUT/"

python3 -I "$HERE/make_runs.py" "$LOCAL/TxtInOut_ref" "$LOCAL/run_ref" "$LOCAL/$EXE_NAME" "$SIM_END_YEAR" | tee -a "$OUT/job.log"
python3 -I "$HERE/reweight.py" "$LOCAL/run_ref" "$LOCAL/run_test" "$OUT/changes.json" | tee -a "$OUT/job.log"

export WINEDEBUG=-all WINEDLLOVERRIDES="mscoree,mshtml=" WINEPREFIX=/tmp/wineprefix_swatplus
mkdir -p "$WINEPREFIX"
log "wine: $(wine64 --version)"
# set up the prefix once, so the two runs do not both initialise it
wine64 wineboot --init > "$OUT/wineboot.log" 2>&1 || { log "ERROR: wineboot failed"; cat "$OUT/wineboot.log"; exit 1; }
wineserver -w
run_swat() {  # $1 = run folder name
  local d="$LOCAL/$1" t0 t1 rc
  t0=$(date +%s)
  set +e; ( cd "$d" && wine64 "./$EXE_NAME" > swat_stdout.log 2>&1 ); rc=$?; set -e
  t1=$(date +%s)
  echo "$1 exit=$rc seconds=$((t1 - t0))" > "$d/run_status.txt"
}
log "starting both runs"
run_swat run_ref & p1=$!
run_swat run_test & p2=$!
# progress every 30 minutes: last simulated-day line of each run
( while kill -0 $p1 2>/dev/null || kill -0 $p2 2>/dev/null; do
    sleep 1800
    for r in run_ref run_test; do
      echo "$(date -u +%FT%TZ) $r: $(tr '\r' '\n' < "$LOCAL/$r/swat_stdout.log" 2>/dev/null | grep -a 'Simulation' | tail -1)"
    done
  done ) >> "$OUT/progress.log" &
prog=$!
wait $p1 $p2 || true
kill $prog 2>/dev/null || true

status=0
for r in run_ref run_test; do
  d="$LOCAL/$r"; mkdir -p "$OUT/$r"
  cat "$d/run_status.txt" | tee -a "$OUT/job.log"
  grep -q "exit=0" "$d/run_status.txt" || status=1
  tr '\r' '\n' < "$d/swat_stdout.log" | grep -a -v -E '^\s*Original Simulation' > "$OUT/$r/swat_stdout_trimmed.log" || true
  for f in "$d"/__warnings.txt "$d"/simulation.out "$d"/files_out.out "$d"/hru_*_aa.csv "$d"/lsunit_*_aa.csv "$d"/ru_aa.csv "$d"/basin_*_aa.csv "$d"/run_status.txt; do
    [ -s "$f" ] && cp "$f" "$OUT/$r/"
  done
  for f in time.sim print.prt file.cio hru.con hru-data.hru rout_unit.ele rout_unit.def ls_unit.ele ls_unit.def object.cnt; do
    cp "$d/$f" "$OUT/$r/input_$f"
  done
done
[ "$status" = 0 ] || { log "ERROR: a SWAT+ run failed; see run_*/swat_stdout_trimmed.log"; exit 1; }

log "comparing"
python3 -I "$HERE/compare.py" "$LOCAL/run_ref" "$LOCAL/run_test" "$OUT/changes.json" "$OUT" | tee -a "$OUT/job.log"
log "done; outputs in $OUT"
