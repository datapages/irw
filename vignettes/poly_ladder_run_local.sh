#!/bin/bash
# Unattended local run of poly_ladder_compute.R over a table list, under a
# memory cap (~/.claude/tools/capped). Restarts after an outside kill (finished
# tables are skipped; a table killed twice is recorded as failed), and mirrors
# raw data and results to Dropbox after every pass.
#   bash poly_ladder_run_local.sh <tables file> [max passes]
set -u
cd "$(dirname "$0")"
TABLES=$1; PASSES=${2:-6}
OUT=poly_ladder_data/fits; RAW=poly_ladder_data/raw; LOG=poly_ladder_data/logs/run_$(basename "$TABLES" .txt).log
BACKUP=$HOME/Dropbox/projects/irw/oneoff/poly-ladder
mkdir -p "$OUT" "$RAW" poly_ladder_data/logs "$BACKUP"
for pass in $(seq 1 "$PASSES"); do
  echo "=== pass $pass $(date)" >> "$LOG"
  CAP=${CAP:-10G} NICE=10 TABLES=$TABLES OUT_DIR=$OUT CACHE_DIR=$RAW N_CORES=${N_CORES:-3} CHECK_K4=1 \
    FITSTATS=1 FITSTATS_MAX_J=30 FITSTATS_TABLES=poly_ladder_data/tables_fitstats.txt SHAPE_DERIV=central \
    ~/.claude/tools/capped Rscript poly_ladder_compute.R >> "$LOG" 2>&1
  code=$?
  echo "=== pass $pass exit $code $(date)" >> "$LOG"
  rsync -a "$OUT" "$RAW" poly_ladder_data/logs "$BACKUP/" 2>/dev/null
  rsync -a poly_ladder_*.R poly_ladder.qmd poly_ladder_run_local.sh "$BACKUP/code/" 2>/dev/null
  left=$(comm -23 <(sort "$TABLES") <(ls "$OUT" | sed -n 's/\.rds$//p' | sed 's/\.err$//' | sort -u) | wc -l)
  echo "=== $left tables left" >> "$LOG"
  [ "$code" -eq 0 ] && [ "$left" -eq 0 ] && break
  [ "$code" -eq 0 ] && break   # clean exit with tables left = R-level errors, recorded as .err
done
echo "=== done $(date)" >> "$LOG"
