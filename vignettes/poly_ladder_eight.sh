#!/bin/bash
# The 8 tables marked "killed twice": they were in flight when whole-job OOM
# kills hit, not necessarily big. One at a time, alone, with most of the RAM.
cd "$(dirname "$0")"; L=poly_ladder_data/logs/eight.log
until grep -q "split2 done" poly_ladder_data/logs/split2.log; do sleep 30; done
while read t; do
  rm -f poly_ladder_data/fits/$t.err.rds poly_ladder_data/fits/$t.started
  echo "$t" > poly_ladder_data/tables_one.txt
  echo "== $t $(date)" >> $L
  TABLES=poly_ladder_data/tables_one.txt N_CORES=1 CAP=26G ~/.claude/tools/capped Rscript poly_ladder_compute.R >> $L 2>&1
  echo "exit $? $(date)" >> $L
done < poly_ladder_data/tables_eight.txt
echo "eight done $(date)" >> $L
