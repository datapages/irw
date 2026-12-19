#!/bin/bash
# Second random holdout on 150 tables: same tables, items and people as the
# main run, different held-out cells. Runs after the finishing chain.
cd "$(dirname "$0")"
until grep -q "finish done" poly_ladder_data/logs/finish.log 2>/dev/null; do sleep 120; done
SPLIT_SEED=2 TABLES=poly_ladder_data/tables_split2.txt OUT_DIR=poly_ladder_data/fits_split2 N_CORES=6 CAP=16G NICE=15 \
  ~/.claude/tools/capped Rscript poly_ladder_compute.R > poly_ladder_data/logs/split2.log 2>&1
echo "split2 done $(date)" >> poly_ladder_data/logs/split2.log
