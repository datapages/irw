#!/bin/bash
# Holdouts 3-5 on 60 of the second-holdout tables, sampled across K and N bands
# (tables_split345.txt, seed 507): same tables, items and people as the main run,
# different held-out cells. With the main run and split 2, five holdouts each.
cd "$(dirname "$0")"
for s in 3 4 5; do
  SPLIT_SEED=$s TABLES=poly_ladder_data/tables_split345.txt OUT_DIR=poly_ladder_data/fits_split$s N_CORES=4 CAP=8G NICE=10 \
    ~/.claude/tools/capped Rscript poly_ladder_compute.R >> poly_ladder_data/logs/split345.log 2>&1
  echo "split $s done $(date)" >> poly_ladder_data/logs/split345.log
done
echo "split345 done $(date)" >> poly_ladder_data/logs/split345.log
