#!/bin/bash
# Waits for the decomposition run, then the category-ordering bootstrap.
cd "$(dirname "$0")"
until grep -q "decomp done" poly_ladder_data/logs/decomp.log 2>/dev/null; do sleep 120; done
AV=$(free -g | awk 'NR==2{print $7}'); CAP=$(( AV > 11 ? AV - 3 : 8 ))
N_CORES=4 CAP=${CAP}G NICE=10 ~/.claude/tools/capped Rscript poly_ladder_order_boot.R >> poly_ladder_data/logs/order_boot.log 2>&1
echo "order_boot done $(date)" >> poly_ladder_data/logs/order_boot.log
