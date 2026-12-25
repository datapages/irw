#!/bin/bash
# Re-run the ordering pass after an out-of-memory kill (tables that were in
# flight are skipped on the next pass via their .started markers).
cd "$(dirname "$0")"
while pgrep -f "file=poly_ladder_order.R" > /dev/null; do sleep 60; done
for i in 1 2 3 4; do
  N_CORES=2 CAP=8G NICE=15 ~/.claude/tools/capped Rscript poly_ladder_order.R >> poly_ladder_data/logs/order.log 2>&1 && break
done
echo "order pass done $(date)" >> poly_ladder_data/logs/order.log
