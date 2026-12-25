#!/bin/bash
# Phase 1 (now): finish the ordering pass alongside the side pass, kept small.
# Phase 2 (after the side passes): retry tables that ran out of memory, one at a time.
cd "$(dirname "$0")"; L=poly_ladder_data/logs/finish.log
while pgrep -f "poly_ladder_order_loop.sh|file=poly_ladder_order.R" > /dev/null; do sleep 60; done
N_CORES=2 CAP=8G NICE=15 ~/.claude/tools/capped Rscript poly_ladder_order.R >> poly_ladder_data/logs/order.log 2>&1; echo "order phase done (exit $?) $(date)" >> $L
until grep -q "side passes done" poly_ladder_data/logs/extra.log; do sleep 60; done
ORDER_RETRY=1 N_CORES=1 CAP=14G NICE=15 ~/.claude/tools/capped Rscript poly_ladder_order.R >> poly_ladder_data/logs/order.log 2>&1; echo "order retry exit $? $(date)" >> $L
LINFA_RETRY=1 CAP=14G NICE=15 ~/.claude/tools/capped Rscript poly_ladder_linfa.R >> poly_ladder_data/logs/linfa_retry.log 2>&1; echo "linfa retry exit $? $(date)" >> $L
echo "finish done $(date)" >> $L
