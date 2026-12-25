#!/bin/bash
# Full spur pass, restarted after an outside kill (tables in flight are skipped
# on the next round via their .started markers), then the 20-replication
# simulations. Memory cap set from free memory at launch (8G).
cd "$(dirname "$0")"; L=poly_ladder_data/logs/spurs.log
for i in 1 2 3 4 5; do
  N_CORES=4 CAP=8G NICE=10 ~/.claude/tools/capped Rscript poly_ladder_spurs.R >> $L 2>&1 && break
  echo "round $i ended $(date)" >> $L
done
echo "spurs done $(date)" >> $L
REPS=20 N_CORES=4 CAP=8G NICE=10 ~/.claude/tools/capped Rscript poly_ladder_sim.R > poly_ladder_data/logs/sim20.log 2>&1
REPS=20 N_CORES=4 CAP=8G NICE=10 ~/.claude/tools/capped Rscript poly_ladder_tree_sim.R > poly_ladder_data/logs/sim20_tree.log 2>&1
echo "sims done $(date)" >> $L
