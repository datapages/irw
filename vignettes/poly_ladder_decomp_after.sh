#!/bin/bash
# Waits for the spur pass and the 20-replication sims to finish, then runs the
# Equation-16 decomposition on 200 random tables (4 cores, memory cap set from
# free memory at start, restarted after an outside kill).
cd "$(dirname "$0")"
until grep -q "sims done" poly_ladder_data/logs/spurs.log 2>/dev/null; do sleep 120; done
AV=$(free -g | awk 'NR==2{print $7}'); CAP=$(( AV > 11 ? AV - 3 : 8 ))
for i in 1 2 3; do
  N_CORES=4 CAP=${CAP}G NICE=10 ~/.claude/tools/capped Rscript poly_ladder_decomp.R >> poly_ladder_data/logs/decomp.log 2>&1 && break
  echo "round $i ended $(date)" >> poly_ladder_data/logs/decomp.log
done
echo "decomp done $(date)" >> poly_ladder_data/logs/decomp.log
