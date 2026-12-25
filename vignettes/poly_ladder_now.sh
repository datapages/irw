#!/bin/bash
# Runs a resumable job now (no waiting): $1 = decomp | order_boot. Caps sized so
# both together with the 4-core spur pass stay below free memory less 3 GB.
cd "$(dirname "$0")"
case "$1" in
  decomp) S=poly_ladder_decomp.R; L=decomp; C=5G ;;
  order_boot) S=poly_ladder_order_boot.R; L=order_boot; C=4G ;;
esac
for i in 1 2 3; do
  N_CORES=4 CAP=$C NICE=10 ~/.claude/tools/capped Rscript $S >> poly_ladder_data/logs/$L.log 2>&1 && break
  echo "round $i ended $(date)" >> poly_ladder_data/logs/$L.log
done
echo "$L done $(date)" >> poly_ladder_data/logs/$L.log
