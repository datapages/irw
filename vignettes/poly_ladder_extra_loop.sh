#!/bin/bash
# Keep the side passes (linear factor model; sequential + tree) caught up with
# the main run, then one final round when it ends.
cd "$(dirname "$0")"
round() {
  CAP=4G NICE=15 ~/.claude/tools/capped Rscript poly_ladder_linfa.R >> poly_ladder_data/logs/linfa.log 2>&1
  NC=3; pgrep -f "[p]oly_ladder_run_local.sh" > /dev/null || NC=8
  N_CORES=$NC CAP=10G NICE=15 ~/.claude/tools/capped Rscript poly_ladder_extra.R >> poly_ladder_data/logs/extra.log 2>&1
  rsync -a poly_ladder_data/fits_linfa poly_ladder_data/fits_extra ~/Dropbox/projects/irw/oneoff/poly-ladder/ 2>/dev/null
  rsync -a poly_ladder_*.R poly_ladder_*.sh poly_ladder_*.py poly_ladder.qmd ~/Dropbox/projects/irw/oneoff/poly-ladder/code/ 2>/dev/null
}
while pgrep -f "[p]oly_ladder_run_local.sh" > /dev/null; do round; sleep 900; done
round; echo "side passes done $(date)" >> poly_ladder_data/logs/extra.log
