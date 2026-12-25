#!/bin/bash
# Keep the linear-factor pass caught up with the main run; one final pass at the end.
cd "$(dirname "$0")"
LOG=poly_ladder_data/logs/linfa.log
while pgrep -f "[p]oly_ladder_run_local.sh" > /dev/null; do
  CAP=4G NICE=15 ~/.claude/tools/capped Rscript poly_ladder_linfa.R >> $LOG 2>&1
  rsync -a poly_ladder_data/fits_linfa ~/Dropbox/projects/irw/oneoff/poly-ladder/ 2>/dev/null
  sleep 1800
done
CAP=4G NICE=15 ~/.claude/tools/capped Rscript poly_ladder_linfa.R >> $LOG 2>&1
rsync -a poly_ladder_data/fits_linfa ~/Dropbox/projects/irw/oneoff/poly-ladder/ 2>/dev/null
echo "linfa loop done $(date)" >> $LOG
