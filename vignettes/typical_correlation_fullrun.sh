#!/bin/sh
# Full core pass for typical_correlation.qmd: every eligible core table,
# resumable (per-table results in typical_correlation_data/timed/core/).
#
#   REDIVIS_API_TOKEN=... [IRW_LIB=<lib with the development irw>] sh vignettes/typical_correlation_fullrun.sh
#
# Each R process computes at most 150 tables, then exits with status 3 and is
# restarted, so memory R accumulates across tables is released. Any other
# non-zero exit counts as a failure; six failures in a row stop the run. A
# table that kills the process is recorded as failed (the .inprogress marker
# in typical_correlation_timed.R). For a capped run on Linux, wrap it in
# systemd-run --user -p MemoryMax=3G -p CPUQuota=100% -p Nice=19.
cd "$(dirname "$0")/.." || exit 1
O=vignettes/typical_correlation_data/timed
mkdir -p $O
export OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 MKL_NUM_THREADS=1
fails=0
while [ $fails -lt 6 ]; do
  echo "=== start $(date -Is)" >> $O/full.log
  Rscript --no-init-file vignettes/typical_correlation_timed.R 100000 $O 150 >> $O/full.log 2>&1
  st=$?
  [ $st -eq 0 ] && exit 0
  if [ $st -eq 3 ]; then fails=0; continue; fi
  fails=$((fails+1)); sleep 30
done
exit 1
