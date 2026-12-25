#!/bin/bash
# Wait for the main run, then retry tables that failed for transient reasons
# (network blip, or collateral of a whole-cgroup OOM kill) with 2 workers.
cd "$(dirname "$0")"
while pgrep -f "[p]oly_ladder_run_local.sh poly_ladder_data/tables_run.txt" > /dev/null; do sleep 120; done
Rscript -e 'for (f in list.files("poly_ladder_data/fits","err.rds$",full.names=TRUE)) { e<-readRDS(f); m<-paste(if (is.list(e)) (e$error %||% e$msg) else as.character(e), collapse=" "); if (grepl("HTTP request|killed twice", m)) cat(sub("\\.err\\.rds$","",basename(f)), "\n", sep="") }' > poly_ladder_data/tables_retry.txt
for t in $(cat poly_ladder_data/tables_retry.txt); do rm -f poly_ladder_data/fits/$t.err.rds poly_ladder_data/fits/$t.started; done
echo "retry $(wc -l < poly_ladder_data/tables_retry.txt) tables $(date)" >> poly_ladder_data/logs/retry.log
CAP=18G N_CORES=2 bash poly_ladder_run_local.sh poly_ladder_data/tables_retry.txt 3
echo "retry done $(date)" >> poly_ladder_data/logs/retry.log
