# poly_ladder_prefetch.R
#
# Fetches tables into the raw-data cache that poly_ladder_compute.R reads
# first. Sherlock cannot run irw_fetch(): redivis needs arrow, and arrow's
# prebuilt library needs a newer glibc than Sherlock has. So fetch here and
# rsync poly_ladder_data/raw/ to $SCRATCH/poly_ladder/raw/.
#
# Usage: Rscript poly_ladder_prefetch.R poly_ladder_data/tables_pilot.txt
source("poly_ladder_helpers.R")
tabs <- readLines(commandArgs(trailingOnly = TRUE)[1])
for (t in tabs) {
  r <- tryCatch({ d <- fetch_cached(t, "poly_ladder_data/raw"); nrow(d) }, error = function(e) conditionMessage(e))
  message(t, ": ", r)
}
