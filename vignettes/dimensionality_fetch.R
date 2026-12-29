# dimensionality_fetch.R
#
# Step 2. Fetch every selected table in candidate_tables.csv at the frozen IRW version
# and save its respondent-by-item matrix. Kept apart from the model fitting so
# that a rerun needs no network and other vignettes can use the same matrices.
# The matrices are respondents' answers: they stay out of the repository.
#
# A network failure is retried and then left undone for the next run. It is
# never saved as if it were a fact about the table.
#
# Usage: Rscript vignettes/dimensionality_fetch.R [file listing tables]
#   IRW_RESP_CACHE  folder for the matrices
#   DIM_WORKERS     tables fetched at once (default 4)

source("vignettes/dimensionality_helpers.R")

cache <- path.expand(Sys.getenv("IRW_RESP_CACHE", "vignettes/dimensionality_data/responses"))
dir.create(cache, recursive = TRUE, showWarnings = FALSE)
workers <- as.integer(Sys.getenv("DIM_WORKERS", "4"))

cand <- read.csv("vignettes/dimensionality_data/candidate_tables.csv")
args <- commandArgs(trailingOnly = TRUE)
cand <- if (length(args)) cand[cand$table %in% readLines(args[1]), ] else cand[cand$selected | cand$table %in% EXAMPLES, ]
fetch_tables(cand, cache, cand$irw_version[1], workers)
