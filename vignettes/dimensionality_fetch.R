# dimensionality_fetch.R
#
# Step 2. Fetch every table in candidate_tables.csv at the frozen IRW version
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

library(irw); library(furrr)
source("vignettes/dimensionality_helpers.R")

cache <- path.expand(Sys.getenv("IRW_RESP_CACHE", "vignettes/dimensionality_data/responses"))
dir.create(cache, recursive = TRUE, showWarnings = FALSE)
workers <- as.integer(Sys.getenv("DIM_WORKERS", "4"))
BIG <- 2e6   # responses; tables above this are fetched one at a time

cand <- read.csv("vignettes/dimensionality_data/candidate_tables.csv")
args <- commandArgs(trailingOnly = TRUE)
if (length(args)) cand <- cand[cand$table %in% readLines(args[1]), ]
version <- cand$irw_version[1]
todo <- cand[!file.exists(file.path(cache, paste0(cand$table, ".rds"))), ]
message(nrow(todo), " of ", nrow(cand), " tables to fetch")

fetch_one <- function(name, has_wave, cache, version) {
  # future empties a worker's workspace between tables, but not its options.
  if (!exists("build_matrix")) source("vignettes/dimensionality_helpers.R", local = globalenv())
  library(irw)
  if (is.null(getOption("dim.pinned"))) {
    suppressMessages(irw_use_version(version, quiet = TRUE)); options(dim.pinned = TRUE)
  }
  t0 <- Sys.time(); msg <- ""
  cols <- c("id", "item", "resp", if (has_wave) "wave")
  on.exit(setTimeLimit())
  for (attempt in 1:4) {
    setTimeLimit(elapsed = 600)   # a stalled connection counts as a failed attempt
    df <- tryCatch(suppressWarnings(suppressMessages(irw_fetch(name, columns = cols))),
                   error = function(e) { msg <<- conditionMessage(e); NULL })
    setTimeLimit()
    if (!is.null(df) && nrow(df) > 0) break
    Sys.sleep(5 * attempt)
  }
  if (is.null(df) || !nrow(df)) return(data.frame(table = name, ok = FALSE, sec = NA, note = msg))
  t1 <- Sys.time()
  res <- tryCatch(build_matrix(df, name), error = function(e) skip("reshape_failed", conditionMessage(e)))
  f <- file.path(cache, paste0(name, ".rds"))
  saveRDS(res, paste0(f, ".part")); file.rename(paste0(f, ".part"), f)
  data.frame(table = name, ok = TRUE, sec = as.numeric(difftime(t1, t0, units = "secs")),
             note = if (is_skip(res)) res$reason else "")
}

run <- function(d) future_pmap(list(d$table, d$has_wave), fetch_one, cache = cache, version = version,
                               .options = furrr_options(seed = NULL, scheduling = Inf, globals = FALSE)) |> rbindlist()
plan(multisession, workers = workers)
log <- if (any(todo$n_responses <= BIG)) run(todo[todo$n_responses <= BIG, ])
plan(sequential)
big <- todo[todo$n_responses > BIG, ]; big <- big[order(big$n_responses), ]
for (i in seq_len(nrow(big))) { log <- rbind(log, fetch_one(big$table[i], big$has_wave[i], cache, version)); gc() }
if (!is.null(log)) {
  fwrite(log, file.path(cache, "_fetch_log.csv"), append = file.exists(file.path(cache, "_fetch_log.csv")))
  message(sum(log$ok), " fetched, ", sum(!log$ok), " failed (rerun to retry them)")
}
