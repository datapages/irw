# dimensionality_compute.R
#
# Every unidimensional IRT model used elsewhere on this site (1PL/2PL,
# IMV comparisons) assumes a single latent trait explains the item
# correlations. How often does that assumption actually hold up across
# real IRW instruments, and does it vary by construct type? For each
# eligible table, this fits a tetrachoric/polychoric correlation matrix
# to the item responses and runs two classic exploratory diagnostics:
# the ratio of the 1st to 2nd eigenvalue, and parallel analysis
# (Horn, 1965) for a suggested number of factors, with shuffled copies of the
# table as the comparison (see parallel_analysis() in dimensionality_helpers.R).
#
# Step 3, after dimensionality_candidates.R (which tables) and
# dimensionality_fetch.R (their response matrices).
#
# Output: dimensionality_data/dimensionality_results.rds
#         dimensionality_data/skipped_tables.csv   (why a table has no result)
#         dimensionality_data/references.bib
#
# Usage:
#   Rscript vignettes/dimensionality_compute.R [file listing tables]
#   IRW_RESP_CACHE, DIM_FITS (per-table results), DIM_WORKERS (default 4)

library(dplyr)
library(purrr)
library(furrr)
library(tibble)
source("vignettes/dimensionality_helpers.R")

out_dir  <- "vignettes/dimensionality_data"
cache    <- path.expand(Sys.getenv("IRW_RESP_CACHE", file.path(out_dir, "responses")))
fits_dir <- path.expand(Sys.getenv("DIM_FITS", file.path(out_dir, "fits")))
workers  <- as.integer(Sys.getenv("DIM_WORKERS", "4"))
dir.create(fits_dir, recursive = TRUE, showWarnings = FALSE)
bib_file <- file.path(out_dir, "references.bib")

cand <- read.csv(file.path(out_dir, "candidate_tables.csv"))
args <- commandArgs(trailingOnly = TRUE)
only <- length(args) > 0
n_eligible <- nrow(cand); n_eligible_studies <- length(unique(cand$study))
cand <- if (only) cand[cand$table %in% readLines(args[1]), ] else cand[cand$selected | cand$table %in% EXAMPLES, ]

# ==============================================================================
# 1. Fit, writing each result to disk as it completes. Rerunning picks up only
#    what is missing.
# ==============================================================================

fit_to_disk <- function(name, cache, fits_dir) {
  if (!exists("diagnose")) source("vignettes/dimensionality_helpers.R", local = globalenv())
  f <- file.path(fits_dir, paste0(name, ".rds"))
  t0 <- Sys.time()
  x <- readRDS(file.path(cache, paste0(name, ".rds")))
  r <- if (is_skip(x)) x else tryCatch(diagnose(x$resp, name),
                                       error = function(e) skip("unexpected_error", conditionMessage(e)))
  if (!is_skip(r)) {
    r$facts <- c(r$facts, x[c("n_full", "wave_used", "n_waves", "prop_conflict")])
    r$cormat <- NULL
  }
  saveRDS(r, paste0(f, ".part")); file.rename(paste0(f, ".part"), f)
  data.frame(table = name, sec = as.numeric(difftime(Sys.time(), t0, units = "secs")))
}

fetched <- file.exists(file.path(cache, paste0(cand$table, ".rds")))
if (any(!fetched)) message(sum(!fetched), " tables not fetched yet; run dimensionality_fetch.R")
todo <- cand$table[fetched & !file.exists(file.path(fits_dir, paste0(cand$table, ".rds")))]
message(length(todo), " tables to fit")
if (length(todo)) {
  plan(multisession, workers = workers)
  times <- future_map(todo, fit_to_disk, cache = cache, fits_dir = fits_dir,
    .options = furrr_options(seed = NULL, scheduling = Inf, globals = FALSE)) |> bind_rows()
  plan(sequential)
  fwrite(times, file.path(fits_dir, "_times.csv"), append = file.exists(file.path(fits_dir, "_times.csv")))
}
if (only) quit(save = "no")   # a sample run stops short of the combined results

# ==============================================================================
# 2. Combine
# ==============================================================================

read_fit <- function(tbl) {
  f <- file.path(fits_dir, paste0(tbl, ".rds"))
  if (file.exists(f)) readRDS(f) else skip("not_fetched")
}
examples <- map(set_names(EXAMPLES), read_fit)
cand <- cand[cand$selected, ]
res  <- map(set_names(cand$table), read_fit)
bad <- map_lgl(res, is_skip)

skipped <- tibble(table = cand$table[bad], reason = map_chr(res[bad], "reason"),
                  detail = map_chr(res[bad], "detail"))
write.csv(skipped, file.path(out_dir, "skipped_tables.csv"), row.names = FALSE)

all_summary <- bind_cols(cand[!bad, c("table", "study", "construct_type", "item_format")],
                         map(res[!bad], "facts") |> bind_rows()) |>
  as_tibble() |>
  mutate(unidimensional_pa = nfact_suggested == 1)

message("\nDone. ", nrow(all_summary), " tables with results out of ", nrow(cand), " candidates.")
print(table(skipped$reason))

saveRDS(
  list(
    summary          = all_summary,
    eigenvalues      = map(res[!bad], "eigenvalues"),
    candidate_tables = cand$table,
    examples         = examples,
    skipped          = skipped,
    n_all_candidates = nrow(cand),        # tables drawn
    n_eligible       = n_eligible,        # tables they were drawn from
    n_eligible_studies = n_eligible_studies,
    irw_version      = cand$irw_version[1],
    ratio_cutoff     = RATIO_CUTOFF,
    date_run         = Sys.Date(),
    session          = sessionInfo()
  ),
  file = file.path(out_dir, "dimensionality_results.rds")
)

# ==============================================================================
# 3. Generate citations
#    irw::irw_save_bibtex() takes the full vector of table names in one call and
#    overwrites bib_file each run, so the two hand-written methods citations
#    below (Horn's parallel analysis, Garrido et al.'s ordinal-PA study) are
#    appended afterward rather than written into bib_file directly.
# ==============================================================================

tryCatch(
  irw::irw_save_bibtex(union(all_summary$table, EXAMPLES), output_file = bib_file),
  error = function(e) message("  bibtex generation failed: ", conditionMessage(e))
)

manual_entries <- c(
  "@article{horn1965rationale,
  title   = {A rationale and test for the number of factors in factor analysis},
  author  = {Horn, John L.},
  journal = {Psychometrika},
  volume  = {30},
  number  = {2},
  pages   = {179--185},
  year    = {1965},
  doi     = {10.1007/BF02289447}
}",
  "@book{embretson2000item,
  title     = {Item Response Theory for Psychologists},
  author    = {Embretson, Susan E. and Reise, Steven P.},
  year      = {2000},
  publisher = {Lawrence Erlbaum Associates},
  address   = {Mahwah, NJ},
  isbn      = {0-8058-2818-4}
}",
  "@article{garrido2013new,
  title   = {A new look at {H}orn's parallel analysis with ordinal variables},
  author  = {Garrido, Luis Eduardo and Abad, Francisco Jos\\'{e} and Ponsoda, Vicente},
  journal = {Psychological Methods},
  volume  = {18},
  number  = {4},
  pages   = {454--474},
  year    = {2013},
  doi     = {10.1037/a0030005}
}"
)

entry_key <- function(entry) sub("^@\\w+\\{([^,]+),.*$", "\\1", trimws(entry))
existing_keys <- if (file.exists(bib_file)) {
  bib_lines <- readLines(bib_file)
  key_lines <- grep("^@\\w+\\{", bib_lines, value = TRUE)
  vapply(key_lines, entry_key, character(1), USE.NAMES = FALSE)
} else character(0)
new_entries <- manual_entries[!vapply(manual_entries, entry_key, character(1)) %in% existing_keys]
if (length(new_entries) > 0) {
  cat(paste0(new_entries, "\n"), file = bib_file, append = TRUE, sep = "\n")
  message(length(new_entries), " manual citation(s) appended to ", bib_file)
}
