# dimensionality_merge_compute.R
#
# Companion to dimensionality_compute.R. That script asks how often a single
# IRW table looks unidimensional; this one asks what happens when several
# instruments given to the same respondents are stacked into one wide matrix.
#
# IRW tables are typically one instrument each, which caps how multidimensional
# any single table can be. Tables sharing a DOI are usually several instruments
# from one study given to one cohort, so merging them recovers the battery a
# respondent actually saw.
#
# The number of member tables is an INDEX of how many instruments were stacked,
# not a ground-truth factor count.
#
# Which groups: dimensionality_merge_scout.R draws them at random and checks
# them against the data; merge_vetting.csv records keep or drop for each one
# that passed, with the reason, after reading its members. Groups marked keep are fitted.
#
# Output: dimensionality_data/dimensionality_merge_results.rds
#
# Usage:  Rscript vignettes/dimensionality_merge_compute.R
#   IRW_RESP_CACHE, DIM_MERGE_FITS (per-group results), DIM_WORKERS (default 4)

suppressPackageStartupMessages({ library(dplyr); library(purrr); library(furrr); library(tibble) })
source("vignettes/dimensionality_helpers.R")

out_dir  <- "vignettes/dimensionality_data"
cache    <- file.path(path.expand(Sys.getenv("IRW_RESP_CACHE", file.path(out_dir, "responses"))), "merge")
fits_dir <- path.expand(Sys.getenv("DIM_MERGE_FITS", file.path(out_dir, "merge_fits")))
workers  <- as.integer(Sys.getenv("DIM_WORKERS", "4"))
dir.create(fits_dir, recursive = TRUE, showWarnings = FALSE)

vetting <- read.csv(file.path(out_dir, "merge_vetting.csv"))
stage1  <- read.csv(file.path(out_dir, "merge_scout_stage1.csv"))
stage2  <- read.csv(file.path(out_dir, "merge_scout_stage2.csv"))
passed  <- stage2$anchor[stage2$verdict == "ok"]
stopifnot(setequal(passed, vetting$anchor), all(vetting$decision %in% c("keep", "drop")))
groups  <- stage2[stage2$anchor %in% vetting$anchor[vetting$decision == "keep"], c("anchor", "tables")]

fit_to_disk <- function(anchor, tables, cache, fits_dir) {
  if (!exists("diagnose")) source("vignettes/dimensionality_helpers.R", local = globalenv())
  f    <- file.path(fits_dir, paste0(anchor, ".rds"))
  name <- paste0("merge:", anchor)
  tbls <- strsplit(tables, "|", fixed = TRUE)[[1]]
  r <- tryCatch({
    x <- lapply(file.path(cache, paste0(tbls, ".rds")), readRDS)
    # Only people who answered every member, so this is a complete battery.
    shared <- sort(Reduce(intersect, lapply(x, `[[`, "ids")), method = "radix")
    if (length(shared) > MAX_N) { set.seed(seed_of(name)); shared <- sort(sample(shared, MAX_N), method = "radix") }
    # Prefixing items with their table keeps names distinct and orders the heatmap.
    m <- do.call(cbind, Map(function(p, t) {
      v <- p$resp[match(shared, p$ids), , drop = FALSE]; colnames(v) <- paste0(t, "::", colnames(v)); v
    }, x, tbls))
    diagnose(m, name)
  }, error = function(e) skip("unexpected_error", conditionMessage(e)))
  if (!is_skip(r)) {
    src <- sub("::.*$", "", colnames(r$cormat))
    r$facts <- c(list(anchor = anchor, n_tables = length(unique(src)), tables = tables), r$facts)
    r$item_source <- data.frame(item = colnames(r$cormat), source_table = src)
  }
  saveRDS(r, paste0(f, ".part")); file.rename(paste0(f, ".part"), f)
}

todo <- groups[!file.exists(file.path(fits_dir, paste0(groups$anchor, ".rds"))), ]
message(nrow(todo), " of ", nrow(groups), " batteries to fit")
if (nrow(todo)) {
  plan(multisession, workers = workers)
  future_map2(todo$anchor, todo$tables, fit_to_disk, cache = cache, fits_dir = fits_dir,
              .options = furrr_options(seed = NULL, scheduling = Inf, globals = FALSE))
  plan(sequential)
}

res <- map(set_names(groups$anchor), \(a) readRDS(file.path(fits_dir, paste0(a, ".rds"))))
bad <- map_lgl(res, is_skip)
skipped <- tibble(anchor = names(res)[bad], reason = map_chr(res[bad], "reason"), detail = map_chr(res[bad], "detail"))
merge_summary <- map(res[!bad], "facts") |> bind_rows() |> as_tibble()
message(nrow(merge_summary), " batteries with results out of ", nrow(groups))
if (any(bad)) print(as.data.frame(skipped))

saveRDS(
  list(
    summary      = merge_summary,
    eigenvalues  = map(res[!bad], "eigenvalues"),
    cormats      = map(res[!bad], "cormat"),
    item_sources = map(res[!bad], "item_source"),
    merge_groups = split(groups, seq_len(nrow(groups))),
    skipped      = skipped,
    counts       = list(groups = nrow(stage1), eligible = sum(stage1$eligible), drawn = nrow(stage2),
                        passed = length(passed), dropped_by_hand = sum(vetting$decision == "drop")),
    irw_version  = read.csv(file.path(out_dir, "candidate_tables.csv"), nrows = 1)$irw_version,
    date_run     = Sys.Date(),
    session      = sessionInfo()
  ),
  file = file.path(out_dir, "dimensionality_merge_results.rds")
)
