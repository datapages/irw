# poly_ladder_catshare.R
#
# Per item, the share of training responses in its least-used category, for
# the category-ordering check (does the nominal model's advantage on
# disordered items survive controlling for sparse categories?). No fitting:
# prep_table() only, on the tables in fits_order/. One file per table in
# poly_ladder_data/catshare/ (so a killed run resumes), combined at the end.
# Output: poly_ladder_data/catshare.csv
source("poly_ladder_helpers.R")
DIR <- "poly_ladder_data/catshare"; dir.create(DIR, showWarnings = FALSE)
tabs <- sub("\\.rds$", "", list.files("poly_ladder_data/fits_order", "\\.rds$"))
todo <- setdiff(tabs, sub("\\.rds$", "", list.files(DIR, "\\.rds$")))
message(length(todo), " tables to do")
invisible(parallel::mclapply(todo, function(tab) {
  r <- tryCatch({
    d <- prep_table(tab, "poly_ladder_data/raw")
    sh <- apply(d$train, 2, function(x) { t <- tabulate(x[!is.na(x)] + 1L, d$K); t / sum(t) })
    data.frame(table = tab, item = colnames(d$train), min_share = apply(sh, 2, min), n_train = colSums(!is.na(d$train)))
  }, error = function(e) { message("!! ", tab, ": ", conditionMessage(e)); NULL })
  if (!is.null(r)) saveRDS(r, file.path(DIR, paste0(tab, ".rds")))
  rm(r); gc(); NULL
}, mc.cores = as.integer(Sys.getenv("N_CORES", "1")), mc.preschedule = FALSE))
out <- dplyr::bind_rows(lapply(list.files(DIR, "\\.rds$", full.names = TRUE), readRDS))
write.csv(out, "poly_ladder_data/catshare.csv", row.names = FALSE)
message(nrow(out), " items from ", dplyr::n_distinct(out$table), " tables")
