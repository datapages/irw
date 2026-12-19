# poly_ladder_catshare.R
#
# Per item, the share of training responses in its least-used category, for
# the category-ordering check (does the nominal model's advantage on
# disordered items survive controlling for sparse categories?). No fitting:
# prep_table() only, on the tables in fits_order/.
# Output: poly_ladder_data/catshare.csv
source("poly_ladder_helpers.R")
tabs <- sub("\\.rds$", "", list.files("poly_ladder_data/fits_order", "\\.rds$"))
out <- dplyr::bind_rows(parallel::mclapply(tabs, function(tab) tryCatch({
  d <- prep_table(tab, "poly_ladder_data/raw")
  sh <- apply(d$train, 2, function(x) { t <- tabulate(x[!is.na(x)] + 1L, d$K); t / sum(t) })
  data.frame(table = tab, item = colnames(d$train), min_share = apply(sh, 2, min), n_train = colSums(!is.na(d$train)))
}, error = function(e) NULL), mc.cores = as.integer(Sys.getenv("N_CORES", "1"))))
write.csv(out, "poly_ladder_data/catshare.csv", row.names = FALSE)
message(nrow(out), " items from ", dplyr::n_distinct(out$table), " tables")
