# poly_ladder_order_boot.R
#
# How stable is each item's category-ordering class (ordered / reversed /
# disordered, from the nominal model's category slopes; see poly_ladder_order.R)?
# For a random 100 of the tables in fits_order/ (seed 506), refits the nominal
# model to 20 bootstrap resamples of the respondents' training data and records
# each item's class in each resample. Stability = share of resamples that give
# the item the class it has in the full fit.
# Output: poly_ladder_data/order_boot/<table>.rds
#   N_CORES=4 Rscript poly_ladder_order_boot.R
source("poly_ladder_helpers.R")
OUT <- "poly_ladder_data/order_boot"; dir.create(OUT, showWarnings = FALSE)
B <- as.integer(Sys.getenv("BOOT_B", "20"))

ak_class <- function(fit, K) {
  cf <- coef(fit, simplify = TRUE)$items   # same rule as poly_ladder_order.R
  ak <- cf[, grep("^ak\\d+$", colnames(cf)), drop = FALSE] * cf[, "a1"]
  apply(ak, 1, function(a) { dd <- diff(a); if (all(dd > 0)) "ordered" else if (all(dd < 0)) "reversed" else "disordered" })
}

one <- function(tab) {
  d <- prep_table(tab, "poly_ladder_data/raw"); keep <- full_K(d$train, d$K)
  tr <- d$train[, keep, drop = FALSE]
  full <- ak_class(fit_nominal(tr), d$K)
  set.seed(sum(utf8ToInt(tab)))
  boots <- sapply(seq_len(B), function(b) {
    trb <- tr[sample(nrow(tr), replace = TRUE), , drop = FALSE]
    ok <- all(apply(trb, 2, function(x) length(unique(na.omit(x))) == d$K))
    if (!ok) return(rep(NA_character_, ncol(tr)))
    tryCatch(ak_class(fit_nominal(trb), d$K), error = function(e) rep(NA_character_, ncol(tr)))
  })
  boots <- matrix(boots, nrow = ncol(tr))
  data.frame(table = tab, item = colnames(tr), K = d$K, N = d$N, class = full,
             n_boot = rowSums(!is.na(boots)), stability = rowMeans(boots == full, na.rm = TRUE))
}

all_tabs <- sub("\\.rds$", "", list.files("poly_ladder_data/fits_order", "\\.rds$"))
set.seed(506); todo <- sort(sample(all_tabs, min(100, length(all_tabs))))
todo <- setdiff(todo, sub("\\.rds$", "", list.files(OUT, "\\.rds$")))
message(length(todo), " tables to do")
invisible(parallel::mclapply(todo, function(tab) {
  r <- tryCatch(one(tab), error = function(e) { message("!! ", tab, ": ", conditionMessage(e)); NULL })
  if (!is.null(r)) { saveRDS(r, file.path(OUT, paste0(tab, ".rds"))); message(tab, ": ", nrow(r), " items, median stability ", round(median(r$stability, na.rm = TRUE), 2)) }
  NULL
}, mc.cores = as.integer(Sys.getenv("N_CORES", "4")), mc.preschedule = FALSE))
