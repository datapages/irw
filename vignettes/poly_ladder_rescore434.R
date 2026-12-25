# poly_ladder_rescore434.R
#
# Rescores the held-out predictions saved by the binomial-model paper's
# 434-table run (github.com/ben-domingue/binomial-model, irw/poly_compare_multi_compute.R,
# IRW v252, imv 0.4.0) against the binomial 2PL, with the same imv_by_item() as
# this page. No refitting: the probabilities are the paper's. Every model is
# scored on the held-out cells where all of them have predictions.
#
# Usage: Rscript poly_ladder_rescore434.R <preds dir>
source("poly_ladder_helpers.R")
pdir <- commandArgs(trailingOnly = TRUE)[1]
files <- list.files(pdir, "^pred_.*\\.rds$", full.names = TRUE)
out <- lapply(files, function(f) {
  s <- readRDS(f)
  P <- s$probs[!vapply(s$probs, is.null, TRUE)]
  ok <- Reduce(`&`, lapply(P, complete.cases))
  if (!"binom_2pl" %in% names(P) || sum(ok) < 50) return(NULL)
  do.call(rbind, lapply(names(P), function(m) {
    v <- imv_by_item(s$x[ok], s$item[ok], P$binom_2pl[ok, , drop = FALSE], P[[m]][ok, , drop = FALSE], s$K)
    data.frame(table = s$tab, K = s$K, n_scored = sum(ok), model = m,
               imv_c = v[["imv_c"]], imv_t = v[["imv_t"]],
               log_score = log_score(s$x[ok], P[[m]][ok, , drop = FALSE]))
  }))
})
res <- do.call(rbind, out)
saveRDS(res, "poly_ladder_data/paper434_rescored.rds")
message(length(unique(res$table)), " tables rescored")
