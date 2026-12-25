# poly_ladder_pairs434.R: pairwise IMVs on the paper run's saved held-out
# predictions (see poly_ladder_rescore434.R), for comparison with Kanopka &
# Domingue's IRW analysis (GPCM -> GRM) and the ladder's own steps.
source("poly_ladder_helpers.R")
pdir <- commandArgs(trailingOnly = TRUE)[1]
PR <- list(c("gpcm", "grm"), c("pcm", "gpcm"), c("binom_1pl", "pcm"), c("grm", "tutz"), c("gpcm", "tutz"))
res <- do.call(rbind, lapply(list.files(pdir, "^pred_.*\\.rds$", full.names = TRUE), function(f) {
  s <- readRDS(f); P <- s$probs[!vapply(s$probs, is.null, TRUE)]
  ok <- Reduce(`&`, lapply(P, complete.cases)); if (sum(ok) < 50) return(NULL)
  do.call(rbind, lapply(PR, function(pr) { if (!all(pr %in% names(P))) return(NULL)
    v <- imv_by_item(s$x[ok], s$item[ok], P[[pr[1]]][ok, , drop = FALSE], P[[pr[2]]][ok, , drop = FALSE], s$K)
    data.frame(table = s$tab, K = s$K, base = pr[1], enh = pr[2], imv_c = v[["imv_c"]], imv_t = v[["imv_t"]]) }))
}))
saveRDS(res, "poly_ladder_data/paper434_pairs.rds")
print(aggregate(cbind(imv_c, imv_t) ~ base + enh, res, median))
print(aggregate(cbind(c_pos = imv_c > 0, t_pos = imv_t > 0) ~ base + enh, res, mean))
