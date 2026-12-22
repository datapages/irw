# poly_ladder_examples.R
#
# Worked examples for the vignette: a handful of tables that show different edge
# cases. Refits the binomial 2PL, two shape models, the PCM, GPCM, GRM and
# nominal model on each table's training cells (same split as the main run) and
# saves, per item, the observed training category shares, each model's implied
# category shares (averaged over a standard-normal ability distribution, as the
# models are identified) and the item parameters.
# Output: poly_ladder_data/examples.rds
#   Rscript poly_ladder_examples.R
source("poly_ladder_helpers.R")
CI <- make_items("central")
EXAMPLES <- c("imos_1994", "cormier_2024_pss4", "liu_2024_teacher_grit",
              "shin2024_creactability_creativity", "spain_2017_politics_citizenship")
MODELS <- c("binom_2pl", "s_cnu", "s_inu", "pcm", "gpcm", "grm", "nominal")
th <- seq(-5, 5, length = 401); wq <- dnorm(th) / sum(dnorm(th))

one <- function(tab) {
  d <- prep_table(tab, "poly_ladder_data/raw"); keep <- full_K(d$train, d$K)
  tr <- d$train[, keep, drop = FALSE]
  fits <- lapply(setNames(MODELS, MODELS), function(id) tryCatch(LADDER[[id]]$fit(tr, d$K, CI), error = function(e) NULL))
  marg <- dplyr::bind_rows(lapply(seq_len(ncol(tr)), function(j) {
    obs <- as.numeric(prop.table(table(factor(tr[, j], levels = 0:(d$K - 1)))))
    out <- data.frame(item = colnames(tr)[j], k = 0:(d$K - 1), model = "observed", p = obs)
    for (id in names(fits)) if (!is.null(fits[[id]]))
      out <- rbind(out, data.frame(item = colnames(tr)[j], k = 0:(d$K - 1), model = id,
                                   p = colSums(probtrace(extract.item(fits[[id]], j), matrix(th)) * wq)))
    out
  }))
  # category curves for every item and model, on a coarser grid
  thc <- seq(-3, 3, by = .1)
  curves <- dplyr::bind_rows(lapply(names(fits), function(id) if (!is.null(fits[[id]]))
    dplyr::bind_rows(lapply(seq_len(ncol(tr)), function(j) {
      P <- probtrace(extract.item(fits[[id]], j), matrix(thc))
      data.frame(item = colnames(tr)[j], model = id, theta = rep(thc, d$K), k = rep(0:(d$K - 1), each = length(thc)), p = as.vector(P))
    }))))
  pars <- lapply(fits[c("gpcm", "nominal", "s_inu", "binom_2pl")], function(m) if (!is.null(m)) coef(m, simplify = TRUE)$items)
  # item-rest correlation on training data, to spot reverse-keyed items
  rest <- sapply(seq_len(ncol(tr)), function(j) cor(tr[, j], rowMeans(tr[, -j, drop = FALSE], na.rm = TRUE), use = "pairwise"))
  list(table = tab, K = d$K, N = d$N, items = colnames(tr), n_train = colSums(!is.na(tr)),
       item_rest = setNames(rest, colnames(tr)), marg = marg, curves = curves, pars = pars)
}
ex <- lapply(setNames(EXAMPLES, EXAMPLES), function(t) { message(t); tryCatch(one(t), error = function(e) { message("!! ", conditionMessage(e)); NULL }) })
saveRDS(ex, "poly_ladder_data/examples.rds")
