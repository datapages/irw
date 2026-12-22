# poly_ladder_spline_sim.R
#
# Simulation recovery check for the binomial model with a spline link
# (poly_ladder_spline.R), which is fit by hand in two stages. Responses are
# simulated from X ~ Binomial(K - 1, f_j(theta)) with a known f_j, 20% of cells
# are hidden as in the empirical runs, and the vignette's own code fits the
# GPCM (for theta), the spline and the binomial 2PL. Two truths:
#   logit    f_j = logistic(a_j theta - b_j): the binomial 2PL is correctly
#            specified, so the spline should match it and not beat it;
#   cloglog  f_j = 1 - exp(-exp(a_j theta - b_j)): the logistic link is wrong,
#            but only mildly, so the two should be close;
#   bounded  f_j = 0.15 + 0.6 logistic(2.5 (a_j theta - b_j)): asymptotes at .15
#            and .75, which no logistic curve can reach, so the spline should
#            recover f_j better than the binomial 2PL and predict better.
# Compared per replication:
#   erf_rmse_*   RMSE between the true f_j(theta_i) and the fitted expected
#                proportion at the estimated theta, over all person x item cells
#                (spline, binomial 2PL);
#   omega_t/c    held-out IMV of the spline over the binomial 2PL, and of the
#                true probabilities (oracle) over the spline.
# Usage: Rscript poly_ladder_spline_sim.R   (writes poly_ladder_data/sim_spline_results.rds)
SPLINE_LIB_ONLY <- TRUE
source("poly_ladder_spline.R")
CI <- make_items("central")
set.seed(20261220)
N <- 2000; J <- 12; REPS <- as.integer(Sys.getenv("REPS", "3"))
links <- list(logit = plogis, cloglog = function(z) 1 - exp(-exp(z)), bounded = function(z) 0.15 + 0.6 * plogis(2.5 * z))

one_rep <- function(link, K, r) {
  a <- exp(rnorm(J, 0.1, 0.35)); b <- rnorm(J, 0, 0.8); th <- rnorm(N)
  if (link == "cloglog") b <- b + 0.5       # centre the asymmetric curve
  f <- sapply(seq_len(J), function(j) links[[link]](a[j] * th - b[j]))      # N x J true expected proportion
  f <- pmin(pmax(f, 1e-10), 1 - 1e-10)
  full <- matrix(rbinom(N * J, K - 1L, f), N, J); colnames(full) <- paste0("i", seq_len(J))
  nm <- which(!is.na(full), arr.ind = TRUE); hold <- sample(nrow(nm), floor(0.2 * nrow(nm)))
  cells <- nm[hold, , drop = FALSE]; x <- full[cells]; item <- colnames(full)[cells[, 2]]
  tr <- full; tr[cells] <- NA
  keep <- full_K(tr, K); if (length(keep) < J) return(NULL)
  g <- fit_std(tr, "gpcm"); theta <- fscores(g, response.pattern = tr, method = "EAP")[, 1]
  sf <- fit_spline(tr, theta, K)
  if (any(vapply(sf, is.null, TRUE))) return(NULL)
  Ps <- spline_held_out(sf, theta, cells, K, keep)
  b2 <- LADDER$binom_2pl$fit(tr, K, CI); Pb <- held_out(b2, tr, cells, K, keep)
  Po <- t(sapply(seq_len(nrow(cells)), function(i) dbinom(0:(K - 1L), K - 1L, f[cells[i, 1], cells[i, 2]])))
  th_b <- fscores(b2, response.pattern = tr, method = "EAP")[, 1]
  fs <- sapply(seq_len(J), function(j) spline_p(sf[[j]], theta))
  fb <- sapply(seq_len(J), function(j) as.numeric(probtrace(extract.item(b2, j), matrix(th_b)) %*% (0:(K - 1L))) / (K - 1L))
  sb <- imv_by_item(x, item, Pb, Ps, K); os <- imv_by_item(x, item, Ps, Po, K); ob <- imv_by_item(x, item, Pb, Po, K)
  data.frame(link = link, K = K, rep = r,
             erf_rmse_spline = sqrt(mean((fs - f)^2)), erf_rmse_binom2pl = sqrt(mean((fb - f)^2)),
             erf_cor_spline = cor(as.vector(fs), as.vector(f)), erf_cor_binom2pl = cor(as.vector(fb), as.vector(f)),
             imv_t_spline_vs_2pl = sb[["imv_t"]], imv_c_spline_vs_2pl = sb[["imv_c"]],
             imv_t_oracle_vs_spline = os[["imv_t"]], imv_c_oracle_vs_spline = os[["imv_c"]],
             imv_t_oracle_vs_2pl = ob[["imv_t"]], imv_c_oracle_vs_2pl = ob[["imv_c"]],
             edf = mean(vapply(sf, function(m) sum(m$edf), 0)))
}

grid <- expand.grid(link = names(links), K = c(3L, 5L, 7L), rep = seq_len(REPS), stringsAsFactors = FALSE)
res <- dplyr::bind_rows(parallel::mclapply(seq_len(nrow(grid)), function(i)
  tryCatch(one_rep(grid$link[i], grid$K[i], grid$rep[i]), error = function(e) { message("!! ", conditionMessage(e)); NULL }),
  mc.cores = as.integer(Sys.getenv("N_CORES", "3")), mc.set.seed = TRUE))
saveRDS(res, "poly_ladder_data/sim_spline_results.rds")
print(as.data.frame(res %>% group_by(link, K) %>% summarise(n = n(), across(-rep, ~ round(mean(.x), 4)), .groups = "drop")))
