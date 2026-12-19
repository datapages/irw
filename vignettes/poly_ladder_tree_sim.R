# Simulation check for the symmetric tree item (poly_ladder_tree.R): simulate
# from known parameters, hide 20% of cells, fit, compare category
# probabilities, slopes, and held-out omega against the GRM fitted to the same data.
source("poly_ladder_helpers.R"); source("poly_ladder_tree.R")
set.seed(20261218); N <- 2000; J <- 12
grid <- seq(-3, 3, length.out = 41); gw <- dnorm(grid); gw <- gw / sum(gw)
one <- function(K, r) {
  h <- K %/% 2; odd <- K %% 2 == 1
  pars <- lapply(1:J, function(j) {
    p <- tree_par(K); p["a"] <- exp(rnorm(1, 0.1, 0.3)); p["b0"] <- rnorm(1, 0, 0.7)
    if (h > 1) { p["Lt1"] <- rnorm(1, -1.2, .4); p["Ut1"] <- rnorm(1, 0.3, .4)
      for (s in grep("ld", names(p))) p[s] <- log(runif(1, .4, 1.2)) }
    if (odd) p["c"] <- rnorm(1, -1.2, .5); p })
  th <- rnorm(N)
  X <- sapply(1:J, function(j) { P <- tree_P(pars[[j]], matrix(th), K); rowSums(runif(N) > t(apply(P, 1, cumsum))) })
  colnames(X) <- paste0("i", 1:J)
  hold <- sample(length(X), floor(.2 * length(X))); train <- X; train[hold] <- NA
  if (any(apply(train, 2, function(x) length(unique(na.omit(x)))) < K)) return(NULL)
  m <- fit_tree(train, K); g <- fit_std(train, "graded")
  cells <- arrayInd(hold, dim(X)); keep <- 1:J
  Pm <- held_out(m, train, cells, K, keep); Pg <- held_out(g, train, cells, K, keep)
  v <- imv_by_item(X[hold], colnames(X)[cells[, 2]], Pg, Pm, K)
  rmse <- sqrt(mean(sapply(1:J, function(j) sum(gw * rowMeans((tree_P(pars[[j]], matrix(grid), K) - probtrace(extract.item(m, j), matrix(grid)))^2)))))
  ahat <- coef(m, simplify = TRUE)$items[, "a"]
  data.frame(K = K, rep = r, converged = extract.mirt(m, "converged"), rmse_P = rmse,
             cor_a = cor(sapply(pars, `[`, "a"), ahat), imv_t_vs_grm = v[["imv_t"]], imv_c_vs_grm = v[["imv_c"]],
             bic_tree = extract.mirt(m, "BIC"), bic_grm = extract.mirt(g, "BIC"))
}
REPS <- as.integer(Sys.getenv("REPS", "3"))
res <- dplyr::bind_rows(lapply(c(4, 5, 7), function(K) dplyr::bind_rows(parallel::mclapply(1:REPS, function(r) {
  set.seed(20261218 + 100 * K + r)
  o <- tryCatch(one(K, r), error = function(e) { message("K=", K, ": ", conditionMessage(e)); NULL })
  if (!is.null(o)) message(sprintf("tree K=%d rep %d rmse_P %.4f cor_a %.3f omega_t vs GRM %.4f  BIC tree-GRM %.0f",
                                   K, r, o$rmse_P, o$cor_a, o$imv_t_vs_grm, o$bic_tree - o$bic_grm)); o }, mc.cores = as.integer(Sys.getenv("N_CORES", "1")), mc.preschedule = FALSE))))
saveRDS(res, "poly_ladder_data/sim_tree_results.rds")
