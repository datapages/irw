# poly_ladder_sim.R
#
# Simulation checks for the models this vignette builds by hand: the binomial
# 1PL/2PL and binomial + shape items (custom mirt items) and the GRSM (mirt's
# rating-scale item with slopes freed and the latent variance fixed). For each,
# simulate from the model with known parameters, hide 20% of cells as the
# empirical runs do, fit with the vignette's own fitting functions
# (poly_ladder_helpers.R: LADDER), and compare:
#   - category probabilities: RMSE between true and fitted P(k | theta) over a
#     theta grid on N(0,1) quadrature, averaged over items and categories;
#   - parameters: correlation of true and fitted slopes (and nu, lambda);
#   - held-out omega_t of the true-model fit against the binomial 2PL.
# The GPCM fitted to GPCM-simulated data is the benchmark for what "recovered"
# looks like at this N.
#
# Usage: Rscript poly_ladder_sim.R   (writes poly_ladder_data/sim_results.rds)

source("poly_ladder_helpers.R")
CI <- make_items("central")
set.seed(20261217)
N <- 2000; J <- 12; REPS <- as.integer(Sys.getenv("REPS", "3"))

grid <- seq(-3, 3, length.out = 41); gw <- dnorm(grid); gw <- gw / sum(gw)

gpcm_P <- function(th, a, d) {            # d: K-1 adjacent thresholds
  z <- cbind(0, t(apply(outer(th, d, function(t, dk) a * (t - dk)), 1, cumsum)))
  z <- z - apply(z, 1, max); e <- exp(z); e / rowSums(e)
}

# true item generators: list of K x J parameters + a P(theta, j) function
gen <- function(model, K) {
  a <- if (model %in% c("binom_1pl")) rep(1.2, J) else exp(rnorm(J, 0.1, 0.35))
  b <- rnorm(J, 0, 0.8)
  nu <- switch(model, s_cnu = rep(-1.5, J), s_inu = , s_inl = rnorm(J, -1, 1.2), rep(0, J))
  lam <- if (model == "s_inl" && K >= 4) rnorm(J, 0, 0.8) else rep(0, J)
  if (model %in% c("binom_1pl", "binom_2pl", "s_cnu", "s_inu", "s_inl"))
    return(list(P = function(th, j) shapeP(matrix(th), K, a[j], b[j], nu[j], lam[j]),
                a = a, nu = nu, lam = lam))
  if (model == "grsm") {
    tau <- sort(rnorm(K - 1, 0, 1)); tau <- tau - mean(tau)
    return(list(P = function(th, j) gpcm_P(th, a[j], b[j] + tau), a = a))
  }
  if (model == "gpcm") {
    d <- t(replicate(J, sort(rnorm(K - 1, 0, 1)))) + b
    return(list(P = function(th, j) gpcm_P(th, a[j], d[j, ]), a = a))
  }
}
shapeP <- function(Theta, ncat, a, b, nu, lam) shape_P(c(a, b, nu, lam), Theta, ncat)

fit_P <- function(m, j, th) probtrace(extract.item(m, j), matrix(th))
slopes <- function(m, model) {
  cf <- coef(m, simplify = TRUE)$items
  a <- if ("a" %in% colnames(cf)) cf[, "a"] else cf[, "a1"]
  if (model %in% c("binom_1pl", "pcm", "rsm")) a <- a * sqrt(coef(m, simplify = TRUE)$cov[1, 1])
  a
}

one_rep <- function(model, K, r) {
  tr <- gen(model, K)
  th <- rnorm(N)
  X <- sapply(1:J, function(j) {
    P <- tr$P(th, j); u <- runif(N)
    rowSums(u > t(apply(P, 1, cumsum)))     # category 0..K-1
  })
  colnames(X) <- paste0("i", 1:J)
  obs <- which(!is.na(X)); hold <- sample(obs, floor(.2 * length(obs)))
  train <- X; train[hold] <- NA
  if (any(apply(train, 2, function(x) length(unique(na.omit(x)))) < K)) return(NULL)
  t0 <- Sys.time()
  m  <- LADDER[[model]]$fit(train, K, CI)
  secs <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  m2 <- LADDER$binom_2pl$fit(train, K, CI)
  # probability recovery
  rmse <- sqrt(mean(sapply(1:J, function(j)
    sum(gw * rowMeans((tr$P(grid, j) - fit_P(m, j, grid))^2)))))
  # held-out omega_t / omega_c of the fitted true model vs the binomial 2PL
  cells <- arrayInd(hold, dim(X)); keep <- 1:J
  Pm <- held_out(m, train, cells, K, keep); P2 <- held_out(m2, train, cells, K, keep)
  v <- imv_by_item(X[hold], colnames(X)[cells[, 2]], P2, Pm, K)
  out <- data.frame(model = model, K = K, rep = r, converged = extract.mirt(m, "converged"),
                    secs = secs, rmse_P = rmse,
                    cor_a = if (model %in% c("binom_1pl")) NA else cor(tr$a, slopes(m, model)),
                    imv_c = v[["imv_c"]], imv_t = v[["imv_t"]])
  if (model %in% c("s_inu", "s_inl")) {
    cf <- coef(m, simplify = TRUE)$items
    out$cor_nu <- cor(tr$nu, cf[, "nu"])
    out$cor_lam <- if (model == "s_inl" && K >= 4) cor(tr$lam, cf[, "lam"]) else NA
  }
  if (model == "s_cnu") out$nu_hat <- coef(m, simplify = TRUE)$items[1, "nu"]
  out
}

# K = 4 identity: s_inl and the GPCM fitted to the same data
k4_check <- function() {
  tr <- gen("gpcm", 4); th <- rnorm(N)
  X <- sapply(1:J, function(j) { P <- tr$P(th, j); rowSums(runif(N) > t(apply(P, 1, cumsum))) })
  colnames(X) <- paste0("i", 1:J)
  a <- LADDER$s_inl$fit(X, 4, CI); g <- LADDER$gpcm$fit(X, 4, CI)
  c(logLik_s_inl = extract.mirt(a, "logLik"), logLik_gpcm = extract.mirt(g, "logLik"),
    max_dP = max(sapply(1:J, function(j) max(abs(fit_P(a, j, grid) - fit_P(g, j, grid))))))
}

MODELS <- c("binom_1pl", "binom_2pl", "s_cnu", "s_inu", "s_inl", "grsm", "gpcm")
# Each replication gets its own seed (model, K, rep), so the run can be parallel and reproducible.
grid_mkr <- expand.grid(r = 1:REPS, K = c(5, 7), mod = MODELS, stringsAsFactors = FALSE)
res <- dplyr::bind_rows(parallel::mclapply(seq_len(nrow(grid_mkr)), function(i) {
  mod <- grid_mkr$mod[i]; K <- grid_mkr$K[i]; r <- grid_mkr$r[i]
  set.seed(20261217 + 1000 * match(mod, MODELS) + 100 * K + r)
  o <- tryCatch(one_rep(mod, K, r), error = function(e) { message(mod, " K=", K, ": ", conditionMessage(e)); NULL })
  if (!is.null(o)) message(sprintf("%-9s K=%d rep %d  rmse_P %.4f  cor_a %.3f  omega_t %.4f  %.0fs",
                                   mod, K, r, o$rmse_P, o$cor_a, o$imv_t, o$secs))
  o
}, mc.cores = as.integer(Sys.getenv("N_CORES", "1")), mc.preschedule = FALSE))
k4 <- k4_check(); print(k4)
saveRDS(list(results = dplyr::bind_rows(res), k4 = k4, N = N, J = J, reps = REPS, date = Sys.Date()),
        "poly_ladder_data/sim_results.rds")
