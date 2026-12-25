# poly_ladder_linfa.R
#
# Coarsened linear factor model (Sanford Student, binomial-model PR #9,
# scratch/ladder_site/linfa.R; fa1_fiml/fa1_scores/coarsen_normal copied as-is)
# as an extra model for this run, fitted in a separate pass so the main run is
# not disturbed. For each table already in poly_ladder_data/fits/, it rebuilds
# the same training/held-out split (prep_table, seed from the table name, from
# the cached raw data), fits the one-factor model by FIML on the training cells
# of the full_K items, and scores its held-out predictions against the binomial
# 2PL and the PCM (both refit here, same code as the main run).
#
# Output: poly_ladder_data/fits_linfa/<table>.rds (skips tables already there).
# Usage: Rscript poly_ladder_linfa.R
source("poly_ladder_helpers.R")
CACHE_DIR <- "poly_ladder_data/raw"; OUT <- "poly_ladder_data/fits_linfa"
dir.create(OUT, showWarnings = FALSE)
CI <- make_items("central")
PSI_FLOOR <- 0.01

fa1_fiml <- function(Y, tol = 1e-9, maxit = 10000, psi_floor = PSI_FLOOR) {
  O   <- !is.na(Y); Y0 <- Y; Y0[!O] <- 0
  n_j <- colSums(O)
  v_j <- apply(Y, 2, var, na.rm = TRUE)
  nu  <- colMeans(Y, na.rm = TRUE)
  S   <- cov(Y, use = "pairwise.complete.obs"); S[is.na(S)] <- 0
  e   <- eigen(S, symmetric = TRUE)
  lam <- e$vectors[, 1] * sqrt(max(e$values[1], 1e-6)) * 0.9
  psi <- pmax(v_j - lam^2, psi_floor * v_j)
  ll_old <- -Inf; floored <- rep(FALSE, ncol(Y))
  for (it in seq_len(maxit)) {
    R  <- sweep(Y0, 2, nu) * O
    pr <- 1 + as.numeric(O %*% (lam^2 / psi))
    s  <- as.numeric(R %*% (lam / psi))
    m  <- s / pr; v <- 1 / pr
    ll <- -0.5 * sum(rowSums(O) * log(2 * pi) + as.numeric(O %*% log(psi)) + log(pr) +
                     as.numeric((R^2) %*% (1 / psi)) - s^2 / pr)
    if (abs(ll - ll_old) < tol * abs(ll)) break
    ll_old <- ll
    Sm  <- as.numeric(crossprod(O, m)); Smm <- as.numeric(crossprod(O, m^2 + v))
    Sy  <- colSums(Y0); Sym <- as.numeric(crossprod(Y0, m)); Syy <- colSums(Y0^2)
    dt  <- n_j * Smm - Sm^2
    nu  <- (Smm * Sy - Sm * Sym) / dt
    lam <- (n_j * Sym - Sm * Sy) / dt
    psi <- (Syy - 2 * nu * Sy - 2 * lam * Sym + n_j * nu^2 +
            2 * nu * lam * Sm + lam^2 * Smm) / n_j
    floored <- psi < psi_floor * v_j
    psi <- pmax(psi, psi_floor * v_j)
  }
  if (sum(lam) < 0) lam <- -lam
  list(nu = nu, lambda = lam, psi = psi, loglik = ll, iter = it,
       converged = it < maxit, n_floored = sum(floored))
}
fa1_scores <- function(fit, Y) {
  O  <- !is.na(Y); R <- sweep(replace(Y, !O, 0), 2, fit$nu) * O
  pr <- 1 + as.numeric(O %*% (fit$lambda^2 / fit$psi))
  as.numeric(R %*% (fit$lambda / fit$psi)) / pr
}
coarsen_normal <- function(mu, sd, K) {
  cuts <- c(-Inf, seq(0.5, K - 1.5, by = 1), Inf)
  Fc <- pnorm(sweep(outer(-mu, cuts, "+"), 1, sd, "/"))
  P  <- pmax(Fc[, -1, drop = FALSE] - Fc[, -(K + 1), drop = FALSE], 1e-12)
  P / rowSums(P)
}

one <- function(tab) {
  t0 <- Sys.time()
  main <- readRDS(file.path("poly_ladder_data/fits", paste0(tab, ".rds")))$res
  d <- prep_table(tab, CACHE_DIR); keep <- full_K(d$train, d$K)
  Y <- d$train[, keep, drop = FALSE] * 1.0
  fit <- fa1_fiml(Y); eta <- fa1_scores(fit, Y)
  P <- matrix(NA_real_, nrow(d$cells), d$K)
  for (jj in seq_along(keep)) {
    r <- which(d$cells[, 2] == keep[jj]); if (!length(r)) next
    P[r, ] <- coarsen_normal(fit$nu[jj] + fit$lambda[jj] * eta[d$cells[r, 1]], rep(sqrt(fit$psi[jj]), length(r)), d$K)
  }
  tr <- d$train[, keep, drop = FALSE]
  b2 <- held_out(LADDER$binom_2pl$fit(tr, d$K, CI), d$train, d$cells, d$K, keep)
  pc <- held_out(LADDER$pcm$fit(tr, d$K, CI), d$train, d$cells, d$K, keep)
  ok <- d$cells[, 2] %in% keep & complete.cases(P) & complete.cases(b2) & complete.cases(pc)
  vb <- imv_by_item(d$x[ok], d$item[ok], b2[ok, , drop = FALSE], P[ok, , drop = FALSE], d$K)
  vp <- imv_by_item(d$x[ok], d$item[ok], pc[ok, , drop = FALSE], P[ok, , drop = FALSE], d$K)
  data.frame(table = tab, K = d$K, model = "linfa", n_scored = sum(ok),
             n_scored_main = main$n_scored[1], N_main = main$N[1], N = d$N,
             imv_c = vb[["imv_c"]], imv_t = vb[["imv_t"]],
             imv_c_pcm = vp[["imv_c"]], imv_t_pcm = vp[["imv_t"]],
             log_score = mean(log(P[ok, , drop = FALSE][cbind(seq_len(sum(ok)), d$x[ok] + 1)])),
             em_iter = fit$iter, converged = fit$converged, n_floored = fit$n_floored,
             npar = 3 * length(keep), secs = as.numeric(difftime(Sys.time(), t0, units = "secs")))
}

done <- sub("\\.rds$", "", list.files("poly_ladder_data/fits", "^[^.].*[^r]\\.rds$"))
done <- setdiff(sub("\\.err$", "", done), sub("\\.rds$", "", list.files(OUT, "\\.rds$")))
done <- done[file.exists(file.path("poly_ladder_data/fits", paste0(done, ".rds")))]
message(length(done), " tables to do")
for (tab in done) {
  mk <- file.path(OUT, paste0(tab, ".started"))
  if (file.exists(mk) && Sys.getenv("LINFA_RETRY") != "1") { message("skip (died before): ", tab); next }
  file.create(mk)
  r <- tryCatch(one(tab), error = function(e) { message("!! ", tab, ": ", conditionMessage(e)); NULL })
  if (!is.null(r)) {
    saveRDS(r, file.path(OUT, paste0(tab, ".rds"))); unlink(mk)
    message(sprintf("%-45s omega_t %.4f  omega_c %.4f  cells %d/%d  %.0fs", tab, r$imv_t, r$imv_c, r$n_scored, r$n_scored_main, r$secs))
  }
}
