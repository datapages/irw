# poly_ladder_rungs_sim.R
#
# Simulation recovery check for the hand-rolled rungs in poly_ladder_rungs.R
# (rank-reduced nominal: nom_r2, nom_r3; sequential rating-scale: seq_rsm).
#
# A. Identities (no fitting): the custom response functions against mirt's own
#    built-in items at matching parameters (GPCM, nominal, sequential).
# B. Fit equivalence at K = 4: nom_r3 has as many slope parameters as the full
#    nominal model there, and the unrestricted custom sequential item is mirt's
#    "sequential", so the maximised log-likelihoods should agree.
# C. Recovery (N = 2000, J = 12, K = 5, 20% of cells held out, REPS reps):
#    truth gpcm     nom_r2 should estimate nu near 0 and not beat the GPCM;
#    truth nom_r2   nom_r2 should recover a and nu, beat the GPCM, and match
#                   the full nominal model and the true probabilities;
#    truth seq_rsm  seq_rsm should recover c and the shared steps and match
#                   the sequential model and the true probabilities;
#    truth seq      steps vary by item, so seq_rsm should lose to the
#                   sequential model.
# Usage: Rscript poly_ladder_rungs_sim.R   (writes poly_ladder_data/sim_rungs_results.rds)
RUNGS_LIB_ONLY <- TRUE
source("poly_ladder_rungs.R")
set.seed(20261220)
N <- 2000; J <- 12; REPS <- as.integer(Sys.getenv("REPS", "3"))
th_grid <- matrix(seq(-3, 3, length = 25))

# ---- A. identities -----------------------------------------------------------
idn <- list()
for (K in 3:7) {
  y <- matrix(sample(0:(K - 1L), 400 * 4, TRUE), 400, 4); colnames(y) <- paste0("i", 1:4)
  set_vals <- function(type, vals) {       # mirt built-in item 1 at chosen parameter values, no estimation
    v <- mirt(y, 1, type, pars = "values")
    for (n in names(vals)) v$value[v$item == "i1" & v$name == n] <- vals[[n]]
    probtrace(extract.item(mirt(y, 1, type, pars = v, TOL = NaN, verbose = FALSE), 1), th_grid)
  }
  a <- 1.3; d <- round(rnorm(K - 1L), 2); Q <- QC[[K]]; nu <- 0.9; lam <- if (K >= 4) -0.6 else 0
  # GPCM = nomr with nu = lam = 0
  idn[[length(idn) + 1]] <- data.frame(K = K, check = "nomr(nu=0) vs mirt gpcm",
    maxdiff = max(abs(nomr_P(c(a, 0, 0, d), th_grid, K) - set_vals("gpcm", c(list(a1 = a), setNames(as.list(d), paste0("d", 1:(K - 1L))))))))
  # nominal with slopes a k + nu q2 + lam q3, shifted so category 0 has slope 0
  ak <- a * (0:(K - 1L)) + nu * Q[, 1] + lam * Q[, 2]; ak <- ak - ak[1]
  idn[[length(idn) + 1]] <- data.frame(K = K, check = "nomr vs mirt nominal",
    maxdiff = max(abs(nomr_P(c(a, nu, lam, d), th_grid, K) -
      set_vals("nominal", c(list(a1 = 1), setNames(as.list(ak), paste0("ak", 0:(K - 1L))), setNames(as.list(c(0, d)), paste0("d", 0:(K - 1L))))))))
  # sequential: d_k = c + t_k
  cc <- 0.4; tt <- if (K > 2) round(rnorm(K - 2L, -0.5, 0.5), 2) else numeric(0)
  idn[[length(idn) + 1]] <- data.frame(K = K, check = "seqr vs mirt sequential",
    maxdiff = max(abs(seqr_P(c(a, cc, tt), th_grid, K) - set_vals("sequential", c(list(a1 = a), setNames(as.list(cc + c(0, tt)), paste0("d", 1:(K - 1L))))))))
}
idn <- dplyr::bind_rows(idn)
cat("== A. identities: largest absolute difference in category probabilities ==\n"); print(idn, row.names = FALSE)

# ---- simulation helpers --------------------------------------------------------
gen_pars <- function(truth, K) lapply(seq_len(J), function(j) {
  a <- exp(rnorm(1, 0.1, 0.3))
  if (truth %in% c("gpcm", "nom_r2")) {
    d <- -cumsum(a * (sort(rnorm(K - 1L, 0, 0.8)) + rnorm(1, 0, 0.5)))
    list(P = nomr_P, par = c(a, if (truth == "nom_r2") rnorm(1, 0, 1.5) else 0, 0, d))
  } else {
    steps <- c(-0.6, -1.2, -1.8, -2.4, -3.0)[seq_len(K - 2L)]
    if (truth == "seq") steps <- steps + rnorm(K - 2L, 0, 0.8)
    list(P = seqr_P, par = c(if (truth == "seq_rsm") 1.3 else a, rnorm(1, 1.2, 0.8), steps))
  }
})
simulate <- function(pars, K) {
  th <- rnorm(N)
  PT <- lapply(pars, function(p) p$P(p$par, matrix(th), K))
  full <- sapply(PT, function(P) apply(P, 1, function(p) sample.int(K, 1, prob = p)) - 1L); colnames(full) <- paste0("i", seq_len(J))
  nm <- which(!is.na(full), arr.ind = TRUE); hold <- sample(nrow(nm), floor(0.2 * nrow(nm)))
  cells <- nm[hold, , drop = FALSE]; tr <- full; tr[cells] <- NA
  Po <- t(sapply(seq_len(nrow(cells)), function(i) PT[[cells[i, 2]]][cells[i, 1], ]))
  list(tr = tr, cells = cells, x = full[cells], item = colnames(full)[cells[, 2]], Po = Po)
}
val <- function(m, n) { v <- mod2values(m); v$value[v$name == n & v$item != "GROUP"] }

# ---- B. fit equivalence at K = 4 --------------------------------------------------
eq <- dplyr::bind_rows(parallel::mclapply(1:2, function(r) {
  s <- simulate(gen_pars(if (r == 1) "nom_r2" else "seq", 4L), 4L); tr <- s$tr
  if (r == 1) { m0 <- fit_nominal(tr); m1 <- fit_nomr(tr, 4L, 3, from = fit_std(tr, "gpcm")); lab <- "nom_r3 vs nominal (K = 4)" }
  else { m0 <- fit_std(tr, "sequential"); m1 <- fit_seqr(tr, 4L, from = m0, shared = FALSE); lab <- "custom sequential vs mirt sequential (K = 4)" }
  data.frame(check = lab, logLik_builtin = extract.mirt(m0, "logLik"), logLik_custom = extract.mirt(m1, "logLik"),
             npar_builtin = extract.mirt(m0, "nest"), npar_custom = extract.mirt(m1, "nest"))
}, mc.cores = 2, mc.set.seed = TRUE))
cat("\n== B. fit equivalence ==\n"); print(eq, row.names = FALSE)

# ---- C. recovery --------------------------------------------------------------------
one_rep <- function(truth, r, K = 5L) {
  pars <- gen_pars(truth, K); s <- simulate(pars, K); tr <- s$tr
  keep <- full_K(tr, K); if (length(keep) < J) return(NULL)
  P <- list(); sc <- function(b, e) imv_by_item(s$x, s$item, P[[b]], P[[e]], K)[c("imv_c", "imv_t")]
  ho <- function(m) held_out(m, tr, s$cells, K, keep)
  P$oracle <- s$Po
  tp <- do.call(rbind, lapply(pars, `[[`, "par"))
  if (truth %in% c("gpcm", "nom_r2")) {
    g <- fit_std(tr, "gpcm"); m2 <- fit_nomr(tr, K, 2, from = g); m3 <- fit_nomr(tr, K, 3, from = m2); nm <- fit_nominal(tr)
    P$gpcm <- ho(g); P$nom_r2 <- ho(m2); P$nom_r3 <- ho(m3); P$nominal <- ho(nm)
    out <- data.frame(truth = truth, rep = r, model = "nom_r2", conv = extract.mirt(m2, "converged"),
      par1 = "a", cor1 = cor(val(m2, "a"), tp[, 1]), rmse1 = sqrt(mean((val(m2, "a") - tp[, 1])^2)),
      par2 = "nu", cor2 = if (truth == "nom_r2") cor(val(m2, "nu"), tp[, 2]) else NA, rmse2 = sqrt(mean((val(m2, "nu") - tp[, 2])^2)),
      lam_r3_rms = sqrt(mean(val(m3, "lam")^2)),
      t(c(vs_lower = sc("gpcm", "nom_r2"), r3_vs_r2 = sc("nom_r2", "nom_r3"), upper_vs = sc("nom_r2", "nominal"), oracle_vs = sc("nom_r2", "oracle"))))
  } else {
    se <- fit_std(tr, "sequential", shared_a = TRUE); sr <- fit_seqr(tr, K, from = se); sq <- fit_std(tr, "sequential")
    P$seq_eqa <- ho(se); P$seq_rsm <- ho(sr); P$sequential <- ho(sq)
    tn <- paste0("t", 2:(K - 1L)); est_t <- sapply(tn, function(n) val(sr, n)[1])
    out <- data.frame(truth = truth, rep = r, model = "seq_rsm", conv = extract.mirt(sr, "converged"),
      par1 = "c", cor1 = cor(val(sr, "c"), tp[, 2]), rmse1 = sqrt(mean((val(sr, "c") - tp[, 2])^2)),
      par2 = "steps", cor2 = NA, rmse2 = sqrt(mean((est_t - colMeans(tp[, -(1:2), drop = FALSE]))^2)),
      lam_r3_rms = NA,
      t(c(vs_lower = c(imv_c = NA, imv_t = NA), r3_vs_r2 = c(imv_c = NA, imv_t = NA), upper_vs = sc("seq_rsm", "sequential"), oracle_vs = sc("seq_rsm", "oracle"))))
    out$a_est <- val(sr, "a")[1]
  }
  out
}
grid <- expand.grid(truth = c("gpcm", "nom_r2", "seq_rsm", "seq"), rep = seq_len(REPS), stringsAsFactors = FALSE)
res <- dplyr::bind_rows(parallel::mclapply(seq_len(nrow(grid)), function(i)
  tryCatch(one_rep(grid$truth[i], grid$rep[i]), error = function(e) { message("!! ", grid$truth[i], ": ", conditionMessage(e)); NULL }),
  mc.cores = as.integer(Sys.getenv("N_CORES", "3")), mc.set.seed = TRUE))
saveRDS(list(identities = idn, equivalence = eq, recovery = res), "poly_ladder_data/sim_rungs_results.rds")
cat("\n== C. recovery (means over reps) ==\n")
print(as.data.frame(res %>% group_by(truth, model) %>% summarise(n = n(), conv = mean(conv), across(where(is.numeric) & !c(rep, conv), ~ round(mean(.x), 4)), .groups = "drop")), row.names = FALSE)
