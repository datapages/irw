# Does it matter that the combined model fixes style to be uncorrelated with the two other traits? Random 50 of the 780 tables, omnibus split.
# both: as on the page (same code). both_cor: cov(theta, style) and cov(second factor, style) free. (theta with the second factor is a rotation, not a restriction.)
Sys.setenv(OMP_NUM_THREADS = "1", OPENBLAS_NUM_THREADS = "1"); suppressPackageStartupMessages(library(parallel))
source("code/omni_lib.R"); eval(parse(text = hl), PREP); OUT <- path.expand("raw_results/corboth"); dir.create(OUT, showWarnings = FALSE)
u <- read.csv("code/all_tables.csv"); u <- u[u$table %in% readRDS("vignette/adding_rungs_data/adding_rungs_results.rds")$bin$table, ]; stopifnot(nrow(u) == 780)
set.seed(20261231); u <- u[sort(sample(780, 50)), ]; u <- u[order(u$cells * 1.25^u$K), ]
fit_bc <- function(tr, mb) { J <- ncol(tr); mats <- replicate(J, cbind(0:C, 0:C, ERS), simplify = FALSE)
  mod <- mirt.model(sprintf("F1 = 1-%d\nF2 = 2-%d\nF3 = 1-%d\nCOV = F1*F3, F2*F3", J, J, J)); pv <- mirt(tr, mod, "gpcm", gpcm_mats = mats, pars = "values"); b <- mod2values(mb)
  for (n in c("a1", "a2", "a3", grep("^d[0-9]", unique(pv$name), value = TRUE))) { i <- which(pv$name == n); pv$value[i] <- b$value[match(paste(pv$item[i], n), paste(b$item, b$name))] }
  mirt(tr, mod, "gpcm", gpcm_mats = mats, pars = pri(pv, c("a1", "a2", "a3"), 1.5), quadpts = 13, verbose = FALSE, technical = list(NCYCLES = 200), TOL = 5e-3) }
heldS <- function(m, tr, cells, np = 17) { V <- coef(m, simplify = TRUE)$cov; V[upper.tri(V)] <- t(V)[upper.tri(V)]; G <- as.matrix(expand.grid(rep(list(seq(-5, 5, length.out = np)), 3))); P <- lapply(seq_len(ncol(tr)), function(j) probtrace(extract.item(m, j), G))
  LL <- matrix(-.5 * rowSums((G %*% solve(V)) * G), nrow(tr), nrow(G), byrow = TRUE); for (j in seq_len(ncol(tr))) { o <- which(!is.na(tr[, j])); LL[o, ] <- LL[o, ] + t(log(pmax(P[[j]], 1e-300))[, tr[o, j] + 1L]) }
  W <- softmax(LL); Q <- matrix(NA_real_, nrow(cells), K); for (j in seq_len(ncol(tr))) { z <- which(cells[, 2] == j); Q[z, ] <- W[cells[z, 1], ] %*% P[[j]] }; Q }
one <- function(tab) { f <- file.path(OUT, paste0(tab, ".rds")); if (file.exists(f)) return(NULL); t0 <- proc.time()[3]; d <- prep(tab); K <<- d$K; C <<- K - 1L; ERS <<- c(1, rep(0, K - 2), 1)
  ok <- PREP$full_K(d$train, K); s <- d$cells[, 2] %in% ok; ce <- d$cells[s, , drop = FALSE]; x <- d$x[s]; ce[, 2] <- match(ce[, 2], ok); tr <- d$train[, ok, drop = FALSE]; colnames(tr) <- paste0("v", seq_along(ok)); kp <- rowSums(!is.na(tr)) > 0; s <- kp[ce[, 1]]; ce <- ce[s, ]; x <- x[s]; ce[, 1] <- cumsum(kp)[ce[, 1]]; tr <- tr[kp, ]
  rm(d); gc(); m1 <- fit_gpcm(tr); M <- list(gpcm = m1, both = fit_both(tr, fit_2d(tr, "ers", m1), fit_2d(tr, "two", m1))); t1 <- proc.time()[3]; M$both_cor <- fit_bc(tr, M$both); t2 <- proc.time()[3]
  P <- list(gpcm = held(m1, tr, ce), both = held(M$both, tr, ce, 17), both_cor = heldS(M$both_cor, tr, ce)); chk <- max(abs(heldS(M$both, tr, ce) - P$both)); L <- sapply(P, lls, x = x); V <- coef(M$both_cor, simplify = TRUE)$cov
  r <- data.frame(table = tab, K, N = nrow(tr), J = ncol(tr), model = names(M), t(sapply(names(M), function(n) cmpv(L[, n], L[, "gpcm"], ce[, 1]))), t(sapply(names(M), function(n) cmpv(L[, n], L[, "both"], ce[, 1]))), t(sapply(names(M), function(n) if (n == "gpcm") c(omega_c = 0, omega_t = 0) else imv_by_item(x, ce[, 2], P$gpcm, P[[n]], K))), logLik = sapply(M, extract.mirt, "logLik"), conv = sapply(M, extract.mirt, "converged"), r13 = V[3, 1], r23 = V[3, 2], chk, fit_cor = t2 - t1, secs = proc.time()[3] - t0, row.names = NULL)
  saveRDS(r, f); message(sprintf("%s N=%d J=%d K=%d %.0fs r13=%.2f r23=%.2f", tab, nrow(tr), ncol(tr), K, r$secs[1], V[3, 1], V[3, 2])) }
n <- as.integer(commandArgs(TRUE)); tb <- if (length(n)) u$table[n] else rev(u$table)
invisible(mclapply(tb, function(t) tryCatch(one(t), error = function(e) message("!! ", t, ": ", conditionMessage(e))), mc.cores = 5, mc.preschedule = FALSE)); message("done")
