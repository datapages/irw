# Mixture GPCMs: C classes, thresholds (and optionally slopes) differ by class; theta ~ N(0,1) in each class. Starts from the fitted style model (class c = people at style level s_c).
source("code/omni_lib.R")
fit_mix <- function(tr, m1, me, nc = 2, slopes = FALSE, jit = 0) {
  J <- ncol(tr); inv <- if (slopes) "" else "slopes"; dn <- sprintf("mixture-%d", nc)
  pv <- multipleGroup(tr, 1, itemtype = "gpcm", dentype = dn, invariance = inv, pars = "values"); g <- unique(pv$group); lev <- if (nc == 2) c(-.8, .8) else c(-1.2, 0, 1.2)
  b <- coef(if (is.null(me)) m1 else me, simplify = FALSE)[seq_len(J)]
  for (h in seq_along(g)) for (j in seq_len(J)) { q <- b[[j]][1, ]; d <- c(0, q[paste0("d", 1:C)]); if ("a2" %in% names(q)) d <- d + q["a2"] * lev[h] * ERS; d <- d - d[1]
    i <- pv$group == g[h] & pv$item == colnames(tr)[j]; pv$value[i & pv$name == "a1"] <- q["a1"] * if (slopes) exp(rnorm(1, 0, jit)) else 1; for (k in 1:C) pv$value[i & pv$name == paste0("d", k)] <- d[k + 1] + rnorm(1, 0, jit) }
  pv <- pri(pv, "a1", 1.5); i <- pv$name %in% paste0("d", 1:C) & pv$est; pv$prior.type[i] <- "norm"; pv$prior_1[i] <- 0; pv$prior_2[i] <- 5
  multipleGroup(tr, 1, itemtype = "gpcm", dentype = dn, invariance = inv, pars = pv, quadpts = 31, verbose = FALSE, technical = list(NCYCLES = 500), TOL = 1e-3) }
held_mix <- function(m, tr, cells) {
  G <- matrix(seq(-5, 5, length.out = 101)); ng <- extract.mirt(m, "ngroups"); gl <- lapply(seq_len(ng), function(h) extract.group(m, h)); pp <- sapply(coef(m), function(x) x$GroupPars[1, "PI"]) ; if (min(pp) < 0 || abs(sum(pp) - 1) > 1e-6) pp <- exp(pp) / sum(exp(pp))
  P <- lapply(gl, function(q) lapply(seq_len(ncol(tr)), function(j) probtrace(extract.item(q, j), G)))
  LL <- do.call(cbind, lapply(seq_len(ng), function(h) { L <- matrix(dnorm(G[, 1], log = TRUE) + log(pp[h]), nrow(tr), nrow(G), byrow = TRUE); for (j in seq_len(ncol(tr))) { o <- which(!is.na(tr[, j])); L[o, ] <- L[o, ] + t(log(pmax(P[[h]][[j]], 1e-300))[, tr[o, j] + 1L]) }; L }))
  W <- softmax(LL); Q <- matrix(NA_real_, nrow(cells), K); for (j in seq_len(ncol(tr))) { r <- which(cells[, 2] == j); Q[r, ] <- W[cells[r, 1], ] %*% do.call(rbind, lapply(P, `[[`, j)) }
  list(Q = Q, pi = pp, mem = sapply(seq_len(ng), function(h) rowSums(W[, (h - 1) * nrow(G) + seq_len(nrow(G)), drop = FALSE]))) }
