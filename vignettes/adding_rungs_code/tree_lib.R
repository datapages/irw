# IRTrees as pseudo-items. Nodes: M midpoint or not (odd K, own trait); D upper vs lower side (theta); E how far out on that side (style; 'tree2' also lets theta in, separately by side).
source("code/omni_lib.R")
expand_tree <- function(X, K, type) { h <- K %/% 2; odd <- K %% 2 == 1; J <- ncol(X); up <- X > (K - 1) / 2; mid <- odd & X == (K - 1) / 2; lev <- ifelse(up, X - (K - h), h - 1 - X); lev[mid] <- NA
  D <- 1 * up; D[mid] <- NA; L <- list(D = D); if (type == "tree1") L$E <- lev else { L$U <- ifelse(up, lev, NA); L$L <- ifelse(!up, lev, NA) }; if (odd) L$M <- 1 * mid
  Y <- do.call(cbind, lapply(names(L), function(n) { y <- L[[n]]; colnames(y) <- paste0(n, seq_len(J)); y })); Y }
fit_tree <- function(X, K, type) { Y <- expand_tree(X, K, type); J <- ncol(X); odd <- K %% 2 == 1; ix <- function(p) match(paste0(p, 1:J), colnames(Y)); r <- function(p) { i <- ix(p); sprintf("%d-%d", min(i), max(i)) }
  s <- if (type == "tree1") sprintf("F1 = %s\nF2 = %s", r("D"), r("E")) else sprintf("F1 = %s\nF2 = %s", paste(r("D"), r("U"), r("L"), sep = ","), paste(r("U"), r("L"), sep = ",")); if (odd) s <- paste0(s, "\nF3 = ", r("M"))
  if (type == "tree1") s <- paste0(s, if (odd) "\nCOV = F1*F2*F3" else "\nCOV = F1*F2")
  it <- ifelse(apply(Y, 2, max, na.rm = TRUE) == 1, "2PL", "gpcm"); mod <- mirt.model(s); pv <- mirt(Y, mod, it, pars = "values")
  sg <- sign(eigen({ R <- cor(X, use = "pairwise"); R[is.na(R)] <- 0; R })$vectors[, 1]); jn <- as.integer(sub("^[A-Z]", "", pv$item)); nd <- substr(pv$item, 1, 1)
  i <- pv$name == "a1" & pv$est; pv$value[i] <- sg[jn[i]] * ifelse(nd[i] == "D", 1.2, ifelse(nd[i] == "U", .4, -.4)); i <- pv$name %in% c("a2", "a3") & pv$est; pv$value[i] <- .8
  mirt(Y, mod, it, pars = pri(pv, c("a1", "a2", "a3"), 1.5), quadpts = if (odd) 13 else 21, verbose = FALSE, technical = list(NCYCLES = 300), TOL = if (odd) 5e-3 else 1e-3) }
held_tree <- function(m, X, cells, K, type) { J <- ncol(X); h <- K %/% 2; odd <- K %% 2 == 1; nf <- extract.mirt(m, "nfact"); G <- as.matrix(expand.grid(rep(list(seq(-5, 5, length.out = if (nf == 3) 17 else 31)), nf))); S <- coef(m, simplify = TRUE)$cov; if (any(is.na(S))) S <- diag(nf); S[upper.tri(S)] <- t(S)[upper.tri(S)]
  nm <- extract.mirt(m, "itemnames"); tr <- function(n, j) probtrace(extract.item(m, match(paste0(n, j), nm)), G)
  P <- lapply(seq_len(J), function(j) { D <- tr("D", j)[, 2]; M <- if (odd) tr("M", j)[, 2] else 0; U <- if (type == "tree1") tr("E", j) else tr("U", j); L <- if (type == "tree1") U else tr("L", j); cbind((1 - M) * (1 - D) * L[, h:1], if (odd) M, (1 - M) * D * U) })
  stopifnot(max(abs(rowSums(P[[1]]) - 1)) < 1e-6); LL <- matrix(-.5 * rowSums((G %*% solve(S)) * G), nrow(X), nrow(G), byrow = TRUE)
  for (j in seq_len(J)) { o <- which(!is.na(X[, j])); LL[o, ] <- LL[o, ] + t(log(pmax(P[[j]], 1e-300))[, X[o, j] + 1L]) }; W <- softmax(LL); Q <- matrix(NA_real_, nrow(cells), K); for (j in seq_len(J)) { r <- which(cells[, 2] == j); Q[r, ] <- W[cells[r, 1], ] %*% P[[j]] }; Q }
fit_2style <- function(tr, me, MID) { J <- ncol(tr); mats <- replicate(J, cbind(0:C, ERS, MID), simplify = FALSE); mod <- mirt.model(sprintf("F1 = 1-%d\nF2 = 1-%d\nF3 = 1-%d", J, J, J)); pv <- mirt(tr, mod, "gpcm", gpcm_mats = mats, pars = "values"); g <- function(p) sapply(coef(me, simplify = FALSE)[seq_len(J)], function(x) x[1, p]); pv$value[pv$name == "a1"] <- g("a1"); pv$value[pv$name == "a2"] <- g("a2"); pv$value[pv$name == "a3"] <- .4
  mirt(tr, mod, "gpcm", gpcm_mats = mats, pars = pri(pv, c("a1", "a2", "a3"), 1.5), quadpts = 13, verbose = FALSE, technical = list(NCYCLES = 200), TOL = 5e-3) }
mkMID <- function(K) { C <- K - 1; E <- c(1, rep(0, K - 2), 1); r <- residuals(lm(as.numeric(abs(0:C - C / 2) < 1) ~ cbind(1, 0:C, E) - 1)); if (sum(r^2) < 1e-8) NULL else r / sqrt(sum(r^2)) * sqrt(sum((E - mean(E))^2)) }
