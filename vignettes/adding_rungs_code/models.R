# Models, generators and scoring for the four-way comparison.
# Holdout and EAP scoring follow poly_ladder_helpers.R (80% training cells; predictions on the held-out 20%).
suppressPackageStartupMessages(library(mirt))
K <- 5L; C <- K - 1L
ERS <- c(1, 0, 0, 0, 1)                       # extreme-category scoring
softmax <- function(z) { z <- z - apply(z, 1, max); e <- exp(z); e / rowSums(e) }
draw <- function(P) { u <- runif(nrow(P)); as.integer(rowSums(u > t(apply(P, 1, cumsum))[, -ncol(P), drop = FALSE])) }

# ---- generators: return N x J matrix 0..4 ----
gen_adj <- function(N, J, a, S = NULL, s = 0, a2 = rep(0, J), th = rnorm(N), th2 = rnorm(N)) {
  sapply(seq_len(J), function(j) {
    steps <- sort(rnorm(C, 0, .3) + seq(-1.5, 1.5, length.out = C)) + rnorm(1, 0, .6)
    eta <- outer(a[j] * th + a2[j] * th2, 0:C) - rep(c(0, cumsum(abs(a[j]) * steps)), each = N)
    if (!is.null(S)) eta <- eta + s * outer(S, ERS)
    draw(softmax(eta)) })
}
ggum_P <- function(th, a, b, tau) {           # Roberts, Donoghue & Laughlin (2000)
  M <- 2 * C + 1; ct <- c(0, cumsum(tau))
  z <- sapply(0:C, function(k) { x <- a * (k * (th - b) - ct[k + 1]); y <- a * ((M - k) * (th - b) - ct[k + 1])
    m <- pmax(x, y); m + log1p(exp(-abs(x - y))) })
  softmax(z)
}
gen_ggum <- function(N, J, loc) { th <- rnorm(N)
  sapply(seq_len(J), function(j) { tau <- -sort(runif(C, .4, 2.4), decreasing = TRUE)
    draw(ggum_P(th, runif(1, .9, 1.6), loc[j], tau)) }) }
GEN <- list(
  gpcm      = function(N, J) gen_adj(N, J, runif(J, .5, 1.3)),
  gpcm_rev  = function(N, J) gen_adj(N, J, runif(J, .5, 1.3) * rep(c(1, -1), length.out = J)),
  ers       = function(N, J) gen_adj(N, J, runif(J, .5, 1.3), S = rnorm(N), s = 1),
  ers_weak  = function(N, J) gen_adj(N, J, runif(J, .5, 1.3), S = rnorm(N), s = .5),
  twofac    = function(N, J) { f2 <- rep(c(0, 1), length.out = J); a <- runif(J, .5, 1.3); t1 <- rnorm(N); t2 <- .6 * t1 + .8 * rnorm(N)
                 gen_adj(N, J, a * (1 - f2), a2 = a * f2, th = t1, th2 = t2) },
  unf_mod   = function(N, J) gen_ggum(N, J, runif(J, -2, 2)),                     # many moderate items
  unf_ext   = function(N, J) gen_ggum(N, J, sample(c(-1, 1), J, TRUE) * runif(J, 3, 4)))  # dominance-like

# ---- fits ----
GQ <- 31; GTOL <- 1e-2
TECH <- list(NCYCLES = 500)
pri <- function(pv, nm, sd) { i <- pv$name %in% nm & pv$est; pv$prior.type[i] <- "norm"; pv$prior_1[i] <- 0; pv$prior_2[i] <- sd; pv }
fit_gpcm <- function(tr) { pv <- pri(mirt(tr, 1, "gpcm", pars = "values"), "a1", 1.5)
  mirt(tr, 1, "gpcm", pars = pv, verbose = FALSE, technical = TECH, TOL = 1e-3) }
fit_2d <- function(tr, kind, m1) {
  J <- ncol(tr); mats <- replicate(J, cbind(0:C, if (kind == "ers") ERS else 0:C), simplify = FALSE)
  mod <- mirt.model(sprintf("F1 = 1-%d\nF2 = %d-%d", J, if (kind == "ers") 1L else 2L, J))   # item 1 off F2 fixes rotation
  pv <- mirt(tr, mod, "gpcm", gpcm_mats = mats, pars = "values")
  a <- sapply(coef(m1, simplify = FALSE)[seq_len(J)], function(x) x[1, "a1"])
  pv$value[pv$name == "a1"] <- a
  i <- pv$name == "a2" & pv$est
  pv$value[i] <- if (kind == "ers") .5 else .4 * rep(c(1, -1), length.out = sum(i))
  mirt(tr, mod, "gpcm", gpcm_mats = mats, pars = pri(pv, c("a1", "a2"), 1.5), quadpts = 21, verbose = FALSE, technical = TECH, TOL = 1e-3)
}
fit_ggum <- function(tr, m1) {                # two starts for the locations; keep the better one
  J <- ncol(tr); a <- sapply(coef(m1, simplify = FALSE)[seq_len(J)], function(x) x[1, "a1"])
  pc <- { R <- cor(tr, use = "pairwise"); R[is.na(R)] <- 0; v <- eigen(R)$vectors[, 1]; v / max(abs(v)) }
  one <- function(b0) { pv <- mirt(tr, 1, "ggum", pars = "values")
    pv$value[pv$name == "b1"] <- b0; pv <- pri(pv, "b1", 2.5)
    i <- pv$name == "a1"; pv$value[i] <- 1; pv$prior.type[i] <- "lnorm"; pv$prior_1[i] <- 0; pv$prior_2[i] <- .5
    mirt(tr, 1, "ggum", pars = pv, quadpts = GQ, verbose = FALSE, technical = list(NCYCLES = 200), TOL = GTOL) }
  f <- lapply(list(sign(a) * 2.5, 2 * pc), function(b) tryCatch(one(b), error = function(e) NULL))
  f <- Filter(Negate(is.null), f); f[[which.max(sapply(f, extract.mirt, "logLik"))]]
}
# Held-out probabilities averaged over each person's posterior given their training responses.
# Do NOT use fscores(response.pattern=) here: for the two-factor gpcm_mats model its F2 does not match the fitted model.
held <- function(m, tr, cells, np = NULL) {
  D <- extract.mirt(m, "nfact"); G <- as.matrix(expand.grid(rep(list(seq(-5, 5, length.out = if (!is.null(np)) np else if (D > 1) 31 else 101)), D)))
  P <- lapply(seq_len(ncol(tr)), function(j) probtrace(extract.item(m, j), G))
  LL <- matrix(rowSums(dnorm(G, log = TRUE)), nrow(tr), nrow(G), byrow = TRUE)
  for (j in seq_len(ncol(tr))) { o <- which(!is.na(tr[, j])); LL[o, ] <- LL[o, ] + t(log(pmax(P[[j]], 1e-300))[, tr[o, j] + 1L]) }
  W <- softmax(LL); Q <- matrix(NA_real_, nrow(cells), K)
  for (j in seq_len(ncol(tr))) { r <- which(cells[, 2] == j); Q[r, ] <- W[cells[r, 1], ] %*% P[[j]] }
  Q }
# items whose expected score reverses by > .25 points inside the middle 90% of people
n_folded <- function(m, J) { g <- matrix(seq(-1.645, 1.645, length.out = 81))
  sum(sapply(seq_len(J), function(j) { e <- as.vector(probtrace(extract.item(m, j), g) %*% 0:C); min(max(e) - e[1], max(e) - e[81]) > .25 })) }

run_one <- function(gen, N, J, seed) {
  set.seed(seed); X <- GEN[[gen]](N, J); colnames(X) <- paste0("i", seq_len(J))
  ix <- as.matrix(expand.grid(row = seq_len(N), col = seq_len(J))); cells <- ix[sample(nrow(ix), .2 * nrow(ix)), ]
  tr <- X; tr[cells] <- NA
  ok <- which(apply(tr, 2, function(v) length(unique(na.omit(v))) == K))    # full_K() rule: items showing all K categories in training
  cells <- cells[cells[, 2] %in% ok, ]; cells[, 2] <- match(cells[, 2], ok); X <- X[, ok]; tr <- tr[, ok]; Jfit <- length(ok)
  x <- X[cells]; T <- list(); M <- list()
  tm <- function(n, e) { t0 <- proc.time()[3]; M[[n]] <<- tryCatch(e, error = function(err) { message(gen, " ", n, ": ", conditionMessage(err)); NULL }); T[[n]] <<- proc.time()[3] - t0 }
  tm("gpcm", fit_gpcm(tr)); tm("ers", fit_2d(tr, "ers", M$gpcm)); tm("twofac", fit_2d(tr, "two", M$gpcm)); tm("ggum", fit_ggum(tr, M$gpcm))
  L <- lapply(M, function(m) if (is.null(m)) NULL else log(pmax(held(m, tr, cells)[cbind(seq_along(x), x + 1L)], 1e-12)))
  do.call(rbind, lapply(names(M), function(n) { if (is.null(M[[n]])) return(NULL)
    d <- L[[n]] - L$gpcm; s <- tapply(d, factor(cells[, 1]), sum)            # person-clustered SE of the gain
    data.frame(gen, N, J, Jfit, seed, model = n, logscore = mean(L[[n]]), gain = mean(d), se = sd(s) * sqrt(length(s)) / length(d),
      conv = extract.mirt(M[[n]], "converged"), BIC = extract.mirt(M[[n]], "BIC"),
      folded = if (n == "ggum") n_folded(M[[n]], Jfit) else NA, secs = T[[n]]) }))
}
