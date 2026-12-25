# poly_ladder_tree.R
#
# Symmetric IRTree with one latent trait (Tutz 2025, ch. 9; Böckenholt 2017),
# as a mirt custom item. Categories 0..K-1 are split into a lower (disagree)
# half L = 0..h-1, an upper (agree) half U = K-h..K-1 and, for odd K, a middle
# category h, with h = floor(K/2).
#   odd K:  P(middle)           = logistic(c)            (no theta: the midpoint
#                                                          as a non-position)
#   all K:  P(U | not middle)   = logistic(a (theta - b0))
#           within U and within L: graded response model on h categories,
#           P(u >= s) = logistic(a (theta - t_s)), s = 1..h-1, thresholds ordered
#           (first threshold plus log increments).
# Parameters per item: a, b0, h-1 thresholds per side, and c for odd K, which
# is K in all, as for the GRM and GPCM. The model differs from them only in
# how the categories are split.

tree_P <- function(par, Theta, ncat) {
  th <- Theta[, 1]; K <- ncat; h <- K %/% 2; odd <- K %% 2 == 1
  a <- par[1]; b0 <- par[2]; i <- 3
  grm_block <- function(start, logd) {           # h category probabilities
    if (h == 1) return(matrix(1, length(th), 1))
    t <- start + c(0, cumsum(exp(logd)))
    cum <- cbind(1, plogis(outer(th, t, function(x, y) a * (x - y))), 0)
    cum[, 1:h, drop = FALSE] - cum[, 2:(h + 1), drop = FALSE]
  }
  nU <- h - 1
  if (h > 1) {
    pL <- grm_block(par[i], par[i + seq_len(nU - 1)]); i <- i + nU
    pU <- grm_block(par[i], par[i + seq_len(nU - 1)]); i <- i + nU
  } else { pL <- pU <- matrix(1, length(th), 1) }
  pm <- if (odd) plogis(par[i]) else 0
  pu <- plogis(a * (th - b0))
  P <- cbind((1 - pm) * (1 - pu) * pL, if (odd) rep(pm, length(th)), (1 - pm) * pu * pU)
  P <- pmax(P, 1e-12); P / rowSums(P)
}

tree_par <- function(K) {
  h <- K %/% 2; odd <- K %% 2 == 1
  side <- function(s) if (h > 1) setNames(c(-1, rep(0, h - 2)), paste0(s, c("t1", if (h > 2) paste0("ld", 2:(h - 1))))) else NULL
  c(a = 1, b0 = 0, side("L"), side("U"), if (odd) c(c = -1))
}

make_tree_item <- function(K, deriv = "central") {
  p <- tree_par(K)
  createItem(paste0("tree", K), par = p, est = rep(TRUE, length(p)),
             P = function(par, Theta, ncat) tree_P(par, Theta, ncat),
             lbound = c(-5, rep(-Inf, length(p) - 1)), ubound = c(10, rep(Inf, length(p) - 1)),
             derivType = deriv)
}

fit_tree <- function(tr, K) {
  nm <- paste0("tree", K)
  ci <- setNames(list(make_tree_item(K)), nm)
  mirt(tr, 1, itemtype = rep(nm, ncol(tr)), customItems = ci, verbose = FALSE,
       technical = modifyList(TECH, list(NCYCLES = as.integer(Sys.getenv("TREE_NCYCLES", "500")))))
}
