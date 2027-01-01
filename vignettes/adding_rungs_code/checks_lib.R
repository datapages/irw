source("code/models.R")
nrm <- function(v) v / sqrt(sum(v^2)) * sqrt(1.2)          # same length as centred ERS scoring
MID <- nrm(c(0, 1, -2, 1, 0)); ZIG <- nrm(c(-1, 2, 0, -2, 1)) # both orthogonal to constant, linear and ERS scoring
fit_score <- function(tr, S, m1) {                          # GPCM + one factor with category scores S
  J <- ncol(tr); mats <- replicate(J, cbind(0:C, S), simplify = FALSE); mod <- mirt.model(sprintf("F1 = 1-%d\nF2 = 1-%d", J, J))
  pv <- mirt(tr, mod, "gpcm", gpcm_mats = mats, pars = "values")
  pv$value[pv$name == "a1"] <- sapply(coef(m1, simplify = FALSE)[seq_len(J)], function(x) x[1, "a1"]); pv$value[pv$name == "a2"] <- .5
  mirt(tr, mod, "gpcm", gpcm_mats = mats, pars = pri(pv, c("a1", "a2"), 1.5), quadpts = 21, verbose = FALSE, technical = TECH, TOL = 1e-3) }
fit_both <- function(tr, me, m2) {                          # two ordinary factors + ERS factor
  J <- ncol(tr); mats <- replicate(J, cbind(0:C, 0:C, ERS), simplify = FALSE)
  mod <- mirt.model(sprintf("F1 = 1-%d\nF2 = 2-%d\nF3 = 1-%d", J, J, J)); pv <- mirt(tr, mod, "gpcm", gpcm_mats = mats, pars = "values")
  g <- function(m, p) sapply(coef(m, simplify = FALSE)[seq_len(J)], function(x) x[1, p])
  pv$value[pv$name == "a1"] <- g(m2, "a1"); pv$value[pv$name == "a2"] <- g(m2, "a2"); pv$value[pv$name == "a3"] <- g(me, "a2")
  mirt(tr, mod, "gpcm", gpcm_mats = mats, pars = pri(pv, c("a1", "a2", "a3"), 1.5), quadpts = 13, verbose = FALSE, technical = list(NCYCLES = 200), TOL = 5e-3) }
lls <- function(P, x) log(pmax(P[cbind(seq_along(x), x + 1L)], 1e-12))
cmpv <- function(a, b, id) { v <- a - b; s <- tapply(v, id, sum); c(gain = 1000 * mean(v), se = 1000 * sd(s) * sqrt(length(s)) / length(v)) }
