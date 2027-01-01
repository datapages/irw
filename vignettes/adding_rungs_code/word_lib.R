source("code/checks_lib.R")
# Wording (acquiescence) factor: every item, in its raw direction, gets the SAME loading. Identified only if trait loadings have both signs.
eqload <- function(pv, nm) list(pv$parnum[pv$name == nm & pv$est])
fit_word <- function(tr, m1) { J <- ncol(tr); mats <- replicate(J, cbind(0:C, 0:C), simplify = FALSE); mod <- mirt.model(sprintf("F1 = 1-%d\nF2 = 1-%d", J, J))
  pv <- mirt(tr, mod, "gpcm", gpcm_mats = mats, pars = "values"); pv$value[pv$name == "a1"] <- sapply(coef(m1, simplify = FALSE)[seq_len(J)], function(x) x[1, "a1"]); pv$value[pv$name == "a2"] <- .3
  mirt(tr, mod, "gpcm", gpcm_mats = mats, pars = pri(pv, "a1", 1.5), constrain = eqload(pv, "a2"), quadpts = 21, verbose = FALSE, technical = TECH, TOL = 1e-3) }
fit_ers_word <- function(tr, me, mw) { J <- ncol(tr); mats <- replicate(J, cbind(0:C, 0:C, ERS), simplify = FALSE); mod <- mirt.model(sprintf("F1 = 1-%d\nF2 = 1-%d\nF3 = 1-%d", J, J, J))
  pv <- mirt(tr, mod, "gpcm", gpcm_mats = mats, pars = "values"); g <- function(m, p) sapply(coef(m, simplify = FALSE)[seq_len(J)], function(x) x[1, p])
  pv$value[pv$name == "a1"] <- g(mw, "a1"); pv$value[pv$name == "a2"] <- g(mw, "a2"); pv$value[pv$name == "a3"] <- g(me, "a2")
  mirt(tr, mod, "gpcm", gpcm_mats = mats, pars = pri(pv, c("a1", "a3"), 1.5), constrain = eqload(pv, "a2"), quadpts = 13, verbose = FALSE, technical = list(NCYCLES = 200), TOL = 5e-3) }
