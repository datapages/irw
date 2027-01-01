# Omnibus data prep (same items, people and held-out cells), then GPCM / style / second factor / both / zigzag.
source("code/checks_lib.R"); source("code/imv_items.R")
PREP <- new.env(parent = globalenv()); hl <- readLines("../poly_ladder_helpers.R")
suppressPackageStartupMessages({library(dplyr); library(irw); library(arrow)}); eval(parse(text = hl[1:(grep("^full_K", hl) - 1)]), PREP)
prep <- function(tab) PREP$prep_table(tab, "../poly-ladder/raw")
fit4 <- function(train, cells, x, K, models = c("ers","twofac","both","zig")) {
  K <<- K; C <<- K - 1L; ERS <<- c(1, rep(0, K - 2), 1); len <- sqrt(sum((ERS - mean(ERS))^2)); z <- residuals(lm((0:C - C/2)^3 ~ I(0:C))); ZIG <- z / sqrt(sum(z^2)) * len
  ok <- which(apply(train, 2, function(v) length(unique(na.omit(v))) == K)); s <- cells[, 2] %in% ok; cells <- cells[s, ]; x <- x[s]; cells[, 2] <- match(cells[, 2], ok); tr <- train[, ok]; colnames(tr) <- paste0("v", seq_along(ok))
  kp <- rowSums(!is.na(tr)) > 0; s <- kp[cells[, 1]]; cells <- cells[s, ]; x <- x[s]; cells[, 1] <- cumsum(kp)[cells[, 1]]; tr <- tr[kp, ]
  M <- list(gpcm = fit_gpcm(tr)); M$ers <- fit_2d(tr, "ers", M$gpcm); M$twofac <- fit_2d(tr, "two", M$gpcm)
  if ("both" %in% models) M$both <- fit_both(tr, M$ers, M$twofac); if ("zig" %in% models) M$zig <- tryCatch(fit_score(tr, ZIG, M$gpcm), error = function(e) NULL)
  P <- lapply(names(M), function(n) held(M[[n]], tr, cells, if (n == "both") 17)); names(P) <- names(M); L <- sapply(P, lls, x = x)
  data.frame(model = names(M), K, N = nrow(tr), J = ncol(tr), n = length(x), t(sapply(names(M), function(n) cmpv(L[, n], L[, "gpcm"], cells[, 1]))), t(sapply(names(M), function(n) if (n == "gpcm") c(omega_c = 0, omega_t = 0) else imv_by_item(x, cells[, 2], P$gpcm, P[[n]], K))),
    acc = sapply(P, function(p) mean(max.col(p, "first") - 1L == x)), conv = sapply(M, extract.mirt, "converged"), row.names = NULL) }
