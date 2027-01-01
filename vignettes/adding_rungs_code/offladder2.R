# Second Sherlock job (kit job "offladder2"), prompted by an outside review. One output per unit; nothing depends on another unit.
# mix / tree / mid _s2 _s3: richer style models on the two extra holdouts (same split seeds as core2 / core3). alt _s2 _s3: binomial, GRM, nominal, GGUM there too.
# id_s1: omnibus split; second factor with four different anchor items, style free to correlate with theta, style loadings kept.
# sim: replicated simulations (truth known) asking whether style and a second factor are mistaken for each other.
Sys.setenv(OMP_NUM_THREADS = "1", OPENBLAS_NUM_THREADS = "1"); suppressPackageStartupMessages({library(parallel); library(bit64)})
source("code/tree_lib.R"); source("code/mix_lib.R"); source("code/word_lib.R"); eval(parse(text = hl), PREP)
e <- function(k, d) { v <- Sys.getenv(k, ""); if (nzchar(v)) v else d }; OUT <- "out"; dir.create(OUT, showWarnings = FALSE)
u <- read.csv("code/all_tables.csv"); u <- u[u$use & u$K >= 3, ]
w <- c(mix_s2 = .8, mix_s3 = .8, tree_s2 = .5, tree_s3 = .5, mid_s2 = .7, mid_s3 = .7, alt_s2 = .5, alt_s3 = .5, id_s1 = 1)
U <- merge(u[c("table", "K", "cells", "ctype", "size")], data.frame(part = names(w), w)); U <- U[!(grepl("^(tree|mid)", U$part) & U$K < 4), ]; U$cost <- U$cells^.73 * exp(.23 * U$K) * U$w
sg <- expand.grid(gen = c("none", "style", "second", "both", "stylecor", "classes"), J = c(6, 12, 30), N = c(400, 1500), rep = 1:25, stringsAsFactors = FALSE)
Z <- data.frame(table = with(sg, paste("sim", gen, J, N, rep, sep = "-")), K = 5, cells = sg$J * sg$N, ctype = "", size = "small", part = "sim", w = 1); Z$cost <- Z$cells^.73 * exp(.23 * 5)
U <- rbind(U, Z); U <- U[order(-U$cost, U$table, U$part), ]; U$key <- paste0(U$table, "__", U$part); stopifnot(!anyDuplicated(U$key))
if (e("COUNT", "") == "1") { cat(nrow(U), "\n"); quit() }
if (e("ONLY_N", "") != "") U <- U[U$table == "sim-both-6-400-1", ] else if (e("SMOKE", "") == "1") { s <- U[U$size == "small" & U$cells > 3000 & U$cells < 8000 & U$K == 5 & U$part != "sim" & grepl("Opinion/attitude", U$ctype), ]; U <- rbind(s[s$table == s$table[1], ], U[U$K == 3 & U$size == "small" & U$part %in% c("id_s1", "alt_s3"), ][1:2, ], U[grepl("-12-400-1$", U$table), ]) } else {
  TASK <- as.integer(e("TASK", "0")); NT <- as.integer(e("NTASKS", "1")); U <- U[seq_len(nrow(U)) %% NT == TASK %% NT, ] }   # split BEFORE dropping finished units
if (e("LIST", "") == "1") { writeLines(U$key); quit() }
U <- U[!file.exists(file.path(OUT, paste0(U$key, ".rds"))), ]

two <- function(tr, m1, anchor = 1, cor = FALSE, S = 0:C) { J <- ncol(tr); mats <- replicate(J, cbind(0:C, S), simplify = FALSE); f2 <- if (is.null(anchor)) seq_len(J) else setdiff(seq_len(J), anchor)
  mod <- mirt.model(paste0(sprintf("F1 = 1-%d\nF2 = %s", J, paste(f2, collapse = ",")), if (cor) "\nCOV = F1*F2" else "")); pv <- mirt(tr, mod, "gpcm", gpcm_mats = mats, pars = "values")
  pv$value[pv$name == "a1"] <- sapply(coef(m1, simplify = FALSE)[seq_len(J)], function(x) x[1, "a1"]); i <- pv$name == "a2" & pv$est; pv$value[i] <- if (is.null(anchor)) .5 else .4 * rep(c(1, -1), length.out = sum(i))
  mirt(tr, mod, "gpcm", gpcm_mats = mats, pars = pri(pv, c("a1", "a2"), 1.5), quadpts = 21, verbose = FALSE, technical = TECH, TOL = 1e-3) }
heldc <- function(m, tr, cells) { r <- coef(m, simplify = TRUE)$cov[2, 1]; g <- seq(-5, 5, length.out = 31); G <- as.matrix(expand.grid(g, g)); P <- lapply(seq_len(ncol(tr)), function(j) probtrace(extract.item(m, j), G))
  LL <- matrix(-.5 * rowSums((G %*% solve(matrix(c(1, r, r, 1), 2))) * G), nrow(tr), nrow(G), byrow = TRUE); for (j in seq_len(ncol(tr))) { o <- which(!is.na(tr[, j])); LL[o, ] <- LL[o, ] + t(log(pmax(P[[j]], 1e-300))[, tr[o, j] + 1L]) }
  W <- softmax(LL); Q <- matrix(NA_real_, nrow(cells), K); for (j in seq_len(ncol(tr))) { z <- which(cells[, 2] == j); Q[z, ] <- W[cells[z, 1], ] %*% P[[j]] }; Q }
simdat <- function(tab) { p <- strsplit(tab, "-")[[1]]; gen <- p[2]; J <- as.integer(p[3]); N <- as.integer(p[4]); set.seed(sum(utf8ToInt(tab) * seq_len(nchar(tab)))); K <<- 5L; C <<- 4L; ERS <<- c(1, 0, 0, 0, 1)
  th <- rnorm(N); s <- switch(gen, stylecor = .5 * th + sqrt(.75) * rnorm(N), classes = ifelse(runif(N) < .5, -1, 1), rnorm(N)); z <- rnorm(N); a <- runif(J, .5, 1.3); b <- if (gen %in% c("style", "both", "stylecor", "classes")) runif(J, .4, 1.2) else rep(0, J); cc <- if (gen %in% c("second", "both")) rep(c(0, .7), length.out = J) else rep(0, J)
  X <- sapply(seq_len(J), function(j) { st <- sort(rnorm(C, 0, .3) + seq(-1.5, 1.5, length.out = C)) + rnorm(1, 0, .6); draw(softmax(outer(a[j] * th + cc[j] * z, 0:C) - rep(c(0, cumsum(a[j] * st)), each = N) + outer(b[j] * s, ERS))) })
  ix <- as.matrix(expand.grid(row = seq_len(N), col = seq_len(J))); ce <- ix[sample(nrow(ix), round(.2 * nrow(ix))), ]; tr <- X; tr[ce] <- NA; list(K = 5L, train = tr, cells = ce, x = X[ce]) }

one <- function(i) { q <- U[i, ]; f <- file.path(OUT, paste0(q$key, ".rds")); st <- file.path(OUT, paste0(q$key, ".started")); if (file.exists(st) && e("OFFL_RETRY", "0") != "1") return(NULL); file.create(st); t0 <- proc.time()[3]; tab <- q$table; part <- sub("_.*", "", q$part); sp <- sub(".*_", "", q$part)
  if (sp %in% c("s2", "s3")) Sys.setenv(SPLIT_SEED = if (sp == "s2") "2002" else "3003") else Sys.unsetenv("SPLIT_SEED")
  d <- if (part == "sim") simdat(tab) else prep(tab); K <<- d$K; C <<- K - 1L; ERS <<- c(1, rep(0, K - 2), 1); set.seed(sum(utf8ToInt(tab))); len <- sqrt(sum((ERS - mean(ERS))^2)); z0 <- residuals(lm((0:C - C/2)^3 ~ I(0:C))); ZIG <- if (K >= 4) z0 / sqrt(sum(z0^2)) * len; MID <- if (K >= 5) mkMID(K)
  ok <- PREP$full_K(d$train, K); s <- d$cells[, 2] %in% ok; ce <- d$cells[s, , drop = FALSE]; x <- d$x[s]; ce[, 2] <- match(ce[, 2], ok); tr <- d$train[, ok, drop = FALSE]; colnames(tr) <- paste0("v", seq_along(ok)); kp <- rowSums(!is.na(tr)) > 0; s <- kp[ce[, 1]]; ce <- ce[s, ]; x <- x[s]; ce[, 1] <- cumsum(kp)[ce[, 1]]; tr <- tr[kp, ]; stopifnot(ncol(tr) >= 5); J <- ncol(tr)
  M <- list(); P <- list(); S <- c(); err <- character(); extra <- list(); bin <- NULL
  add <- function(n, fit, pred = function(m) held(m, tr, ce)) { t1 <- proc.time()[3]; r <- tryCatch({ m <- fit(); list(m = m, p = pred(m)) }, error = function(z) { err <<- c(err, paste0(n, ": ", conditionMessage(z))); NULL }); if (!is.null(r)) { M[[n]] <<- r$m; P[[n]] <<- r$p }; S[n] <<- proc.time()[3] - t1 }; h17 <- function(m) held(m, tr, ce, 17)
  mix1 <- function(n, g, sl) add(n, function() { f <- Filter(Negate(is.null), list(tryCatch(fit_mix(tr, M$gpcm, M$ers, g, sl), error = function(z) NULL), tryCatch(fit_mix(tr, M$gpcm, NULL, g, sl, .5), error = function(z) NULL))); f[[which.max(sapply(f, extract.mirt, "logLik"))]] }, function(m) { h <- held_mix(m, tr, ce); ex <- rowMeans(tr == 0 | tr == C, na.rm = TRUE); bin <<- c(bin, setNames(summary(lm(ex ~ h$mem[, -1]))$r.squared, n)); h$Q })
  add("gpcm", function() fit_gpcm(tr)); stopifnot(!is.null(M$gpcm)); add("ers", function() fit_2d(tr, "ers", M$gpcm))
  if (part == "alt") { add("binom_2pl", function() PREP$fit_binom(tr, K, PREP$make_items("central"), FALSE)); add("grm", function() PREP$fit_std(tr, "graded")); add("nominal", function() PREP$fit_nominal(tr)); if (grepl("Opinion/attitude", q$ctype) && q$size == "small") add("ggum", function() fit_ggum(tr, M$gpcm)) }
  if (part == "tree") for (ty in c("tree1", "tree2")) local({ y <- ty; add(y, function() fit_tree(tr, K, y), function(m) held_tree(m, tr, ce, K, y)) })
  if (part == "mid") { if (!is.null(MID)) add("style2", function() fit_2style(tr, M$ers, MID), h17); add("stylezig", function() fit_2style(tr, M$ers, ZIG), h17) }
  if (part == "mix") { mix1("thr2", 2, FALSE); mix1("all2", 2, TRUE); mix1("thr3", 3, FALSE) }
  if (part == "sim") { add("twofac", function() fit_2d(tr, "two", M$gpcm)); add("both", function() fit_both(tr, M$ers, M$twofac), h17); add("zig", function() fit_score(tr, ZIG, M$gpcm)); mix1("thr2", 2, FALSE) }
  if (part == "id") { a <- abs(coef(M$gpcm, simplify = TRUE)$items[, "a1"]); an <- c(first = 1, strong = unname(which.max(a)), weak = unname(which.min(a)), random = sample(2:J, 1)); for (n in names(an)) local({ m <- n; add(m, function() two(tr, M$gpcm, an[[m]])) })
    add("ers_cor", function() two(tr, M$gpcm, NULL, TRUE, ERS), function(m) heldc(m, tr, ce)); extra <- list(anchors = an, a = coef(M$ers, simplify = TRUE)$items[, c("a1", "a2")], r = if (!is.null(M$ers_cor)) coef(M$ers_cor, simplify = TRUE)$cov[2, 1]) }
  nm <- names(P); LL <- sapply(P, lls, x = x); id <- ce[, 1]; cm <- function(b) t(sapply(nm, function(n) cmpv(LL[, n], LL[, b], id))); om <- function(b) if (b %in% nm) t(sapply(nm, function(n) if (n == b) c(omega_c = 0, omega_t = 0) else imv_by_item(x, ce[, 2], P[[b]], P[[n]], K))) else matrix(NA, length(nm), 2, dimnames = list(NULL, c("omega_c", "omega_t")))
  ex <- function(w) sapply(nm, function(n) as.numeric(extract.mirt(M[[n]], w)))
  res <- data.frame(table = tab, part = q$part, K, N = nrow(tr), J, model = nm, cm("gpcm"), e = cm("ers"), om("gpcm"), b2 = om("binom_2pl"), acc = sapply(P, function(p) mean(max.col(p, "first") - 1L == x)), logscore = colMeans(LL), logLik = ex("logLik"), BIC = ex("BIC"), npar = ex("nest"), conv = ex("converged"), memext = if (is.null(bin)) NA else bin[nm], fit_secs = S[nm], secs = proc.time()[3] - t0, row.names = NULL)
  saveRDS(list(res = res, extra = extra, err = err, mirt = as.character(packageVersion("mirt"))), paste0(f, ".tmp")); file.rename(paste0(f, ".tmp"), f); unlink(st); message(sprintf("%s  N=%d J=%d K=%d %.0fs %s", q$key, nrow(tr), J, d$K, proc.time()[3] - t0, paste(err, collapse = "; "))); NULL }
message(nrow(U), " units to do"); invisible(mclapply(seq_len(nrow(U)), function(i) tryCatch(one(i), error = function(z) message("!! ", U$key[i], ": ", conditionMessage(z))), mc.cores = as.integer(e("N_CORES", "1")), mc.preschedule = FALSE)); message("done")
