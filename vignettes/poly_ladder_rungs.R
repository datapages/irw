# poly_ladder_rungs.R
#
# Queue item 6 (compute_queue_2026-12-20.md; oneoff/poly-ladder/future_rungs.md):
# four more rungs, fit with the vignette's own data prep and scoring.
#
#   nom_r2   Nominal model with the category slopes restricted to a linear plus
#            a quadratic contrast (Thissen & Steinberg 1986): slope of category
#            k is a k + nu q2(k). nu = 0 is the GPCM. Tables with K >= 4 (at
#            K = 3 it is the full nominal model).
#   nom_r3   The same plus a cubic contrast, lam q3(k). Tables with K >= 5 (at
#            K = 4 it is the full nominal model).
#   seq_rsm  Sequential rating-scale model (Hemker, van der Ark & Sijtsma 2001):
#            P(pass step k | reached it) = logistic(a theta + c_i + t_k), one
#            location c_i per item, steps t_k and slope a shared across items.
#   seq_eqa  Sequential model with one slope shared across items (mirt's
#            "sequential" with an equality constraint), free steps per item.
#
# nom_r2, nom_r3 and seq_rsm are custom mirt items (hand-rolled); their
# simulation recovery check is poly_ladder_rungs_sim.R. Start values come from
# the nested built-in fit (GPCM for nom_r2, nom_r2 for nom_r3, seq_eqa for
# seq_rsm).
#
# The main run saved no held-out probabilities, so the comparison models
# (binomial 2PL, PCM, RSM, GPCM, nominal, sequential) are refit here.
#
# Output: poly_ladder_data/fits_rungs/<table>.rds (res, pairs, base_fits; same
# layout as fits_extra/ and fits_spline/).
#   N_CORES=3 Rscript poly_ladder_rungs.R      ONLY=a,b  ONLY_N=5  RUNGS_RETRY=1
source("poly_ladder_helpers.R")
RUNG_TECH <- modifyList(TECH, list(NCYCLES = as.integer(Sys.getenv("RUNGS_NCYCLES", "1000"))))

# ---- rank-reduced nominal ---------------------------------------------------
# par: a, nu, lam, d1..d_{K-1}  (d0 = 0).  z_k = (a k + nu q2_k + lam q3_k) theta + d_k
nomr_P <- function(par, Theta, ncat) {
  Q <- QC[[ncat]]
  ak <- par[1] * (0:(ncat - 1L)) + par[2] * Q[, 1] + par[3] * Q[, 2]
  z <- outer(Theta[, 1], ak) + rep(c(0, par[4:(ncat + 2L)]), each = nrow(Theta))
  z <- z - apply(z, 1, max)
  e <- exp(z)
  pmax(e / rowSums(e), 1e-12)
}
make_nomr_item <- function(K, deriv = "central") {
  p <- c(a = 1, nu = 0, lam = 0, setNames(rep(0, K - 1L), paste0("d", seq_len(K - 1L))))
  createItem(paste0("nomr", K), par = p, est = rep(TRUE, length(p)), P = nomr_P,
             lbound = c(-Inf, -30, -30, rep(-Inf, K - 1L)), ubound = c(Inf, 30, 30, rep(Inf, K - 1L)), derivType = deriv)
}
# rank 2: lam fixed at 0; rank 3: lam free. `from` is a fitted GPCM (a1, d1..) or a fitted nom_r2.
fit_nomr <- function(tr, K, rank, from = NULL, optimizer = NULL) {
  nm <- paste0("nomr", K); ci <- setNames(list(make_nomr_item(K)), nm)
  v <- mirt(tr, 1, itemtype = rep(nm, ncol(tr)), customItems = ci, pars = "values")
  if (!is.null(from)) {
    f <- mod2values(from)
    for (it in colnames(tr)) {
      src <- f[f$item == it, ]
      get <- function(n) { x <- src$value[src$name == n]; if (length(x)) x else NA }
      a <- if ("a1" %in% src$name) get("a1") else get("a")
      set <- c(a = a, nu = if ("nu" %in% src$name) get("nu") else 0, sapply(paste0("d", seq_len(K - 1L)), get))
      for (n in names(set)) if (is.finite(set[[n]])) v$value[v$item == it & v$name == n] <- set[[n]]
    }
  }
  if (rank < 3) v$est[v$name == "lam"] <- FALSE
  args <- list(tr, 1, itemtype = rep(nm, ncol(tr)), customItems = ci, pars = v, verbose = FALSE, technical = RUNG_TECH)
  if (!is.null(optimizer)) args$optimizer <- optimizer
  do.call(mirt, args)
}

# ---- sequential rating-scale model -------------------------------------------
# par: a, c, t2..t_{K-1}  (t1 = 0).  P(pass step k | reached) = logistic(a theta + c + t_k)
seqr_P <- function(par, Theta, ncat) {
  d <- par[2] + c(0, par[-(1:2)])
  g <- plogis(outer(par[1] * Theta[, 1], d, "+"))            # N x (K - 1) step probabilities
  P <- matrix(0, nrow(Theta), ncat); reach <- rep(1, nrow(Theta))
  for (k in seq_len(ncat - 1L)) { P[, k] <- reach * (1 - g[, k]); reach <- reach * g[, k] }
  P[, ncat] <- reach
  pmax(P, 1e-12)
}
make_seqr_item <- function(K, deriv = "central") {
  p <- c(a = 1, c = 0, if (K > 2) setNames(rep(0, K - 2L), paste0("t", 2:(K - 1L))))
  createItem(paste0("seqr", K), par = p, est = rep(TRUE, length(p)), P = seqr_P, derivType = deriv)
}
# shared = TRUE: the rating-scale model (a and every t_k equal across items).
# shared = FALSE: the unrestricted sequential model, used only by the recovery check.
# `from` is a fitted mirt "sequential" model (a1, d1..d_{K-1}).
fit_seqr <- function(tr, K, from = NULL, shared = TRUE, optimizer = NULL) {
  nm <- paste0("seqr", K); ci <- setNames(list(make_seqr_item(K)), nm)
  v <- mirt(tr, 1, itemtype = rep(nm, ncol(tr)), customItems = ci, pars = "values")
  tn <- if (K > 2) paste0("t", 2:(K - 1L)) else character(0)
  if (!is.null(from)) {
    f <- mod2values(from)
    D <- t(sapply(colnames(tr), function(it) sapply(paste0("d", seq_len(K - 1L)), function(n) f$value[f$item == it & f$name == n])))
    D <- matrix(D, nrow = ncol(tr)); a <- sapply(colnames(tr), function(it) f$value[f$item == it & f$name == "a1"])
    steps <- D - D[, 1]
    if (shared) { a[] <- mean(a); steps <- matrix(colMeans(steps), nrow(D), ncol(D), byrow = TRUE) }
    for (j in seq_len(ncol(tr))) {
      it <- colnames(tr)[j]
      v$value[v$item == it & v$name == "a"] <- a[j]; v$value[v$item == it & v$name == "c"] <- D[j, 1]
      for (k in seq_along(tn)) v$value[v$item == it & v$name == tn[k]] <- steps[j, k + 1L]
    }
  }
  cons <- if (shared) lapply(c("a", tn), function(n) v$parnum[v$name == n]) else NULL
  args <- list(tr, 1, itemtype = rep(nm, ncol(tr)), customItems = ci, pars = v, constrain = cons, verbose = FALSE, technical = RUNG_TECH)
  if (!is.null(optimizer)) args$optimizer <- optimizer
  do.call(mirt, args)
}

# mirt can end at a NaN log-likelihood while reporting convergence; refit with nlminb.
finite_or_nlminb <- function(fit, refit) {
  m <- tryCatch(fit(), error = function(e) e)
  if (!inherits(m, "error") && is.finite(extract.mirt(m, "logLik"))) return(m)
  m2 <- tryCatch(refit(), error = function(e) e)
  if (!inherits(m2, "error") && is.finite(extract.mirt(m2, "logLik"))) { attr(m2, "nlminb") <- TRUE; return(m2) }
  if (inherits(m, "error")) m else simpleError("log-likelihood not finite (BFGS and nlminb)")
}

if (!exists("RUNGS_LIB_ONLY")) {
CACHE_DIR <- "poly_ladder_data/raw"; OUT <- "poly_ladder_data/fits_rungs"
dir.create(OUT, showWarnings = FALSE)
CI <- make_items("central")
BASE <- c("binom_2pl", "pcm", "rsm", "gpcm", "nominal", "sequential")
PAIRS_R <- list(c("gpcm", "nom_r2"), c("nom_r2", "nom_r3"), c("nom_r2", "nominal"), c("nom_r3", "nominal"), c("gpcm", "nominal"),
                c("seq_rsm", "seq_eqa"), c("seq_eqa", "sequential"), c("rsm", "seq_rsm"), c("pcm", "seq_eqa"), c("gpcm", "sequential"))

one <- function(tab) {
  main <- readRDS(file.path("poly_ladder_data/fits", paste0(tab, ".rds")))$res
  d <- prep_table(tab, CACHE_DIR); keep <- full_K(d$train, d$K); K <- d$K
  tr <- d$train[, keep, drop = FALSE]
  mods <- list(); rows <- list(); probs <- list()
  run <- function(id, f) {
    t0 <- Sys.time(); m <- tryCatch(f(), error = function(e) e)
    secs <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    if (inherits(m, "error")) { rows[[id]] <<- data.frame(model = id, error = conditionMessage(m), secs = secs); return(invisible()) }
    P <- tryCatch(held_out(m, d$train, d$cells, K, keep), error = function(e) NULL)
    if (!is.null(P)) probs[[id]] <<- P
    mods[[id]] <<- m
    rows[[id]] <<- data.frame(model = id, error = NA_character_, secs = secs, converged = extract.mirt(m, "converged"),
                              logLik = extract.mirt(m, "logLik"), npar = extract.mirt(m, "nest"),
                              AIC = extract.mirt(m, "AIC"), BIC = extract.mirt(m, "BIC"), nlminb = isTRUE(attr(m, "nlminb")))
  }
  for (id in BASE) run(id, function() if (id == "sequential") fit_std(tr, "sequential") else LADDER[[id]]$fit(tr, K, CI))
  run("seq_eqa", function() fit_std(tr, "sequential", shared_a = TRUE))
  run("seq_rsm", function() finite_or_nlminb(function() fit_seqr(tr, K, from = mods$seq_eqa),
                                              function() fit_seqr(tr, K, from = mods$seq_eqa, optimizer = "nlminb")))
  if (K >= 4) run("nom_r2", function() finite_or_nlminb(function() fit_nomr(tr, K, 2, from = mods$gpcm),
                                                         function() fit_nomr(tr, K, 2, from = mods$gpcm, optimizer = "nlminb")))
  if (K >= 5) run("nom_r3", function() finite_or_nlminb(function() fit_nomr(tr, K, 3, from = if (is.null(mods$nom_r2)) mods$gpcm else mods$nom_r2),
                                                         function() fit_nomr(tr, K, 3, from = mods$gpcm, optimizer = "nlminb")))
  ok <- d$cells[, 2] %in% keep & Reduce(`&`, lapply(probs, complete.cases))
  sc <- function(b, e) if (all(c(b, e) %in% names(probs)))
    imv_by_item(d$x[ok], d$item[ok], probs[[b]][ok, , drop = FALSE], probs[[e]][ok, , drop = FALSE], K) else NULL
  all_rows <- dplyr::bind_rows(lapply(names(rows), function(id) {
    r <- rows[[id]]; r$table <- tab; r$K <- K; r$n_scored <- sum(ok); r$n_scored_main <- main$n_scored[1]
    if (id %in% names(probs)) {
      r$log_score <- log_score(d$x[ok], probs[[id]][ok, , drop = FALSE])
      vb <- sc("binom_2pl", id); vp <- sc("pcm", id)
      if (!is.null(vb)) { r$imv_c <- vb[["imv_c"]]; r$imv_t <- vb[["imv_t"]] }
      if (!is.null(vp)) { r$imv_c_pcm <- vp[["imv_c"]]; r$imv_t_pcm <- vp[["imv_t"]] }
    }
    r }))
  pairs <- dplyr::bind_rows(lapply(PAIRS_R, function(pr) {
    v <- sc(pr[1], pr[2]); if (is.null(v)) return(NULL)
    data.frame(table = tab, K = K, base = pr[1], enh = pr[2], imv_c = v[["imv_c"]], imv_t = v[["imv_t"]]) }))
  rung <- all_rows$model %in% c("seq_eqa", "seq_rsm", "nom_r2", "nom_r3")
  list(res = all_rows[rung, ], pairs = pairs, base_fits = all_rows[!rung, ])
}

todo <- sub("\\.rds$", "", list.files("poly_ladder_data/fits", "\\.rds$"))
todo <- todo[!grepl("\\.err$", todo)]
# cheapest first, by the main run's time for the comparison models
cost <- vapply(todo, function(tab) {
  r <- readRDS(file.path("poly_ladder_data/fits", paste0(tab, ".rds")))$res
  sum(r$secs[r$model %in% c(BASE, "s_inl")], na.rm = TRUE) }, 0)
todo <- todo[order(cost)]
if (nzchar(Sys.getenv("NTASKS"))) todo <- todo[(seq_along(todo) - 1L) %% as.integer(Sys.getenv("NTASKS")) == as.integer(Sys.getenv("TASK"))]
todo <- setdiff(todo, sub("\\.rds$", "", list.files(OUT, "\\.rds$")))
if (nzchar(Sys.getenv("ONLY"))) todo <- intersect(todo, strsplit(Sys.getenv("ONLY"), ",")[[1]])
if (nzchar(Sys.getenv("ONLY_N"))) todo <- head(todo, as.integer(Sys.getenv("ONLY_N")))
message(length(todo), " tables to do")
invisible(parallel::mclapply(todo, function(tab) {
  mk <- file.path(OUT, paste0(tab, ".started"))   # left behind if the job is killed mid-table
  if (file.exists(mk) && Sys.getenv("RUNGS_RETRY") != "1") { message("skip (died before): ", tab); return(NULL) }
  file.create(mk)
  r <- tryCatch(one(tab), error = function(e) { message("!! ", tab, ": ", conditionMessage(e)); NULL })
  if (!is.null(r)) {
    saveRDS(r, file.path(OUT, paste0(tab, ".rds"))); unlink(mk)
    message(sprintf("%-40s K %d | %s | base %.0fs", tab, r$res$K[1],
                    paste(sprintf("%s %.0fs%s", r$res$model, r$res$secs, ifelse(is.na(r$res$error), "", " ERR")), collapse = ", "),
                    sum(r$base_fits$secs)))
  }
  NULL
}, mc.cores = as.integer(Sys.getenv("N_CORES", "3")), mc.preschedule = FALSE))
message("rungs done")
}
