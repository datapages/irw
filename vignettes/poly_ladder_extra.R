# poly_ladder_extra.R
#
# Extra models from Tutz's taxonomy (Ben, 12-17), fitted in a separate pass on
# the same training/held-out split as the main run (prep_table from the cached
# raw data): the sequential model (mirt "sequential") and the one-trait
# symmetric IRTree (poly_ladder_tree.R). Each is scored against the binomial
# 2PL and the PCM, and pairwise against the GRM and GPCM, all refitted here
# with the main run's code. Training-fit logLik, npar, AIC and BIC are kept
# (same categorical likelihood as the main run's models).
#
# Output: poly_ladder_data/fits_extra/<table>.rds  (skips tables already there)
source("poly_ladder_helpers.R"); source("poly_ladder_tree.R")
CACHE_DIR <- "poly_ladder_data/raw"; OUT <- "poly_ladder_data/fits_extra"
dir.create(OUT, showWarnings = FALSE)
CI <- make_items("central")
EXTRA_FITS <- list(sequential = function(tr, K) fit_std(tr, "sequential"),
                   tree       = function(tr, K) fit_tree(tr, K))
BASE_FITS  <- list(binom_2pl = function(tr, K) LADDER$binom_2pl$fit(tr, K, CI),
                   pcm = function(tr, K) LADDER$pcm$fit(tr, K, CI),
                   gpcm = function(tr, K) LADDER$gpcm$fit(tr, K, CI),
                   grm = function(tr, K) LADDER$grm$fit(tr, K, CI))

one <- function(tab) {
  main <- readRDS(file.path("poly_ladder_data/fits", paste0(tab, ".rds")))$res
  d <- prep_table(tab, CACHE_DIR); keep <- full_K(d$train, d$K)
  tr <- d$train[, keep, drop = FALSE]
  probs <- list(); fits <- list()
  for (id in c(names(BASE_FITS), names(EXTRA_FITS))) {
    f <- if (id %in% names(BASE_FITS)) BASE_FITS[[id]] else EXTRA_FITS[[id]]
    t0 <- Sys.time()
    m <- tryCatch(f(tr, d$K), error = function(e) e)
    secs <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    if (inherits(m, "error")) { fits[[id]] <- data.frame(model = id, error = conditionMessage(m), secs = secs); next }
    P <- tryCatch(held_out(m, d$train, d$cells, d$K, keep), error = function(e) NULL)
    if (!is.null(P)) probs[[id]] <- P
    fits[[id]] <- data.frame(model = id, error = NA_character_, secs = secs,
                             converged = extract.mirt(m, "converged"), logLik = extract.mirt(m, "logLik"),
                             npar = extract.mirt(m, "nest"), AIC = extract.mirt(m, "AIC"), BIC = extract.mirt(m, "BIC"))
  }
  ok <- d$cells[, 2] %in% keep & Reduce(`&`, lapply(probs, complete.cases))
  sc <- function(b, e) if (all(c(b, e) %in% names(probs)))
    imv_by_item(d$x[ok], d$item[ok], probs[[b]][ok, , drop = FALSE], probs[[e]][ok, , drop = FALSE], d$K) else NULL
  res <- dplyr::bind_rows(lapply(names(EXTRA_FITS), function(id) {
    vb <- sc("binom_2pl", id); vp <- sc("pcm", id)
    cbind(fits[[id]], data.frame(table = tab, K = d$K, n_scored = sum(ok), n_scored_main = main$n_scored[1],
      imv_c = if (is.null(vb)) NA else vb[["imv_c"]], imv_t = if (is.null(vb)) NA else vb[["imv_t"]],
      imv_c_pcm = if (is.null(vp)) NA else vp[["imv_c"]], imv_t_pcm = if (is.null(vp)) NA else vp[["imv_t"]]))
  }))
  pairs <- dplyr::bind_rows(lapply(list(c("grm", "sequential"), c("gpcm", "sequential"), c("grm", "tree"), c("gpcm", "tree"), c("sequential", "tree")), function(pr) {
    v <- sc(pr[1], pr[2]); if (is.null(v)) return(NULL)
    data.frame(table = tab, K = d$K, base = pr[1], enh = pr[2], imv_c = v[["imv_c"]], imv_t = v[["imv_t"]]) }))
  list(res = res, pairs = pairs, base_fits = dplyr::bind_rows(fits[names(BASE_FITS)]))
}

todo <- sub("\\.rds$", "", list.files("poly_ladder_data/fits", "\\.rds$"))
todo <- todo[!grepl("\\.err$", todo)]
todo <- setdiff(todo, sub("\\.rds$", "", list.files(OUT, "\\.rds$")))
if (nzchar(Sys.getenv("ONLY_N"))) todo <- head(todo, as.integer(Sys.getenv("ONLY_N")))
if (nzchar(Sys.getenv("ONLY"))) todo <- intersect(todo, strsplit(Sys.getenv("ONLY"), ",")[[1]])
message(length(todo), " tables to do")
N_CORES <- as.integer(Sys.getenv("N_CORES", "3"))
invisible(parallel::mclapply(todo, function(tab) {
  r <- tryCatch(one(tab), error = function(e) { message("!! ", tab, ": ", conditionMessage(e)); NULL })
  if (!is.null(r)) {
    saveRDS(r, file.path(OUT, paste0(tab, ".rds")))
    with(r$res, message(sprintf("%-40s seq omega_t %.4f | tree omega_t %.4f | cells %d/%d", tab, imv_t[model == "sequential"], imv_t[model == "tree"], n_scored[1], n_scored_main[1])))
  }
  NULL
}, mc.cores = N_CORES, mc.preschedule = FALSE))
