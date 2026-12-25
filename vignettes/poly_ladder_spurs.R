# poly_ladder_spurs.R
#
# Extends the spur models that earlier passes fit only to subsets of tables to
# every table in the current pass, on the same training/held-out split as the
# main run (prep_table from the cached raw data). Fitters are ported from the
# earlier pipeline (binomial_model/src: scratch/grid_fill.R, scratch/grsm_compare.R,
# irw/poly_compare_multi_compute.R) with the main run's settings:
#   sa_*        one slope for all items (latent variance 1), shape modes as in fit_shape()
#   s_cnl       item slopes, shared nu and lambda
#   s_inu_cl    item slopes, item nu, shared lambda
#   grsm_cum    cumulative rating scale (mirt "grsm")
#   cmb_inu     item slopes, item Conway-Maxwell-binomial dispersion
#   binom_1pl_cll  binomial 1PL with a complementary log-log link
#   sequential  (only for tables the extra pass did not reach)
# Each model is scored against the binomial 2PL and the PCM, refitted here.
#
# Output: poly_ladder_data/fits_spurs/<table>.rds (skips tables already there;
# a .started marker left by a killed job makes the table skip unless SPUR_RETRY=1)
#   N_CORES=8 Rscript poly_ladder_spurs.R
source("poly_ladder_helpers.R")
CACHE_DIR <- "poly_ladder_data/raw"; OUT <- "poly_ladder_data/fits_spurs"
dir.create(OUT, showWarnings = FALSE)
CI <- make_items("central")
CI$binom_cmb <- createItem("binom_cmb", par = c(a = 1, b = 0, nu = 1), est = c(TRUE, TRUE, TRUE),
  P = function(par, Theta, ncat) {
    m <- ncat - 1L; k <- 0:m
    z <- outer(par[1] * Theta[, 1] - par[2], k) + rep(par[3] * lchoose(m, k), each = nrow(Theta))
    z <- z - apply(z, 1, max); e <- exp(z); pmax(e / rowSums(e), 1e-12)
  }, lbound = c(-Inf, -Inf, 0), ubound = c(Inf, Inf, 20), derivType = "central")
CI$binom_cll <- createItem("binom_cll", par = c(a = 1, b = 0), est = c(TRUE, TRUE),
  P = function(par, Theta, ncat) binom_P(1 - exp(-exp(par[1] * Theta[, 1] - par[2])), ncat),
  derivType = "central")

# Shape model with optional one slope for all items (latent variance stays 1).
fit_shape2 <- function(tr, K, nu, lam, shared_a) {
  ni <- ncol(tr)
  v <- mirt(tr, 1, itemtype = rep("binom_shape", ni), customItems = CI["binom_shape"], pars = "values")
  cons <- if (shared_a) list(v$parnum[v$name == "a"]) else list()
  for (p in c("nu", "lam")) {
    mode <- if (p == "nu") nu else lam
    if (p == "lam" && K == 3) mode <- "zero"
    idx <- which(v$name == p)
    if (mode == "zero") { v$value[idx] <- 0; v$est[idx] <- FALSE }
    if (mode == "common" && length(idx) > 1) cons[[length(cons) + 1]] <- v$parnum[idx]
  }
  mirt(tr, 1, itemtype = rep("binom_shape", ni), customItems = CI["binom_shape"], pars = v,
       constrain = if (length(cons)) cons else NULL, verbose = FALSE, technical = TECH)
}
fit_cll <- function(tr) {   # one slope, as for the binomial 1PL
  v <- mirt(tr, 1, itemtype = rep("binom_cll", ncol(tr)), customItems = CI["binom_cll"], pars = "values")
  mirt(tr, 1, itemtype = rep("binom_cll", ncol(tr)), customItems = CI["binom_cll"], pars = v,
       constrain = list(v$parnum[v$name == "a"]), verbose = FALSE, technical = TECH)
}

SPUR_FITS <- list(
  sa_cnu    = function(tr, K) fit_shape2(tr, K, "common", "zero",   TRUE),
  sa_cnl    = function(tr, K) fit_shape2(tr, K, "common", "common", TRUE),
  sa_inu    = function(tr, K) fit_shape2(tr, K, "item",   "zero",   TRUE),
  sa_inu_cl = function(tr, K) fit_shape2(tr, K, "item",   "common", TRUE),
  sa_inl    = function(tr, K) fit_shape2(tr, K, "item",   "item",   TRUE),
  s_cnl     = function(tr, K) fit_shape2(tr, K, "common", "common", FALSE),
  s_inu_cl  = function(tr, K) fit_shape2(tr, K, "item",   "common", FALSE),
  grsm_cum  = function(tr, K) mirt(tr, 1, itemtype = "grsm", verbose = FALSE, technical = TECH),
  cmb_inu   = function(tr, K) mirt(tr, 1, itemtype = rep("binom_cmb", ncol(tr)), customItems = CI["binom_cmb"],
                                   verbose = FALSE, technical = TECH),
  binom_1pl_cll = function(tr, K) fit_cll(tr),
  sequential = function(tr, K) fit_std(tr, "sequential"))
BASE_FITS <- list(binom_2pl = function(tr, K) LADDER$binom_2pl$fit(tr, K, CI),
                  pcm = function(tr, K) LADDER$pcm$fit(tr, K, CI))
have_seq <- sub("\\.rds$", "", list.files("poly_ladder_data/fits_extra", "\\.rds$"))

one <- function(tab) {
  main <- readRDS(file.path("poly_ladder_data/fits", paste0(tab, ".rds")))$res
  d <- prep_table(tab, CACHE_DIR); keep <- full_K(d$train, d$K)
  tr <- d$train[, keep, drop = FALSE]
  ids <- names(SPUR_FITS); if (tab %in% have_seq) ids <- setdiff(ids, "sequential")
  probs <- list(); fits <- list()
  for (id in c(names(BASE_FITS), ids)) {
    f <- if (id %in% names(BASE_FITS)) BASE_FITS[[id]] else SPUR_FITS[[id]]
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
  res <- dplyr::bind_rows(lapply(ids, function(id) {
    vb <- sc("binom_2pl", id); vp <- sc("pcm", id)
    cbind(fits[[id]], data.frame(table = tab, K = d$K, n_scored = sum(ok), n_scored_main = main$n_scored[1],
      imv_c = if (is.null(vb)) NA else vb[["imv_c"]], imv_t = if (is.null(vb)) NA else vb[["imv_t"]],
      imv_c_pcm = if (is.null(vp)) NA else vp[["imv_c"]], imv_t_pcm = if (is.null(vp)) NA else vp[["imv_t"]]))
  }))
  list(res = res, base_fits = dplyr::bind_rows(fits[names(BASE_FITS)]))
}

todo <- sub("\\.rds$", "", list.files("poly_ladder_data/fits", "\\.rds$"))
todo <- todo[!grepl("\\.err$", todo)]
todo <- setdiff(todo, sub("\\.rds$", "", list.files(OUT, "\\.rds$")))
if (nzchar(Sys.getenv("ONLY_N"))) todo <- head(todo, as.integer(Sys.getenv("ONLY_N")))
message(length(todo), " tables to do")
invisible(parallel::mclapply(todo, function(tab) {
  mk <- file.path(OUT, paste0(tab, ".started"))
  if (file.exists(mk) && Sys.getenv("SPUR_RETRY") != "1") { message("skip (died before): ", tab); return(NULL) }
  file.create(mk)
  r <- tryCatch(one(tab), error = function(e) { message("!! ", tab, ": ", conditionMessage(e)); NULL })
  if (!is.null(r)) {
    saveRDS(r, file.path(OUT, paste0(tab, ".rds"))); unlink(mk)
    message(sprintf("%-40s %d models, %.0fs, cells %d/%d", tab, nrow(r$res), sum(r$res$secs, na.rm = TRUE),
                    r$res$n_scored[1], r$res$n_scored_main[1]))
  }
  NULL
}, mc.cores = as.integer(Sys.getenv("N_CORES", "8")), mc.preschedule = FALSE))
