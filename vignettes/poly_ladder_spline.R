# poly_ladder_spline.R
#
# The binomial model with a nonparametric (monotone spline) link, on every
# current-pass table. Ported from the binomial paper's 434-table run
# (binomial-model repo, src/irw/poly_compare_multi_compute.R, "np_spline"), with
# the same definition:
#   X_ij ~ Binomial(K - 1, f_j(theta_i)),  f_j smooth and non-decreasing,
# fit item by item with scam (monotone-increasing P-spline, bs = "mpi", binomial
# family) at each person's EAP theta from the GPCM fitted to the training
# cells. It is a two-stage fit, not a joint likelihood, so there is no logLik,
# AIC or BIC. Held-out predictions put the same EAP theta through f_j.
#
# Scored like the other side-pass models: against the binomial 2PL and the PCM,
# and pairwise against the GPCM and the GRM, all four refit here with the main
# run's code on the same training / held-out split (prep_table). An item whose
# spline fit fails has no predictions and its cells drop out of every score.
#
# Output: poly_ladder_data/fits_spline/<table>.rds (res, pairs, base_fits)
#   N_CORES=6 Rscript poly_ladder_spline.R     (SPLINE_RETRY=1 retries killed tables; ONLY=a,b)
source("poly_ladder_helpers.R")
suppressPackageStartupMessages(library(scam))

# Item-by-item monotone spline fits at fixed theta. tr: N x J (0..K-1, NA).
fit_spline <- function(tr, theta, K) lapply(seq_len(ncol(tr)), function(j) {
  o <- which(!is.na(tr[, j]))
  df <- data.frame(X = as.integer(tr[o, j]), th = theta[o])
  tryCatch(scam(cbind(X, K - 1L - X) ~ s(th, bs = "mpi"), data = df, family = binomial()), error = function(e) NULL)
})
spline_p <- function(fit, th) pmin(pmax(as.numeric(predict(fit, newdata = data.frame(th = th), type = "response")), 1e-10), 1 - 1e-10)
# Held-out category probabilities (cells x K); cols of `cells` index the columns of tr via keep.
spline_held_out <- function(fits, theta, cells, K, keep) {
  P <- matrix(NA_real_, nrow(cells), K)
  for (jj in seq_along(keep)) {
    r <- which(cells[, 2] == keep[jj]); if (!length(r) || is.null(fits[[jj]])) next
    p <- tryCatch(spline_p(fits[[jj]], theta[cells[r, 1]]), error = function(e) NULL); if (is.null(p)) next
    P[r, ] <- outer(p, 0:(K - 1L), function(p, k) dbinom(k, K - 1L, p))
  }
  P
}

if (!exists("SPLINE_LIB_ONLY")) {
CACHE_DIR <- "poly_ladder_data/raw"; OUT <- "poly_ladder_data/fits_spline"
dir.create(OUT, showWarnings = FALSE)
CI <- make_items("central")
BASE_FITS <- list(binom_2pl = function(tr, K) LADDER$binom_2pl$fit(tr, K, CI),
                  pcm = function(tr, K) LADDER$pcm$fit(tr, K, CI),
                  gpcm = function(tr, K) LADDER$gpcm$fit(tr, K, CI),
                  grm = function(tr, K) LADDER$grm$fit(tr, K, CI))

one <- function(tab) {
  main <- readRDS(file.path("poly_ladder_data/fits", paste0(tab, ".rds")))$res
  d <- prep_table(tab, CACHE_DIR); keep <- full_K(d$train, d$K)
  tr <- d$train[, keep, drop = FALSE]
  probs <- list(); fits <- list(); theta <- NULL
  for (id in names(BASE_FITS)) {
    t0 <- Sys.time()
    m <- tryCatch(BASE_FITS[[id]](tr, d$K), error = function(e) e)
    secs <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    if (inherits(m, "error")) { fits[[id]] <- data.frame(model = id, error = conditionMessage(m), secs = secs); next }
    P <- tryCatch(held_out(m, d$train, d$cells, d$K, keep), error = function(e) NULL)
    if (!is.null(P)) probs[[id]] <- P
    if (id == "gpcm") theta <- fscores(m, response.pattern = tr, method = "EAP")[, 1]
    fits[[id]] <- data.frame(model = id, error = NA_character_, secs = secs,
                             converged = extract.mirt(m, "converged"), logLik = extract.mirt(m, "logLik"),
                             npar = extract.mirt(m, "nest"), AIC = extract.mirt(m, "AIC"), BIC = extract.mirt(m, "BIC"))
  }
  if (is.null(theta)) stop("GPCM failed; no theta for the spline")
  t0 <- Sys.time()
  sf <- fit_spline(tr, theta, d$K)
  probs$np_spline <- spline_held_out(sf, theta, d$cells, d$K, keep)
  secs <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  n_fail <- sum(vapply(sf, is.null, TRUE))
  if (n_fail == length(sf)) stop("spline failed on every item")
  ok <- d$cells[, 2] %in% keep & Reduce(`&`, lapply(probs, complete.cases))
  sc <- function(b, e) if (all(c(b, e) %in% names(probs)))
    imv_by_item(d$x[ok], d$item[ok], probs[[b]][ok, , drop = FALSE], probs[[e]][ok, , drop = FALSE], d$K) else NULL
  vb <- sc("binom_2pl", "np_spline"); vp <- sc("pcm", "np_spline")
  res <- data.frame(model = "np_spline", error = NA_character_, secs = secs, n_items = length(sf), n_item_fail = n_fail,
                    edf = sum(vapply(sf, function(f) if (is.null(f)) NA_real_ else sum(f$edf), 0), na.rm = TRUE),
                    table = tab, K = d$K, n_scored = sum(ok), n_scored_main = main$n_scored[1],
                    log_score = log_score(d$x[ok], probs$np_spline[ok, , drop = FALSE]),
                    imv_c = if (is.null(vb)) NA else vb[["imv_c"]], imv_t = if (is.null(vb)) NA else vb[["imv_t"]],
                    imv_c_pcm = if (is.null(vp)) NA else vp[["imv_c"]], imv_t_pcm = if (is.null(vp)) NA else vp[["imv_t"]])
  pairs <- dplyr::bind_rows(lapply(list(c("gpcm", "np_spline"), c("grm", "np_spline"), c("binom_2pl", "gpcm")), function(pr) {
    v <- sc(pr[1], pr[2]); if (is.null(v)) return(NULL)
    data.frame(table = tab, K = d$K, base = pr[1], enh = pr[2], imv_c = v[["imv_c"]], imv_t = v[["imv_t"]]) }))
  list(res = res, pairs = pairs, base_fits = dplyr::bind_rows(fits))
}

todo <- sub("\\.rds$", "", list.files("poly_ladder_data/fits", "\\.rds$"))
todo <- todo[!grepl("\\.err$", todo)]
todo <- setdiff(todo, sub("\\.rds$", "", list.files(OUT, "\\.rds$")))
if (nzchar(Sys.getenv("ONLY"))) todo <- intersect(todo, strsplit(Sys.getenv("ONLY"), ",")[[1]])
if (nzchar(Sys.getenv("ONLY_N"))) todo <- head(todo, as.integer(Sys.getenv("ONLY_N")))
message(length(todo), " tables to do")
invisible(parallel::mclapply(todo, function(tab) {
  mk <- file.path(OUT, paste0(tab, ".started"))   # left behind if the job is killed mid-table
  if (file.exists(mk) && Sys.getenv("SPLINE_RETRY") != "1") { message("skip (died before): ", tab); return(NULL) }
  file.create(mk)
  r <- tryCatch(one(tab), error = function(e) { message("!! ", tab, ": ", conditionMessage(e)); NULL })
  if (!is.null(r)) {
    saveRDS(r, file.path(OUT, paste0(tab, ".rds"))); unlink(mk)
    with(r$res, message(sprintf("%-40s K %d spline omega_t %.4f omega_c %.4f vs binom 2PL | failed items %d/%d | %.0fs spline, %.0fs base | cells %d/%d",
                                tab, K, imv_t, imv_c, n_item_fail, n_items, secs, sum(r$base_fits$secs), n_scored[1], n_scored_main[1])))
  }
  NULL
}, mc.cores = as.integer(Sys.getenv("N_CORES", "4")), mc.preschedule = FALSE))
message("spline done")
}
