# poly_ladder_tree_all.R
#
# The one-trait symmetric IRTree (poly_ladder_tree.R) on every current-pass
# table that poly_ladder_extra.R did not reach (that pass was capped at 175
# tables on 12-18). A tree-only copy of poly_ladder_extra.R: the sequential
# model is not refit here (poly_ladder_spurs.R has it on every table). The
# binomial 2PL, PCM, GPCM and GRM are refit with the main run's code, because
# the main run kept no held-out probabilities; the tree is scored against the
# binomial 2PL and the PCM, and pairwise against the GRM and GPCM, exactly as
# in poly_ladder_extra.R. Same training / held-out split (prep_table).
#
# Output: poly_ladder_data/fits_tree_all/<table>.rds, same layout as
# fits_extra/ (res, pairs, base_fits), tree rows only.
#   N_CORES=6 Rscript poly_ladder_tree_all.R     (TREE_RETRY=1 retries killed tables; ONLY=a,b)
source("poly_ladder_helpers.R"); source("poly_ladder_tree.R")
CACHE_DIR <- "poly_ladder_data/raw"; OUT <- "poly_ladder_data/fits_tree_all"
dir.create(OUT, showWarnings = FALSE)
CI <- make_items("central")
BASE_FITS  <- list(binom_2pl = function(tr, K) LADDER$binom_2pl$fit(tr, K, CI),
                   pcm = function(tr, K) LADDER$pcm$fit(tr, K, CI),
                   gpcm = function(tr, K) LADDER$gpcm$fit(tr, K, CI),
                   grm = function(tr, K) LADDER$grm$fit(tr, K, CI))
EXTRA_FITS <- list(tree = function(tr, K) fit_tree(tr, K))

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
  pairs <- dplyr::bind_rows(lapply(list(c("grm", "tree"), c("gpcm", "tree")), function(pr) {
    v <- sc(pr[1], pr[2]); if (is.null(v)) return(NULL)
    data.frame(table = tab, K = d$K, base = pr[1], enh = pr[2], imv_c = v[["imv_c"]], imv_t = v[["imv_t"]]) }))
  list(res = res, pairs = pairs, base_fits = dplyr::bind_rows(fits[names(BASE_FITS)]))
}

todo <- sub("\\.rds$", "", list.files("poly_ladder_data/fits", "\\.rds$"))
todo <- todo[!grepl("\\.err$", todo)]
todo <- setdiff(todo, sub("\\.rds$", "", list.files("poly_ladder_data/fits_extra", "\\.rds$")))   # tree already there
if (nzchar(Sys.getenv("ONLY"))) todo <- intersect(todo, strsplit(Sys.getenv("ONLY"), ",")[[1]])
# cheapest first (by the main run's time on the four base models), so a stop leaves the most tables done
cost <- vapply(todo, function(tab) { r <- readRDS(file.path("poly_ladder_data/fits", paste0(tab, ".rds")))$res
  sum(r$secs[r$model %in% c("binom_2pl", "pcm", "gpcm", "grm")], na.rm = TRUE) }, 0)
todo <- todo[order(cost)]
if (nzchar(Sys.getenv("ONLY_N"))) todo <- head(todo, as.integer(Sys.getenv("ONLY_N")))
# Slurm array: task TASK of NTASKS takes every NTASKS-th table of the cost-ordered list (balanced shares)
if (nzchar(Sys.getenv("NTASKS"))) todo <- todo[(seq_along(todo) - 1L) %% as.integer(Sys.getenv("NTASKS")) == as.integer(Sys.getenv("TASK"))]
# drop finished tables only after the split, so every array task sees the same list
todo <- setdiff(todo, sub("\\.rds$", "", list.files(OUT, "\\.rds$")))
message(length(todo), " tables to do")
invisible(parallel::mclapply(todo, function(tab) {
  mk <- file.path(OUT, paste0(tab, ".started"))   # left behind if the job is killed mid-table
  if (file.exists(mk) && Sys.getenv("TREE_RETRY") != "1") { message("skip (died before): ", tab); return(NULL) }
  file.create(mk)
  r <- tryCatch(one(tab), error = function(e) { message("!! ", tab, ": ", conditionMessage(e)); NULL })
  if (!is.null(r)) {
    saveRDS(r, file.path(OUT, paste0(tab, ".rds"))); unlink(mk)
    with(r$res, message(sprintf("%-40s K %d tree omega_t %.4f omega_c %.4f | conv %s | %.0fs tree, %.0fs base | cells %d/%d", tab, K, imv_t, imv_c,
                                converged, secs, sum(r$base_fits$secs), n_scored[1], n_scored_main[1])))
  }
  NULL
}, mc.cores = as.integer(Sys.getenv("N_CORES", "4")), mc.preschedule = FALSE))
message("tree all done")
