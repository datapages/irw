# poly_ladder_implied_sim.R
#
# Calibration for poly_ladder_implied.R: is the GRM's lead over the GPCM on the
# adjacent-category dichotomizations a fact about the data, or something the
# estimation produces whichever model is true?
#
# Per table: fit the GPCM and the GRM to the real training cells. From each
# fitted model in turn (the generating model), simulate a full response matrix
# of the same size (theta ~ N(0, 1)), blank the cells that are missing in the
# real data, hold out the same cells as the real analysis, refit both models
# and score the held-out simulated responses on the same dichotomizations.
# If the GRM still beats the GPCM on adjacent pairs when the GPCM generated the
# data, the real-data result is an estimation effect.
#
# Output: poly_ladder_data/fits_implied_sim/<table>.rds (items: as in
# poly_ladder_implied.R plus dgm).   N_CORES=5 Rscript poly_ladder_implied_sim.R
IMPLIED_LIB_ONLY <- TRUE
source("poly_ladder_implied.R")
OUT <- "poly_ladder_data/fits_implied_sim"; dir.create(OUT, showWarnings = FALSE)
FITS <- MODELS[c("gpcm", "grm")]

one_sim <- function(tab) {
  d <- prep_table(tab, CACHE_DIR); keep <- full_K(d$train, d$K)
  tr <- d$train[, keep, drop = FALSE]
  set.seed(sum(utf8ToInt(tab)) + 2026L)
  in_keep <- d$cells[, 2] %in% keep
  cells <- cbind(d$cells[in_keep, 1], match(d$cells[in_keep, 2], keep))   # columns re-indexed to the kept items
  out <- list(); info <- list()
  for (dgm in names(FITS)) {
    gen <- tryCatch(FITS[[dgm]](tr), error = function(e) NULL); if (is.null(gen)) next
    sim <- simdata(model = gen, Theta = matrix(rnorm(nrow(tr))))
    x_all <- sim[cells]
    strain <- sim; strain[is.na(tr)] <- NA          # same missing and held-out cells as the real table
    keep2 <- full_K(strain, d$K); if (length(keep2) < 3) next
    PP <- list(); conv <- c()
    for (id in names(FITS)) {
      fit <- tryCatch(FITS[[id]](strain[, keep2, drop = FALSE]), error = function(e) NULL); if (is.null(fit)) next
      # mirt's default BFGS M-step can run off to a NaN log-likelihood while reporting convergence
      # (doustmohammadian_2017_fnlit, GRM on GRM-simulated data); refit that one with nlminb, else drop it.
      if (!is.finite(extract.mirt(fit, "logLik"))) {
        fit <- tryCatch(mirt(strain[, keep2, drop = FALSE], 1, c(gpcm = "gpcm", grm = "graded")[[id]], verbose = FALSE,
                             technical = TECH, optimizer = "nlminb"), error = function(e) NULL)
        if (is.null(fit) || !is.finite(extract.mirt(fit, "logLik"))) next
        message("  nlminb refit: ", tab, " dgm ", dgm, " fit ", id)
      }
      conv[id] <- extract.mirt(fit, "converged")
      PP[[paste0("ll_", id)]] <- held_out(fit, strain, cells, d$K, keep2)
      PP[[paste0("lli_", id)]] <- held_out_int(fit, strain, cells, d$K, keep2)
    }
    if (length(PP) < 4) next
    ok <- cells[, 2] %in% keep2 & Reduce(`&`, lapply(PP, complete.cases))
    item <- colnames(tr)[cells[, 2]]
    rows <- score_dich(x_all[ok], item[ok], lapply(PP, function(P) P[ok, , drop = FALSE]), d$K)
    out[[dgm]] <- cbind(table = tab, K = d$K, dgm = dgm, dplyr::bind_rows(rows))
    info[[dgm]] <- data.frame(table = tab, K = d$K, dgm = dgm, N = d$N, n_items = length(keep2), n_items_real = length(keep),
                              n_scored = sum(ok), conv_gpcm = conv[["gpcm"]], conv_grm = conv[["grm"]])
  }
  list(items = dplyr::bind_rows(out), info = dplyr::bind_rows(info))
}

todo <- readLines(Sys.getenv("TABLES", "poly_ladder_data/tables_decomp.txt"))
if (nzchar(Sys.getenv("ONLY"))) todo <- strsplit(Sys.getenv("ONLY"), ",")[[1]]
todo <- setdiff(todo, sub("\\.rds$", "", list.files(OUT, "\\.rds$")))
message(length(todo), " tables to do")
invisible(parallel::mclapply(todo, function(tab) {
  mk <- file.path(OUT, paste0(tab, ".started"))
  if (file.exists(mk) && Sys.getenv("IMPLIED_RETRY") != "1") { message("skip (died before): ", tab); return(NULL) }
  file.create(mk)
  r <- tryCatch(one_sim(tab), error = function(e) { message("!! ", tab, ": ", conditionMessage(e)); NULL })
  if (!is.null(r) && nrow(r$items)) { saveRDS(r, file.path(OUT, paste0(tab, ".rds"))); unlink(mk); message("done ", tab) }
  NULL
}, mc.cores = as.integer(Sys.getenv("N_CORES", "4")), mc.preschedule = FALSE))
message("implied sim done")
