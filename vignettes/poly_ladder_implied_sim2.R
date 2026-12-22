# poly_ladder_implied_sim2.R
#
# Queue item 5 (compute_queue_2026-12-20.md): poly_ladder_implied_sim.R with the
# sequential and the nominal model as generating models, and all four models
# (GPCM, GRM, sequential, nominal) refit to each simulated table. It asks
# whether any model's lead on "its own" dichotomizations is an estimation
# effect: if the sequential model wins the sequential splits when the nominal
# model generated the data, that lead is not evidence about the data.
#
# Per table: fit the generating model to the real training cells, simulate a
# response matrix of the same size (theta ~ N(0, 1)), blank the cells missing
# in the real data, hold out the same cells, refit the four models and score
# the held-out simulated responses on the same dichotomizations.
#
# DGMS=gpcm,grm adds the other two generating models with the same four fits
# (poly_ladder_implied_sim.R refit only the GPCM and the GRM); a table file
# that already has a generating model is not redone for it.
#
# Output: poly_ladder_data/fits_implied_sim2/<table>.rds (items: as in
# poly_ladder_implied.R plus dgm; columns ll_<model>, lli_<model>).
#   N_CORES=3 Rscript poly_ladder_implied_sim2.R
IMPLIED_LIB_ONLY <- TRUE
source("poly_ladder_implied.R")
OUT <- "poly_ladder_data/fits_implied_sim2"; dir.create(OUT, showWarnings = FALSE)
DGMS <- strsplit(Sys.getenv("DGMS", "sequential,nominal"), ",")[[1]]
TYPE <- c(gpcm = "gpcm", grm = "graded", sequential = "sequential", nominal = "nominal")

# mirt's default BFGS M-step can end at a NaN log-likelihood while reporting
# convergence; refit with nlminb when that happens (as in poly_ladder_implied_sim.R).
fit_nlminb <- function(id, tr) {
  if (id != "nominal") return(mirt(tr, 1, TYPE[[id]], verbose = FALSE, technical = TECH, optimizer = "nlminb"))
  pv <- mirt(tr, 1, "nominal", pars = "values")
  pv$value[pv$name == "a1"] <- 1; pv$est[pv$name == "a1"] <- FALSE
  for (it in unique(pv$item[pv$item != "GROUP"])) {
    ak <- which(pv$item == it & grepl("^ak\\d+$", pv$name))
    pv$est[ak[which.max(as.integer(sub("^ak", "", pv$name[ak])))]] <- TRUE
  }
  mirt(tr, 1, "nominal", pars = pv, verbose = FALSE, technical = TECH, optimizer = "nlminb")
}
fit_safe <- function(id, tr, what) {
  fit <- tryCatch(MODELS[[id]](tr), error = function(e) NULL)
  if (!is.null(fit) && is.finite(extract.mirt(fit, "logLik"))) return(list(fit = fit, opt = "BFGS"))
  fit <- tryCatch(fit_nlminb(id, tr), error = function(e) NULL)
  if (is.null(fit) || !is.finite(extract.mirt(fit, "logLik"))) return(NULL)
  message("  nlminb refit: ", what, " ", id)
  list(fit = fit, opt = "nlminb")
}

one_sim <- function(tab, dgms) {
  d <- prep_table(tab, CACHE_DIR); keep <- full_K(d$train, d$K)
  tr <- d$train[, keep, drop = FALSE]
  in_keep <- d$cells[, 2] %in% keep
  cells <- cbind(d$cells[in_keep, 1], match(d$cells[in_keep, 2], keep))   # columns re-indexed to the kept items
  out <- list(); info <- list()
  for (dgm in dgms) {
    set.seed(sum(utf8ToInt(tab)) + 2026L + match(dgm, names(TYPE)))
    t0 <- Sys.time()
    gen <- fit_safe(dgm, tr, paste(tab, "generating")); if (is.null(gen)) next
    sim <- simdata(model = gen$fit, Theta = matrix(rnorm(nrow(tr))))
    x_all <- sim[cells]
    strain <- sim; strain[is.na(tr)] <- NA          # same missing and held-out cells as the real table
    keep2 <- full_K(strain, d$K); if (length(keep2) < 3) next
    PP <- list(); conv <- c(); opt <- c()
    for (id in names(MODELS)) {
      f <- fit_safe(id, strain[, keep2, drop = FALSE], paste(tab, "dgm", dgm, "fit")); if (is.null(f)) next
      conv[id] <- extract.mirt(f$fit, "converged"); opt[id] <- f$opt
      PP[[paste0("ll_", id)]] <- held_out(f$fit, strain, cells, d$K, keep2)
      PP[[paste0("lli_", id)]] <- held_out_int(f$fit, strain, cells, d$K, keep2)
    }
    if (length(PP) < 2 * length(MODELS)) { message("  incomplete: ", tab, " dgm ", dgm); next }
    ok <- cells[, 2] %in% keep2 & Reduce(`&`, lapply(PP, complete.cases))
    item <- colnames(tr)[cells[, 2]]
    rows <- score_dich(x_all[ok], item[ok], lapply(PP, function(P) P[ok, , drop = FALSE]), d$K)
    out[[dgm]] <- cbind(table = tab, K = d$K, dgm = dgm, dplyr::bind_rows(rows))
    info[[dgm]] <- data.frame(table = tab, K = d$K, dgm = dgm, N = d$N, n_items = length(keep2), n_items_real = length(keep),
                              n_scored = sum(ok), gen_converged = extract.mirt(gen$fit, "converged"), gen_optimizer = gen$opt,
                              as.list(setNames(conv, paste0("conv_", names(conv)))),
                              n_nlminb = sum(opt == "nlminb"),
                              secs = as.numeric(difftime(Sys.time(), t0, units = "secs")))
  }
  list(items = dplyr::bind_rows(out), info = dplyr::bind_rows(info))
}

todo <- readLines(Sys.getenv("TABLES", "poly_ladder_data/tables_decomp.txt"))
if (nzchar(Sys.getenv("ONLY"))) todo <- strsplit(Sys.getenv("ONLY"), ",")[[1]]
# cheapest first, by the four real-data fits in fits_implied/
cost <- vapply(todo, function(tab) {
  f <- file.path("poly_ladder_data/fits_implied", paste0(tab, ".rds"))
  if (file.exists(f)) sum(readRDS(f)$info$secs, na.rm = TRUE) else Inf }, 0)
todo <- todo[order(cost)]
if (nzchar(Sys.getenv("ONLY_N"))) todo <- head(todo, as.integer(Sys.getenv("ONLY_N")))
message(length(todo), " tables listed; generating models: ", paste(DGMS, collapse = ", "))
invisible(parallel::mclapply(todo, function(tab) {
  f <- file.path(OUT, paste0(tab, ".rds")); mk <- file.path(OUT, paste0(tab, ".started"))
  old <- if (file.exists(f)) readRDS(f) else NULL
  dgms <- setdiff(DGMS, unique(old$info$dgm)); if (!length(dgms)) return(NULL)
  if (file.exists(mk) && Sys.getenv("IMPLIED_RETRY") != "1") { message("skip (died before): ", tab); return(NULL) }
  file.create(mk)
  r <- tryCatch(one_sim(tab, dgms), error = function(e) { message("!! ", tab, ": ", conditionMessage(e)); NULL })
  if (!is.null(r) && nrow(r$items)) {
    if (!is.null(old)) r <- list(items = dplyr::bind_rows(old$items, r$items), info = dplyr::bind_rows(old$info, r$info))
    saveRDS(r, f)
    if (all(dgms %in% r$info$dgm)) unlink(mk)
    message("done ", tab, " (", paste(unique(r$info$dgm), collapse = ", "), "; ", round(sum(r$info$secs)), "s)")
  }
  NULL
}, mc.cores = as.integer(Sys.getenv("N_CORES", "3")), mc.preschedule = FALSE))
message("implied sim2 done")
