# poly_ladder_compute.R
#
# Fits the polytomous ladder (poly_ladder_helpers.R: LADDER) to each table:
# every model on the same 80% training cells, scored on the same 20% held-out
# cells. One RDS per table in OUT_DIR; tables already there are skipped.
#
# Per table and model: convergence, seconds, logLik, parameter count,
# AIC / BIC / SABIC (training fit); held-out log score; omega_c / omega_t
# against the binomial 2PL and against the PCM. Optionally (FITSTATS=1, tables
# with at most FITSTATS_MAX_J fitted items) C2 / RMSEA / CFI and the share of
# items with S-X2 p < .05, from the training fit with 5-fold multiple
# imputation of the held-out cells (see fit_stats()).
#
# Environment:
#   TABLES        file with one table per line (required)
#   OUT_DIR       per-table results (default poly_ladder_data/fits)
#   CACHE_DIR     raw-data cache (default poly_ladder_data/raw)
#   N_CORES       tables fitted in parallel (default 1)
#   TASK, NTASKS  this task's share of TABLES (Slurm array: TASK = array index)
#   SHAPE_DERIV   derivType for the custom items (default central: same logLik as
#                 Richardson on the smoke-test table, about 5x faster)
#   CHECK_K4      1 = also fit s_inl at K = 4 (where it equals the GPCM) to check that identity
#   FITSTATS, FITSTATS_MAX_J, FITSTATS_TABLES (file: limit C2 / S-X2 to these tables)
#
# Usage: TABLES=poly_ladder_data/tables_pilot.txt Rscript poly_ladder_compute.R

Sys.setenv(OMP_NUM_THREADS = "1", OPENBLAS_NUM_THREADS = "1")
args_file <- function() { a <- grep("^--file=", commandArgs(FALSE), value = TRUE); sub("^--file=", "", a[1]) }
here <- dirname(normalizePath(args_file()))
source(file.path(here, "poly_ladder_helpers.R"))
suppressPackageStartupMessages(library(parallel))

env <- function(k, d) { v <- Sys.getenv(k, ""); if (nzchar(v)) v else d }
TABLES    <- readLines(env("TABLES", stop("set TABLES")))
OUT_DIR   <- env("OUT_DIR", file.path(here, "poly_ladder_data/fits"))
CACHE_DIR <- env("CACHE_DIR", file.path(here, "poly_ladder_data/raw"))
N_CORES   <- as.integer(env("N_CORES", "1"))
TASK      <- as.integer(env("TASK", "0")); NTASKS <- as.integer(env("NTASKS", "1"))
DERIV     <- env("SHAPE_DERIV", "central")
CHECK_K4  <- env("CHECK_K4", "0") == "1"
FITSTATS  <- env("FITSTATS", "0") == "1"
FS_MAX_J  <- as.integer(env("FITSTATS_MAX_J", "30"))
FS_LIST   <- env("FITSTATS_TABLES", "")   # optional: only these tables get C2 / S-X2
FS_TABS   <- if (nzchar(FS_LIST)) readLines(FS_LIST) else NULL
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

tabs <- TABLES[seq_along(TABLES) %% NTASKS == TASK %% NTASKS]
CI <- make_items(DERIV)

fit_stats <- function(m) {
  out <- c(C2 = NA, C2_df = NA, C2_p = NA, RMSEA = NA, CFI = NA, sx2_misfit = NA, secs_fitstats = NA)
  t0 <- Sys.time()
  c2 <- tryCatch(M2(m, type = "C2", impute = 5, calcNull = TRUE), error = function(e) NULL)
  if (!is.null(c2)) {
    g <- function(n) if (n %in% names(c2)) c2[[n]][1] else NA
    out[c("C2", "C2_df", "C2_p", "RMSEA", "CFI")] <- c(g("M2"), g("df"), g("p"), g("RMSEA"), g("CFI"))
  }
  # S-X2 needs complete data and mirt 1.46 has switched off itemfit()'s own
  # imputation, so impute by hand: 5 times, draw plausible thetas, fill the
  # held-out (NA) training cells from the model, evaluate the model on the
  # completed data at the training estimates (TOL = NaN: no re-estimation), and
  # take the share of items with S-X2 p < .05; average the 5 shares.
  sx <- withCallingHandlers(tryCatch({
    sv <- mod2values(m)
    it <- extract.mirt(m, "itemtype")
    mean(vapply(1:5, function(i) {
      th <- fscores(m, plausible.draws = 1, method = "EAP")
      full <- imputeMissing(m, th)
      mi <- mirt(full, 1, itemtype = it, customItems = CI, pars = sv, TOL = NaN, verbose = FALSE)
      mean(itemfit(mi, fit_stats = "S_X2")$p.S_X2 < .05, na.rm = TRUE)
    }, numeric(1)))
  }, error = function(e) NA),
  warning = function(w) if (grepl("Imputing too much", conditionMessage(w))) invokeRestart("muffleWarning"))
  out["sx2_misfit"] <- sx
  out["secs_fitstats"] <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  out
}

one <- function(tab) {
  f <- file.path(OUT_DIR, paste0(tab, ".rds"))
  if (file.exists(f)) return(invisible(NULL))
  # A table whose fit was killed from outside (out of memory) leaves a
  # .started marker and no result. After two such starts, record it as failed
  # instead of trying it a third time.
  st <- file.path(OUT_DIR, paste0(tab, ".started"))
  n_started <- if (file.exists(st)) length(readLines(st)) else 0L
  if (n_started >= 2) stop("killed twice before finishing (probably out of memory); skipped")
  cat(format(Sys.time()), "\n", file = st, append = TRUE)
  t_tab <- Sys.time()
  d <- prep_table(tab, CACHE_DIR)
  keep <- full_K(d$train, d$K)
  tr <- d$train[, keep, drop = FALSE]
  if (length(keep) < 3) stop("fewer than 3 items show all K categories in training")
  ids <- names(LADDER)
  if (d$K == 4 && !CHECK_K4) ids <- setdiff(ids, "s_inl")   # same model as the GPCM at K = 4
  do_fs <- FITSTATS && ncol(tr) <= FS_MAX_J && (is.null(FS_TABS) || tab %in% FS_TABS)

  probs <- list(); fits <- list()
  for (id in ids) {
    t0 <- Sys.time()
    m <- tryCatch(LADDER[[id]]$fit(tr, d$K, CI), error = function(e) e)
    secs <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    if (inherits(m, "error")) {
      fits[[id]] <- data.frame(model = id, error = conditionMessage(m), secs = secs)
      next
    }
    P <- tryCatch(held_out(m, d$train, d$cells, d$K, keep), error = function(e) NULL)
    if (!is.null(P)) probs[[id]] <- P
    row <- data.frame(model = id, error = NA_character_, secs = secs,
                      converged = extract.mirt(m, "converged"),
                      logLik = extract.mirt(m, "logLik"), npar = extract.mirt(m, "nest"),
                      AIC = extract.mirt(m, "AIC"), BIC = extract.mirt(m, "BIC"),
                      SABIC = extract.mirt(m, "SABIC"))
    if (do_fs) row <- cbind(row, t(fit_stats(m)))
    fits[[id]] <- row
  }
  fits <- bind_rows(fits)

  # Score every model on the same cells: fitted items, all models predicting.
  stopifnot(all(c("binom_2pl", "pcm") %in% names(probs)))
  ok <- d$cells[, 2] %in% keep & Reduce(`&`, lapply(probs, complete.cases))
  scores <- bind_rows(lapply(names(probs), function(id) {
    P <- probs[[id]][ok, , drop = FALSE]
    vb <- imv_by_item(d$x[ok], d$item[ok], probs$binom_2pl[ok, , drop = FALSE], P, d$K)
    vp <- imv_by_item(d$x[ok], d$item[ok], probs$pcm[ok, , drop = FALSE], P, d$K)
    data.frame(model = id, log_score = log_score(d$x[ok], P),
               imv_c = vb[["imv_c"]], imv_t = vb[["imv_t"]],
               floor_c = vb[["floor_c"]], floor_t = vb[["floor_t"]],
               imv_c_pcm = vp[["imv_c"]], imv_t_pcm = vp[["imv_t"]])
  }))
  pairs <- bind_rows(lapply(PAIRS, function(pr) {
    if (!all(pr %in% names(probs))) return(NULL)
    v <- imv_by_item(d$x[ok], d$item[ok], probs[[pr[1]]][ok, , drop = FALSE], probs[[pr[2]]][ok, , drop = FALSE], d$K)
    data.frame(table = tab, K = d$K, base = pr[1], enh = pr[2], imv_c = v[["imv_c"]], imv_t = v[["imv_t"]])
  }))
  res <- left_join(fits, scores, by = "model")
  res <- cbind(data.frame(table = tab, K = d$K, ni = d$ni, ni_fit = length(keep), N = d$N,
                          n_train = sum(!is.na(tr)), n_scored = sum(ok)), res)
  k4 <- NULL
  if (d$K == 4 && CHECK_K4 && all(c("s_inl", "gpcm") %in% names(probs)))
    k4 <- c(dLL = res$logLik[res$model == "s_inl"] - res$logLik[res$model == "gpcm"],
            max_dP = max(abs(probs$s_inl[ok, ] - probs$gpcm[ok, ])))
  secs_tab <- as.numeric(difftime(Sys.time(), t_tab, units = "secs"))
  saveRDS(list(res = res, pairs = pairs, k4_check = k4, secs = secs_tab, deriv = DERIV,
               irw_version = tryCatch(attr(fetch_cached(tab, CACHE_DIR), "irw_version"), error = function(e) NA),
               sessioninfo = c(mirt = as.character(packageVersion("mirt")),
                               imv = as.character(packageVersion("imv")),
                               irw = as.character(packageVersion("irw")))), f)
  unlink(st)
  message(sprintf("%s  K=%d J=%d/%d N=%d  %.0fs", tab, d$K, length(keep), d$ni, d$N, secs_tab))
  invisible(NULL)
}

message(length(tabs), " tables for task ", TASK, " of ", NTASKS, "; ", N_CORES, " cores; derivType ", DERIV)
invisible(mclapply(tabs, function(t) tryCatch(one(t), error = function(e) {
  message("!! ", t, ": ", conditionMessage(e))
  saveRDS(list(error = conditionMessage(e)), file.path(OUT_DIR, paste0(t, ".err.rds")))
}), mc.cores = N_CORES, mc.preschedule = FALSE))
message("task ", TASK, " done")
