# poly_ladder_false_disorder.R
#
# How often does the nominal model call an item "disordered" when the data are
# truly ordered? (Garcia-Perez 2017: disordered shares from a divide-by-total
# model are upper bounds.)
#
# For the 100 tables of the ordering bootstrap (poly_ladder_data/order_boot/):
# fit the GRM to the training cells, simulate R response matrices of the same
# size from it (theta ~ N(0, 1)), blank the cells that are missing in the real
# training matrix, fit the nominal model (a1 = 1, direct category slopes, as on
# the page) to each and class every item by exactly the rule of
# poly_ladder_order.R: ordered if every difference of adjacent category slopes
# is > 0, reversed if every one is < 0, else disordered (no tolerance).
# Under the GRM the categories are ordered by construction (reversed where the
# GRM slope is negative), so every "disordered" here is a false one.
#
# Output: poly_ladder_data/fits_false_disorder/<table>.rds, one row per
# item x replication: table, item, K, N, rep, min_share (the item's least-used
# category share in the simulated data), class, grm_a (generating slope),
# truth (ordered / reversed), nominal convergence.
#   N_CORES=4 Rscript poly_ladder_false_disorder.R        (FD_RETRY=1 retries killed tables; ONLY=a,b)
source("poly_ladder_helpers.R")
OUT <- "poly_ladder_data/fits_false_disorder"; dir.create(OUT, showWarnings = FALSE)
R <- as.integer(Sys.getenv("FD_R", "5"))

ak_class <- function(fit) {
  cf <- coef(fit, simplify = TRUE)$items   # same rule as poly_ladder_order.R
  ak <- cf[, grep("^ak\\d+$", colnames(cf)), drop = FALSE] * cf[, "a1"]
  apply(ak, 1, function(a) { dd <- diff(a); if (all(dd > 0)) "ordered" else if (all(dd < 0)) "reversed" else "disordered" })
}
finite_ll <- function(m) !is.null(m) && is.finite(extract.mirt(m, "logLik"))

one <- function(tab) {
  t0 <- Sys.time()
  d <- prep_table(tab, "poly_ladder_data/raw"); keep <- full_K(d$train, d$K)
  tr <- d$train[, keep, drop = FALSE]
  gen <- fit_std(tr, "graded")
  if (!finite_ll(gen)) gen <- mirt(tr, 1, "graded", verbose = FALSE, technical = TECH, optimizer = "nlminb")
  stopifnot(finite_ll(gen))
  ga <- coef(gen, simplify = TRUE)$items[, "a1"]
  set.seed(sum(utf8ToInt(tab)) + 507L)
  rows <- lapply(seq_len(R), function(r) {
    sim <- simdata(model = gen, Theta = matrix(rnorm(nrow(tr))))
    sim[is.na(tr)] <- NA; colnames(sim) <- colnames(tr)
    share <- apply(sim, 2, function(x) min(tabulate(x[!is.na(x)] + 1L, d$K)) / sum(!is.na(x)))
    keep2 <- full_K(sim, d$K)
    cls <- rep(NA_character_, ncol(tr)); conv <- NA; opt <- NA_character_
    if (length(keep2) >= 2) {
      s2 <- sim[, keep2, drop = FALSE]
      fit <- tryCatch(fit_nominal(s2), error = function(e) NULL); opt <- "BFGS"
      if (!finite_ll(fit)) {   # mirt's default M-step can end at a NaN log-likelihood; retry with nlminb
        pv <- mirt(s2, 1, "nominal", pars = "values"); pv$value[pv$name == "a1"] <- 1; pv$est[pv$name == "a1"] <- FALSE
        for (it in unique(pv$item[pv$item != "GROUP"])) {
          ak <- which(pv$item == it & grepl("^ak\\d+$", pv$name))
          pv$est[ak[which.max(as.integer(sub("^ak", "", pv$name[ak])))]] <- TRUE
        }
        fit <- tryCatch(mirt(s2, 1, "nominal", pars = pv, verbose = FALSE, technical = TECH, optimizer = "nlminb"), error = function(e) NULL)
        opt <- "nlminb"
      }
      if (finite_ll(fit)) { cls[keep2] <- ak_class(fit); conv <- extract.mirt(fit, "converged") }
    }
    data.frame(table = tab, item = colnames(tr), K = d$K, N = d$N, J = ncol(tr), rep = r, min_share = unname(share),
               class = cls, grm_a = unname(ga), truth = ifelse(ga > 0, "ordered", "reversed"),
               nom_converged = conv, nom_optimizer = opt)
  })
  list(items = dplyr::bind_rows(rows), grm_converged = extract.mirt(gen, "converged"),
       secs = as.numeric(difftime(Sys.time(), t0, units = "secs")))
}

todo <- sub("\\.rds$", "", list.files("poly_ladder_data/order_boot", "\\.rds$"))
if (nzchar(Sys.getenv("ONLY"))) todo <- strsplit(Sys.getenv("ONLY"), ",")[[1]]
todo <- setdiff(todo, sub("\\.rds$", "", list.files(OUT, "\\.rds$")))
message(length(todo), " tables to do")
invisible(parallel::mclapply(todo, function(tab) {
  mk <- file.path(OUT, paste0(tab, ".started"))   # left behind if the job is killed mid-table
  if (file.exists(mk) && Sys.getenv("FD_RETRY") != "1") { message("skip (died before): ", tab); return(NULL) }
  file.create(mk)
  r <- tryCatch(one(tab), error = function(e) { message("!! ", tab, ": ", conditionMessage(e)); NULL })
  if (!is.null(r)) {
    saveRDS(r, file.path(OUT, paste0(tab, ".rds"))); unlink(mk)
    it <- r$items
    message(sprintf("%-40s K %d J %3d  disordered %.2f  unclassed %d  %.0fs", tab, it$K[1], it$J[1],
                    mean(it$class == "disordered", na.rm = TRUE), sum(is.na(it$class)), r$secs))
  }
  NULL
}, mc.cores = as.integer(Sys.getenv("N_CORES", "4")), mc.preschedule = FALSE))
message("false disorder done")
