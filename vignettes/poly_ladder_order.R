# Category ordering (Nalbandyan et al., 2026, Index 5) against the nominal
# model's out-of-sample gain over the GRM, item by item.
#
# For every table with a main-run fit: refit the GRM and the nominal model on
# the same training cells (prep_table is deterministic), score each held-out
# item, and compute Index 5 from the nominal model's category slopes:
#   d_k = a_{k+1} - a_k;  O5 = sum(d) / 6 if all d > 0,
#   else (K - 1) / (6 L) * sum(d[d <= 0]) with L = #{d <= 0}   (their eqs. 17-18).
# Items are also classed as ordered (all d > 0), reversed (all d < 0) or
# disordered (mixed signs): Index 5 is negative for both of the last two, but
# a reversed item is handled by the GRM through a negative slope.
#   N_CORES=3 Rscript poly_ladder_order.R
suppressMessages({ library(mirt); library(dplyr); library(irw) })
source("poly_ladder_helpers.R")
OUT <- "poly_ladder_data/fits_order"; dir.create(OUT, showWarnings = FALSE)
RAW <- "poly_ladder_data/raw"

index5 <- function(a) {
  d <- diff(a); K <- length(a)
  if (all(d > 0)) sum(d) / 6 else (K - 1) / (6 * sum(d <= 0)) * sum(d[d <= 0])
}

one <- function(tab) {
  t0 <- Sys.time()
  d <- prep_table(tab, RAW); keep <- full_K(d$train, d$K)
  tr <- d$train[, keep, drop = FALSE]
  g <- fit_std(tr, "graded"); n <- fit_nominal(tr)
  Pg <- held_out(g, d$train, d$cells, d$K, keep); Pn <- held_out(n, d$train, d$cells, d$K, keep)
  cf <- coef(n, simplify = TRUE)$items; ga <- coef(g, simplify = TRUE)$items[, "a1"]
  ak <- cf[, grep("^ak\\d+$", colnames(cf)), drop = FALSE] * cf[, "a1"]
  ok <- d$cells[, 2] %in% keep & complete.cases(Pg) & complete.cases(Pn)
  rows <- lapply(seq_along(keep), function(jj) {
    i <- ok & d$cells[, 2] == keep[jj]
    a <- ak[jj, ]; dd <- diff(a)
    iv <- if (sum(i) >= 10) c(
      imv_c = suppressWarnings(as.numeric(imv::imv_c(d$x[i], Pg[i, , drop = FALSE], Pn[i, , drop = FALSE], K = d$K))),
      imv_t = suppressWarnings(as.numeric(imv::imv_t(d$x[i], Pg[i, , drop = FALSE], Pn[i, , drop = FALSE], K = d$K)))) else c(imv_c = NA, imv_t = NA)
    data.frame(table = tab, K = d$K, N = d$N, J = length(keep), item = colnames(tr)[jj], n_held = sum(i),
               O5 = index5(a), class = if (all(dd > 0)) "ordered" else if (all(dd < 0)) "reversed" else "disordered",
               grm_a = unname(ga[jj]), imv_c = iv[["imv_c"]], imv_t = iv[["imv_t"]])
  })
  list(items = bind_rows(rows), secs = as.numeric(difftime(Sys.time(), t0, units = "secs")))
}

todo <- sub("\\.rds$", "", list.files("poly_ladder_data/fits", "\\.rds$"))
todo <- todo[!grepl("\\.(err|started)$", todo)]
todo <- setdiff(todo, sub("\\.rds$", "", list.files(OUT, "\\.rds$")))
if (nzchar(Sys.getenv("ONLY_N"))) todo <- head(todo, as.integer(Sys.getenv("ONLY_N")))
message(length(todo), " tables to do")
invisible(parallel::mclapply(todo, function(tab) {
  mk <- file.path(OUT, paste0(tab, ".started"))   # left behind if the job is killed mid-table
  if (file.exists(mk) && Sys.getenv("ORDER_RETRY") != "1") { message("skip (died before): ", tab); return(NULL) }
  file.create(mk)
  r <- tryCatch(one(tab), error = function(e) { message("!! ", tab, ": ", conditionMessage(e)); NULL })
  if (!is.null(r)) {
    saveRDS(r, file.path(OUT, paste0(tab, ".rds")))
    unlink(mk)
    it <- r$items
    message(sprintf("%-40s J %3d  ordered %3d reversed %3d disordered %3d  %.0fs", tab, nrow(it),
                    sum(it$class == "ordered"), sum(it$class == "reversed"), sum(it$class == "disordered"), r$secs))
  }
  NULL
}, mc.cores = as.integer(Sys.getenv("N_CORES", "3")), mc.preschedule = FALSE))
