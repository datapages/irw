# poly_ladder_implied.R
#
# Implied probabilities (Domingue, Kanopka, Ulitzsch & Zhang, 2025,
# Behaviormetrika, doi 10.1007/s41237-025-00262-9) on the ladder's held-out
# cells. omega_c and omega_t score dichotomizations with no excluded categories
# (is it k; is it above k). Here the same held-out responses are scored on
# dichotomizations that also exclude categories: for a tag set T and an
# excluded set E, the implied probability is
#   Pr(x in T | x not in E) = sum_{T} P_k / sum_{not E} P_k,
# scored on the held-out responses with x not in E.
#
# Models: GPCM, GRM, sequential, nominal (a1 = 1), each fit on the training
# cells exactly as in the main pass. Predictions: plug-in EAP theta and
# averaged over the person's posterior.
# Dichotomizations: every (T, E) for K <= 5 (6 / 25 / 90); for K >= 6 the named
# families only (categorical, cumulative, adjacent, sequential, pairwise).
#
# Output: poly_ladder_data/fits_implied/<table>.rds, one row per item x
# dichotomization with n, n1 (tagged) and the summed held-out log likelihood
# per model, so IMVs can be formed at any level of pooling afterwards.
#   N_CORES=4 Rscript poly_ladder_implied.R
source("poly_ladder_helpers.R")
CACHE_DIR <- "poly_ladder_data/raw"; OUT <- "poly_ladder_data/fits_implied"
dir.create(OUT, showWarnings = FALSE)
MODELS <- list(gpcm = function(tr) fit_std(tr, "gpcm"), grm = function(tr) fit_std(tr, "graded"),
               sequential = function(tr) fit_std(tr, "sequential"), nominal = function(tr) fit_nominal(tr))
SIGMA <- 1e-4   # same clamp as imv::imv.binary

held_out_int <- function(mod, train, cells, K, keep, grid = seq(-6, 6, length = 61)) {
  tr <- train[, keep, drop = FALSE]
  PT <- lapply(seq_along(keep), function(jj) probtrace(extract.item(mod, jj), matrix(grid)))
  ll <- matrix(dnorm(grid, log = TRUE), nrow(tr), length(grid), byrow = TRUE)
  for (jj in seq_along(keep)) {
    x <- tr[, jj]; o <- !is.na(x); if (!any(o)) next
    ll[o, ] <- ll[o, ] + t(log(pmax(PT[[jj]][, x[o] + 1, drop = FALSE], 1e-300)))
  }
  w <- exp(ll - apply(ll, 1, max)); w <- w / rowSums(w)
  P <- matrix(NA_real_, nrow(cells), K)
  for (jj in seq_along(keep)) {
    r <- which(cells[, 2] == keep[jj]); if (!length(r)) next
    if (ncol(PT[[jj]]) == K) P[r, ] <- w[cells[r, 1], , drop = FALSE] %*% PT[[jj]]
  }
  P
}

# All dichotomizations of 0..K-1. T is the tagged set, I the included set
# (S minus E); T and its complement within I are the same dichotomization, so
# T is taken as the half that does not hold the lowest included category.
dichotomizations <- function(K, all = K <= 5) {
  S <- 0:(K - 1); out <- list()
  subsets <- function(v) lapply(seq_len(2^length(v) - 1), function(b) v[bitwAnd(b, 2^(seq_along(v) - 1)) > 0])
  for (I in subsets(S)) {
    if (length(I) < 2) next
    for (T in subsets(I[-1])) {
      E <- setdiff(S, I); rest <- setdiff(I, T)
      fl <- c(cat  = !length(E) && (length(T) == 1 || length(rest) == 1),
              cum  = !length(E) && all(diff(T) == 1) && max(T) == K - 1 && max(rest) < min(T),
              adj  = length(I) == 2 && diff(I) == 1,
              seq  = length(rest) == 1 && (!length(E) || max(E) < min(I)) && all(diff(I) == 1) && max(I) == K - 1,
              pair = length(I) == 2)
      if (!all && !any(fl)) next
      out[[length(out) + 1]] <- list(T = T, I = I, E = E, fl = fl,
        id = paste0("T=", paste(T, collapse = ""), ";E=", paste(E, collapse = "")))
    }
  }
  out
}

# Per item x dichotomization: n, n1 (tagged) and the summed log likelihood of
# each prediction set in PP (a named list of cells x K probability matrices).
score_dich <- function(x, item, PP, K) lapply(dichotomizations(K), function(dd) {
  inI <- x %in% dd$I; if (sum(inI) < 2) return(NULL)
  y <- as.numeric(x[inI] %in% dd$T); it <- item[inI]
  o <- data.frame(item = sort(unique(it)), dich = dd$id, t(dd$fl), nI = length(dd$I), nT = length(dd$T))
  o$n <- as.vector(rowsum(rep(1, length(y)), it)); o$n1 <- as.vector(rowsum(y, it))
  for (nm in names(PP)) {
    P <- PP[[nm]][inI, , drop = FALSE]
    p <- rowSums(P[, dd$T + 1, drop = FALSE]) / rowSums(P[, dd$I + 1, drop = FALSE])
    p <- pmin(pmax(p, SIGMA), 1 - SIGMA)
    o[[nm]] <- as.vector(rowsum(y * log(p) + (1 - y) * log(1 - p), it))
  }
  o
})

one <- function(tab) {
  d <- prep_table(tab, CACHE_DIR); keep <- full_K(d$train, d$K)
  tr <- d$train[, keep, drop = FALSE]
  probs <- list(); probs_int <- list(); secs <- c(); conv <- c()
  for (id in names(MODELS)) {
    t0 <- Sys.time()
    fit <- tryCatch(MODELS[[id]](tr), error = function(e) NULL)
    secs[id] <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    if (is.null(fit)) next
    conv[id] <- extract.mirt(fit, "converged")
    probs[[id]] <- tryCatch(held_out(fit, d$train, d$cells, d$K, keep), error = function(e) NULL)
    probs_int[[id]] <- tryCatch(held_out_int(fit, d$train, d$cells, d$K, keep), error = function(e) NULL)
  }
  mods <- intersect(names(probs), names(probs_int))
  stopifnot(length(mods) >= 2)
  ok <- d$cells[, 2] %in% keep & Reduce(`&`, lapply(c(probs[mods], probs_int[mods]), complete.cases))
  x <- d$x[ok]; item <- d$item[ok]
  PP <- c(setNames(lapply(probs[mods], function(P) P[ok, , drop = FALSE]), paste0("ll_", mods)),
          setNames(lapply(probs_int[mods], function(P) P[ok, , drop = FALSE]), paste0("lli_", mods)))
  rows <- score_dich(x, item, PP, d$K)
  list(items = cbind(table = tab, K = d$K, dplyr::bind_rows(rows)),
       info = data.frame(table = tab, K = d$K, N = d$N, n_items = length(keep), n_scored = sum(ok),
                         model = names(secs), secs = secs, converged = conv[names(secs)]))
}

if (!exists("IMPLIED_LIB_ONLY")) {
todo <- readLines(Sys.getenv("TABLES", "poly_ladder_data/tables_decomp.txt"))
if (nzchar(Sys.getenv("ONLY"))) todo <- strsplit(Sys.getenv("ONLY"), ",")[[1]]
todo <- setdiff(todo, sub("\\.rds$", "", list.files(OUT, "\\.rds$")))
message(length(todo), " tables to do")
invisible(parallel::mclapply(todo, function(tab) {
  mk <- file.path(OUT, paste0(tab, ".started"))
  if (file.exists(mk) && Sys.getenv("IMPLIED_RETRY") != "1") { message("skip (died before): ", tab); return(NULL) }
  file.create(mk)
  r <- tryCatch(one(tab), error = function(e) { message("!! ", tab, ": ", conditionMessage(e)); NULL })
  if (!is.null(r)) {
    saveRDS(r, file.path(OUT, paste0(tab, ".rds"))); unlink(mk)
    message(sprintf("%-40s K=%d  %d dichotomizations  %.0fs", tab, r$info$K[1],
                    length(unique(r$items$dich)), sum(r$info$secs)))
  }
  NULL
}, mc.cores = as.integer(Sys.getenv("N_CORES", "4")), mc.preschedule = FALSE))
message("implied done")
}
