# poly_ladder_decomp.R
#
# Empirical version of the binomial-model paper's Equation 16: splits the
# binomial 2PL's held-out shortfall against a flexible reference model into a
# structural part (what any binomial loses even with the reference's mean) and
# a link part (what the 2PL loses by getting the mean wrong).
#
# For each held-out cell, the reference (GPCM, GRM or nominal) gives category
# probabilities P_ref and an expected score E_ref. The mean-matched binomial is
# Binom(K - 1, f*) with f* = E_ref / (K - 1). Then, exactly, in mean held-out
# log loss L:
#   L(2PL) - L(ref) = [L(mean-matched) - L(ref)] + [L(2PL) - L(mean-matched)]
#                         structural                    link
# Also stored: the plug-in version that treats the reference as the truth
# (Equation 16 exactly: mean KL(P_ref || Binom f*) and mean
# (K - 1) KL(Bern f* || Bern f_2PL)), and omega_c / omega_t for each step.
# Each model uses its own EAP theta, so the link part also carries differences
# in person estimates between the 2PL and the reference.
#
# Also (feedback on #507): held-out predictions that integrate over each
# person's posterior ability instead of plugging in the EAP, for the same four
# models, with log scores and IMVs by the number of training answers the person
# gave (res_int, by_nobs).
#
# Same training/held-out split as the main run (prep_table). A random 200 of the
# tables the main pass fit (seed 506), unless DECOMP_N says otherwise.
# Output: poly_ladder_data/fits_decomp/<table>.rds
#   N_CORES=4 Rscript poly_ladder_decomp.R
source("poly_ladder_helpers.R")
CACHE_DIR <- "poly_ladder_data/raw"; OUT <- "poly_ladder_data/fits_decomp"
dir.create(OUT, showWarnings = FALSE)
CI <- make_items("central")
REFS <- c("gpcm", "grm", "nominal")

kl_bern <- function(p, q) {
  p <- pmin(pmax(p, 1e-10), 1 - 1e-10); q <- pmin(pmax(q, 1e-10), 1 - 1e-10)
  p * log(p / q) + (1 - p) * log((1 - p) / (1 - q))
}
ll <- function(x, P) log(pmax(P[cbind(seq_along(x), x + 1L)], 1e-12))

# Held-out category probabilities averaged over each person's posterior
# (standard-normal prior on a quadrature grid, training responses on the fitted items).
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

one <- function(tab) {
  d <- prep_table(tab, CACHE_DIR); keep <- full_K(d$train, d$K)
  tr <- d$train[, keep, drop = FALSE]; m <- d$K - 1L
  probs <- list(); probs_int <- list(); secs <- c()
  for (id in c("binom_2pl", REFS)) {
    t0 <- Sys.time()
    fit <- tryCatch(LADDER[[id]]$fit(tr, d$K, CI), error = function(e) NULL)
    secs[id] <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    if (!is.null(fit)) {
      probs[[id]] <- tryCatch(held_out(fit, d$train, d$cells, d$K, keep), error = function(e) NULL)
      probs_int[[id]] <- tryCatch(held_out_int(fit, d$train, d$cells, d$K, keep), error = function(e) NULL)
    }
  }
  stopifnot("binom_2pl" %in% names(probs))
  ok <- d$cells[, 2] %in% keep & Reduce(`&`, lapply(probs, complete.cases))
  x <- d$x[ok]; item <- d$item[ok]
  P2 <- probs$binom_2pl[ok, , drop = FALSE]
  f2 <- as.vector(P2 %*% (0:m)) / m
  rows <- lapply(intersect(REFS, names(probs)), function(r) {
    Pr <- probs[[r]][ok, , drop = FALSE]
    fs <- as.vector(Pr %*% (0:m)) / m
    Pm <- binom_P(fs, d$K)
    l2 <- ll(x, P2); lr <- ll(x, Pr); lm <- ll(x, Pm)
    kl_struct <- rowSums(Pr * (log(pmax(Pr, 1e-12)) - log(pmax(Pm, 1e-12))))
    kl_link <- m * kl_bern(fs, f2)
    w <- function(P0, P1) imv_by_item(x, item, P0, P1, d$K)
    s_tot <- w(P2, Pr); s_lnk <- w(P2, Pm); s_str <- w(Pm, Pr)
    data.frame(table = tab, K = d$K, N = d$N, n_items = length(keep), n_scored = sum(ok), ref = r,
      # held-out log loss per response (nats): total = structural + link
      total = mean(lr - l2), structural = mean(lr - lm), link = mean(lm - l2),
      # plug-in: the reference treated as the truth (Equation 16)
      pi_structural = mean(kl_struct), pi_link = mean(kl_link),
      imv_c_total = s_tot[["imv_c"]], imv_t_total = s_tot[["imv_t"]],
      imv_c_link = s_lnk[["imv_c"]], imv_t_link = s_lnk[["imv_t"]],
      imv_c_struct = s_str[["imv_c"]], imv_t_struct = s_str[["imv_t"]],
      secs_ref = secs[[r]], secs_2pl = secs[["binom_2pl"]])
  })
  # per-item split (held-out log loss), for item-level follow-ups
  items <- dplyr::bind_rows(lapply(intersect(REFS, names(probs)), function(r) {
    Pr <- probs[[r]][ok, , drop = FALSE]; Pm <- binom_P(as.vector(Pr %*% (0:m)) / m, d$K)
    data.frame(item = item, ref = r, s = ll(x, Pr) - ll(x, Pm), l = ll(x, Pm) - ll(x, P2)) %>%
      dplyr::group_by(item, ref) %>% dplyr::summarise(n = dplyr::n(), structural = mean(s), link = mean(l), .groups = "drop")
  }))
  # plug-in EAP against posterior-integrated predictions
  mods <- intersect(names(probs), names(probs_int))
  ok2 <- d$cells[, 2] %in% keep & Reduce(`&`, lapply(c(probs[mods], probs_int[mods]), complete.cases))
  x2 <- d$x[ok2]; it2 <- d$item[ok2]
  nobs <- rowSums(!is.na(d$train[, keep, drop = FALSE]))[d$cells[ok2, 1]]
  band <- cut(nobs, c(0, 3, 6, 12, Inf), labels = c("1-3", "4-6", "7-12", "13+"))
  res_int <- dplyr::bind_rows(lapply(mods, function(id) {
    Pp <- probs[[id]][ok2, , drop = FALSE]; Pi <- probs_int[[id]][ok2, , drop = FALSE]
    sp <- imv_by_item(x2, it2, Pp, Pi, d$K)
    out <- data.frame(table = tab, model = id, n_cells = sum(ok2), ll_plugin = mean(ll(x2, Pp)), ll_int = mean(ll(x2, Pi)),
                      imv_c_int_vs_plugin = sp[["imv_c"]], imv_t_int_vs_plugin = sp[["imv_t"]])
    if (id != "binom_2pl" && "binom_2pl" %in% mods) {
      a <- imv_by_item(x2, it2, probs$binom_2pl[ok2, , drop = FALSE], Pp, d$K)
      b <- imv_by_item(x2, it2, probs_int$binom_2pl[ok2, , drop = FALSE], Pi, d$K)
      out$imv_c_plugin <- a[["imv_c"]]; out$imv_t_plugin <- a[["imv_t"]]; out$imv_c_int <- b[["imv_c"]]; out$imv_t_int <- b[["imv_t"]]
    }
    out
  }))
  by_nobs <- dplyr::bind_rows(lapply(mods, function(id) data.frame(table = tab, model = id, band = band,
      lp = ll(x2, probs[[id]][ok2, , drop = FALSE]), li = ll(x2, probs_int[[id]][ok2, , drop = FALSE])) %>%
    dplyr::group_by(table, model, band) %>% dplyr::summarise(n = dplyr::n(), ll_plugin = mean(lp), ll_int = mean(li), .groups = "drop")))
  list(res = dplyr::bind_rows(rows), items = cbind(table = tab, items), res_int = res_int, by_nobs = by_nobs)
}

all_tabs <- sub("\\.rds$", "", list.files("poly_ladder_data/fits", "\\.rds$"))
all_tabs <- all_tabs[!grepl("\\.err$", all_tabs)]
set.seed(506)
todo <- sort(sample(all_tabs, min(length(all_tabs), as.integer(Sys.getenv("DECOMP_N", "200")))))
writeLines(todo, "poly_ladder_data/tables_decomp.txt")
if (nzchar(Sys.getenv("ONLY"))) todo <- strsplit(Sys.getenv("ONLY"), ",")[[1]]
todo <- setdiff(todo, sub("\\.rds$", "", list.files(OUT, "\\.rds$")))
message(length(todo), " tables to do")
invisible(parallel::mclapply(todo, function(tab) {
  mk <- file.path(OUT, paste0(tab, ".started"))
  if (file.exists(mk) && Sys.getenv("DECOMP_RETRY") != "1") { message("skip (died before): ", tab); return(NULL) }
  file.create(mk)
  r <- tryCatch(one(tab), error = function(e) { message("!! ", tab, ": ", conditionMessage(e)); NULL })
  if (!is.null(r)) {
    saveRDS(r, file.path(OUT, paste0(tab, ".rds"))); unlink(mk)
    message(sprintf("%-40s K=%d total %.4f = struct %.4f + link %.4f (GPCM ref)", tab, r$res$K[1],
                    r$res$total[1], r$res$structural[1], r$res$link[1]))
  }
  NULL
}, mc.cores = as.integer(Sys.getenv("N_CORES", "4")), mc.preschedule = FALSE))
