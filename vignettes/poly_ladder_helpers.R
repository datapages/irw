# poly_ladder_helpers.R
#
# Data prep, models and scoring for the polytomous ladder vignette
# (datapages/irw#506). Sourced by poly_ladder_compute.R.
#
# Copied (not sourced) from the binomial-model exploratory run so the vignette
# is self-contained: ladder_prep(), full_K(), mirt_held_out() and the
# binom_shape item from github.com/ben-domingue/binomial-model, branch
# shape-ladder-collab (scratch/ladder_site/ladder_common.R, scratch/shape_ladder.R);
# imv_by_item() from src/imv_score.R there.

suppressPackageStartupMessages({ library(mirt); library(dplyr); library(irw) })
stopifnot(utils::packageVersion("imv") >= "0.4.0")

MAX_ITEMS <- 60L
MAX_N     <- 5000L

# ---- data -------------------------------------------------------------------

# Fetch with a per-table RDS cache (one file per table; reruns never refetch).
fetch_cached <- function(tab, cache_dir) {
  f <- file.path(cache_dir, paste0(tab, ".rds"))
  if (file.exists(f)) return(readRDS(f))
  df <- as.data.frame(irw::irw_fetch(tab))
  dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)
  saveRDS(df, f)
  df
}

# Same preprocessing and holdout as the earlier run's ladder_prep():
# modal-K items only, at most 60 items and 5,000 people, categories recoded to
# 0..K-1 per item, 20% of observed cells held out, seed from the table name.
#   train  N x J matrix (0..K-1), held-out cells NA
#   cells  (row, col) of the held-out cells;  x  their responses
prep_table <- function(tab, cache_dir) {
  set.seed(sum(utf8ToInt(tab) * seq_along(utf8ToInt(tab))) %% .Machine$integer.max)
  df <- fetch_cached(tab, cache_dir)
  df$resp0 <- df$resp - min(df$resp, na.rm = TRUE)
  rw <- irw_long2resp(df %>% select(-resp) %>% rename(resp = resp0))
  rm <- as.matrix(rw[, setdiff(names(rw), "id")])
  rm <- rm[, apply(rm, 2, function(x) length(unique(na.omit(x))) >= 2), drop = FALSE]
  item_K <- apply(rm, 2, function(x) length(unique(na.omit(x))))
  K <- as.integer(names(sort(table(item_K), decreasing = TRUE))[1])
  rm <- rm[, item_K == K, drop = FALSE]
  ni <- ncol(rm); N <- nrow(rm)
  if (ni > MAX_ITEMS) { rm <- rm[, sample(ni, MAX_ITEMS), drop = FALSE]; ni <- MAX_ITEMS }
  if (N > MAX_N) { rm <- rm[sample(N, MAX_N), ]; N <- MAX_N }
  rm[] <- apply(rm, 2, function(x) match(x, sort(unique(na.omit(x)))) - 1L)
  nm <- which(!is.na(rm), arr.ind = TRUE)
  # SPLIT_SEED: same tables, items and people, a different random holdout
  if (nzchar(Sys.getenv("SPLIT_SEED"))) set.seed(as.integer(Sys.getenv("SPLIT_SEED")) + sum(utf8ToInt(tab)))
  hold <- sample(nrow(nm), floor(0.2 * nrow(nm)))
  train <- rm; train[nm[hold, , drop = FALSE]] <- NA
  cells <- nm[hold, , drop = FALSE]
  list(tab = tab, K = K, ni = ni, N = N, train = train, cells = cells,
       x = rm[cells], item = colnames(rm)[cells[, 2]])
}

# Items showing all K categories in training. Every model is fit to these
# items only (rating-scale models cannot be estimated on the others).
full_K <- function(train, K) which(apply(train, 2, function(x) length(unique(na.omit(x))) == K))

# Held-out category probabilities: EAP theta from each person's training
# responses on the fitted items, through the trained item parameters.
held_out <- function(mod, train, cells, K, keep) {
  theta <- fscores(mod, response.pattern = train[, keep, drop = FALSE], method = "EAP")[, 1]
  P <- matrix(NA_real_, nrow(cells), K)
  for (jj in seq_along(keep)) {
    r <- which(cells[, 2] == keep[jj]); if (!length(r)) next
    pr <- probtrace(extract.item(mod, jj), matrix(theta[cells[r, 1]], ncol = 1))
    if (ncol(pr) == K) P[r, ] <- pr
  }
  P
}

# ---- custom items -----------------------------------------------------------

binom_P <- function(prob, ncat) {
  size <- ncat - 1L
  prob <- pmin(pmax(prob, 1e-10), 1 - 1e-10)
  outer(prob, 0:size, function(p, k) dbinom(k, size, p))
}

# Binomial plus shape:  log P(k) = lchoose(m,k) + nu q2(k) + lam q3(k) + k (a theta - b) + c
# q2, q3 orthonormal quadratic/cubic contrasts on 0..m. nu = lam = 0 is the binomial 2PL.
shape_contrasts <- function(ncat) {
  m <- ncat - 1L
  Q <- matrix(0, ncat, 2)
  pp <- stats::poly(0:m, degree = min(3L, m))
  Q[, 1] <- pp[, 2]
  if (m >= 3) Q[, 2] <- pp[, 3]
  Q
}
QC <- lapply(1:15, function(nc) if (nc >= 3) shape_contrasts(nc) else NULL)
shape_P <- function(par, Theta, ncat) {
  m <- ncat - 1L; k <- 0:m
  Q <- QC[[ncat]]
  lw <- lchoose(m, k) + par[3] * Q[, 1] + par[4] * Q[, 2]
  z <- outer(par[1] * Theta[, 1] - par[2], k) + rep(lw, each = nrow(Theta))
  z <- z - apply(z, 1, max)
  e <- exp(z)
  pmax(e / rowSums(e), 1e-12)
}

make_items <- function(deriv = "Richardson") list(
  binom_2pl = createItem("binom_2pl", par = c(a = 1, b = 0), est = c(TRUE, TRUE),
                         P = function(par, Theta, ncat) binom_P(plogis(par[1] * Theta[, 1] - par[2]), ncat),
                         derivType = deriv),
  binom_shape = createItem("binom_shape", par = c(a = 1, b = 0, nu = 0, lam = 0),
                           est = c(TRUE, TRUE, TRUE, TRUE), P = shape_P,
                           lbound = c(-Inf, -Inf, -15, -15), ubound = c(Inf, Inf, 15, 15),
                           derivType = deriv)
)

# ---- the ladder -------------------------------------------------------------
# Each fitter takes the training matrix (fitted items only), K and the custom
# items, and returns a mirt model.

TECH <- list(NCYCLES = 2000)

fit_binom <- function(tr, K, ci, shared_a) {
  v <- mirt(tr, 1, itemtype = rep("binom_2pl", ncol(tr)), customItems = ci["binom_2pl"], pars = "values")
  cons <- NULL
  if (shared_a) {   # binomial 1PL: one slope, latent variance fixed at 1 (equivalent to a = 1, variance free)
    cons <- list(v$parnum[v$name == "a"])
  }
  mirt(tr, 1, itemtype = rep("binom_2pl", ncol(tr)), customItems = ci["binom_2pl"], pars = v,
       constrain = cons, verbose = FALSE, technical = TECH)
}

fit_shape <- function(tr, K, ci, nu, lam) {
  ni <- ncol(tr)
  v <- mirt(tr, 1, itemtype = rep("binom_shape", ni), customItems = ci["binom_shape"], pars = "values")
  cons <- list()
  for (p in c("nu", "lam")) {
    mode <- if (p == "nu") nu else lam
    if (p == "lam" && K == 3) mode <- "zero"
    idx <- which(v$name == p)
    if (mode == "zero") { v$value[idx] <- 0; v$est[idx] <- FALSE }
    if (mode == "common" && length(idx) > 1) cons[[length(cons) + 1]] <- v$parnum[idx]
  }
  mirt(tr, 1, itemtype = rep("binom_shape", ni), customItems = ci["binom_shape"], pars = v,
       constrain = if (length(cons)) cons else NULL, verbose = FALSE, technical = TECH)
}

fit_std <- function(tr, type, shared_a = FALSE, grsm_adj = FALSE) {
  v <- mirt(tr, 1, itemtype = type, pars = "values")
  cons <- NULL
  if (grsm_adj) {    # GRSM: rating-scale thresholds, item slopes, latent variance 1
    v$est[v$name == "a1"] <- TRUE
    v$value[v$name == "COV_11"] <- 1; v$est[v$name == "COV_11"] <- FALSE
  }
  if (shared_a) cons <- list(v$parnum[v$name == "a1"])
  mirt(tr, 1, itemtype = type, pars = v, constrain = cons, verbose = FALSE, technical = TECH)
}

# Nominal model with a1 fixed at 1 and every category slope free except the
# reference category's: the same model as mirt's default a1 * ak
# parameterization, which can stop below the maximum while reporting
# convergence (Rivadeneira Quintero et al., 2026, Appendix A; the site's
# nominal_imv vignette fits it the same way).
fit_nominal <- function(tr) {
  pv <- mirt(tr, 1, "nominal", pars = "values")
  pv$value[pv$name == "a1"] <- 1
  pv$est[pv$name == "a1"] <- FALSE
  for (it in unique(pv$item[pv$item != "GROUP"])) {
    ak <- which(pv$item == it & grepl("^ak\\d+$", pv$name))
    pv$est[ak[which.max(as.integer(sub("^ak", "", pv$name[ak])))]] <- TRUE
  }
  mirt(tr, 1, "nominal", pars = pv, verbose = FALSE, technical = TECH)
}

# id -> list(label, slope, thresholds, fit = function(tr, K, ci))
LADDER <- list(
  binom_1pl = list(label = "Binomial 1PL",          slope = "shared", fit = function(tr, K, ci) fit_binom(tr, K, ci, TRUE)),
  binom_2pl = list(label = "Binomial 2PL",          slope = "item",   fit = function(tr, K, ci) fit_binom(tr, K, ci, FALSE)),
  s_cnu     = list(label = "Binomial + shared ν",   slope = "item",   fit = function(tr, K, ci) fit_shape(tr, K, ci, "common", "zero")),
  s_inu     = list(label = "Binomial + item ν",     slope = "item",   fit = function(tr, K, ci) fit_shape(tr, K, ci, "item", "zero")),
  s_inl     = list(label = "Binomial + item ν, λ",  slope = "item",   fit = function(tr, K, ci) fit_shape(tr, K, ci, "item", "item")),
  rsm       = list(label = "RSM",                   slope = "shared", fit = function(tr, K, ci) fit_std(tr, "rsm")),
  grsm      = list(label = "GRSM",                  slope = "item",   fit = function(tr, K, ci) fit_std(tr, "rsm", grsm_adj = TRUE)),
  pcm       = list(label = "PCM",                   slope = "shared", fit = function(tr, K, ci) fit_std(tr, "Rasch")),
  gpcm      = list(label = "GPCM",                  slope = "item",   fit = function(tr, K, ci) fit_std(tr, "gpcm")),
  grm_eqa   = list(label = "GRM, one slope",        slope = "shared", fit = function(tr, K, ci) fit_std(tr, "graded", shared_a = TRUE)),
  grm       = list(label = "GRM",                   slope = "item",   fit = function(tr, K, ci) fit_std(tr, "graded")),
  nominal   = list(label = "Nominal",               slope = "item",   fit = function(tr, K, ci) fit_nominal(tr)),
  # mirt's default nominal parameterization, kept only as a check (not a rung)
  nominal_default = list(label = "Nominal (mirt default)", slope = "item", fit = function(tr, K, ci) fit_std(tr, "nominal"))
)

# Pairwise IMVs computed per table (baseline -> enhanced), besides every model
# against the binomial 2PL and the PCM. GPCM -> GRM and GRM -> nominal match the
# comparisons of Kanopka & Domingue's IRW analysis.
PAIRS <- list(c("gpcm", "grm"), c("grm", "nominal"), c("gpcm", "nominal"), c("pcm", "gpcm"),
              c("rsm", "grsm"), c("grsm", "gpcm"), c("s_inl", "gpcm"), c("s_inu", "s_inl"),
              c("grm_eqa", "grm"), c("nominal_default", "nominal"))

# ---- scoring ----------------------------------------------------------------

# Per-item omega_c / omega_t, mean weighted by held-out responses per item
# (imv::imv_c / imv_t defaults). Floored tasks counted, warnings muffled.
imv_by_item <- function(x, item, P0, P1, K) {
  items <- unique(item)
  one <- function(f, i) {
    floored <- FALSE
    v <- withCallingHandlers(
      as.numeric(f(x[i], P0[i, , drop = FALSE], P1[i, , drop = FALSE], K = K)),
      warning = function(w) {
        if (grepl("fair coin", conditionMessage(w))) { floored <<- TRUE; invokeRestart("muffleWarning") }
      })
    c(v, floored)
  }
  m <- do.call(rbind, lapply(items, function(j) {
    i <- item == j
    c(n = sum(i), one(imv::imv_c, i), one(imv::imv_t, i))
  }))
  wmean <- function(v, n) { ok <- !is.na(v) & n > 0; if (!any(ok)) NA_real_ else sum(n[ok] * v[ok]) / sum(n[ok]) }
  c(imv_c = wmean(m[, 2], m[, 1]), imv_t = wmean(m[, 4], m[, 1]),
    floor_c = sum(m[, 3]), floor_t = sum(m[, 5]), n_items = length(items))
}

# Mean held-out log score (natural log) of the observed categories.
log_score <- function(x, P) mean(log(pmax(P[cbind(seq_along(x), x + 1L)], 1e-12)))
