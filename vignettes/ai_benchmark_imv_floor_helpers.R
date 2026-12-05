# ai_benchmark_imv_floor_helpers.R
#
# Floor models (1PL-G, 3PL with Beta(5,17) and Beta(2,17) guessing priors) and
# the pre-specified GPQA decision rule for checking whether GPQA's Rasch -> 2PL
# IMV gain is driven by a multiple-choice guessing floor.

source("vignettes/ai_benchmark_imv_helpers.R")
if (requireNamespace("mirt", quietly = TRUE) &&
    file.exists("vignettes/guessing_helpers.R")) {
  source("vignettes/guessing_helpers.R")
}

# Pre-specified decision rule for whether GPQA's Rasch -> 2PL gain reflects a
# guessing floor.
#
# Inputs:
#   g12, gg, rg2: numeric vectors, one fold-averaged IMV per unit (9 in full run)
#                 g12 = IMV(rasch, 2pl), gg = IMV(rasch, 1plg), rg2 = IMV(1plg, 2pl)
#   conv:         named list with logical vectors `rasch`, `1plg`, `2pl`
#                 (one convergence flag per fit; 3pl and 3pl_wide do not enter)
#
# Order of checks:
#   1. >20% non-convergence in any of the three rule arms -> "inconclusive"
#   2. median(g12) <= 0 -> "no gain"
#   3. median(gg) >= 0.5 * median(g12) & median(rg2) <= 0.5 * median(g12) -> "guessing"
#   4. median(gg) < 0.25 * median(g12) & median(rg2) >= 0.75 * median(g12) -> "not guessing"
#   5. otherwise -> "mixed"
classify_gain <- function(g12, gg, rg2, conv) {
  req <- c("rasch", "1plg", "2pl")
  if (!is.list(conv) || !all(req %in% names(conv))) {
    stop("conv must be a list containing 'rasch', '1plg', and '2pl'")
  }
  for (arm in req) {
    v <- conv[[arm]]
    if (length(v) == 0L) stop("conv[['", arm, "']] must be non-empty")
    ok <- as.logical(v)
    ok[is.na(ok)] <- FALSE
    if (mean(!ok) > 0.2) return("inconclusive")
  }

  med_g12 <- stats::median(g12, na.rm = TRUE)
  if (is.na(med_g12) || med_g12 <= 0) return("no gain")

  med_gg  <- stats::median(gg,  na.rm = TRUE)
  med_rg2 <- stats::median(rg2, na.rm = TRUE)
  if (is.na(med_gg) || is.na(med_rg2)) return("inconclusive")

  if (med_gg >= 0.5 * med_g12 && med_rg2 <= 0.5 * med_g12) return("guessing")
  if (med_gg < 0.25 * med_g12 && med_rg2 >= 0.75 * med_g12) return("not guessing")
  "mixed"
}

# Fit the five arms on one wide 0/1 item data frame:
#   rasch:    Rasch model (free latent variance)
#   1plg:     fixed slope 1, fixed floor 1/m, free latent variance (fit_1plg)
#   2pl:      2PL with lnorm(0, 1) slope prior (Study 1 specification)
#   3pl:      3PL with lnorm(0, 1) slope prior + expbeta(g_prior) on g
#   3pl_wide: 3PL sensitivity arm with expbeta(g_prior_wide) on g
# Note: in mirt, expbeta applies plogis() before the Beta prior because g is
# stored internally on the logit scale (see vignettes/guessing_compute.R).
fit_models_floor <- function(items, m, g_prior = c(5, 17),
                             g_prior_wide = c(2, 17), em_cycles = 10000L) {
  if (!exists("fit_1plg", mode = "function") &&
      file.exists("vignettes/guessing_helpers.R")) {
    source("vignettes/guessing_helpers.R")
  }
  if (!exists("fit_1plg", mode = "function")) {
    stop("fit_1plg() is unavailable; install mirt and source vignettes/guessing_helpers.R")
  }
  J <- ncol(items)
  ctl <- list(NCYCLES = em_cycles)

  m_rasch <- tryCatch(
    mirt::mirt(items, 1, itemtype = "Rasch", technical = ctl, verbose = FALSE),
    error = function(e) NULL
  )
  m_1plg <- tryCatch(
    fit_1plg(items, m, em_cycles = em_cycles),
    error = function(e) NULL
  )
  s_2pl <- paste0(
    "F = 1-", J, "\n",
    "PRIOR = (1-", J, ", a1, lnorm, 0.0, 1.0)"
  )
  m_2pl <- tryCatch(
    mirt::mirt(items, mirt::mirt.model(s_2pl), itemtype = "2PL",
               method = "EM", technical = ctl, verbose = FALSE),
    error = function(e) NULL
  )
  s_3pl <- paste0(
    "F = 1-", J, "\n",
    "PRIOR = (1-", J, ", a1, lnorm, 0.0, 1.0), ",
    "(1-", J, ", g, expbeta, ", g_prior[1], ", ", g_prior[2], ")"
  )
  m_3pl <- tryCatch(
    mirt::mirt(items, mirt::mirt.model(s_3pl), itemtype = "3PL",
               method = "EM", technical = ctl, verbose = FALSE),
    error = function(e) NULL
  )
  s_3plw <- paste0(
    "F = 1-", J, "\n",
    "PRIOR = (1-", J, ", a1, lnorm, 0.0, 1.0), ",
    "(1-", J, ", g, expbeta, ", g_prior_wide[1], ", ", g_prior_wide[2], ")"
  )
  m_3pl_wide <- tryCatch(
    mirt::mirt(items, mirt::mirt.model(s_3plw), itemtype = "3PL",
               method = "EM", technical = ctl, verbose = FALSE),
    error = function(e) NULL
  )

  list(
    rasch      = m_rasch,
    `1plg`     = m_1plg,
    `2pl`      = m_2pl,
    `3pl`      = m_3pl,
    `3pl_wide` = m_3pl_wide
  )
}

.safe_imv <- function(y, p0, p1) {
  if (is.null(p0) || is.null(p1) || anyNA(p0) || anyNA(p1)) return(NA_real_)
  irw::irw_imv(y, p0, p1)
}

.is_converged <- function(fit) {
  !is.null(fit) && isTRUE(mirt::extract.mirt(fit, "converged"))
}

# Cross-validated IMV across the five floor-check arms on one long 0/1 matrix.
# First RNG draw is the fold assignment, matching cv_imv() so callers control
# folds through set.seed() under L'Ecuyer-CMRG.
cv_imv_floor <- function(df, m, nfold = NFOLD, g_prior = c(5, 17),
                         g_prior_wide = c(2, 17), em_cycles = 10000L) {
  fold <- sample(rep_len(seq_len(nfold), nrow(df)))
  per_fold <- vector("list", nfold)

  for (k in seq_len(nfold)) {
    train <- df[fold != k, , drop = FALSE]
    test  <- df[fold == k, , drop = FALSE]

    keep <- train |>
      dplyr::group_by(item) |>
      dplyr::summarise(v = dplyr::n_distinct(resp) == 2, .groups = "drop") |>
      dplyr::filter(v) |>
      dplyr::pull(item)
    n_item_dropped <- dplyr::n_distinct(train$item) - length(keep)
    train <- train[train$item %in% keep, , drop = FALSE]
    test  <- test[test$item %in% keep & test$id %in% train$id, , drop = FALSE]

    wide  <- suppressMessages(irw::irw_long2resp(train, id_density_threshold = NULL, agg_method = "first"))
    items <- wide[, setdiff(names(wide), "id"), drop = FALSE]

    t0   <- Sys.time()
    fits <- fit_models_floor(items, m = m, g_prior = g_prior,
                             g_prior_wide = g_prior_wide, em_cycles = em_cycles)
    p    <- lapply(fits, function(f) {
      tryCatch(
        predict_test(f, wide = wide, test = test),
        error = function(e) rep(NA_real_, nrow(test))
      )
    })

    per_fold[[k]] <- tibble::tibble(
      fold          = k,
      n_test        = nrow(test),
      n_item_dropped = n_item_dropped,
      g12           = .safe_imv(test$resp, p$rasch,    p$`2pl`),
      gg            = .safe_imv(test$resp, p$rasch,    p$`1plg`),
      r23           = .safe_imv(test$resp, p$`2pl`,    p$`3pl`),
      rg2           = .safe_imv(test$resp, p$`1plg`,   p$`2pl`),
      g3            = .safe_imv(test$resp, p$rasch,    p$`3pl`),
      r23_wide      = .safe_imv(test$resp, p$`2pl`,    p$`3pl_wide`),
      g3_wide       = .safe_imv(test$resp, p$rasch,    p$`3pl_wide`),
      conv_rasch    = .is_converged(fits$rasch),
      conv_1plg     = .is_converged(fits$`1plg`),
      conv_2pl      = .is_converged(fits$`2pl`),
      conv_3pl      = .is_converged(fits$`3pl`),
      conv_3pl_wide = .is_converged(fits$`3pl_wide`),
      secs          = as.numeric(difftime(Sys.time(), t0, units = "secs"))
    )
  }
  dplyr::bind_rows(per_fold)
}
