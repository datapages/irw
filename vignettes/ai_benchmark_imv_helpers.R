# ai_benchmark_imv_helpers.R
#
# Shared fitting and draw helpers extracted from ai_benchmark_imv_compute.R
# (commit a61a627) so offline checks and exploratory follow-up scripts can
# reuse the exact Study 1 pipeline.

MIN_OUTCOME <- 5
NFOLD       <- 5

# A stable integer seed per matrix, so a single matrix can be rerun on its own.
seed_for <- function(key) {
  x <- utf8ToInt(key)
  as.integer(sum(x * seq_along(x)) %% .Machine$integer.max)
}

# Collapse obvious aliases: case, provider suffixes like ":0", and trailing
# dates or "-preview". Used only to report how many distinct models remain
# and to check consistency of model-family maps.
alias_key <- function(x) {
  x <- tolower(x)
  x <- sub(":[0-9]+$", "", x)
  x <- sub("-preview(-[0-9]{2}-[0-9]{4})?$", "", x)
  x <- sub("-(20[0-9]{2}-?[0-9]{2}-?[0-9]{2}|[0-9]{4})$", "", x)
  x
}

# Items with at least MIN_OUTCOME of each response.
varying_items <- function(df) {
  df |>
    dplyr::group_by(item) |>
    dplyr::summarise(n1 = sum(resp == 1), n0 = sum(resp == 0), .groups = "drop") |>
    dplyr::filter(n1 >= MIN_OUTCOME, n0 >= MIN_OUTCOME) |>
    dplyr::pull(item)
}

# Model specifications. The 2PL and the second factor get the same lognormal
# slope prior used in imv.qmd; the second-factor slopes get a normal prior so
# they can be negative. Item 1 loads only on F1, mirt's usual exploratory
# identification. Predictions do not depend on rotation.
fit_models <- function(items) {
  J <- ncol(items)
  ctl <- list(NCYCLES = 10000)
  m_rasch <- mirt::mirt(items, 1, itemtype = "Rasch", verbose = FALSE)
  m_2pl <- mirt::mirt(
    items,
    mirt::mirt.model(paste0(
      "F = 1-", J, "\n",
      "PRIOR = (1-", J, ", a1, lnorm, 0.0, 1.0)"
    )),
    itemtype = "2PL", method = "EM", technical = ctl, verbose = FALSE
  )
  m_2f <- mirt::mirt(
    items,
    mirt::mirt.model(paste0(
      "F1 = 1-", J, "\n",
      "F2 = 2-", J, "\n",
      "PRIOR = (1-", J, ", a1, lnorm, 0.0, 1.0),",
      " (2-", J, ", a2, norm, 0.0, 1.0)"
    )),
    itemtype = "2PL", method = "EM", technical = ctl, verbose = FALSE
  )
  list(rasch = m_rasch, `2pl` = m_2pl, `2f` = m_2f)
}

# Resolve wide-matrix column names against raw item ids under both pre-#3221
# irw_long2resp() ("item_<id>") and post-#3221 irw_long2resp() (raw "<id>").
.resolve_item_ids <- function(cols, known_ids) {
  cols <- as.character(cols)
  known <- as.character(known_ids)
  if (all(cols %in% known)) return(cols)
  stripped <- sub("^item_", "", cols)
  if (all(stripped %in% known)) return(stripped)
  ifelse(cols %in% known, cols, stripped)
}

# P(resp = 1) for held-out (id, item) rows from a model fit to `wide`.
# irw_predict() only handles unidimensional models, so all three models go
# through this one path: EAP scores, then each item's trace line.
predict_test <- function(model, wide, test) {
  if (is.null(model)) return(rep(NA_real_, nrow(test)))
  theta <- mirt::fscores(model, method = "EAP", verbose = FALSE)
  row   <- match(test$id, wide$id)
  cols  <- colnames(model@Data$data)
  p <- numeric(nrow(test))
  for (j in unique(test$item)) {
    j_chr <- as.character(j)
    k <- match(j_chr, cols)
    if (is.na(k)) k <- match(paste0("item_", j_chr), cols)
    if (is.na(k)) stop("Item '", j_chr, "' not found in model columns")
    idx <- which(test$item == j)
    tr  <- mirt::probtrace(mirt::extract.item(model, k), theta[row[idx], , drop = FALSE])
    p[idx] <- tr[, 2]
  }
  p
}

# Cross-validated IMV for one long 0/1 matrix. One response-level fold
# assignment is shared by all three models, so both comparisons are scored on
# identical held-out responses.
cv_imv <- function(df, nfold = NFOLD) {
  fold <- sample(rep_len(seq_len(nfold), nrow(df)))
  per_fold <- vector("list", nfold)
  for (k in seq_len(nfold)) {
    train <- df[fold != k, ]
    test  <- df[fold == k, ]

    # An item that happens to lose all its 0s or 1s to the test fold can't be
    # fit; drop it from this fold for every model alike.
    keep <- train |>
      dplyr::group_by(item) |>
      dplyr::summarise(v = dplyr::n_distinct(resp) == 2, .groups = "drop") |>
      dplyr::filter(v) |>
      dplyr::pull(item)
    n_item_dropped <- dplyr::n_distinct(train$item) - length(keep)
    train <- train[train$item %in% keep, ]
    test  <- test[test$item %in% keep & test$id %in% train$id, ]

    wide  <- suppressMessages(irw::irw_long2resp(train, id_density_threshold = NULL, agg_method = "first"))
    items <- wide[, setdiff(names(wide), "id"), drop = FALSE]

    t0   <- Sys.time()
    fits <- fit_models(items)
    p    <- purrr::map(fits, predict_test, wide = wide, test = test)

    per_fold[[k]] <- tibble::tibble(
      fold            = k,
      n_test          = nrow(test),
      n_item_dropped  = n_item_dropped,
      imv_rasch_2pl   = irw::irw_imv(test$resp, p$rasch, p$`2pl`),
      imv_2pl_2f      = irw::irw_imv(test$resp, p$`2pl`, p$`2f`),
      converged_rasch = mirt::extract.mirt(fits$rasch, "converged"),
      converged_2pl   = mirt::extract.mirt(fits$`2pl`, "converged"),
      converged_2f    = mirt::extract.mirt(fits$`2f`, "converged"),
      secs            = as.numeric(difftime(Sys.time(), t0, units = "secs"))
    )
  }
  dplyr::bind_rows(per_fold)
}

# Replicate Study 1's item-draw RNG state for an AI matrix. Study 1 ran
# fit_matrix() inside furrr workers with seed = TRUE, which sets the active
# generator to L'Ecuyer-CMRG; setting that kind explicitly ensures sequential
# runs draw identical item subsets and folds for the same key.
draw_matrix <- function(df, key, j = NULL) {
  RNGkind("L'Ecuyer-CMRG")
  set.seed(seed_for(key))
  passing <- varying_items(df)
  if (!is.null(j) && !is.na(j) && length(passing) > j) {
    passing <- sample(passing, as.integer(j))
  }
  df[df$item %in% passing, c("id", "item", "resp"), drop = FALSE]
}

# Reproduction-gate bands comparing a recomputed Study 1 IMV to the stored value.
classify_repro <- function(diff, same_counts) {
  if (!isTRUE(same_counts) || is.na(diff) || !is.finite(diff) || diff >= 1e-3) {
    return("fail")
  }
  if (diff < 1e-6) return("clean")
  "investigate"
}
