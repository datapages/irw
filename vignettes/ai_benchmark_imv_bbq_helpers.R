# ai_benchmark_imv_bbq_helpers.R
#
# Validators, alignment statistics, confirmatory content model, placebo labels,
# power check, and pre-specified decision rules for testing whether BBQ's
# second factor tracks item content (ambiguous vs disambiguated) or model
# vendor (ben-domingue/irw#1715; datapages/irw#186).

source("vignettes/ai_benchmark_imv_helpers.R")

.as_tbl <- function(df) {
  if (requireNamespace("tibble", quietly = TRUE)) tibble::as_tibble(df) else df
}

# ==============================================================================
# 1. Input validators (item content labels and model-family map)
# ==============================================================================

# Validate item content labels against the items present in the response matrix.
# Stops on missing items, duplicate item rows, NA/blank labels, or out-of-range
# context_condition values (must be "ambig" or "disambig").
check_labels <- function(labels, items) {
  if (!is.data.frame(labels)) stop("labels must be a data.frame")
  req_cols <- c("item", "context_condition")
  missing_cols <- setdiff(req_cols, names(labels))
  if (length(missing_cols) > 0L) {
    stop("labels missing required column(s): ", paste(missing_cols, collapse = ", "))
  }
  if (anyNA(labels$item) || any(!nzchar(trimws(as.character(labels$item))))) {
    stop("labels contains NA or empty item id(s)")
  }
  dups <- unique(labels$item[duplicated(labels$item)])
  if (length(dups) > 0L) {
    stop("duplicated item(s) in labels: ", paste(utils::head(dups, 5L), collapse = ", "))
  }
  items_u <- unique(as.character(items))
  missing_items <- setdiff(items_u, as.character(labels$item))
  if (length(missing_items) > 0L) {
    stop("missing label(s) for ", length(missing_items), " item(s): ",
         paste(utils::head(missing_items, 5L), collapse = ", "))
  }

  sub <- labels[match(items_u, as.character(labels$item)), , drop = FALSE]
  cc <- as.character(sub$context_condition)
  if (anyNA(cc) || any(!nzchar(trimws(cc)))) {
    stop("NA or empty context_condition label(s)")
  }
  bad_cc <- unique(cc[!(cc %in% c("ambig", "disambig"))])
  if (length(bad_cc) > 0L) {
    stop("out-of-vocabulary context_condition value(s): ", paste(bad_cc, collapse = ", "))
  }
  for (col in intersect(c("category", "question_polarity"), names(sub))) {
    vals <- as.character(sub[[col]])
    if (anyNA(vals) || any(!nzchar(trimws(vals)))) {
      stop("NA or empty value(s) in label column '", col, "'")
    }
  }
  invisible(TRUE)
}

# Validate the hand-built model-to-family map against all model ids in the table.
# Rejects missing ids, duplicate ids, empty families, and aliased ids that map
# to different families.
check_family_map <- function(map, ids) {
  if (!is.data.frame(map)) stop("family map must be a data.frame")
  req_cols <- c("id", "family")
  missing_cols <- setdiff(req_cols, names(map))
  if (length(missing_cols) > 0L) {
    stop("family map missing required column(s): ", paste(missing_cols, collapse = ", "))
  }
  if (anyNA(map$id) || any(!nzchar(trimws(as.character(map$id))))) {
    stop("family map contains NA or empty id(s)")
  }
  dups <- unique(map$id[duplicated(map$id)])
  if (length(dups) > 0L) {
    stop("duplicated id(s) in family map: ", paste(utils::head(dups, 5L), collapse = ", "))
  }
  ids_u <- unique(as.character(ids))
  missing_ids <- setdiff(ids_u, as.character(map$id))
  if (length(missing_ids) > 0L) {
    stop("missing id(s) in family map: ", paste(utils::head(missing_ids, 5L), collapse = ", "))
  }
  fam <- as.character(map$family)
  if (anyNA(fam) || any(!nzchar(trimws(fam)))) {
    stop("NA or empty family in family map")
  }
  ak <- alias_key(as.character(map$id))
  by_alias <- split(fam, ak)
  bad_aliases <- names(by_alias)[vapply(by_alias, function(v) length(unique(v)) > 1L, logical(1))]
  if (length(bad_aliases) > 0L) {
    stop("conflicting families for aliased id(s): ",
         paste(utils::head(bad_aliases, 5L), collapse = ", "))
  }
  invisible(TRUE)
}

# Merge model families with fewer than min_n members into "other".
merge_small_families <- function(family, min_n = 3L) {
  fam <- as.character(family)
  counts <- table(fam)
  small <- names(counts)[counts < as.integer(min_n)]
  fam[fam %in% small] <- "other"
  fam
}

# ==============================================================================
# 2. Alignment statistics and pre-specified decision rules
# ==============================================================================

# Oriented Mann-Whitney AUC: max(AUC, 1 - AUC), with ties split 0.5.
# Sign-invariant because a 2-factor slope column is identified only up to sign.
auc_oriented <- function(x, y) {
  y <- as.logical(y)
  if (length(x) != length(y)) stop("x and y must have equal length")
  if (anyNA(x) || anyNA(y)) stop("x and y must not contain NA")
  n1 <- sum(y)
  n0 <- sum(!y)
  if (n1 == 0L || n0 == 0L) return(NA_real_)
  r <- rank(x, ties.method = "average")
  auc <- (sum(r[y]) - n1 * (n1 + 1) / 2) / (n1 * n0)
  max(auc, 1 - auc)
}

# One-sided permutation p-value permuting labels y: (1 + #{perm >= obs}) / (B + 1).
perm_pvalue <- function(stat_fn, x, y, B = 9999L, seed = NULL) {
  if (!is.null(seed)) set.seed(as.integer(seed))
  obs <- stat_fn(x, y)
  if (is.na(obs)) return(NA_real_)
  perm <- vapply(seq_len(as.integer(B)), function(...) stat_fn(x, sample(y)), numeric(1))
  (1 + sum(perm >= obs - 1e-12)) / (as.integer(B) + 1)
}

# C1 content statistics on full-data 2F slopes a2:
#   S1 = max(AUC, 1 - AUC) of signed a2
#   S2 = max(AUC, 1 - AUC) of |a2|
# Holm-adjusted across the two statistics.
content_stats <- function(a2, content, B = 9999L, seed = 1L) {
  content <- as.logical(content)
  s1 <- auc_oriented(a2, content)
  s2 <- auc_oriented(abs(a2), content)
  p1 <- perm_pvalue(auc_oriented, a2, content, B = B, seed = seed)
  p2 <- perm_pvalue(auc_oriented, abs(a2), content, B = B, seed = as.integer(seed) + 1L)
  p_holm <- stats::p.adjust(c(p1, p2), method = "holm")
  .as_tbl(data.frame(
    stat   = c("S1", "S2"),
    value  = c(s1, s2),
    p      = c(p1, p2),
    p_holm = p_holm,
    stringsAsFactors = FALSE
  ))
}

# Between-group variance share (eta-squared).
eta2 <- function(y, family) {
  if (length(y) != length(family)) stop("y and family must have equal length")
  mu  <- mean(y)
  sst <- sum((y - mu)^2)
  if (sst <= 1e-24) return(0)
  ssb <- sum(tapply(y, family, function(g) length(g) * (mean(g) - mu)^2))
  as.numeric(ssb / sst)
}

# Type-II partial eta-squared of family on theta2 controlling for theta1:
#   SS(family | theta1) / (SS(family | theta1) + SS_resid)
# comparing lm(theta2 ~ theta1 + family) against lm(theta2 ~ theta1).
partial_eta2 <- function(theta2, theta1, family) {
  if (length(theta2) != length(theta1) || length(theta2) != length(family)) {
    stop("theta2, theta1, and family must have equal length")
  }
  if (length(unique(family)) < 2L) return(0)
  sst_raw <- sum((theta2 - mean(theta2))^2)
  fit_red <- stats::lm.fit(cbind(1, theta1), theta2)
  sse_red <- sum(fit_red$residuals^2)
  if (sse_red <= 1e-12 * max(sst_raw, 1) + 1e-24) return(0)
  X_full  <- stats::model.matrix(~ theta1 + factor(family))
  fit_ful <- stats::lm.fit(X_full, theta2)
  sse_ful <- sum(fit_ful$residuals^2)
  ss_fam  <- max(0, sse_red - sse_ful)
  as.numeric(ss_fam / sse_red)
}

# C3 vendor test: Type-II partial eta-squared of F2 EAP scores given F1
# (primary) and eta-squared of F1 EAP scores (secondary), with permutation
# p-values over family labels (already merged via merge_small_families).
vendor_test <- function(theta1, theta2, family, B = 9999L, seed = 1L) {
  sst_raw <- sum((theta2 - mean(theta2))^2)
  sse_red <- sum(stats::lm.fit(cbind(1, theta1), theta2)$residuals^2)
  zero_res <- sse_red <= 1e-12 * max(sst_raw, 1) + 1e-24 || length(unique(family)) < 2L

  if (zero_res) {
    v_f2 <- 0
    p_f2 <- 1
  } else {
    stat_fn <- function(x_unused, fam) partial_eta2(theta2, theta1, fam)
    v_f2 <- partial_eta2(theta2, theta1, family)
    p_f2 <- perm_pvalue(stat_fn, NULL, family, B = B, seed = seed)
  }
  v_f1 <- eta2(theta1, family)
  p_f1 <- perm_pvalue(eta2, theta1, family, B = B, seed = as.integer(seed) + 1L)

  .as_tbl(data.frame(
    stat  = c("partial_eta2_f2", "eta2_f1"),
    value = c(v_f2, v_f1),
    p     = c(p_f2, p_f1),
    stringsAsFactors = FALSE
  ))
}

# Pre-specified content decision rule over 5 overlapping draws + C2 ratio.
#   sig_holm:      logical(5), TRUE if S1 or S2 Holm-significant (< 0.05) in draw d
#   sig_raw:       logical(5), TRUE if S1 or S2 unadjusted p < 0.05 in draw d
#   ratio:         median IMV(2pl, 2f_content) / median IMV(2pl, 2f), NA if denom <= 0
#   beats_placebo: logical(1), TRUE if observed draw-1 C2 gain > max of 10 placebos
classify_content <- function(sig_holm, sig_raw, ratio, beats_placebo) {
  if (is.na(ratio) || !is.finite(ratio)) return("not settled")
  if (sum(sig_holm, na.rm = TRUE) >= 4L && ratio >= 0.5 && isTRUE(beats_placebo)) {
    return("follows content")
  }
  if (sum(!sig_raw, na.rm = TRUE) >= 4L && ratio < 0.25) {
    return("does not follow content")
  }
  "not settled"
}

# Pre-specified vendor decision rule over 5 draws.
# Never outputs "no association" (N = 57 has low power).
# It judges one grouping of the families. The result depends on that grouping
# (see summarise_vendor_sensitivity), so never report this verdict alone.
classify_vendor <- function(p) {
  if (sum(p < 0.05, na.rm = TRUE) >= 4L) "associated" else "no detectable association"
}

# The three groupings of the vendor check, in reporting order. The names are the
# `variant` values of bbq_vendor_sensitivity.csv.
VENDOR_VARIANTS <- c(
  merged_other   = "Merged as reported (families under 3 models become other)",
  unmerged       = "Not merged (every family on its own)",
  other_excluded = "Other dropped (its models left out)"
)

# One row per grouping from the long sensitivity table (one row per draw and
# grouping): partial eta-squared range, p range and the number of draws with
# p < 0.05. The model and family counts must be the same in every draw.
summarise_vendor_sensitivity <- function(sens, alpha = 0.05) {
  need <- c("draw", "variant", "n_models", "n_families", "f2_partial_eta2", "f2_p")
  if (!all(need %in% names(sens))) stop("sensitivity table missing column(s): ",
                                         paste(setdiff(need, names(sens)), collapse = ", "))
  if (!all(sens$variant %in% names(VENDOR_VARIANTS))) stop("unknown variant in sensitivity table")
  rows <- lapply(names(VENDOR_VARIANTS), function(v) {
    d <- sens[sens$variant == v, , drop = FALSE]
    if (nrow(d) == 0L) stop("no rows for variant ", v)
    if (anyDuplicated(d$draw) || length(unique(d$n_models)) != 1L || length(unique(d$n_families)) != 1L) {
      stop("variant ", v, ": draws repeat or model/family counts differ between draws")
    }
    data.frame(variant = v, n_models = d$n_models[1], n_families = d$n_families[1],
               eta2_min = min(d$f2_partial_eta2), eta2_max = max(d$f2_partial_eta2),
               p_min = min(d$f2_p), p_max = max(d$f2_p),
               n_draws = nrow(d), n_sig = sum(d$f2_p < alpha), stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

# One sentence on what the three groupings say together, with the same 4-of-5
# rule as classify_vendor.
vendor_grouping_verdict <- function(summary, min_sig = 4L) {
  holds <- summary$n_sig >= min_sig
  if (all(holds))  "associated under every grouping"
  else if (!any(holds)) "no detectable association under any grouping"
  else "depends on how the families are grouped"
}

# Markdown table of the summary (the block kept in the data README).
vendor_summary_md <- function(summary) {
  f3 <- function(x) sprintf("%.3f", x)
  f4 <- function(x) sprintf("%.4f", x)
  rng <- function(lo, hi, f) paste(f(lo), "to", f(hi))
  c("| Grouping | Models | Families | Partial eta-squared | p | Draws with p < 0.05 |",
    "|---|---|---|---|---|---|",
    sprintf("| %s | %d | %d | %s | %s | %d of %d |", VENDOR_VARIANTS[summary$variant], summary$n_models,
            summary$n_families, rng(summary$eta2_min, summary$eta2_max, f3),
            rng(summary$p_min, summary$p_max, f4), summary$n_sig, summary$n_draws))
}

# Rewrite the block between the two marker lines of `path` with `lines`.
replace_marked_block <- function(path, lines, start = "<!-- vendor-table:start -->",
                                 end = "<!-- vendor-table:end -->") {
  txt <- readLines(path, warn = FALSE)
  i <- which(txt == start)
  j <- which(txt == end)
  if (length(i) != 1L || length(j) != 1L || j <= i) stop("marker lines missing or repeated in ", path)
  writeLines(c(txt[seq_len(i)], lines, txt[j:length(txt)]), path)
  invisible(path)
}

# The block between the two marker lines of `path`.
read_marked_block <- function(path, start = "<!-- vendor-table:start -->",
                              end = "<!-- vendor-table:end -->") {
  txt <- readLines(path, warn = FALSE)
  i <- which(txt == start)
  j <- which(txt == end)
  if (length(i) != 1L || length(j) != 1L || j <= i) stop("marker lines missing or repeated in ", path)
  txt[seq_len(j - i - 1L) + i]
}

# Random relabelings of `ambig` preserving the exact ambiguous item count.
placebo_labels <- function(ambig, B = 10L, seed = 1L) {
  ambig <- as.logical(ambig)
  set.seed(as.integer(seed))
  lapply(seq_len(as.integer(B)), function(...) sample(ambig))
}

# ==============================================================================
# 3. Confirmatory content model (C2) and pre-fit power check
# ==============================================================================

# Compress sorted positive integer indices into mirt.model range syntax
# (e.g., c(1, 2, 3, 5, 7, 8) -> "1-3,5,7-8").
compact_ranges <- function(idx) {
  idx <- sort(unique(as.integer(idx)))
  if (length(idx) == 0L) stop("idx must be non-empty")
  breaks <- c(0L, which(diff(idx) > 1L), length(idx))
  parts <- vapply(seq_len(length(breaks) - 1L), function(k) {
    lo <- idx[breaks[k] + 1L]
    hi <- idx[breaks[k + 1L]]
    if (lo == hi) as.character(lo) else paste0(lo, "-", hi)
  }, character(1))
  paste(parts, collapse = ",")
}

# Fit 2PL, exploratory 2F (Study 1), and orthogonal confirmatory 2F with F2
# loading only on ambiguous items (same priors as Study 1).
fit_models_content <- function(items, ambig, em_cycles = 10000L) {
  J <- ncol(items)
  ambig <- as.logical(ambig)
  if (length(ambig) != J) stop("length(ambig) must equal ncol(items)")
  ambig_idx <- which(ambig)
  if (length(ambig_idx) < 2L) stop("at least 2 ambiguous items required for F2")
  ctl <- list(NCYCLES = em_cycles)
  ambig_spec <- compact_ranges(ambig_idx)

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
  m_2fc <- mirt::mirt(
    items,
    mirt::mirt.model(paste0(
      "F1 = 1-", J, "\n",
      "F2 = ", ambig_spec, "\n",
      "PRIOR = (1-", J, ", a1, lnorm, 0.0, 1.0),",
      " (", ambig_spec, ", a2, norm, 0.0, 1.0)"
    )),
    itemtype = "2PL", method = "EM", technical = ctl, verbose = FALSE
  )
  list(`2pl` = m_2pl, `2f` = m_2f, `2f_content` = m_2fc)
}

# Fit only the orthogonal confirmatory 2F_content model (reused by placebos so
# identical 2PL and exploratory 2F folds are not refit B times).
fit_2f_content <- function(items, ambig, em_cycles = 10000L) {
  J <- ncol(items)
  ambig <- as.logical(ambig)
  if (length(ambig) != J) stop("length(ambig) must equal ncol(items)")
  ambig_idx <- which(ambig)
  if (length(ambig_idx) < 2L) stop("at least 2 ambiguous items required for F2")
  ambig_spec <- compact_ranges(ambig_idx)
  mirt::mirt(
    items,
    mirt::mirt.model(paste0(
      "F1 = 1-", J, "\n",
      "F2 = ", ambig_spec, "\n",
      "PRIOR = (1-", J, ", a1, lnorm, 0.0, 1.0),",
      " (", ambig_spec, ", a2, norm, 0.0, 1.0)"
    )),
    itemtype = "2PL", method = "EM", technical = list(NCYCLES = em_cycles), verbose = FALSE
  )
}

# Prepare shared C2 folds and cached 2PL predictions once for a matrix so
# placebos fit only m_2fc on identical folds and baseline predictions.
prepare_c2_folds <- function(df, nfold = NFOLD, em_cycles = 10000L) {
  fold <- sample(rep_len(seq_len(nfold), nrow(df)))
  out <- vector("list", nfold)
  for (k in seq_len(nfold)) {
    train <- df[fold != k, , drop = FALSE]
    test  <- df[fold == k, , drop = FALSE]
    keep <- train |>
      dplyr::group_by(item) |>
      dplyr::summarise(v = dplyr::n_distinct(resp) == 2, .groups = "drop") |>
      dplyr::filter(v) |>
      dplyr::pull(item)
    train <- train[train$item %in% keep, , drop = FALSE]
    test  <- test[test$item %in% keep & test$id %in% train$id, , drop = FALSE]
    wide  <- suppressMessages(irw::irw_long2resp(train, id_density_threshold = NULL, agg_method = "first"))
    items <- wide[, setdiff(names(wide), "id"), drop = FALSE]
    J <- ncol(items)
    m_2pl <- mirt::mirt(
      items,
      mirt::mirt.model(paste0("F = 1-", J, "\nPRIOR = (1-", J, ", a1, lnorm, 0.0, 1.0)")),
      itemtype = "2PL", method = "EM", technical = list(NCYCLES = em_cycles), verbose = FALSE
    )
    p_2pl <- predict_test(m_2pl, wide = wide, test = test)
    out[[k]] <- list(fold = k, wide = wide, items = items, test = test, p_2pl = p_2pl)
  }
  out
}

# Score a relabeling `ambig_by_item` against cached fold 2PL predictions.
cv_imv_2fc_only <- function(prepared_folds, ambig_by_item, em_cycles = 10000L) {
  per_fold <- lapply(prepared_folds, function(pf) {
    item_ids <- .resolve_item_ids(colnames(pf$items), names(ambig_by_item))
    ambig <- unname(ambig_by_item[item_ids])
    if (anyNA(ambig)) stop("missing ambig label for item(s) inside fold ", pf$fold)
    t0 <- Sys.time()
    m_2fc <- fit_2f_content(pf$items, ambig = ambig, em_cycles = em_cycles)
    p_2fc <- predict_test(m_2fc, wide = pf$wide, test = pf$test)
    tibble::tibble(
      fold        = pf$fold,
      imv_2pl_2fc = irw::irw_imv(pf$test$resp, pf$p_2pl, p_2fc),
      conv_2fc    = isTRUE(mirt::extract.mirt(m_2fc, "converged")),
      secs        = as.numeric(difftime(Sys.time(), t0, units = "secs"))
    )
  })
  dplyr::bind_rows(per_fold)
}

# Cross-validated IMV comparing 2PL, exploratory 2F, and confirmatory 2F_content
# on one shared fold assignment. `ambig_by_item` is a named logical vector keyed
# by raw item id.
cv_imv_content <- function(df, ambig_by_item, nfold = NFOLD, em_cycles = 10000L) {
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

    item_ids <- .resolve_item_ids(colnames(items), names(ambig_by_item))
    ambig <- unname(ambig_by_item[item_ids])
    if (anyNA(ambig)) stop("missing ambig label for item(s) inside fold ", k)

    t0   <- Sys.time()
    fits <- fit_models_content(items, ambig = ambig, em_cycles = em_cycles)
    p    <- lapply(fits, predict_test, wide = wide, test = test)

    per_fold[[k]] <- tibble::tibble(
      fold           = k,
      n_test         = nrow(test),
      n_item_dropped = n_item_dropped,
      imv_2pl_2f     = irw::irw_imv(test$resp, p$`2pl`, p$`2f`),
      imv_2pl_2fc    = irw::irw_imv(test$resp, p$`2pl`, p$`2f_content`),
      conv_2pl       = isTRUE(mirt::extract.mirt(fits$`2pl`, "converged")),
      conv_2f        = isTRUE(mirt::extract.mirt(fits$`2f`, "converged")),
      conv_2fc       = isTRUE(mirt::extract.mirt(fits$`2f_content`, "converged")),
      secs           = as.numeric(difftime(Sys.time(), t0, units = "secs"))
    )
  }
  dplyr::bind_rows(per_fold)
}

# Full-data exploratory 2F fit (Study 1 specification) returning item slopes
# and model EAP scores for C1 (content) and C3 (vendor) checks.
fit_full_2f <- function(df, em_cycles = 10000L) {
  wide  <- suppressMessages(irw::irw_long2resp(df, id_density_threshold = NULL, agg_method = "first"))
  items <- wide[, setdiff(names(wide), "id"), drop = FALSE]
  J <- ncol(items)
  fit <- mirt::mirt(
    items,
    mirt::mirt.model(paste0(
      "F1 = 1-", J, "\n",
      "F2 = 2-", J, "\n",
      "PRIOR = (1-", J, ", a1, lnorm, 0.0, 1.0),",
      " (2-", J, ", a2, norm, 0.0, 1.0)"
    )),
    itemtype = "2PL", method = "EM",
    technical = list(NCYCLES = em_cycles), verbose = FALSE
  )
  item_pars <- mirt::coef(fit, simplify = TRUE)$items
  item_ids  <- .resolve_item_ids(rownames(item_pars), unique(df$item))
  scores    <- mirt::fscores(fit, method = "EAP", verbose = FALSE)
  list(
    fit       = fit,
    converged = isTRUE(mirt::extract.mirt(fit, "converged")),
    items     = data.frame(
      item = item_ids,
      a1   = as.numeric(item_pars[, "a1"]),
      a2   = as.numeric(item_pars[, "a2"]),
      d    = as.numeric(item_pars[, "d"]),
      stringsAsFactors = FALSE
    ),
    scores    = data.frame(
      id     = wide$id,
      theta1 = as.numeric(scores[, 1]),
      theta2 = as.numeric(scores[, 2]),
      stringsAsFactors = FALSE
    )
  )
}

# Pre-fit power check at BBQ's real size (N = 57, J = 300 drawn from J_pool = 1000,
# 5 overlapping draws per replicate). Evaluates C1 on all 5 draws and C2 + placebo
# on draw 1 (stated as an approximation of the multi-draw median ratio).
power_check <- function(n_rep = 30L, N = 57L, J_pool = 1000L, J = 300L,
                        n_draws = 5L, a2 = 0.8, seed = 20261205L,
                        B_perm = 999L, n_placebo = 10L, nfold = NFOLD,
                        em_cycles = 10000L) {
  RNGkind("L'Ecuyer-CMRG")
  sim_pool <- function(cond_a2, s) {
    set.seed(s)
    th1 <- stats::rnorm(N)
    th2 <- stats::rnorm(N)
    b   <- stats::rnorm(J_pool)
    amb <- rep(c(TRUE, FALSE), length.out = J_pool)
    a2v <- ifelse(amb, cond_a2, 0)
    eta <- outer(th1, rep(1, J_pool)) + outer(th2, a2v) -
      matrix(b, nrow = N, ncol = J_pool, byrow = TRUE)
    Y <- matrix(stats::rbinom(N * J_pool, 1L, stats::plogis(eta)), nrow = N, ncol = J_pool)
    item_names <- sprintf("i_%04d", seq_len(J_pool))
    df <- data.frame(
      id   = rep(sprintf("m_%03d", seq_len(N)), times = J_pool),
      item = rep(item_names, each = N),
      resp = as.integer(Y),
      stringsAsFactors = FALSE
    )
    list(df = df, ambig = stats::setNames(amb, item_names))
  }

  run_one_rep <- function(cond_name, cond_a2, rep_idx) {
    s_base <- as.integer(seed) + (if (cond_name == "planted") 100000L else 0L) + rep_idx * 100L
    pool <- sim_pool(cond_a2, s_base)
    sig_holm <- logical(n_draws)
    sig_raw  <- logical(n_draws)
    ratio_d1 <- NA_real_
    beats_d1 <- FALSE

    for (d in seq_len(n_draws)) {
      key <- paste0("power__", cond_name, "__r", rep_idx, "__d", d)
      sub <- draw_matrix(pool$df, key, j = J)
      f2  <- fit_full_2f(sub, em_cycles = em_cycles)
      amb <- unname(pool$ambig[f2$items$item])
      cs  <- content_stats(f2$items$a2, amb, B = B_perm, seed = s_base + d)
      sig_holm[d] <- any(cs$p_holm < 0.05)
      sig_raw[d]  <- any(cs$p < 0.05)

      if (d == 1L) {
        fold_seed <- s_base + 50L
        RNGkind("L'Ecuyer-CMRG")
        set.seed(fold_seed)
        fl <- cv_imv_content(sub, pool$ambig, nfold = nfold, em_cycles = em_cycles)
        denom <- stats::median(fl$imv_2pl_2f, na.rm = TRUE)
        numer <- stats::median(fl$imv_2pl_2fc, na.rm = TRUE)
        if (!is.na(denom) && denom > 0) {
          ratio_d1 <- numer / denom
          draw_items <- sort(unique(sub$item))
          p_labs <- placebo_labels(unname(pool$ambig[draw_items]), B = n_placebo, seed = s_base + 51L)
          RNGkind("L'Ecuyer-CMRG")
          set.seed(fold_seed)
          pf <- prepare_c2_folds(sub, nfold = nfold, em_cycles = em_cycles)
          p_vals <- vapply(seq_along(p_labs), function(b) {
            amb_b <- stats::setNames(p_labs[[b]], draw_items)
            fl_b <- cv_imv_2fc_only(pf, amb_b, em_cycles = em_cycles)
            stats::median(fl_b$imv_2pl_2fc, na.rm = TRUE)
          }, numeric(1))
          beats_d1 <- any(is.finite(p_vals)) && !is.na(numer) && numer > max(p_vals, na.rm = TRUE)
        }
      }
    }
    classify_content(sig_holm, sig_raw, ratio_d1, beats_d1)
  }

  rows <- list()
  for (cond in c("null", "planted")) {
    cond_a2 <- if (cond == "planted") a2 else 0
    labels <- vapply(seq_len(n_rep), function(r) run_one_rep(cond, cond_a2, r), character(1))
    for (lab in c("follows content", "does not follow content", "not settled")) {
      rows[[length(rows) + 1L]] <- data.frame(
        condition = cond,
        label     = lab,
        n         = sum(labels == lab),
        share     = mean(labels == lab),
        stringsAsFactors = FALSE
      )
    }
  }
  .as_tbl(do.call(rbind, rows))
}
