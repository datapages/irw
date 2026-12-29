# dimensionality_helpers.R
#
# Shared by the dimensionality scripts (and meant for local_dependence, which
# describes the same tables): how a table becomes a respondent-by-item matrix,
# and how the matrix becomes the two diagnostics. Everything random is seeded
# from the table's name, so a table's result does not depend on which other
# tables ran, in what order, or on how many workers.

suppressPackageStartupMessages({ library(psych); library(data.table) })

MIN_ITEMS         <- 5
MAX_ITEMS         <- 40      # correlation matrices + parallel analysis scale poorly beyond this
MIN_PARTICIPANTS  <- 200
MAX_N             <- 10000   # respondents kept per table
MIN_ID_DENSITY    <- 0.1     # respondents answering fewer than this share of items are dropped
MIN_PAIR_N        <- 100     # respondents every pair of items must share
MAX_CONFLICT      <- 0.05    # share of person-item cells with contradictory repeats a table may have
RATIO_CUTOFF      <- 4       # reference line, not a rule

seed_of <- function(name) {
  strtoi(substr(digest::digest(enc2utf8(name), algo = "sha256", serialize = FALSE), 1, 7), 16L)
}

# A skip is a result with a reason, never a silent gap.
skip <- function(reason, detail = "") structure(list(reason = reason, detail = detail), class = "dim_skip")
is_skip <- function(x) inherits(x, "dim_skip")

# Long table -> list(resp = matrix, facts about what was done), or a skip.
#
# One occasion per person: where a table has waves, the wave with the most
# responses is kept. Repeats left after that (raters, trials, stray duplicate
# rows) are never averaged, because a mean of two answers is not an answer
# anybody gave. Repeats that agree collapse to one; cells whose repeats
# disagree are set to missing, and a table with many of them is skipped.
build_matrix <- function(df, name, max_n = MAX_N) {
  d <- as.data.table(df)
  d <- d[!is.na(id) & !is.na(item)]
  d[, resp := suppressWarnings(as.numeric(resp))]
  d <- d[!is.na(resp)]
  if (!nrow(d)) return(skip("no_numeric_responses"))
  wave_used <- NA_character_; n_waves <- NA_integer_
  if ("wave" %in% names(d) && any(!is.na(d$wave))) {
    d[, wave := as.character(wave)]
    w <- d[!is.na(wave), .N, by = wave][order(-N, wave, method = "radix")]
    wave_used <- w$wave[1]; n_waves <- nrow(w)
    d <- d[wave == wave_used]
  }
  d[, `:=`(id = as.character(id), item = as.character(item))]
  cells <- unique(d[, .(id, item, resp)])
  dup   <- cells[, .N, by = .(id, item)]
  conflict <- mean(dup$N > 1)
  if (conflict > MAX_CONFLICT)
    return(skip("repeated_responses", sprintf("%.0f%% of person-item cells have differing repeats", 100 * conflict)))
  cells <- cells[dup[N == 1], on = .(id, item)]
  items <- sort(unique(cells$item), method = "radix")
  ids   <- sort(unique(cells$id), method = "radix")
  m <- matrix(NA_real_, length(ids), length(items), dimnames = list(NULL, items))
  m[cbind(match(cells$id, ids), match(cells$item, items))] <- cells$resp
  keep <- rowMeans(!is.na(m)) >= MIN_ID_DENSITY
  m <- m[keep, , drop = FALSE]; ids <- ids[keep]
  n_full <- nrow(m)
  if (n_full > max_n) {
    set.seed(seed_of(name)); s <- sort(sample.int(n_full, max_n))
    m <- m[s, , drop = FALSE]; ids <- ids[s]
  }
  list(resp = m, ids = ids, n_full = n_full, wave_used = wave_used, n_waves = n_waves,
       prop_conflict = conflict)
}

drop_constant <- function(m) {
  m[, apply(m, 2, function(x) length(unique(x[!is.na(x)])) > 1), drop = FALSE]
}

# Correlation matrix, eigenvalues and parallel analysis for one matrix.
diagnose <- function(m, name) {
  # psych forks its own workers for polychoric() and fa.parallel(). Forked workers
  # draw their own seeds, so set.seed() only holds with a single core here; the
  # parallelism is across tables instead.
  old <- options(mc.cores = 1); on.exit(options(old))
  m <- drop_constant(m)
  if (ncol(m) < MIN_ITEMS) return(skip("too_few_items", paste(ncol(m), "items that vary")))
  if (nrow(m) < 100)       return(skip("too_few_respondents", paste(nrow(m), "respondents")))
  # Separate forms or heavy routing leave item pairs that few or no people
  # answered together; a correlation from a handful of people is noise.
  n_pair <- crossprod(!is.na(m)); min_pair <- min(n_pair[upper.tri(n_pair)])
  if (min_pair < MIN_PAIR_N)
    return(skip("items_rarely_answered_together",
                sprintf("some item pair has only %d shared respondents", as.integer(min_pair))))
  k   <- length(unique(m[!is.na(m)]))
  err <- ""
  try_cor <- function(expr) tryCatch(suppressWarnings(suppressMessages(expr)),
                                     error = function(e) { err <<- conditionMessage(e); NULL })
  bad <- function(R) is.null(R) || anyNA(R)
  if (k <= 10) {
    # psych's default continuity correction (0.5) can fail outright when items
    # have different numbers of categories; its own advice then is correct = 0.
    method <- if (k == 2) "tetrachoric" else "polychoric"
    est <- function(correct) try_cor(
      if (k == 2) tetrachoric(m, correct = correct)$rho
      else polychoric(m, max.cat = 10, correct = correct, progress = FALSE)$rho)
    R <- est(0.5)
    if (bad(R)) { R <- est(0); method <- paste(method, "(correct = 0)") }
  } else {
    method <- "pearson"; R <- try_cor(cor(m, use = "pairwise.complete.obs"))
  }
  if (is.null(R))  return(skip("correlation_failed", paste0(method, ": ", err)))
  if (anyNA(R))    return(skip("correlation_has_missing_values", method))
  ev <- eigen(R, symmetric = TRUE, only.values = TRUE)$values
  # fa.parallel() prints its verdict; keep it out of the log.
  set.seed(seed_of(name))
  pa <- NULL
  invisible(capture.output(pa <- try_cor(
    fa.parallel(R, n.obs = nrow(m), fa = "fa", plot = FALSE))))
  list(
    facts = list(n_items = ncol(m), n_participants = nrow(m), n_categories = k,
                 cor_method = method, min_pair_n = min_pair, density = mean(!is.na(m)),
                 ratio_12 = ev[1] / ev[2], prop_var_1 = ev[1] / sum(ev),
                 nfact_suggested = if (is.null(pa)) NA_integer_ else as.integer(pa$nfact)),
    eigenvalues = ev, cormat = R)
}
