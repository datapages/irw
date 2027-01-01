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
MAX_TABLES        <- 1000    # tables analysed: one from each of this many studies
PA_SIMS           <- 100     # shuffled copies of each table in parallel analysis
PA_QUANTILE       <- 0.95    # an eigenvalue must beat this quantile of the shuffled ones

# Shown on the page as known cases. Always fitted, but counted in the summaries
# only if they were drawn.
EXAMPLES <- c("psychtools_bfi", "4thgrade_math_sirt")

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

# ---- Parallel analysis ----------------------------------------------------
#
# The comparison data are shuffled copies of the table itself: each item's
# answers are permuted among the people who answered it. That removes every
# association but keeps each item's response distribution, its gaps and the
# sample size, and the shuffled copies then go through the same correlation
# estimator as the real one. Giving psych::fa.parallel() a finished correlation
# matrix instead compares it with Pearson correlations of normal data, which
# vary less than tetrachoric or polychoric ones, so noise gets counted as factors
# (dimensionality_pa_check.R shows by how much).
#
# psych's polychoric() is too slow to run a hundred times per table, so the
# shuffled copies use a C version of the same calculation.
if (!is.loaded("polycor")) local({
  src <- if (file.exists("vignettes/dimensionality_polycor.c")) "vignettes/dimensionality_polycor.c" else "dimensionality_polycor.c"
  d <- tempfile("polycor"); dir.create(d); file.copy(src, d)
  out <- system2(file.path(R.home("bin"), "R"), c("CMD", "SHLIB", shQuote(file.path(d, basename(src)))),
                 stdout = TRUE, stderr = TRUE)
  so <- file.path(d, paste0("dimensionality_polycor", .Platform$dynlib.ext))
  if (!file.exists(so)) stop("could not compile ", src, ":\n", paste(out, collapse = "\n"))
  dyn.load(so)
})

# What the C code needs: categories as integers 1..K with 0 for missing, whole-
# column thresholds, and which of psych's two routes the table would take.
polycor_setup <- function(m, tetra) {
  x <- m - min(m, na.rm = TRUE) + 1; storage.mode(x) <- "integer"
  K <- max(x, na.rm = TRUE)
  freq <- apply(x, 2, tabulate, nbins = K)
  tau  <- qnorm(pmin(apply(freq, 2, cumsum) / rep(colSums(freq), each = K), 1))[-K, , drop = FALSE]
  top  <- apply(x, 2, max, na.rm = TRUE)
  x[is.na(x)] <- 0L
  list(x = x, K = K, tau = tau, tetra = tetra, global = !tetra && min(top) == max(top))
}
polycor_fast <- function(s, correct) {
  p <- ncol(s$x)
  matrix(.C("polycor", s$x, nrow(s$x), p, s$K, s$tau, as.integer(s$global), as.integer(s$tetra),
            as.double(correct), R = double(p^2), NAOK = TRUE)$R, p)
}

# Eigenvalues with one factor's communalities on the diagonal, as fa.parallel(fa = "fa").
factor_values <- function(R) tryCatch(
  suppressWarnings(suppressMessages(fa(R, nfactors = 1, rotate = "none", fm = "minres", warnings = FALSE)$values)),
  error = function(e) rep(NA_real_, ncol(R)))

# m: responses; R: their correlation matrix; method: "tetrachoric", "polychoric"
# or "pearson"; correct: the continuity correction R was estimated with.
parallel_analysis <- function(m, R, method, correct, sims = PA_SIMS) {
  p <- ncol(m)
  s <- if (method == "pearson") NULL else polycor_setup(m, method == "tetrachoric")
  fa_sim <- pc_sim <- matrix(NA_real_, sims, p)
  for (b in seq_len(sims)) {
    if (is.null(s)) {
      C <- cor(apply(m, 2, function(v) { o <- which(!is.na(v)); v[o] <- v[o[sample.int(length(o))]]; v }),
               use = "pairwise.complete.obs")
    } else {
      s$x <- matrix(.C("shuffle", s$x, nrow(s$x), p)[[1]], ncol = p)
      C <- polycor_fast(s, correct)
      if (!anyNA(C)) C <- suppressWarnings(suppressMessages(cor.smooth(C)))   # as polychoric() does
    }
    if (anyNA(C)) next
    dimnames(C) <- dimnames(R)
    pc_sim[b, ] <- eigen(C, symmetric = TRUE, only.values = TRUE)$values
    fa_sim[b, ] <- factor_values(C)
  }
  count <- function(obs, sim) {
    sim <- sim[stats::complete.cases(sim), , drop = FALSE]
    if (anyNA(obs) || nrow(sim) < sims / 2) return(NA_integer_)
    beats <- obs > apply(sim, 2, quantile, PA_QUANTILE)
    if (all(beats)) p else which(!beats)[1] - 1L
  }
  c(factors    = count(factor_values(R), fa_sim),
    components = count(eigen(R, symmetric = TRUE, only.values = TRUE)$values, pc_sim))
}

# Correlation matrix, eigenvalues and parallel analysis for one matrix.
diagnose <- function(m, name) {
  # psych forks its own workers for polychoric(). Forked workers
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
  if (k == 2) m[] <- as.numeric(m == max(m, na.rm = TRUE))   # tetrachoric() wants 0/1, whatever the coding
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
  set.seed(seed_of(name))
  pa <- parallel_analysis(m, R, sub(" .*", "", method), if (grepl("correct = 0", method)) 0 else 0.5)
  list(
    facts = list(n_items = ncol(m), n_participants = nrow(m), n_categories = k,
                 cor_method = method, min_pair_n = min_pair, density = mean(!is.na(m)),
                 ratio_12 = ev[1] / ev[2], prop_var_1 = ev[1] / sum(ev),
                 nfact_suggested = pa[["factors"]], ncomp_suggested = pa[["components"]]),
    eigenvalues = ev, cormat = R)
}

# Fetch tables at one IRW version and save their matrices in `cache`. `d` has
# columns table, has_wave and n_responses. Tables already saved are left alone.
fetch_one <- function(name, has_wave, cache, version, max_n) {
  # future empties a worker's workspace between tables, but not its options.
  if (!exists("build_matrix")) source("vignettes/dimensionality_helpers.R", local = globalenv())
  suppressPackageStartupMessages(library(irw))
  if (is.null(getOption("dim.pinned"))) {
    suppressMessages(irw_use_version(version, quiet = TRUE)); options(dim.pinned = TRUE)
  }
  t0 <- Sys.time(); msg <- ""
  cols <- c("id", "item", "resp", if (has_wave) "wave")
  on.exit(setTimeLimit())
  for (attempt in 1:4) {
    setTimeLimit(elapsed = 600)   # a stalled connection counts as a failed attempt
    df <- tryCatch(suppressWarnings(suppressMessages(irw_fetch(name, columns = cols))),
                   error = function(e) { msg <<- conditionMessage(e); NULL })
    setTimeLimit()
    if (!is.null(df) && nrow(df) > 0) break
    Sys.sleep(5 * attempt)
  }
  if (is.null(df) || !nrow(df)) return(data.frame(table = name, ok = FALSE, sec = NA, note = msg))
  t1 <- Sys.time()
  res <- tryCatch(build_matrix(df, name, max_n), error = function(e) skip("reshape_failed", conditionMessage(e)))
  f <- file.path(cache, paste0(name, ".rds"))
  saveRDS(res, paste0(f, ".part")); file.rename(paste0(f, ".part"), f)
  data.frame(table = name, ok = TRUE, sec = as.numeric(difftime(t1, t0, units = "secs")),
             note = if (is_skip(res)) res$reason else "")
}

fetch_tables <- function(d, cache, version, workers = 4, max_n = MAX_N) {
  d <- d[!file.exists(file.path(cache, paste0(d$table, ".rds"))), ]
  message(nrow(d), " tables to fetch")
  if (!nrow(d)) return(invisible(NULL))
  BIG <- 2e6   # responses; larger tables are fetched one at a time
  small <- d[d$n_responses <= BIG, ]
  big   <- d[d$n_responses > BIG, ]; big <- big[order(big$n_responses), ]
  future::plan(future::multisession, workers = workers)
  log <- if (nrow(small)) rbindlist(furrr::future_pmap(list(small$table, small$has_wave), fetch_one,
    cache = cache, version = version, max_n = max_n,
    .options = furrr::furrr_options(seed = NULL, scheduling = Inf, globals = FALSE)))
  future::plan(future::sequential)
  for (i in seq_len(nrow(big))) {
    log <- rbind(log, fetch_one(big$table[i], big$has_wave[i], cache, version, max_n)); gc()
  }
  f <- file.path(cache, "_fetch_log.csv")
  fwrite(log, f, append = file.exists(f))
  message(sum(log$ok), " fetched, ", sum(!log$ok), " failed (rerun to retry them)")
  invisible(log)
}
