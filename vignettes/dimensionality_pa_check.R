# dimensionality_pa_check.R
#
# Which form of parallel analysis finds the right number of factors in ordinal
# data shaped like IRW tables? Simulates questionnaires with one factor, or
# with three factors correlated at .4, and compares
#   normal_null  psych::fa.parallel() given the finished correlation matrix, so
#                the comparison data are normal and correlated with Pearson
#   factors      parallel_analysis() in dimensionality_helpers.R: shuffled copies
#                of the data, same correlation estimator, one-factor communalities
#   components   the same shuffled copies, eigenvalues of the full matrix
# The page uses `factors`, and reports `components` alongside it.
#
# It first checks the C correlations in dimensionality_polycor.c against psych.
#
# Usage:  Rscript vignettes/dimensionality_pa_check.R      (several minutes)
#   DIM_WORKERS (default 4), PA_CHECK_REPS per design (default 10)
# Output: dimensionality_data/pa_check.csv, one row per simulated data set

suppressPackageStartupMessages({ library(furrr); library(purrr); library(dplyr) })
reps    <- as.integer(Sys.getenv("PA_CHECK_REPS", "10"))
workers <- as.integer(Sys.getenv("DIM_WORKERS", "4"))

design <- expand.grid(rep = seq_len(reps), shape = c("1x6", "1x12", "1x30", "3x12", "3x30"),
                      categories = c(2, 5), skewed = c(FALSE, TRUE), n = c(300, 1000),
                      stringsAsFactors = FALSE)
design$id <- with(design, paste(shape, categories, skewed, n, rep))

one <- function(id, shape, categories, skewed, n, ...) {
  if (!exists("parallel_analysis")) source("vignettes/dimensionality_helpers.R", local = globalenv())
  options(mc.cores = 1); set.seed(seed_of(id))
  k <- as.integer(strsplit(shape, "x")[[1]]); f <- k[1]; p <- k[2]
  phi <- matrix(.4, f, f); diag(phi) <- 1
  load   <- runif(p, .45, .8)
  factor <- matrix(rnorm(n * f), n) %*% chol(phi)
  latent <- sweep(factor[, rep(seq_len(f), length.out = p), drop = FALSE], 2, load, "*") +
            sweep(matrix(rnorm(n * p), n), 2, sqrt(1 - load^2), "*")
  cuts  <- if (categories == 2) 0 else c(-1.2, -.4, .4, 1.2)
  shift <- runif(p, -.6, .6) + if (skewed) 1 else 0
  m <- drop_constant(sapply(seq_len(p), function(j) findInterval(latent[, j], cuts + shift[j])))
  colnames(m) <- paste0("i", seq_len(ncol(m)))
  method <- if (categories == 2) "tetrachoric" else "polychoric"
  quiet  <- function(x) tryCatch(suppressWarnings(suppressMessages(x)), error = function(e) NULL)
  est <- function(correct) quiet(if (categories == 2) tetrachoric(m, correct = correct, smooth = FALSE)$rho
                                 else polychoric(m, correct = correct, progress = FALSE, smooth = FALSE)$rho)
  correct <- 0.5; R <- est(correct)
  if (is.null(R) || anyNA(R)) { correct <- 0; R <- est(correct) }
  if (is.null(R) || anyNA(R)) return(NULL)
  gap <- max(abs(R - polycor_fast(polycor_setup(m, categories == 2), correct)))
  R <- quiet(cor.smooth(R))
  old <- NULL
  invisible(capture.output(old <- quiet(fa.parallel(R, n.obs = n, fa = "fa", plot = FALSE)$nfact)))
  new <- parallel_analysis(m, R, method, correct)
  data.frame(shape, categories, skewed, n, true = f, normal_null = if (is.null(old)) NA else old,
             factors = new[["factors"]], components = new[["components"]], max_gap_from_psych = signif(gap, 2))
}

plan(multisession, workers = workers)
res <- future_pmap(design[sample(nrow(design)), ], one,
                   .options = furrr_options(seed = NULL, scheduling = Inf, globals = FALSE)) |> bind_rows()
plan(sequential)
res <- arrange(res, shape, categories, skewed, n)
write.csv(res, "vignettes/dimensionality_data/pa_check.csv", row.names = FALSE)

message(nrow(res), " of ", nrow(design), " data sets; correlations differ from psych by at most ",
        max(res$max_gap_from_psych), " (median ", median(res$max_gap_from_psych), ")")
right <- function(x, truth) round(100 * mean(x == truth, na.rm = TRUE))
print(as.data.frame(res |> group_by(true, categories) |>
  summarise(sets = n(), across(c(normal_null, factors, components), ~ right(.x, true)), .groups = "drop")))
