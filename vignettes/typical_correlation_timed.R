# typical_correlation_timed.R
#
# Timed batch for scoping the full core pass of the typical-correlation
# vignette (datapages/irw#451, PR #453). Same per-table computation as
# typical_correlation_compute.R (core side only), but it records fetch time
# and fit time separately for each table, so we can tell whether a full run
# over every eligible table is bound by Redivis fetches or by the
# polychoric/tetrachoric fits (the input to "run locally or on Sherlock").
#
#   REDIVIS_API_TOKEN=... Rscript vignettes/typical_correlation_timed.R [n] [out_dir]
#
# n defaults to 300, drawn with a fixed seed from the current eligible set.
# Per-table results go to <out_dir>/core/<table>.rds (resumable); timings are
# appended to <out_dir>/timings.csv, one row per table.

lib <- Sys.getenv("IRW_LIB")
if (nzchar(lib)) .libPaths(c(lib, .libPaths()))
suppressMessages({ library(irw); library(dplyr) })
options(irw.cache = TRUE)

args    <- commandArgs(trailingOnly = TRUE)
n_batch <- if (length(args) >= 1) as.integer(args[1]) else 300
out_dir <- if (length(args) >= 2) args[2] else "vignettes/typical_correlation_data/timed"
# Tables to compute before exiting (status 3 = more to do), so a wrapper can
# restart R and memory that R accumulates across tables is handed back.
max_per_proc <- if (length(args) >= 3) as.integer(args[3]) else Inf
dir.create(file.path(out_dir, "core"), recursive = TRUE, showWarnings = FALSE)
timing_f <- file.path(out_dir, "timings.csv")

seed_of <- function(s) sum(utf8ToInt(s) * seq_along(utf8ToInt(s))) %% .Machine$integer.max
MAX_PEOPLE <- 3000
MAX_ITEMS  <- 60

meta <- suppressWarnings(irw_metadata())
cand <- meta %>%
  filter(n_items >= 3, n_items <= 300, n_responses <= 2e6, n_participants >= 100,
         density >= 0.5, is.na(longitudinal) | !longitudinal)
set.seed(20261130)
tables <- sort(sample(cand$table, min(n_batch, nrow(cand))))
message("timed batch: ", length(tables), " of ", nrow(cand), " eligible tables -> ", out_dir)
saveRDS(list(tables = tables, n_eligible = nrow(cand), date = Sys.time()),
        file.path(out_dir, "batch_info.rds"))

el <- function(t0) as.numeric(difftime(Sys.time(), t0, units = "secs"))

core_one <- function(tb) {
  f <- file.path(out_dir, "core", paste0(tb, ".rds"))
  if (file.exists(f)) return(invisible(FALSE))
  # A marker left by an earlier run means the process died on this table
  # (e.g. killed at the memory cap): record it as a failure and move on,
  # rather than dying on it again at every restart.
  marker <- paste0(f, ".inprogress")
  if (file.exists(marker)) {
    saveRDS(list(table = tb, error = "process died on this table (memory cap?)"), f)
    unlink(marker)
    return(invisible(FALSE))
  }
  file.create(marker)
  on.exit(unlink(marker), add = TRUE)
  tm <- list(t_fetch = NA, t_fit = NA, t_pearson = NA)
  t0 <- Sys.time()
  res <- tryCatch({
    d <- suppressWarnings(suppressMessages(irw_fetch(tb)))
    tm$t_fetch <- el(t0)
    d <- as.data.frame(d)[, c("id", "item", "resp", intersect(c("wave", "date", "rater"), names(d)))]
    n_rows_fetched <- nrow(d)
    d <- d[!is.na(d$resp), ]
    set.seed(seed_of(tb))
    if (anyDuplicated(d[, c("id", "item")])) {
      if ("wave" %in% names(d)) d <- d[d$wave == min(d$wave, na.rm = TRUE), ]
      if (anyDuplicated(d[, c("id", "item")])) stop("repeated measures")
    }
    items <- unique(d$item)
    if (length(items) > MAX_ITEMS) d <- d[d$item %in% sample(items, MAX_ITEMS), ]
    ids <- unique(d$id)
    if (length(ids) > MAX_PEOPLE) d <- d[d$id %in% sample(ids, MAX_PEOPLE), ]
    ncat <- tapply(d$resp, d$item, function(x) length(unique(x)))
    integerish <- all(abs(d$resp - round(d$resp)) < 1e-8)
    method <- if (all(ncat <= 2)) "tetrachoric" else if (integerish && max(ncat) <= 8) "polychoric" else "pearson"
    d_ord <- d
    d_ord$resp <- ave(d_ord$resp, d_ord$item, FUN = function(x) match(x, sort(unique(x))))
    t1 <- Sys.time()
    m_main <- if (method == "pearson") NULL else
      tryCatch(suppressWarnings(suppressMessages(irw_cov_compute(d_ord, method = method))),
               error = function(e) NULL)
    if (is.null(m_main) && method != "pearson") {
      fn <- if (method == "tetrachoric") function(x) psych::tetrachoric(x, correct = 0)$rho
            else function(x) psych::polychoric(x, correct = 0)$rho
      m_main <- tryCatch(suppressWarnings(suppressMessages(irw_cov_compute(d_ord, method = fn))),
                         error = function(e) NULL)
      if (!is.null(m_main)) method <- paste0(method, " (correct = 0)")
    }
    tm$t_fit <- el(t1)
    t2 <- Sys.time()
    m_pear <- suppressWarnings(irw_cov_compute(d, method = "pearson"))
    tm$t_pearson <- el(t2)
    if (is.null(m_main)) { m_main <- m_pear; if (method != "pearson") method <- "pearson (fallback)" }
    off <- function(m) m[m$var1 != m$var2, ]
    a <- off(m_main); b <- off(m_pear)
    b <- b[match(paste(a$var1, a$var2), paste(b$var1, b$var2)), ]
    list(table = tb, method = method, n_items = length(unique(d$item)), n_people = length(unique(d$id)),
         n_rows_fetched = n_rows_fetched,
         cells = data.frame(table = tb, var1 = as.character(a$var1), var2 = as.character(a$var2),
                            r = a$value, r_pearson = b$value, n = a$n))
  }, error = function(e) list(table = tb, error = conditionMessage(e)))
  res$timing <- tm
  saveRDS(res, f)
  row <- data.frame(table = tb, method = if (is.null(res$method)) NA else res$method,
                    n_items = if (is.null(res$n_items)) NA else res$n_items,
                    n_people = if (is.null(res$n_people)) NA else res$n_people,
                    n_rows_fetched = if (is.null(res$n_rows_fetched)) NA else res$n_rows_fetched,
                    t_fetch = tm$t_fetch, t_fit = tm$t_fit, t_pearson = tm$t_pearson,
                    t_total = el(t0), error = if (is.null(res$error)) NA else res$error,
                    finished = format(Sys.time(), "%Y-%m-%dT%H:%M:%S"))
  write.table(row, timing_f, sep = ",", row.names = FALSE, append = file.exists(timing_f),
              col.names = !file.exists(timing_f), qmethod = "double")
  invisible(TRUE)
}

n_done <- 0
for (i in seq_along(tables)) {
  if (file.exists(file.path(out_dir, "core", paste0(tables[i], ".rds")))) next
  if (n_done >= max_per_proc) { message("chunk done; restart to continue"); quit(status = 3) }
  message(sprintf("[%d/%d] %s", i, length(tables), tables[i]))
  if (isTRUE(core_one(tables[i]))) n_done <- n_done + 1
}
message("done")
