# poly_ladder_raw_plain.R
#
# The cached raw tables (poly_ladder_data/raw/*.rds) hold some columns as arrow
# ALTREP vectors, which cannot be read on a machine without the arrow package
# (Sherlock). This writes a copy with every column as an ordinary R vector to
# poly_ladder_data/raw_plain/, same file names and same values, for syncing to
# Sherlock as its raw/ folder. The local cache is not changed.
#   Rscript poly_ladder_raw_plain.R
IN <- "poly_ladder_data/raw"; OUT <- "poly_ladder_data/raw_plain"; dir.create(OUT, showWarnings = FALSE)
plain <- function(v) {            # rebuild from scratch so no ALTREP class survives; keeps attributes (factor levels, classes)
  a <- attributes(v)
  v <- unclass(v)
  w <- vector(typeof(v), length(v)); w[] <- v
  attributes(w) <- a
  w
}
# every cached table, smallest first
fs <- setdiff(list.files(IN, "\\.rds$"), list.files(OUT, "\\.rds$"))
fs <- fs[order(file.size(file.path(IN, fs)))]
need <- list.files(IN, "\\.rds$")
message(length(fs), " files to convert")
# TRUE if the (decompressed) file mentions the arrow ALTREP class; read in chunks so a large table is never held twice
has_arrow <- function(path) {
  con <- gzfile(path, "rb"); on.exit(close(con)); tail <- raw(0)
  repeat {
    x <- readBin(con, "raw", 64e6); if (!length(x)) return(FALSE)
    if (length(grepRaw("arrow::", c(tail, x), fixed = TRUE))) return(TRUE)
    tail <- utils::tail(x, 16)
  }
}
r <- parallel::mclapply(fs, function(f) {
  d <- readRDS(file.path(IN, f)); dm <- dim(d); nm <- names(d)
  d <- as.data.frame(d)
  for (i in seq_along(d)) {       # one column at a time, so only one extra column is in memory
    w <- plain(d[[i]]); stopifnot(identical(w, d[[i]]))   # value-identical to the cache
    d[[i]] <- w; rm(w)
  }
  stopifnot(identical(dim(d), dm), identical(names(d), nm))
  tmp <- file.path(OUT, paste0(f, ".tmp")); saveRDS(d, tmp); rm(d); gc()
  if (has_arrow(tmp)) { unlink(tmp); stop("arrow reference survives in ", f) }
  file.rename(tmp, file.path(OUT, f)); TRUE
}, mc.cores = as.integer(Sys.getenv("N_CORES", "3")), mc.preschedule = FALSE)
bad <- fs[!vapply(r, isTRUE, TRUE)]
if (length(bad)) message("FAILED: ", paste(bad, collapse = ", "))
message("raw_plain done: ", length(list.files(OUT, "\\.rds$")), " of ", length(need), " files")
