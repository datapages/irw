# poly_ladder_side_bundle.R
#
# Binds the per-table outputs of the side passes that the page reads directly
# (structure/link decomposition, category ordering, extra holdouts, ordering
# bootstrap) into one file, poly_ladder_data/poly_ladder_side.rds, so the page
# reads a single committed result and the per-table folders stay out of git
# (repo rule: commit only the final .rds a page reads). Run from vignettes/
# after any of those passes changes:  Rscript poly_ladder_side_bundle.R
suppressPackageStartupMessages(library(dplyr))
D <- "poly_ladder_data"
rds <- function(dir) list.files(file.path(D, dir), "\\.rds$", full.names = TRUE)

dec_all <- lapply(rds("fits_decomp"), readRDS)
decomp <- list(n_files = length(dec_all),
               res     = bind_rows(lapply(dec_all, `[[`, "res")),
               res_int = bind_rows(lapply(dec_all, `[[`, "res_int")),
               by_nobs = bind_rows(lapply(dec_all, `[[`, "by_nobs")))

order_items <- bind_rows(lapply(rds("fits_order"), function(f) readRDS(f)$items))
order_boot  <- bind_rows(lapply(rds("order_boot"), readRDS))

# Holdout splits 2-5: each table's result rows, failed fits (.err.rds) left out,
# exactly as the page used to read them.
rd_split <- function(sp) {
  f <- list.files(file.path(D, paste0("fits_split", sp)), "^[^.].*[^r]\\.rds$", full.names = TRUE)
  f <- f[!grepl("\\.err\\.rds$", f)]
  list(n_files = length(f),
       res = bind_rows(lapply(f, function(x) { r <- readRDS(x)$res
         if (is.null(r)) NULL else mutate(r, table = sub("\\.rds$", "", basename(x)), split = sp) })))
}
sp <- lapply(2:5, rd_split)
splits <- list(n_files = setNames(vapply(sp, `[[`, integer(1), "n_files"), 2:5),
               res = bind_rows(lapply(sp, `[[`, "res")))

saveRDS(list(decomp = decomp, order_items = order_items, order_boot = order_boot, splits = splits,
             date_run = as.character(Sys.Date())),
        file.path(D, "poly_ladder_side.rds"), compress = "xz")
cat("decomp", decomp$n_files, "| order items", nrow(order_items), "| boot rows", nrow(order_boot),
    "| split files", splits$n_files, "| bytes", file.size(file.path(D, "poly_ladder_side.rds")), "\n")
