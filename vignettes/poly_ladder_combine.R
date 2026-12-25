# poly_ladder_combine.R
#
# Combines per-table results from poly_ladder_compute.R into the cache the page
# reads: poly_ladder_data/poly_ladder_results.rds.
#
# Usage: Rscript poly_ladder_combine.R poly_ladder_data/fits_pilot [more fit dirs]

suppressPackageStartupMessages(library(dplyr))
dirs <- commandArgs(trailingOnly = TRUE)
if (!length(dirs)) dirs <- "poly_ladder_data/fits"
files <- unlist(lapply(dirs, list.files, pattern = "\\.rds$", full.names = TRUE))
ok   <- files[!grepl("\\.err\\.rds$", files)]
errs <- files[grepl("\\.err\\.rds$", files)]

rd <- lapply(ok, readRDS)
res <- bind_rows(lapply(rd, `[[`, "res"))
pairs <- bind_rows(lapply(rd, `[[`, "pairs"))
# coarsened linear factor model, fitted in a separate pass (poly_ladder_linfa.R)
lf <- list.files("poly_ladder_data/fits_linfa", "\\.rds$", full.names = TRUE)
linfa <- bind_rows(lapply(lf, readRDS))
# sequential model and symmetric tree, fitted in a separate pass (poly_ladder_extra.R)
xf <- lapply(list.files("poly_ladder_data/fits_extra", "\\.rds$", full.names = TRUE), readRDS)
extra <- bind_rows(lapply(xf, `[[`, "res"))
pairs <- bind_rows(pairs, bind_rows(lapply(xf, `[[`, "pairs")))
# spur models extended to every table, fitted in a separate pass (poly_ladder_spurs.R)
sf <- lapply(list.files("poly_ladder_data/fits_spurs", "\\.rds$", full.names = TRUE), readRDS)
extra <- bind_rows(extra, bind_rows(lapply(sf, `[[`, "res")))
# binomial with a monotone spline link on every table, two-stage (poly_ladder_spline.R)
spf <- lapply(list.files("poly_ladder_data/fits_spline", "\\.rds$", full.names = TRUE), readRDS)
extra <- bind_rows(extra, bind_rows(lapply(spf, `[[`, "res")))
# symmetric tree on the tables fits_extra did not reach, run on Sherlock with mirt 1.49 (poly_ladder_tree_all.R)
tf <- lapply(list.files("poly_ladder_data/fits_tree_all", "\\.rds$", full.names = TRUE), readRDS)
extra <- bind_rows(extra, bind_rows(lapply(tf, `[[`, "res")) %>% mutate(mirt_version = "1.49"))
pairs <- bind_rows(pairs, bind_rows(lapply(tf, `[[`, "pairs")))
# four more rungs (rank-2 and rank-3 nominal, one-slope and rating-scale sequential),
# with their comparison models refit, run on Sherlock with mirt 1.49 (poly_ladder_rungs.R)
rgf <- lapply(list.files("poly_ladder_data/fits_rungs", "\\.rds$", full.names = TRUE), readRDS)
rungs <- list(res = bind_rows(lapply(rgf, `[[`, "res")), pairs = bind_rows(lapply(rgf, `[[`, "pairs")),
              base = bind_rows(lapply(rgf, `[[`, "base_fits")))
k4 <- bind_rows(lapply(seq_along(rd), function(i) if (!is.null(rd[[i]]$k4_check))
  data.frame(table = rd[[i]]$res$table[1], t(rd[[i]]$k4_check))))
tab_secs <- data.frame(table = vapply(rd, function(r) r$res$table[1], ""),
                       secs = vapply(rd, `[[`, 0, "secs"))
failed <- data.frame(table = sub("\\.err\\.rds$", "", basename(errs)),
                     error = vapply(errs, function(f) readRDS(f)$error, ""), row.names = NULL)
failed <- failed[!failed$table %in% tab_secs$table, , drop = FALSE]   # later reruns succeeded

anchor <- readLines("poly_ladder_data/anchor150.txt")
res$anchor <- res$table %in% anchor

saveRDS(list(results = res, pairs = pairs, linfa = linfa, extra = extra, rungs = rungs, k4_check = k4, table_secs = tab_secs, failed = failed,
             versions = rd[[1]]$sessioninfo, deriv = rd[[1]]$deriv,
             date_run = Sys.Date(), pilot = TRUE),
        "poly_ladder_data/poly_ladder_results.rds")
message(length(unique(res$table)), " tables, ", nrow(failed), " failed; ",
        sum(!res$converged, na.rm = TRUE), " non-converged fits; ",
        sum(!is.na(res$error)), " fit errors")
