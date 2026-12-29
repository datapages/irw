# rankings_shared_compute.R
#
# Packs the rankings vignette's results for the page. The models themselves are
# fitted in Python (vignettes/rankings_shared/compute_final.py): the PlackettLuce
# R package drops unmarked candidates from each choice set, and the page needs
# them kept. This script only joins those results to the design record and writes
# the one file rankings_shared.qmd reads.
#
# Run order (from vignettes/rankings_shared/, niced, BLAS threads = 1):
#   python3 stage_rank.py           # tables from irw_rank and irw_rank_2
#   python3 compute_final.py        # the fits: results_final.json
#   python3 facts.py results_final.json
#   python3 make_widget.py          # ../_rankings_shared_widget.qmd
# then, from the project root:
#   Rscript vignettes/rankings_shared_compute.R

library(jsonlite)

dir <- if (dir.exists("vignettes/rankings_shared")) "vignettes" else "."
src <- file.path(dir, "rankings_shared")
res  <- fromJSON(file.path(src, "results_final.json"), simplifyVector = FALSE)
meta <- fromJSON(file.path(src, "design_meta.json"), simplifyVector = FALSE)

num <- function(x) if (is.null(x)) NA_real_ else as.numeric(x)
failed <- names(res)[vapply(res, function(r) !is.null(r$failed), TRUE)]
if (length(failed)) stop("failed fits: ", paste(failed, collapse = ", "))
fitted <- res[vapply(res, function(r) !is.null(r$gain_pl_vs_uniform), TRUE)]

family <- c(irv = "Elections", stv = "Elections", sequential = "Elections", bottoms_up = "Elections",
            condorcet = "Debian votes", jury = "Juries", survey = "Surveys")

summary <- do.call(rbind, lapply(names(fitted), function(t) {
  r <- fitted[[t]]
  m <- meta[[t]]
  starts <- unlist(r$camps_by_start)
  data.frame(
    table = t, family = unname(family[m$method]), group = r$group,
    jurisdiction = if (is.null(m$jurisdiction)) "" else m$jurisdiction,
    n_items = r$n_items, n_ballots = r$n_ballots, n_ballots_total = r$n_ballots_total,
    capped = r$capped, mean_marks = r$mean_marks,
    consensus = r$gain_pl_vs_uniform, share_removed = num(r$share_removed),
    camps = num(r$gain_mix2_vs_pl),
    camps_start_range = if (length(starts)) diff(range(starts)) else NA_real_)
}))
stopifnot(!anyNA(summary$family), !anyDuplicated(summary$table))
why <- vapply(res, function(r) if (is.null(r$skipped)) "" else r$skipped, "")
stopifnot(sum(why != "") == length(res) - length(fitted),
          all(why %in% c("", "<3 items", "several questions")))

saveRDS(list(
  summary = summary, candidate_tables = names(res), n_all_candidates = length(res),
  n_skipped = sum(why == "<3 items"),
  several_questions = names(res)[why == "several questions"],
  facts = fromJSON(file.path(src, "facts.json")),
  pilot = FALSE,
  data_date = as.Date("2026-11-02"),     # irw_rank v2.1 + irw_rank_2 v2.1, as staged
  date_run = as.Date("2026-12-12"),      # when compute_final.py finished; a file date changes on checkout
  session = sessionInfo()
), file.path(dir, "rankings_shared_data", "rankings_shared_results.rds"))
cat(nrow(summary), "tables written\n")
