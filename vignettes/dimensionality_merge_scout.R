# dimensionality_merge_scout.R
#
# Finds groups of IRW tables that are several instruments given to the same
# people, for the merged-battery section of dimensionality.qmd.
#
# Why not call irw_merge()? It groups tables the same way (by paper DOI, else
# by BibTeX entry), but in a non-interactive session it goes ahead even when its
# own checks fail, and it can drop member tables without stopping. Here the
# checks are hard filters. The page still points readers to irw_merge().
#
# Stage 1 uses metadata only: every group is screened on size, equal N and item
# count, and the eligible ones are put in a random order that depends only on
# the study (see draw_order).
# Stage 2 fetches the first N_DRAW groups in that order and checks that members
# really share respondents and have separate items.
#
# The groups with verdict "ok" are then read one by one and marked keep or drop,
# with a reason, in merge_vetting.csv. dimensionality_merge_compute.R fits the
# kept ones.
#
# Output: dimensionality_data/merge_scout_stage1.csv   every group, with the screen's result
#         dimensionality_data/merge_scout_stage2.csv   the groups drawn, with a verdict
#
# Usage:  Rscript vignettes/dimensionality_merge_scout.R [stage1]
#   IRW_RESP_CACHE  folder for the matrices (merged members go in its merge/ subfolder)

suppressPackageStartupMessages({ library(irw); library(dplyr); library(purrr); library(tibble) })
source("vignettes/dimensionality_helpers.R")

out_dir <- "vignettes/dimensionality_data"
cache   <- file.path(path.expand(Sys.getenv("IRW_RESP_CACHE", file.path(out_dir, "responses"))), "merge")
dir.create(cache, recursive = TRUE, showWarnings = FALSE)
workers <- as.integer(Sys.getenv("DIM_WORKERS", "4"))

MIN_MEMBERS   <- 3      # need >= 3 instruments for the instrument count to say much
MAX_MEMBERS   <- 12     # beyond this it is usually an item bank split by topic
MIN_ITEMS_TOT <- 20
MAX_ITEMS_TOT <- 150    # polychoric is O(items^2) pairs; 150 items ~= 11k pairs
MIN_N         <- 200
MAX_GROUP_N   <- 50000
MIN_COVERAGE  <- 0.9    # respondents in every member, as a share of those in any
N_DRAW        <- 160    # groups fetched and checked

# ---- Stage 1 -----------------------------------------------------------------
version <- read.csv(file.path(out_dir, "candidate_tables.csv"), nrows = 1)$irw_version
irw_use_version(version, quiet = TRUE)
bib <- as.data.frame(irw:::.fetch_biblio_table())
md  <- as.data.frame(irw_metadata()); md <- md[!duplicated(md$table), ]

present <- function(x) !is.na(x) & nzchar(trimws(x)) & trimws(x) != "NA"
key <- ifelse(present(bib$DOI__for_paper_), paste0("doi:", tolower(trimws(bib$DOI__for_paper_))),
       ifelse(present(bib$BibTex), paste0("bib:", trimws(bib$BibTex)), NA))
use    <- !is.na(key) & bib$table %in% md$table
groups <- lapply(split(bib$table[use], key[use]), function(x) sort(unique(x), method = "radix"))
groups <- groups[lengths(groups) > 1]

stage1 <- imap(groups, function(tbls, k) {
  m <- md[match(tbls, md$table), ]
  tibble(study = substr(digest::digest(sub("^(doi|bib):", "", k), "sha256", serialize = FALSE), 1, 12),
         anchor = tbls[1], tables = paste(tbls, collapse = "|"), k = length(tbls),
         items_total = sum(m$n_items), n_min = min(m$n_participants), n_max = max(m$n_participants))
}) |> list_rbind() |>
  mutate(eligible = coalesce(n_min == n_max & k >= MIN_MEMBERS & k <= MAX_MEMBERS &
           items_total >= MIN_ITEMS_TOT & items_total <= MAX_ITEMS_TOT &
           n_min >= MIN_N & n_max <= MAX_GROUP_N, FALSE)) |>
  arrange(!eligible, map_int(paste0("group:", study), seed_of), study) |>
  mutate(draw_order = ifelse(eligible, row_number(), NA_integer_))
write.csv(stage1, file.path(out_dir, "merge_scout_stage1.csv"), row.names = FALSE)
message(nrow(stage1), " groups, ", sum(stage1$eligible), " pass the metadata screen (IRW v", version, ")")
if ("stage1" %in% commandArgs(trailingOnly = TRUE)) quit(save = "no")

# ---- Stage 2 -----------------------------------------------------------------
drawn   <- filter(stage1, eligible, draw_order <= N_DRAW)
members <- strsplit(drawn$tables, "|", fixed = TRUE)
need    <- md[md$table %in% unlist(members), ]
need$has_wave <- grepl("(^|[|]) *wave *([|]|$)", need$variables)
# No subsampling here: members must keep the same people.
fetch_tables(need, cache, version, workers, max_n = Inf)

check <- function(tbls, g) {
  row <- function(verdict, detail = "", ...) tibble(draw_order = g$draw_order, study = g$study,
    anchor = g$anchor, k = length(tbls), verdict = verdict, detail = detail, ..., tables = g$tables)
  f <- file.path(cache, paste0(tbls, ".rds"))
  if (!all(file.exists(f))) return(row("not_fetched", paste(tbls[!file.exists(f)], collapse = "|")))
  x   <- set_names(map(f, readRDS), tbls)
  bad <- map_lgl(x, is_skip)
  if (any(bad)) return(row("member_skipped", paste(tbls[bad], map_chr(x[bad], "reason"), collapse = "; ")))
  ids    <- map(x, "ids")
  shared <- reduce(ids, intersect)
  cover  <- length(shared) / length(reduce(ids, union))
  items  <- unlist(map(x, \(m) colnames(m$resp)))
  waves  <- map_chr(x, \(m) m$wave_used)
  # Ids are often just 1..n. If two members were numbered separately, their
  # scores would be unrelated, so report each member's strongest link to another.
  z <- map(x, \(m) { v <- scale(m$resp[match(shared, m$ids), , drop = FALSE]); rowMeans(v, na.rm = TRUE) })
  r <- suppressWarnings(abs(cor(do.call(cbind, z), use = "pairwise.complete.obs"))); diag(r) <- NA
  link <- suppressWarnings(min(apply(r, 1, max, na.rm = TRUE)))
  verdict <- if (length(shared) < 100) "no_shared_respondents"
    else if (cover < MIN_COVERAGE) "partial_respondent_overlap"
    else if (anyDuplicated(items)) "item_overlap"
    else if (length(unique(waves)) > 1) "different_waves"
    else "ok"
  row(verdict, items_total = length(items), n_shared = length(shared), coverage = round(cover, 3),
      weakest_link_r = round(link, 3), max_link_r = round(max(r, na.rm = TRUE), 3))
}
stage2 <- map2(members, seq_along(members), \(t, i) check(t, drawn[i, ])) |> list_rbind() |>
  arrange(verdict != "ok", draw_order)
write.csv(stage2, file.path(out_dir, "merge_scout_stage2.csv"), row.names = FALSE)
print(table(stage2$verdict))
