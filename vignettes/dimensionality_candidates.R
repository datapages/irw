# dimensionality_candidates.R
#
# Step 1. Freeze which tables are analysed and which IRW version they are read
# from. Every later script reads the file this writes, so the long run, a
# resumed run and local_dependence all describe one corpus.
#
# Every eligible table is listed. The ones analysed (`selected`) are one table
# from each of MAX_TABLES studies, so that a study with many tables counts once.
# The draw is ordered by a hash of the names, which has nothing to do with the
# data; raising MAX_TABLES keeps the tables already drawn and adds more.
#
# Output: dimensionality_data/candidate_tables.csv
# Usage:  Rscript vignettes/dimensionality_candidates.R [irw_version]

library(irw)
source("vignettes/dimensionality_helpers.R")

args <- commandArgs(trailingOnly = TRUE)
pinned  <- irw_use_version(if (length(args)) as.integer(args[1]) else attr(irw_version(), "irw_version"))
version <- attr(pinned, "irw_version")

# density is irw_filter()'s own default, written out: at least half of the
# person-item cells are filled.
tables <- sort(irw_filter(n_items = c(MIN_ITEMS, MAX_ITEMS),
                          n_participants = c(MIN_PARTICIPANTS, Inf),
                          density = c(0.5, Inf)), method = "radix")
md   <- as.data.frame(irw_metadata());  md   <- md[match(tables, md$table), ]
tags <- as.data.frame(irw_tags());      tags <- tags[match(tables, tags$table), ]
bib  <- as.data.frame(irw:::.fetch_biblio_table()); bib <- bib[match(tables, bib$table), ]

# Tables from one study: same paper DOI, else same BibTeX entry.
present <- function(x) !is.na(x) & nzchar(trimws(x)) & trimws(x) != "NA"
study <- ifelse(present(bib$DOI__for_paper_), tolower(trimws(bib$DOI__for_paper_)),
         ifelse(present(bib$BibTex), trimws(bib$BibTex), paste0("table:", tables)))
study <- vapply(study, function(s) substr(digest::digest(s, "sha256", serialize = FALSE), 1, 12), "", USE.NAMES = FALSE)

out <- data.frame(irw_version = version, table = tables, study = study,
                  md[c("n_responses", "n_participants", "n_items", "n_categories", "density")],
                  has_wave = grepl("(^|[|]) *wave *([|]|$)", md$variables),
                  construct_type = tags$construct_type, item_format = tags$item_format)
by_table <- order(vapply(out$table, seed_of, 1L), out$table, method = "radix")
one_each <- by_table[!duplicated(out$study[by_table])]
one_each <- one_each[order(vapply(paste0("study:", out$study[one_each]), seed_of, 1L), out$study[one_each], method = "radix")]
out$draw_order <- NA_integer_
out$draw_order[one_each] <- seq_along(one_each)
out$selected <- !is.na(out$draw_order) & out$draw_order <= MAX_TABLES
write.csv(out, "vignettes/dimensionality_data/candidate_tables.csv", row.names = FALSE)
message(nrow(out), " candidate tables from ", length(unique(study)), " studies, IRW v", version, "; ", sum(out$selected), " selected")
