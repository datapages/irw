# poly_ladder_sample.R
#
# Draws the tables for the polytomous ladder vignette (datapages/irw#506).
# Writes poly_ladder_data/tables_full.txt (about 1,000 tables) and
# poly_ladder_data/tables_pilot.txt (50 of them).
#
# Pool: core metadata with 3-11 categories, N >= 200, J >= 3, density >= .5,
# not longitudinal, and no more than 1.5 responses per person per item
# (repeated-measures / ESM tables). Source = DOI of the paper (else DOI of the
# data, else the table itself). The 150 tables from the earlier exploratory
# run are forced in; then one table per source not yet represented, drawn
# within modal-K strata in proportion to the pool; then fill to N_FULL.
#
# Usage (from vignettes/): Rscript poly_ladder_sample.R <metadata.csv> <biblio.csv>

args <- commandArgs(trailingOnly = TRUE)
meta <- read.csv(args[1]); bib <- read.csv(args[2])
N_FULL <- 1000L; N_PILOT <- 50L
set.seed(20261217)

pool <- subset(meta, n_categories >= 3 & n_categories <= 11 & n_participants >= 200 &
                 n_items >= 3 & density >= .5 & !(longitudinal %in% c(TRUE, "TRUE")) &
                 n_responses / (as.numeric(n_participants) * n_items) <= 1.5)
doi <- function(x) tolower(trimws(ifelse(is.na(x), "", x)))
bib$src <- ifelse(doi(bib$DOI__for_paper_) != "", doi(bib$DOI__for_paper_),
                  ifelse(doi(bib$DOI__for_data_) != "", doi(bib$DOI__for_data_), NA))
pool$src <- bib$src[match(pool$table, bib$table)]
pool$src[is.na(pool$src)] <- pool$table[is.na(pool$src)]
pool$Kc <- pmin(pool$n_categories, 8)   # stratum: 3,4,...,7, 8+

anchor <- readLines("poly_ladder_data/anchor150.txt")
anchor_in <- intersect(anchor, pool$table)
if (length(anchor_in) < length(anchor))
  message("anchor tables not in pool: ", paste(setdiff(anchor, pool$table), collapse = ", "))
# Anchor tables outside the pool filters (mostly flagged longitudinal) still come
# in, as they ran before; names no longer in the metadata (renamed/removed) drop.
gone <- setdiff(anchor, meta$table)
if (length(gone)) message("anchor tables no longer in metadata: ", paste(gone, collapse = ", "))
anchor <- setdiff(anchor, gone)
chosen <- anchor

# One table per new source, stratified by K in proportion to the pool.
rest <- pool[!pool$src %in% pool$src[pool$table %in% chosen] & !pool$table %in% chosen, ]
per_src <- do.call(rbind, lapply(split(rest, rest$src), function(d) d[sample(nrow(d), 1), ]))
need <- N_FULL - length(chosen)
share <- prop.table(table(pool$Kc))
quota <- round(share * min(need, nrow(per_src)))
pick <- unlist(lapply(names(quota), function(k) {
  cand <- per_src$table[per_src$Kc == as.numeric(k)]
  cand[sample.int(length(cand), min(quota[[k]], length(cand)))]
}))
chosen <- c(chosen, pick)
# Fill from remaining sources, then remaining tables.
if (length(chosen) < N_FULL) {
  left <- setdiff(per_src$table, chosen)
  chosen <- c(chosen, left[sample.int(length(left), min(length(left), N_FULL - length(chosen)))])
}
if (length(chosen) < N_FULL) {
  left <- setdiff(pool$table, chosen)
  chosen <- c(chosen, left[sample.int(length(left), N_FULL - length(chosen))])
}
writeLines(chosen, "poly_ladder_data/tables_full.txt")

# Pilot: 15 anchors (to check against the earlier run) + 35 new, spread over K.
new <- setdiff(chosen, anchor)
pk <- pool$Kc[match(new, pool$table)]
pilot_new <- unlist(lapply(split(new, pk), function(v) v[sample.int(length(v), min(length(v), 7))]))
pilot <- c(sample(anchor, 15), head(sample(pilot_new), 35))
writeLines(pilot, "poly_ladder_data/tables_pilot.txt")

message("pool ", nrow(pool), " tables / ", length(unique(pool$src)), " sources; chosen ",
        length(chosen), " (", length(unique(pool$src[pool$table %in% chosen])), " sources); pilot ", length(pilot))
print(table(K = pool$Kc[match(chosen, pool$table)], useNA = "ifany"))
