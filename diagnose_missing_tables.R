## Diagnostic: which of the 447 tables missing from the data browser are
## missing from the *tags* sheet vs the *quantitative metadata* sheet
## (or filtered out by n_categories == 0), given that all 447 already have
## a biblio entry.
##
## Requires REDIVIS_API_TOKEN to be set in the environment.
## Run from repo root: Rscript diagnose_missing_tables.R

library(dplyr)
library(stringr)
library(redivis)

irw_meta <- redivis$user("datapages")$dataset("irw_meta:bdxt")

metadata_table <- irw_meta$table("metadata")$to_tibble() |>
  mutate(table = str_to_lower(table))

tag_table <- irw_meta$table("tags")$to_tibble() |>
  mutate(table = str_to_lower(table))

biblio <- irw_meta$table("biblio")$to_tibble() |>
  mutate(table = str_to_lower(table))

ds <- c("item_response_warehouse", "item_response_warehouse_2", "item_response_warehouse_3", "item_response_warehouse_4", "item_response_warehouse_5", "item_response_warehouse_6", "item_response_warehouse_7", "item_response_warehouse_8", "item_response_warehouse_9", "item_response_warehouse_10", "item_response_warehouse_11", "item_response_warehouse_12", "item_response_warehouse_13", "item_response_warehouse_14", "item_response_warehouse_15", "item_response_warehouse_16")
physical_tables <- ds |>
  lapply(function(d) {
    tabs <- redivis$user("datapages")$dataset(d)$list_tables()
    sapply(tabs, function(t) t$name)
  }) |>
  unlist() |>
  str_to_lower()

missing <- readLines("/tmp/claude-1000/-home-ben-Dropbox-projects-irw-irw-site/b6fee65e-47f3-4a4c-bc82-bf4d24c34bd3/scratchpad/missing_has_biblio.txt")

diagnosis <- tibble(table = missing) |>
  mutate(
    in_physical_list = table %in% physical_tables,
    in_biblio         = table %in% biblio$table,
    in_metadata       = table %in% metadata_table$table,
    n_categories      = metadata_table$n_categories[match(table, metadata_table$table)],
    dropped_by_ncat_filter = in_metadata & (n_categories == 0 | is.na(n_categories)),
    in_tags           = table %in% tag_table$table,
    reason = case_when(
      !in_metadata               ~ "missing from quantitative metadata (metadata)",
      dropped_by_ncat_filter     ~ "in metadata but n_categories == 0 (filtered out)",
      !in_tags                   ~ "missing from tags sheet (tags)",
      TRUE                       ~ "present in all sources -- unexplained, re-check join keys"
    )
  )

cat("\nBreakdown of reasons (n =", nrow(diagnosis), "):\n")
print(diagnosis |> count(reason, sort = TRUE))

write.csv(diagnosis, "missing_tables_diagnosis.csv", row.names = FALSE)
cat("\nFull per-table breakdown written to missing_tables_diagnosis.csv\n")
