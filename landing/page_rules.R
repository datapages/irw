# Which IRW tables get a landing page, and in what state (ben-domingue/irw#1706).
#
# Sourced by BOTH landing/emit_landing_pages.R (which writes the pages, post-render)
# and data.qmd (which links to them from the "Information on selected dataset"
# panel). The emitter runs after data.qmd has rendered and cannot tell it anything,
# so this file is the contract: one rule, two readers, no drift.
#
# The rules, as decided by Ben on 2026-09-19 (see #1706):
#
# - Every live table gets a page, EXCEPT one with no recorded licence. A table
#   whose `Derived_License` is blank or "NA" gets no page until the licence is
#   known; the queue of those tables is ben-domingue/irw#2266.
# - A table with an open data defect still gets a page, carrying a banner that
#   names the issue, and is kept out of search (noindex, no Dataset JSON-LD, no
#   Croissant file, not in the sitemap) until the fix ships. The list is
#   landing/known_issues.tsv; delete a row when its fix is released.
# - A withdrawn table keeps its URL as a tombstone that says "Withdrawn" and the
#   date, and nothing else (a renamed table also links its new name). The list is
#   the data repo's withdrawal ledger, ben-domingue/irw itemtext/withdrawals.csv,
#   read at build time, plus landing/withdrawn.tsv for anything the ledger lacks.
#   The ledger wins even while Redivis still serves the table (a withdrawal is
#   recorded before its release): on 2026-09-30 that included nine tables withdrawn
#   for publishing personal data. A ledger row applies to the dataset it names, so
#   a name reused in another shard keeps its page. A table rebuilt and re-released
#   after its withdrawal is listed in landing/reinstated.tsv until the ledger can
#   record that itself.
# - A retired table (metadata/table_changes.csv: split, superseded or rebuilt
#   under another name) that has no page gets the same tombstone. One the ledger
#   lacks says "Retired" rather than "Withdrawn", and either kind links the
#   tables that replaced it, where they have pages: a pointer, not a reason
#   (2026-11-26).

# Shard name -> Redivis scoped reference. Mirrors the map in _load-data-explore.qmd;
# authoritative source is IRW_CORE_DATASETS in ben-domingue/irw metadata/redivis_config.R.
SHARD_REF <- c(
  item_response_warehouse   = "item_response_warehouse:as2e",
  item_response_warehouse_2 = "item_response_warehouse_2:epbx",
  item_response_warehouse_3 = "item_response_warehouse_3:5xaj",
  item_response_warehouse_4 = "item_response_warehouse_4:980f",
  item_response_warehouse_5 = "item_response_warehouse_5:3ykx",
  item_response_warehouse_6 = "item_response_warehouse_6:fpe6",
  item_response_warehouse_7 = "item_response_warehouse_7:ej0d",
  item_response_warehouse_8 = "item_response_warehouse_8:8b1m",
  item_response_warehouse_9 = "item_response_warehouse_9:7e99",
  item_response_warehouse_10 = "item_response_warehouse_10:0q2k",
  item_response_warehouse_11 = "item_response_warehouse_11:dts6",
  item_response_warehouse_12 = "item_response_warehouse_12:ac1e",
  item_response_warehouse_13 = "item_response_warehouse_13:f79t",
  item_response_warehouse_14 = "item_response_warehouse_14:5zgg",
  item_response_warehouse_15 = "item_response_warehouse_15:72gb",
  item_response_warehouse_16 = "item_response_warehouse_16:cnee"
)

# The non-core sources get pages too (ben-domingue/irw#2453, decided 2026-09-26).
# Their facts live in their own irw_meta tables (<prefix>_metadata, _biblio), not
# in irw_meta's `metadata`, and each is fetched in the packages with `source =`.
# Table names are unique across ALL sources -- the 66 nom tables were renamed to
# *_nom for exactly this -- so every source shares the one flat /tables/<slug>/.
# Conjoint (irw_conjoint, ben-domingue/irw#2887) has no item/resp either: its
# metadata counts respondents, tasks and profiles, and carries design fields
# (country, languages, randomization restrictions) plus a conj_outcomes table.
# Rankings (irw_rank, ben-domingue/irw#3024) keeps the core column names, but
# resp is a position and a repeated id x item is a duplicate mark; its
# rank_metadata carries the design record (method, seats, positions, ballots
# cast and with marks). `optional` = TRUE: the family's tables were released
# before rank_metadata reached irw_meta (pipeline stage 18, irw#3029), so the
# emitter skips the family, with a message, while the table is absent instead
# of failing the publish. The other families' tables are required.
# Covariance (irw_cov, cov_standard.qmd, datapages/irw#438) holds published
# matrices, not responses: one row per cell of the lower triangle. Its
# cov_metadata is one row per table x sample, so the emitter collapses it to
# one row per table and keeps the per-sample rows for the page. Optional for
# the same reason as rankings: irw_cov was released before cov_biblio reached
# irw_meta, and its pages appear once it does.
NONCORE <- data.frame(
  dataset  = c("irw_simsyn",      "irw_competitions",      "irw_nominal",      "irw_conjoint",      "irw_rank",      "irw_cov"),
  ref      = c("irw_simsyn:0btg", "irw_competitions:cmd7", "irw_nominal:614n", "irw_conjoint:5wjx", "irw_rank:93f5", "irw_cov:4e2q"),
  prefix   = c("simsyn",          "comps",                 "nominal",          "conj",              "rank",          "cov"),
  source   = c("sim",             "comp",                  "nom",              "conj",              "rank",          "cov"),
  optional = c(FALSE,             FALSE,                   FALSE,              FALSE,               TRUE,            TRUE),
  stringsAsFactors = FALSE)
# Conjoint and rankings are split across shards, because Redivis caps a dataset
# at 1,000 tables (ben-domingue/irw#2934 and #3024; new tables go to the newest
# shard, irw_rank_2 since 2026-11-01). irw_meta's conj_metadata and rank_metadata
# have one row per table and no shard column, so the emitter gives each such
# table the newest shard of its family that lists it -- the packages resolve a
# name the same way. NONCORE keeps only the first shard of each, so each
# family's metadata is read once. Keyed by the packages' `source` value.
CONJ_SHARDS <- c(irw_conjoint = "irw_conjoint:5wjx", irw_conjoint_2 = "irw_conjoint_2:142p")
RANK_SHARDS <- c(irw_rank = "irw_rank:93f5", irw_rank_2 = "irw_rank_2:byyj")
FAMILY_SHARDS <- list(conj = CONJ_SHARDS, rank = RANK_SHARDS)
FAMILY_SHARD_REFS <- unlist(unname(FAMILY_SHARDS))
PAGE_REF <- c(SHARD_REF, setNames(NONCORE$ref, NONCORE$dataset),
              FAMILY_SHARD_REFS[setdiff(names(FAMILY_SHARD_REFS), NONCORE$dataset)])

# Run a Redivis read, waiting and trying again when Redivis answers 429 (too many
# requests). The client retries a 503 but not a 429, and the landing step makes
# one list_variables() call per non-core table, thousands in a row: on 2026-12-25
# a single 429 ended a 46-minute render. Any other error is raised at once, and a
# 429 that outlasts every wait (about 8 minutes) is raised too.
RETRY_WAITS <- c(15, 30, 60, 120, 240)
redivis_retry <- function(f, waits = RETRY_WAITS, sleep = Sys.sleep) {
  for (w in c(waits, NA)) {
    r <- tryCatch(list(value = f()), error = function(e) {
      if (is.na(w) || !grepl("[429 ", conditionMessage(e), fixed = TRUE)) stop(e)
      NULL
    })
    if (!is.null(r)) return(r$value)
    message("[landing] Redivis rate limit (429); waiting ", w, "s")
    sleep(w)
  }
}

# The dictionary Sheets are hand-edited, so "missing" arrives in several spellings:
# a real NA, an empty cell, or the literal text "NA" / "N/A" / "NULL". All of them
# must count as absent, or they end up rendered as facts -- an early run emitted
# "https://doi.org/NA" as a citation and "NA" as a schema.org keyword.
blank <- function(x) {
  if (is.null(x) || length(x) == 0) return(TRUE)
  if (all(is.na(x))) return(TRUE)
  v <- trimws(as.character(x)[1])
  !nzchar(v) || toupper(v) %in% c("NA", "N/A", "NULL", "NONE", "-", "MISSING (NA)")
}

# URL slug rule: always lowercase. ~300 table names are not lowercase, and a
# case-sensitive host would serve Foo/ and foo/ as two pages while a
# case-insensitive one would collide them. The page displays the true name; only
# the path is folded. The emitter asserts no two names collapse to one slug.
slug_of <- function(x) tolower(x)

# Which collections get a page of their own at /collections/<slug>/
# (ben-domingue/irw#4090): every collection in the registry. The ones built by a
# pattern over the recorded construct name (`tagged-subset-only`) had none until
# their member lists were reviewed table by table; see REVIEWED_COLLECTIONS. Read
# by the emitter, which writes the pages, and by collections.qmd, which links to
# them.
collection_has_page <- function(coverage) {
  !is.na(coverage) & nzchar(coverage)
}

# The pattern-built collections whose members were reviewed table by table, and
# when (ben-domingue/irw#4090): wrong matches were excluded and missed tables
# added. A new pattern-built collection is not reviewed until it is added here,
# and its page then says only that a pattern chose its tables.
REVIEWED_COLLECTIONS <- c("affect_panas", "anxiety", "big_five", "dark_triad",
  "depression", "intl_assessment", "math", "mindfulness", "promis",
  "reading_vocab", "self_esteem", "wellbeing")
REVIEWED_WHEN <- "December 2026"
collection_reviewed <- function(slug) slug %in% REVIEWED_COLLECTIONS

# A small tab-separated list with a header row; '#' starts a comment. Missing
# file -> empty frame, so a checkout without the file still renders.
read_landing_list <- function(file, cols) {
  path <- file.path("landing", file)
  empty <- as.data.frame(setNames(replicate(length(cols), character(0), simplify = FALSE), cols),
                         stringsAsFactors = FALSE)
  if (!file.exists(path)) return(empty)
  ln <- readLines(path, warn = FALSE)
  ln <- ln[nzchar(trimws(ln)) & !grepl("^\\s*#", ln)]
  if (length(ln) < 2) return(empty)
  df <- utils::read.delim(text = paste(ln, collapse = "\n"), colClasses = "character",
                          stringsAsFactors = FALSE)
  df[] <- lapply(df, trimws)
  df <- df[nzchar(df$table), cols, drop = FALSE]
  df[order(tolower(df$table)), , drop = FALSE]
}

known_issues  <- function() read_landing_list("known_issues.tsv", c("table", "issue"))

# Withdrawals are recorded once, in the data repo's ledger, when a table is taken
# down. Keeping a second hand-kept list here is how 112 withdrawn tables became
# 404s in September 2026: none of them reached withdrawn.tsv. So the ledger is read,
# not forked. Only whole-table withdrawals of response data count; irw_text rows
# are item text, which has no page. A ledger note "renamed [to] <name>" gives the
# table's new name.
WITHDRAWALS_URL <- paste0("https://raw.githubusercontent.com/ben-domingue/irw/main/",
                          "itemtext/withdrawals.csv")
.ledger_cache <- NULL
withdrawal_ledger <- function() {
  if (!is.null(.ledger_cache)) return(.ledger_cache)
  w <- tryCatch({
    con <- url(WITHDRAWALS_URL)
    on.exit(try(close(con), silent = TRUE), add = TRUE)
    utils::read.csv(con, colClasses = "character", na.strings = character(0),
                    encoding = "UTF-8")
  }, error = function(e) {
    # In CI a missing ledger would turn every tombstone it holds into a 404 on
    # the live site, so it stops the build. Locally it reads as empty.
    if (nzchar(Sys.getenv("CI")))
      stop("[landing] withdrawals.csv unreadable (", conditionMessage(e), "); ",
           "refusing to publish without the tombstones it lists.", call. = FALSE)
    message("[landing] withdrawals.csv unreadable (", conditionMessage(e),
            "); only landing/withdrawn.tsv is used (local preview only)")
    NULL
  })
  out <- data.frame(table = character(0), dataset = character(0), date = character(0),
                    renamed_to = character(0), stringsAsFactors = FALSE)
  if (!is.null(w) && nrow(w)) {
    w[] <- lapply(w, trimws)
    w <- w[w$kind == "whole" & !startsWith(w$dataset, "irw_text") & nzchar(w$table), , drop = FALSE]
    ren <- regmatches(w$note, regexec("renamed (?:to )?([A-Za-z0-9_-]+)", w$note, perl = TRUE))
    out <- data.frame(table = w$table, dataset = w$dataset, date = substr(w$withdrawn, 1, 10),
                      renamed_to = vapply(ren, function(m) if (length(m) > 1) m[2] else "",
                                          character(1)),
                      stringsAsFactors = FALSE)
  }
  assign(".ledger_cache", out, envir = globalenv())
  out
}

# Every withdrawn table: the ledger, then withdrawn.tsv for any table the ledger
# does not have. One row per table (case-folded, as the URL slug is), sorted.
withdrawn_tbl <- function() {
  local <- read_landing_list("withdrawn.tsv", c("table", "date"))
  local$dataset <- rep("", nrow(local))      # "" = whichever dataset holds it
  local$renamed_to <- rep("", nrow(local))
  local <- local[c("table", "dataset", "date", "renamed_to")]
  # A ledger row for a table since rebuilt and re-released (landing/reinstated.tsv)
  # no longer counts. The ledger itself cannot say so yet.
  back <- tolower(read_landing_list("reinstated.tsv", c("table", "ref"))$table)
  ledger <- withdrawal_ledger()
  ledger <- ledger[!(tolower(ledger$table) %in% back), , drop = FALSE]
  w <- rbind(ledger, local)
  w <- w[!duplicated(paste(tolower(w$table), w$dataset)), , drop = FALSE]
  w[order(tolower(w$table)), , drop = FALSE]
}

# Retired tables, from the data repo's metadata/table_changes.csv: a table whose
# latest row there begins "Retired" (a later "Restored" row undoes it). Many are
# also in the withdrawal ledger; ~30 (mostly conj, rank and sports tables split or
# superseded) were not, so their URLs 404ed once the table left Redivis (Search
# Console, 2026-11-26). One row per table: the date of that retirement and its
# successors from `replaced_by` (one per row, or "; "-separated), as
# "a; b; c", sorted. Read, not forked, for the same reason as the ledger.
TABLE_CHANGES_URL <- paste0("https://raw.githubusercontent.com/ben-domingue/irw/main/",
                            "metadata/table_changes.csv")
.retired_cache <- NULL
retired_tbl <- function() {
  if (!is.null(.retired_cache)) return(.retired_cache)
  out <- data.frame(table = character(0), date = character(0), successors = character(0),
                    stringsAsFactors = FALSE)
  tc <- tryCatch({
    con <- url(TABLE_CHANGES_URL)
    on.exit(try(close(con), silent = TRUE), add = TRUE)
    utils::read.csv(con, colClasses = "character", na.strings = character(0),
                    encoding = "UTF-8", check.names = FALSE)
  }, error = function(e) {
    # As with the ledger: in CI a missing file would 404 every retired table's URL.
    if (nzchar(Sys.getenv("CI")))
      stop("[landing] table_changes.csv unreadable (", conditionMessage(e), "); ",
           "refusing to publish without the retired-table pages it gives.", call. = FALSE)
    message("[landing] table_changes.csv unreadable (", conditionMessage(e),
            "); no retired-table pages (local preview only)")
    NULL
  })
  if (!is.null(tc) && nrow(tc)) {
    names(tc) <- sub("^﻿", "", names(tc))
    tc[] <- lapply(tc, trimws)
    tc <- tc[nzchar(tc$table), , drop = FALSE]
    key <- tolower(tc$table)
    ver <- suppressWarnings(as.numeric(tc$irw_version))
    ver[is.na(ver)] <- -Inf
    # Latest row per table: highest irw_version, file order breaking ties.
    o <- order(key, ver, seq_along(key))
    last <- tc[o, , drop = FALSE][!duplicated(key[o], fromLast = TRUE), , drop = FALSE]
    last <- last[grepl("^Retired", last$change), , drop = FALSE]
    if (nrow(last)) {
      succ <- vapply(seq_len(nrow(last)), function(i) {
        k <- tolower(last$table[i])
        same <- tc[key == k & grepl("^Retired", tc$change) &
                   tc$irw_version == last$irw_version[i], , drop = FALSE]
        s <- trimws(unlist(strsplit(same$replaced_by, ";", fixed = TRUE)))
        s <- unique(s[nzchar(s)])
        paste(s[order(tolower(s))], collapse = "; ")
      }, character(1))
      out <- data.frame(table = last$table, date = substr(last$date, 1, 10),
                        successors = succ, stringsAsFactors = FALSE)
      out <- out[order(tolower(out$table)), , drop = FALSE]
    }
  }
  assign(".retired_cache", out, envir = globalenv())
  out
}

# TRUE where table `tb` in dataset `ds` is withdrawn. A ledger dataset ending in
# "*" (item_response_warehouse*) covers every dataset with that prefix.
is_withdrawn <- function(tb, ds, w = withdrawn_tbl()) {
  vapply(seq_along(tb), function(i) {
    hit <- w[tolower(w$table) == tolower(tb[i]), , drop = FALSE]
    any(!nzchar(hit$dataset) | hit$dataset == ds[i] |
        (endsWith(hit$dataset, "*") & startsWith(ds[i], sub("\\*$", "", hit$dataset))))
  }, logical(1))
}

# The tables that get a full landing page. `md` is irw_meta's metadata table,
# `bib` its biblio table (the emitter appends the non-core sources' rows to both,
# with `dataset` set; data.qmd passes the core tables alone); `live` is optionally the table names Redivis actually
# lists, so a table still in metadata after it left Redivis gets no page, and a
# withdrawn table (see withdrawn_tbl) never gets one.
# Returns the true table names, sorted.
page_tables <- function(md, bib, live = NULL) {
  md_names <- trimws(as.character(md$table))
  in_shard <- as.character(md$dataset) %in% names(PAGE_REF)
  lic <- setNames(as.character(bib$Derived_License), tolower(trimws(as.character(bib$table))))
  has_lic <- vapply(tolower(md_names), function(k) !blank(lic[k]), logical(1))
  keep <- in_shard & has_lic & !is_withdrawn(md_names, as.character(md$dataset))
  if (!is.null(live)) keep <- keep & tolower(md_names) %in% tolower(live)
  out <- unique(md_names[keep])
  out[order(tolower(out))]
}
