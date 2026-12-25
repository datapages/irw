# Per-collection pages (ben-domingue/irw#4090).
#
# Emits _site/collections/<slug>/index.html for every collection that
# collection_has_page() (landing/page_rules.R) allows, plus
# _site/sitemap-collections.xml. Sourced by landing/emit_landing_pages.R, which
# has already read the registry, the memberships and every table's facts, and
# calls emit_collection_pages() once its own pages are written. Nothing here
# reads Redivis or the network.
#
# A member is listed only if it has a table page: the page links every member,
# and a table without a page (no licence, withdrawn) has nothing to link to. So
# the count a page states is the count it lists, which can be lower than the
# registry's n_tables.
#
# OUTPUT IS DETERMINISTIC, like the table pages (rule 1 in the emitter): no
# dates of its own, radix ordering throughout.
#
# Uses the emitter's esc(), chr(), blank(), num_fmt(), num_raw(),
# licence_terms(), PAGE_CSS and SITE_URL.

COLL_DIR <- file.path("_site", "collections")

COLL_CSS <- paste0(
".lead{font-size:1.02rem;margin:.6rem 0 1rem}",
"ul.refs{padding-left:1.1rem}ul.refs li{margin:.45rem 0}",
".why{display:block;color:#555;font-size:.8rem}",
"table.m{border-collapse:collapse;width:100%;font-size:.88rem;min-width:36rem}",
"table.m th{text-align:left;font-weight:600;color:#444;padding:.35rem .7rem .35rem 0;",
"border-bottom:1px solid #e3e3e3;white-space:nowrap}",
"table.m td{padding:.3rem .7rem .3rem 0;border-top:1px solid #f0f0f0;vertical-align:top}",
"table.m td.n,table.m th.n{text-align:right;font-variant-numeric:tabular-nums}",
"table.m td.lic{white-space:nowrap}",
".bar{display:flex;height:8px;border-radius:4px;overflow:hidden;background:#eceef0;",
"max-width:22rem;margin:.3rem 0}.bar span{display:block;height:100%}",
".b-wording{background:#2f6b5c}.b-supplied{background:#7b93b8}.b-name{background:#c9a86a}",
".sw{display:inline-block;width:9px;height:9px;border-radius:2px;margin-right:.3rem}",
".count{font-size:.85rem;color:#666;margin:0 0 .4rem}",
"details.more summary{cursor:pointer;color:#8c1515}",
"@media(max-width:560px){table.kv th{width:7.5rem}}")

# Sort on each cell's data-v, so a formatted number sorts as a number; the
# filter matches anything in the row.
COLL_JS <- paste0(
"<script>\n",
"var sd={};\n",
"function srt(c,num){var rs=[].slice.call(document.querySelectorAll('#tbl tbody tr'));\n",
" var d=(c in sd)?!sd[c]:!num;sd={};sd[c]=d;\n",
" rs.sort(function(a,b){var x=a.cells[c].dataset.v,y=b.cells[c].dataset.v;if(num){x=+x;y=+y}\n",
"  return x<y?(d?-1:1):x>y?(d?1:-1):0});\n",
" var p=rs[0].parentNode;rs.forEach(function(r){p.appendChild(r)})}\n",
"function flt(q){q=q.toLowerCase();var n=0;\n",
" document.querySelectorAll('#tbl tbody tr').forEach(function(r){\n",
"  var ok=r.textContent.toLowerCase().indexOf(q)>=0;r.style.display=ok?'':'none';if(ok)n++});\n",
" document.getElementById('shown').textContent=n}\n",
"</script>\n")

# The tags record languages as ISO 639-2 codes. Names for the ones in use; a
# code not listed here is shown as it is.
COLL_LANG <- c(
  ara = "Arabic", ben = "Bengali", bul = "Bulgarian", chi = "Chinese", cze = "Czech",
  dan = "Danish", dut = "Dutch", eng = "English", fin = "Finnish", fre = "French",
  ger = "German", gre = "Greek", heb = "Hebrew", hin = "Hindi", hrv = "Croatian", hun = "Hungarian",
  ind = "Indonesian", ita = "Italian", jpn = "Japanese", kor = "Korean", may = "Malay",
  nor = "Norwegian", per = "Persian", pol = "Polish", por = "Portuguese", rum = "Romanian",
  rus = "Russian", spa = "Spanish", srp = "Serbian", swe = "Swedish", tha = "Thai",
  tur = "Turkish", ukr = "Ukrainian", urd = "Urdu", vie = "Vietnamese")

# How an exact-instrument membership was decided; the same three words, in the
# same order, as collections.qmd.
COLL_BASES <- c(
  wording  = "the study's own item text matches the instrument",
  supplied = "IRW supplied the canonical wording, so identity is IRW's assertion",
  name     = "only the table's metadata names the instrument")

# Totals over a collection pass 2^31, which the emitter's num_fmt() (integer)
# cannot hold.
coll_big <- function(x) format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE)
coll_short <- function(x) {
  if (x >= 1e9) paste0(formatC(x / 1e9, format = "f", digits = 1), " billion")
  else if (x >= 1e6) paste0(formatC(x / 1e6, format = "f", digits = 1), " million")
  else coll_big(x)
}

coll_url <- function(slug) paste0(SITE_URL, "/collections/", slug, "/")

# Where a collection is described: its own page, or its entry on the
# collections page when it has none.
coll_link <- function(slug, coverage) {
  if (isTRUE(collection_has_page(coverage))) coll_url(slug)
  else paste0(SITE_URL, "/collections.html#", slug)
}

# The registry definition with the clause the pipeline appends removed (the
# search denominator, or the revision date), since the page states both itself.
# An exact-instrument definition goes on to describe how membership was
# decided, which the page shows as a legend; it is cut after the sentence
# naming what is not a member.
coll_definition <- function(def, exact) {
  d <- sub("\\s*\\((searched the|hand-curated;).*\\)\\s*$", "", chr(def))
  if (exact) {
    d <- sub("^(.*?Not members[^.]*\\.).*$", "\\1", d)
    d <- sub(" \\(basis then notes it, e\\.g\\. \"subscale: \\.\\.\\.\"\\)", "", d)
  }
  # Pointers to the data repo's issues, for its maintainers rather than a reader.
  d <- gsub("\\s*\\([^()]*#[0-9]+\\)", "", d)
  trimws(d)
}

# `backticks` in registry prose become <code>.
coll_code <- function(x) gsub("`([^`]+)`", "<code>\\1</code>", esc(x))

coll_coverage <- function(coverage, definition, slug) {
  rev <- regmatches(definition, regexpr("[0-9]{4}-[0-9]{2}-[0-9]{2}(?=, not re-checked)",
                                        definition, perl = TRUE))
  if (identical(coverage, "curated-only")) paste0(
    "Hand-curated, table by table", if (length(rev)) paste0("; list last revised ", rev) else "",
    ". It is not re-checked when tables are added, so a table that qualifies may ",
    "have entered the IRW since.")
  else if (identical(coverage, "tagged-subset-only")) paste0(
    "Matched by a pattern over each table's recorded construct name",
    if (collection_reviewed(slug)) paste0(", then reviewed table by table in ", REVIEWED_WHEN,
      ": wrong matches were removed and missed tables added. Tables added since are ",
      "matched by the pattern alone, and one with no construct name recorded is not matched")
    else ". A table with no construct name recorded is not matched",
    ", so some that belong may be missing.")
  else paste0("Assigned from the published metadata of every documented table, so the ",
              "list is complete for what the IRW holds.")
}

# Hand-written text for a collection, landing/collection_text/<slug>.yml
# (ben-domingue/irw#4150; the keys are described in that folder's README).
# NULL when the collection has no file. A malformed file stops the build.
COLL_TEXT_KEYS <- c("about", "before_you_pool", "ideas", "papers", "vignettes")
read_collection_text <- function(slug, dir = file.path("landing", "collection_text")) {
  path <- file.path(dir, paste0(slug, ".yml"))
  if (!file.exists(path)) return(NULL)
  x <- yaml::read_yaml(path)
  bad <- setdiff(names(x), COLL_TEXT_KEYS)
  if (length(bad)) stop("[landing] ", path, ": unknown key(s): ", paste(bad, collapse = ", "))
  for (p in x$papers) if (is.null(p$ref) || !grepl("^10\\.[0-9]+/", chr(p$doi)))
    stop("[landing] ", path, ": every paper needs a ref and a doi")
  for (v in x$vignettes) if (is.null(v$title) ||
      !file.exists(file.path("vignettes", paste0(chr(v$page), ".qmd"))))
    stop("[landing] ", path, ": no such vignette: ", chr(v$page))
  x
}

coll_text_list <- function(heading, x) if (!length(x)) "" else paste0(
  "<h2>", heading, "</h2>\n<ul>\n",
  paste0("<li>", vapply(x, coll_code, character(1)), "</li>", collapse = "\n"), "\n</ul>\n")

# The text in the two places it appears: `top` under the definition, `end`
# after the source studies.
coll_text_html <- function(x) {
  if (is.null(x)) return(list(top = "", end = ""))
  link <- function(url, label) paste0("<a href=\"", esc(url), "\">", esc(label), "</a>")
  papers <- if (length(x$papers)) paste0("<h2>Background papers</h2>\n<ul class=\"refs\">\n",
    paste0(vapply(x$papers, function(p) paste0("<li>", esc(p$ref), " ",
      link(paste0("https://doi.org/", p$doi), paste0("doi:", p$doi)), "</li>"),
      character(1)), collapse = "\n"), "\n</ul>\n") else ""
  vig <- if (length(x$vignettes)) paste0("<h2>Related vignettes</h2>\n<ul>\n",
    paste0(vapply(x$vignettes, function(v) paste0("<li>",
      link(paste0(SITE_URL, "/vignettes/", v$page, ".html"), v$title), "</li>"),
      character(1)), collapse = "\n"), "\n</ul>\n") else ""
  list(top = paste0(if (length(x$about)) paste0("<p>", vapply(x$about, coll_code, character(1)),
                      "</p>\n", collapse = "") else "",
                    coll_text_list("Before you pool these tables", x$before_you_pool)),
       end = paste0(coll_text_list("Research ideas", x$ideas), papers, vig))
}

coll_pills <- function(counts, labels = names(counts)) paste0(vapply(seq_along(counts), function(i)
  paste0("<span class=\"pill\">", esc(labels[i]), " &times; ", counts[[i]], "</span>"),
  character(1)), collapse = "")

# r: one registry row (list). m: one row per member with a page -- table, slug,
# basis, n_responses, n_participants, n_items, license, description, reference,
# doi_url, lang, variables (a "|"-joined string), in table order. related: the
# collections sharing most members -- collection, label, coverage, n_shared,
# n_tables.
build_collection_page <- function(r, m, related, irw_version) {
  slug <- chr(r$collection); label <- chr(r$label)
  txt <- coll_text_html(read_collection_text(slug))
  n <- nrow(m)
  curated <- identical(chr(r$coverage), "curated-only")
  exact <- curated && identical(chr(r$kind), "instrument")
  def <- coll_definition(r$definition, exact)
  resp <- suppressWarnings(as.numeric(m$n_responses))
  part <- suppressWarnings(as.numeric(m$n_participants))
  items <- suppressWarnings(as.numeric(m$n_items))
  tot <- sum(resp, na.rm = TRUE)
  tot_short <- coll_short(tot)

  heading <- paste0(label, " item response data")
  title <- paste0(heading, ": ", n, " open ", if (n == 1) "dataset" else "datasets",
                  " | Item Response Warehouse")
  desc <- paste0(n, " open item-level ", if (n == 1) "dataset" else "datasets",
                 " in one long format (", tot_short, " responses). ", gsub("`", "", def))
  if (nchar(desc) > 300) desc <- paste0(sub("\\s+\\S*$", "", substr(desc, 1, 297)), "...")

  kv <- function(k, v) paste0("<tr><th>", k, "</th><td>", v, "</td></tr>\n")
  lic <- table(m$license)
  lic <- lic[order(-as.integer(lic), names(lic), method = "radix")]
  rows <- c(
    kv("Tables", num_fmt(n)),
    kv("Responses", coll_big(tot)),
    kv("Participants", paste0(coll_big(sum(part, na.rm = TRUE)),
       " <span class=\"note\">(summed over tables; the same people can appear in more than one)</span>")),
    kv("Items per table", paste0("median ", num_fmt(stats::median(items, na.rm = TRUE)),
       ", range ", num_fmt(min(items, na.rm = TRUE)), " to ", num_fmt(max(items, na.rm = TRUE)))),
    kv("Licences", coll_pills(lic)),
    kv("Coverage", esc(coll_coverage(chr(r$coverage), chr(r$definition), slug))))

  lg <- trimws(unlist(strsplit(m$lang[nzchar(m$lang)], "[,;]")))
  lg <- lg[nzchar(lg) & toupper(lg) != "NA"]
  if (length(lg)) {
    lt <- table(lg)
    lt <- lt[order(-as.integer(lt), names(lt), method = "radix")]
    nolang <- sum(!nzchar(m$lang) | toupper(m$lang) == "NA")
    rows <- c(rows, kv("Languages", paste0(
      coll_pills(lt, ifelse(names(lt) %in% names(COLL_LANG), COLL_LANG[names(lt)], names(lt))),
      if (nolang) paste0(" <span class=\"note\">(", nolang, " not recorded)</span>") else "")))
  }

  # What else the member tables carry, from their published column lists. The
  # column that defines a rule-built collection is left out: every member has it.
  vars <- strsplit(m$variables, "|", fixed = TRUE)
  has <- function(pat) sum(vapply(vars, function(v) any(grepl(pat, v)), logical(1)))
  extra <- c("a wave" = has("^wave$"), "a treatment assignment" = has("^treat$"),
             "a cluster id" = has("^cluster_id$"), "a randomization block" = has("^block_id$"),
             "response times" = has("^rt$"), "a rater" = has("^rater$"),
             "person covariates" = has("^cov_"), "item covariates" = has("^itemcov_"))
  extra <- extra[extra > 0 & extra < n]
  if (length(extra)) rows <- c(rows, kv("Tables that also record", coll_pills(extra)))

  if (exact) {
    m$b <- trimws(sub(";.*$", "", m$basis))
    m$note <- ifelse(grepl(";", m$basis, fixed = TRUE), trimws(sub("^[^;]*;", "", m$basis)), "")
    cnt <- vapply(names(COLL_BASES), function(b) sum(m$b == b), integer(1))
    rows <- c(rows, kv("How tables were identified", paste0(
      "<div class=\"bar\">", paste0(vapply(names(COLL_BASES), function(b) if (cnt[[b]]) paste0(
        "<span class=\"b-", b, "\" style=\"width:", round(100 * cnt[[b]] / n, 2), "%\"></span>") else "",
        character(1)), collapse = ""), "</div>",
      paste0(vapply(names(COLL_BASES), function(b) paste0(
        "<div class=\"note\"><span class=\"sw b-", b, "\"></span><b>", b, "</b> (", cnt[[b]], "): ",
        esc(COLL_BASES[[b]]), "</div>"), character(1)), collapse = ""))))
  }

  snippet <- paste0("<h2>Get the data</h2>\n",
    "<pre># R\nlibrary(irw)\ntabs &lt;- irw_collection(\"", esc(slug), "\")      # the table names\n",
    "dat  &lt;- irw_fetch(tabs)                 # named list, one long-format table each\n",
    "irw_save_bibtex(tabs, output_file = \"", esc(slug), ".bib\")\n",
    if (exact) paste0("\n# only the tables whose own item text was checked\n",
      "m &lt;- irw_collection_members(collection = \"", esc(slug), "\")\n",
      "m[startsWith(m$basis, \"wording\"), ]\n") else "",
    "</pre>\n<pre># Python\nimport irw\ntabs = irw.collection(\"", esc(slug), "\")\n",
    "dat  = irw.fetch(tabs)                   # dict keyed by table name\n</pre>\n",
    "<p class=\"note\">Cite the original source of every table you use; ",
    "<code>irw_save_bibtex()</code> writes the entries. Membership is the IRW&rsquo;s ",
    "judgment and is worth checking before you use a collection as a sample: see ",
    "<a href=\"", SITE_URL, "/collections.html\">Collections</a> for how each kind is built.</p>\n")

  basis_cell <- function(i) {
    if (exact) paste0("<td data-v=\"", esc(m$b[i]), "\">",
      if (m$b[i] %in% names(COLL_BASES)) paste0("<span class=\"sw b-", m$b[i], "\"></span>") else "",
      esc(m$b[i]), if (nzchar(m$note[i])) paste0(" <span class=\"pill\">", esc(m$note[i]), "</span>") else "",
      "</td>")
    else paste0("<td data-v=\"", esc(tolower(m$basis[i])), "\">", esc(m$basis[i]), "</td>")
  }
  trs <- paste0(vapply(seq_len(n), function(i) {
    # A one-line description under each name, except on the very long lists,
    # where it would triple the page.
    d <- if (n > 500) "" else m$description[i]
    if (nchar(d) > 150) d <- paste0(sub("\\s+\\S*$", "", substr(d, 1, 150)), "...")
    paste0("<tr><td data-v=\"", esc(m$slug[i]), "\"><a href=\"", SITE_URL, "/tables/", esc(m$slug[i]), "/\">",
      esc(m$table[i]), "</a>", if (nzchar(d)) paste0("<span class=\"why\">", esc(d), "</span>") else "", "</td>",
      "<td class=\"n\" data-v=\"", num_raw(m$n_responses[i]), "\">", esc(num_fmt(m$n_responses[i])), "</td>",
      "<td class=\"n\" data-v=\"", num_raw(m$n_participants[i]), "\">", esc(num_fmt(m$n_participants[i])), "</td>",
      "<td class=\"n\" data-v=\"", num_raw(m$n_items[i]), "\">", esc(num_fmt(m$n_items[i])), "</td>",
      "<td class=\"lic", if (length(licence_terms(m$license[i]))) " restrict" else "", "\" data-v=\"",
      esc(tolower(m$license[i])), "\">", esc(m$license[i]), "</td>",
      if (curated) basis_cell(i) else "", "</tr>")
  }, character(1)), collapse = "\n")
  tbl <- paste0("<h2>Tables (", num_fmt(n), ")</h2>\n",
    "<input class=\"find\" type=\"search\" placeholder=\"Filter tables\" aria-label=\"Filter tables\" ",
    "oninput=\"flt(this.value)\">\n",
    "<p class=\"count\"><span id=\"shown\">", n, "</span> of ", n, " shown. Click a heading to sort.</p>\n",
    "<div class=\"scroll\"><table class=\"m\" id=\"tbl\"><thead><tr>",
    "<th class=\"s\" onclick=\"srt(0,0)\">Table</th>",
    "<th class=\"s n\" onclick=\"srt(1,1)\">Responses</th>",
    "<th class=\"s n\" onclick=\"srt(2,1)\">Participants</th>",
    "<th class=\"s n\" onclick=\"srt(3,1)\">Items</th>",
    "<th class=\"s\" onclick=\"srt(4,0)\">Licence</th>",
    if (curated) "<th class=\"s\" onclick=\"srt(5,0)\">Basis</th>" else "",
    "</tr></thead>\n<tbody>\n", trs, "\n</tbody></table></div>\n")

  # The studies the tables come from, as the bibliography records them.
  ref <- gsub("\\s+", " ", trimws(m$reference))
  u <- !duplicated(ref) & nzchar(ref)
  refs <- ref[u]; dois <- m$doi_url[u]
  o <- order(tolower(refs), method = "radix"); refs <- refs[o]; dois <- dois[o]
  studies <- ""
  if (length(refs)) {
    lis <- paste0(vapply(seq_along(refs), function(i) paste0("<li>", esc(refs[i]),
      if (nzchar(dois[i]) && !grepl(sub("^https?://(dx\\.)?doi\\.org/", "", dois[i]), refs[i], fixed = TRUE))
        paste0(" <a href=\"", esc(dois[i]), "\">", esc(sub("^https?://(dx\\.)?doi\\.org/", "doi:", dois[i])), "</a>")
      else "", "</li>"), character(1)), collapse = "\n")
    lead <- paste0("<p class=\"note\">The publications and deposits these tables come from, as ",
                   "recorded in the IRW bibliography.</p>\n")
    studies <- paste0("<h2>Source studies (", num_fmt(length(refs)), ")</h2>\n", lead,
      if (length(refs) > 40) paste0("<details class=\"more\"><summary>Show all ", num_fmt(length(refs)),
        "</summary>\n<ul class=\"refs\">\n", lis, "\n</ul>\n</details>\n")
      else paste0("<ul class=\"refs\">\n", lis, "\n</ul>\n"))
  }

  rel <- ""
  if (nrow(related)) rel <- paste0("<h2>Related collections</h2>\n<ul>\n",
    paste0(vapply(seq_len(nrow(related)), function(i) paste0(
      "<li><a href=\"", coll_link(related$collection[i], related$coverage[i]), "\">",
      esc(related$label[i]), "</a> <code>", esc(related$collection[i]), "</code>: ",
      num_fmt(related$n_shared[i]), " of these ", num_fmt(n), " tables are also in it</li>"),
      character(1)), collapse = "\n"), "\n</ul>\n")

  jsonld <- toJSON(list(
    `@context` = "https://schema.org", `@type` = "CollectionPage", name = heading,
    description = desc, url = coll_url(slug),
    isPartOf = list(`@type` = "WebSite", name = "Item Response Warehouse", url = SITE_URL),
    mainEntity = list(`@type` = "ItemList", numberOfItems = n,
      itemListElement = lapply(seq_len(n), function(i) list(
        `@type` = "ListItem", position = i, name = m$table[i],
        url = paste0(SITE_URL, "/tables/", m$slug[i], "/"))))),
    auto_unbox = TRUE, pretty = TRUE)

  paste0(
"<!doctype html>\n<html lang=\"en\">\n<head>\n<meta charset=\"utf-8\">\n",
"<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n",
"<title>", esc(title), "</title>\n",
"<link rel=\"canonical\" href=\"", coll_url(slug), "\">\n",
"<meta name=\"description\" content=\"", esc(desc), "\">\n",
"<meta property=\"og:title\" content=\"", esc(heading), "\">\n",
"<meta property=\"og:description\" content=\"", esc(desc), "\">\n",
"<meta property=\"og:url\" content=\"", coll_url(slug), "\">\n",
"<meta property=\"og:image\" content=\"", SITE_URL, "/logos/og-image.png\">\n",
"<script type=\"application/ld+json\">\n", jsonld, "\n</script>\n",
"<style>", PAGE_CSS, COLL_CSS, "</style>\n</head>\n<body>\n",
"<nav class=\"crumb\"><a href=\"", SITE_URL, "/\">Item Response Warehouse</a> / ",
"<a href=\"", SITE_URL, "/collections.html\">Collections</a> / ", esc(label), "</nav>\n",
"<h1>", esc(heading), "</h1>\n",
"<p class=\"sub\">", num_fmt(n), " open ", if (n == 1) "dataset" else "datasets", " &middot; ",
tot_short, " responses &middot; collection <code>", esc(slug), "</code></p>\n",
"<p class=\"lead\">", coll_code(def), "</p>\n",
txt$top,
"<table class=\"kv\">\n", paste0(rows, collapse = ""), "</table>\n",
snippet, tbl, studies, txt$end, rel, COLL_JS,
"<footer>Item Response Warehouse, IRW v", esc(irw_version), ".</footer>\n",
"</body>\n</html>\n")
}

# coll, cmem: irw_meta's `collections` and `collection_members`. info: one row
# per table that has a page (see the emitter's main()), keyed by lower-case
# table name in `.k`. Returns the URLs written, invisibly.
emit_collection_pages <- function(coll, cmem, info, irw_version) {
  unlink(COLL_DIR, recursive = TRUE)
  if (!nrow(coll) || !nrow(cmem)) {
    message("[landing] no collections in irw_meta; no collection pages")
    return(invisible(character(0)))
  }
  dir.create(COLL_DIR, recursive = TRUE, showWarnings = FALSE)
  cmem$.k <- tolower(trimws(as.character(cmem$table)))
  cmem <- cmem[cmem$.k %in% info$.k, , drop = FALSE]
  coll <- coll[order(as.character(coll$collection), method = "radix"), , drop = FALSE]
  urls <- character(0); skipped <- character(0)
  for (i in seq_len(nrow(coll))) {
    r <- as.list(coll[i, , drop = FALSE])
    slug <- chr(r$collection)
    if (!isTRUE(collection_has_page(chr(r$coverage)))) { skipped <- c(skipped, slug); next }
    cm <- cmem[as.character(cmem$collection) == slug, , drop = FALSE]
    cm <- cm[!duplicated(cm$.k), , drop = FALSE]
    if (!nrow(cm)) { skipped <- c(skipped, slug); next }
    m <- info[match(cm$.k, info$.k), , drop = FALSE]
    m$basis <- vapply(cm$basis, chr, character(1))
    m <- m[order(m$.k, method = "radix"), , drop = FALSE]
    # Collections sharing members with this one: at least two tables and 3% of
    # the list, the eight largest overlaps.
    oth <- cmem[cmem$.k %in% m$.k & as.character(cmem$collection) != slug, , drop = FALSE]
    oth <- oth[!duplicated(paste(oth$collection, oth$.k)), , drop = FALSE]
    ov <- table(as.character(oth$collection))
    ov <- ov[ov >= max(2, ceiling(0.03 * nrow(m)))]
    if (length(ov)) ov <- utils::head(ov[order(-as.integer(ov), names(ov), method = "radix")], 8)
    ri <- match(names(ov), as.character(coll$collection))
    related <- data.frame(collection = names(ov), label = vapply(coll$label[ri], chr, character(1)),
                          coverage = vapply(coll$coverage[ri], chr, character(1)),
                          n_shared = as.integer(ov), stringsAsFactors = FALSE)
    page_dir <- file.path(COLL_DIR, slug)
    dir.create(page_dir, recursive = TRUE, showWarnings = FALSE)
    writeLines(build_collection_page(r, m, related, irw_version), file.path(page_dir, "index.html"))
    urls <- c(urls, coll_url(slug))
  }
  # /collections/ itself is not a page; send it to the one that lists them.
  writeLines(paste0(
    "<!doctype html>\n<html lang=\"en\">\n<head>\n<meta charset=\"utf-8\">\n",
    "<title>IRW Collections</title>\n<meta name=\"robots\" content=\"noindex\">\n",
    "<link rel=\"canonical\" href=\"", SITE_URL, "/collections.html\">\n",
    "<meta http-equiv=\"refresh\" content=\"0; url=", SITE_URL, "/collections.html\">\n",
    "</head>\n<body>\n<p><a href=\"", SITE_URL, "/collections.html\">IRW Collections</a></p>\n",
    "</body>\n</html>\n"), file.path(COLL_DIR, "index.html"))
  writeLines(c("<?xml version=\"1.0\" encoding=\"UTF-8\"?>",
               "<urlset xmlns=\"http://www.sitemaps.org/schemas/sitemap/0.9\">",
               paste0("  <url><loc>", sort(urls, method = "radix"), "</loc></url>"),
               "</urlset>"), file.path("_site", "sitemap-collections.xml"))
  message("[landing] emitted ", length(urls), " collection pages; ", length(skipped),
          " collections have none (no member with a page): ",
          paste(skipped, collapse = ", "))
  invisible(urls)
}
