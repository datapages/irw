# Written text for the collection pages

One optional file per collection, `<slug>.yml`, read by `landing/collection_pages.R` (ben-domingue/irw#4150). A collection without a file keeps its generated page unchanged. Each file is reviewed by a person before it ships.

| Key | Holds |
|---|---|
| `about` | One to three paragraphs, shown under the definition |
| `before_you_pool` | Things to check before combining the tables |
| `ideas` | Questions the collection could help answer |
| `papers` | Background papers: `ref`, and a `doi` that has been resolved |
| `vignettes` | IRW vignettes on related data: `title`, and `page`, the file name under `vignettes/` without its extension |

Plain text; only `backticks` are formatted. Leave out counts of tables or people: membership changes at each release and the page already states them. An unknown key, a paper without a `doi` or a vignette that does not exist stops the build.
