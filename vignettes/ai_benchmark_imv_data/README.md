# Data notes for the AI-benchmark IMV vignette

## bbq_item_labels.csv

One row per item (998) of the IRW table `jiang_2026_openeval_bbq_helm`, with the item key and three
metadata fields from the upstream BBQ benchmark: `context_condition` (ambig/disambig),
`question_polarity` (neg/nonneg) and `category` (11 values). Question and answer text are not included.

- Source: BBQ, https://github.com/nyu-mll/BBQ, licensed CC BY 4.0
  (https://creativecommons.org/licenses/by/4.0/). The labels are reached through OpenEval,
  `Open-Eval-Commons/OpenEval`, pinned at revision `23a1ded985b3c2cdaaddb27581a35bfabe0ad7e7`
  (`23a1ded9`), file `item/bbq-00000-of-00001.parquet`.
- Attribution: Parrish, A., Chen, A., Nangia, N., Padmakumar, V., Phang, J., Thompson, J., Htut, P. M.,
  and Bowman, S. R. (2022). BBQ: A hand-built bias benchmark for question answering. Findings of the
  Association for Computational Linguistics: ACL 2022, pp. 2086-2105. https://aclanthology.org/2022.findings-acl.165/
- Rebuild: `Rscript vignettes/ai_benchmark_imv_bbq_compute.R labels` from the repository root. It
  downloads the pinned parquet, keeps only the item id and the three label fields
  (`parse_openeval_bbq_labels`), and rewrites this file. A rebuild from a fresh download gave a
  byte-identical file (sha256 `69fbb0e2d8cb022cdeebcb04f5fb16138ad622dbbd593a5b789d97c43afc64f4`).
  The script reads the item ids from the cached response table
  (`~/.cache/irw/ai_benchmark_imv/long/jiang_2026_openeval_bbq_helm_resp.rds`, or `$AI_IMV_CACHE/long/`).
  From a fresh clone, build that table first with `Rscript vignettes/ai_benchmark_imv_compute.R list`
  (needs a Redivis sign-in for `irw`). It fetches the IRW tables, prepares every benchmark including
  `jiang_2026_openeval_bbq_helm` into `long/<table>_resp.rds`, and fits nothing. Then run the `labels` step.

## model_family.csv

One row per model id (57) of the same table. Rule: the family is the part of the model id before its
first hyphen (`qwen-2.5-7b-instruct` is `qwen`, `redpajama-incite-3b-chat` is `redpajama`). It follows
the name only, not the base model, so `vicuna` and `alpaca` are separate from `llama`. All 57 rows follow
the rule. The analysis then merges families with fewer than 3 models into `other` (`merge_small_families`).

## bbq_vendor_sensitivity.csv

The BBQ vendor check (C3, partial eta-squared of the second-factor score given the first, with a
permutation p-value) for each of the five draws, three ways: families merged as in the results
(`merged_other`: families under 3 models become `other`, 5 families, 57 models), not merged
(`unmerged`: 9 families, 57 models), and the 8 models in `other` left out (`other_excluded`: 4 families,
49 models). Rebuild with `Rscript vignettes/ai_benchmark_imv_bbq_compute.R vendor`; it reads the scores saved
in `bbq_alignment_results.rds`, uses the same seeds and permutations, and stops unless the `merged_other` rows
equal the saved results.

### How to read the vendor check

The association between the second factor and model family depends on how the families are grouped. It holds
when the small families are merged into `other` or when `other` is dropped, and it does not hold when they are
split into single-model families (3 of 5 draws). Do not describe it as robust, and do not report one grouping
alone: report the three together, as in the table below. The pre-specified rule (significant in at least 4 of 5
draws) gives "associated" for the merged grouping only; the saved results file carries that one verdict.
Partial eta-squared rises mechanically with the number of groups, so compare the p-values, not the eta-squared
values, across groupings. At N = 57 with shared-base fine-tunes this stays descriptive.

The table is built from `bbq_vendor_sensitivity.csv` by `summarise_vendor_sensitivity()` and written here by
`Rscript vignettes/ai_benchmark_imv_bbq_compute.R vendor-table` (it needs only that CSV). Do not edit it by
hand; `ai_benchmark_imv_checks.R` fails if it drifts from the CSV.

<!-- vendor-table:start -->
| Grouping | Models | Families | Partial eta-squared | p | Draws with p < 0.05 |
|---|---|---|---|---|---|
| Merged as reported (families under 3 models become other) | 57 | 5 | 0.195 to 0.293 | 0.0016 to 0.0233 | 5 of 5 |
| Not merged (every family on its own) | 57 | 9 | 0.259 to 0.371 | 0.0058 to 0.0696 | 3 of 5 |
| Other dropped (its models left out) | 49 | 4 | 0.307 to 0.409 | 0.0002 to 0.0011 | 5 of 5 |
<!-- vendor-table:end -->
