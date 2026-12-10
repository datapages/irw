# ai_benchmark_imv_checks.R
#
# Offline verification harness for the exploratory Study 1 checks
# (ben-domingue/irw#1715; datapages/irw#186).
#
# Usage (from project root):
#   Rscript vignettes/ai_benchmark_imv_checks.R                   # hygiene + unit
#   Rscript vignettes/ai_benchmark_imv_checks.R hygiene unit      # named sections
#   SLOW=1 Rscript vignettes/ai_benchmark_imv_checks.R            # adds mirt sims
#   Rscript vignettes/ai_benchmark_imv_checks.R power             # N=57 power check
#
# Pure-R unit and hygiene checks run with base R alone (no Redivis, no network).
# Checks that fit IRT models or read local Redivis caches print SKIP when mirt,
# irw, dplyr, or the cache files are not present yet.

args <- commandArgs(trailingOnly = TRUE)
slow_flag <- identical(Sys.getenv("SLOW", "0"), "1")
default_sections <- c("hygiene", "unit", if (slow_flag) "sim")
requested <- if (length(args) > 0L) args else default_sections
run <- function(section) section %in% requested

n_pass <- 0L
n_fail <- 0L
n_skip <- 0L

check <- function(name, ok, detail = "") {
  suffix <- if (nzchar(detail)) paste0(": ", detail) else ""
  if (length(ok) == 1L && is.na(ok)) {
    n_skip <<- n_skip + 1L
    cat(sprintf("SKIP  %s%s\n", name, suffix))
  } else if (isTRUE(ok)) {
    n_pass <<- n_pass + 1L
    cat(sprintf("PASS  %s%s\n", name, suffix))
  } else {
    n_fail <<- n_fail + 1L
    cat(sprintf("FAIL  %s%s\n", name, suffix))
  }
  invisible(ok)
}

expect_error_matching <- function(expr, pattern) {
  err <- tryCatch(
    { force(expr); NULL },
    error = function(e) conditionMessage(e)
  )
  !is.null(err) && grepl(pattern, err, ignore.case = TRUE)
}

has_pkgs <- function(pkgs) {
  all(vapply(pkgs, requireNamespace, logical(1), quietly = TRUE))
}

# Synthetic dichotomous response matrix generator (long id/item/resp format).
sim_matrix <- function(N, J, a = rep(1, J), b = NULL, g = 0, a2 = rep(0, J), seed = 1L) {
  set.seed(as.integer(seed))
  if (is.null(b)) b <- stats::rnorm(J)
  th1 <- stats::rnorm(N)
  th2 <- stats::rnorm(N)
  eta <- outer(th1, a) + outer(th2, a2) - matrix(b, nrow = N, ncol = J, byrow = TRUE)
  P <- g + (1 - g) * stats::plogis(eta)
  Y <- matrix(stats::rbinom(N * J, 1L, P), nrow = N, ncol = J)
  data.frame(
    id   = rep(sprintf("p_%04d", seq_len(N)), times = J),
    item = rep(sprintf("i_%04d", seq_len(J)), each = N),
    resp = as.integer(Y),
    stringsAsFactors = FALSE
  )
}

# ==============================================================================
# Section: hygiene
# ==============================================================================

if (run("hygiene")) {
  cat("\n== hygiene ==\n")

  tracked_fits <- system2("git", c("ls-files", "vignettes/ai_benchmark_imv_data/fits"),
                          stdout = TRUE, stderr = FALSE)
  check("no tracked per-matrix fits", length(tracked_fits) == 0L,
        sprintf("%d tracked file(s) under vignettes/ai_benchmark_imv_data/fits", length(tracked_fits)))

  tracked_vig <- system2("git", c("ls-files", "vignettes"), stdout = TRUE, stderr = FALSE)
  tracked_vig <- tracked_vig[file.exists(tracked_vig)]
  sizes <- file.size(tracked_vig)
  over_5mb <- tracked_vig[!is.na(sizes) & sizes > 5e6]
  check("no tracked vignette file over 5 MB", length(over_5mb) == 0L,
        if (length(over_5mb) == 0L) sprintf("checked %d files, max %.2f MB", length(tracked_vig), max(sizes) / 1e6)
        else paste("over 5 MB:", paste(over_5mb, collapse = ", ")))

  res_path <- "vignettes/ai_benchmark_imv_data/ai_benchmark_imv_results.rds"
  if (file.exists(res_path)) {
    x <- readRDS(res_path)
    req_fields <- c("results", "folds", "prep_counts", "date_run")
    ok_res <- is.list(x) && all(req_fields %in% names(x)) &&
      nrow(x$results) == 62L && nrow(x$folds) == 310L &&
      nrow(x$prep_counts) == 10L && inherits(x$date_run, "Date")
    check("Study 1 results cache contract", ok_res,
          sprintf("%d matrices, %d folds, %d benchmarks, date_run=%s",
                  nrow(x$results), nrow(x$folds), nrow(x$prep_counts), format(x$date_run)))
  } else {
    check("Study 1 results cache contract", FALSE, "file not found")
  }

  comp_txt <- readLines("vignettes/ai_benchmark_imv_compute.R", warn = FALSE)
  sources_helpers <- any(grepl('source\\("vignettes/ai_benchmark_imv_helpers\\.R"\\)', comp_txt))
  no_dup_fit <- !any(grepl("^fit_models\\s*<-", comp_txt)) && !any(grepl("^cv_imv\\s*<-", comp_txt))
  check("compute script sources extracted helpers", sources_helpers && no_dup_fit)

  em_dash_bytes <- charToRaw("\xe2\x80\x94")
  new_scripts <- c(
    "vignettes/ai_benchmark_imv_helpers.R",
    "vignettes/ai_benchmark_imv_floor_helpers.R",
    "vignettes/ai_benchmark_imv_gpqa3pl_compute.R",
    "vignettes/ai_benchmark_imv_bbq_helpers.R",
    "vignettes/ai_benchmark_imv_bbq_compute.R",
    "vignettes/ai_benchmark_imv_checks.R"
  )
  present_scripts <- new_scripts[file.exists(new_scripts)]
  has_em <- vapply(present_scripts, function(p) {
    raw_b <- readBin(p, "raw", file.info(p)$size)
    if (length(raw_b) < 3L) return(FALSE)
    any(raw_b[seq_len(length(raw_b) - 2L)] == em_dash_bytes[1] &
          raw_b[seq_len(length(raw_b) - 2L) + 1L] == em_dash_bytes[2] &
          raw_b[seq_len(length(raw_b) - 2L) + 2L] == em_dash_bytes[3])
  }, logical(1))
  check("no em dashes in new scripts", !any(has_em),
        if (any(has_em)) paste(present_scripts[has_em], collapse = ", ")
        else sprintf("checked %d scripts", length(present_scripts)))
}

# ==============================================================================
# Section: unit
# ==============================================================================

if (run("unit")) {
  cat("\n== unit ==\n")

  source("vignettes/ai_benchmark_imv_helpers.R")
  source("vignettes/ai_benchmark_imv_floor_helpers.R")
  source("vignettes/ai_benchmark_imv_gpqa3pl_compute.R")
  source("vignettes/ai_benchmark_imv_bbq_helpers.R")
  if (file.exists("vignettes/ai_benchmark_imv_bbq_compute.R")) {
    source("vignettes/ai_benchmark_imv_bbq_compute.R")
  }

  # Core helpers
  s1 <- seed_for("ai__gpqa__full")
  s2 <- seed_for("ai__gpqa__1")
  check("seed_for deterministic and distinct",
        is.integer(s1) && identical(s1, seed_for("ai__gpqa__full")) && s1 != s2,
        sprintf("gpqa__full=%d, gpqa__1=%d", s1, s2))

  ak <- alias_key(c("GPT-4o:0", "gpt-4o-2024-07-18", "gpt-4o-preview-01-2025", "gpt-4o"))
  check("alias_key collapses case, provider suffix, date, preview",
        all(ak == "gpt-4o"), paste(unique(ak), collapse = ", "))

  check("classify_repro bands",
        identical(classify_repro(5e-7, TRUE), "clean") &&
          identical(classify_repro(1e-6, TRUE), "investigate") &&
          identical(classify_repro(5e-4, TRUE), "investigate") &&
          identical(classify_repro(1e-3, TRUE), "fail") &&
          identical(classify_repro(2e-3, TRUE), "fail") &&
          identical(classify_repro(5e-7, FALSE), "fail") &&
          identical(classify_repro(NA_real_, TRUE), "fail"))

  # GPQA floor decision rule
  all_t <- rep(TRUE, 5L)
  conv_ok <- list(rasch = all_t, `1plg` = all_t, `2pl` = all_t)
  g12_base <- c(0.025, 0.027, 0.026)

  check("classify_gain: guessing branch",
        identical(classify_gain(g12_base, c(0.020, 0.022, 0.021), c(0.005, 0.006, 0.004), conv_ok),
                  "guessing"))
  check("classify_gain: not guessing branch",
        identical(classify_gain(g12_base, c(0.002, 0.003, 0.001), c(0.024, 0.026, 0.025), conv_ok),
                  "not guessing"))
  check("classify_gain: mixed branch",
        identical(classify_gain(g12_base, c(0.009, 0.010, 0.011), c(0.014, 0.015, 0.016), conv_ok),
                  "mixed"))
  check("classify_gain: no gain branch",
        identical(classify_gain(c(-0.001, 0, 0.001), c(0.02, 0.02, 0.02), c(0.001, 0.001, 0.001), conv_ok),
                  "no gain"))

  inc_ok <- TRUE
  for (arm in c("rasch", "1plg", "2pl")) {
    c_fail <- conv_ok; c_fail[[arm]] <- c(TRUE, FALSE, FALSE)
    c_edge <- conv_ok; c_edge[[arm]] <- c(TRUE, TRUE, TRUE, TRUE, FALSE)
    inc_ok <- inc_ok &&
      identical(classify_gain(g12_base, c(0.020, 0.022, 0.021), c(0.005, 0.006, 0.004), c_fail), "inconclusive") &&
      identical(classify_gain(g12_base, c(0.020, 0.022, 0.021), c(0.005, 0.006, 0.004), c_edge), "guessing")
  }
  check("classify_gain: >20% non-convergence -> inconclusive, 20% exact passes", inc_ok)
  check("classify_gain: 3pl convergence does not enter rule signature",
        !any(grepl("3pl", names(formals(classify_gain)))))

  # GPQA unit plan and aggregation
  u <- gpqa_units()
  check("gpqa_units: 9 units with rep1 unseeded and rep2/3 distinct",
        nrow(u) == 9L &&
          all(is.na(u$fold_seed_key[u$rep_no == 1L])) &&
          all(!is.na(u$fold_seed_key[u$rep_no > 1L])) &&
          length(unique(u$fold_seed_key[u$rep_no > 1L])) == 6L &&
          GPQA_OPTIONS == 4L)

  syn_folds <- do.call(rbind, lapply(seq_len(nrow(u)), function(i) {
    data.frame(
      unit_id = u$unit_id[i], key = u$key[i], matrix = u$matrix[i], rep_no = u$rep_no[i],
      N = 113L, J = if (is.na(u$j[i])) 439L else u$j[i], n_obs = 33900L,
      fold = 1:5, n_test = 6780L, n_item_dropped = 0L,
      g12 = rep(0.026, 5L), gg = rep(0.020, 5L), r23 = rep(0.001, 5L),
      rg2 = rep(0.006, 5L), g3 = rep(0.027, 5L),
      r23_wide = rep(0.001, 5L), g3_wide = rep(0.027, 5L),
      conv_rasch = rep(TRUE, 5L), conv_1plg = rep(TRUE, 5L), conv_2pl = rep(TRUE, 5L),
      conv_3pl = rep(FALSE, 5L), conv_3pl_wide = rep(FALSE, 5L),
      secs = rep(1.0, 5L), stringsAsFactors = FALSE
    )
  }))
  agg <- summarise_units(syn_folds)
  check("summarise_units: 9 units, 4 scopes, 3pl non-conv ignored by verdict",
        nrow(agg$units) == 9L && nrow(agg$summary) == 4L &&
          identical(agg$verdict, "guessing") &&
          agg$summary$conv_3pl[agg$summary$scope == "overall"] == 0)

  # BBQ validators
  lab_ok <- data.frame(
    item = c("b1", "b2", "b3"),
    context_condition = c("ambig", "disambig", "ambig"),
    question_polarity = c("neg", "nonneg", "neg"),
    stringsAsFactors = FALSE
  )
  check("check_labels: accepts clean fixture",
        isTRUE(check_labels(lab_ok, c("b1", "b2", "b3"))))
  check("check_labels: rejects missing, duplicate, OOV, NA",
        expect_error_matching(check_labels(lab_ok, c("b1", "b2", "b3", "b4")), "missing") &&
          expect_error_matching(check_labels(rbind(lab_ok, lab_ok[1, ]), c("b1", "b2", "b3")), "duplicated") &&
          expect_error_matching(check_labels(transform(lab_ok, context_condition = c("ambig", "other", "ambig")), c("b1", "b2", "b3")), "vocabulary") &&
          expect_error_matching(check_labels(transform(lab_ok, context_condition = c("ambig", NA, "ambig")), c("b1", "b2", "b3")), "NA"))

  fmap_ok <- data.frame(
    id = c("gpt-4o", "gpt-4o:0", "claude-3-5", "llama-3"),
    family = c("OpenAI", "OpenAI", "Anthropic", "Meta"),
    stringsAsFactors = FALSE
  )
  check("check_family_map: accepts clean fixture",
        isTRUE(check_family_map(fmap_ok, fmap_ok$id)))
  fmap_conflict <- transform(fmap_ok, family = c("OpenAI", "Other", "Anthropic", "Meta"))
  check("check_family_map: rejects missing, dup, empty, alias conflict",
        expect_error_matching(check_family_map(fmap_ok, c(fmap_ok$id, "qwen-2")), "missing") &&
          expect_error_matching(check_family_map(rbind(fmap_ok, fmap_ok[1, ]), fmap_ok$id), "duplicated") &&
          expect_error_matching(check_family_map(transform(fmap_ok, family = c("OpenAI", "OpenAI", "", "Meta")), fmap_ok$id), "empty") &&
          expect_error_matching(check_family_map(fmap_conflict, fmap_conflict$id), "alias"))

  check("merge_small_families: merges groups < 3 into other",
        identical(merge_small_families(c("a", "a", "a", "b", "b", "c")),
                  c("a", "a", "a", "other", "other", "other")))

  # BBQ alignment statistics and decision rules
  check("auc_oriented: exact, sign-invariant, ties",
        abs(auc_oriented(1:4, c(FALSE, FALSE, TRUE, TRUE)) - 1) < 1e-12 &&
          abs(auc_oriented(4:1, c(FALSE, FALSE, TRUE, TRUE)) - 1) < 1e-12 &&
          abs(auc_oriented(rep(1, 4), c(FALSE, FALSE, TRUE, TRUE)) - 0.5) < 1e-12)

  set.seed(1L)
  x_sig <- c(stats::rnorm(30L, 1), stats::rnorm(30L, 0))
  y_sig <- rep(c(TRUE, FALSE), each = 30L)
  p_sig <- perm_pvalue(auc_oriented, x_sig, y_sig, B = 999L, seed = 7L)
  cs_sig <- content_stats(x_sig, y_sig, B = 999L, seed = 7L)
  check("perm_pvalue and content_stats: detects planted shift, Holm >= raw",
        p_sig < 0.01 && nrow(cs_sig) == 2L && all(cs_sig$p_holm >= cs_sig$p - 1e-12),
        sprintf("S1=%.3f p=%.4f p_holm=%.4f", cs_sig$value[1], cs_sig$p[1], cs_sig$p_holm[1]))

  set.seed(2L)
  t1 <- stats::rnorm(57L)
  fam5 <- rep(c("OpenAI", "Anthropic", "Google", "Meta", "Qwen"), length.out = 57L)
  t2_lin <- 2.5 * t1 - 0.7
  check("partial_eta2: exact zero when theta2 is linear in theta1",
        partial_eta2(t2_lin, t1, fam5) == 0)

  shift_map <- c(OpenAI = 2, Anthropic = 1, Google = 0, Meta = -1, Qwen = -2)
  t2_fam <- 0.5 * t1 + unname(shift_map[fam5]) + stats::rnorm(57L, sd = 0.5)
  vt <- vendor_test(t1, t2_fam, fam5, B = 999L, seed = 11L)
  check("vendor_test: detects planted family shift on F2 residual",
        nrow(vt) == 2L && vt$p[vt$stat == "partial_eta2_f2"] < 0.01,
        sprintf("partial_eta2=%.3f p=%.4f", vt$value[1], vt$p[1]))

  check("classify_content: all four branches",
        identical(classify_content(c(TRUE, TRUE, TRUE, TRUE, FALSE), rep(TRUE, 5L), 0.6, TRUE), "follows content") &&
          identical(classify_content(rep(FALSE, 5L), c(TRUE, FALSE, FALSE, FALSE, FALSE), 0.1, FALSE), "does not follow content") &&
          identical(classify_content(c(TRUE, TRUE, FALSE, FALSE, FALSE), c(TRUE, TRUE, TRUE, FALSE, FALSE), 0.4, TRUE), "not settled") &&
          identical(classify_content(rep(TRUE, 5L), rep(TRUE, 5L), NA_real_, TRUE), "not settled"))

  check("classify_vendor: 4/5 threshold and wording",
        identical(classify_vendor(c(0.01, 0.02, 0.03, 0.04, 0.20)), "associated") &&
          identical(classify_vendor(c(0.01, 0.02, 0.03, 0.20, 0.30)), "no detectable association"))

  syn <- do.call(rbind, lapply(1:5, function(d) data.frame(
    draw = d, variant = names(VENDOR_VARIANTS), n_models = c(57L, 57L, 49L), n_families = c(5L, 9L, 4L),
    f2_partial_eta2 = c(0.2, 0.3, 0.4) + d / 100, f2_p = c(0.01, if (d <= 3L) 0.04 else 0.08, 0.001))))
  sm_syn <- summarise_vendor_sensitivity(syn)
  check("summarise_vendor_sensitivity: ranges and draw counts on a synthetic table",
        identical(sm_syn$n_sig, c(5L, 3L, 5L)) && identical(sm_syn$n_models, c(57L, 57L, 49L)) &&
          isTRUE(all.equal(sm_syn$eta2_min, c(0.21, 0.31, 0.41))) && isTRUE(all.equal(sm_syn$p_max, c(0.01, 0.08, 0.001))))
  check("vendor_grouping_verdict: depends, every, none",
        identical(vendor_grouping_verdict(sm_syn), "depends on how the families are grouped") &&
          identical(vendor_grouping_verdict(transform(sm_syn, n_sig = 5L)), "associated under every grouping") &&
          identical(vendor_grouping_verdict(transform(sm_syn, n_sig = 1L)), "no detectable association under any grouping"))
  check("summarise_vendor_sensitivity: rejects a table whose counts change between draws",
        expect_error_matching(summarise_vendor_sensitivity(transform(syn, n_models = ifelse(draw == 2L, 56L, n_models))),
                              "differ between draws"))
  tmp_md <- tempfile(fileext = ".md")
  writeLines(c("a", "<!-- vendor-table:start -->", "old", "<!-- vendor-table:end -->", "b"), tmp_md)
  replace_marked_block(tmp_md, c("x", "y"))
  check("replace_marked_block: swaps only the marked block",
        identical(readLines(tmp_md), c("a", "<!-- vendor-table:start -->", "x", "y", "<!-- vendor-table:end -->", "b")) &&
          identical(read_marked_block(tmp_md), c("x", "y")))
  unlink(tmp_md)

  sens_path <- "vignettes/ai_benchmark_imv_data/bbq_vendor_sensitivity.csv"
  readme_path <- "vignettes/ai_benchmark_imv_data/README.md"
  if (file.exists(sens_path) && file.exists(readme_path)) {
    sm_real <- summarise_vendor_sensitivity(utils::read.csv(sens_path, stringsAsFactors = FALSE))
    check("README vendor table equals the table built from bbq_vendor_sensitivity.csv",
          identical(read_marked_block(readme_path), vendor_summary_md(sm_real)))
    check("vendor sensitivity CSV: significant 5/5, 3/5, 5/5 and grouping-dependent",
          identical(sm_real$n_sig, c(5L, 3L, 5L)) &&
            identical(vendor_grouping_verdict(sm_real), "depends on how the families are grouped"),
          paste(sprintf("%s=%d/%d", sm_real$variant, sm_real$n_sig, sm_real$n_draws), collapse = ", "))
    readme_txt <- paste(readLines(readme_path, warn = FALSE), collapse = " ")
    check("README states the vendor result depends on how families are grouped",
          grepl("depends on how the families are grouped", readme_txt, fixed = TRUE))
  } else {
    check("README vendor table equals the table built from bbq_vendor_sensitivity.csv", FALSE, "file not found")
  }

  plabs <- placebo_labels(c(TRUE, TRUE, FALSE, FALSE, FALSE), B = 5L, seed = 1L)
  check("placebo_labels: preserves count and shuffles",
        length(plabs) == 5L &&
          all(vapply(plabs, sum, integer(1)) == 2L) &&
          !all(vapply(plabs, identical, logical(1), c(TRUE, TRUE, FALSE, FALSE, FALSE))))

  check("compact_ranges: compresses contiguous indices",
        identical(compact_ranges(c(1, 2, 3, 5, 7, 8, 10)), "1-3,5,7-8,10"))

  # BBQ draw plan and aggregation (synthetic 5 draws + 10 placebos)
  bd <- bbq_draws()
  check("bbq_draws: 5 draws starting with ai__bbq-helm__1",
        nrow(bd) == 5L && identical(bd$key[1], "ai__bbq-helm__1") && all(bd$j == 300L))

  syn_draws <- lapply(1:5, function(d) {
    list(
      row = data.frame(
        draw = d, key = paste0("ai__bbq-helm__", d), N = 57L, J = 300L,
        share_ambig = 0.5, full_2f_conv = TRUE,
        S1 = 0.85, S1_p = 0.001, S1_p_holm = 0.002,
        S2 = 0.60, S2_p = 0.10, S2_p_holm = 0.10,
        vendor_f2_eta2 = 0.12, vendor_f2_p = 0.25,
        vendor_f1_eta2 = 0.30, vendor_f1_p = 0.01,
        c2_2pl_2f_med = 0.058, c2_2pl_2fc_med = 0.040,
        ratio = 0.040 / 0.058, c2_all_conv = TRUE, stringsAsFactors = FALSE
      ),
      folds = data.frame(
        draw = rep(d, 5L), key = rep(paste0("ai__bbq-helm__", d), 5L),
        fold = 1:5, imv_2pl_2f = rep(0.058, 5L), imv_2pl_2fc = rep(0.040, 5L),
        conv_2pl = rep(TRUE, 5L), conv_2f = rep(TRUE, 5L), conv_2fc = rep(TRUE, 5L),
        stringsAsFactors = FALSE
      ),
      slopes = NULL, scores = NULL, repro = NULL
    )
  })
  syn_pl <- data.frame(b = 1:10, imv_2pl_2f = rep(0.058, 10L),
                       imv_2pl_2fc = seq(0.001, 0.010, length.out = 10L),
                       all_conv = rep(TRUE, 10L), secs = rep(1, 10L))
  agg_b <- combine_bbq(syn_draws, syn_pl)
  check("combine_bbq: 5 draws, ratio_overall, verdicts match rules",
        nrow(agg_b$draws) == 5L && abs(agg_b$ratio_overall - 0.040 / 0.058) < 1e-12 &&
          isTRUE(agg_b$beats_placebo) &&
          identical(agg_b$verdict_content, "follows content") &&
          identical(agg_b$verdict_vendor, "no detectable association"))

  # Fast null calibration for C1 S1 (200 null reps, B = 199, pure base R)
  set.seed(20261205L)
  n_null <- 200L
  p_null <- vapply(seq_len(n_null), function(r) {
    a2_r <- stats::rnorm(60L)
    y_r  <- rep(c(TRUE, FALSE), each = 30L)
    perm_pvalue(auc_oriented, a2_r, y_r, B = 199L)
  }, numeric(1))
  rej_rate <- mean(p_null < 0.05)
  check("C1 S1 null calibration (200 reps, alpha=0.05 in [0.02, 0.09])",
        rej_rate >= 0.02 && rej_rate <= 0.09,
        sprintf("rejection rate = %.3f (%d/%d)", rej_rate, sum(p_null < 0.05), n_null))

  # dplyr-dependent draw check
  if (has_pkgs("dplyr")) {
    sm <- sim_matrix(60L, 80L, seed = 2L)
    d1 <- draw_matrix(sm, "test__a", j = 30L)
    d2 <- draw_matrix(sm, "test__a", j = 30L)
    d3 <- draw_matrix(sm, "test__b", j = 30L)
    dfull <- draw_matrix(sm, "test__a", j = NULL)
    check("draw_matrix deterministic under L'Ecuyer-CMRG",
          identical(sort(unique(d1$item)), sort(unique(d2$item))) &&
            !identical(sort(unique(d1$item)), sort(unique(d3$item))) &&
            length(unique(d1$item)) == 30L &&
            length(unique(dfull$item)) >= 30L &&
            identical(RNGkind()[1], "L'Ecuyer-CMRG"))
  } else {
    check("draw_matrix deterministic under L'Ecuyer-CMRG", NA, "dplyr not installed yet")
  }

  # Real-cache count check (skipped until Redivis cache exists)
  gpqa_p <- gpqa_cache_path()
  bbq_p  <- bbq_cache_path()
  if (has_pkgs("dplyr") && file.exists(gpqa_p) && file.exists(bbq_p)) {
    dg <- draw_matrix(readRDS(gpqa_p), "ai__gpqa__1", j = 300L)
    db <- draw_matrix(readRDS(bbq_p),  "ai__bbq-helm__1", j = 300L)
    check("draw_matrix matches Study 1 N/J/n_obs on local cache",
          length(unique(dg$id)) == 113L && length(unique(dg$item)) == 300L && nrow(dg) == 33900L &&
            length(unique(db$id)) == 57L && length(unique(db$item)) == 300L && nrow(db) == 17100L)
  } else {
    check("draw_matrix matches Study 1 N/J/n_obs on local cache", NA,
          "local IRW cache or dplyr not present")
  }

  # Small mirt smoke tests for cv_imv_floor and cv_imv_content
  if (has_pkgs(c("mirt", "irw", "dplyr", "tibble", "purrr"))) {
    sm_fl <- sim_matrix(40L, 30L, seed = 3L)
    fl_out <- cv_imv_floor(sm_fl, m = 4L, nfold = 2L, em_cycles = 500L)
    req_fl_cols <- c("fold", "g12", "gg", "r23", "rg2", "g3",
                     "conv_rasch", "conv_1plg", "conv_2pl", "conv_3pl", "conv_3pl_wide")
    check("cv_imv_floor smoke (40x30, 2 folds)",
          nrow(fl_out) == 2L && all(req_fl_cols %in% names(fl_out)) &&
            all(is.finite(fl_out$g12)) && all(is.finite(fl_out$gg)))

    sm_ct <- sim_matrix(40L, 30L, seed = 5L)
    its <- unique(sm_ct$item)
    amb_map <- stats::setNames(seq_along(its) <= 15L, its)
    ct_out <- cv_imv_content(sm_ct, amb_map, nfold = 2L, em_cycles = 500L)
    f2_out <- fit_full_2f(sm_ct, em_cycles = 500L)
    check("cv_imv_content and fit_full_2f smoke (40x30, 2 folds)",
          nrow(ct_out) == 2L &&
            all(c("fold", "imv_2pl_2f", "imv_2pl_2fc", "conv_2f", "conv_2fc") %in% names(ct_out)) &&
            all(is.finite(ct_out$imv_2pl_2f)) && all(is.finite(ct_out$imv_2pl_2fc)) &&
            nrow(f2_out$items) == 30L && nrow(f2_out$scores) == 40L && all(is.finite(f2_out$items$a2)))
  } else {
    check("cv_imv_floor smoke (40x30, 2 folds)", NA, "mirt/irw/dplyr not installed yet")
    check("cv_imv_content smoke (40x30, 2 folds)", NA, "mirt/irw/dplyr not installed yet")
  }

  # Output cache contracts (skipped until computed)
  if (file.exists("vignettes/ai_benchmark_imv_data/gpqa_3pl_results.rds")) {
    gx <- readRDS("vignettes/ai_benchmark_imv_data/gpqa_3pl_results.rds")
    re_v <- classify_gain(gx$units$g12, gx$units$gg, gx$units$rg2,
                          list(rasch = gx$folds$conv_rasch,
                               `1plg` = gx$folds$conv_1plg,
                               `2pl`  = gx$folds$conv_2pl))
    check("gpqa_3pl_results.rds contract",
          all(c("folds", "units", "summary", "verdict", "settings", "date_run") %in% names(gx)) &&
            nrow(gx$units) == 9L && nrow(gx$folds) == 45L &&
            inherits(gx$date_run, "Date") && identical(gx$verdict, re_v),
          sprintf("verdict=%s", gx$verdict))
  } else {
    check("gpqa_3pl_results.rds contract", NA, "not computed yet")
  }

  if (file.exists("vignettes/ai_benchmark_imv_data/bbq_alignment_results.rds")) {
    bx <- readRDS("vignettes/ai_benchmark_imv_data/bbq_alignment_results.rds")
    sig_h <- pmin(bx$draws$S1_p_holm, bx$draws$S2_p_holm) < 0.05
    sig_r <- pmin(bx$draws$S1_p, bx$draws$S2_p) < 0.05
    p_vals <- if (!is.null(bx$placebo)) bx$placebo$imv_2pl_2fc else numeric(0)
    beats <- is.finite(bx$draw1_c2_median) && any(is.finite(p_vals)) &&
      bx$draw1_c2_median > max(p_vals, na.rm = TRUE)
    re_c <- classify_content(sig_h, sig_r, bx$ratio_overall, beats)
    re_v <- classify_vendor(bx$draws$vendor_f2_p)
    check("bbq_alignment_results.rds contract",
          all(c("draws", "ratio_overall", "placebo", "verdict_content", "verdict_vendor", "date_run") %in% names(bx)) &&
            nrow(bx$draws) == 5L && identical(bx$draws$key[1], "ai__bbq-helm__1") &&
            inherits(bx$date_run, "Date") &&
            identical(bx$verdict_content, re_c) && identical(bx$verdict_vendor, re_v),
          sprintf("content=%s, vendor=%s", bx$verdict_content, bx$verdict_vendor))
  } else {
    check("bbq_alignment_results.rds contract", NA, "not computed yet")
  }

  # Regression checks for reviewer-caught edge cases
  check("classify_content all-NA returns not settled",
        identical(classify_content(rep(NA, 5), rep(NA, 5), 0.1, FALSE), "not settled") &&
          identical(classify_content(rep(NA, 5), c(TRUE, NA, NA, NA, NA), 0.1, FALSE), "not settled"))

  check(".resolve_item_ids handles raw and item_-prefixed columns",
        identical(.resolve_item_ids(c("item_0001", "item_0002"), c("item_0001", "item_0002")),
                  c("item_0001", "item_0002")) &&
          identical(.resolve_item_ids(c("item_gpqa_1", "item_gpqa_2"), c("gpqa_1", "gpqa_2")),
                    c("gpqa_1", "gpqa_2")) &&
          identical(.resolve_item_ids(c("gpqa_1", "gpqa_2"), c("gpqa_1", "gpqa_2")),
                    c("gpqa_1", "gpqa_2")))

  # Type-II partial eta-squared matches anova(lm(theta2 ~ theta1), lm(theta2 ~ theta1 + family))
  set.seed(99)
  f_v <- factor(rep(c("qwen", "gemma", "llama"), each = 15L))
  th1_v <- as.numeric(f_v) * 0.8 + stats::rnorm(45L, sd = 0.5)
  th2_v <- 0.4 * th1_v + c(qwen = 1.0, gemma = 0.0, llama = -0.8)[as.character(f_v)] + stats::rnorm(45L, sd = 0.5)
  a_cmp <- stats::anova(stats::lm(th2_v ~ th1_v), stats::lm(th2_v ~ th1_v + f_v))
  pe2_ref <- a_cmp$`Sum of Sq`[2] / a_cmp$RSS[1]
  check("partial_eta2 matches exact Type-II ANOVA identity",
        abs(partial_eta2(th2_v, th1_v, as.character(f_v)) - pe2_ref) < 1e-12)

  # summarise_units guards all-NA 3PL without emitting Inf/-Inf
  na_folds <- data.frame(
    unit_id = rep("full__rep1", 2L), key = rep("ai__gpqa__full", 2L),
    matrix = rep("full", 2L), rep_no = rep(1L, 2L), N = rep(113L, 2L),
    J = rep(439L, 2L), n_obs = rep(49607L, 2L), fold = 1:2,
    g12 = c(0.025, 0.027), gg = c(0.020, 0.022), rg2 = c(0.005, 0.005),
    r23 = c(NA_real_, NA_real_), g3 = c(NA_real_, NA_real_),
    r23_wide = c(NA_real_, NA_real_), g3_wide = c(NA_real_, NA_real_),
    conv_rasch = c(TRUE, TRUE), conv_1plg = c(TRUE, TRUE), conv_2pl = c(TRUE, TRUE),
    conv_3pl = c(FALSE, FALSE), conv_3pl_wide = c(FALSE, FALSE), secs = c(1, 1),
    stringsAsFactors = FALSE
  )
  su_na <- summarise_units(na_folds)
  check("summarise_units all-NA 3PL stays NA (not Inf/-Inf)",
        is.na(su_na$summary$r23_min[1]) && is.na(su_na$summary$r23_max[1]) &&
          identical(su_na$verdict, "guessing"))

  # combine_bbq handles unsorted draw_results and all-NA placebo cleanly
  mk_dr <- function(d, rep_tag) {
    list(
      row = data.frame(draw = d, key = paste0("ai__bbq-helm__", d),
                       S1_p = 0.01, S2_p = 0.01, S1_p_holm = 0.01, S2_p_holm = 0.01,
                       c2_2pl_2fc_med = 0.04, vendor_f2_p = 0.5, stringsAsFactors = FALSE),
      folds = data.frame(draw = d, fold = 1L, imv_2pl_2f = 0.05, imv_2pl_2fc = 0.04),
      slopes = list(d = d), scores = list(d = d), repro = rep_tag
    )
  }
  cb_unsorted <- combine_bbq(list(mk_dr(2L, "wrong"), mk_dr(1L, "draw1_repro")),
                             data.frame(b = 1L, imv_2pl_2fc = NA_real_))
  check("combine_bbq sorts draw_results and guards all-NA placebo",
        identical(cb_unsorted$repro, "draw1_repro") &&
          identical(cb_unsorted$slopes[[1]]$d, 1L) &&
          identical(cb_unsorted$beats_placebo, FALSE))
}

# ==============================================================================
# Section: sim (slow mirt recovery simulations; run with SLOW=1 or `sim`)
# ==============================================================================

if (run("sim")) {
  cat("\n== sim ==\n")
  if (!has_pkgs(c("mirt", "irw", "dplyr", "tibble", "purrr"))) {
    check("slow mirt simulations", NA, "mirt/irw/dplyr not installed yet")
  } else {
    source("vignettes/ai_benchmark_imv_floor_helpers.R")
    source("vignettes/ai_benchmark_imv_bbq_helpers.R")

    # Earlier sections switch the session to L'Ecuyer-CMRG; the set.seed() calls below
    # were tuned on the default generator, so pin it to keep the sims order-independent.
    RNGkind("Mersenne-Twister", "Inversion", "Rejection")

    # 1. Floor-only truth -> "guessing"
    fl_guess <- lapply(1:3, function(s) {
      set.seed(100L + s)
      d <- sim_matrix(N = 400L, J = 100L, a = rep(1, 100L), b = stats::rnorm(100L, 1, 1), g = 0.25, seed = 100L + s)
      cv_imv_floor(d, m = 4L, nfold = 3L, em_cycles = 2000L)
    })
    u_g <- do.call(rbind, lapply(fl_guess, function(f) data.frame(g12 = mean(f$g12), gg = mean(f$gg), rg2 = mean(f$rg2))))
    f_g <- do.call(rbind, fl_guess)
    v_g <- classify_gain(u_g$g12, u_g$gg, u_g$rg2,
                         list(rasch = f_g$conv_rasch, `1plg` = f_g$conv_1plg, `2pl` = f_g$conv_2pl))
    check("sim floor-only data -> guessing", identical(v_g, "guessing"),
          sprintf("verdict=%s (med g12=%.4f, gg=%.4f, rg2=%.4f)",
                  v_g, stats::median(u_g$g12), stats::median(u_g$gg), stats::median(u_g$rg2)))

    # 2. Slope-only truth -> "not guessing"
    fl_slope <- lapply(1:3, function(s) {
      set.seed(200L + s)
      d <- sim_matrix(N = 400L, J = 100L, a = stats::rlnorm(100L, 0, 0.5), b = stats::rnorm(100L, 0, 1), g = 0, seed = 200L + s)
      cv_imv_floor(d, m = 4L, nfold = 3L, em_cycles = 2000L)
    })
    u_s <- do.call(rbind, lapply(fl_slope, function(f) data.frame(g12 = mean(f$g12), gg = mean(f$gg), rg2 = mean(f$rg2))))
    f_s <- do.call(rbind, fl_slope)
    v_s <- classify_gain(u_s$g12, u_s$gg, u_s$rg2,
                         list(rasch = f_s$conv_rasch, `1plg` = f_s$conv_1plg, `2pl` = f_s$conv_2pl))
    check("sim slope-only data -> not guessing", identical(v_s, "not guessing"),
          sprintf("verdict=%s (med g12=%.4f, gg=%.4f, rg2=%.4f)",
                  v_s, stats::median(u_s$g12), stats::median(u_s$gg), stats::median(u_s$rg2)))

    # 3. Planted second factor on ambiguous half -> C2 ratio >= 0.5 and beats 5 placebos
    RNGkind("L'Ecuyer-CMRG")
    set.seed(300L)
    a2_true <- c(rep(0.8, 60L), rep(0, 60L))
    d_ct <- sim_matrix(N = 200L, J = 120L, a = rep(1, 120L), a2 = a2_true, seed = 300L)
    its <- sprintf("i_%04d", 1:120)
    amb_true <- stats::setNames(seq_len(120L) <= 60L, its)
    set.seed(305L)
    fl_ct <- cv_imv_content(d_ct, amb_true, nfold = 3L, em_cycles = 2000L)
    med_2f  <- stats::median(fl_ct$imv_2pl_2f)
    med_2fc <- stats::median(fl_ct$imv_2pl_2fc)
    pl <- placebo_labels(unname(amb_true), B = 5L, seed = 301L)
    set.seed(305L)
    pf_ct <- prepare_c2_folds(d_ct, nfold = 3L, em_cycles = 2000L)
    pl_meds <- vapply(seq_along(pl), function(b) {
      stats::median(cv_imv_2fc_only(pf_ct, stats::setNames(pl[[b]], its), em_cycles = 2000L)$imv_2pl_2fc)
    }, numeric(1))
    check("sim planted 2nd factor: C2 ratio >= 0.5 and beats placebos",
          med_2f > 0 && med_2fc >= 0.5 * med_2f && any(is.finite(pl_meds)) && med_2fc > max(pl_meds, na.rm = TRUE),
          sprintf("2f=%.4f, 2fc=%.4f (ratio=%.2f), max_placebo=%.4f",
                  med_2f, med_2fc, med_2fc / med_2f, max(pl_meds, na.rm = TRUE)))
  }
}

# ==============================================================================
# Section: power (hours-long N=57 power check; runs only when explicitly named)
# ==============================================================================

if (run("power")) {
  cat("\n== power ==\n")
  if (!has_pkgs(c("mirt", "irw", "dplyr", "tibble", "purrr"))) {
    stop("power section requires mirt, irw, dplyr, tibble, purrr (run renv::restore() first)")
  }
  source("vignettes/ai_benchmark_imv_bbq_helpers.R")
  pw <- power_check(n_rep = 30L, N = 57L, J_pool = 1000L, J = 300L, n_draws = 5L, a2 = 0.8)
  print(pw)
  saveRDS(list(summary = pw, date_run = Sys.Date(), session = sessionInfo()),
          "vignettes/ai_benchmark_imv_data/bbq_power_check.rds")
  cat("Saved vignettes/ai_benchmark_imv_data/bbq_power_check.rds\n")
}

cat(sprintf("\nSummary: %d PASS, %d FAIL, %d SKIP\n", n_pass, n_fail, n_skip))
if (n_fail > 0L) quit(save = "no", status = 1L)
