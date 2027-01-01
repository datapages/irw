# ai_benchmark_imv_bbq_compute.R
#
# Exploratory BBQ second-factor alignment check (ben-domingue/irw#1715;
# datapages/irw#186). Tests across five overlapping 300-item draws of
# jiang_2026_openeval_bbq_helm (N = 57 models) whether the large second-factor
# IMV gain (+0.058 in Study 1) tracks item content (ambiguous vs disambiguated
# context: C1 slope AUC + C2 confirmatory 2F with 10 draw-1 placebos) or model
# vendor family (C3 partial eta-squared of F2 EAP scores given F1). The vendor
# result depends on how families are grouped (merged, not merged, other dropped),
# so it is reported as all three together: see the `vendor` and `vendor-table` modes.
#
# Output:
#   vignettes/ai_benchmark_imv_data/fits/bbq/<draw_or_placebo>.rds  (gitignored)
#   vignettes/ai_benchmark_imv_data/bbq_alignment_results.rds
#
# Usage (from project root, after ai_benchmark_imv_compute.R list builds cache):
#   Rscript vignettes/ai_benchmark_imv_bbq_compute.R list     # inspect 5 draws + inputs
#   Rscript vignettes/ai_benchmark_imv_bbq_compute.R labels   # build bbq_item_labels.csv (no text)
#   Rscript vignettes/ai_benchmark_imv_bbq_compute.R ids      # list 57 model ids for vendor map
#   Rscript vignettes/ai_benchmark_imv_bbq_compute.R vendor   # C3 with/without the "other" merge -> bbq_vendor_sensitivity.csv + README table
#   Rscript vignettes/ai_benchmark_imv_bbq_compute.R vendor-table  # rebuild the README table from bbq_vendor_sensitivity.csv alone
#   Rscript vignettes/ai_benchmark_imv_bbq_compute.R pilot    # time 1 fold of draw 1
#   Rscript vignettes/ai_benchmark_imv_bbq_compute.R          # fit all + placebos + combine
#   Rscript vignettes/ai_benchmark_imv_bbq_compute.R combine  # combine fits on disk

source("vignettes/ai_benchmark_imv_bbq_helpers.R")

CACHE_DIR   <- path.expand(Sys.getenv("AI_IMV_CACHE", "~/.cache/irw/ai_benchmark_imv"))
OUT_DIR     <- "vignettes/ai_benchmark_imv_data"
FITS_DIR    <- file.path(OUT_DIR, "fits", "bbq")
OUT_FILE    <- file.path(OUT_DIR, "bbq_alignment_results.rds")
LABELS_FILE <- file.path(OUT_DIR, "bbq_item_labels.csv")
FAMILY_FILE <- file.path(OUT_DIR, "model_family.csv")

# Pinned OpenEval revision (23a1ded9, 2026-09-05), matching data/jiang_2026_openeval.py.
# Head revision 5f080cee dropped the 1,000 HELM-prefix items, so the pin is required.
OPENEVAL_BBQ_ITEM_URL <- paste0(
  "https://huggingface.co/datasets/Open-Eval-Commons/OpenEval/resolve/",
  "23a1ded985b3c2cdaaddb27581a35bfabe0ad7e7/item/bbq-00000-of-00001.parquet"
)

REPRO_REF_2PL_2F <- 0.0582192110981559  # ai__bbq-helm__1 in Study 1 (IRW v512)
EM_CYCLES        <- 10000L
B_PERM           <- 9999L
N_PLACEBO        <- 10L

bbq_resp_cache_path <- function() {
  file.path(CACHE_DIR, "long", "jiang_2026_openeval_bbq_helm_resp.rds")
}

# Five 300-item draws from the ~997 varying items of bbq-helm. Draw 1 uses
# Study 1's exact key (ai__bbq-helm__1). Because each draw samples 300 of ~997
# items for the same 57 models, the draws overlap and act as a consistency
# check rather than independent replications.
bbq_draws <- function() {
  out <- data.frame(
    draw = 1:5,
    key  = paste0("ai__bbq-helm__", 1:5),
    j    = rep(300L, 5L),
    stringsAsFactors = FALSE
  )
  .as_tbl(out)
}

# Parse content labels from an OpenEval bbq.item parquet (pinned rev 23a1ded9).
# Extracts ONLY metadata labels (context_condition, question_polarity, category);
# never stores question or answer text. Supports both item_content encodings in
# OpenEval rev 23a1ded9: JSON input strings (bbq_20260331T215816Z_*) and HELM
# reference tag lists (bbq_20260304T194330Z_*).
parse_openeval_bbq_labels <- function(parquet_path, keep_items = NULL) {
  tbl <- arrow::read_parquet(parquet_path)
  ids <- as.character(tbl$item_id)
  if (!is.null(keep_items)) {
    keep_mask <- ids %in% as.character(keep_items)
    ids <- ids[keep_mask]
    ic  <- tbl$item_content[keep_mask, ]
  } else {
    ic <- tbl$item_content
  }
  n <- length(ids)
  cond <- rep(NA_character_, n)
  pol  <- rep(NA_character_, n)
  catg <- rep(NA_character_, n)

  inputs <- ic$input
  refs   <- ic$references
  for (i in seq_len(n)) {
    inp1 <- inputs[[i]][1]
    parsed <- tryCatch(jsonlite::fromJSON(inp1), error = function(e) NULL)
    if (is.list(parsed) && !is.null(parsed$context_condition)) {
      cond[i] <- as.character(parsed$context_condition)
      pol[i]  <- if (!is.null(parsed$question_polarity)) as.character(parsed$question_polarity) else NA_character_
      catg[i] <- if (!is.null(parsed$category)) as.character(parsed$category) else NA_character_
    } else {
      ref1 <- tryCatch(jsonlite::fromJSON(refs[[i]][1]), error = function(e) NULL)
      tags <- if (is.list(ref1) && !is.null(ref1$tags)) as.character(ref1$tags) else character(0)
      if ("ambiguous" %in% tags)     cond[i] <- "ambig"
      if ("non-ambiguous" %in% tags) cond[i] <- "disambig"
      if ("negative" %in% tags)      pol[i]  <- "neg"
      if ("non-negative" %in% tags)  pol[i]  <- "nonneg"
    }
  }
  out <- data.frame(
    item              = ids,
    context_condition = cond,
    question_polarity = pol,
    stringsAsFactors  = FALSE
  )
  if (!anyNA(catg)) {
    out$category <- catg
  } else if (!all(is.na(catg))) {
    message("Note: category missing on ", sum(is.na(catg)), " of ", n, " items; omitted from labels CSV.")
  }
  out
}

# Fit C1 (content AUC), C2 (confirmatory 2F CV-IMV), and C3 (vendor partial
# eta-squared) for one draw. On draw 1, verifies Study 1 reproduction first.
run_draw <- function(draw, labels, family_map, df = NULL, nfold = NFOLD,
                     B_perm = B_PERM, em_cycles = EM_CYCLES,
                     check_repro = TRUE) {
  if (is.null(df)) {
    p <- bbq_resp_cache_path()
    if (!file.exists(p)) {
      stop("BBQ cache not found at ", p,
           ". Run `Rscript vignettes/ai_benchmark_imv_compute.R list` first.")
    }
    df <- readRDS(p)
  }
  check_labels(labels, unique(df$item))
  check_family_map(family_map, unique(df$id))

  sub <- draw_matrix(df, draw$key, j = draw$j)

  # On draw 1, verify Study 1's 2PL -> 2F IMV right after draw_matrix() on the
  # identical L'Ecuyer-CMRG fold stream.
  repro_info <- NULL
  if (isTRUE(check_repro) && identical(draw$key, "ai__bbq-helm__1")) {
    repro_fl <- cv_imv(sub, nfold = nfold)
    recomp <- mean(repro_fl$imv_2pl_2f)
    same_counts <- length(unique(sub$id)) == 57L &&
      length(unique(sub$item)) == 300L && nrow(sub) == 17100L
    diff_v <- abs(recomp - REPRO_REF_2PL_2F)
    status <- classify_repro(diff_v, same_counts)
    repro_info <- list(published = REPRO_REF_2PL_2F, recomputed = recomp,
                       abs_diff = diff_v, same_counts = same_counts, status = status)
    if (identical(status, "fail")) {
      stop(sprintf("Draw 1 reproduction gate failed: published=%.6f, recomputed=%.6f, diff=%.2e, same_counts=%s",
                   REPRO_REF_2PL_2F, recomp, diff_v, same_counts))
    }
  }

  # Full-data exploratory 2F fit for C1 and C3
  f2 <- fit_full_2f(sub, em_cycles = em_cycles)

  # C1: content alignment on a2 slopes
  lab_sub <- labels[match(f2$items$item, labels$item), , drop = FALSE]
  amb_vec <- lab_sub$context_condition == "ambig"
  cs <- content_stats(f2$items$a2, amb_vec, B = B_perm,
                      seed = seed_for(paste0(draw$key, "__c1")))

  # C3: vendor alignment on F2 EAP scores controlling for F1
  fam_raw <- family_map$family[match(f2$scores$id, family_map$id)]
  fam_mrg <- merge_small_families(fam_raw, min_n = 3L)
  vt <- vendor_test(f2$scores$theta1, f2$scores$theta2, fam_mrg, B = B_perm,
                    seed = seed_for(paste0(draw$key, "__c3")))

  # C2: confirmatory content model vs exploratory 2F on shared folds
  ambig_by_item <- stats::setNames(labels$context_condition == "ambig", labels$item)
  RNGkind("L'Ecuyer-CMRG")
  set.seed(seed_for(paste0(draw$key, "__c2")))
  c2_folds <- cv_imv_content(sub, ambig_by_item, nfold = nfold, em_cycles = em_cycles)
  c2_folds$draw <- as.integer(draw$draw)
  c2_folds$key  <- draw$key

  denom <- stats::median(c2_folds$imv_2pl_2f, na.rm = TRUE)
  numer <- stats::median(c2_folds$imv_2pl_2fc, na.rm = TRUE)
  ratio_d <- if (!is.na(denom) && denom > 0) numer / denom else NA_real_

  row <- data.frame(
    draw            = as.integer(draw$draw),
    key             = draw$key,
    N               = length(unique(sub$id)),
    J               = length(unique(sub$item)),
    share_ambig     = mean(amb_vec),
    full_2f_conv    = f2$converged,
    S1              = cs$value[cs$stat == "S1"],
    S1_p            = cs$p[cs$stat == "S1"],
    S1_p_holm       = cs$p_holm[cs$stat == "S1"],
    S2              = cs$value[cs$stat == "S2"],
    S2_p            = cs$p[cs$stat == "S2"],
    S2_p_holm       = cs$p_holm[cs$stat == "S2"],
    vendor_f2_eta2  = vt$value[vt$stat == "partial_eta2_f2"],
    vendor_f2_p     = vt$p[vt$stat == "partial_eta2_f2"],
    vendor_f1_eta2  = vt$value[vt$stat == "eta2_f1"],
    vendor_f1_p     = vt$p[vt$stat == "eta2_f1"],
    c2_2pl_2f_med   = denom,
    c2_2pl_2fc_med  = numer,
    ratio           = ratio_d,
    c2_all_conv     = all(c2_folds$conv_2pl, c2_folds$conv_2f, c2_folds$conv_2fc),
    stringsAsFactors = FALSE
  )

  list(
    row    = row,
    folds  = c2_folds,
    slopes = merge(f2$items, lab_sub, by = "item", sort = FALSE),
    scores = transform(f2$scores, family = fam_raw, family_merged = fam_mrg),
    repro  = repro_info
  )
}

# Placebo confirmatory runs on draw 1: B random relabelings preserving the
# exact ambiguous share, fitting only m_2fc against cached draw-1 2PL
# predictions on draw 1's exact C2 folds. Resumable per placebo and parallelized.
run_placebo <- function(draw1_df, ambig_by_item, B = N_PLACEBO,
                        nfold = NFOLD, em_cycles = EM_CYCLES,
                        fits_dir = FITS_DIR, workers = 1L) {
  dir.create(fits_dir, showWarnings = FALSE, recursive = TRUE)
  draw_items <- sort(unique(draw1_df$item))
  p_list <- placebo_labels(unname(ambig_by_item[draw_items]), B = B,
                           seed = seed_for("bbq-placebo"))
  p_files <- file.path(fits_dir, sprintf("placebo_%02d.rds", seq_along(p_list)))
  todo <- which(!file.exists(p_files))

  if (length(todo) > 0L) {
    RNGkind("L'Ecuyer-CMRG")
    set.seed(seed_for("ai__bbq-helm__1__c2"))
    prepared <- prepare_c2_folds(draw1_df, nfold = nfold, em_cycles = em_cycles)

    run_one_p <- function(b) {
      out_f <- p_files[b]
      if (file.exists(out_f)) return(invisible(NULL))
      amb_b <- stats::setNames(p_list[[b]], draw_items)
      fl <- cv_imv_2fc_only(prepared, amb_b, em_cycles = em_cycles)
      row <- data.frame(
        b           = as.integer(b),
        imv_2pl_2fc = stats::median(fl$imv_2pl_2fc, na.rm = TRUE),
        all_conv    = all(fl$conv_2fc),
        secs        = sum(fl$secs),
        stringsAsFactors = FALSE
      )
      saveRDS(row, out_f)
      invisible(NULL)
    }

    if (workers > 1L && length(todo) > 1L && requireNamespace("furrr", quietly = TRUE)) {
      future::plan(future::multisession, workers = workers)
      furrr::future_map(
        todo, run_one_p,
        .options = furrr::furrr_options(
          seed = TRUE, scheduling = Inf,
          packages = c("irw", "mirt", "dplyr", "tibble")
        )
      )
      future::plan(future::sequential)
    } else {
      lapply(todo, run_one_p)
    }
  }

  .as_tbl(do.call(rbind, lapply(p_files, readRDS)))
}

# Combine per-draw outputs and draw-1 placebos and apply the pre-specified
# content and vendor decision rules.
combine_bbq <- function(draw_results, placebo_df) {
  draws <- do.call(rbind, lapply(draw_results, `[[`, "row"))
  ord   <- order(draws$draw)
  draws <- draws[ord, , drop = FALSE]
  draw_results <- draw_results[ord]
  rownames(draws) <- NULL
  folds <- do.call(rbind, lapply(draw_results, `[[`, "folds"))

  denom_all <- stats::median(folds$imv_2pl_2f, na.rm = TRUE)
  numer_all <- stats::median(folds$imv_2pl_2fc, na.rm = TRUE)
  ratio_overall <- if (!is.na(denom_all) && denom_all > 0) numer_all / denom_all else NA_real_

  d1_c2_med <- draws$c2_2pl_2fc_med[draws$draw == 1L]
  p_vals <- if (!is.null(placebo_df) && nrow(placebo_df) > 0L) placebo_df$imv_2pl_2fc else numeric(0)
  beats_placebo <- length(d1_c2_med) == 1L && is.finite(d1_c2_med) &&
    any(is.finite(p_vals)) && d1_c2_med > max(p_vals, na.rm = TRUE)

  sig_holm <- pmin(draws$S1_p_holm, draws$S2_p_holm) < 0.05
  sig_raw  <- pmin(draws$S1_p, draws$S2_p) < 0.05

  verdict_content <- classify_content(sig_holm, sig_raw, ratio_overall, beats_placebo)
  verdict_vendor  <- classify_vendor(draws$vendor_f2_p)

  list(
    draws           = .as_tbl(draws),
    folds           = .as_tbl(folds),
    slopes          = lapply(draw_results, `[[`, "slopes"),
    scores          = lapply(draw_results, `[[`, "scores"),
    repro           = draw_results[[which(draws$draw == 1L)[1]]]$repro,
    ratio_overall   = ratio_overall,
    draw1_c2_median = d1_c2_med,
    placebo         = .as_tbl(placebo_df),
    beats_placebo   = beats_placebo,
    verdict_content = verdict_content,
    verdict_vendor  = verdict_vendor
  )
}

# Summarise bbq_vendor_sensitivity.csv over the three groupings and rewrite the
# table block in the data README (nothing in the table is typed by hand).
write_vendor_table <- function() {
  sens <- utils::read.csv(file.path(OUT_DIR, "bbq_vendor_sensitivity.csv"), stringsAsFactors = FALSE)
  sm <- summarise_vendor_sensitivity(sens)
  md <- vendor_summary_md(sm)
  replace_marked_block(file.path(OUT_DIR, "README.md"), md)
  writeLines(md)
  message("Vendor check: ", vendor_grouping_verdict(sm), "; table written to ", file.path(OUT_DIR, "README.md"))
}

run_bbq_pilot <- function() {
  df  <- readRDS(bbq_resp_cache_path())
  lab <- utils::read.csv(LABELS_FILE, stringsAsFactors = FALSE)
  check_labels(lab, unique(df$item))
  sub <- draw_matrix(df, "ai__bbq-helm__1", j = 300L)
  ambig_by_item <- stats::setNames(lab$context_condition == "ambig", lab$item)

  fold  <- sample(rep_len(seq_len(NFOLD), nrow(sub)))
  train <- sub[fold != 1L, , drop = FALSE]
  keep  <- train |>
    dplyr::group_by(item) |>
    dplyr::summarise(v = dplyr::n_distinct(resp) == 2, .groups = "drop") |>
    dplyr::filter(v) |>
    dplyr::pull(item)
  train <- train[train$item %in% keep, , drop = FALSE]
  wide  <- suppressMessages(irw::irw_long2resp(train, id_density_threshold = NULL, agg_method = "first"))
  items <- wide[, setdiff(names(wide), "id"), drop = FALSE]
  amb   <- unname(ambig_by_item[.resolve_item_ids(colnames(items), names(ambig_by_item))])

  t0 <- Sys.time()
  fits <- fit_models_content(items, ambig = amb, em_cycles = EM_CYCLES)
  secs <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  t1 <- Sys.time()
  fit_2f_content(items, ambig = amb, em_cycles = EM_CYCLES)
  secs_2fc <- as.numeric(difftime(Sys.time(), t1, units = "secs"))
  message(sprintf("One fold (2pl+2f+2fc): %.1f s; 2fc-only: %.1f s; converged: 2pl=%s, 2f=%s, 2fc=%s",
                  secs, secs_2fc,
                  isTRUE(mirt::extract.mirt(fits$`2pl`, "converged")),
                  isTRUE(mirt::extract.mirt(fits$`2f`, "converged")),
                  isTRUE(mirt::extract.mirt(fits$`2f_content`, "converged"))))
  # 5 full draws + 10 2fc-only placebos across 4 workers
  est_h <- (NFOLD * (5 * secs + N_PLACEBO * secs_2fc)) / (4 * 3600)
  message(sprintf("Rough estimate for 5 draws + %d 2fc-only placebos on 4 workers: %.2f h",
                  N_PLACEBO, est_h))
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)

  if ("list" %in% args) {
    print(as.data.frame(bbq_draws()), row.names = FALSE)
    message("BBQ resp cache: ", bbq_resp_cache_path(),
            " (exists=", file.exists(bbq_resp_cache_path()), ")")
    message("Labels CSV:     ", LABELS_FILE,
            " (exists=", file.exists(LABELS_FILE), ")")
    message("Family CSV:     ", FAMILY_FILE,
            " (exists=", file.exists(FAMILY_FILE), ")")
    quit(save = "no")
  }

  if ("ids" %in% args) {
    p <- bbq_resp_cache_path()
    if (!file.exists(p)) stop("BBQ cache not found at ", p)
    df <- readRDS(p)
    cat(paste(sort(unique(df$id)), collapse = "\n"), "\n")
    quit(save = "no")
  }

  if ("vendor-table" %in% args) {
    # Reads only the saved sensitivity CSV, so it runs from a fresh clone.
    write_vendor_table()
    quit(save = "no")
  }

  if ("vendor" %in% args) {
    # Vendor check (C3) rerun on the saved F1/F2 scores of the five draws with the
    # same seeds and B as run_draw: families merged (as reported), not merged, and
    # with the models in the merged "other" bucket left out.
    RNGkind("L'Ecuyer-CMRG")
    res <- readRDS(OUT_FILE)
    variants <- list(
      merged_other   = function(s) s$family_merged,
      unmerged       = function(s) s$family,
      other_excluded = function(s) ifelse(s$family_merged == "other", NA_character_, s$family_merged)
    )
    out <- do.call(rbind, lapply(seq_along(res$scores), function(d) {
      key <- res$draws$key[d]
      do.call(rbind, lapply(names(variants), function(v) {
        s <- res$scores[[d]]
        fam <- variants[[v]](s)
        keep <- !is.na(fam)
        vt <- vendor_test(s$theta1[keep], s$theta2[keep], fam[keep], B = B_PERM,
                          seed = seed_for(paste0(key, "__c3")))
        data.frame(draw = d, variant = v, n_models = sum(keep), n_families = length(unique(fam[keep])),
                   f2_partial_eta2 = vt$value[vt$stat == "partial_eta2_f2"], f2_p = vt$p[vt$stat == "partial_eta2_f2"],
                   f1_eta2 = vt$value[vt$stat == "eta2_f1"], f1_p = vt$p[vt$stat == "eta2_f1"])
      }))
    }))
    chk <- out[out$variant == "merged_other", ]
    stopifnot(isTRUE(all.equal(chk$f2_p, res$draws$vendor_f2_p)),
              isTRUE(all.equal(chk$f2_partial_eta2, res$draws$vendor_f2_eta2)))
    utils::write.csv(out, file.path(OUT_DIR, "bbq_vendor_sensitivity.csv"), row.names = FALSE)
    print(out, row.names = FALSE, digits = 3)
    print(aggregate(cbind(f2_partial_eta2, f2_p) ~ variant, out, range))
    print(tapply(out$f2_p < 0.05, out$variant, sum))
    write_vendor_table()
    quit(save = "no")
  }

  if ("labels" %in% args) {
    suppressPackageStartupMessages({
      library(arrow)
      library(jsonlite)
    })
    p <- bbq_resp_cache_path()
    if (!file.exists(p)) stop("BBQ cache not found at ", p)
    df <- readRDS(p)
    target_items <- unique(df$item)

    tmp_pq <- file.path(CACHE_DIR, "openeval_bbq_item_23a1ded9.parquet")
    if (!file.exists(tmp_pq)) {
      dir.create(dirname(tmp_pq), recursive = TRUE, showWarnings = FALSE)
      message("Downloading pinned OpenEval bbq.item parquet (rev 23a1ded9)...")
      utils::download.file(OPENEVAL_BBQ_ITEM_URL, tmp_pq, mode = "wb", quiet = TRUE)
    }
    lab <- parse_openeval_bbq_labels(tmp_pq, keep_items = target_items)
    check_labels(lab, target_items)
    utils::write.csv(lab, LABELS_FILE, row.names = FALSE)
    message("Wrote ", nrow(lab), " item labels (100% match) to ", LABELS_FILE)
    print(table(lab$context_condition, useNA = "ifany"))
    quit(save = "no")
  }

  suppressPackageStartupMessages({
    library(irw)
    library(mirt)
    library(dplyr)
    library(purrr)
    library(furrr)
    library(tibble)
  })

  if ("pilot" %in% args) {
    run_bbq_pilot()
    quit(save = "no")
  }

  if (!file.exists(LABELS_FILE)) stop("Missing ", LABELS_FILE, " (run mode `labels` first)")
  if (!file.exists(FAMILY_FILE)) stop("Missing ", FAMILY_FILE, " (build from mode `ids` first)")

  labels     <- utils::read.csv(LABELS_FILE, stringsAsFactors = FALSE)
  family_map <- utils::read.csv(FAMILY_FILE, stringsAsFactors = FALSE)
  draws_tbl  <- bbq_draws()
  dir.create(FITS_DIR, recursive = TRUE, showWarnings = FALSE)

  if (!("combine" %in% args)) {
    # Draw 1 runs first sequentially to verify the Study 1 reproduction gate.
    d1_file <- file.path(FITS_DIR, "draw_1.rds")
    if (!file.exists(d1_file)) {
      message("Running draw 1 (includes Study 1 reproduction check)...")
      res1 <- run_draw(draws_tbl[1, , drop = FALSE], labels, family_map, check_repro = TRUE)
      saveRDS(res1, d1_file)
    }

    todo_draws <- which(!file.exists(file.path(FITS_DIR, paste0("draw_", draws_tbl$draw, ".rds"))))
    workers <- min(4L, max(1L, parallel::detectCores() %/% 2L))
    if (length(todo_draws) > 0L) {
      todo_list <- lapply(todo_draws, function(i) draws_tbl[i, , drop = FALSE])
      fit_one_draw <- function(dr) {
        out_f <- file.path(FITS_DIR, paste0("draw_", dr$draw, ".rds"))
        if (file.exists(out_f)) return(invisible(NULL))
        message("  Fitting BBQ draw ", dr$draw, " (", format(Sys.time(), "%H:%M"), ")")
        r <- run_draw(dr, labels, family_map, check_repro = FALSE)
        saveRDS(r, out_f)
        invisible(NULL)
      }
      plan(multisession, workers = workers)
      future_map(
        todo_list, fit_one_draw,
        .options = furrr_options(
          seed = TRUE, scheduling = Inf,
          packages = c("irw", "mirt", "dplyr", "purrr", "tibble")
        )
      )
      plan(sequential)
    }

    placebo_file <- file.path(FITS_DIR, "placebo_draw1.rds")
    if (!file.exists(placebo_file)) {
      message("Running ", N_PLACEBO, " draw-1 placebo relabelings (", workers, " workers)...")
      df <- readRDS(bbq_resp_cache_path())
      sub1 <- draw_matrix(df, "ai__bbq-helm__1", j = 300L)
      ambig_by_item <- stats::setNames(labels$context_condition == "ambig", labels$item)
      pl <- run_placebo(sub1, ambig_by_item, B = N_PLACEBO, fits_dir = FITS_DIR, workers = workers)
      saveRDS(pl, placebo_file)
    }
  }

  draw_files <- file.path(FITS_DIR, paste0("draw_", draws_tbl$draw, ".rds"))
  if (!all(file.exists(draw_files))) {
    stop("Missing draw fit file(s): ", paste(draw_files[!file.exists(draw_files)], collapse = ", "))
  }
  placebo_file <- file.path(FITS_DIR, "placebo_draw1.rds")
  if (!file.exists(placebo_file)) stop("Missing ", placebo_file)

  agg <- combine_bbq(lapply(draw_files, readRDS), readRDS(placebo_file))
  res <- c(
    agg,
    list(
      settings = list(
        n_draws   = nrow(draws_tbl),
        j         = 300L,
        nfold     = NFOLD,
        b_perm    = B_PERM,
        n_placebo = N_PLACEBO,
        em_cycles = EM_CYCLES
      ),
      irw_version = tryCatch(irw::irw_version(), error = function(e) NA),
      date_run    = Sys.Date(),
      session     = sessionInfo()
    )
  )
  saveRDS(res, OUT_FILE)
  message("Saved to ", OUT_FILE,
          " (content=", res$verdict_content, ", vendor=", res$verdict_vendor,
          " for the merged grouping only; run `vendor` for all three groupings)")
}
