# ai_benchmark_imv_gpqa3pl_compute.R
#
# Exploratory GPQA floor check (ben-domingue/irw#1715; datapages/irw#186).
# Tests whether GPQA's Rasch -> 2PL IMV gain (+0.025 to +0.028 in Study 1)
# is explained by a 4-option multiple-choice guessing floor using 1PL-G (fixed
# g = 1/4) and 3PL (expbeta(5, 17) and expbeta(2, 17) priors) on the three
# Study 1 GPQA matrices across three independent 5-fold assignments (9 units).
#
# Output:
#   vignettes/ai_benchmark_imv_data/fits/gpqa_3pl/<unit_id>.rds  (gitignored)
#   vignettes/ai_benchmark_imv_data/gpqa_3pl_results.rds
#
# Usage (from project root, after ai_benchmark_imv_compute.R list builds cache):
#   Rscript vignettes/ai_benchmark_imv_gpqa3pl_compute.R list     # inspect 9 units
#   Rscript vignettes/ai_benchmark_imv_gpqa3pl_compute.R repro    # Study 1 repro gate
#   Rscript vignettes/ai_benchmark_imv_gpqa3pl_compute.R pilot    # time 1 fold of 1 unit
#   Rscript vignettes/ai_benchmark_imv_gpqa3pl_compute.R          # fit all + combine
#   Rscript vignettes/ai_benchmark_imv_gpqa3pl_compute.R combine  # combine fits on disk

source("vignettes/ai_benchmark_imv_floor_helpers.R")

# GPQA has 4 answer options (1 correct + 3 incorrect) across all 448 items in
# Open-Eval-Commons/OpenEval (item/gpqa-00000-of-00001.parquet, rev 23a1ded9;
# Rein et al., 2023).
GPQA_OPTIONS <- 4L
G_PRIOR      <- c(5, 17)
G_PRIOR_WIDE <- c(2, 17)
EM_CYCLES    <- 10000L

CACHE_DIR <- path.expand(Sys.getenv("AI_IMV_CACHE", "~/.cache/irw/ai_benchmark_imv"))
OUT_DIR   <- "vignettes/ai_benchmark_imv_data"
FITS_DIR  <- file.path(OUT_DIR, "fits", "gpqa_3pl")
OUT_FILE  <- file.path(OUT_DIR, "gpqa_3pl_results.rds")

gpqa_cache_path <- function() {
  file.path(CACHE_DIR, "long", "jiang_2026_openeval_gpqa_resp.rds")
}

bbq_cache_path <- function() {
  file.path(CACHE_DIR, "long", "jiang_2026_openeval_bbq_helm_resp.rds")
}

# Nine units: 3 Study 1 matrices x 3 fold repeats.
# rep_no = 1 keeps fold_seed_key = NA so folds follow Ben's exact RNG stream
# right after draw_matrix() without reseeding.
gpqa_units <- function() {
  mats <- data.frame(
    key    = c("ai__gpqa__full", "ai__gpqa__1", "ai__gpqa__2"),
    matrix = c("full", "draw1", "draw2"),
    j      = c(NA_integer_, 300L, 300L),
    stringsAsFactors = FALSE
  )
  rows <- vector("list", nrow(mats) * 3L)
  idx <- 0L
  for (i in seq_len(nrow(mats))) {
    for (rep_no in 1:3) {
      idx <- idx + 1L
      fsk <- if (rep_no == 1L) NA_character_ else paste0(mats$key[i], "__rep", rep_no)
      rows[[idx]] <- data.frame(
        unit_id       = paste0(mats$key[i], "__rep", rep_no),
        key           = mats$key[i],
        matrix        = mats$matrix[i],
        j             = mats$j[i],
        rep_no        = rep_no,
        fold_seed_key = fsk,
        stringsAsFactors = FALSE
      )
    }
  }
  out <- do.call(rbind, rows)
  if (requireNamespace("tibble", quietly = TRUE)) tibble::as_tibble(out) else out
}

# Fit one unit (5 folds). Uses L'Ecuyer-CMRG via draw_matrix(); optional `df`
# lets tests run against a simulated matrix without touching disk cache.
run_unit <- function(unit, m = GPQA_OPTIONS, df = NULL, nfold = NFOLD,
                     em_cycles = EM_CYCLES) {
  if (is.null(df)) {
    p <- gpqa_cache_path()
    if (!file.exists(p)) {
      stop("GPQA cache not found at ", p,
           ". Run `Rscript vignettes/ai_benchmark_imv_compute.R list` first.")
    }
    df <- readRDS(p)
  }
  j_val <- if (is.na(unit$j)) NULL else as.integer(unit$j)
  d <- draw_matrix(df, unit$key, j = j_val)
  if (!is.na(unit$fold_seed_key)) {
    set.seed(seed_for(unit$fold_seed_key))
  }
  folds <- cv_imv_floor(d, m = m, nfold = nfold,
                        g_prior = G_PRIOR, g_prior_wide = G_PRIOR_WIDE,
                        em_cycles = em_cycles)
  folds$unit_id <- unit$unit_id
  folds$key     <- unit$key
  folds$matrix  <- unit$matrix
  folds$rep_no  <- as.integer(unit$rep_no)
  folds$N       <- length(unique(d$id))
  folds$J       <- length(unique(d$item))
  folds$n_obs   <- nrow(d)
  cols <- c("unit_id", "key", "matrix", "rep_no", "N", "J", "n_obs",
            setdiff(names(folds), c("unit_id", "key", "matrix", "rep_no", "N", "J", "n_obs")))
  folds[, cols, drop = FALSE]
}

.safe_min <- function(x) if (any(is.finite(x))) min(x, na.rm = TRUE) else NA_real_
.safe_max <- function(x) if (any(is.finite(x))) max(x, na.rm = TRUE) else NA_real_
.safe_mean <- function(x) if (any(is.finite(x))) mean(x, na.rm = TRUE) else NA_real_

# Aggregate fold rows into per-unit means, overall + per-matrix summaries, and
# the pre-specified verdict.
summarise_units <- function(folds) {
  by_unit <- split(folds, paste(folds$matrix, folds$rep_no, sep = "__"))
  unit_rows <- lapply(by_unit, function(f) {
    data.frame(
      unit_id       = f$unit_id[1],
      key           = f$key[1],
      matrix        = f$matrix[1],
      rep_no        = f$rep_no[1],
      N             = f$N[1],
      J             = f$J[1],
      n_obs         = f$n_obs[1],
      g12           = mean(f$g12),
      gg            = mean(f$gg),
      r23           = .safe_mean(f$r23),
      rg2           = mean(f$rg2),
      g3            = .safe_mean(f$g3),
      r23_wide      = .safe_mean(f$r23_wide),
      g3_wide       = .safe_mean(f$g3_wide),
      conv_rasch    = mean(f$conv_rasch),
      conv_1plg     = mean(f$conv_1plg),
      conv_2pl      = mean(f$conv_2pl),
      conv_3pl      = mean(f$conv_3pl),
      conv_3pl_wide = mean(f$conv_3pl_wide),
      minutes       = sum(f$secs) / 60,
      stringsAsFactors = FALSE
    )
  })
  units <- do.call(rbind, unit_rows)
  rownames(units) <- NULL
  units <- units[order(match(units$matrix, c("full", "draw1", "draw2")), units$rep_no), , drop = FALSE]
  rownames(units) <- NULL

  summ_block <- function(u, f, scope_label) {
    data.frame(
      scope          = scope_label,
      n_units        = nrow(u),
      n_folds        = nrow(f),
      g12_median     = stats::median(u$g12, na.rm = TRUE),
      g12_min        = .safe_min(u$g12),
      g12_max        = .safe_max(u$g12),
      gg_median      = stats::median(u$gg, na.rm = TRUE),
      gg_min         = .safe_min(u$gg),
      gg_max         = .safe_max(u$gg),
      rg2_median     = stats::median(u$rg2, na.rm = TRUE),
      rg2_min        = .safe_min(u$rg2),
      rg2_max        = .safe_max(u$rg2),
      r23_median     = stats::median(u$r23, na.rm = TRUE),
      r23_min        = .safe_min(u$r23),
      r23_max        = .safe_max(u$r23),
      g3_median      = stats::median(u$g3, na.rm = TRUE),
      r23_wide_med   = stats::median(u$r23_wide, na.rm = TRUE),
      conv_rasch     = mean(f$conv_rasch),
      conv_1plg      = mean(f$conv_1plg),
      conv_2pl       = mean(f$conv_2pl),
      conv_3pl       = mean(f$conv_3pl),
      conv_3pl_wide  = mean(f$conv_3pl_wide),
      stringsAsFactors = FALSE
    )
  }

  scopes <- c("overall", intersect(c("full", "draw1", "draw2"), unique(units$matrix)))
  summary_rows <- lapply(scopes, function(sc) {
    if (sc == "overall") {
      summ_block(units, folds, "overall")
    } else {
      summ_block(units[units$matrix == sc, , drop = FALSE],
                 folds[folds$matrix == sc, , drop = FALSE], sc)
    }
  })
  summary_df <- do.call(rbind, summary_rows)

  verdict <- classify_gain(
    g12  = units$g12,
    gg   = units$gg,
    rg2  = units$rg2,
    conv = list(
      rasch  = folds$conv_rasch,
      `1plg` = folds$conv_1plg,
      `2pl`  = folds$conv_2pl
    )
  )

  if (requireNamespace("tibble", quietly = TRUE)) {
    units      <- tibble::as_tibble(units)
    summary_df <- tibble::as_tibble(summary_df)
  }
  list(units = units, summary = summary_df, verdict = verdict)
}

# Reproduction gate (spec 7.2): recompute Study 1's Rasch, 2PL, and 2F IMVs on
# ai__gpqa__full and ai__bbq-helm__1 and compare to ai_benchmark_imv_results.rds.
run_repro_gate <- function() {
  ref_path <- file.path(OUT_DIR, "ai_benchmark_imv_results.rds")
  ref <- readRDS(ref_path)$results
  targets <- list(
    list(key = "ai__gpqa__full",  j = NULL, path = gpqa_cache_path()),
    list(key = "ai__bbq-helm__1", j = 300L, path = bbq_cache_path())
  )
  rows <- list()
  for (tg in targets) {
    if (!file.exists(tg$path)) {
      stop("Cache file missing: ", tg$path,
           ". Run `Rscript vignettes/ai_benchmark_imv_compute.R list` first.")
    }
    pub <- ref[ref$key == tg$key, , drop = FALSE]
    stopifnot(nrow(pub) == 1L)
    df <- readRDS(tg$path)
    d  <- draw_matrix(df, tg$key, j = tg$j)
    same_counts <- (length(unique(d$id)) == pub$N) &&
      (length(unique(d$item)) == pub$J) &&
      (nrow(d) == pub$n_obs)
    message("Running reproduction gate for ", tg$key,
            " (N=", length(unique(d$id)), ", J=", length(unique(d$item)),
            ", n_obs=", nrow(d), "; counts match=", same_counts, ")")
    fl <- cv_imv(d)
    for (col in c("imv_rasch_2pl", "imv_2pl_2f")) {
      recomp <- mean(fl[[col]])
      pub_v  <- pub[[col]]
      diff_v <- abs(recomp - pub_v)
      rows[[length(rows) + 1L]] <- data.frame(
        key        = tg$key,
        measure    = col,
        published  = pub_v,
        recomputed = recomp,
        abs_diff   = diff_v,
        same_counts = same_counts,
        status     = classify_repro(diff_v, same_counts),
        stringsAsFactors = FALSE
      )
    }
  }
  res <- do.call(rbind, rows)
  print(res, row.names = FALSE)
  if (any(res$status == "fail"))        quit(save = "no", status = 1L)
  if (any(res$status == "investigate")) quit(save = "no", status = 2L)
  quit(save = "no", status = 0L)
}

# Pilot: time each arm separately on fold 1 of ai__gpqa__full (rep 1).
run_pilot <- function() {
  p <- gpqa_cache_path()
  if (!file.exists(p)) {
    stop("GPQA cache not found at ", p,
         ". Run `Rscript vignettes/ai_benchmark_imv_compute.R list` first.")
  }
  df <- readRDS(p)
  d  <- draw_matrix(df, "ai__gpqa__full", j = NULL)
  fold <- sample(rep_len(seq_len(NFOLD), nrow(d)))
  train <- d[fold != 1L, , drop = FALSE]
  keep <- train |>
    dplyr::group_by(item) |>
    dplyr::summarise(v = dplyr::n_distinct(resp) == 2, .groups = "drop") |>
    dplyr::filter(v) |>
    dplyr::pull(item)
  train <- train[train$item %in% keep, , drop = FALSE]
  wide  <- suppressMessages(irw::irw_long2resp(train, id_density_threshold = NULL, agg_method = "first"))
  items <- wide[, setdiff(names(wide), "id"), drop = FALSE]
  J <- ncol(items)
  ctl <- list(NCYCLES = EM_CYCLES)

  time_arm <- function(name, expr) {
    t0 <- Sys.time()
    fit <- tryCatch(expr, error = function(e) NULL)
    secs <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    data.frame(arm = name, secs = round(secs, 2), converged = .is_converged(fit),
               stringsAsFactors = FALSE)
  }

  s_2pl  <- paste0("F = 1-", J, "\nPRIOR = (1-", J, ", a1, lnorm, 0.0, 1.0)")
  s_3pl  <- paste0(s_2pl, ", (1-", J, ", g, expbeta, ", G_PRIOR[1], ", ", G_PRIOR[2], ")")
  s_3plw <- paste0(s_2pl, ", (1-", J, ", g, expbeta, ", G_PRIOR_WIDE[1], ", ", G_PRIOR_WIDE[2], ")")

  timings <- rbind(
    time_arm("rasch",    mirt::mirt(items, 1, itemtype = "Rasch", technical = ctl, verbose = FALSE)),
    time_arm("1plg",     fit_1plg(items, GPQA_OPTIONS, em_cycles = EM_CYCLES)),
    time_arm("2pl",      mirt::mirt(items, mirt::mirt.model(s_2pl),  itemtype = "2PL", method = "EM", technical = ctl, verbose = FALSE)),
    time_arm("3pl",      mirt::mirt(items, mirt::mirt.model(s_3pl),  itemtype = "3PL", method = "EM", technical = ctl, verbose = FALSE)),
    time_arm("3pl_wide", mirt::mirt(items, mirt::mirt.model(s_3plw), itemtype = "3PL", method = "EM", technical = ctl, verbose = FALSE))
  )
  print(timings, row.names = FALSE)
  fold_secs <- sum(timings$secs)
  est_hours_4w <- (fold_secs * NFOLD * nrow(gpqa_units())) / (4 * 3600)
  message(sprintf("One fold total: %.1f s. Rough upper bound for 9 units x %d folds on 4 workers: %.2f h",
                  fold_secs, NFOLD, est_hours_4w))
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)

  if ("list" %in% args) {
    u <- gpqa_units()
    p <- gpqa_cache_path()
    if (file.exists(p)) {
      df <- readRDS(p)
      n_mod <- length(unique(df$id))
      j_var <- length(varying_items(df))
      u$N_expected <- n_mod
      u$J_expected <- ifelse(is.na(u$j), j_var, pmin(u$j, j_var))
      u$cells      <- u$N_expected * u$J_expected
    }
    print(as.data.frame(u), row.names = FALSE)
    message(nrow(u), " GPQA units (m = ", GPQA_OPTIONS, ")")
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
  if (!exists("fit_1plg", mode = "function")) {
    source("vignettes/guessing_helpers.R")
  }

  if ("repro" %in% args) {
    run_repro_gate()
  }

  if ("pilot" %in% args) {
    run_pilot()
    quit(save = "no")
  }

  units <- gpqa_units()
  dir.create(FITS_DIR, recursive = TRUE, showWarnings = FALSE)

  if (!("combine" %in% args)) {
    todo_idx <- which(!file.exists(file.path(FITS_DIR, paste0(units$unit_id, ".rds"))))
    if (length(todo_idx) > 0L) {
      todo <- lapply(todo_idx, function(i) units[i, , drop = FALSE])
      fit_one <- function(u) {
        out_f <- file.path(FITS_DIR, paste0(u$unit_id, ".rds"))
        if (file.exists(out_f)) return(invisible(NULL))
        message("  Fitting ", u$unit_id, " (", format(Sys.time(), "%H:%M"), ")")
        fl <- run_unit(u, m = GPQA_OPTIONS)
        saveRDS(fl, out_f)
        message("  Done ", u$unit_id, " in ", round(sum(fl$secs) / 60, 1), " min")
        invisible(NULL)
      }
      workers <- min(4L, max(1L, parallel::detectCores() %/% 2L))
      plan(multisession, workers = workers)
      future_map(
        todo, fit_one,
        .options = furrr_options(
          seed = TRUE, scheduling = Inf,
          packages = c("irw", "mirt", "dplyr", "purrr", "tibble")
        )
      )
      plan(sequential)
    }
  }

  fit_files <- file.path(FITS_DIR, paste0(units$unit_id, ".rds"))
  if (!all(file.exists(fit_files))) {
    stop("Missing GPQA unit fit file(s): ",
         paste(fit_files[!file.exists(fit_files)], collapse = ", "))
  }

  folds <- dplyr::bind_rows(lapply(fit_files, readRDS))
  agg   <- summarise_units(folds)

  res <- list(
    folds       = folds,
    units       = agg$units,
    summary     = agg$summary,
    verdict     = agg$verdict,
    settings    = list(
      m            = GPQA_OPTIONS,
      g_prior      = G_PRIOR,
      g_prior_wide = G_PRIOR_WIDE,
      nfold        = NFOLD,
      repeats      = 3L,
      em_cycles    = EM_CYCLES,
      units        = units
    ),
    irw_version = tryCatch(irw::irw_version(), error = function(e) NA),
    date_run    = Sys.Date(),
    session     = sessionInfo()
  )
  saveRDS(res, OUT_FILE)
  message("Saved to ", OUT_FILE, " (", nrow(agg$units), " units, verdict = ", agg$verdict, ")")
}
