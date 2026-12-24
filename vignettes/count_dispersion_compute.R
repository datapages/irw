# count_dispersion_compute.R
#
# Are people's counts really Poisson? The Rasch Poisson counts model assumes that
# a count's variance equals its mean, given the person and the task. For each IRW
# table of counts this script computes
#   1. a dispersion ratio that needs no fitted model (1 = Poisson),
#   2. how well a Poisson and a Conway-Maxwell-Poisson (CMP) counts model predict
#      responses held out of the fit, and
#   3. the reliability each model implies, next to coefficient alpha.
#
# Output: vignettes/count_dispersion_data/count_dispersion_results.rds
#         vignettes/count_dispersion_data/references.bib
#
# Usage, from the project root. Run outside renv (glmmTMB, used for the
# binomial reference, is not in renv.lock; the page reads only the saved results):
#   OMP_NUM_THREADS=1 RENV_CONFIG_AUTOLOADER_ENABLED=FALSE Rscript vignettes/count_dispersion_compute.R [pilot|selftest]

suppressPackageStartupMessages({
  library(irw); library(dplyr); library(tibble); library(purrr); library(glmmTMB)
})
SEED     <- 20261224
mode     <- c(commandArgs(trailingOnly = TRUE), "full")[1]
out_dir  <- "vignettes/count_dispersion_data"
fits_dir <- file.path(out_dir, "fits")
dir.create(fits_dir, recursive = TRUE, showWarnings = FALSE)
N_BOOT  <- 500
N_FOLDS <- 10
FOLD_CORES <- if (mode == "selftest") 1 else 8
RNGkind("L'Ecuyer-CMRG")

# ---- 1. Tables ---------------------------------------------------------------
# The IRW's `count` collection, five fluency tables that are not members because
# their sources state no time limit, and two older word-list tables. `main` = open-ended fluency counts.
# `aside` = analysed the same way but kept out of the main results pending a
# check of its records. `ceiling` counts cannot exceed a known maximum; `errors` count mistakes.
tables <- tribble(
  ~table,                                ~set,      ~task,             ~source,
  "yang_2024_aut_fluency",               "main",    "Ideas",           "Yang 2024",
  "pisanu_2026_verbal_fluency",          "main",    "Words",           "Pisanu 2026",
  "dumas_organisciak_2022_aut_fluency",  "main",    "Ideas",           "Dumas & Organisciak 2022",
  "forthmann_2024_verbal_fluency",       "main",    "Words",           "Forthmann 2024 (words)",
  "forthmann_2024_aut_fluency",          "main",    "Ideas",           "Forthmann 2024 (ideas)",
  "zielinska_2023_aut_fluency",          "main",    "Ideas",           "Zielińska 2023",
  "dumas_2024_aut_fluency",              "main",    "Ideas",           "Dumas 2024",
  "giffoni_peixoto_2026_verbal_fluency", "main",    "Words",           "Giffoni Peixoto 2026",
  "kautto_2022_fluency_segments",        "main",    "Words",           "Kautto 2022",
  "lopezhiges_2025_fluency_segments",    "aside",   "Words",           "López-Higes 2025",
  "vancalster_2024_d2_processed",        "ceiling", "Characters read", "d2: characters read",
  "vancalster_2024_d2_correct",          "ceiling", "Targets marked",  "d2: targets marked",
  "giffoni_peixoto_2026_ravlt",          "ceiling", "Words recalled",  "Word-list recall",
  "vancalster_2024_d2_omissions",        "errors",  "Errors",          "d2: targets missed",
  "vancalster_2024_d2_commissions",      "errors",  "Errors",          "d2: wrong marks",
  "mancone_2024_ravlt_recall",           "ceiling", "Words recalled",  "Word-list learning",
  "mancone_2024_ravlt_intrusion",        "errors",  "Errors",          "Word-list intrusions"
)
if (mode == "pilot")
  tables <- filter(tables, table %in% c("yang_2024_aut_fluency", "lopezhiges_2025_fluency_segments"))

# ---- 2. Helpers --------------------------------------------------------------
# First wave only. Tables that split a task into timed segments carry
# `item_family`; the segments are summed so that the item is the whole task, and a
# person-task pair is kept only if every segment is present.
prepare <- function(df, whole_tasks = TRUE) {
  df$resp <- as.numeric(df$resp)
  df <- df[!is.na(df$resp), ]
  if (!is.null(df$wave)) df <- df[df$wave == min(df$wave, na.rm = TRUE), ]
  df$id <- as.character(df$id); df$item <- as.character(df$item)
  if (whole_tasks && !is.null(df$item_family)) {
    n_seg <- tapply(df$item, df$item_family, function(x) length(unique(x)))
    df <- df |> group_by(id, item = as.character(item_family)) |>
      summarise(resp = sum(resp), k = n(), .groups = "drop") |>
      filter(k == n_seg[item])
  }
  stopifnot(!anyDuplicated(df[, c("id", "item")]), all(df$resp >= 0), all(df$resp %% 1 == 0))
  df
}
# Complete person x task matrix, after dropping tasks missing for over 30% of people.
to_wide <- function(df) {
  w <- tapply(df$resp, list(df$id, df$item), sum)
  w <- w[, colMeans(is.na(w)) < .3, drop = FALSE]
  w[complete.cases(w), , drop = FALSE]
}
# Under the Rasch Poisson model a person's counts, given their total, are
# multinomial with the same task shares for everyone. Pearson chi-square / df is
# then about 1; below 1 the counts are underdispersed.
ratio <- function(w) {
  w <- w[rowSums(w) > 0, , drop = FALSE]
  e <- outer(rowSums(w), colSums(w) / sum(w))
  sum((w - e)^2 / e) / ((nrow(w) - 1) * (ncol(w) - 1))
}
alpha <- function(w) {
  v <- var(w); k <- ncol(w)
  k / (k - 1) * (1 - sum(diag(v)) / sum(v))
}
boot <- function(w, f) quantile(replicate(N_BOOT, f(w[sample(nrow(w), replace = TRUE), ])), c(.025, .975))

# Counts model: y ~ CMP(mean = exp(b[task] + person), dispersion), person ~ N(0, sd).
# `disp` = 1 is the Rasch Poisson model; below 1 the counts are less variable than
# Poisson (nu = 1 / disp in the usual CMP notation, so the variance is close to
# mean x disp). Marginal maximum likelihood over a fixed grid of person values.
Y <- 0:200; lfY <- lfactorial(Y)
ETA <- seq(log(.01), log(110), length.out = 500); dE <- ETA[2] - ETA[1]
pmf_table <- function(disp) {             # log pmf and variance on the grid of log means
  if (disp == 1) return(list(lp = sapply(exp(ETA), \(m) dpois(Y, m, log = TRUE)), v = exp(ETA)))
  nu <- 1 / disp
  ll <- seq(min(nu * ETA) - 12, max(nu * ETA) + 12, length.out = 1200)
  norm <- function(l) { x <- outer(Y, l) - nu * lfY
    top <- x[cbind(pmin(floor(exp(pmin(l / nu, 6))), max(Y)) + 1, seq_along(l))]  # value at the mode
    x <- x - rep(top, each = length(Y)); x - rep(log(colSums(exp(x))), each = length(Y)) }
  m <- colSums(Y * exp(norm(ll))); ok <- m > 1e-5 & m < 180 & !duplicated(m)
  lp <- norm(spline(log(m[ok]), ll[ok], xout = ETA, method = "natural")$y); p <- exp(lp)
  list(lp = lp, v = colSums(Y^2 * p) - colSums(Y * p)^2)
}
NODE <- seq(-4.5, 4.5, length.out = 61); lW <- log(dnorm(NODE) / sum(dnorm(NODE)))
at <- function(eta) { a <- (pmin(pmax(eta, ETA[1]), ETA[length(ETA)] - 1e-9) - ETA[1]) / dE + 1
  lo <- floor(a); list(lo = lo, f = a - lo) }
cells <- function(y, b, sd, tab, score = FALSE) {   # cells x nodes: log pmf, and its slope
  eta <- outer(b, sd * NODE, "+"); g <- at(eta); yy <- rep(y + 1, length(NODE))
  lp <- (1 - g$f) * tab$lp[cbind(yy, c(g$lo))] + g$f * tab$lp[cbind(yy, c(g$lo) + 1)]
  dim(lp) <- dim(eta); if (!score) return(list(lp = lp))
  v <- (1 - g$f) * tab$v[g$lo] + g$f * tab$v[g$lo + 1]
  list(lp = lp, s = (y - exp(eta)) * exp(eta) / v)
}
posterior <- function(lp, id) { a <- rowsum(lp, id) + rep(lW, each = length(unique(id)))
  m <- apply(a, 1, max); L <- m + log(rowSums(exp(a - m))); list(ll = L, w = exp(a - L)) }
# `near`: a dispersion to search around (used in the folds, where the full-data
# estimate is known); the search stops with an error if it ends at the edge.
fit_counts <- function(d, cmp, near = NULL) {
  it <- factor(d$item); id <- factor(d$id); y <- as.integer(d$resp); J <- nlevels(it)
  key <- paste(as.integer(it), y); u <- which(!duplicated(key)); of <- match(key, key[u])  # distinct cells
  fit_at <- function(disp, start) {
    tab <- pmf_table(disp); last <- NULL
    ev <- function(p) { if (!is.null(last) && identical(p, last$p)) return(last)
      z <- cells(y[u], p[as.integer(it)[u]], exp(p[J + 1]), tab, TRUE); po <- posterior(z$lp[of, ], id)
      ws <- rowsum(po$w[as.integer(id), ], of) * z$s
      last <<- list(p = p, f = -sum(po$ll),
        g = -c(rowsum(rowSums(ws), it[u]), sum(ws %*% NODE) * exp(p[J + 1]))) }
    o <- optim(start, \(p) ev(p)$f, \(p) ev(p)$g, method = "BFGS", control = list(maxit = 200, reltol = 1e-9))
    if (o$convergence != 0) stop("did not converge")
    o
  }
  start <- c(log(tapply(y, it, mean)) - .05, log(.35)); o <- fit_at(1, start); disp <- 1
  if (cmp) {
    warm <- o$par; rng <- if (is.null(near)) log(c(.08, 6)) else log(near) + c(-.35, .35)
    h <- optimize(\(ld) { z <- fit_at(exp(ld), warm); warm <<- z$par; z$value }, rng, tol = if (is.null(near)) .005 else .01)
    if (min(abs(h$minimum - rng)) < .02) stop("dispersion at the edge of the search")
    disp <- exp(h$minimum); o <- fit_at(disp, warm)
  }
  list(b = setNames(o$par[1:J], levels(it)), sd = exp(o$par[J + 1]), disp = disp, ll = -o$value)
}
# Ten-fold cross-validation over person-task cells. Each held-out count is scored
# by its log probability, averaged over what the person's other counts leave
# uncertain about them.
held_out <- function(d, near) {
  d <- d[ave(d$resp, d$id, FUN = length) >= 2, ]; d$resp <- as.integer(d$resp)
  d$fold <- sample(rep_len(seq_len(N_FOLDS), nrow(d)))
  score <- function(tr, te, m) {
    tab <- pmf_table(m$disp)
    po <- posterior(cells(tr$resp, m$b[tr$item], m$sd, tab)$lp, tr$id)$w
    log(rowSums(po[te$id, , drop = FALSE] * exp(cells(te$resp, m$b[te$item], m$sd, tab)$lp)))
  }
  bind_rows(parallel::mclapply(seq_len(N_FOLDS), mc.cores = FOLD_CORES, function(k) {
    tr <- d[d$fold != k, ]; te <- d[d$fold == k & d$id %in% tr$id, ]
    tibble(id = te$id, y = te$resp, pois = score(tr, te, fit_counts(tr, FALSE)),
           cmp = score(tr, te, fit_counts(tr, TRUE, near)))
  }))
}
# Reliability of the total count that a fitted model implies: variance of the
# expected total across people / (that + average within-person variance).
implied_rel <- function(m) {
  eta <- outer(qnorm(ppoints(4000), 0, m$sd), m$b, "+")
  v <- matrix(approx(ETA, pmf_table(m$disp)$v, eta, rule = 2)$y, nrow(eta))
  true <- var(rowSums(exp(eta))); true / (true + mean(rowSums(v)))
}

# ---- 3. Self-test on simulated data ------------------------------------------
rcmp <- function(mu, disp) {
  p <- exp(pmf_table(disp)$lp); i <- pmin(pmax(round((log(mu) - ETA[1]) / dE) + 1, 1), length(ETA))
  vapply(i, function(j) sample(Y, 1, prob = p[, j]), 0)
}
simulate_counts <- function(n, b, sd, disp) {
  g <- expand.grid(id = sprintf("p%03d", 1:n), item = names(b), stringsAsFactors = FALSE)
  mu <- exp(b[g$item] + setNames(rnorm(n, 0, sd), sprintf("p%03d", 1:n))[g$id])
  g$resp <- if (disp == 1) rpois(nrow(g), mu) else rcmp(mu, disp); g
}
analyse <- function(d) {
  w <- to_wide(d)
  d <- d[d$item %in% colnames(w), ]
  P <- fit_counts(d, FALSE); C <- fit_counts(d, TRUE)
  ho <- held_out(d, C$disp)
  gain <- tapply((ho$cmp - ho$pois) / log(2), ho$id, sum); n_c <- tapply(ho$y, ho$id, length)
  g <- sum(gain) / sum(n_c)
  cr <- boot(w, ratio); ca <- boot(w, alpha)
  tibble(n_people = nrow(w), n_tasks = ncol(w), mean_count = mean(w),
         ratio = ratio(w), ratio_lo = cr[[1]], ratio_hi = cr[[2]],
         cmp_disp = C$disp, bits = g,
         bits_se = sqrt(sum((gain - g * n_c)^2)) / sum(n_c),
         alpha = alpha(w), alpha_lo = ca[[1]], alpha_hi = ca[[2]],
         rel_pois = implied_rel(P), rel_cmp = implied_rel(C),
         sd_pois = P$sd, sd_cmp = C$sd)
}
if (mode == "selftest") {
  set.seed(SEED); b <- setNames(log(c(4, 5, 6, 5)), paste0("t", 1:4))
  jobs <- rep(c(1, .5, .3), each = 4)
  out <- bind_rows(parallel::mclapply(jobs, function(disp)
    bind_cols(true_disp = disp, analyse(simulate_counts(200, b, .3, disp))),
    mc.cores = 8, mc.preschedule = FALSE))
  options(width = 200)
  print(as.data.frame(mutate(out, across(where(is.numeric), \(x) round(x, 3))))); quit()
}

# ---- 4. Run ------------------------------------------------------------------
# A count with a ceiling is underdispersed for a dull reason. The reference
# here is the ratio expected if each opportunity were an independent success or
# failure (a binomial model with person and task effects).
binomial_reference <- function(df, cap) {
  df$n <- if (is.null(df$exposure_n)) cap else as.numeric(df$exposure_n)
  m <- glmmTMB(cbind(resp, n - resp) ~ 0 + item + (1 | id), data = df, family = binomial())
  p <- predict(m, type = "response")
  quantile(replicate(200, { df$resp <- rbinom(nrow(df), df$n, p); ratio(to_wide(df)) }), c(.5, .025, .975))
}
run_one <- function(tb, set) {
  f <- file.path(fits_dir, paste0(tb, ".rds"))
  if (file.exists(f)) return(readRDS(f))
  set.seed(SEED)
  raw <- irw_fetch(tb); d <- prepare(raw); w <- to_wide(d)
  res <- if (set %in% c("main", "aside")) analyse(d) else {
    cr <- boot(w, ratio)
    tibble(n_people = nrow(w), n_tasks = ncol(w), mean_count = mean(w),
           ratio = ratio(w), ratio_lo = cr[[1]], ratio_hi = cr[[2]])
  }
  if (set == "ceiling") {
    q <- binomial_reference(d, 15)  # 15-word list; used only where exposure_n is absent
    res <- mutate(res, binom = q[[1]], binom_lo = q[[2]], binom_hi = q[[3]])
  }
  if (!is.null(raw$item_family)) res$ratio_segments <- ratio(to_wide(prepare(raw, FALSE)))
  if (set %in% c("main", "aside") && !is.null(raw$cov_group)) {
    grp <- tapply(as.character(raw$cov_group), as.character(raw$id), `[`, 1)[rownames(w)]
    res$by_group <- list(map_dfr(sort(unique(na.omit(grp))), function(g) {
      x <- w[which(grp == g), , drop = FALSE]
      if (nrow(x) < 10) return(NULL)
      cr <- boot(x, ratio); tibble(group = g, n = nrow(x), ratio = ratio(x), lo = cr[[1]], hi = cr[[2]])
    }))
  }
  res$counts <- list(as.data.frame(table(count = d$resp), stringsAsFactors = FALSE))
  res <- bind_cols(table = tb, res); saveRDS(res, f); res
}
results <- lapply(seq_len(nrow(tables)), function(i)      # folds run in parallel, tables do not
  tryCatch(run_one(tables$table[i], tables$set[i]),
           error = function(e) { message(tables$table[i], ": ", conditionMessage(e)); NULL }))
summary_df <- inner_join(tables, bind_rows(results), by = "table")
message(nrow(summary_df), " of ", nrow(tables), " tables gave results")

# Worked example for the page: people in one table who averaged about five ideas
# per object, their actual counts, and the counts the Poisson model expects of
# the same people (binomial given each person's total and the task shares).
example <- local({
  w <- to_wide(prepare(irw_fetch("yang_2024_aut_fluency")))
  share <- colSums(w) / sum(w)
  k <- w[rowSums(w) >= 18 & rowSums(w) <= 22, ]; tot <- rowSums(k)
  set.seed(SEED)
  spread <- function(x) mean(apply(x, 1, max) - apply(x, 1, min))
  list(n = nrow(k), dist = tibble(
         count = 0:15, observed = tabulate(k + 1, 16) / length(k),
         poisson = rowMeans(sapply(tot, function(n) rowMeans(sapply(share, function(s) dbinom(0:15, n, s)))))),
       spread_observed = spread(k),
       spread_poisson = mean(replicate(200, spread(t(sapply(tot, function(n) rmultinom(1, n, share)[, 1]))))))
})

saveRDS(list(summary = summary_df, example = example, candidate_tables = tables$table, n_all_candidates = nrow(tables),
             pilot = mode == "pilot", date_run = Sys.Date(), n_boot = N_BOOT, n_folds = N_FOLDS,
             session = sessionInfo()),
        file.path(out_dir, "count_dispersion_results.rds"))

# ---- 5. Citations ------------------------------------------------------------
bib <- file.path(out_dir, "references.bib")
tryCatch(irw_save_bibtex(summary_df$table, output_file = bib),
         error = function(e) message("bibtex failed: ", conditionMessage(e)))
cat('
@article{forthmann2020cmp,
  author = {Forthmann, Boris and G{\\"u}hne, Daniela and Doebler, Philipp},
  title = {Revisiting dispersion in count data item response theory models: The {Conway--Maxwell--Poisson} counts model},
  journal = {British Journal of Mathematical and Statistical Psychology},
  year = {2020}, volume = {73}, pages = {32--50}, doi = {10.1111/bmsp.12184}
}
@article{beisemann2022,
  author = {Beisemann, Marie},
  title = {A flexible approach to modelling over-, under- and equidispersed count data in {IRT}: The Two-Parameter {Conway--Maxwell--Poisson} Model},
  journal = {British Journal of Mathematical and Statistical Psychology},
  year = {2022}, volume = {75}, number = {3}, pages = {411--443}, doi = {10.1111/bmsp.12273}
}
@article{huang2017,
  author = {Huang, Alan},
  title = {Mean-parametrized {Conway--Maxwell--Poisson} regression models for dispersed counts},
  journal = {Statistical Modelling},
  year = {2017}, volume = {17}, number = {6}, pages = {359--380}, doi = {10.1177/1471082X17697749}
}
', file = bib, append = TRUE)
