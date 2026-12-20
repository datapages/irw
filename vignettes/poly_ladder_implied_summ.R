# poly_ladder_implied_summ.R
# Summaries of poly_ladder_implied.R: IMVs between models on each
# dichotomization (held-out cells pooled over a table's items), then by family.
#   Rscript poly_ladder_implied_summ.R   -> poly_ladder_data/implied_summ.rds
suppressMessages(library(dplyr)); library(tidyr)
DIR <- "poly_ladder_data/fits_implied"
MIN_N <- as.integer(Sys.getenv("MIN_N", "200")); MIN_SIDE <- as.integer(Sys.getenv("MIN_SIDE", "25"))
PAIRS <- list(c("gpcm", "grm"), c("grm", "sequential"), c("gpcm", "sequential"), c("grm", "nominal"), c("gpcm", "nominal"))

coin <- function(a) vapply(a, function(v) {
  if (is.na(v)) return(NA_real_)
  if (v <= log(.5)) return(.5)
  uniroot(function(w) w * log(w) + (1 - w) * log(1 - w) - v, c(.5, 1 - 1e-13), tol = 1e-12)$root
}, 0)
imv <- function(a0, a1) { w0 <- coin(a0); w1 <- coin(a1); (w1 - w0) / w0 }

fs <- list.files(DIR, "\\.rds$", full.names = TRUE)
rr <- lapply(fs, readRDS)
items <- bind_rows(lapply(rr, `[[`, "items")); info <- bind_rows(lapply(rr, `[[`, "info"))
llc <- grep("^lli?_", names(items), value = TRUE)

pool <- function(df) df %>%
  group_by(table, K, dich, cat, cum, adj, seq, pair, nI, nT, .add = TRUE) %>%
  summarise(across(all_of(c("n", "n1", llc)), sum), n_items = n(), .groups = "drop") %>%
  filter(n >= MIN_N, pmin(n1, n - n1) >= MIN_SIDE)

score <- function(p) bind_rows(lapply(PAIRS, function(pr) bind_rows(lapply(c(plugin = "ll_", int = "lli_"), function(pre) {
  b <- paste0(pre, pr[1]); e <- paste0(pre, pr[2])
  if (!all(c(b, e) %in% names(p))) return(NULL)
  p %>% transmute(across(any_of(c("table", "K", "half", "dich", "cat", "cum", "adj", "seq", "pair", "nI", "nT", "n", "n1"))),
                  pair_id = paste(pr, collapse = " -> "), imv = imv(.data[[b]] / n, .data[[e]] / n))
}), .id = "theta")))

fam_long <- function(s) s %>%
  mutate(excl = nI < K, other_noexcl = !cat & !cum & !adj & !seq & !pair & !excl,
         other_excl = !cat & !cum & !adj & !seq & !pair & excl,
         any_excl = excl) %>%
  pivot_longer(c(cat, cum, adj, seq, pair, other_noexcl, other_excl, any_excl), names_to = "family", values_to = "in_fam") %>%
  filter(in_fam)

d <- score(pool(items)) %>% filter(!is.na(imv))
fam <- fam_long(d) %>% group_by(across(any_of(c("table", "K", "theta", "pair_id", "family")))) %>%
  summarise(imv = weighted.mean(imv, n), n_dich = n(), .groups = "drop")

# split-half over items (odd / even), tables with 8+ items: is a family-level IMV a property of the table?
set.seed(1)
half <- items %>% distinct(table, item) %>% group_by(table) %>% filter(n() >= 8) %>%
  mutate(half = sample(rep(1:2, length.out = n()))) %>% ungroup()
dh <- score(pool(inner_join(items, half, by = c("table", "item")) %>% group_by(half))) %>% filter(!is.na(imv))
famh <- fam_long(dh) %>% group_by(table, K, theta, pair_id, family, half) %>%
  summarise(imv = weighted.mean(imv, n), .groups = "drop") %>%
  pivot_wider(names_from = half, values_from = imv, names_prefix = "h") %>% filter(!is.na(h1), !is.na(h2))

saveRDS(list(dich = d, fam = fam, famh = famh, info = info, min_n = MIN_N, min_side = MIN_SIDE), "poly_ladder_data/implied_summ.rds")

FAMS <- c("cat", "cum", "adj", "seq", "pair", "other_noexcl", "other_excl", "any_excl")
cat("\ntables:", n_distinct(d$table), " K:", paste(names(table(distinct(d, table, K)$K)), table(distinct(d, table, K)$K), sep = "x", collapse = " "), "\n")
for (th in c("plugin", "int")) {
  cat("\n==== theta:", th, " (median IMV x1000 | share > .01 | share < -.01 | n tables) ====\n")
  tb <- fam %>% filter(theta == th) %>% group_by(pair_id, family) %>%
    summarise(cell = sprintf("%5.1f %3.0f%% %3.0f%% %3d", 1000 * median(imv), 100 * mean(imv > .01), 100 * mean(imv < -.01), n()), .groups = "drop") %>%
    mutate(family = factor(family, FAMS)) %>% arrange(family) %>% pivot_wider(names_from = pair_id, values_from = cell)
  print(as.data.frame(tb), right = FALSE)
}
cat("\n==== split-half (items) correlation of family IMV across tables, plug-in ====\n")
print(as.data.frame(famh %>% filter(theta == "plugin") %>% group_by(pair_id, family) %>%
  summarise(r = round(cor(h1, h2, method = "spearman"), 2), n = n(), .groups = "drop") %>%
  mutate(family = factor(family, FAMS)) %>% arrange(family) %>% pivot_wider(names_from = pair_id, values_from = c(r, n))), right = FALSE)
cat("\n==== ties that break: |cat| and |cum| family IMV both < .006; share of those tables with a family past .01 ====\n")
w <- fam %>% filter(theta == "plugin") %>% select(table, pair_id, family, imv) %>% pivot_wider(names_from = family, values_from = imv)
print(as.data.frame(w %>% filter(abs(cat) < .006, abs(cum) < .006) %>% group_by(pair_id) %>%
  summarise(n_tied = n(), adj = mean(abs(adj) > .01, na.rm = TRUE), seq = mean(abs(seq) > .01, na.rm = TRUE),
            pair = mean(abs(pair) > .01, na.rm = TRUE), other_excl = mean(abs(other_excl) > .01, na.rm = TRUE)) %>%
  mutate(across(adj:other_excl, ~ round(100 * .)))))
