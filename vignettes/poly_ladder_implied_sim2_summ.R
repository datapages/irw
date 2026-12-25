# poly_ladder_implied_sim2_summ.R
#
# Summary of poly_ladder_implied_sim2.R (queue item 5): data generated from the
# sequential and the nominal model, all four models refit, scored on the same
# dichotomization families as poly_ladder_implied.R. Real-data results from
# fits_implied/ on the same tables are stacked alongside (dgm = "real").
# Same pooling rules as poly_ladder_implied_sim_summ.R (MIN_N, MIN_SIDE).
# Writes poly_ladder_data/implied_sim2_summ.rds (dich, fam, info) and prints the tables.
suppressMessages({library(dplyr); library(tidyr)})
MIN_N <- 200; MIN_SIDE <- 25
MODS <- c("gpcm", "grm", "sequential", "nominal")
PAIRS <- list(c("gpcm", "grm"), c("gpcm", "sequential"), c("gpcm", "nominal"), c("grm", "sequential"), c("grm", "nominal"), c("sequential", "nominal"))
coin <- function(a) vapply(a, function(v) { if (is.na(v)) return(NA_real_); if (v <= log(.5)) return(.5)
  uniroot(function(w) w*log(w)+(1-w)*log(1-w)-v, c(.5, 1-1e-13), tol=1e-12)$root }, 0)
imv <- function(a0, a1) { w0 <- coin(a0); w1 <- coin(a1); (w1-w0)/w0 }
rd <- function(dir) { r <- lapply(list.files(dir, "\\.rds$", full.names=TRUE), readRDS); list(items=bind_rows(lapply(r, `[[`, "items")), info=bind_rows(lapply(r, `[[`, "info"))) }
sim <- rd("poly_ladder_data/fits_implied_sim2"); real <- rd("poly_ladder_data/fits_implied")
real$items$dgm <- "real"; real$items <- real$items[real$items$table %in% sim$items$table, ]
it <- bind_rows(sim$items, real$items[, intersect(names(real$items), names(sim$items))])
llc <- c(paste0("ll_", MODS), paste0("lli_", MODS))
p <- it %>% group_by(table, K, dgm, dich, cat, cum, adj, seq, pair, nI) %>%
  summarise(across(all_of(c("n", "n1", llc)), sum), .groups="drop") %>%
  filter(n >= MIN_N, pmin(n1, n-n1) >= MIN_SIDE) %>% mutate(other = !cat & !cum & !adj & !seq & !pair)
for (pr in PAIRS) for (v in c("ll", "lli"))
  p[[paste0(v, "__", pr[1], "__", pr[2])]] <- imv(p[[paste0(v, "_", pr[1])]]/p$n, p[[paste0(v, "_", pr[2])]]/p$n)
ic <- grep("__", names(p), value = TRUE)
f <- p %>% pivot_longer(c(cat, cum, adj, seq, pair, other), names_to="family", values_to="inf") %>% filter(inf) %>%
  group_by(table, K, dgm, family) %>% summarise(across(all_of(ic), ~ weighted.mean(.x, n)), .groups="drop") %>%
  pivot_longer(all_of(ic), names_to = c("theta", "base", "enh"), names_sep = "__", values_to = "imv") %>%
  mutate(theta = c(ll = "plugin", lli = "int")[theta], family = factor(family, c("cat","cum","adj","seq","pair","other")))
saveRDS(list(dich=p, fam=f, info=sim$info), "poly_ladder_data/implied_sim2_summ.rds")
cat("tables in sim2:", n_distinct(sim$items$table), "| table x generating-model runs:", nrow(sim$info), "\n")
print(table(dgm = sim$info$dgm))
cat("generating fit not converged:", sum(!sim$info$gen_converged), "| runs with an nlminb refit:", sum(sim$info$n_nlminb > 0), "\n")
print(sim$info %>% group_by(dgm) %>% summarise(across(starts_with("conv_"), ~ round(mean(.x), 3)), cpu_h = round(sum(secs)/3600, 2)))
for (th in c("int", "plugin")) {
  cat("\n==", th, "theta: median IMV x1000 (% of tables > 0), base -> enhanced, by family and generating model ==\n")
  print(as.data.frame(f %>% filter(theta == th) %>% group_by(pair = paste(base, "->", enh), family, dgm) %>%
    summarise(cell = sprintf("%6.1f (%3.0f%%)", 1000*median(imv, na.rm=TRUE), 100*mean(imv > 0, na.rm=TRUE)), .groups="drop") %>%
    pivot_wider(names_from=dgm, values_from=cell) %>% arrange(pair, family)), right=FALSE, row.names=FALSE) }
# home-field: each model against the mean of the other three, on "its own" family
cat("\n== n tables per family and generating model ==\n")
print(as.data.frame(f %>% filter(theta == "int", base == "gpcm", enh == "grm") %>% count(family, dgm) %>% pivot_wider(names_from = dgm, values_from = n)), row.names = FALSE)
