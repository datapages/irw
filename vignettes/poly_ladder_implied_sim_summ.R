suppressMessages({library(dplyr); library(tidyr)})
MIN_N <- 200; MIN_SIDE <- 25
coin <- function(a) vapply(a, function(v) { if (is.na(v)) return(NA_real_); if (v <= log(.5)) return(.5)
  uniroot(function(w) w*log(w)+(1-w)*log(1-w)-v, c(.5, 1-1e-13), tol=1e-12)$root }, 0)
imv <- function(a0, a1) { w0 <- coin(a0); w1 <- coin(a1); (w1-w0)/w0 }
rd <- function(dir) { r <- lapply(list.files(dir, "\\.rds$", full.names=TRUE), readRDS); list(items=bind_rows(lapply(r, `[[`, "items")), info=bind_rows(lapply(r, `[[`, "info"))) }
sim <- rd("poly_ladder_data/fits_implied_sim"); real <- rd("poly_ladder_data/fits_implied")
real$items$dgm <- "real"
it <- bind_rows(sim$items, real$items[, intersect(names(real$items), names(sim$items))])
p <- it %>% group_by(table, K, dgm, dich, cat, cum, adj, seq, pair, nI) %>%
  summarise(across(c(n, n1, ll_gpcm, ll_grm, lli_gpcm, lli_grm), sum), .groups="drop") %>%
  filter(n >= MIN_N, pmin(n1, n-n1) >= MIN_SIDE) %>%
  mutate(plugin = imv(ll_gpcm/n, ll_grm/n), int = imv(lli_gpcm/n, lli_grm/n),
         other = !cat & !cum & !adj & !seq & !pair)
f <- p %>% pivot_longer(c(cat, cum, adj, seq, pair, other), names_to="family", values_to="inf") %>% filter(inf) %>%
  group_by(table, K, dgm, family) %>% summarise(plugin = weighted.mean(plugin, n), int = weighted.mean(int, n), .groups="drop")
saveRDS(list(dich=p, fam=f, info=sim$info), "poly_ladder_data/implied_sim_summ.rds")
cat("tables in sim:", n_distinct(sim$items$table), "\n")
for (v in c("plugin", "int")) { cat("\n== GPCM -> GRM,", v, ": median x1000 | % > 0 | % > .01 | % < -.01 | n ==\n")
  print(as.data.frame(f %>% group_by(family = factor(family, c("cat","cum","adj","seq","pair","other")), dgm) %>%
    summarise(cell = sprintf("%6.1f %3.0f%% %3.0f%% %3.0f%% %3d", 1000*median(.data[[v]]), 100*mean(.data[[v]]>0), 100*mean(.data[[v]]>.01), 100*mean(.data[[v]] < -.01), n()), .groups="drop") %>%
    pivot_wider(names_from=dgm, values_from=cell)), right=FALSE) }
w <- f %>% filter(family=="adj") %>% select(table, K, dgm, int) %>% pivot_wider(names_from=dgm, values_from=int) %>% filter(!is.na(real), !is.na(gpcm), !is.na(grm))
cat("\nadjacent family, matched tables:", nrow(w), "\n")
cat("real closer to GRM-true value than to GPCM-true value:", round(100*mean(abs(w$real-w$grm) < abs(w$real-w$gpcm))), "%\n")
cat("real > sim under GPCM truth:", round(100*mean(w$real > w$gpcm)), "%;  real > sim under GRM truth:", round(100*mean(w$real > w$grm)), "%\n")
cat("spearman real~gpcm-true:", round(cor(w$real, w$gpcm, method="s"),2), " real~grm-true:", round(cor(w$real, w$grm, method="s"),2), "\n")
print(as.data.frame(w %>% group_by(Kg=cut(K, c(0,3,4,5,6,20))) %>% summarise(n=n(), real=round(1000*median(real),1), gpcm_true=round(1000*median(gpcm),1), grm_true=round(1000*median(grm),1))))
print(table(sim$info$dgm, conv_gpcm=sim$info$conv_gpcm)); print(table(sim$info$dgm, conv_grm=sim$info$conv_grm))
