# poly_ladder_false_disorder_summ.R
# Summary of poly_ladder_false_disorder.R: the false-disorder rate (items classed
# "disordered" by the nominal model in data simulated from the fitted GRM, where
# the categories are ordered by construction), by K and by the item's least-used
# category share, beside the real-data disordered share of the same items
# (fits_order/) and the real least-used share (catshare.csv).
#   Rscript poly_ladder_false_disorder_summ.R  -> poly_ladder_data/false_disorder_summ.rds
suppressMessages(library(dplyr))
rd <- function(dir) lapply(list.files(dir, "\\.rds$", full.names = TRUE), readRDS)
fd <- rd("poly_ladder_data/fits_false_disorder")
sim <- bind_rows(lapply(fd, `[[`, "items"))
tabs <- unique(sim$table)
real <- bind_rows(lapply(file.path("poly_ladder_data/fits_order", paste0(tabs, ".rds")), function(f) readRDS(f)$items)) %>%
  select(table, item, real_class = class)
cs <- read.csv("poly_ladder_data/catshare.csv") %>% select(table, item, real_min_share = min_share)
sim <- sim %>% left_join(real, by = c("table", "item")) %>% left_join(cs, by = c("table", "item"))
cl <- sim %>% filter(!is.na(class))
cat("tables", n_distinct(sim$table), " items", nrow(distinct(sim, table, item)), " item x rep rows", nrow(sim),
    " unclassed (item lost a category in the simulated data, or fit failed)", sum(is.na(sim$class)), "\n")
cat("nominal fits not converged (table x rep):", sum(!distinct(sim, table, rep, nom_converged)$nom_converged, na.rm = TRUE), "of", nrow(distinct(sim, table, rep)),
    "; nlminb fallbacks:", sum(distinct(sim, table, rep, nom_optimizer)$nom_optimizer == "nlminb", na.rm = TRUE), "\n")
cat("generating GRM slope negative (truth = reversed):", sum(distinct(sim, table, item, truth)$truth == "reversed"), "items\n")
rate <- function(d) d %>% summarise(tables = n_distinct(table), items = n_distinct(paste(table, item)), n = n(),
  false_disordered = mean(class == "disordered"), sim_ordered = mean(class == "ordered"), sim_reversed = mean(class == "reversed"),
  truth_recovered = mean(class == truth), real_disordered = mean(real_class[rep == 1] == "disordered", na.rm = TRUE), .groups = "drop")
overall <- rate(cl)
byK <- rate(cl %>% group_by(K))
brk <- c(0, .01, .02, .05, .10, .20, 1)
byShare <- rate(cl %>% filter(K >= 3) %>% group_by(sim_min_share = cut(min_share, brk, include.lowest = TRUE)))
byKShare <- rate(cl %>% filter(K %in% c(4, 5, 7)) %>% group_by(K, sim_min_share = cut(min_share, c(0, .02, .05, .10, 1), include.lowest = TRUE)))
byN <- rate(cl %>% filter(K >= 3) %>% group_by(N = cut(N, c(0, 300, 1000, 3000, 5000), include.lowest = TRUE)))
# per item: share of the 5 replications classed disordered, against the real class
item <- cl %>% group_by(table, item, K, N, real_class, real_min_share, truth) %>%
  summarise(reps = n(), p_dis = mean(class == "disordered"), min_share = mean(min_share), .groups = "drop")
byReal <- item %>% filter(K >= 3, !is.na(real_class)) %>% group_by(real_class) %>%
  summarise(items = n(), mean_false_rate = mean(p_dis), never = mean(p_dis == 0), always = mean(p_dis == 1), .groups = "drop")
tab <- cl %>% group_by(table, K, N) %>% summarise(false_disordered = mean(class == "disordered"),
  real_disordered = mean(real_class[rep == 1] == "disordered", na.rm = TRUE), .groups = "drop")
# logistic regression of false disorder on K, log least-used share, log N (K >= 3), table-clustered SEs by resampling tables
m <- glm(I(class == "disordered") ~ factor(K) + log(pmax(min_share, 1e-4)) + log(N), binomial, data = cl %>% filter(K >= 3, K <= 7))
saveRDS(list(rows = sim, overall = overall, byK = byK, byShare = byShare, byKShare = byKShare, byN = byN, byReal = byReal,
             item = item, table = tab, glm_coef = coef(summary(m))), "poly_ladder_data/false_disorder_summ.rds")
pr <- function(x, ttl) { cat("\n==", ttl, "==\n"); print(as.data.frame(x %>% mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE) }
pr(overall, "overall"); pr(byK, "by K"); pr(byShare, "by least-used category share in the simulated data (K >= 3)")
pr(byKShare, "by K x least-used share"); pr(byN, "by N (K >= 3)"); pr(byReal, "per item: false-disorder rate over 5 reps, by the item's real-data class (K >= 3)")
cat("\n== table level (K >= 3): cor(false rate, real disordered share) ==\n"); t3 <- tab %>% filter(K >= 3)
cat("pearson", round(cor(t3$false_disordered, t3$real_disordered, use = "c"), 2), " spearman", round(cor(t3$false_disordered, t3$real_disordered, use = "c", method = "s"), 2),
    "; tables where real share > false rate:", round(mean(t3$real_disordered > t3$false_disordered, na.rm = TRUE), 2),
    "; median real", round(median(t3$real_disordered, na.rm = TRUE), 3), " median false", round(median(t3$false_disordered), 3), "\n")
cat("\n== logistic regression, false disorder (K 3-7) ==\n"); print(round(coef(summary(m)), 3))
