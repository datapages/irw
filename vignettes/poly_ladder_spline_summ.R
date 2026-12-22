# poly_ladder_spline_summ.R
#
# Summary of poly_ladder_spline.R (queue item 4): the binomial model with a
# monotone spline link on every current-pass table.
# Writes poly_ladder_data/spline_summ.rds (res, pairs, base_fits stacked) and prints the tables.
suppressMessages(library(dplyr))
r <- lapply(list.files("poly_ladder_data/fits_spline", "\\.rds$", full.names = TRUE), readRDS)
res <- bind_rows(lapply(r, `[[`, "res")); pairs <- bind_rows(lapply(r, `[[`, "pairs")); base <- bind_rows(lapply(r, `[[`, "base_fits"))
saveRDS(list(res = res, pairs = pairs, base_fits = base), "poly_ladder_data/spline_summ.rds")
q <- function(v) sprintf("median %7.4f | IQR %7.4f to %7.4f | %% > 0: %3.0f | n %d", median(v, na.rm = TRUE),
                         quantile(v, .25, na.rm = TRUE), quantile(v, .75, na.rm = TRUE), 100 * mean(v > 0, na.rm = TRUE), sum(!is.na(v)))
cat("tables:", nrow(res), "| items fit:", sum(res$n_items), "| items failed:", sum(res$n_item_fail),
    "| tables with a failed item:", sum(res$n_item_fail > 0), "\n")
cat("tables scoring fewer cells than the main run:", sum(res$n_scored < res$n_scored_main, na.rm = TRUE), "\n")
cat("spline seconds, total:", round(sum(res$secs)), "| base refit hours:", round(sum(base$secs, na.rm = TRUE) / 3600, 1), "\n")
cat("base fits: errors", sum(!is.na(base$error)), "| not converged by model:\n"); print(table(base$model, converged = base$converged, useNA = "ifany"))
cat("\n== spline vs binomial 2PL ==\nomega_t:", q(res$imv_t), "\nomega_c:", q(res$imv_c), "\n")
cat("== spline vs PCM ==\nomega_t:", q(res$imv_t_pcm), "\nomega_c:", q(res$imv_c_pcm), "\n")
for (b in unique(pairs$base)) for (e in unique(pairs$enh[pairs$base == b])) {
  p <- pairs[pairs$base == b & pairs$enh == e, ]
  cat("==", b, "->", e, "==\nomega_t:", q(p$imv_t), "\nomega_c:", q(p$imv_c), "\n") }
cat("\n== spline vs binomial 2PL by K (omega_t) ==\n")
print(as.data.frame(res %>% group_by(K = pmin(K, 8)) %>%
  summarise(n = n(), median = round(median(imv_t, na.rm = TRUE), 4), q25 = round(quantile(imv_t, .25, na.rm = TRUE), 4),
            q75 = round(quantile(imv_t, .75, na.rm = TRUE), 4), pct_pos = round(100 * mean(imv_t > 0, na.rm = TRUE)),
            median_c = round(median(imv_c, na.rm = TRUE), 4), edf_per_item = round(median(edf / n_items), 2))), row.names = FALSE)
g <- pairs[pairs$base == "binom_2pl" & pairs$enh == "gpcm", c("table", "imv_t")]; names(g)[2] <- "gpcm_t"
m <- merge(res[, c("table", "K", "imv_t")], g)
cat("\nspline beats the GPCM's gain over the binomial 2PL (omega_t) in", round(100 * mean(m$imv_t > m$gpcm_t, na.rm = TRUE)), "% of", nrow(m), "tables\n")
cat("Spearman, spline gain vs GPCM gain over the binomial 2PL:", round(cor(m$imv_t, m$gpcm_t, method = "s", use = "complete"), 2), "\n")
