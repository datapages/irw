# poly_ladder_implied_cbi.R
#
# One table, CBI_Rodriguez_2021 (the empirical example of Domingue, Kanopka,
# Ulitzsch & Zhang, 2025, Behaviormetrika), through poly_ladder_implied.R's
# code with the PCM added, so the paper's GRM-vs-PCM comparison lines up.
# Same 80/20 holdout as the main pass. Writes to its own folder so the
# 200-table summary (implied_summ.rds) is unchanged.
#   Rscript poly_ladder_implied_cbi.R
IMPLIED_LIB_ONLY <- TRUE
source("poly_ladder_implied.R")
OUT <- "poly_ladder_data/fits_implied_cbi"; dir.create(OUT, showWarnings = FALSE)
MODELS <- c(MODELS, list(pcm = function(tr) fit_std(tr, "Rasch")))
tab <- Sys.getenv("ONLY", "CBI_Rodriguez_2021")
f <- file.path(OUT, paste0(tab, ".rds"))
if (!file.exists(f)) saveRDS(one(tab), f)
r <- readRDS(f); print(r$info)
