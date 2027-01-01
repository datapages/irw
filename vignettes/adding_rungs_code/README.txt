Scripts behind vignettes/adding_rungs.qmd ("Adding Rungs to the Ladder").

These are the scripts as they were run, kept for reference. They are not a one-command
pipeline. They were run from a folder that holds them in code/ and reads
  ../poly-ladder/raw/<table>.rds   local copies of the IRW tables (see poly_ladder_prefetch.R)
  data/sib/<table>.rds             the second table of each pair in merge_pairs.csv
  pm/, pmet60.csv                  datasets and results of the 2024 Psychometrika paper
and poly_ladder_helpers.R from the folder above this one.

models.R, checks_lib.R, imv_items.R, omni_lib.R, word_lib.R, mix_lib.R, tree_lib.R
                      models, scoring and data preparation
offladder.R, offladder2.R
                      every model on every table and holdout, identification checks and
                      simulations (Sherlock array jobs)
subscale.R, merge.R, merge2.R
                      subscales taken apart, tables put together
simtree.R             simulation check of the IRTrees
corboth.R             style free to correlate with both other traits, 50 random tables
pmet.R                binary comparison on the datasets of the 2024 paper
bundle_vignette.R     gathers the results into adding_rungs_data/adding_rungs_results.rds
make_design_cartoon.py
                      draws the figure of the two item-mixing designs
all_tables.csv        candidate tables and their features
merge_pairs.csv       pairs of tables answered by the same people
