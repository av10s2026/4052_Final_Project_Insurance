# run_all.R --------------------------------------------------------------
# Runs the whole analysis in order. From the project root:
#   Rscript run_all.R        (or source("run_all.R") in RStudio)
# All tables go to output/tables/, all figures to output/figures/.

scripts <- c("00_setup.R", "01_clean.R", "02_split.R", "03_eda_boxcox.R",
             "04_linear_regression.R", "05_gam.R", "06_random_forest.R",
             "07_compare.R", "08_repeated_splits.R")
for (s in scripts) {
  cat("\n##########", s, "##########\n")
  source(file.path("R", s), echo = FALSE)
}
writeLines(capture.output(sessionInfo()), file.path("output", "sessionInfo.txt"))
cat("\nDone.\n")

