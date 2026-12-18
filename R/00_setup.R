# 00_setup.R -------------------------------------------------------------
# Packages, paths, seed, and helper functions shared by every script.
# Run from the project root (the folder that contains R/, data/, output/).

pkgs <- c("MASS", "mgcv", "randomForest", "ggplot2")
missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing) > 0) install.packages(missing)

suppressPackageStartupMessages({
  library(MASS)          # boxcox()
  library(mgcv)          # gam()
  library(randomForest)  # randomForest()
  library(ggplot2)
})

SEED    <- 4052
DIR_FIG <- file.path("output", "figures")
DIR_TAB <- file.path("output", "tables")
dir.create(DIR_FIG, recursive = TRUE, showWarnings = FALSE)
dir.create(DIR_TAB, recursive = TRUE, showWarnings = FALSE)

theme_set(theme_minimal(base_size = 12))

# Test-set metrics, always on the original dollar scale
metrics <- function(actual, pred) {
  c(RMSE = sqrt(mean((actual - pred)^2)),
    MAE  = mean(abs(actual - pred)),
    R2   = 1 - sum((actual - pred)^2) / sum((actual - mean(actual))^2))
}

# Back-transform predictions from a log-scale linear model to dollars.
# exp(fitted) estimates the median, not the mean, so we multiply by
# Duan's (1983) smearing factor = mean(exp(training residuals)).
smear_predict <- function(fit, newdata) {
  smear <- mean(exp(residuals(fit)))
  exp(predict(fit, newdata = newdata)) * smear
}

save_fig <- function(plot, name, w = 7, h = 4.5) {
  ggsave(file.path(DIR_FIG, name), plot, width = w, height = h, dpi = 200)
}
