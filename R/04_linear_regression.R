# 04_linear_regression.R -------------------------------------------------
# Method 1: multiple linear regression (parametric).
# Four candidate specifications are compared with 10-fold cross-validation
# on the TRAINING set (RMSE in dollars), crossing:
#   response:  raw charges  vs  log(charges)   (Box-Cox lambda near 0)
#   terms:     additive     vs  with interactions (smoker x BMI, smoker x obese)
#              plus a quadratic age term.

train <- readRDS(file.path("data", "train.rds"))

f_add <- ~ age + sex + bmi + children + smoker + region
f_int <- ~ age + I(age^2) + sex + bmi + children + smoker + region + obese +
           smoker:bmi + smoker:obese

specs <- list(
  "Raw, additive"         = list(f = update(f_add, charges ~ .),      log = FALSE),
  "Log, additive"         = list(f = update(f_add, log(charges) ~ .), log = TRUE),
  "Raw, interactions"     = list(f = update(f_int, charges ~ .),      log = FALSE),
  "Log, interactions"     = list(f = update(f_int, log(charges) ~ .), log = TRUE)
)

# Log-scale models are back-transformed two ways:
#   "naive exp": exp(prediction), as in lecture (estimates the median)
#   "smearing":  exp(prediction) x Duan's smearing factor (estimates the mean)
set.seed(SEED)
folds <- sample(rep(1:10, length.out = nrow(train)))
cv_rows <- list()
for (nm in names(specs)) {
  s <- specs[[nm]]
  err <- list()
  for (k in 1:10) {
    fit <- lm(s$f, data = train[folds != k, ])
    y_k <- train$charges[folds == k]
    nd  <- train[folds == k, ]
    if (s$log) {
      err$smear <- c(err$smear, y_k - smear_predict(fit, nd))
      err$naive <- c(err$naive, y_k - exp(predict(fit, nd)))
    } else {
      err$raw <- c(err$raw, y_k - predict(fit, nd))
    }
  }
  for (b in names(err)) {
    label <- if (b == "raw") nm else paste0(nm, " (", ifelse(b == "smear", "smearing", "naive exp"), ")")
    cv_rows[[label]] <- data.frame(model = label, spec = nm,
                                   CV_RMSE = round(sqrt(mean(err[[b]]^2)), 0),
                                   CV_MAE  = round(mean(abs(err[[b]])), 0))
  }
}
cv_lm <- do.call(rbind, cv_rows); rownames(cv_lm) <- NULL
print(cv_lm)
write.csv(cv_lm, file.path(DIR_TAB, "lm_cv_selection.csv"), row.names = FALSE)

# Fit every specification on the full training set (07_compare.R uses the
# chosen raw and log interaction models for the transformed vs untransformed
# comparison).
lm_fits <- lapply(specs, function(s) lm(s$f, data = train))
best_name <- cv_lm$spec[which.min(cv_lm$CV_RMSE)]
cat("Selected linear model by CV RMSE:", best_name, "\n")

for (nm in c("Raw, interactions", "Log, interactions")) {
  cat("\n=====", nm, "=====\n")
  print(summary(lm_fits[[nm]]))
  co <- summary(lm_fits[[nm]])$coefficients
  write.csv(round(co, 4),
            file.path(DIR_TAB, paste0("lm_coef_", gsub("[ ,]+", "_", tolower(nm)), ".csv")))
}

# Residual diagnostics for the two interaction models
for (nm in c("Raw, interactions", "Log, interactions")) {
  fn <- paste0("fig5_lm_diagnostics_", ifelse(grepl("Log", nm), "log", "raw"), ".png")
  png(file.path(DIR_FIG, fn), width = 1600, height = 1400, res = 200)
  par(mfrow = c(2, 2)); plot(lm_fits[[nm]], main = nm); dev.off()
}

saveRDS(list(fits = lm_fits, specs = specs, best = best_name),
        file.path("output", "lm_models.rds"))
