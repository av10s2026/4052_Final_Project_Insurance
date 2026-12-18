# 05_gam.R ---------------------------------------------------------------
# Method 2: generalized additive model (semi-parametric smoother).
# Age and BMI enter as smooth functions; BMI gets a separate smooth for
# smokers and non-smokers (by = smoker), so the model can learn the BMI-30
# jump without us hand-coding an obesity indicator.
# Smoothness is tuned automatically by REML (training data only).
#
# Response scale is chosen by 10-fold CV on the TRAINING set, mirroring the
# linear-model choice in 04:
#   "Gaussian, identity": effects add up in dollars
#   "Gamma, log link"   : effects multiply (respects positivity and skew)

train <- readRDS(file.path("data", "train.rds"))

f_gam <- charges ~ smoker + sex + children + region + s(age) + s(bmi, by = smoker)
families <- list("Gaussian, identity" = gaussian(), "Gamma, log link" = Gamma(link = "log"))

set.seed(SEED)
folds <- sample(rep(1:10, length.out = nrow(train)))
cv_gam <- sapply(families, function(fam) {
  err <- unlist(lapply(1:10, function(k) {
    fit <- gam(f_gam, family = fam, data = train[folds != k, ], method = "REML")
    train$charges[folds == k] - predict(fit, train[folds == k, ], type = "response")
  }))
  c(CV_RMSE = sqrt(mean(err^2)), CV_MAE = mean(abs(err)))
})
cv_gam <- data.frame(model = colnames(cv_gam), round(t(cv_gam), 0), row.names = NULL)
print(cv_gam)
write.csv(cv_gam, file.path(DIR_TAB, "gam_cv_selection.csv"), row.names = FALSE)

gam_fits <- lapply(families, function(fam)
  gam(f_gam, family = fam, data = train, method = "REML"))
best_gam <- cv_gam$model[which.min(cv_gam$CV_RMSE)]
cat("Selected GAM by CV RMSE:", best_gam, "\n")
gam_fit <- gam_fits[[best_gam]]

print(summary(gam_fit))
capture.output(summary(gam_fit), file = file.path(DIR_TAB, "gam_summary.txt"))

# Smooth terms (in dollars if the Gaussian model is selected)
ylab <- if (best_gam == "Gaussian, identity") "Effect on charges ($)" else "Effect (log scale)"
png(file.path(DIR_FIG, "fig6_gam_smooths.png"), width = 2100, height = 750, res = 200)
par(mfrow = c(1, 3))
plot(gam_fit, select = 1, shade = TRUE, main = "s(age)",              ylab = ylab)
plot(gam_fit, select = 2, shade = TRUE, main = "s(bmi): non-smokers", ylab = ylab)
plot(gam_fit, select = 3, shade = TRUE, main = "s(bmi): smokers",     ylab = ylab)
dev.off()

png(file.path(DIR_FIG, "fig7_gam_check.png"), width = 1600, height = 1400, res = 200)
par(mfrow = c(2, 2)); gam.check(gam_fit); dev.off()

saveRDS(list(fits = gam_fits, best = best_gam), file.path("output", "gam_models.rds"))
