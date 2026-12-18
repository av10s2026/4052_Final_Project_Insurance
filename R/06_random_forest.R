# 06_random_forest.R -----------------------------------------------------
# Method 3: random forest (nonparametric).
# Uses the six original predictors (no hand-made obesity indicator).
# mtry is tuned on the TRAINING set with out-of-bag (OOB) error, which is
# computed only from training observations left out of each bootstrap tree.

train <- readRDS(file.path("data", "train.rds"))
preds <- c("age", "sex", "bmi", "children", "smoker", "region")
NTREE <- 500

set.seed(SEED)
oob <- sapply(1:length(preds), function(m) {
  rf <- randomForest(x = train[, preds], y = train$charges, ntree = NTREE, mtry = m)
  sqrt(tail(rf$mse, 1))
})
tune_tab <- data.frame(mtry = 1:length(preds), OOB_RMSE = round(oob, 0))
print(tune_tab)
write.csv(tune_tab, file.path(DIR_TAB, "rf_mtry_tuning.csv"), row.names = FALSE)
best_mtry <- tune_tab$mtry[which.min(tune_tab$OOB_RMSE)]
cat("Selected mtry:", best_mtry, "\n")

p_tune <- ggplot(tune_tab, aes(mtry, OOB_RMSE)) + geom_line() + geom_point(size = 2) +
  labs(x = "mtry (predictors tried at each split)", y = "OOB RMSE ($)",
       title = "Random forest tuning (training set, OOB)")
save_fig(p_tune, "fig8_rf_tuning.png", h = 3.5)

set.seed(SEED)
rf_fit <- randomForest(x = train[, preds], y = train$charges, ntree = NTREE,
                       mtry = best_mtry, importance = TRUE)
print(rf_fit)

# Variable importance.
# Main measure (as in Lecture 27): total decrease in training RSS from splits
# on each predictor, averaged over trees (randomForest's IncNodePurity).
# Supplementary: permutation importance (%IncMSE), the increase in OOB MSE
# when a predictor's values are shuffled; unlike the RSS measure it can be
# negative for a pure-noise predictor.
im  <- importance(rf_fit)
imp <- data.frame(variable     = rownames(im),
                  rss_decrease = im[, "IncNodePurity"],
                  rss_share_pct = 100 * im[, "IncNodePurity"] / sum(im[, "IncNodePurity"]),
                  perm_pct_inc_mse = im[, "%IncMSE"])
imp <- imp[order(imp$rss_decrease), ]
imp$variable <- factor(imp$variable, levels = imp$variable)
print(transform(imp, rss_decrease = signif(rss_decrease, 3),
                rss_share_pct = round(rss_share_pct, 1),
                perm_pct_inc_mse = round(perm_pct_inc_mse, 1)), row.names = FALSE)
write.csv(imp, file.path(DIR_TAB, "rf_importance.csv"), row.names = FALSE)
p_imp <- ggplot(imp, aes(rss_share_pct, variable)) + geom_col(fill = "grey40") +
  labs(x = "Share of total RSS decrease from splits (%)", y = NULL,
       title = "Random forest variable importance (RSS decrease)")
save_fig(p_imp, "fig9_rf_importance.png", h = 3.5)

# Partial dependence of charges on BMI, separately for smokers and non-smokers.
# For each BMI value on a grid: set every person's BMI to that value (keeping
# their other predictors as observed), predict with the forest, and average.
# This traces the forest's average prediction as BMI alone changes.
pd_bmi <- do.call(rbind, lapply(c("no", "yes"), function(s) {
  grid <- seq(16, 50, by = 0.5)
  d <- train[train$smoker == s, preds]
  data.frame(smoker = s, bmi = grid,
             charges = sapply(grid, function(b) { d$bmi <- b; mean(predict(rf_fit, d)) }))
}))
p_pd <- ggplot(pd_bmi, aes(bmi, charges, colour = smoker)) + geom_line(linewidth = 1) +
  geom_vline(xintercept = 30, linetype = "dashed") +
  scale_colour_manual(values = c(no = "grey55", yes = "#c0392b")) +
  labs(x = "BMI", y = "Average predicted charges ($)", colour = "Smoker",
       title = "Random forest partial dependence on BMI")
save_fig(p_pd, "fig10_rf_partial_bmi.png")

saveRDS(rf_fit, file.path("output", "rf_model.rds"))
