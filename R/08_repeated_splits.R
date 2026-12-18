# 08_repeated_splits.R ---------------------------------------------------
# Robustness check for the method comparison (report: Limitation 2).
# The single test set has only 55 smokers, so differences of a few hundred
# dollars between methods could be luck of the split. Here we repeat the
# whole 80/20 stratified split R times with different seeds. For each split,
# the three selected models are refit on that split's training part with the
# specifications chosen in 04-06 (MLR terms, Gaussian GAM, mtry = 3), and
# scored on that split's test part. This is a supplementary analysis; the
# main results remain the single pre-registered split in 07_compare.R.

ins   <- readRDS(file.path("data", "insurance_clean.rds"))
preds <- c("age", "sex", "bmi", "children", "smoker", "region")
R     <- 50

f_mlr <- charges ~ age + I(age^2) + sex + bmi + children + smoker + region + obese +
                   smoker:bmi + smoker:obese
f_gam <- charges ~ smoker + sex + children + region + s(age) + s(bmi, by = smoker)

one_split <- function(r) {
  set.seed(SEED + r)
  te_idx <- unlist(lapply(split(seq_len(nrow(ins)), ins$smoker), function(idx)
    sample(idx, size = round(0.2 * length(idx)))))
  tr <- ins[-te_idx, ]; te <- ins[te_idx, ]
  p <- list(
    MLR = predict(lm(f_mlr, data = tr), te),
    GAM = predict(gam(f_gam, data = tr, method = "REML"), te),
    RF  = predict(randomForest(x = tr[, preds], y = tr$charges, ntree = 500, mtry = 3),
                  te[, preds])
  )
  sapply(p, function(pr) sqrt(mean((te$charges - pr)^2)))
}

rmse <- t(sapply(1:R, one_split))   # R x 3 matrix of test RMSEs

rep_tab <- data.frame(
  model      = colnames(rmse),
  mean_RMSE  = round(colMeans(rmse), 0),
  sd_RMSE    = round(apply(rmse, 2, sd), 0),
  min_RMSE   = round(apply(rmse, 2, min), 0),
  max_RMSE   = round(apply(rmse, 2, max), 0),
  times_best = as.integer(table(factor(colnames(rmse)[apply(rmse, 1, which.min)],
                                       levels = colnames(rmse)))),
  row.names  = NULL
)
cat("\n===== Test RMSE over", R, "repeated stratified 80/20 splits =====\n")
print(rep_tab)
write.csv(rep_tab, file.path(DIR_TAB, "repeated_splits_summary.csv"), row.names = FALSE)
write.csv(data.frame(split = 1:R, round(rmse, 0)),
          file.path(DIR_TAB, "repeated_splits_all.csv"), row.names = FALSE)

# Paired differences (same split, so split-to-split noise cancels)
d <- data.frame(comparison = c("GAM - MLR", "RF - MLR", "RF - GAM"),
                mean_diff = c(mean(rmse[, "GAM"] - rmse[, "MLR"]),
                              mean(rmse[, "RF"]  - rmse[, "MLR"]),
                              mean(rmse[, "RF"]  - rmse[, "GAM"])),
                sd_diff   = c(sd(rmse[, "GAM"] - rmse[, "MLR"]),
                              sd(rmse[, "RF"]  - rmse[, "MLR"]),
                              sd(rmse[, "RF"]  - rmse[, "GAM"])))
d[, -1] <- round(d[, -1], 0)
print(d)
write.csv(d, file.path(DIR_TAB, "repeated_splits_paired_diff.csv"), row.names = FALSE)

long <- data.frame(model = factor(rep(colnames(rmse), each = R), levels = colnames(rmse)),
                   RMSE = as.vector(rmse))
p_rep <- ggplot(long, aes(model, RMSE)) +
  geom_boxplot(width = 0.5, outlier.shape = NA, fill = "grey90") +
  geom_jitter(width = 0.1, alpha = 0.5, size = 1.2) +
  labs(x = NULL, y = "Test RMSE ($)",
       title = paste0("Test RMSE over ", R, " repeated stratified 80/20 splits"))
save_fig(p_rep, "fig13_repeated_splits.png", w = 6, h = 4)
