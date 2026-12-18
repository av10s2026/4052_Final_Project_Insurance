# 07_compare.R -----------------------------------------------------------
# Final evaluation: every model is scored ONCE on the same held-out test set,
# with RMSE, MAE and R^2 on the dollar scale.

test <- readRDS(file.path("data", "test.rds"))
lm_obj  <- readRDS(file.path("output", "lm_models.rds"))
gam_obj <- readRDS(file.path("output", "gam_models.rds"))
rf_fit  <- readRDS(file.path("output", "rf_model.rds"))
preds <- c("age", "sex", "bmi", "children", "smoker", "region")

pred <- list(
  "MLR (raw charges, additive)"        = predict(lm_obj$fits[["Raw, additive"]], test),
  "MLR (raw charges, interactions)"    = predict(lm_obj$fits[["Raw, interactions"]], test),
  "MLR (log charges, interactions)"    = smear_predict(lm_obj$fits[["Log, interactions"]], test),
  "MLR (log charges, naive exp)"       = exp(predict(lm_obj$fits[["Log, interactions"]], test)),
  "GAM (dollar scale)"                 = predict(gam_obj$fits[["Gaussian, identity"]], test),
  "GAM (Gamma, log link)"              = predict(gam_obj$fits[["Gamma, log link"]], test, type = "response"),
  "Random forest"                      = predict(rf_fit, test[, preds])
)

res <- t(sapply(pred, metrics, actual = test$charges))
res <- data.frame(model = rownames(res), RMSE = round(res[, "RMSE"], 0),
                  MAE = round(res[, "MAE"], 0), R2 = round(res[, "R2"], 3), row.names = NULL)
cat("\n===== Test-set performance (n =", nrow(test), ") =====\n")
print(res)
write.csv(res, file.path(DIR_TAB, "test_performance.csv"), row.names = FALSE)

# Errors split by smoker status (where does each model go wrong?)
by_smk <- do.call(rbind, lapply(names(pred), function(nm) {
  do.call(rbind, lapply(c("no", "yes"), function(s) {
    i <- test$smoker == s
    data.frame(model = nm, smoker = s, n = sum(i),
               RMSE = round(sqrt(mean((test$charges[i] - pred[[nm]][i])^2)), 0),
               MAE  = round(mean(abs(test$charges[i] - pred[[nm]][i])), 0))
  }))
}))
print(by_smk)
write.csv(by_smk, file.path(DIR_TAB, "test_performance_by_smoker.csv"), row.names = FALSE)

# Predicted vs actual on the test set
keep <- c("MLR (raw charges, interactions)", "MLR (log charges, interactions)",
          "GAM (dollar scale)", "Random forest")
pa <- do.call(rbind, lapply(keep, function(nm)
  data.frame(model = nm, actual = test$charges, predicted = pred[[nm]], smoker = test$smoker)))
pa$model <- factor(pa$model, levels = keep)
p_pa <- ggplot(pa, aes(actual, predicted, colour = smoker)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  geom_point(alpha = 0.6, size = 1.2) + facet_wrap(~model, ncol = 2) +
  scale_colour_manual(values = c(no = "grey55", yes = "#c0392b")) +
  labs(x = "Actual charges ($)", y = "Predicted charges ($)", colour = "Smoker",
       title = "Predicted vs actual, test set")
save_fig(p_pa, "fig11_test_pred_vs_actual.png", w = 8, h = 6.5)

p_bar <- ggplot(res, aes(RMSE, reorder(model, -RMSE))) + geom_col(fill = "grey40") +
  geom_text(aes(label = format(RMSE, big.mark = ",")), hjust = -0.1, size = 3.5) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(x = "Test RMSE ($)", y = NULL, title = "Test-set RMSE by method (lower is better)")
save_fig(p_bar, "fig12_test_rmse.png", h = 3.5)
