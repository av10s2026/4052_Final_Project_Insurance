# 02_split.R -------------------------------------------------------------
# 80/20 train/test split, stratified by smoker status.
# Smoking is by far the strongest predictor and only ~20% of people smoke,
# so stratifying keeps the smoker share the same in both sets.
# The test set is NOT touched again until 07_compare.R.

ins <- readRDS(file.path("data", "insurance_clean.rds"))

set.seed(SEED)
test_idx <- unlist(lapply(split(seq_len(nrow(ins)), ins$smoker), function(idx)
  sample(idx, size = round(0.2 * length(idx)))))

train <- ins[-test_idx, ]
test  <- ins[ test_idx, ]

saveRDS(train, file.path("data", "train.rds"))
saveRDS(test,  file.path("data", "test.rds"))

split_tab <- data.frame(
  set          = c("Training", "Test"),
  n            = c(nrow(train), nrow(test)),
  smoker_share = round(c(mean(train$smoker == "yes"), mean(test$smoker == "yes")), 3),
  mean_charges = round(c(mean(train$charges), mean(test$charges)), 0)
)
print(split_tab)
write.csv(split_tab, file.path(DIR_TAB, "split_summary.csv"), row.names = FALSE)
