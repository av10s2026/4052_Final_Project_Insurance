# 01_clean.R -------------------------------------------------------------
# Read the raw data, check it, and apply the (small) preprocessing steps.

raw <- read.csv(file.path("data", "insurance.csv"))
cat("Raw data:", nrow(raw), "rows x", ncol(raw), "columns\n")
cat("Missing values:", sum(is.na(raw)), "\n")

# One row is an exact duplicate (identical on all 7 columns, charges to the
# cent). Two different people matching exactly is implausible, so we treat it
# as a data-entry duplicate and keep one copy.
dup <- duplicated(raw)
cat("Exact duplicate rows removed:", sum(dup), "\n")
print(raw[duplicated(raw) | duplicated(raw, fromLast = TRUE), ])

ins <- raw[!dup, ]

# Categorical predictors as factors (reference levels: female, no, northeast)
ins$sex    <- factor(ins$sex,    levels = c("female", "male"))
ins$smoker <- factor(ins$smoker, levels = c("no", "yes"))
ins$region <- factor(ins$region)

# New variable: obesity indicator (BMI >= 30, the standard clinical cut-off).
# Used only in the linear model, where the EDA shows a jump in charges for
# obese smokers at BMI 30. The GAM and random forest see raw BMI and can
# find the threshold themselves.
ins$obese <- factor(ifelse(ins$bmi >= 30, "yes", "no"), levels = c("no", "yes"))

saveRDS(ins, file.path("data", "insurance_clean.rds"))
cat("Clean data:", nrow(ins), "rows\n")
