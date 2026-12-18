# 03_eda_boxcox.R --------------------------------------------------------
# Exploratory plots and the Box-Cox check. Uses the TRAINING set only.

train <- readRDS(file.path("data", "train.rds"))

# Summary statistics table
num <- train[, c("age", "bmi", "children", "charges")]
eda_tab <- data.frame(variable = names(num),
                      mean = sapply(num, mean), sd = sapply(num, sd),
                      min = sapply(num, min), median = sapply(num, median),
                      max = sapply(num, max))
eda_tab[, -1] <- round(eda_tab[, -1], 2)
write.csv(eda_tab, file.path(DIR_TAB, "eda_summary_train.csv"), row.names = FALSE)

skew <- function(x) mean((x - mean(x))^3) / sd(x)^3
cat(sprintf("Skewness of charges: %.2f | of log(charges): %.2f\n",
            skew(train$charges), skew(log(train$charges))))

# Fig 1: distribution of charges, raw vs log
d_long <- rbind(data.frame(scale = "charges ($)",  value = train$charges),
                data.frame(scale = "log(charges)", value = log(train$charges)))
p1 <- ggplot(d_long, aes(value)) +
  geom_histogram(bins = 40, fill = "grey40", colour = "white") +
  facet_wrap(~scale, scales = "free") +
  labs(x = NULL, y = "Count", title = "Distribution of the response (training set)")
save_fig(p1, "fig1_charges_hist.png", h = 3.5)

# Fig 2: charges vs BMI coloured by smoker (shows the BMI-30 jump for smokers)
p2 <- ggplot(train, aes(bmi, charges, colour = smoker)) +
  geom_point(alpha = 0.6, size = 1.4) +
  geom_vline(xintercept = 30, linetype = "dashed") +
  scale_colour_manual(values = c(no = "grey55", yes = "#c0392b")) +
  labs(x = "BMI", y = "Charges ($)", colour = "Smoker",
       title = "Charges vs BMI: smoking and obesity interact")
save_fig(p2, "fig2_charges_bmi_smoker.png")

# Fig 3: charges vs age coloured by smoker
p3 <- ggplot(train, aes(age, charges, colour = smoker)) +
  geom_point(alpha = 0.6, size = 1.4) +
  scale_colour_manual(values = c(no = "grey55", yes = "#c0392b")) +
  labs(x = "Age", y = "Charges ($)", colour = "Smoker",
       title = "Charges vs age: three bands of cost")
save_fig(p3, "fig3_charges_age_smoker.png")

# Box-Cox on the additive linear model (all predictors, no interactions)
png(file.path(DIR_FIG, "fig4_boxcox.png"), width = 1400, height = 900, res = 200)
bc <- boxcox(lm(charges ~ age + sex + bmi + children + smoker + region, data = train),
             lambda = seq(-1, 1, by = 0.01))
title("Box-Cox profile log-likelihood (training set)")
dev.off()
lambda_hat <- bc$x[which.max(bc$y)]
ci <- range(bc$x[bc$y > max(bc$y) - qchisq(0.95, 1) / 2])
cat(sprintf("Box-Cox lambda-hat = %.2f, 95%% CI [%.2f, %.2f]\n", lambda_hat, ci[1], ci[2]))
write.csv(data.frame(lambda_hat = lambda_hat, ci_low = ci[1], ci_high = ci[2]),
          file.path(DIR_TAB, "boxcox_lambda.csv"), row.names = FALSE)
