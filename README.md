# STAT 4052 Final Project: Predicting Medical Insurance Charges

Regression of individual medical insurance charges (USD) on age, sex, BMI,
number of children, smoking status and US region, comparing three methods
on one held-out test set.

## How to run

Open the project folder in RStudio (or `cd` into it) and run:

```r
source("run_all.R")      # or, from a terminal: Rscript run_all.R
```

Packages: `MASS`, `mgcv`, `randomForest`, `ggplot2` (installed automatically
if missing). Seed: 4052. Runtime: about 1.5 minutes (most of it in 08_repeated_splits.R).

## Where things are

| Path | What it does |
|---|---|
| `data/insurance.csv` | Raw data (1,338 rows, 7 columns) |
| `R/00_setup.R` | Packages, seed, helper functions (metrics, smearing back-transform) |
| `R/01_clean.R` | Checks missing values, drops 1 exact duplicate row, makes factors, creates `obese` (BMI >= 30) |
| `R/02_split.R` | 80/20 train/test split, stratified by smoker |
| `R/03_eda_boxcox.R` | EDA plots and Box-Cox analysis (training set only) |
| `R/04_linear_regression.R` | **Method 1:** multiple linear regression; 4 specifications chosen by 10-fold CV |
| `R/05_gam.R` | **Method 2:** GAM with smooth age and smoker-specific smooth BMI; scale chosen by 10-fold CV |
| `R/06_random_forest.R` | **Method 3:** random forest (nonparametric); `mtry` tuned by OOB error |
| `R/07_compare.R` | Final test-set evaluation of all models (RMSE, MAE, R^2 in dollars) |
| `R/08_repeated_splits.R` | Supplementary robustness check: the three selected models refit and scored over 50 repeated stratified 80/20 splits |
| `output/tables/` | Every table as CSV/TXT |
| `output/figures/` | Every figure as PNG (fig1 to fig12) |

The test set is used only in `07_compare.R`. All selection and tuning
(linear model terms and response scale, GAM family and smoothness, forest
`mtry`) uses the training set only.

## Data source

Choi, M. (2018). *Medical Cost Personal Datasets* [Data set]. Kaggle.
https://www.kaggle.com/datasets/mirichoi0218/insurance. Originally from
Lantz, B. *Machine Learning with R*. Packt Publishing.
(Update this if the file was downloaded from a different Kaggle page.)

## AI use

R code and Final Report drafted with Claude (Anthropic) and reviewed by the group. Further details are in the AI disclosure segment.
