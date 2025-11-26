########################################################
# 03_modeling.R
# Linear Modeling Script for Crime Rate Analysis Project
########################################################

# -----------------------------
# Load Required Libraries
# -----------------------------
required_pkgs <- c("tidyverse", "car", "MASS", "corrplot", "psych", "knitr")
for (pkg in required_pkgs) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
  library(pkg, character.only = TRUE)
}

source("scripts/helpers.R")

# -----------------------------
# Load Cleaned Data
# -----------------------------
data_clean <- read.csv("data/Processed/data_cleaned.csv")
eda_numeric <- read.csv("results/tables/Eda/eda_numeric_summary.csv")
cor_matrix <- read.csv("results/tables/Data_Cleaning/correlation_matrix_values.csv", check.names = FALSE)
pca_cor <- read.csv("results/tables/Eda/eda_pca_variable_correlations.csv")
imputation_summary <- read.csv("results/tables/Data_Cleaning/imputation_summary.csv")

# -----------------------------
# 1. Preliminary Variable Selection
# -----------------------------
prelim_vars <- c(
  "Province",
  "Population", "Density", "LowIncomeDecl_Perc", "MidIncomeDecl_Perc",
  "IncomeDecl_Med", "BuildHouse_Perc", "BuildApart_Perc", "PriceHouses_Med",
  "PassCars", "RegNewPassCars", "RegSecHandPassCars",
  "Households0Car_Perc", "Households1Car_Perc", "RoadsKm", "AccidentsPer100Km",
  "VictimsPer100Km", "Empl_Perc", "Unempl_Perc"
)

# Select variables safely
data_model <- data_clean %>% dplyr::select(any_of(c(prelim_vars, "CrimeRate")))

# Convert Province to factor
data_model$Province <- factor(data_model$Province)

# -----------------------------
# 2. Check Multicollinearity
# -----------------------------
lm_full <- lm(CrimeRate ~ ., data = data_model)
vif_values <- car::vif(lm_full)
save_table(as.data.frame(vif_values), "vif_values")

# Identify high VIF (>5)
high_vif <- names(vif_values[vif_values > 5])
cat("Variables with high VIF:\n", paste(high_vif, collapse = ", "), "\n")

# -----------------------------
# 3. Stepwise Model Selection
# -----------------------------
lm_null <- lm(CrimeRate ~ 1, data = data_model)

lm_step <- stepAIC(lm_null, scope = list(lower = lm_null, upper = lm_full),
                   direction = "both", trace = TRUE)

# Save summary
lm_summary <- summary(lm_step)
save_table(as.data.frame(lm_summary$coefficients), "lm_stepwise_coefficients")

# -----------------------------
# 4. Residual Diagnostics
# -----------------------------
save_plot(expression(plot(lm_step$fitted.values, lm_step$residuals,
                          xlab = "Fitted values", ylab = "Residuals",
                          main = "Residuals vs Fitted", pch = 19, col = "darkgreen")),
          "residuals_vs_fitted.png")

save_plot(expression(hist(lm_step$residuals, breaks = 30, col = "lightblue",
                          main = "Histogram of Residuals", xlab = "Residuals")),
          "residuals_hist.png")

save_plot(expression({qqnorm(lm_step$residuals); qqline(lm_step$residuals, col = "red")}),
          "residuals_qq.png")

# Homoscedasticity test
bptest_result <- car::ncvTest(lm_step)
save_table(as.data.frame(bptest_result), "heteroscedasticity_test")

# -----------------------------
# 5. Transformation Suggestion
# -----------------------------
if (shapiro.test(lm_step$residuals)$p.value < 0.05) {
  cat("Residuals are non-normal. Consider log-transforming CrimeRate.\n")
}

# -----------------------------
# 6. Save Final Model
# -----------------------------
if (!dir.exists("results/models")) dir.create("results/models", recursive = TRUE)
saveRDS(lm_step, "results/models/lm_stepwise_model.rds")
cat("✅ Linear model saved to results/models/lm_stepwise_model.rds\n")


# -----------------------------
# Correlation heatmap
# -----------------------------
library(corrplot)

# Select only numeric predictors (excluding Province)
numeric_vars <- data_model %>% 
  dplyr::select(-Province, -CrimeRate)

# Compute correlation matrix
cor_mat <- cor(numeric_vars, use = "pairwise.complete.obs")

# Plot heatmap
png("results/figures/correlation_heatmap.png", width = 6, height = 6, units = "in", res = 300)
corrplot(cor_mat, method = "color", type = "upper",
         tl.col = "black", tl.cex = 0.8,
         addCoef.col = "black", number.cex = 0.7,
         title = "Correlation Heatmap of Predictors",
         mar = c(0,0,1,0))
dev.off()

# -----------------------------
# 7. Concluding Comments
# -----------------------------
cat("✅ Modeling complete. Stepwise linear model, residual diagnostics, and VIF tables saved.\n")
