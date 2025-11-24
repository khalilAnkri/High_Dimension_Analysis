########################################################
# visualize_model.R
# Visualizing the Stepwise Linear Model (.rds)
########################################################

# -----------------------------
# Load Required Libraries
# -----------------------------
required_pkgs <- c("tidyverse", "ggplot2", "car")
for (pkg in required_pkgs) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
  library(pkg, character.only = TRUE)
}

source("scripts/helpers.R")

# -----------------------------
# 1. Load Model
# -----------------------------
model_path <- "results/models/lm_stepwise_model.rds"

if (!file.exists(model_path)) {
  stop("Model file not found. Check results/models folder.")
}

model <- readRDS(model_path)
cat("✅ Loaded model from", model_path, "\n\n")

# -----------------------------
# 2. Print Basic Model Info
# -----------------------------
cat("=========== MODEL SUMMARY ===========\n")
print(summary(model))

cat("\n=========== MODEL FORMULA ===========\n")
print(formula(model))

cat("\n=========== COEFFICIENTS ===========\n")
print(coef(model))

# -----------------------------
# 3. Save Model Summary Table
# -----------------------------
model_summary_df <- as.data.frame(summary(model)$coefficients)
save_table(model_summary_df, "model_coefficients")

# -----------------------------
# 4. Diagnostic Plots
# -----------------------------
# Residuals vs Fitted
save_plot(
  expression({
    plot(model$fitted.values, model$residuals,
         pch = 19, xlab = "Fitted values", ylab = "Residuals",
         main = "Residuals vs Fitted")
    abline(h = 0, col = "red", lwd = 2)
  }),
  "model_residuals_vs_fitted.png"
)

# Histogram of residuals
save_plot(
  expression({
    hist(model$residuals, breaks = 30, main = "Histogram of Residuals",
         xlab = "Residuals", col = "lightblue")
  }),
  "model_residuals_hist.png"
)

# QQ plot
save_plot(
  expression({
    qqnorm(model$residuals)
    qqline(model$residuals, col = "red", lwd = 2)
  }),
  "model_residuals_qq.png"
)

# Scale-Location plot
save_plot(
  expression({
    plot(model, which = 3)  # Scale-Location
  }),
  "model_scale_location.png"
)

cat("✅ Diagnostic plots saved.\n")

# -----------------------------
# 5. Coefficient Plot (ggplot)
# -----------------------------
coef_df <- as.data.frame(summary(model)$coefficients)
coef_df$Variable <- rownames(coef_df)

save_plot2(
  expression({
    p <- ggplot(coef_df[-1,], aes(x = reorder(Variable, Estimate), y = Estimate)) +
      geom_point(size = 3) +
      geom_errorbar(aes(ymin = Estimate - `Std. Error`,
                        ymax = Estimate + `Std. Error` * 2),
                    width = 0.2) +
      coord_flip() +
      theme_minimal() +
      labs(title = "Coefficient Plot", x = "Variable", y = "Estimate")
    p
  }),
  "model_coef_plot.png"
)





# -----------------------------
# 6. Variable Importance
# -----------------------------
importance <- abs(summary(model)$coefficients[, "t value"])
importance_df <- data.frame(
  Variable = names(importance),
  Importance = importance
)

save_table(importance_df, "variable_importance")

save_plot(
  expression({
    print(
      ggplot(importance_df[-1,], aes(x = reorder(Variable, Importance), y = Importance)) +
        geom_col() +
        coord_flip() +
        theme_minimal() +
        labs(title = "Variable Importance (|t-value|)",
             x = "Variable", y = "Importance")
    )
  }),
  "model_variable_importance.png"
)


cat("✅ Coefficient and importance plots saved.\n")
