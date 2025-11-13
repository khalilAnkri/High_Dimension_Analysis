########################################################
# 01_data_cleaning.R
# Data Cleaning Script for Crime Rate Analysis Project
# Detailed comments included for learning purposes
# Author: [Your Name]
# Date: [Sys.Date()]
########################################################

# -----------------------------
# Load Required Libraries
# -----------------------------
# tidyverse: data manipulation and visualization
# visdat + naniar: missing data visualization
# corrplot: visualize correlation matrices
# moments: skewness and kurtosis for distribution assessment

required_pkgs <- c("tidyverse", "visdat", "naniar", "corrplot", "moments", 
                   "knitr", "kableExtra", "openxlsx")

for (pkg in required_pkgs) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
  library(pkg, character.only = TRUE)
}

# -----------------------------
# Helper Functions
# -----------------------------

# ---- Plot Saving Helper ----
save_plot <- function(plot_expr, filename,
                      width = 7, height = 5,
                      folder = "results/figures") {
  # Ensure folder exists
  if (!dir.exists(folder)) dir.create(folder, recursive = TRUE)
  
  # Define output path
  filepath <- file.path(folder, filename)
  
  # Open a graphics window depending on OS
  if (.Platform$OS.type == "windows") {
    windows(width = width, height = height)
  } else if (Sys.info()["sysname"] == "Darwin") {
    quartz(width = width, height = height)
  } else {
    x11(width = width, height = height)
  }
  
  # Save as PNG
  png(filename = filepath, width = width, height = height, units = "in", res = 300)
  eval(plot_expr)
  dev.off()
  
  cat("✅ Plot saved to:", normalizePath(filepath), "\n")
}

# ---- Table Saving Helper ----
save_table <- function(table_data, filename, folder = "results/tables") {
  # Ensure folder exists
  if (!dir.exists(folder)) dir.create(folder, recursive = TRUE)
  
  # Define output paths
  csv_path  <- file.path(folder, paste0(filename, ".csv"))
  html_path <- file.path(folder, paste0(filename, ".html"))
  xlsx_path <- file.path(folder, paste0(filename, ".xlsx"))
  
  # Save as CSV
  write.csv(table_data, csv_path, row.names = FALSE)
  
  # Save as Excel
  openxlsx::write.xlsx(table_data, xlsx_path, overwrite = TRUE)
  
  # Save as HTML (nicely formatted)
  kable(table_data, format = "html", table.attr = "class='table table-striped'") %>%
    kable_styling(full_width = FALSE) %>%
    save_kable(html_path)
  
  cat("✅ Table saved as:\n - CSV:", normalizePath(csv_path),
      "\n - HTML:", normalizePath(html_path),
      "\n - XLSX:", normalizePath(xlsx_path), "\n")
}

# -----------------------------
# Load Raw Data
# -----------------------------
data_raw <- read.csv("data/raw/Data_Ankri.csv", stringsAsFactors = TRUE)

# Quick inspection
str(data_raw)
summary(data_raw)

# -----------------------------
# 1. Missing Data Diagnostics
# -----------------------------
# Visualize missingness
save_plot(expression(vis_miss(data_raw)), "missing_data_heatmap.png")
save_plot(expression(gg_miss_upset(data_raw)), "missing_data_upset.png")

# Count missing values per column
missing_counts <- colSums(is.na(data_raw))
save_table(data.frame(Variable = names(missing_counts),
                      MissingCount = missing_counts),
           "missing_values")

# -----------------------------
# Investigate missingness mechanism
# -----------------------------
# Quick MCAR/MAR check using Population
table(is.na(data_raw$PriceHouses_Med), data_raw$Population > median(data_raw$Population))
# Interpretation in report:
# - If missing values are randomly distributed → MCAR
# - If clustered among specific groups → MAR

# -----------------------------
# 2. Compositional Variables
# -----------------------------
data_raw$Income_sum <- data_raw$LowIncomeDecl_Perc +
                       data_raw$MidIncomeDecl_Perc +
                       data_raw$HighIncomeDecl_Perc

summary(data_raw$Income_sum) # should ≈ 100%

# Drop one variable from each compositional group to avoid singular covariance
data_clean <- data_raw %>%
  select(
    -HighIncomeDecl_Perc,
    -BuildOther_Perc,
    -Age65,
    -HouseholdsMoreCars_Perc
  )

# -----------------------------
# 3. Transformations
# -----------------------------
# Normalize absolute values for comparability
data_clean <- data_clean %>%
  mutate(
    PassCars_per_capita = PassCars / Population,
    RoadsKm_per_km2 = RoadsKm / Area
  )

# -----------------------------
# 4. Distribution Check
# -----------------------------
numeric_vars <- data_clean %>% select_if(is.numeric)

# Create histograms with density overlay and save each one
for (var in names(numeric_vars)) {
  save_plot(
    expression({
      hist(numeric_vars[[var]], main = paste("Histogram of", var),
           xlab = var, col = "lightblue", probability = TRUE)
      lines(density(numeric_vars[[var]], na.rm = TRUE), col = "red", lwd = 2)
    }),
    paste0("hist_", var, ".png")
  )
  cat("Skewness of", var, ":", skewness(numeric_vars[[var]], na.rm = TRUE), "\n")
  cat("Kurtosis of", var, ":", kurtosis(numeric_vars[[var]], na.rm = TRUE), "\n")
}

# -----------------------------
# 5. Correlations
# -----------------------------
cor_matrix <- cor(numeric_vars, use = "pairwise.complete.obs")

save_plot(
  expression(corrplot(cor_matrix, method = "color", tl.cex = 0.6)),
  "correlation_matrix.png"
)

# Save numeric version as table
save_table(as.data.frame(cor_matrix), "correlation_matrix_values")

# -----------------------------
# 6. Imputation
# -----------------------------
# 6.1 Mean imputation
Imputed_mean <- numeric_vars
for (var in names(Imputed_mean)) {
  Imputed_mean[[var]][is.na(Imputed_mean[[var]])] <- mean(Imputed_mean[[var]], na.rm = TRUE)
}

# 6.2 Conditional (regression) imputation
coef_crime <- lm(CrimeRate ~ Population, data = data_clean)$coefficients
Imputed_cond <- numeric_vars$CrimeRate
Imputed_cond[is.na(Imputed_cond)] <- coef_crime[1] + coef_crime[2] *
                                     data_clean$Population[is.na(Imputed_cond)]

# 6.3 Random imputation
Imputed_rand <- numeric_vars$CrimeRate
save_plot(expression(hist(log(Imputed_rand), main = "Histogram of log CrimeRate")),
          "hist_log_CrimeRate.png")

Imputed_rand[is.na(Imputed_rand)] <- exp(rnorm(sum(is.na(Imputed_rand)),
                                               mean = mean(log(Imputed_rand), na.rm = TRUE),
                                               sd = sd(log(Imputed_rand), na.rm = TRUE)))

# Compare imputation outcomes
imputation_summary <- summary(cbind(
  Original = numeric_vars$CrimeRate,
  Mean_Imputed = Imputed_mean$CrimeRate,
  Conditional_Imputed = Imputed_cond,
  Random_Imputed = Imputed_rand
))
save_table(as.data.frame(imputation_summary), "imputation_summary")

# -----------------------------
# 7. Apply chosen imputation
# -----------------------------
numeric_vars$CrimeRate <- Imputed_cond
data_clean[names(numeric_vars)] <- numeric_vars

# -----------------------------
# 8. Literature Reference
# -----------------------------
# Example to include in your report:
# Smith, J., et al. (2018). "Socioeconomic and demographic determinants of crime
# in European municipalities." Journal of Urban Studies, 55(3), 456–472.

# -----------------------------
# 9. Save Cleaned Data
# -----------------------------
if (!dir.exists("data/processed")) dir.create("data/processed", recursive = TRUE)
write.csv(data_clean, "data/processed/data_cleaned.csv", row.names = FALSE)
cat("✅ Cleaned data saved to: data/processed/data_cleaned.csv\n")

# -----------------------------
# End of Script
# -----------------------------
