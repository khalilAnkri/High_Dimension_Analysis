########################################################
# 02_EDA.R
# Exploratory Data Analysis for CrimeRate Project
########################################################

# -----------------------------
# Load Required Libraries
# -----------------------------
library(tidyverse)
library(corrplot)
library(glasso)
library(FactoMineR)
library(factoextra)
library(psych)

source("scripts/helpers.R")

# -----------------------------
# Load Cleaned Data
# -----------------------------
data_clean <- read.csv("data/Processed/data_cleaned.csv")

# -----------------------------
# 1. Global Description of Main Features
# -----------------------------

# Numeric variables: remove CrimeRate and zero-variance columns
numeric_vars <- data_clean %>% 
  select(where(is.numeric)) %>% 
  select(-CrimeRate) %>% 
  select(where(~ !is.na(sd(., na.rm = TRUE)) && sd(., na.rm = TRUE) != 0))

# Impute remaining missing values with 0 (or mean)
numeric_vars[is.na(numeric_vars)] <- 0

# Summary statistics
summary_stats <- psych::describe(numeric_vars)
write.csv(as.data.frame(summary_stats),
          file = "results/tables/eda_numeric_summary.csv",
          row.names = FALSE)

# Histograms
for (var in names(numeric_vars)) {
  save_plot(
    expression({
      hist(numeric_vars[[var]], main = paste("Histogram of", var),
           xlab = var, col = "lightblue", probability = TRUE)
      lines(density(numeric_vars[[var]], na.rm = TRUE), col = "red", lwd = 2)
    }),
    paste0("eda_hist_", var, ".png")
  )
}

# -----------------------------
# Categorical variables
# -----------------------------
# Convert character columns to UTF-8 and factors directly in data_clean
cat_cols <- names(data_clean)[sapply(data_clean, is.character)]
data_clean[cat_cols] <- lapply(data_clean[cat_cols], function(x) {
  factor(iconv(x, from = "", to = "UTF-8"))
})

# For plotting
cat_vars <- data_clean[cat_cols]



# Barplots
for(col in cat_cols) {
  save_plot(
    expression({
      barplot(table(data_clean[[col]]),
              main = paste("Distribution of", col),
              col = "coral")
    }),
    paste0("eda_bar_", col, ".png")
  )
}


# -----------------------------
# 2. Links Between CrimeRate and Explanatory Variables
# -----------------------------

# Scatter plots for numeric variables
for(var in names(numeric_vars)) {
  save_plot(
    expression({
      plot(data_clean[[var]], data_clean$CrimeRate,
           xlab = var, ylab = "CrimeRate", main = paste("CrimeRate vs", var),
           pch = 19, col = "darkgreen")
      abline(lm(CrimeRate ~ data_clean[[var]], data = data_clean), col = "red", lwd = 2)
    }),
    paste0("eda_scatter_CrimeRate_", var, ".png")
  )
}

# Boxplots for categorical variables
for(col in cat_cols) {
  save_plot(
    expression({
      boxplot(data_clean$CrimeRate ~ data_clean[[col]],
              main = paste("CrimeRate by", col), col = "lightblue")
    }),
    paste0("eda_box_CrimeRate_", col, ".png")
  )
}
# -----------------------------
# 3. Correlation Structure Among Explanatory Variables
# -----------------------------
cor_matrix <- cor(numeric_vars)
save_plot(
  expression(corrplot(cor_matrix, method = "color", tl.cex = 0.6)),
  "eda_correlation_matrix.png"
)

# -----------------------------
# 3a. Graphical Model (Graphical Lasso)
# -----------------------------
X_scaled <- scale(numeric_vars)
S <- cov(X_scaled)
lambda <- 0.1
glasso_fit <- glasso(S, rho = lambda)

adj_matrix <- glasso_fit$wi != 0
save_plot(
  expression(corrplot(adj_matrix, method = "color", is.corr = FALSE,
                      title = "Graphical Lasso Adjacency")),
  "eda_graphical_lasso.png"
)

# -----------------------------
# 3b. PCA on Explanatory Variables
# -----------------------------
pca_res <- PCA(numeric_vars, scale.unit = TRUE, graph = FALSE)

# Scree plot
save_plot(
  expression(print(fviz_eig(pca_res, addlabels = TRUE, ylim = c(0, 50)))),
  "eda_pca_scree.png"
)

# Correlations of original variables with PCs
var_corr <- pca_res$var$cor
write.csv(as.data.frame(var_corr),
          file = "results/tables/eda_pca_variable_correlations.csv",
          row.names = TRUE)

# Biplot of first two PCs
save_plot(
  expression(print(fviz_pca_biplot(pca_res, repel = TRUE,
                                   col.var = "steelblue", col.ind = "darkred"))),
  "eda_pca_biplot.png"
)


# -----------------------------
# 4. Correlation of CrimeRate with Numeric Variables
# -----------------------------

# Select numeric predictors only (exclude CrimeRate)
numeric_vars <- data_clean %>% select(where(is.numeric)) %>% select(-CrimeRate)

# Compute correlation of each numeric variable with CrimeRate
cor_crime <- sapply(numeric_vars, function(x) cor(x, data_clean$CrimeRate, use = "complete.obs"))

# Save to CSV
write.csv(
  data.frame(Variable = names(cor_crime), Correlation = cor_crime),
  file = "results/tables/eda_crimerate_correlation.csv",
  row.names = FALSE
)


# -----------------------------
# End of EDA
# -----------------------------
cat("✅ EDA complete. All plots and tables saved.\n")
