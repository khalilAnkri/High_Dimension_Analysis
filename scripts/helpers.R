# ==========================================
# Helper Function to Save Plots in VS Code
# ==========================================
save_plot <- function(plot_expr, filename,
                      width = 7, height = 5,
                      folder = "results/figures") {
  # plot_expr : plotting command wrapped in expression(), e.g. expression(hist(x))
  # filename  : output file name, e.g. "hist_income.png"
  # width, height : figure size (inches)
  # folder : destination folder (default: results/figures)
  
  # Ensure folder exists (recursively)
  if (!dir.exists(folder)) dir.create(folder, recursive = TRUE)
  
  # Define full output path
  filepath <- file.path(folder, filename)
  
  # Open a new graphics window (VS Code overwrites plots otherwise)
  if (.Platform$OS.type == "windows") {
    windows(width = width, height = height)
  } else if (Sys.info()["sysname"] == "Darwin") {
    quartz(width = width, height = height)
  } else {
    x11(width = width, height = height)
  }
  
  # Create PNG device for saving plot
  png(filename = filepath, width = width, height = height, units = "in", res = 300)
  
  # Evaluate plot expression
  eval(plot_expr)
  
  # Close device to save file
  dev.off()
  
  # Print confirmation
  cat("✅ Plot saved to:", normalizePath(filepath), "\n")
}





# ==========================================
# Helper Function to Save Tables in VS Code
# ==========================================
save_table <- function(table_data, filename, folder = "results/tables") {
  # table_data : a data.frame or tibble
  # filename   : base file name (without extension)
  # folder     : target directory
  
  # Ensure folder exists
  if (!dir.exists(folder)) dir.create(folder, recursive = TRUE)
  
  # Define full file paths
  csv_path  <- file.path(folder, paste0(filename, ".csv"))
  html_path <- file.path(folder, paste0(filename, ".html"))
  
  # Save as CSV (good for reloading)
  write.csv(table_data, csv_path, row.names = FALSE)
  
  # Save as HTML (nice for reports)
  if (!requireNamespace("knitr", quietly = TRUE)) install.packages("knitr")
  if (!requireNamespace("kableExtra", quietly = TRUE)) install.packages("kableExtra")
  library(knitr)
  library(kableExtra)
  
  kable(table_data, format = "html", table.attr = "class='table table-striped'") %>%
    kable_styling(full_width = FALSE) %>%
    save_kable(html_path)
  
  if (!requireNamespace("openxlsx", quietly = TRUE)) install.packages("openxlsx")
library(openxlsx)
write.xlsx(table_data, file.path(folder, paste0(filename, ".xlsx")), overwrite = TRUE)

  # Confirmation message
  cat("✅ Table saved as:\n - CSV:", normalizePath(csv_path), 
      "\n - HTML:", normalizePath(html_path), "\n")
}
