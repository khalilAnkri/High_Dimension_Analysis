# ==========================================
# Helper Function to Save Plots in VS Code
# ==========================================
project_root <- "C:/Users/ANKRI/Desktop/Q1/MATH2021-1/Project/High_Dimension_Analysis/"


save_plot <- function(plot_expr, filename,
                      width = 12, height = 8,
                      folder = file.path(project_root, "results/figures")) {
  # plot_expr : plotting command wrapped in expression(), e.g. expression(hist(x))
  # filename  : output file name, e.g. "hist_income.png"
  # width, height : figure size (inches)
  # folder : destination folder (default: results/figures)
  
  # Ensure folder exists (recursively)
  if (!dir.exists(folder)) dir.create(folder, recursive = TRUE)
  
  # Define full output path
  filepath <- file.path(folder, filename)

  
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
  if (!dir.exists(folder)) dir.create(folder, recursive = TRUE)
  
  csv_path  <- file.path(folder, paste0(filename, ".csv"))
  xlsx_path <- file.path(folder, paste0(filename, ".xlsx"))
  
  write.csv(table_data, csv_path, row.names = FALSE)
  openxlsx::write.xlsx(table_data, xlsx_path, overwrite = TRUE)
  
  cat("✅ Table saved to:", normalizePath(csv_path), "and", normalizePath(xlsx_path), "\n")
}



# ==========================================
# Helper Function: Safe GGPlot-Compatible Plot Saving
# ==========================================
save_plot2 <- function(plot_expr, filename,
                       width = 8, height = 6,
                       folder = file.path(project_root, "results/figures")) {

  if (!dir.exists(folder)) dir.create(folder, recursive = TRUE)
  filepath <- file.path(folder, filename)

  png(filename = filepath, width = width, height = height,
      units = "in", res = 300)

  # Evaluate the expression (may produce base plot or ggplot object)
  result <- eval(plot_expr)

  # If expression returned a ggplot object → print it manually
  if (inherits(result, "ggplot")) {
    print(result)
  }

  dev.off()

  cat("✅ Plot saved (save_plot2):", normalizePath(filepath), "\n")
}
