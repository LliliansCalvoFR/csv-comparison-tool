# Due to differences between the code and the FR_NFI excel sheets I wrote an R code
# to compare two CSV files that should be identical

# A different user will need to adjust ALL three paths bellow: 




# Usage: Run on the console like this:
# source("path/to/your/script/Compare_two_csv_files.R")

####################################################################################

# # Edit these two lines to point to your own files. Bellow is how I run it. 
# file1_path <- "path/to/your/file1.csv"
# file2_path <- "path/to/your/file2.csv"

cat("\n========================================\n")
cat("CSV Comparison Report\n")
cat("========================================\n")
cat("File 1:", file1_path, "\n")
cat("File 2:", file2_path, "\n\n")

df1 <- read.csv(file1_path, check.names = FALSE)
df2 <- read.csv(file2_path, check.names = FALSE)

issues_found <- FALSE

# ---- 1. Dimensions ----
cat("--- Dimensions ---\n")
cat("File 1:", nrow(df1), "rows,", ncol(df1), "cols\n")
cat("File 2:", nrow(df2), "rows,", ncol(df2), "cols\n")

if (!identical(dim(df1), dim(df2))) {
  cat("MISMATCH: Files have different dimensions.\n\n")
  issues_found <- TRUE
} else {
  cat("OK: Same dimensions.\n\n")
}

# ---- 2. Column names ----
cat("--- Column Names ---\n")
cols_only_in_1 <- setdiff(names(df1), names(df2))
cols_only_in_2 <- setdiff(names(df2), names(df1))

if (length(cols_only_in_1) > 0) {
  cat("Columns only in File 1:", paste(cols_only_in_1, collapse = ", "), "\n")
  issues_found <- TRUE
}
if (length(cols_only_in_2) > 0) {
  cat("Columns only in File 2:", paste(cols_only_in_2, collapse = ", "), "\n")
  issues_found <- TRUE
}
if (length(cols_only_in_1) == 0 && length(cols_only_in_2) == 0) {
  cat("OK: Same column names.\n")
}

# Check column order
if (identical(dim(df1), dim(df2)) && !identical(names(df1), names(df2))) {
  cat("WARNING: Same columns but different order.\n")
  issues_found <- TRUE
}
cat("\n")

# ---- 3. Row count match (before cell comparison) ----
# Align on common columns only for cell-level comparison
common_cols <- intersect(names(df1), names(df2))

if (length(common_cols) == 0) {
  cat("No common columns to compare. Exiting.\n")
  quit(status = 1)
}

df1_common <- df1[, common_cols, drop = FALSE]
df2_common <- df2[, common_cols, drop = FALSE]

# ---- 4. Cell-by-cell comparison ----
cat("--- Cell-by-Cell Comparison ---\n")

if (nrow(df1) == nrow(df2)) {
  
  diff_matrix <- mapply(function(c1, c2) {
    # Treat NA == NA as equal
    not_equal <- mapply(function(a, b) {
      if (is.na(a) && is.na(b)) return(FALSE)
      if (is.na(a) || is.na(b)) return(TRUE)
      a != b
    }, c1, c2)
    not_equal
  }, df1_common, df2_common)
  
  total_cells   <- nrow(df1_common) * ncol(df1_common)
  total_diffs   <- sum(diff_matrix)
  
  if (total_diffs == 0) {
    cat("OK: All", total_cells, "cells are identical.\n\n")
  } else {
    issues_found <- TRUE
    cat("MISMATCH:", total_diffs, "cell(s) differ out of", total_cells, "total.\n\n")
    
    # Report up to 50 differing cells
    diff_locations <- which(diff_matrix, arr.ind = TRUE)
    report_n <- min(nrow(diff_locations), 50)
    
    cat(sprintf("%-8s %-30s %-20s %-20s\n", "Row", "Column", "File 1 Value", "File 2 Value"))
    cat(strrep("-", 80), "\n")
    
    for (k in 1:report_n) {
      r <- diff_locations[k, 1]
      c <- diff_locations[k, 2]
      col_name <- common_cols[c]
      val1 <- as.character(df1_common[r, c])
      val2 <- as.character(df2_common[r, c])
      cat(sprintf("%-8s %-30s %-20s %-20s\n", r, col_name, val1, val2))
    }
    
    if (nrow(diff_locations) > 50) {
      cat("\n... and", nrow(diff_locations) - 50, "more differing cells (not shown).\n")
    }
    cat("\n")
    
    # Summary: which columns have the most differences
    col_diff_counts <- colSums(diff_matrix)
    col_diff_counts <- sort(col_diff_counts[col_diff_counts > 0], decreasing = TRUE)
    
    cat("--- Differences by Column ---\n")
    for (col in names(col_diff_counts)) {
      cat(sprintf("  %-30s : %d difference(s)\n", col, col_diff_counts[[col]]))
    }
    cat("\n")
  }
  
} else {
  cat("Skipping cell comparison — row counts differ.\n\n")
}

# ---- 5. Duplicate rows ----
cat("--- Duplicate Rows ---\n")
dups1 <- sum(duplicated(df1))
dups2 <- sum(duplicated(df2))
if (dups1 > 0) { cat("File 1 has", dups1, "duplicate row(s).\n"); issues_found <- TRUE }
if (dups2 > 0) { cat("File 2 has", dups2, "duplicate row(s).\n"); issues_found <- TRUE }
if (dups1 == 0 && dups2 == 0) cat("OK: No duplicate rows in either file.\n")
cat("\n")

# ---- 6. Summary ----
cat("========================================\n")
if (!issues_found) {
  cat("RESULT: Files are IDENTICAL.\n")
} else {
  cat("RESULT: Files are NOT identical. See above for details.\n")
}
cat("========================================\n\n")


# ---- 7. Save report to text file ----
file1_name <- tools::file_path_sans_ext(basename(file1_path))
file2_name <- tools::file_path_sans_ext(basename(file2_path))
report_path <- paste0(dirname(file1_path), "/comparison_", file1_name, "_vs_", file2_name, ".txt")

sink(report_path)

cat("\n========================================\n")
cat("CSV Comparison Report\n")
cat("========================================\n")
cat("File 1:", file1_path, "\n")
cat("File 2:", file2_path, "\n\n")

cat("--- Dimensions ---\n")
cat("File 1:", nrow(df1), "rows,", ncol(df1), "cols\n")
cat("File 2:", nrow(df2), "rows,", ncol(df2), "cols\n")
if (!identical(dim(df1), dim(df2))) cat("MISMATCH: Files have different dimensions.\n\n") else cat("OK: Same dimensions.\n\n")

cat("--- Column Names ---\n")
if (length(cols_only_in_1) > 0) cat("Columns only in File 1:", paste(cols_only_in_1, collapse = ", "), "\n")
if (length(cols_only_in_2) > 0) cat("Columns only in File 2:", paste(cols_only_in_2, collapse = ", "), "\n")
if (length(cols_only_in_1) == 0 && length(cols_only_in_2) == 0) cat("OK: Same column names.\n")
if (identical(dim(df1), dim(df2)) && !identical(names(df1), names(df2))) cat("WARNING: Same columns but different order.\n")
cat("\n")

cat("--- Cell-by-Cell Comparison ---\n")
if (nrow(df1) == nrow(df2)) {
  if (total_diffs == 0) {
    cat("OK: All", total_cells, "cells are identical.\n\n")
  } else {
    cat("MISMATCH:", total_diffs, "cell(s) differ out of", total_cells, "total.\n\n")
    cat(sprintf("%-8s %-30s %-20s %-20s\n", "Row", "Column", "File 1 Value", "File 2 Value"))
    cat(strrep("-", 80), "\n")
    for (k in 1:report_n) {
      r <- diff_locations[k, 1]
      c <- diff_locations[k, 2]
      cat(sprintf("%-8s %-30s %-20s %-20s\n", r, common_cols[c], as.character(df1_common[r, c]), as.character(df2_common[r, c])))
    }
    if (nrow(diff_locations) > 50) cat("\n... and", nrow(diff_locations) - 50, "more differing cells (not shown).\n")
    cat("\n--- Differences by Column ---\n")
    for (col in names(col_diff_counts)) cat(sprintf("  %-30s : %d difference(s)\n", col, col_diff_counts[[col]]))
  }
} else {
  cat("Skipping cell comparison — row counts differ.\n\n")
}

cat("--- Duplicate Rows ---\n")
if (dups1 > 0) cat("File 1 has", dups1, "duplicate row(s).\n")
if (dups2 > 0) cat("File 2 has", dups2, "duplicate row(s).\n")
if (dups1 == 0 && dups2 == 0) cat("OK: No duplicate rows in either file.\n")
cat("\n")

cat("========================================\n")
if (!issues_found) cat("RESULT: Files are IDENTICAL.\n") else cat("RESULT: Files are NOT identical. See above for details.\n")
cat("========================================\n\n")

sink()

cat("Report saved to:", report_path, "\n")

# The output file will be saved in the **same folder as File 1** and named something like:
# comparison_FR_NFI_VerticalStructure_by_habitat_Vertical_Raw_vs_habitat_verticalstructure_v_B_ALL.txt