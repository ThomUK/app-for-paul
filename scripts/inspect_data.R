library(readxl)

# Inspect Summary HRG
f1 <- "data/raw/NCC National Schedule_Supressed_2024_25/Summary HRG.xlsx"
cat("=== Summary HRG.xlsx ===\n")
df1 <- read_excel(f1, sheet = 1)
cat("Rows:", nrow(df1), "\n")
cat("Cols:", paste(names(df1), collapse = " | "), "\n")
print(head(df1, 5))

# Inspect Admitted Patient Care
f2 <- "data/raw/NCC National Schedule_Supressed_2024_25/Admitted Patient Care.xlsx"
cat("\n=== Admitted Patient Care.xlsx ===\n")
sheets2 <- excel_sheets(f2)
cat("Sheets:", paste(sheets2, collapse = " | "), "\n")
df2 <- read_excel(f2, sheet = 1, n_max = 5)
cat("Cols:", paste(names(df2), collapse = " | "), "\n")
print(head(df2, 3))

# Inspect Outpatient Care
f3 <- "data/raw/NCC National Schedule_Supressed_2024_25/Outpatient Care.xlsx"
cat("\n=== Outpatient Care.xlsx ===\n")
df3 <- read_excel(f3, sheet = 1, n_max = 3)
cat("Cols:", paste(names(df3), collapse = " | "), "\n")
print(head(df3, 3))

# Inspect Annex A
f4 <- "data/raw/26-27-NHSPS-Annex-A-Prices-workbook.xlsx"
cat("\n=== Annex A ===\n")
sheets4 <- excel_sheets(f4)
cat("Sheets:", paste(sheets4, collapse = " | "), "\n")
for (s in sheets4) {
  df4 <- read_excel(f4, sheet = s, n_max = 3)
  cat("\n  Sheet:", s, "| Cols:", paste(names(df4), collapse = " | "), "\n")
  print(head(df4, 2))
}
