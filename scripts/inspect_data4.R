library(readxl)
f <- "data/raw/NCC National Schedule_Supressed_2024_25/Admitted Patient Care.xlsx"
df <- read_excel(f)
cat("Unique Dept Codes:\n")
depts <- unique(df[, c("Department Code", "Department Description")])
print(depts)
cat("\nSample 'National average unit cost':\n")
print(head(df[["National average unit cost"]], 20))
cat("\nNCC APC total rows:", nrow(df), "\n")
