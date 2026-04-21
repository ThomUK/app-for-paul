library(readxl)
RDIR <- "T:/R-projects/app-for-andy"
f_ann <- file.path(RDIR, "data/raw/26-27-NHSPS-Annex-A-Prices-workbook.xlsx")

# Row 7 is headers for APC sheet — read it
cat("=== Annex A APC headers (row 7) ===\n")
df_apc_hdr <- read_excel(f_ann, sheet = "1 APC & OPROC", skip = 6, n_max = 3, col_names = FALSE)
print(df_apc_hdr)

cat("\n=== Annex A Outpatients headers ===\n")
df_op_raw <- read_excel(f_ann, sheet = "2 Outpatients", n_max = 10, col_names = FALSE)
print(df_op_raw)

cat("\n=== Annex A MFF - full header row + 5 rows ===\n")
df_mff <- read_excel(f_ann, sheet = "11 MFF values", skip = 5, n_max = 10, col_names = FALSE)
print(df_mff)

# Also check how many rows in APC & MFF
cat("\n=== Row counts ===\n")
cat("APC rows:", nrow(read_excel(f_ann, sheet = "1 APC & OPROC", skip = 6)), "\n")
cat("MFF rows:", nrow(read_excel(f_ann, sheet = "11 MFF values", skip = 5)), "\n")
f_ncc <- file.path(RDIR, "data/raw/NCC National Schedule_Supressed_2024_25/Admitted Patient Care.xlsx")
cat("NCC APC rows:", nrow(read_excel(f_ncc)), "\n")
