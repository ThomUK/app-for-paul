library(readxl)

RDIR <- "T:/R-projects/app-for-andy"

# --- NCC Admitted Patient Care: what are actual data rows? ---
cat("=== NCC APC - first 10 rows raw ===\n")
f_apc <- file.path(RDIR, "data/raw/NCC National Schedule_Supressed_2024_25/Admitted Patient Care.xlsx")
df_apc_raw <- read_excel(f_apc, n_max = 10)
print(df_apc_raw)

# --- NCC Emergency Care ---
cat("\n=== NCC Emergency Care - cols ===\n")
f_ec <- file.path(RDIR, "data/raw/NCC National Schedule_Supressed_2024_25/Emergency Care.xlsx")
df_ec <- read_excel(f_ec, n_max = 5)
cat("Cols:", paste(names(df_ec), collapse = " | "), "\n")
print(df_ec)

# --- NHSPS Sheet 1 APC & OPROC: find real headers ---
cat("\n=== Annex A Sheet 1: rows 1-10 ===\n")
f_ann <- file.path(RDIR, "data/raw/26-27-NHSPS-Annex-A-Prices-workbook.xlsx")
df_ann1_raw <- read_excel(f_ann, sheet = "1 APC & OPROC", n_max = 10, col_names = FALSE)
print(df_ann1_raw)

# --- NHSPS Sheet 11 MFF values ---
cat("\n=== Annex A Sheet 11 MFF: rows 1-10 ===\n")
df_mff_raw <- read_excel(f_ann, sheet = "11 MFF values", n_max = 10, col_names = FALSE)
print(df_mff_raw)
