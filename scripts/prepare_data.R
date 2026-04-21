suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(tidyr)
  library(stringr)
})

RDIR  <- "T:/R-projects/app-for-paul"
RAW   <- file.path(RDIR, "data/raw/NCC National Schedule_Supressed_2024_25")
PROC  <- file.path(RDIR, "data/processed")
dir.create(PROC, recursive = TRUE, showWarnings = FALSE)

f_ncc  <- file.path(RDIR, "data/raw/NCC National Schedule_Supressed_2024_25")
f_ann  <- file.path(RDIR, "data/raw/26-27-NHSPS-Annex-A-Prices-workbook.xlsx")

cat("Reading NCC Admitted Patient Care...\n")
ncc_raw <- read_excel(file.path(RAW, "Admitted Patient Care.xlsx"))

valid_depts <- c("DC", "EL", "NEL", "NES")
dept_labels <- c(
  DC  = "Daycase",
  EL  = "Elective Inpatient",
  NEL = "Non-Elective Long Stay",
  NES = "Non-Elective Short Stay"
)

ncc_apc <- ncc_raw |>
  filter(`Department Code` %in% valid_depts) |>
  transmute(
    dept_code    = `Department Code`,
    care_setting = dept_labels[`Department Code`],
    hrg_code     = `Currency Code`,
    hrg_desc     = `Currency Description`,
    activity_vol = suppressWarnings(as.numeric(`Number of finished consultant episodes`)),
    total_cost   = suppressWarnings(as.numeric(Cost)),
    unit_cost    = suppressWarnings(as.numeric(`National average unit cost`)),
    sector       = Sector
  )

cat("NCC APC rows after filter:", nrow(ncc_apc), "\n")
cat("Rows with unit_cost available:", sum(!is.na(ncc_apc$unit_cost)), "\n")

# ---- NHSPS Annex A: APC prices ----
cat("\nReading NHSPS Annex A APC prices...\n")

# Row 7 of the sheet is the true header; skip=6 makes it the column name row
tariff_raw <- read_excel(f_ann, sheet = "1 APC & OPROC", skip = 6)
cat("Tariff cols:", paste(names(tariff_raw), collapse = " | "), "\n")
cat("Tariff rows:", nrow(tariff_raw), "\n")

# Identify columns by position (structure is fixed in NHSPS)
# Col1: HRG Code, Col2: HRG Desc, Col3: OP proc, Col4: Daycase/elective,
# Col5: Ordinary elective, Col6: NEL long stay, Col7: NEL short stay
col_names_raw <- names(tariff_raw)

parse_price <- function(x) suppressWarnings(as.numeric(ifelse(x == "-" | is.na(x), NA, x)))

# Column structure (Annex A, Sheet 1):
# 1=HRG Code, 2=HRG Name, 3=OP procedure (£), 4=Combined DC/EL spell (£),
# 5=EL trim point (days — NOT a price), 6=Non-elective spell (£),
# 7=NEL trim point (days — NOT a price), 8=Per day excess (£),
# 9=RSSEA applicable?, 10=RSSEA %, 11=RSSEA (£)
tariff_apc <- tariff_raw |>
  rename(
    hrg_code          = 1,
    hrg_desc_tariff   = 2,
    price_op_proc     = 3,
    price_dc_el       = 4,   # Combined daycase + ordinary elective spell
    trim_el_days      = 5,   # Elective trim point in days (not a price)
    price_nel         = 6,   # Non-elective spell price
    trim_nel_days     = 7,   # NEL trim point in days (not a price)
    price_per_diem    = 8,   # Excess stay per-day payment
    rssea_applicable  = 9,
    rssea_pct         = 10,
    price_rssea       = 11   # Reduced short stay emergency adjustment
  ) |>
  filter(!is.na(hrg_code), nchar(hrg_code) == 5) |>
  transmute(
    hrg_code,
    hrg_desc_tariff,
    price_dc_el    = parse_price(price_dc_el),
    price_nel      = parse_price(price_nel),
    price_op_proc  = parse_price(price_op_proc),
    price_rssea    = parse_price(price_rssea)
  )

cat("Tariff HRGs after filter:", nrow(tariff_apc), "\n")

# ---- Join NCC to tariff, picking the right price column by dept ----
cat("\nJoining NCC to tariff...\n")

joined <- ncc_apc |>
  left_join(tariff_apc, by = "hrg_code") |>
  mutate(
    national_price = case_when(
      dept_code == "DC"  ~ price_dc_el,
      dept_code == "EL"  ~ price_dc_el,
      dept_code == "NEL" ~ price_nel,
      dept_code == "NES" ~ coalesce(price_rssea, price_nel),  # RSSEA for short-stay emergency
      TRUE               ~ NA_real_
    ),
    cost_tariff_gap     = unit_cost - national_price,
    gap_pct             = cost_tariff_gap / national_price,
    financial_exposure  = cost_tariff_gap * activity_vol
  )

cat("Joined rows:", nrow(joined), "\n")
cat("Rows with both cost and price:", sum(!is.na(joined$cost_tariff_gap)), "\n")

saveRDS(joined, file.path(PROC, "ncc_tariff_joined.rds"))
cat("Saved ncc_tariff_joined.rds\n")

# ---- NHSPS MFF values ----
cat("\nReading MFF values...\n")

mff_raw <- read_excel(f_ann, sheet = "11 MFF values", skip = 5, col_names = FALSE)
names(mff_raw) <- c("trust_code", "trust_name", "mff", "notes")

trusts <- mff_raw |>
  filter(!is.na(trust_code), trust_code != "Provider Code") |>
  transmute(
    trust_code,
    trust_name,
    mff = suppressWarnings(as.numeric(mff))
  ) |>
  filter(!is.na(mff)) |>
  arrange(trust_name)

cat("Trusts with MFF:", nrow(trusts), "\n")

saveRDS(trusts, file.path(PROC, "trusts.rds"))
cat("Saved trusts.rds\n")

# ---- Summary by care setting (for overview tab) ----
setting_summary <- joined |>
  filter(!is.na(unit_cost), !is.na(national_price)) |>
  group_by(care_setting) |>
  summarise(
    n_hrgs           = n(),
    total_activity   = sum(activity_vol, na.rm = TRUE),
    avg_unit_cost    = weighted.mean(unit_cost, activity_vol, na.rm = TRUE),
    avg_tariff       = weighted.mean(national_price, activity_vol, na.rm = TRUE),
    avg_gap          = weighted.mean(cost_tariff_gap, activity_vol, na.rm = TRUE),
    total_exposure   = sum(financial_exposure, na.rm = TRUE),
    .groups = "drop"
  )

saveRDS(setting_summary, file.path(PROC, "setting_summary.rds"))
cat("Saved setting_summary.rds\n")

cat("\nData preparation complete.\n")
print(setting_summary)
