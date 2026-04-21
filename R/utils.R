fmt_gbp <- function(x, digits = 0) {
  scales::label_dollar(prefix = "\u00a3", big.mark = ",", accuracy = 10^(-digits))(x)
}

fmt_pct <- function(x, digits = 1) {
  scales::label_percent(accuracy = 10^(-digits))(x)
}

fmt_count <- function(x) {
  scales::label_comma()(x)
}

hrg_chapter <- function(hrg_code) {
  substr(hrg_code, 1, 2)
}

NHS_BLUE      <- "#005EB8"
NHS_BLUE_DARK <- "#003087"
NHS_TEAL      <- "#41B6E6"
NHS_GREEN     <- "#009639"
NHS_RED       <- "#DA291C"
NHS_GREY      <- "#425563"
NHS_PALE      <- "#F0F4F5"

above_col <- NHS_RED
below_col <- NHS_GREEN
neutral_col <- NHS_GREY

care_setting_colours <- c(
  "Daycase"                 = "#41B6E6",
  "Elective Inpatient"      = "#005EB8",
  "Non-Elective Long Stay"  = "#003087",
  "Non-Elective Short Stay" = "#7C2855"
)

care_setting_order <- c(
  "Daycase", "Elective Inpatient",
  "Non-Elective Long Stay", "Non-Elective Short Stay"
)
