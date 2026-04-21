pkgs <- c("shiny", "bslib", "bsicons", "dplyr", "tidyr", "stringr",
          "plotly", "DT", "scales", "readxl")
missing <- pkgs[!pkgs %in% installed.packages()[, "Package"]]
if (length(missing) > 0) {
  cat("Installing:", paste(missing, collapse = ", "), "\n")
  install.packages(missing, repos = "https://cloud.r-project.org", quiet = FALSE)
} else {
  cat("All packages installed.\n")
}
