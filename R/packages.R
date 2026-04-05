# ============================================================
#  R/packages.R
#  Auto-installs missing packages then loads them.
#  Called once at startup by app.R.
# ============================================================

required_pkgs <- c(
  "shiny",
  "shinydashboard",
  "shinyjs",
  "DT",
  "dplyr",
  "readr",
  "openxlsx",
  "stringr",
  "digest",
  "lubridate",
  "htmltools"
)

missing_pkgs <- required_pkgs[!required_pkgs %in% installed.packages()[, "Package"]]

if (length(missing_pkgs) > 0) {
  message("DataMask Pro: Installing missing packages: ", paste(missing_pkgs, collapse = ", "))
  install.packages(missing_pkgs, repos = "https://cloud.r-project.org", quiet = TRUE)
}

invisible(lapply(required_pkgs, library, character.only = TRUE, quietly = TRUE))

message("DataMask Pro: All packages loaded OK.")
