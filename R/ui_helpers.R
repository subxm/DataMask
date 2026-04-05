# ============================================================
#  R/ui_helpers.R  —  Reusable UI helpers
# ============================================================

# JS snippet to apply styling to a DataTable after render (now delegated to CSS)
dt_dark_js <- function() {
  "function(settings, json) {
    // Styles moved to R/ui.R global CSS for the Light Theme update
  }"
}

# Common DT options shared by all tables in the app
dt_opts <- function(page_len = 10, show_search = TRUE) {
  list(
    scrollX = TRUE,
    pageLength = page_len,
    dom = if (show_search) "lfrtip" else "tip",
    initComplete = JS(dt_dark_js()),
    language = list(emptyTable = "No data available")
  )
}
