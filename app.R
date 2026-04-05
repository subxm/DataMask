# ============================================================
#  DataMask Pro — Complete R Data Masking Tool
#  app.R  (Main entry point)
#
#  LAUNCH:  shiny::runApp()   (from project folder)
#           or open this file in RStudio → Run App
# ============================================================

source("R/packages.R") # library() calls + auto-install
source("R/utils.R") # helpers / null-coalesce
source("R/masking.R") # all 15 masking algorithms
source("R/detect.R") # auto-detect sensitive columns
source("R/risk_score.R") # privacy risk + masking effectiveness scoring
source("R/innovation.R") # recommender, compliance map, executive report
source("R/sample_data.R") # built-in demo dataset
source("R/report.R") # HTML report generator
source("R/ui_helpers.R") # DT theme, badge builders, help page
source("R/ui.R") # full UI definition
source("R/server.R") # full server definition

shinyApp(ui = ui, server = server)
