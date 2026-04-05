# ============================================================
#  R/ui.R  —  Complete Shiny UI
# ============================================================

ui <- dashboardPage(
  skin = "black",

  # ── HEADER ───────────────────────────────────────────────
  dashboardHeader(
    title = tags$span(
      tags$svg(
        style = "width:18px;height:18px;vertical-align:middle;margin-right:10px;margin-bottom:3px;fill:none;stroke:#0F172A;stroke-width:2;stroke-linecap:round;stroke-linejoin:round;",
        viewBox = "0 0 24 24",
        tags$path(d = "M12 22s8-4 8-10V5l-8-3-8 3v7c0 6 8 10 8 10z")
      ),
      "DataMask Pro"
    ),
    titleWidth = 240
  ),

  # ── SIDEBAR ──────────────────────────────────────────────
  dashboardSidebar(
    width = 240,
    useShinyjs(),
    tags$hr(style = "border-color:#1A1A1A; margin:0 0 16px;"),
    sidebarMenu(
      id = "sidebar",
      menuItem("Upload Data", tabName = "upload", icon = icon("upload")),
      menuItem("Configure Masks", tabName = "configure", icon = icon("sliders-h")),
      menuItem("Preview & Apply", tabName = "preview", icon = icon("eye")),
      menuItem("Risk Analysis", tabName = "risk", icon = icon("chart-bar")),
      menuItem("Compliance Map", tabName = "compliance", icon = icon("balance-scale")),
      menuItem("Executive Brief", tabName = "executive", icon = icon("line-chart")),
      menuItem("Export", tabName = "export", icon = icon("download")),
      menuItem("Audit Log", tabName = "audit", icon = icon("clipboard-list"))
    ),
    tags$hr(style = "border-color:#e2e8f0; margin:8px 0;"),
    tags$div(
      style = "padding:8px 18px 16px; line-height:2;",
      tags$div(

        icon("shield-alt"),
        tags$span("All processing is local")
      ),
      tags$div(

        icon("lock"),
        tags$span("No data leaves your machine")
      )
    )
  ),

  # ── BODY ─────────────────────────────────────────────────
  dashboardBody(
    tags$head(
      tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
      tags$link(
        rel = "stylesheet",
        href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700&display=swap"
      ),
      tags$style(HTML("
      /* ── Hyper-Minimal Light SaaS Theme ── */
      *, *::before, *::after { box-sizing: border-box; }
      body {
        font-family: 'Inter', sans-serif;
        font-size: 14px;
        background: #F8FAFC !important;
        color: #334155 !important;
      }
      .content-wrapper, .right-side { background: #F8FAFC !important; }
      .content { padding: 32px 40px !important; }

      /* ── Header ── */
      .skin-black .main-header .logo {
        background: #FFFFFF !important;
        border-bottom: 1px solid #E2E8F0 !important;
        border-right: none !important;
        color: #0F172A !important;
        font-family: 'Inter', sans-serif !important;
        font-weight: 600 !important;
        font-size: 15px !important;
        letter-spacing: -0.02em;
        text-align: left;
        padding-left: 64px !important;
        display: flex;
        align-items: center;
        transition: all 0.2s ease;
      }
      .skin-black .main-header .navbar {
        background: #FFFFFF !important;
        border-bottom: 1px solid #E2E8F0 !important;
        position: relative;
      }
      .skin-black .main-header .logo:hover { background: #F8FAFC !important; }

      /* Hamburger Menu Styling (Swapped to Left) */
      .skin-black .main-header .sidebar-toggle {
        position: absolute !important;
        left: -240px; 
        top: 0;
        z-index: 1000;
        color: #64748B !important;
        font-size: 14px !important;
        padding: 15px 20px !important;
        height: 100%;
        display: flex;
        align-items: center;
        justify-content: center;
        transition: all 0.2s ease;
      }
      .skin-black .main-header .sidebar-toggle:before {
         content: '\f0c9';
         font-family: 'Font Awesome 5 Free';
         font-weight: 900;
      }
      .skin-black .main-header .sidebar-toggle:hover, .skin-black .main-header .sidebar-toggle:focus {
        background: #F1F5F9 !important;
        color: #0F172A !important;
      }

      /* ── Sidebar ── */
      .skin-black .main-sidebar {
        background: #FFFFFF !important;
        border-right: 1px solid #E2E8F0 !important;
        padding-top: 16px;
      }
      .skin-black .sidebar-menu > li {
        margin: 4px 12px !important;
      }
      .skin-black .sidebar-menu > li { margin-left: 8px !important; margin-right: 8px !important; } 
      
      .skin-black .sidebar-menu > li > a {
        color: #64748B !important;
        font-size: 13.5px !important;
        font-weight: 500 !important;
        padding: 8px 14px !important;
        border-radius: 6px !important;
        border: 1px solid transparent !important;
        transition: all 0.15s ease !important;
      }
      .skin-black .sidebar-menu > li > a:hover {
        background: #F1F5F9 !important;
        color: #0F172A !important;
      }
      .skin-black .sidebar-menu > li.active > a {
        background: #F8FAFC !important;
        color: #0F172A !important;
        border: 1px solid #E2E8F0 !important;
        box-shadow: 0 1px 2px rgba(0,0,0,0.05);
        font-weight: 600 !important;
      }
      #sidebarItemExpanded > ul > li.active > a { border-left: none !important; }

      /* ── Cards / Boxes ── */
      .box {
        background: #FFFFFF !important;
        border: 1px solid #E2E8F0 !important;
        border-top: none !important;
        border-radius: 8px !important;
        box-shadow: 0 1px 3px rgba(0,0,0,0.05) !important;
        margin-bottom: 24px;
        overflow: hidden;
      }
      .box-header {
        background: #FFFFFF !important;
        border-bottom: 1px solid #F1F5F9 !important;
        padding: 16px 20px !important;
        border-radius: 8px 8px 0 0 !important;
        color: #0F172A !important;
      }
      .box-header .box-title {
        color: #0F172A !important;
        font-size: 15px !important;
        font-weight: 600 !important;
        letter-spacing: -0.01em;
      }
      .box-body { padding: 24px !important; }
      
      /* Add minimum heights and structure to body rows to prevent overlap */
      .row { display: flex; flex-wrap: wrap; }
      .col-sm-5, .col-sm-7, .col-sm-12 { display: flex; flex-direction: column; }
      .box { flex: 1; }

      /* ── Typography & Elements ── */
      h1, h2, h3, h4, h5 { color: #0F172A !important; font-weight: 600 !important; letter-spacing: -0.02em; }
      label { color: #475569 !important; font-size: 13px !important; font-weight: 500 !important; margin-bottom: 6px !important; display: inline-block; }
      p, small, span {  line-height: 1.5; }
      b, strong { color: #0F172A !important; font-weight: 600 !important; }
      hr { border-color: #E2E8F0 !important; margin: 24px 0 !important; }

      /* ── Form Controls & Inputs ── */
      .form-control, .selectize-input, input[type=number], input[type=text] {
        background: #FFFFFF !important;
        color: #0F172A !important;
        border: 1px solid #CBD5E1 !important;
        border-radius: 6px !important;
        font-size: 13px !important;
        padding: 8px 12px !important;
        box-shadow: inset 0 1px 2px rgba(0,0,0,0.02) !important;
        transition: border-color 0.15s ease, box-shadow 0.15s ease;
      }
      .form-control:focus, .selectize-input.focus {
        border-color: #94A3B8 !important;
        box-shadow: 0 0 0 2px rgba(148,163,184,0.2) !important;
        outline: none !important;
      }
      .selectize-input input {
        color: #0F172A !important;
        background: transparent !important;
        border: none !important;
        padding: 0 !important;
        box-shadow: none !important;
        outline: none !important;
        width: auto !important;
      }
      .selectize-dropdown {
        background: #FFFFFF !important;
        border: 1px solid #CBD5E1 !important;
        border-radius: 6px !important;
        color: #0F172A !important;
        box-shadow: 0 4px 12px rgba(0,0,0,0.1) !important;
      }
      .selectize-dropdown .option.active { background: #F1F5F9 !important; color: #0F172A !important; }
      .selectize-dropdown .optgroup-header { color: #64748B !important; background: #F8FAFC !important; font-weight: 500 !important; }

      /* ── Buttons ── */
      .btn {
        font-size: 13px !important;
        font-weight: 500 !important;
        padding: 8px 16px !important;
        border-radius: 6px !important;
        border: 1px solid #CBD5E1 !important;
        background: #FFFFFF !important;
        color: #334155 !important;
        transition: all 0.15s ease !important;
        text-transform: none !important;
        letter-spacing: normal !important;
        box-shadow: 0 1px 2px rgba(0,0,0,0.05) !important;
      }
      .btn:hover { background: #F8FAFC !important; border-color: #94A3B8 !important; color:#0F172A !important; }

      .btn-primary { background: #0F172A !important; color: #FFFFFF !important; border: 1px solid #0F172A !important; }
      .btn-primary:hover { background: #1E293B !important; color: #FFFFFF !important; border-color: #1E293B !important; box-shadow: 0 2px 4px rgba(0,0,0,0.1) !important; }

      .btn-danger { background: #FEF2F2 !important; color: #B91C1C !important; border: 1px solid #FECACA !important; }
      .btn-danger:hover { background: #FEE2E2 !important; border-color: #F87171 !important; color: #991B1B !important; }
      .btn-warning { background: #FFFBEB !important; color: #B45309 !important; border: 1px solid #FDE68A !important; }
      .btn-warning:hover { background: #FEF3C7 !important; border-color: #FCD34D !important; color: #92400E !important; }

      /* ── Info boxes (Redesigned horizontally for mobile compatibility) ── */
      .info-box {
        background: #FFFFFF !important;
        border: 1px solid #E2E8F0 !important;
        border-radius: 8px !important;
        box-shadow: 0 1px 3px rgba(0,0,0,0.05) !important;
        min-height: 60px;
        display: flex;
        align-items: center;
        margin-bottom: 8px;
        overflow: hidden;
      }
      .info-box-icon {
        background: #F8FAFC !important;
        border-right: 1px solid #E2E8F0 !important;
        color: #64748B !important;
        font-size: 16px !important;
        height: 60px !important;
        width: 50px !important;
        display: flex;
        justify-content: center;
        align-items: center;
      }
      .info-box-content { padding: 8px 12px !important; display: flex; flex-direction: column; justify-content: center; overflow: hidden; }
      .info-box-text { color: #64748B !important; font-size: 11px !important; text-transform: uppercase; letter-spacing: 0.05em; font-weight: 600 !important; white-space: nowrap; text-overflow: ellipsis; } 
      .info-box-number { color: #0F172A !important; font-size: 18px !important; font-weight: 600 !important; }

      /* ── DataTables ── */
      table.dataTable { border-collapse: collapse !important; color: #334155 !important; }
      table.dataTable thead th {
        border-bottom: 2px solid #E2E8F0 !important;
        color: #64748B !important;
        font-size: 12px !important;
        text-transform: uppercase;
        font-weight: 600;
        padding: 12px 10px !important;
      }
      table.dataTable tbody td {
        border-bottom: 1px solid #E2E8F0 !important;
        border-top: none !important;
        font-size: 13px;
        padding: 12px 10px !important;
        color: #475569 !important;
      }
      table.dataTable.hover tbody tr:hover { background-color: #F8FAFC !important; }
      .dataTables_wrapper .dataTables_paginate .paginate_button {
        color: #64748B !important; border: 1px solid transparent !important; border-radius: 4px !important; padding: 4px 10px !important;
      }
      .dataTables_wrapper .dataTables_paginate .paginate_button.current, .dataTables_wrapper .dataTables_paginate .paginate_button:hover {
        background: #F1F5F9 !important; color: #0F172A !important; border: 1px solid #CBD5E1 !important; font-weight: 500 !important;
      }

      /* ── Notifications & Overrides ── */
      .shiny-notification {
        background: #1E293B !important;
        color: #FFFFFF !important;
        border: none !important;
        border-radius: 6px !important;
        box-shadow: 0 8px 24px rgba(0,0,0,0.15) !important;
        opacity: 1 !important;
        padding: 16px 20px !important;
      }
      .shiny-notification-close { color: #FFFFFF !important; opacity: 0.6; padding-right: 10px;}
      .shiny-notification-close:hover { opacity: 1; }

      .irs--shiny .irs-bar { background: #0F172A !important; border-color: #0F172A !important; top: 25px; height: 6px; }
      .irs--shiny .irs-handle { background: #FFFFFF !important; border: 2px solid #0F172A !important; width: 16px; height: 16px; top: 20px; box-shadow: 0 1px 3px rgba(0,0,0,0.1); }
      .irs--shiny .irs-line { background: #E2E8F0 !important; border-color: #E2E8F0 !important; top: 25px; height: 6px; border-radius: 4px; }
      .irs--shiny .irs-single { background: #0F172A !important; color: #FFFFFF !important; border-radius: 4px; font-size: 11px; padding: 2px 6px; }

      /* Dropzone area */
      #drop_area {
        border: 2px dashed #CBD5E1 !important;
        background: #F8FAFC !important;
        border-radius: 8px !important;
        padding: 48px !important;
        transition: all 0.2s ease;
        text-align: center;
      }
      #drop_area:hover { border-color: #94A3B8 !important; background: #F1F5F9 !important; }

      /* Badges */
      .badge { font-weight: 500 !important; padding: 4px 8px !important; border-radius: 4px !important; font-size: 11px !important; letter-spacing: 0.02em; border: 1px solid transparent !important; }
      .bg-red { background: #FEF2F2 !important; color: #B91C1C !important; border-color: #FECACA !important; }
      .bg-yellow { background: #FFFBEB !important; color: #B45309 !important; border-color: #FDE68A !important; }
      .bg-green { background: #F0FDF4 !important; color: #15803D !important; border-color: #BBF7D0 !important; }
      .bg-blue { background: #EFF6FF !important; color: #1D4ED8 !important; border-color: #BFDBFE !important; }
      .bg-purple { background: #FAF5FF !important; color: #6D28D9 !important; border-color: #E9D5FF !important; }
      .bg-slate { background: #F8FAFC !important; color: #475569 !important; border-color: #E2E8F0 !important; }
    "))
    ),
    tabItems(
      # ── TAB 1 : UPLOAD ─────────────────────────────────
      tabItem(
        tabName = "upload",
        fluidRow(
          box(
            width = 12, title = "Data Ingestion", solidHeader = TRUE,
            tags$div(
              class = "upload-shell",
              fluidRow(
                column(
                  12,
                  tags$h4("Upload your dataset", style = "margin-top:0; margin-bottom:6px;"),
                  tags$p("Drag and drop or browse your file. Data is processed locally with schema-preserving masking.",
                    style = "margin-bottom:12px; color:#5f7288;"
                  ),
                  tags$div(
                    class = "upload-dropzone",
                    fileInput("file_upload",
                      "Supported formats: CSV, Excel, TSV, TXT",
                      accept = c(".csv", ".xlsx", ".xls", ".tsv", ".txt"),
                      buttonLabel = "Select File",
                      placeholder = "Drop file here or choose from disk"
                    )
                  ),
                  actionButton("load_sample", "Load Built-in Sample Data (500 rows)",
                    class = "btn-warning", width = "100%"
                  )
                )
              ),
              tags$div(style="margin-top:16px; width: 100%;", uiOutput("upload_stats"), br(), uiOutput("col_badges"))
            )
          )
        ),
        fluidRow(
          box(
            width = 12, title = "  Raw Data Preview (first 200 rows)", solidHeader = TRUE,
            DTOutput("raw_tbl")
          )
        )
      ),

      # ── TAB 2 : CONFIGURE ──────────────────────────────
      tabItem(
        tabName = "configure",
        fluidRow(
          column(
            4,
            box(
              width = 12, title = "  Add Masking Rule", solidHeader = TRUE,
              selectInput("col_select", "Column", choices = NULL, width = "100%"),
              uiOutput("col_info"),
              selectInput("mask_type", NULL,
                width = "100%",
                choices = list(
                  "Suppression" = c(
                    "Redaction  (replace with ***)" = "redact",
                    "Null / Suppress" = "nullify"
                  ),
                  "Identity" = c(
                    "Pseudonymization  (fake names)" = "pseudonym",
                    "Tokenization  (random token)" = "tokenize",
                    "Hashing  (SHA-256 / MD5)" = "hash"
                  ),
                  "Structural" = c(
                    "Partial Masking  (keep N chars)" = "partial",
                    "Email Masking" = "email_mask",
                    "Phone Masking" = "phone_mask",
                    "Credit Card Masking" = "cc_mask",
                    "IP Address Masking" = "ip_mask",
                    "Format-Preserving" = "fpe"
                  ),
                  "Numeric / Date" = c(
                    "Noise Addition  (±%)" = "noise",
                    "Date Shifting  (±N days)" = "date_shift",
                    "Generalization  (buckets)" = "generalize"
                  ),
                  "Distribution" = c(
                    "Shuffle  (within column)" = "shuffle"
                  )
                )
              ),
              uiOutput("mask_opts"),
              br(),
              actionButton("add_rule", "  Add Rule", class = "btn-primary", width = "100%"),
              br(), br(),
              actionButton("clear_rules", "  Clear All Rules", class = "btn-danger", width = "100%")
            )
          ),
          column(
            8,
            box(
              width = 12, title = "  Active Rules", solidHeader = TRUE,
              fluidRow(
                column(4, actionButton("auto_detect", "Auto-Detect Sensitive Columns",
                  class = "btn-warning"
                )),
                column(4, actionButton("suggest_rules", "Adaptive Rule Suggestions",
                  class = "btn-primary"
                )),
                column(4, uiOutput("rules_count_badge"))
              ),
              br(),
              uiOutput("rules_list")
            )
          )
        )
      ),

      # ── TAB 3 : PREVIEW & APPLY ────────────────────────
      tabItem(
        tabName = "preview",
        fluidRow(
          box(
            width = 12, title = "  Preview Masking", solidHeader = TRUE,
            fluidRow(
              column(3, numericInput("preview_n", "Rows to preview:", 50, 5, 2000, 25)),
              column(3, br(), actionButton("btn_preview", "  Run Preview",
                class = "btn-primary", width = "100%"
              )),
              column(3, br(), actionButton("btn_apply_all", "  Apply to ALL Rows",
                class = "btn-success", width = "100%"
              )),
              column(3, br(), downloadButton("dl_preview", "  CSV Preview",
                style = "width:100%;"
              ))
            )
          )
        ),
        fluidRow(
          column(
            6,
            box(
              width = 12, title = "  Original Data", solidHeader = TRUE,
              DTOutput("tbl_orig")
            )
          ),
          column(
            6,
            box(
              width = 12, title = "  Masked Data", solidHeader = TRUE,
              DTOutput("tbl_masked")
            )
          )
        ),
        fluidRow(
          box(
            width = 12, title = "  Coverage Statistics", solidHeader = TRUE,
            uiOutput("coverage_ui")
          )
        )
      ),

      # ── TAB 4 : EXPORT ─────────────────────────────────
      tabItem(
        tabName = "export",
        fluidRow(
          column(
            5,
            box(
              width = 12, title = "  Export Options", solidHeader = TRUE,
              h4("File Format"),
              radioButtons("export_fmt", NULL,
                choices = c(
                  "CSV (.csv)" = "csv", "Excel (.xlsx)" = "xlsx",
                  "Tab-separated (.tsv)" = "tsv", "R Object (.rds)" = "rds"
                ),
                selected = "csv"
              ),
              hr(),
              h4("Options"),
              conditionalPanel(
                "input.export_fmt == 'xlsx'",
                checkboxInput("incl_audit_sheet", "Include Audit Log sheet in Excel", TRUE)
              ),
              checkboxInput("incl_meta_row", "Add metadata header row", FALSE),
              textInput("export_name", "Filename (no extension):", "masked_data"),
              br(),
              downloadButton("dl_masked",
                "  Download Masked Data",
                class = "btn-success",
                style = "width:100%; font-size:15px; padding:12px;"
              ),
              br(), br(),
              downloadButton("dl_report",
                "  Download HTML Report",
                class = "btn-primary",
                style = "width:100%;"
              )
            )
          ),
          column(
            7,
            box(
              width = 12, title = "  Export Summary", solidHeader = TRUE,
              uiOutput("export_summary_ui")
            )
          )
        )
      ),

      tabItem(
        tabName = "risk",

        # ── Overall gauges row ───────────────────────────
        fluidRow(
          column(
            6,
            box(
              width = 12, solidHeader = TRUE,
              title = tags$span(
                icon("exclamation-triangle"),
                "Overall Dataset Risk (Before Masking)"
              ),
              uiOutput("overall_risk_gauge"),
              br(),
              actionButton("btn_calc_risk", "Calculate Risk Score",
                class = "btn-primary", width = "100%",
                icon = icon("calculator")
              )
            )
          ),
          column(
            6,
            box(
              width = 12, solidHeader = TRUE,
              title = tags$span(
                icon("check-circle"),
                "Overall Masking Effectiveness (After Masking)"
              ),
              uiOutput("overall_eff_gauge"),
              br(),
              tags$p(
                "Apply masking rules in 'Preview & Apply' tab first,",
                "then scores appear automatically."
              )
            )
          )
        ),

        # ── Per-column risk table ────────────────────────
        fluidRow(
          box(
            width = 12, solidHeader = TRUE,
            title = tags$span(
              icon("table"),
              "Column-by-Column Privacy Risk Score"
            ),
            uiOutput("risk_table_ui")
          )
        ),

        # ── Per-column effectiveness table ───────────────
        fluidRow(
          box(
            width = 12, solidHeader = TRUE,
            title = tags$span(
              icon("tasks"),
              "Masking Effectiveness per Rule"
            ),
            uiOutput("eff_table_ui")
          )
        )
      ),

      tabItem(
        tabName = "compliance",
        fluidRow(
          box(
            width = 12, title = "Regulatory Compliance Mapper", solidHeader = TRUE,
            
            tags$div(
              style = "background:#f1f5f9; border-left:4px solid #3b82f6; padding:16px; border-radius:4px; margin-bottom:20px;",
              tags$h4(icon("info-circle"), " What is this section?", style = "margin-top:0; color:#0f172a; font-weight:600; font-size:15px;"),
              tags$p("This section helps you understand if your current data masking rules meet global compliance standards. It automatically maps the sensitive columns detected in your dataset against key regulatory controls. By clicking 'Generate Compliance Map', you can instantly see which columns are compliant and where further action is needed to avoid regulatory risks.", style = "margin-bottom:0; color:#475569; font-size:13.5px; line-height:1.5;")
            ),
            
            tags$div(
              style = "display:flex; gap:16px; margin-bottom:20px; flex-wrap:wrap;",
              tags$div(
                style = "flex:1; min-width:250px; background:#f8fafc; border:1px solid #e2e8f0; border-radius:8px; padding:12px 16px;",
                tags$h4("GDPR", style="margin:0 0 8px; color:#0f172a; font-size:14px; font-weight:600;"),
                tags$p("General Data Protection Regulation. EU law protecting personal data (like names and emails) via techniques such as pseudonymization and redaction.", style="margin:0; font-size:12.5px; color:#475569; line-height:1.4;")
              ),
              tags$div(
                style = "flex:1; min-width:250px; background:#f8fafc; border:1px solid #e2e8f0; border-radius:8px; padding:12px 16px;",
                tags$h4("HIPAA", style="margin:0 0 8px; color:#0f172a; font-size:14px; font-weight:600;"),
                tags$p("Health Insurance Portability and Accountability Act. US standard protecting sensitive patient health information (PHI) strictly through de-identification mechanisms.", style="margin:0; font-size:12.5px; color:#475569; line-height:1.4;")
              ),
              tags$div(
                style = "flex:1; min-width:250px; background:#f8fafc; border:1px solid #e2e8f0; border-radius:8px; padding:12px 16px;",
                tags$h4("PCI-DSS", style="margin:0 0 8px; color:#0f172a; font-size:14px; font-weight:600;"),
                tags$p("Payment Card Industry Data Security Standard. Global framework demanding the obfuscation of credit card details to secure financial transactions.", style="margin:0; font-size:12.5px; color:#475569; line-height:1.4;")
              )
            ),
            fluidRow(
              column(
                3,
                actionButton("btn_generate_compliance", "Generate Compliance Map",
                  class = "btn-primary", width = "100%"
                )
              ),
              column(9, uiOutput("compliance_summary_ui"))
            ),
            br(),
            DTOutput("compliance_tbl")
          )
        )
      ),
      tabItem(
        tabName = "executive",
        fluidRow(
          box(
            width = 12, title = "Executive Innovation Brief", solidHeader = TRUE,
            uiOutput("exec_overview_ui"),
            br(),
            uiOutput("exec_story_ui"),
            br(),
            downloadButton("dl_exec_report", "Download Executive Brief (HTML)",
              class = "btn-success"
            )
          )
        )
      ),

      # ── TAB 5 : AUDIT LOG ──────────────────────────────
      tabItem(
        tabName = "audit",
        fluidRow(
          box(
            width = 12, title = "  Audit Log", solidHeader = TRUE,
            fluidRow(
              column(9, p("Every masking operation is logged below for compliance traceability.")),
              column(3, downloadButton("dl_audit", "  Export as CSV",
                class = "btn-primary", style = "width:100%;"
              ))
            ),
            br(),
            uiOutput("audit_ui")
          )
        )
      )
    )
  )
)
