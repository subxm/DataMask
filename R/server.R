# ============================================================
#  R/server.R  —  Complete Shiny Server
# ============================================================

server <- function(input, output, session) {
  # ── Reactive state ────────────────────────────────────────
  rv <- reactiveValues(
    raw = NULL, # original uploaded/sample data.frame
    masked = NULL, # fully masked data.frame
    rules = list(), # named list of masking rules
    log = data.frame(
      timestamp = character(), action = character(),
      column    = character(), technique = character(),
      details   = character(), stringsAsFactors = FALSE
    )
  )

  log_event <- function(action, column = "", technique = "", details = "") {
    rv$log <- rbind(rv$log, data.frame(
      timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      action = action, column = column,
      technique = technique, details = details,
      stringsAsFactors = FALSE
    ))
  }

  # ── TAB 1: UPLOAD ────────────────────────────────────────

  observeEvent(input$file_upload, {
    req(input$file_upload)
    path <- input$file_upload$datapath
    ext <- tolower(tools::file_ext(input$file_upload$name))
    tryCatch(
      {
        guessed_delim <- detect_delimiter_auto(path)
        df <- switch(ext,
          csv = if (identical(guessed_delim, ",")) {
            readr::read_csv(path, col_names = TRUE, show_col_types = FALSE)
          } else {
            readr::read_delim(path,
              delim = guessed_delim,
              col_names = TRUE, show_col_types = FALSE
            )
          },
          tsv = readr::read_tsv(path, col_names = TRUE, show_col_types = FALSE),
          txt = readr::read_delim(path,
            delim = guessed_delim,
            col_names = TRUE, show_col_types = FALSE
          ),
          xlsx = ,
          xls = openxlsx::read.xlsx(path),
          stop("Unsupported file type: ", ext)
        )
        rv$raw <- as.data.frame(df)
        rv$masked <- NULL
        log_event("File Loaded", details = paste0(
          input$file_upload$name, " | ",
          format(nrow(df), big.mark = ","), " rows × ", ncol(df),
          " cols | delimiter='", if (identical(guessed_delim, "\t")) "tab" else guessed_delim, "'"
        ))
        updateSelectInput(session, "col_select", choices = names(rv$raw))
        showNotification(paste0(
          " Loaded: ", format(nrow(df), big.mark = ","),
          " rows × ", ncol(df), " columns"
        ), type = "message", duration = 4)
      },
      error = function(e) {
        showNotification(paste("❌ Error loading file:", e$message), type = "error", duration = 8)
      }
    )
  })

  observeEvent(input$load_sample, {
    rv$raw <- generate_sample_data()
    rv$masked <- NULL
    log_event("Sample Data Loaded",
      details = paste0(nrow(rv$raw), " rows × ", ncol(rv$raw), " cols (built-in demo)")
    )
    updateSelectInput(session, "col_select", choices = names(rv$raw))
    showNotification(" Sample data loaded (500 rows, 19 columns).",
      type = "message", duration = 4
    )
  })

  observeEvent(rv$raw,
    {
      req(rv$raw)
      default_quasi <- grep(
        "age|city|zip|postal|gender|department|status|dob|birth|date",
        names(rv$raw),
        ignore.case = TRUE, value = TRUE
      )
      updateSelectizeInput(
        session,
        "quasi_cols",
        choices = names(rv$raw),
        selected = head(default_quasi, 4),
        server = TRUE
      )
    },
    ignoreInit = TRUE
  )

  output$upload_stats <- renderUI({
    req(rv$raw)
    df <- rv$raw
    fluidRow(
      column(4, div(
        class = "info-box",
        div(class = "info-box-icon", icon("table")),
        div(
          class = "info-box-content",
          tags$span(class = "info-box-text", "Rows"),
          tags$span(class = "info-box-number", format(nrow(df), big.mark = ","))
        )
      )),
      column(4, div(
        class = "info-box",
        div(class = "info-box-icon", icon("columns")),
        div(
          class = "info-box-content",
          tags$span(class = "info-box-text", "Columns"),
          tags$span(class = "info-box-number", ncol(df))
        )
      )),
      column(4, div(
        class = "info-box",
        div(class = "info-box-icon", icon("check-circle")),
        div(
          class = "info-box-content",
          tags$span(class = "info-box-text", "Complete rows"),
          tags$span(
            class = "info-box-number",
            format(sum(complete.cases(df)), big.mark = ",")
          )
        )
      ))
    )
  })

  output$col_badges <- renderUI({
    req(rv$raw)
    df <- rv$raw
    types <- sapply(df, col_class_label)
    col_map <- c(
      numeric = "numeric", Date = "date", datetime = "datetime",
      character = "character", logical = "logical"
    )
    colors <- c(
      numeric = "#00b09b", date = "#f7971e", datetime = "#e67e22",
      character = "#3b82f6", logical = "#9b59b6"
    )
    tagList(
      tags$b("Column types:", style = "margin-bottom: 12px; display: block; color: #475569; font-weight: 600;"),
      tags$div(
        style = "display: flex; flex-wrap: wrap; gap: 8px; margin-top: 4px;",
        lapply(names(types), function(cn) {
          type_val <- types[[cn]]
          clr <- colors[type_val]
          if (is.na(clr)) clr <- "#94A3B8"
          txt_clr <- "#ffffff"
          
          tags$span(
            tags$strong(cn, style = "margin-right: 6px; font-weight: 500;"),
            tags$span(type_val, style = "background: rgba(255,255,255,0.25); padding: 2px 6px; border-radius: 4px; font-size: 10px; font-weight: 700; letter-spacing: 0.05em; text-transform: uppercase; color: #ffffff;"),
            class = "col-badge",
            style = paste0("background:", clr, "; color:", txt_clr, "; display: inline-flex; align-items: center; padding: 4px 6px 4px 12px; border-radius: 20px; font-size: 12.5px; box-shadow: 0 1px 2px rgba(0,0,0,0.05);")
          )
        })
      )
    )
  })

  output$raw_tbl <- renderDT({
    req(rv$raw)
    datatable(head(rv$raw, 200),
      rownames = FALSE,
      class = "compact stripe hover",
      options = dt_opts(page_len = 15)
    )
  })

  # ── TAB 2: CONFIGURE ─────────────────────────────────────

  output$col_info <- renderUI({
    req(rv$raw, input$col_select, input$col_select %in% names(rv$raw))
    col <- rv$raw[[input$col_select]]
    n_miss <- sum(is.na(col))
    n_uniq <- length(unique(col[!is.na(col)]))
    samples <- paste(head(col[!is.na(col)], 3), collapse = ", ")
    cl <- col_class_label(col)
    cl_color <- switch(cl,
      numeric = "#00b09b",
      Date = "#f7971e",
      datetime = "#e67e22",
      character = "#3b82f6",
      "#9b59b6"
    )
    tags$div(
      class = "col-info-card",
      fluidRow(
        column(
          6,
          tags$div(
            tags$b("Type"), tags$br(),
            tags$span(cl, style = paste0("color:", cl_color, "; font-weight:600;"))
          )
        ),
        column(
          3,
          tags$div(
            tags$b("Missing"), tags$br(),
            tags$span(n_miss)
          )
        ),
        column(
          3,
          tags$div(
            tags$b("Unique"), tags$br(),
            tags$span(n_uniq)
          )
        )
      )
    )
  })

  output$mask_opts <- renderUI({
    req(input$mask_type)
    switch(input$mask_type,
      partial = tagList(
        fluidRow(
          column(6, numericInput("partial_keep_start", "Keep first N:", 2, 0, 30)),
          column(6, numericInput("partial_keep_end", "Keep last N:", 2, 0, 30))
        ),
        textInput("partial_char", "Mask char:", "*")
      ),
      noise = tagList(
        sliderInput("noise_pct", "Noise level (±%):", 5, 1, 50, 1),
        checkboxInput("noise_round", "Round result to integer", FALSE)
      ),
      date_shift = tagList(
        fluidRow(
          column(6, numericInput("shift_min", "Min days:", -30, -3650, 0)),
          column(6, numericInput("shift_max", "Max days:", 30, 0, 3650))
        )
      ),
      generalize = tagList(
        numericInput("bucket_size", "Bucket size:", 10, 1, 10000),
        textInput("bucket_fmt", "Range format:", "{low}-{high}")
      ),
      hash = tagList(
        selectInput(
          "hash_algo", "Algorithm:",
          c("SHA-256" = "sha256", "MD5" = "md5", "SHA-1" = "sha1")
        ),
        numericInput("hash_trunc", "Truncate to N chars (0 = full):", 0, 0, 64)
      ),
      pseudonym = tagList(
        selectInput(
          "pseudo_type", "Pseudonym style:",
          c(
            "Random Full Names" = "names", "Animal Names" = "animals",
            "City Names" = "cities", "Numeric IDs" = "ids"
          )
        ),
        checkboxInput(
          "pseudo_consistent",
          "Consistent mapping (same input → same output)", TRUE
        )
      ),
      tokenize = tagList(
        fluidRow(
          column(6, numericInput("token_len", "Token length:", 8, 4, 32)),
          column(6, selectInput(
            "token_charset", "Charset:",
            c("Alphanumeric" = "alnum", "Numeric" = "num", "Hex" = "hex")
          ))
        )
      ),
      NULL
    )
  })

  observeEvent(input$add_rule, {
    req(input$col_select, nchar(input$mask_type) > 0)
    rid <- paste0(
      "rule_", format(Sys.time(), "%Y%m%d%H%M%S"), "_",
      sample(1000:9999, 1)
    )
    opts <- get_mask_options(input)
    rv$rules[[rid]] <- list(
      id       = rid,
      column   = input$col_select,
      type     = input$mask_type,
      options  = opts,
      added_at = Sys.time()
    )
    log_event("Rule Added",
      column = input$col_select,
      technique = input$mask_type,
      details = paste(names(opts), unlist(opts), sep = "=", collapse = " | ")
    )
    showNotification(paste0(" Rule added: ", input$col_select, " → ", input$mask_type),
      type = "message", duration = 3
    )
  })

  observeEvent(input$clear_rules, {
    rv$rules <- list()
    rv$masked <- NULL
    log_event("All Rules Cleared")
    showNotification(" All masking rules cleared.", type = "warning", duration = 3)
  })

  observeEvent(input$auto_detect, {
    req(rv$raw)
    found <- auto_detect_sensitive(rv$raw)
    n_added <- 0L
    existing_cols <- vapply(rv$rules, `[[`, character(1), "column")
    for (d in found) {
      if (d$column %in% existing_cols) next # skip if already has a rule
      rid <- paste0("rule_auto_", d$column, "_", format(Sys.time(), "%H%M%S"))
      rv$rules[[rid]] <- list(
        id = rid, column = d$column, type = d$mask_type,
        options = list(), added_at = Sys.time()
      )
      n_added <- n_added + 1L
    }
    log_event("Auto-Detection Run",
      details = paste0(n_added, " rules added from ", length(found), " detections")
    )
    showNotification(
      if (n_added > 0) {
        paste0("🤖 Auto-detected ", n_added, " sensitive columns!")
      } else {
        "🤖 No new sensitive columns found (or rules already exist)."
      },
      type = "message", duration = 4
    )
  })

  observeEvent(input$suggest_rules, {
    req(rv$raw)
    existing_cols <- vapply(rv$rules, `[[`, character(1), "column")
    recs <- build_recommended_rules(
      rv$raw,
      risk_df = score_dataset_risk(rv$raw),
      existing_cols = existing_cols
    )

    if (length(recs) == 0) {
      showNotification("No additional high-value suggestions found.", type = "message", duration = 4)
      return()
    }

    n_added <- 0L
    for (rec in recs) {
      rid <- paste0("rule_ai_", rec$column, "_", format(Sys.time(), "%H%M%S"), "_", sample(100:999, 1))
      rv$rules[[rid]] <- list(
        id = rid,
        column = rec$column,
        type = rec$mask_type,
        options = list(),
        added_at = Sys.time()
      )
      n_added <- n_added + 1L
      log_event(
        "Rule Suggested",
        column = rec$column,
        technique = rec$mask_type,
        details = paste0("confidence=", rec$confidence, " | ", rec$reason)
      )
    }

    showNotification(
      paste0("Adaptive recommender added ", n_added, " rules."),
      type = "message",
      duration = 5
    )
  })

  observeEvent(input$remove_rule, {
    rid <- input$remove_rule
    if (!is.null(rv$rules[[rid]])) {
      log_event("Rule Removed",
        column = rv$rules[[rid]]$column,
        technique = rv$rules[[rid]]$type
      )
      rv$rules[[rid]] <- NULL
    }
  })

  output$rules_count_badge <- renderUI({
    n <- length(rv$rules)
    tags$span(
      n, if (n == 1) " rule active" else " rules active",
      style = paste0(
        "background:", if (n > 0) "#00b09b" else "#888",
        "; color:#fff; padding:4px 12px; border-radius:12px; font-size:13px;"
      )
    )
  })

  output$rules_list <- renderUI({
    if (length(rv$rules) == 0) {
      return(tags$p("No rules yet. Use the panel on the left or click Auto-Detect.",
        
      ))
    }
    lapply(rv$rules, function(r) {
      opts_str <- if (length(r$options) > 0) {
        paste(names(r$options), unlist(r$options), sep = ": ", collapse = " | ")
      } else {
        "Default options"
      }
      rule_label <- if (grepl("auto|ai", r$id)) "Recommended Rule: " else "Masking Rule: "

      tags$div(
        class = "mask-card",
        fluidRow(
          column(
            5,
            tags$b(r$column, style = "font-size: 14px;"),
            tags$br(),
            tags$small(opts_str, style = "color: #777;")
          ),
          column(7,
            tags$div(
              style = "display: flex; justify-content: flex-end; align-items: center; gap: 10px;",
              tags$span(
                style = "font-size: 13px; color: #555;",
                rule_label,
                tags$span(class = "badge-type", r$type)
              ),
              actionButton(
                paste0("rm_", r$id), "✕",
                class = "btn-danger btn-xs",
                style = "margin: 0; padding: 2px 8px; width: auto; display: inline-block;",
                onclick = sprintf(
                  "Shiny.setInputValue('remove_rule','%s',{priority:'event'})", r$id
                )
              )
            )
          )
        )
      )
    })
  })

  # ── TAB 3: PREVIEW & APPLY ───────────────────────────────

  preview_data <- eventReactive(input$btn_preview, {
    req(rv$raw)
    if (length(rv$rules) == 0) {
      showNotification("⚠️ Add at least one masking rule first.", type = "warning", duration = 4)
      return(NULL)
    }
    n <- min(as.integer(input$preview_n), nrow(rv$raw))
    df <- rv$raw[seq_len(n), , drop = FALSE]
    apply_masking_rules(df, rv$rules)
  })

  observeEvent(input$btn_apply_all, {
    req(rv$raw)
    if (length(rv$rules) == 0) {
      showNotification("⚠️ Add at least one masking rule first.", type = "warning", duration = 4)
      return()
    }
    withProgress(message = "Applying masking rules to full dataset…", value = 0.5, {
      rv$masked <- apply_masking_rules(rv$raw, rv$rules)
    })
    log_event("Full Masking Applied",
      details = paste0(nrow(rv$raw), " rows | ", length(rv$rules), " rules")
    )
    showNotification(
      paste0(" Masking applied to all ", format(nrow(rv$raw), big.mark = ","), " rows."),
      type = "message", duration = 5
    )
  })

  output$tbl_orig <- renderDT({
    req(rv$raw)
    n <- min(isolate(input$preview_n), nrow(rv$raw))
    datatable(rv$raw[seq_len(n), , drop = FALSE],
      rownames = FALSE,
      class = "compact", options = dt_opts(page_len = 5, show_search = FALSE)
    )
  })

  output$tbl_masked <- renderDT({
    req(preview_data())
    datatable(preview_data(),
      rownames = FALSE,
      class = "compact", options = dt_opts(page_len = 5, show_search = FALSE)
    )
  })

  output$dl_preview <- downloadHandler(
    filename = function() paste0("preview_masked_", Sys.Date(), ".csv"),
    content = function(f) {
      req(preview_data())
      readr::write_csv(preview_data(), f)
    }
  )

  output$coverage_ui <- renderUI({
    req(rv$raw)
    total <- ncol(rv$raw)
    masked <- length(unique(vapply(rv$rules, `[[`, character(1), "column")))
    pct <- if (total > 0) round(100 * masked / total, 1) else 0
    fluidRow(
      column(3, div(
        class = "info-box",
        div(class = "info-box-icon", icon("table")),
        div(
          class = "info-box-content",
          tags$span(class = "info-box-text", "Total columns"),
          tags$span(class = "info-box-number", total)
        )
      )),
      column(3, div(
        class = "info-box",
        div(class = "info-box-icon", icon("mask")),
        div(
          class = "info-box-content",
          tags$span(class = "info-box-text", "Masked columns"),
          tags$span(class = "info-box-number", masked)
        )
      )),
      column(3, div(
        class = "info-box",
        div(class = "info-box-icon", icon("percent")),
        div(
          class = "info-box-content",
          tags$span(class = "info-box-text", "Column coverage"),
          tags$span(class = "info-box-number", paste0(pct, "%"))
        )
      )),
      column(3, div(
        class = "info-box",
        div(class = "info-box-icon", icon("list")),
        div(
          class = "info-box-content",
          tags$span(class = "info-box-text", "Active rules"),
          tags$span(class = "info-box-number", length(rv$rules))
        )
      ))
    )
  })

  # ── TAB 4: EXPORT ────────────────────────────────────────

  output$export_summary_ui <- renderUI({
    if (is.null(rv$masked)) {
      return(tags$div(
        tags$p("⚠️  No masked data yet."),
        tags$p("Go to ", tags$b("Preview & Apply"), " and click ",
          tags$b("Apply to ALL Rows"), " first.",
          
        )
      ))
    }
    df <- rv$masked
    tags$div(
      tags$h4("Ready to export!"),
      tags$p(
        icon("check-circle"),
        " ", format(nrow(df), big.mark = ","), " rows"
      ),
      tags$p(
        icon("check-circle"),
        " ", ncol(df), " columns"
      ),
      tags$p(
        icon("check-circle"),
        " ", length(rv$rules), " masking rules applied"
      ),
      tags$p(
        icon("clock"),
        " Processed: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S")
      )
    )
  })

  output$dl_masked <- downloadHandler(
    filename = function() {
      ext <- switch(input$export_fmt,
        csv = ".csv",
        xlsx = ".xlsx",
        tsv = ".tsv",
        rds = ".rds"
      )
      paste0(input$export_name %||% "masked_data", ext)
    },
    content = function(f) {
      req(rv$masked)
      df <- rv$masked
      if (isTRUE(input$incl_meta_row)) {
        meta <- as.data.frame(matrix(
          paste0("# DataMask Pro | ", Sys.time(), " | rules:", length(rv$rules)),
          nrow = 1, ncol = ncol(df)
        ))
        names(meta) <- names(df)
        df <- rbind(meta, df)
      }
      switch(input$export_fmt,
        csv = readr::write_csv(df, f),
        tsv = readr::write_tsv(df, f),
        rds = saveRDS(df, f),
        xlsx = {
          wb <- openxlsx::createWorkbook()
          openxlsx::addWorksheet(wb, "Masked Data")
          openxlsx::writeData(wb, "Masked Data", df)
          if (isTRUE(input$incl_audit_sheet)) {
            openxlsx::addWorksheet(wb, "Audit Log")
            openxlsx::writeData(wb, "Audit Log", rv$log)
          }
          openxlsx::saveWorkbook(wb, f, overwrite = TRUE)
        }
      )
      log_event("Data Exported",
        details = paste0(input$export_fmt, " | ", nrow(rv$masked), " rows")
      )
    }
  )

  output$dl_report <- downloadHandler(
    filename = function() paste0("masking_report_", Sys.Date(), ".html"),
    content = function(f) {
      html <- generate_html_report(rv$raw, rv$masked, rv$rules, rv$log)
      writeLines(html, f)
      log_event("Report Downloaded", details = "HTML report")
    }
  )

  # ── TAB 5: AUDIT LOG ─────────────────────────────────────

  output$audit_ui <- renderUI({
    if (nrow(rv$log) == 0) {
      return(tags$p("No audit entries yet."))
    }
    df <- rv$log[nrow(rv$log):1, , drop = FALSE]
    lapply(seq_len(nrow(df)), function(i) {
      r <- df[i, ]
      icon_name <- switch(r$action,
        "File Loaded"          = "upload",
        "Sample Data Loaded"   = "database",
        "Rule Added"           = "plus-circle",
        "Rule Removed"         = "minus-circle",
        "All Rules Cleared"    = "trash",
        "Full Masking Applied" = "check-circle",
        "Data Exported"        = "download",
        "Report Downloaded"    = "file-alt",
        "Auto-Detection Run"   = "robot",
        "shield-alt"
      )
      tags$div(
        class = "audit-row",
        tags$span(class = "audit-ts", r$timestamp), "  │  ",
        icon(icon_name), " ",
        tags$b(r$action),
        if (nchar(r$column) > 0) paste0("  │  col: ", r$column) else "",
        if (nchar(r$technique) > 0) paste0("  │  ", r$technique) else "",
        if (nchar(r$details) > 0) {
          tags$span(paste0("  │  ", r$details))
        } else {
          NULL
        }
      )
    })
  })

  output$dl_audit <- downloadHandler(
    filename = function() paste0("audit_log_", Sys.Date(), ".csv"),
    content  = function(f) readr::write_csv(rv$log, f)
  )

  # ── TAB: RISK ANALYSIS ───────────────────────────────────

  # Reactive: compute risk scores on button click
  risk_scores <- eventReactive(input$btn_calc_risk, {
    req(rv$raw)
    withProgress(message = "Calculating privacy risk scores...", value = 0.5, {
      score_dataset_risk(rv$raw)
    })
  })

  # Reactive: compute effectiveness whenever masked data exists
  eff_scores <- reactive({
    req(rv$masked, length(rv$rules) > 0)
    score_all_effectiveness(rv$raw, rv$masked, rv$rules)
  })

  # Innovation: simulate record linkage attack via quasi-identifiers
  attack_sim <- eventReactive(input$btn_sim_attack, {
    req(rv$raw, input$quasi_cols)
    withProgress(message = "Simulating re-identification attack...", value = 0.5, {
      analyze_k_anonymity(rv$raw, input$quasi_cols, input$k_target)
    })
  })

  # Innovation: score data utility retained after masking
  utility_scores <- reactive({
    req(rv$raw, rv$masked, length(rv$rules) > 0)
    score_utility_retention(rv$raw, rv$masked, rv$rules)
  })

  # ── Helper: draw a big score gauge ───────────────────────
  render_gauge <- function(score, label, color) {
    if (is.null(score)) {
      return(tags$div(
        style = "text-align:center; padding:20px;",
        tags$p("No data yet.")
      ))
    }
    # Clamp
    score <- max(0, min(100, as.integer(score)))
    level <- if (score >= 70) {
      list(lbl = "HIGH RISK", clr = "#3b82f6")
    } else if (score >= 40) {
      list(lbl = "MEDIUM RISK", clr = "#f7971e")
    } else {
      list(lbl = "LOW RISK", clr = "#00b09b")
    }

    # For effectiveness: flip labels
    if (color == "green") {
      level <- if (score >= 80) {
        list(lbl = "STRONG", clr = "#00b09b")
      } else if (score >= 55) {
        list(lbl = "MODERATE", clr = "#f7971e")
      } else {
        list(lbl = "WEAK", clr = "#3b82f6")
      }
    }

    # SVG arc gauge
    r <- 70
    cx <- 100
    cy <- 100
    pct <- score / 100
    # Arc from 210deg to 330deg (240deg sweep)
    sweep <- 240
    start_angle <- 210
    end_angle <- start_angle + sweep * pct
    to_rad <- function(d) d * pi / 180
    x1 <- cx + r * cos(to_rad(start_angle))
    y1 <- cy + r * sin(to_rad(start_angle))
    x2 <- cx + r * cos(to_rad(end_angle))
    y2 <- cy + r * sin(to_rad(end_angle))
    large_arc <- if (sweep * pct > 180) 1 else 0

    # background arc end
    bx2 <- cx + r * cos(to_rad(start_angle + sweep))
    by2 <- cy + r * sin(to_rad(start_angle + sweep))

    tags$div(
      style = "text-align:center; padding:10px 0;",
      tags$svg(
        xmlns = "http://www.w3.org/2000/svg",
        viewBox = "0 0 200 160",
        style = "width:200px; height:160px; display:block; margin:0 auto;",
        # Background track
        tags$path(
          d = sprintf(
            "M %.1f %.1f A %d %d 0 1 1 %.1f %.1f",
            x1, y1, r, r, bx2, by2
          ),
          fill = "none", stroke = "#e2e8f0", `stroke-width` = "14",
          `stroke-linecap` = "round"
        ),
        # Foreground arc
        if (score > 0) {
          tags$path(
            d = sprintf(
              "M %.1f %.1f A %d %d 0 %d 1 %.1f %.1f",
              x1, y1, r, r, large_arc, x2, y2
            ),
            fill = "none", stroke = level$clr, `stroke-width` = "14",
            `stroke-linecap` = "round"
          )
        },
        # Score text
        tags$text(
          x = cx, y = cy - 4, `text-anchor` = "middle",
          `dominant-baseline` = "middle",
          style = paste0(
            "font-size:28px; font-weight:700; fill:", level$clr,
            "; font-family:Inter,sans-serif;"
          ),
          score
        ),
        tags$text(
          x = cx, y = cy + 22, `text-anchor` = "middle",
          style = "font-size:11px; fill:#64748b; font-family:Inter,sans-serif;",
          "/ 100"
        )
      ),
      tags$div(
        style = paste0(
          "display:inline-block; background:", level$clr,
          "22; color:", level$clr,
          "; border:1px solid ", level$clr,
          "; padding:4px 18px; border-radius:20px;",
          "font-size:13px; font-weight:700; letter-spacing:1px; margin-top:4px;"
        ),
        level$lbl
      ),
      tags$p(label,
        
      )
    )
  }

  output$overall_risk_gauge <- renderUI({
    rs <- risk_scores()
    render_gauge(overall_risk(rs),
      "Based on column names, value patterns & uniqueness",
      color = "red"
    )
  })

  output$overall_eff_gauge <- renderUI({
    es <- tryCatch(eff_scores(), error = function(e) NULL)
    if (is.null(es)) {
      return(tags$div(
        style = "text-align:center; padding:30px;",
        tags$p("Apply masking first, then revisit this tab.",
          
        )
      ))
    }
    render_gauge(round(mean(es$score)),
      "Average effectiveness across all masking rules",
      color = "green"
    )
  })

  # ── Risk table ──────────────────────────────────────────
  output$risk_table_ui <- renderUI({
    rs <- risk_scores()
    if (is.null(rs)) {
      return(tags$p(
        "Click 'Calculate Risk Score' above to analyse your dataset.",
        
      ))
    }

    rs <- rs[order(-rs$score), ]

    rows <- lapply(seq_len(nrow(rs)), function(i) {
      r <- rs[i, ]
      bar_color <- if (r$level == "HIGH") {
        "#3b82f6"
      } else if (r$level == "MEDIUM") {
        "#f7971e"
      } else {
        "#00b09b"
      }
      badge_style <- paste0(
        "display:inline-block; background:", bar_color,
        "22; color:", bar_color,
        "; border:1px solid ", bar_color,
        "; padding:2px 10px; border-radius:20px;",
        "font-size:11px; font-weight:700;"
      )
      tags$div(
        style = paste0(
          "background:#f9f9f9; border:1px solid #e1e4e8;",
          "border-left:4px solid ", bar_color, ";",
          "border-radius:10px; padding:14px 18px; margin-bottom:10px;"
        ),
        fluidRow(
          column(
            3,
            tags$div(tags$b(r$column,
              
            ))
          ),
          column(
            2,
            tags$span(r$level, style = badge_style)
          ),
          column(
            2,
            # Mini score bar
            tags$div(
              style = "margin-top:2px;",
              tags$div(
                style = paste0(
                  "background:#e2e8f0; border-radius:20px;",
                  "height:10px; width:100%; overflow:hidden;"
                ),
                tags$div(style = paste0(
                  "height:10px; border-radius:20px; width:", r$score, "%;",
                  "background:", bar_color, ";",
                  "box-shadow:0 0 6px ", bar_color, "66;"
                ))
              ),
              tags$small(paste0(r$score, " / 100"),
                style = paste0("color:", bar_color, "; font-weight:600;")
              )
            )
          ),
          column(
            5,
            tags$small(r$reasons)
          )
        )
      )
    })

    tagList(
      tags$div(
        style = paste0(
          "display:flex; gap:12px; margin-bottom:16px; flex-wrap:wrap;"
        ),
        # Summary badges
        tags$div(
          style = "background:#3b82f622; border:1px solid #3b82f6;
          border-radius:8px; padding:10px 18px; text-align:center;",
          tags$div(

            sum(rs$level == "HIGH")
          ),
          tags$div( "HIGH RISK")
        ),
        tags$div(
          style = "background:#f7971e22; border:1px solid #f7971e;
          border-radius:8px; padding:10px 18px; text-align:center;",
          tags$div(

            sum(rs$level == "MEDIUM")
          ),
          tags$div( "MEDIUM RISK")
        ),
        tags$div(
          style = "background:#00b09b22; border:1px solid #00b09b;
          border-radius:8px; padding:10px 18px; text-align:center;",
          tags$div(

            sum(rs$level == "LOW")
          ),
          tags$div( "LOW RISK")
        )
      ),
      rows
    )
  })

  # ── Effectiveness table ──────────────────────────────────
  output$eff_table_ui <- renderUI({
    es <- tryCatch(eff_scores(), error = function(e) NULL)
    if (is.null(es)) {
      return(tags$p(
        "Apply masking rules and click 'Apply to ALL Rows' in the Preview tab first.",
        
      ))
    }

    es <- es[order(-es$score), ]

    rows <- lapply(seq_len(nrow(es)), function(i) {
      r <- es[i, ]
      bar_color <- if (r$level == "STRONG") {
        "#00b09b"
      } else if (r$level == "MODERATE") {
        "#f7971e"
      } else {
        "#3b82f6"
      }
      badge_style <- paste0(
        "display:inline-block; background:", bar_color,
        "22; color:", bar_color,
        "; border:1px solid ", bar_color,
        "; padding:2px 10px; border-radius:20px;",
        "font-size:11px; font-weight:700;"
      )
      tags$div(
        style = paste0(
          "background:#f9f9f9; border:1px solid #e1e4e8;",
          "border-left:4px solid ", bar_color, ";",
          "border-radius:10px; padding:14px 18px; margin-bottom:10px;"
        ),
        fluidRow(
          column(
            3,
            tags$div(tags$b(r$column,
              
            )),
            tags$small(r$technique,
              
            )
          ),
          column(
            2,
            tags$span(r$level, style = badge_style)
          ),
          column(
            2,
            tags$div(
              style = "margin-top:2px;",
              tags$div(
                style = paste0(
                  "background:#e2e8f0; border-radius:20px;",
                  "height:10px; width:100%; overflow:hidden;"
                ),
                tags$div(style = paste0(
                  "height:10px; border-radius:20px; width:", r$score, "%;",
                  "background:", bar_color, ";",
                  "box-shadow:0 0 6px ", bar_color, "66;"
                ))
              ),
              tags$small(paste0(r$score, " / 100"),
                style = paste0("color:", bar_color, "; font-weight:600;")
              )
            )
          ),
          column(
            5,
            tags$small(r$details)
          )
        )
      )
    })

    tagList(
      tags$div(
        style = "display:flex; gap:12px; margin-bottom:16px; flex-wrap:wrap;",
        tags$div(
          style = "background:#00b09b22; border:1px solid #00b09b;
          border-radius:8px; padding:10px 18px; text-align:center;",
          tags$div(

            sum(es$level == "STRONG")
          ),
          tags$div( "STRONG")
        ),
        tags$div(
          style = "background:#f7971e22; border:1px solid #f7971e;
          border-radius:8px; padding:10px 18px; text-align:center;",
          tags$div(

            sum(es$level == "MODERATE")
          ),
          tags$div( "MODERATE")
        ),
        tags$div(
          style = "background:#3b82f622; border:1px solid #3b82f6;
          border-radius:8px; padding:10px 18px; text-align:center;",
          tags$div(

            sum(es$level == "WEAK")
          ),
          tags$div( "WEAK")
        ),
        tags$div(
          style = "background:#f1f5f9; border:1px solid #cbd5e1; color:#0f172a;
          border-radius:8px; padding:10px 18px; text-align:center;",
          tags$div(

            round(mean(es$score))
          ),
          tags$div( "AVG SCORE")
        )
      ),
      rows
    )
  })

  output$attack_summary_ui <- renderUI({
    sim <- attack_sim()
    if (is.null(sim)) {
      return(tags$small("Select quasi-identifiers and run simulation.",
        
      ))
    }

    risk_color <- if (sim$vulnerable_pct >= 40) {
      "#dc2626"
    } else if (sim$vulnerable_pct >= 20) {
      "#f7971e"
    } else {
      "#0f9d58"
    }

    tags$div(
      style = paste0(
        "background:", risk_color, "1A; border:1px solid ", risk_color,
        "; border-radius:10px; padding:10px 12px;"
      ),
      tags$div(
        style = paste0("color:", risk_color, "; font-size:20px; font-weight:700;"),
        paste0(sim$vulnerable_pct, "%")
      ),
      tags$small(
        paste0(
          sim$vulnerable_records, " / ", sim$total_records,
          " rows are below k=", sim$k_target
        ),
        
      )
    )
  })

  output$attack_groups_tbl <- renderDT({
    sim <- attack_sim()
    if (is.null(sim) || nrow(sim$high_risk_groups) == 0) {
      return(datatable(
        data.frame(message = "No high-risk groups detected for the selected k/columns."),
        rownames = FALSE,
        options = dt_opts(page_len = 5, show_search = FALSE)
      ))
    }

    datatable(
      sim$high_risk_groups,
      rownames = FALSE,
      class = "compact",
      options = dt_opts(page_len = 8, show_search = FALSE)
    )
  })

  output$utility_summary_ui <- renderUI({
    us <- tryCatch(utility_scores(), error = function(e) NULL)
    if (is.null(us) || nrow(us) == 0) {
      return(tags$small("Apply masking to calculate utility retention."))
    }

    avg_score <- round(mean(us$score))
    color <- if (avg_score >= 80) {
      "#0f9d58"
    } else if (avg_score >= 60) {
      "#f7971e"
    } else {
      "#dc2626"
    }

    tags$div(
      style = paste0(
        "background:", color, "1A; border:1px solid ", color,
        "; border-radius:10px; padding:10px 12px;"
      ),
      tags$div(
        style = paste0("color:", color, "; font-size:20px; font-weight:700;"),
        paste0(avg_score, " / 100")
      ),
      tags$small("Average post-mask utility on numeric masked columns")
    )
  })

  output$utility_tbl <- renderDT({
    us <- tryCatch(utility_scores(), error = function(e) NULL)
    if (is.null(us) || nrow(us) == 0) {
      return(datatable(
        data.frame(message = "No numeric masked columns available for utility scoring."),
        rownames = FALSE,
        options = dt_opts(page_len = 5, show_search = FALSE)
      ))
    }

    datatable(
      us,
      rownames = FALSE,
      class = "compact",
      options = dt_opts(page_len = 8, show_search = FALSE)
    )
  })

  compliance_map <- eventReactive(input$btn_generate_compliance, {
    req(rv$raw)
    withProgress(message = "Building regulatory mapping...", value = 0.5, {
      current_risk <- tryCatch(risk_scores(), error = function(e) NULL)
      if (is.null(current_risk)) {
        current_risk <- score_dataset_risk(rv$raw)
      }
      build_compliance_map(rv$raw, rv$rules, current_risk)
    })
  })

  output$compliance_summary_ui <- renderUI({
    cm <- compliance_map()
    if (is.null(cm) || nrow(cm) == 0) {
      return(tags$small("Generate mapping after uploading data."))
    }

    covered <- sum(cm$status == "Covered")
    total <- nrow(cm)
    pct <- round(100 * covered / max(1, total), 1)

    tags$div(
      style = "display:flex; gap:10px; flex-wrap:wrap;",
      tags$span(paste0("Coverage: ", pct, "%"),
        style = "background:#0f9d581A; border:1px solid #0f9d58; color:#0f9d58; padding:5px 10px; border-radius:14px;"
      ),
      tags$span(paste0("Controls: ", total),
        style = "background:#0ea5a31A; border:1px solid #0ea5a3; color:#0f766e; padding:5px 10px; border-radius:14px;"
      ),
      tags$span(paste0("Action needed: ", sum(cm$status == "Action Needed")),
        style = "background:#ff7a181A; border:1px solid #ff7a18; color:#d06816; padding:5px 10px; border-radius:14px;"
      )
    )
  })

  output$compliance_tbl <- renderDT({
    cm <- compliance_map()
    if (is.null(cm) || nrow(cm) == 0) {
      return(datatable(
        data.frame(message = "No compliance mapping available yet."),
        rownames = FALSE,
        options = dt_opts(page_len = 5, show_search = FALSE)
      ))
    }

    datatable(cm,
      rownames = FALSE,
      class = "compact",
      options = dt_opts(page_len = 10, show_search = TRUE)
    )
  })

  executive_metrics <- reactive({
    req(rv$raw)

    rs <- tryCatch(risk_scores(), error = function(e) NULL)
    if (is.null(rs)) {
      rs <- score_dataset_risk(rv$raw)
    }

    es <- tryCatch(eff_scores(), error = function(e) NULL)
    sim <- tryCatch(attack_sim(), error = function(e) NULL)
    if (is.null(sim)) {
      default_quasi <- grep(
        "age|city|zip|postal|gender|department|status|dob|birth|date",
        names(rv$raw),
        ignore.case = TRUE, value = TRUE
      )
      sim <- analyze_k_anonymity(rv$raw, head(default_quasi, 4), k_target = 5)
    }

    us <- tryCatch(utility_scores(), error = function(e) NULL)
    cm <- tryCatch(compliance_map(), error = function(e) NULL)
    if (is.null(cm)) {
      cm <- build_compliance_map(rv$raw, rv$rules, rs)
    }

    list(
      rows = nrow(rv$raw),
      cols = ncol(rv$raw),
      rules = length(rv$rules),
      risk = overall_risk(rs),
      effectiveness = if (!is.null(es) && nrow(es) > 0) round(mean(es$score)) else 0,
      attack_vulnerable_pct = if (!is.null(sim)) sim$vulnerable_pct else 100,
      utility = if (!is.null(us) && nrow(us) > 0) round(mean(us$score)) else 0,
      compliance_coverage = if (!is.null(cm) && nrow(cm) > 0) {
        round(100 * mean(cm$status == "Covered"), 1)
      } else {
        0
      }
    )
  })

  output$exec_overview_ui <- renderUI({
    m <- executive_metrics()
    fluidRow(
      column(3, div(
        class = "info-box",
        div(class = "info-box-icon", icon("exclamation-triangle")),
        div(
          class = "info-box-content",
          tags$span(class = "info-box-text", "Risk Score"),
          tags$span(class = "info-box-number", m$risk)
        )
      )),
      column(3, div(
        class = "info-box",
        div(class = "info-box-icon", icon("shield-alt")),
        div(
          class = "info-box-content",
          tags$span(class = "info-box-text", "Mask Effectiveness"),
          tags$span(class = "info-box-number", m$effectiveness)
        )
      )),
      column(3, div(
        class = "info-box",
        div(class = "info-box-icon", icon("user-secret")),
        div(
          class = "info-box-content",
          tags$span(class = "info-box-text", "Attack Vulnerable %"),
          tags$span(class = "info-box-number", paste0(m$attack_vulnerable_pct, "%"))
        )
      )),
      column(3, div(
        class = "info-box",
        div(class = "info-box-icon", icon("balance-scale")),
        div(
          class = "info-box-content",
          tags$span(class = "info-box-text", "Compliance Coverage"),
          tags$span(class = "info-box-number", paste0(m$compliance_coverage, "%"))
        )
      ))
    )
  })

  output$exec_story_ui <- renderUI({
    m <- executive_metrics()
    tags$div(
      style = "background:#ffffff; border:1px solid #d5deeb; border-radius:12px; padding:16px;",
      tags$h4("Project Innovation Story", style = "margin-top:0;"),
      tags$ul(
        tags$li("Adaptive recommender proposes masking strategies per column from pattern + risk semantics."),
        tags$li(paste0("Current rules: ", m$rules, " across ", m$cols, " columns.")),
        tags$li(paste0("Simulated attack exposure: ", m$attack_vulnerable_pct, "% vulnerable records under k-anonymity test.")),
        tags$li(paste0("Utility retention score: ", m$utility, "/100 after masking.")),
        tags$li("Automatic control mapping aligns transformations to GDPR, HIPAA, and PCI-DSS requirements.")
      )
    )
  })

  output$dl_exec_report <- downloadHandler(
    filename = function() paste0("executive_innovation_brief_", Sys.Date(), ".html"),
    content = function(f) {
      html <- generate_executive_report_html(executive_metrics())
      writeLines(html, f)
      log_event("Executive Brief Downloaded", details = "Innovation summary HTML")
    }
  )
}
