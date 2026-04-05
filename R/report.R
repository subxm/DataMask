# ============================================================
#  R/report.R  —  HTML Masking Report Generator
# ============================================================

generate_html_report <- function(raw_data, masked_data, rules, audit_log) {

  fmt_num <- function(x) format(x, big.mark = ",")

  # ── Rules table ─────────────────────────────────────────
  rules_html <- if (length(rules) == 0) {
    "<p style='color:#aaa;'>No masking rules were applied.</p>"
  } else {
    rows <- vapply(rules, function(r) {
      opts_str <- if (length(r$options) > 0)
        paste(names(r$options), unlist(r$options), sep = " = ", collapse = " | ")
      else "Default options"
      sprintf(
        "<tr><td>%s</td><td><span class='badge'>%s</span></td><td>%s</td><td>%s</td></tr>",
        htmltools::htmlEscape(r$column),
        htmltools::htmlEscape(r$type),
        htmltools::htmlEscape(opts_str),
        format(r$added_at, "%H:%M:%S")
      )
    }, character(1))
    paste0(
      "<table class='rt'><thead><tr>",
      "<th>Column</th><th>Technique</th><th>Options</th><th>Added</th>",
      "</tr></thead><tbody>", paste(rows, collapse = ""), "</tbody></table>"
    )
  }

  # ── Audit table ─────────────────────────────────────────
  audit_html <- if (nrow(audit_log) == 0) {
    "<p style='color:#aaa;'>No audit entries recorded.</p>"
  } else {
    rows <- apply(audit_log, 1, function(r) {
      sprintf("<tr><td>%s</td><td>%s</td><td>%s</td><td>%s</td></tr>",
        htmltools::htmlEscape(r["timestamp"]),
        htmltools::htmlEscape(r["action"]),
        htmltools::htmlEscape(r["column"]),
        htmltools::htmlEscape(r["details"]))
    })
    paste0(
      "<table class='rt'><thead><tr>",
      "<th>Timestamp</th><th>Action</th><th>Column</th><th>Details</th>",
      "</tr></thead><tbody>", paste(rows, collapse = ""), "</tbody></table>"
    )
  }

  # ── Column coverage ─────────────────────────────────────
  total_cols  <- if (!is.null(raw_data)) ncol(raw_data) else 0L
  masked_cols <- length(unique(vapply(rules, `[[`, character(1), "column")))
  coverage    <- if (total_cols > 0) round(100 * masked_cols / total_cols, 1) else 0

  # ── Assemble HTML ────────────────────────────────────────
  sprintf('<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="UTF-8">
<meta name="viewport" content="width=device-width,initial-scale=1">
<title>DataMask Pro — Masking Report</title>
<style>
  *, *::before, *::after { box-sizing: border-box; margin: 0; padding: 0; }
  body { font-family: "Segoe UI", system-ui, sans-serif;
         background: #1a1a2e; color: #e0e0e0; padding: 40px 60px; line-height: 1.6; }
  h1 { color: #e94560; font-size: 2rem; margin-bottom: 4px; }
  h2 { color: #00b09b; font-size: 1.2rem; margin: 32px 0 12px;
       border-bottom: 2px solid #e94560; padding-bottom: 6px; }
  .subtitle { color: #888; font-size: 0.9rem; margin-bottom: 32px; }
  .stats { display: flex; gap: 16px; flex-wrap: wrap; margin-bottom: 32px; }
  .stat { background: #16213e; border-top: 3px solid #e94560; border-radius: 8px;
          padding: 20px 28px; min-width: 140px; text-align: center; }
  .stat .num { font-size: 2.2rem; font-weight: 700; color: #e94560; }
  .stat .lbl { font-size: 0.8rem; color: #888; margin-top: 4px; }
  .badge { background: #e94560; color: #fff; padding: 2px 10px;
           border-radius: 12px; font-size: 11px; white-space: nowrap; }
  table.rt { width: 100%%; border-collapse: collapse; font-size: 13px;
             background: #16213e; border-radius: 8px; overflow: hidden; }
  table.rt thead tr { background: #0f3460; }
  table.rt th { padding: 10px 14px; text-align: left; color: #f0f0f0;
                font-weight: 600; white-space: nowrap; }
  table.rt td { padding: 8px 14px; border-bottom: 1px solid #0f3460; vertical-align: top; }
  table.rt tbody tr:hover td { background: #0f3460; }
  .coverage-bar { height: 12px; background: #0f3460; border-radius: 6px;
                  overflow: hidden; margin: 8px 0 4px; }
  .coverage-fill { height: 100%%; background: linear-gradient(90deg,#e94560,#f7971e);
                   border-radius: 6px; transition: width 0.4s; }
  footer { margin-top: 48px; color: #555; font-size: 11px; border-top: 1px solid #2a2a4a;
           padding-top: 16px; }
</style>
</head>
<body>

<h1>🛡 DataMask Pro — Masking Report</h1>
<p class="subtitle">Generated: %s &nbsp;|&nbsp; All processing was performed locally. No data left your machine.</p>

<div class="stats">
  <div class="stat"><div class="num">%s</div><div class="lbl">Rows Processed</div></div>
  <div class="stat"><div class="num">%s</div><div class="lbl">Total Columns</div></div>
  <div class="stat"><div class="num">%s</div><div class="lbl">Masked Columns</div></div>
  <div class="stat"><div class="num">%s%%</div><div class="lbl">Coverage</div></div>
  <div class="stat"><div class="num">%s</div><div class="lbl">Rules Applied</div></div>
  <div class="stat"><div class="num">%s</div><div class="lbl">Audit Events</div></div>
</div>

<div class="coverage-bar">
  <div class="coverage-fill" style="width:%s%%"></div>
</div>
<p style="font-size:12px;color:#888;">Column masking coverage: %s%% (%s of %s columns masked)</p>

<h2>Masking Rules</h2>
%s

<h2>Audit Log</h2>
%s

<footer>
  DataMask Pro &nbsp;|&nbsp; Built with R + Shiny &nbsp;|&nbsp;
  Supports GDPR, HIPAA (Safe Harbor), and PCI-DSS requirements.
</footer>
</body>
</html>',
    format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    if (!is.null(raw_data)) fmt_num(nrow(raw_data)) else "—",
    total_cols,
    masked_cols,
    coverage,
    length(rules),
    nrow(audit_log),
    coverage, coverage, masked_cols, total_cols,
    rules_html, audit_html
  )
}
