# ============================================================
#  R/innovation.R  —  Recommender + Compliance + Executive Report
# ============================================================

detect_delimiter_auto <- function(path) {
    first_line <- readLines(path, n = 1, warn = FALSE, encoding = "UTF-8")
    if (length(first_line) == 0 || nchar(first_line) == 0) {
        return(",")
    }

    counts <- c(
        comma = stringr::str_count(first_line, ","),
        tab = stringr::str_count(first_line, "\\t"),
        semicolon = stringr::str_count(first_line, ";"),
        pipe = stringr::str_count(first_line, "\\|")
    )

    pick <- names(which.max(counts))[1]
    switch(pick,
        comma = ",",
        tab = "\t",
        semicolon = ";",
        pipe = "|",
        ","
    )
}

recommend_mask_for_column <- function(col_name, col_values, risk_score = NA_integer_) {
    key <- tolower(gsub("[^a-z0-9]", "", col_name))
    vals <- as.character(col_values[!is.na(col_values)])
    vals <- head(vals, 50)

    email_hit <- if (length(vals) > 0) {
        mean(grepl("^[A-Za-z0-9._%+-]+@[A-Za-z0-9.-]+\\.[A-Za-z]{2,}$", vals))
    } else {
        0
    }

    phone_hit <- if (length(vals) > 0) {
        mean(grepl("^[+]?[(]?[0-9]{1,4}[)]?[- ./0-9]{7,15}$", vals))
    } else {
        0
    }

    cc_hit <- if (length(vals) > 0) {
        mean(grepl("^[0-9]{4}[- ]?[0-9]{4}[- ]?[0-9]{4}[- ]?[0-9]{4}$", vals))
    } else {
        0
    }

    pick <- list(mask_type = "partial", reason = "Default conservative masking", confidence = 0.55)

    if (grepl("password|passwd|secret|apikey|token", key)) {
        pick <- list(mask_type = "hash", reason = "Credentials should be non-reversible", confidence = 0.98)
    } else if (email_hit >= 0.45 || grepl("email|mail", key)) {
        pick <- list(mask_type = "email_mask", reason = "Email pattern detected", confidence = 0.93)
    } else if (phone_hit >= 0.45 || grepl("phone|mobile|tel|fax", key)) {
        pick <- list(mask_type = "phone_mask", reason = "Phone pattern detected", confidence = 0.92)
    } else if (cc_hit >= 0.35 || grepl("card|credit|pan|cvv", key)) {
        pick <- list(mask_type = "cc_mask", reason = "Payment data detected", confidence = 0.98)
    } else if (grepl("name|firstname|lastname|fullname|customer|employee|patient|user", key)) {
        pick <- list(mask_type = "pseudonym", reason = "Identity field should preserve readability", confidence = 0.9)
    } else if (grepl("ip|ipaddress", key)) {
        pick <- list(mask_type = "ip_mask", reason = "Network identifier detected", confidence = 0.9)
    } else if (grepl("dob|birth|date|timestamp|created|updated|hired", key) || inherits(col_values, "Date")) {
        pick <- list(mask_type = "date_shift", reason = "Temporal attribute should be offset", confidence = 0.82)
    } else if (is.numeric(col_values) && grepl("salary|income|wage|amount|price|balance", key)) {
        pick <- list(mask_type = "noise", reason = "Financial values need statistical obfuscation", confidence = 0.86)
    } else if (grepl("id|identifier|account|iban|passport|ssn|tax", key)) {
        pick <- list(mask_type = "tokenize", reason = "Identifier field should be tokenized", confidence = 0.89)
    } else if (!is.na(risk_score) && risk_score >= 75) {
        pick <- list(mask_type = "redact", reason = "High-risk column gets strong suppression", confidence = 0.8)
    }

    pick
}

build_recommended_rules <- function(df, risk_df = NULL, existing_cols = character(0)) {
    if (is.null(df) || nrow(df) == 0) {
        return(list())
    }

    if (is.null(risk_df)) {
        risk_df <- score_dataset_risk(df)
    }

    auto_map <- auto_detect_sensitive(df)
    auto_named <- setNames(lapply(auto_map, `[[`, "mask_type"), lapply(auto_map, `[[`, "column"))

    recs <- list()
    for (cn in names(df)) {
        if (cn %in% existing_cols) next

        rscore <- risk_df$score[match(cn, risk_df$column)]
        rule_pick <- recommend_mask_for_column(cn, df[[cn]], rscore)

        if (cn %in% names(auto_named)) {
            rule_pick$mask_type <- auto_named[[cn]][[1]]
            rule_pick$reason <- paste0("Pattern-aware suggestion + ", rule_pick$reason)
            rule_pick$confidence <- min(0.99, rule_pick$confidence + 0.06)
        }

        if (!is.na(rscore) && rscore < 35 && rule_pick$mask_type %in% c("partial", "shuffle")) {
            next
        }

        recs[[length(recs) + 1]] <- list(
            column = cn,
            mask_type = rule_pick$mask_type,
            reason = rule_pick$reason,
            confidence = round(rule_pick$confidence, 2)
        )
    }

    recs
}

build_compliance_map <- function(df, rules, risk_df = NULL) {
    if (is.null(df) || nrow(df) == 0) {
        return(data.frame())
    }

    if (is.null(risk_df)) {
        risk_df <- score_dataset_risk(df)
    }

    rule_lookup <- list()
    if (length(rules) > 0) {
        for (r in rules) {
            rule_lookup[[r$column]] <- r$type
        }
    }

    detected <- auto_detect_sensitive(df)
    detected_cols <- unique(vapply(detected, `[[`, character(1), "column"))

    candidate_cols <- unique(c(
        names(rule_lookup),
        detected_cols,
        risk_df$column[risk_df$level %in% c("HIGH", "MEDIUM")]
    ))

    rows <- list()
    for (cn in candidate_cols) {
        key <- tolower(gsub("[^a-z0-9]", "", cn))
        tech <- rule_lookup[[cn]] %||% "(not assigned)"
        risk_level <- risk_df$level[match(cn, risk_df$column)] %||% "UNKNOWN"

        needs_pci <- grepl("card|credit|pan|cvv", key)
        needs_hipaa <- grepl("name|dob|birth|phone|email|address|zip|patient|ssn", key)
        needs_gdpr <- risk_level %in% c("HIGH", "MEDIUM")

        if (!needs_pci && !needs_hipaa && !needs_gdpr) next

        is_protected <- tech != "(not assigned)"
        status <- if (is_protected) "Covered" else "Action Needed"

        if (needs_gdpr) {
            rows[[length(rows) + 1]] <- data.frame(
                column = cn,
                technique = tech,
                risk_level = risk_level,
                framework = "GDPR",
                control = "Art.25/32 Data Protection by Design",
                status = status,
                recommendation = if (is_protected) {
                    "Masking rule applied"
                } else {
                    "Assign masking to reduce re-identification risk"
                },
                stringsAsFactors = FALSE
            )
        }

        if (needs_hipaa) {
            rows[[length(rows) + 1]] <- data.frame(
                column = cn,
                technique = tech,
                risk_level = risk_level,
                framework = "HIPAA",
                control = "Safe Harbor Identifier De-identification",
                status = status,
                recommendation = if (is_protected) {
                    "Identifier is being transformed"
                } else {
                    "Apply redaction/hash/pseudonymization"
                },
                stringsAsFactors = FALSE
            )
        }

        if (needs_pci) {
            pci_ok <- tech %in% c("cc_mask", "tokenize", "hash", "redact", "nullify")
            rows[[length(rows) + 1]] <- data.frame(
                column = cn,
                technique = tech,
                risk_level = risk_level,
                framework = "PCI-DSS",
                control = "Req 3.4 PAN Rendered Unreadable",
                status = if (pci_ok) "Covered" else "Action Needed",
                recommendation = if (pci_ok) {
                    "PAN protection strategy aligned"
                } else {
                    "Use card mask/tokenization/hashing"
                },
                stringsAsFactors = FALSE
            )
        }
    }

    if (length(rows) == 0) {
        return(data.frame())
    }

    out <- do.call(rbind, rows)
    out[order(out$status, out$framework, out$column), , drop = FALSE]
}

generate_executive_report_html <- function(metrics) {
    sprintf(
        '<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="UTF-8">
<meta name="viewport" content="width=device-width,initial-scale=1">
<title>DataMask Pro Executive Innovation Brief</title>
<style>
  body { font-family: "Segoe UI", sans-serif; background:#f3f6fb; color:#132238; padding:32px; }
  .hero { background:linear-gradient(135deg,#0f766e,#0ea5a3); color:#fff; border-radius:14px; padding:24px; }
  .hero h1 { margin:0 0 4px; font-size:28px; }
  .hero p { margin:0; opacity:.95; }
  .grid { margin-top:18px; display:grid; grid-template-columns:repeat(auto-fit,minmax(190px,1fr)); gap:12px; }
  .card { background:#fff; border:1px solid #d5deeb; border-radius:12px; padding:16px; }
  .num { font-size:30px; font-weight:700; color:#0f766e; }
  .lbl { font-size:12px; color:#5f7288; text-transform:uppercase; letter-spacing:.06em; }
  .section { margin-top:24px; background:#fff; border:1px solid #d5deeb; border-radius:12px; padding:16px; }
  ul { margin-top:8px; line-height:1.7; }
  .f { margin-top:28px; font-size:11px; color:#74859a; }
</style>
</head>
<body>
<div class="hero">
  <h1>DataMask Pro Executive Innovation Brief</h1>
  <p>Generated: %s</p>
</div>
<div class="grid">
  <div class="card"><div class="num">%s</div><div class="lbl">Rows</div></div>
  <div class="card"><div class="num">%s</div><div class="lbl">Columns</div></div>
  <div class="card"><div class="num">%s</div><div class="lbl">Rules Applied</div></div>
  <div class="card"><div class="num">%s</div><div class="lbl">Risk Score</div></div>
  <div class="card"><div class="num">%s</div><div class="lbl">Masking Effectiveness</div></div>
  <div class="card"><div class="num">%s%%</div><div class="lbl">Attack Vulnerable Records</div></div>
  <div class="card"><div class="num">%s</div><div class="lbl">Utility Retention</div></div>
  <div class="card"><div class="num">%s%%</div><div class="lbl">Compliance Coverage</div></div>
</div>
<div class="section">
  <h3>Innovation Highlights</h3>
  <ul>
    <li>Adaptive masking recommender suggests rule type per column from risk, pattern, and semantics.</li>
    <li>Re-identification attack simulation estimates k-anonymity vulnerability using selected quasi-identifiers.</li>
    <li>Utility retention score quantifies analytical usability after masking on numeric features.</li>
    <li>Automatic regulatory mapper links columns and techniques to GDPR, HIPAA, and PCI-DSS controls.</li>
  </ul>
</div>
<div class="f">DataMask Pro · Local-first data protection analytics</div>
</body>
</html>',
        format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
        format(metrics$rows, big.mark = ","),
        metrics$cols,
        metrics$rules,
        metrics$risk,
        metrics$effectiveness,
        metrics$attack_vulnerable_pct,
        metrics$utility,
        metrics$compliance_coverage
    )
}
