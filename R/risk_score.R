# ============================================================
#  R/risk_score.R
#  Innovation #1 : Privacy Risk Score    (before masking)
#  Innovation #2 : Masking Effectiveness Score (after masking)
# ============================================================

# ── PRIVACY RISK SCORING ────────────────────────────────────
# Each column gets scored 0-100. Score is built from 4 signals:
#   1. Column name matches known PII keywords       (0-40 pts)
#   2. Uniqueness ratio  (high unique = high risk)  (0-30 pts)
#   3. Value pattern match (email, phone, SSN …)    (0-20 pts)
#   4. Data type sensitivity                        (0-10 pts)

.pii_keywords_risk <- list(
  # weight 40 — direct identifiers
  high = c(
    "ssn", "sin", "passport", "nationalid", "taxid", "nin", "dob", "birthdate",
    "dateofbirth", "creditcard", "cardnumber", "pan", "cvv", "password",
    "passwd", "secret", "salary", "income", "wage", "account", "iban", "swift"
  ),
  # weight 25 — quasi identifiers
  medium = c(
    "name", "firstname", "lastname", "fullname", "email", "phone", "mobile",
    "address", "street", "zip", "postal", "city", "gender", "race", "age",
    "ip", "ipaddress", "username", "userid", "employeeid", "patientid"
  ),
  # weight 10 — low risk contextual
  low = c(
    "date", "timestamp", "created", "modified", "hired", "department",
    "country", "region", "state", "code", "status", "type", "category"
  )
)

.pii_patterns <- list(
  email  = list(pat = "^[A-Za-z0-9._%+-]+@[A-Za-z0-9.-]+\\.[A-Za-z]{2,}$", score = 20),
  phone  = list(pat = "^[+]?[(]?[0-9]{1,4}[)]?[- ./0-9]{7,15}$", score = 18),
  ssn    = list(pat = "^\\d{3}-\\d{2}-\\d{4}$", score = 20),
  cc     = list(pat = "^[0-9]{4}[- ]?[0-9]{4}[- ]?[0-9]{4}[- ]?[0-9]{4}$", score = 20),
  ip     = list(pat = "^\\d{1,3}\\.\\d{1,3}\\.\\d{1,3}\\.\\d{1,3}$", score = 15),
  date   = list(pat = "^\\d{4}-\\d{2}-\\d{2}$", score = 8)
)

score_column_risk <- function(col_name, col_values) {
  key <- tolower(gsub("[^a-z0-9]", "", col_name))
  non_na <- col_values[!is.na(col_values)]
  n_total <- length(col_values)
  n_valid <- length(non_na)
  score <- 0L
  reasons <- character(0)

  # ── Signal 1: keyword match ─────────────────────────────
  if (any(vapply(.pii_keywords_risk$high, function(k) {
    grepl(k, key, fixed = TRUE)
  }, logical(1)))) {
    score <- score + 40L
    reasons <- c(reasons, "Column name matches high-risk PII keyword")
  } else if (any(vapply(.pii_keywords_risk$medium, function(k) {
    grepl(k, key, fixed = TRUE)
  }, logical(1)))) {
    score <- score + 25L
    reasons <- c(reasons, "Column name matches quasi-identifier keyword")
  } else if (any(vapply(.pii_keywords_risk$low, function(k) {
    grepl(k, key, fixed = TRUE)
  }, logical(1)))) {
    score <- score + 10L
    reasons <- c(reasons, "Column name matches low-risk contextual keyword")
  }

  # ── Signal 2: uniqueness ratio ───────────────────────────
  if (n_valid > 0) {
    uniq_ratio <- length(unique(non_na)) / n_valid
    uniq_pts <- as.integer(round(uniq_ratio * 30))
    score <- score + uniq_pts
    if (uniq_ratio > 0.9) {
      reasons <- c(reasons, paste0("Very high uniqueness (", round(uniq_ratio * 100), "%) — easy to re-identify"))
    } else if (uniq_ratio > 0.5) {
      reasons <- c(reasons, paste0("Moderate uniqueness (", round(uniq_ratio * 100), "%)"))
    }
  }

  # ── Signal 3: value pattern matching ─────────────────────
  if (n_valid >= 5) {
    sample_v <- as.character(head(non_na, 50))
    for (nm in names(.pii_patterns)) {
      p <- .pii_patterns[[nm]]
      if (mean(grepl(p$pat, sample_v)) >= 0.5) {
        score <- score + p$score
        reasons <- c(reasons, paste0("Values match ", nm, " pattern"))
        break
      }
    }
  }

  # ── Signal 4: data type sensitivity ──────────────────────
  type_pts <- if (is.numeric(col_values)) {
    5L
  } else if (inherits(col_values, "Date")) {
    8L
  } else {
    10L
  } # character — most flexible for PII
  score <- score + type_pts
  reasons <- c(reasons, paste0("Data type: ", col_class_label(col_values)))

  # Cap at 100
  score <- min(score, 100L)

  # Risk level label
  level <- if (score >= 70) {
    "HIGH"
  } else if (score >= 40) {
    "MEDIUM"
  } else {
    "LOW"
  }

  list(score = score, level = level, reasons = reasons)
}

# Run scoring across whole data frame
score_dataset_risk <- function(df) {
  results <- lapply(names(df), function(cn) {
    r <- score_column_risk(cn, df[[cn]])
    data.frame(
      column = cn,
      score = r$score,
      level = r$level,
      reasons = paste(r$reasons, collapse = " | "),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, results)
}

# Overall dataset risk (weighted average, skewed by max)
overall_risk <- function(risk_df) {
  if (is.null(risk_df) || nrow(risk_df) == 0) {
    return(0)
  }
  # Mean of top-3 scores + overall mean, averaged — punishes bad worst-case
  top3 <- mean(sort(risk_df$score, decreasing = TRUE)[1:min(3, nrow(risk_df))])
  avg <- mean(risk_df$score)
  round((top3 * 0.6 + avg * 0.4))
}


# ── MASKING EFFECTIVENESS SCORING ───────────────────────────
# Compares original vs masked column and scores how well
# the masking hides the original values. 0 = no change, 100 = perfect.

.technique_base_score <- c(
  redact     = 100L, nullify    = 100L,
  hash       = 95L,  tokenize   = 92L,
  pseudonym  = 85L,  fpe        = 80L,
  email_mask = 75L,  phone_mask = 75L,
  cc_mask    = 90L,  ip_mask    = 70L,
  partial    = 60L,  date_shift = 55L,
  noise      = 50L,  generalize = 55L,
  shuffle    = 45L
)

score_masking_effectiveness <- function(original, masked, technique) {
  non_na_orig <- original[!is.na(original)]
  non_na_masked <- masked[!is.na(masked)]
  n <- min(length(non_na_orig), length(non_na_masked))

  if (n == 0) {
    return(list(score = 0L, details = "No data to evaluate"))
  }

  details <- character(0)

  # Base score from technique type
  base <- as.integer(.technique_base_score[technique] %||% 50L)

  # ── Check 1: what % of values actually changed ───────────
  pct_changed <- mean(as.character(non_na_orig[1:n]) !=
    as.character(non_na_masked[1:n]), na.rm = TRUE)
  change_pts <- as.integer(round(pct_changed * 20))
  details <- c(
    details,
    paste0(round(pct_changed * 100), "% of values were changed")
  )

  # ── Check 2: original values still visible? ──────────────
  # For partial masking, check how much is revealed
  if (technique == "partial" && is.character(non_na_orig)) {
    orig_lens <- nchar(as.character(non_na_orig[1:min(20, n)]))
    mask_stars <- sapply(
      as.character(non_na_masked[1:min(20, n)]),
      function(x) sum(strsplit(x, "")[[1]] == "*")
    )
    pct_hidden <- mean(mask_stars / pmax(orig_lens, 1), na.rm = TRUE)
    base <- as.integer(base * pct_hidden)
    details <- c(details, paste0(round(pct_hidden * 100), "% of characters hidden"))
  }

  # ── Check 3: uniqueness preserved (shuffled data is weak) ─
  orig_uniq <- length(unique(non_na_orig))
  masked_uniq <- length(unique(non_na_masked[!is.na(non_na_masked)]))
  if (technique == "shuffle" && orig_uniq == masked_uniq) {
    details <- c(details, "All original values still present (shuffled only)")
    base <- as.integer(base * 0.85)
  }

  # ── Final score ───────────────────────────────────────────
  score <- min(100L, as.integer((base * 0.8) + (change_pts * 0.2)))

  level <- if (score >= 80) {
    "STRONG"
  } else if (score >= 55) {
    "MODERATE"
  } else {
    "WEAK"
  }

  list(
    score = score, level = level,
    details = paste(details, collapse = " | ")
  )
}

# Run effectiveness across all masked columns
score_all_effectiveness <- function(original_df, masked_df, rules) {
  if (is.null(original_df) || is.null(masked_df) ||
    length(rules) == 0) {
    return(NULL)
  }

  results <- lapply(rules, function(r) {
    col <- r$column
    if (!col %in% names(original_df) || !col %in% names(masked_df)) {
      return(NULL)
    }
    eff <- score_masking_effectiveness(
      original_df[[col]], masked_df[[col]], r$type
    )
    data.frame(
      column = col,
      technique = r$type,
      score = eff$score,
      level = eff$level,
      details = eff$details,
      stringsAsFactors = FALSE
    )
  })
  results <- Filter(Negate(is.null), results)
  if (length(results) == 0) {
    return(NULL)
  }
  do.call(rbind, results)
}


# ── INNOVATION 3: RE-IDENTIFICATION ATTACK SIMULATOR ──────
# Simulates linkage risk via quasi-identifiers using k-anonymity.
analyze_k_anonymity <- function(df, quasi_cols, k_target = 5L) {
  if (is.null(df) || nrow(df) == 0 || length(quasi_cols) == 0) {
    return(NULL)
  }

  valid_cols <- quasi_cols[quasi_cols %in% names(df)]
  if (length(valid_cols) == 0) {
    return(NULL)
  }

  k_target <- max(1L, as.integer(k_target %||% 5L))
  tmp <- df[, valid_cols, drop = FALSE]

  # Build equivalence-class key from selected quasi-identifiers.
  key <- apply(tmp, 1, function(row_vals) {
    paste(ifelse(is.na(row_vals), "<NA>", as.character(row_vals)), collapse = "||")
  })

  class_sizes <- table(key)
  record_group_size <- as.integer(class_sizes[key])
  vulnerable <- record_group_size < k_target

  groups_df <- data.frame(
    group_key = names(class_sizes),
    group_size = as.integer(class_sizes),
    stringsAsFactors = FALSE
  )
  groups_df <- groups_df[order(groups_df$group_size, decreasing = FALSE), , drop = FALSE]

  list(
    quasi_cols = valid_cols,
    k_target = k_target,
    total_records = nrow(df),
    unique_groups = length(class_sizes),
    min_k = min(record_group_size),
    median_k = as.numeric(stats::median(record_group_size)),
    vulnerable_records = sum(vulnerable),
    vulnerable_pct = round(100 * mean(vulnerable), 1),
    high_risk_groups = head(groups_df[groups_df$group_size < k_target, , drop = FALSE], 100)
  )
}


# ── INNOVATION 4: DATA UTILITY RETENTION SCORE ─────────────
# Quantifies analytical usefulness after masking on numeric fields.
score_utility_retention <- function(original_df, masked_df, rules) {
  if (is.null(original_df) || is.null(masked_df) || length(rules) == 0) {
    return(NULL)
  }

  rule_cols <- unique(vapply(rules, `[[`, character(1), "column"))
  rule_cols <- rule_cols[rule_cols %in% names(original_df) & rule_cols %in% names(masked_df)]

  if (length(rule_cols) == 0) {
    return(NULL)
  }

  rows <- lapply(rule_cols, function(col) {
    o <- suppressWarnings(as.numeric(original_df[[col]]))
    m <- suppressWarnings(as.numeric(masked_df[[col]]))

    keep <- !is.na(o) & !is.na(m)
    if (sum(keep) < 5) {
      return(NULL)
    }

    o2 <- o[keep]
    m2 <- m[keep]

    mean_o <- mean(o2)
    mean_m <- mean(m2)
    sd_o <- stats::sd(o2)
    sd_m <- stats::sd(m2)
    corr <- suppressWarnings(stats::cor(o2, m2))

    mean_delta <- if (isTRUE(all.equal(mean_o, 0))) {
      abs(mean_m - mean_o) * 100
    } else {
      abs(mean_m - mean_o) / abs(mean_o) * 100
    }

    sd_delta <- if (isTRUE(all.equal(sd_o, 0))) {
      abs(sd_m - sd_o) * 100
    } else {
      abs(sd_m - sd_o) / abs(sd_o) * 100
    }

    corr_penalty <- if (is.na(corr)) 100 else (1 - max(min(corr, 1), -1)) * 50
    score <- round(max(0, 100 - mean(c(mean_delta, sd_delta, corr_penalty), na.rm = TRUE)))

    level <- if (score >= 80) {
      "HIGH"
    } else if (score >= 60) {
      "MEDIUM"
    } else {
      "LOW"
    }

    data.frame(
      column = col,
      score = score,
      level = level,
      mean_delta_pct = round(mean_delta, 2),
      sd_delta_pct = round(sd_delta, 2),
      correlation = round(corr, 3),
      compared_rows = length(o2),
      stringsAsFactors = FALSE
    )
  })

  rows <- Filter(Negate(is.null), rows)
  if (length(rows) == 0) {
    return(NULL)
  }

  out <- do.call(rbind, rows)
  out[order(-out$score), , drop = FALSE]
}
