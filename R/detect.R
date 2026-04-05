# ============================================================
#  R/detect.R  --  Auto-detect sensitive columns
# ============================================================

# Keyword -> suggested mask type mapping
.name_keywords <- list(
  email_mask = c("email", "e_mail", "emailaddress", "mail"),
  phone_mask = c("phone", "mobile", "telephone", "tel", "cell", "phonenumber", "fax"),
  cc_mask    = c("card", "credit", "creditcard", "cardnumber", "cc", "pan"),
  pseudonym  = c("name", "firstname", "lastname", "fullname", "username",
                 "user", "patient", "customer", "employee", "person"),
  ip_mask    = c("ip", "ipaddress", "ip_address", "remoteaddr"),
  hash       = c("password", "passwd", "pwd", "secret", "ssn", "sin",
                 "nationalid", "taxid", "nin"),
  redact     = c("address", "street", "zip", "postal", "dob", "birthdate",
                 "dateofbirth", "gender", "race", "salary"),
  date_shift = c("date", "created", "modified", "updated", "timestamp",
                 "hired", "joined", "enrolled")
)

# Value-pattern -> suggested mask type
.value_patterns <- list(
  email_mask = "^[A-Za-z0-9._%+-]+@[A-Za-z0-9.-]+\\.[A-Za-z]{2,}$",
  phone_mask = "^[+]?[(]?[0-9]{1,4}[)]?[- ./0-9]{7,14}$",
  cc_mask    = "^[0-9]{4}[- ]?[0-9]{4}[- ]?[0-9]{4}[- ]?[0-9]{4}$",
  ip_mask    = "^\\d{1,3}\\.\\d{1,3}\\.\\d{1,3}\\.\\d{1,3}$"
)

auto_detect_sensitive <- function(df) {
  detected <- list()
  already  <- character(0)    # avoid duplicate rules for same column

  for (col in names(df)) {
    col_key    <- tolower(gsub("[^a-z0-9]", "", col))
    sample_val <- head(df[[col]][!is.na(df[[col]])], 20)
    sample_str <- as.character(sample_val)
    matched    <- FALSE

    # 1. Name-based detection
    for (mask_type in names(.name_keywords)) {
      kws <- .name_keywords[[mask_type]]
      if (any(vapply(kws, function(kw) grepl(kw, col_key, fixed = TRUE), logical(1)))) {
        if (!col %in% already) {
          detected[[length(detected) + 1]] <- list(column = col, mask_type = mask_type)
          already <- c(already, col)
        }
        matched <- TRUE
        break
      }
    }

    # 2. Value-pattern detection (only if not already caught by name)
    if (!matched && length(sample_str) >= 3) {
      for (mask_type in names(.value_patterns)) {
        pat <- .value_patterns[[mask_type]]
        if (mean(grepl(pat, sample_str)) >= 0.5) {
          if (!col %in% already) {
            detected[[length(detected) + 1]] <- list(column = col, mask_type = mask_type)
            already <- c(already, col)
          }
          break
        }
      }
    }
  }
  detected
}
