# ============================================================
#  R/masking.R  —  15 Masking Algorithms + Rule Engine
# ============================================================

# ── 1. REDACTION ─────────────────────────────────────────────
mask_redact <- function(x, char = "***") {
  ifelse(is.na(x), NA_character_, char)
}

# ── 2. NULL / SUPPRESS ───────────────────────────────────────
mask_nullify <- function(x) {
  rep(NA, length(x))
}

# ── 3. HASHING ───────────────────────────────────────────────
mask_hash <- function(x, algo = "sha256", trunc = 0L) {
  result <- vapply(as.character(x), function(v) {
    if (is.na(v)) return(NA_character_)
    h <- digest::digest(v, algo = algo, serialize = FALSE)
    if (trunc > 0L) substr(h, 1L, trunc) else h
  }, character(1))
  unname(result)
}

# ── 4. PARTIAL MASKING ───────────────────────────────────────
mask_partial <- function(x, keep_start = 2L, keep_end = 2L, char = "*") {
  vapply(as.character(x), function(v) {
    if (is.na(v)) return(NA_character_)
    n <- nchar(v)
    total_keep <- keep_start + keep_end
    if (n <= total_keep) return(paste(rep(char, n), collapse = ""))
    mid <- n - total_keep
    paste0(
      substr(v, 1L, keep_start),
      paste(rep(char, mid), collapse = ""),
      substr(v, n - keep_end + 1L, n)
    )
  }, character(1), USE.NAMES = FALSE)
}

# ── 5. EMAIL MASKING ─────────────────────────────────────────
mask_email <- function(x) {
  vapply(as.character(x), function(v) {
    if (is.na(v)) return(NA_character_)
    if (!grepl("@", v, fixed = TRUE)) return("***@***.***")
    parts  <- strsplit(v, "@", fixed = TRUE)[[1]]
    local  <- parts[1]
    domain <- if (length(parts) > 1) parts[2] else "unknown.com"
    domain_parts <- strsplit(domain, ".", fixed = TRUE)[[1]]
    masked_local <- paste0(
      substr(local, 1L, min(2L, nchar(local))),
      paste(rep("*", max(0L, nchar(local) - 2L)), collapse = "")
    )
    masked_dom <- paste0(
      substr(domain_parts[1], 1L, 1L),
      paste(rep("*", max(0L, nchar(domain_parts[1]) - 1L)), collapse = "")
    )
    tld <- if (length(domain_parts) > 1) paste0(".", tail(domain_parts, 1)) else ""
    paste0(masked_local, "@", masked_dom, tld)
  }, character(1), USE.NAMES = FALSE)
}

# ── 6. PHONE MASKING ─────────────────────────────────────────
mask_phone <- function(x) {
  vapply(as.character(x), function(v) {
    if (is.na(v)) return(NA_character_)
    digits <- gsub("[^0-9]", "", v)
    n <- nchar(digits)
    if (n >= 10) {
      paste0(substr(digits, 1L, 3L), "-***-", substr(digits, n - 3L, n))
    } else if (n > 4) {
      paste0(substr(digits, 1L, 2L), paste(rep("*", n - 4L), collapse = ""),
             substr(digits, n - 3L, n))
    } else {
      paste(rep("*", n), collapse = "")
    }
  }, character(1), USE.NAMES = FALSE)
}

# ── 7. CREDIT CARD MASKING ───────────────────────────────────
mask_credit_card <- function(x) {
  vapply(as.character(x), function(v) {
    if (is.na(v)) return(NA_character_)
    digits <- gsub("[^0-9]", "", v)
    n <- nchar(digits)
    if (n >= 16) {
      paste0("****-****-****-", substr(digits, n - 3L, n))
    } else if (n > 4) {
      paste0(paste(rep("*", n - 4L), collapse = ""), substr(digits, n - 3L, n))
    } else {
      paste(rep("*", n), collapse = "")
    }
  }, character(1), USE.NAMES = FALSE)
}

# ── 8. IP ADDRESS MASKING ────────────────────────────────────
mask_ip <- function(x) {
  vapply(as.character(x), function(v) {
    if (is.na(v)) return(NA_character_)
    parts <- strsplit(v, ".", fixed = TRUE)[[1]]
    if (length(parts) == 4) paste0(parts[1], ".", parts[2], ".***.***")
    else "***.***.***.*"
  }, character(1), USE.NAMES = FALSE)
}

# ── 9. NOISE ADDITION ────────────────────────────────────────
mask_noise <- function(x, pct = 5, round_int = FALSE) {
  x_num <- suppressWarnings(as.numeric(x))
  result <- vapply(x_num, function(v) {
    if (is.na(v)) return(NA_real_)
    noise <- v * (pct / 100) * stats::runif(1, -1, 1)
    val   <- v + noise
    if (round_int) round(val) else round(val, 4)
  }, numeric(1))
  unname(result)
}

# ── 10. DATE SHIFTING ─────────────────────────────────────────
mask_date_shift <- function(x, min_days = -30L, max_days = 30L) {
  dates <- suppressWarnings(as.Date(as.character(x)))
  vapply(dates, function(d) {
    if (is.na(d)) return(NA_character_)
    shift <- sample(seq.int(min_days, max_days), 1L)
    as.character(d + shift)
  }, character(1))
}

# ── 11. GENERALIZATION ───────────────────────────────────────
mask_generalize <- function(x, bucket = 10, fmt = "{low}-{high}") {
  x_num <- suppressWarnings(as.numeric(x))
  vapply(x_num, function(v) {
    if (is.na(v)) return(NA_character_)
    low  <- floor(v / bucket) * bucket
    high <- low + bucket - 1
    stringr::str_replace_all(fmt, c("\\{low\\}" = as.character(low),
                                    "\\{high\\}" = as.character(high)))
  }, character(1))
}

# ── 12. PSEUDONYMIZATION ─────────────────────────────────────
.first_names <- c("Alex","Jordan","Taylor","Morgan","Casey","Riley","Jamie","Quinn",
  "Avery","Blake","Cameron","Drew","Emery","Finley","Hayden","Kendall",
  "Logan","Parker","Reese","Sage","Skyler","Tanner","Peyton","Charlie",
  "Rowan","Phoenix","Dakota","River","Shiloh","Cypress","Indigo","Remy")

.last_names <- c("Smith","Johnson","Williams","Brown","Jones","Garcia","Miller","Davis",
  "Wilson","Moore","Anderson","Jackson","Thompson","White","Harris","Martin",
  "Clark","Lewis","Walker","Hall","Young","Allen","King","Wright","Scott",
  "Green","Baker","Adams","Nelson","Carter","Mitchell","Perez","Roberts")

.animals <- c("Panda","Falcon","Otter","Badger","Lynx","Crane","Bison","Coyote",
  "Dingo","Emu","Finch","Gecko","Hyena","Ibis","Jackal","Kite",
  "Lemur","Moose","Newt","Osprey","Puffin","Quail","Raven","Stoat",
  "Tapir","Urial","Viper","Wombat","Xerus","Yak","Zorilla","Numbat")

.adj <- c("Happy","Brave","Calm","Dark","Swift","Bold","Keen","Sage",
  "Warm","Cool","Zany","Grim","Loud","Soft","Wild","Tame")

.cities <- c("Ashford","Bridgeport","Coventry","Dunmore","Elmore","Fairfield",
  "Glendale","Harwick","Ironwood","Jasper","Kingston","Lakeview",
  "Millford","Norwood","Oakdale","Pinehurst","Quincy","Riverside",
  "Stonegate","Tiverton","Upton","Valemont","Westbury","Yorktown",
  "Zephyr","Amherst","Belmont","Caldwell","Darien","Exeter")

mask_pseudonym <- function(x, type = "names", consistent = TRUE) {
  vals         <- as.character(x)
  unique_vals  <- unique(vals[!is.na(vals)])
  n            <- length(unique_vals)

  if (consistent) set.seed(42L)

  mapping <- switch(type,
    names   = setNames(paste(sample(.first_names, n, replace = TRUE),
                             sample(.last_names,  n, replace = TRUE)), unique_vals),
    animals = setNames(paste(sample(.adj,     n, replace = TRUE),
                             sample(.animals, n, replace = TRUE)), unique_vals),
    cities  = setNames(sample(.cities, n, replace = TRUE), unique_vals),
    ids     = setNames(paste0("ID-", stringr::str_pad(seq_len(n), 6L, pad = "0")), unique_vals)
  )

  result <- mapping[vals]
  result[is.na(vals)] <- NA_character_
  unname(result)
}

# ── 13. TOKENIZATION ─────────────────────────────────────────
mask_tokenize <- function(x, len = 8L, charset = "alnum") {
  vals        <- as.character(x)
  unique_vals <- unique(vals[!is.na(vals)])
  tokens      <- rand_str(length(unique_vals), len, charset)
  mapping     <- setNames(tokens, unique_vals)
  result      <- mapping[vals]
  result[is.na(vals)] <- NA_character_
  unname(result)
}

# ── 14. FORMAT-PRESERVING MASKING ────────────────────────────
mask_fpe <- function(x) {
  vapply(as.character(x), function(v) {
    if (is.na(v)) return(NA_character_)
    chars <- strsplit(v, "")[[1]]
    new_chars <- vapply(chars, function(ch) {
      if (grepl("[0-9]", ch)) as.character(sample(0:9, 1L))
      else if (grepl("[a-z]", ch)) sample(letters, 1L)
      else if (grepl("[A-Z]", ch)) sample(LETTERS, 1L)
      else ch
    }, character(1))
    paste(new_chars, collapse = "")
  }, character(1), USE.NAMES = FALSE)
}

# ── 15. SHUFFLE ──────────────────────────────────────────────
mask_shuffle <- function(x) {
  sample(x)
}

# ── RULE ENGINE ──────────────────────────────────────────────
apply_masking_rules <- function(df, rules) {
  result <- df

  for (rule in rules) {
    col  <- rule$column
    type <- rule$type
    opts <- rule$options

    if (!col %in% names(result)) next

    result[[col]] <- tryCatch(
      switch(type,
        redact     = mask_redact(result[[col]], opts$char %||% "***"),
        nullify    = mask_nullify(result[[col]]),
        hash       = mask_hash(result[[col]],
                       opts$algo  %||% "sha256",
                       as.integer(opts$trunc %||% 0L)),
        partial    = mask_partial(result[[col]],
                       as.integer(opts$keep_start %||% 2L),
                       as.integer(opts$keep_end   %||% 2L),
                       opts$char  %||% "*"),
        email_mask = mask_email(result[[col]]),
        phone_mask = mask_phone(result[[col]]),
        cc_mask    = mask_credit_card(result[[col]]),
        ip_mask    = mask_ip(result[[col]]),
        noise      = mask_noise(result[[col]],
                       as.numeric(opts$noise_pct   %||% 5),
                       as.logical(opts$noise_round %||% FALSE)),
        date_shift = mask_date_shift(result[[col]],
                       as.integer(opts$shift_min %||% -30L),
                       as.integer(opts$shift_max %||%  30L)),
        generalize = mask_generalize(result[[col]],
                       as.numeric(opts$bucket_size %||% 10),
                       opts$bucket_fmt %||% "{low}-{high}"),
        pseudonym  = mask_pseudonym(result[[col]],
                       opts$pseudo_type       %||% "names",
                       as.logical(opts$pseudo_consistent %||% TRUE)),
        tokenize   = mask_tokenize(result[[col]],
                       as.integer(opts$token_len     %||% 8L),
                       opts$token_charset %||% "alnum"),
        fpe        = mask_fpe(result[[col]]),
        shuffle    = mask_shuffle(result[[col]]),
        result[[col]]   # fallback — no change
      ),
      error = function(e) {
        warning("Masking error on column '", col, "': ", e$message)
        result[[col]]
      }
    )
  }
  result
}
