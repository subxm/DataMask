# ============================================================
#  R/utils.R  —  Utility helpers
# ============================================================

# Null-coalesce operator
`%||%` <- function(a, b) {
  if (!is.null(a) && length(a) > 0 && !is.na(a[1]) && a[1] != "") a else b
}

# Return a human-readable column class label
col_class_label <- function(x) {
  if (is.numeric(x))                                       "numeric"
  else if (inherits(x, "Date"))                            "Date"
  else if (inherits(x, "POSIXct") || inherits(x, "POSIXlt")) "datetime"
  else if (is.logical(x))                                  "logical"
  else                                                     "character"
}

# Build a small random string of given length
rand_str <- function(n, len = 8, charset = "alnum") {
  pool <- switch(charset,
    alnum = c(letters, LETTERS, as.character(0:9)),
    num   = as.character(0:9),
    hex   = c(as.character(0:9), letters[1:6]),
    c(letters, LETTERS, as.character(0:9))
  )
  replicate(n, paste(sample(pool, len, replace = TRUE), collapse = ""))
}

# Extract masking options from input values for a given mask type
get_mask_options <- function(input) {
  switch(input$mask_type,
    partial    = list(keep_start  = as.integer(input$partial_keep_start %||% 2),
                      keep_end    = as.integer(input$partial_keep_end   %||% 2),
                      char        = input$partial_char %||% "*"),
    noise      = list(noise_pct   = as.numeric(input$noise_pct   %||% 5),
                      noise_round = as.logical(input$noise_round  %||% FALSE)),
    date_shift = list(shift_min   = as.integer(input$shift_min   %||% -30),
                      shift_max   = as.integer(input$shift_max   %||%  30)),
    generalize = list(bucket_size = as.numeric(input$bucket_size %||% 10),
                      bucket_fmt  = input$bucket_fmt %||% "{low}-{high}"),
    hash       = list(algo        = input$hash_algo  %||% "sha256",
                      trunc       = as.integer(input$hash_trunc  %||% 0)),
    pseudonym  = list(pseudo_type       = input$pseudo_type        %||% "names",
                      pseudo_consistent = as.logical(input$pseudo_consistent %||% TRUE)),
    tokenize   = list(token_len     = as.integer(input$token_len    %||% 8),
                      token_charset = input$token_charset %||% "alnum"),
    list()   # all other types have no configurable options
  )
}
