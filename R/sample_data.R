# ============================================================
#  R/sample_data.R  —  Built-in 500-row demo dataset
# ============================================================

generate_sample_data <- function(n = 500L) {
  set.seed(42L)

  first <- c("James","Mary","John","Patricia","Robert","Jennifer","Michael","Linda",
             "William","Barbara","David","Elizabeth","Richard","Susan","Joseph","Jessica",
             "Thomas","Sarah","Charles","Karen","Christopher","Lisa","Matthew","Nancy",
             "Anthony","Betty","Mark","Sandra","Donald","Ashley","Steven","Dorothy")
  last  <- c("Smith","Johnson","Williams","Brown","Jones","Garcia","Miller","Davis",
             "Wilson","Moore","Anderson","Jackson","Thompson","White","Harris","Martin",
             "Clark","Lewis","Walker","Hall","Young","Allen","King","Wright","Scott",
             "Green","Baker","Adams","Nelson","Carter","Mitchell","Perez")
  domains  <- c("gmail.com","yahoo.com","outlook.com","hotmail.com","proton.me",
                "company.org","work.net","business.io")
  depts    <- c("Engineering","Marketing","Sales","HR","Finance","Legal","Operations","IT")
  streets  <- c("Main St","Oak Ave","Maple Dr","Pine Rd","Cedar Ln",
                "Elm Blvd","River Rd","Park Ave","Lake Dr","Hill St")
  cities   <- c("New York","Los Angeles","Chicago","Houston","Phoenix",
                "Philadelphia","San Antonio","San Diego","Dallas","San Jose",
                "Austin","Jacksonville","Fort Worth","Columbus","Charlotte")
  statuses <- c("Active","Inactive","Pending","Suspended")

  fn <- sample(first, n, replace = TRUE)
  ln <- sample(last,  n, replace = TRUE)

  data.frame(
    employee_id     = paste0("EMP-", stringr::str_pad(seq_len(n), 6L, pad = "0")),
    full_name       = paste(fn, ln),
    first_name      = fn,
    last_name       = ln,
    email           = tolower(paste0(substr(fn, 1L, 1L), ln, sample(seq_len(n)),
                               "@", sample(domains, n, replace = TRUE))),
    phone           = paste0("(",  sample(200:999, n, replace = TRUE), ") ",
                              sample(200:999, n, replace = TRUE), "-",
                              stringr::str_pad(sample(1000:9999, n, replace = TRUE), 4L, pad = "0")),
    date_of_birth   = as.character(as.Date("1950-01-01") +
                        sample(0:25567, n, replace = TRUE)),
    age             = sample(18:70, n, replace = TRUE),
    ssn             = paste0(sample(100:999, n, replace = TRUE), "-",
                              sample(10:99,  n, replace = TRUE), "-",
                              sample(1000:9999, n, replace = TRUE)),
    credit_card     = paste0(sample(4000:4999, n, replace = TRUE), " ",
                              sample(1000:9999, n, replace = TRUE), " ",
                              sample(1000:9999, n, replace = TRUE), " ",
                              sample(1000:9999, n, replace = TRUE)),
    ip_address      = paste0(sample(10:255,  n, replace = TRUE), ".",
                              sample(0:255,   n, replace = TRUE), ".",
                              sample(0:255,   n, replace = TRUE), ".",
                              sample(1:254,   n, replace = TRUE)),
    salary          = round(stats::runif(n, 32000, 180000), -2),
    account_balance = round(stats::runif(n, -1000, 80000), 2),
    department      = sample(depts, n, replace = TRUE),
    hire_date       = as.character(as.Date("2005-01-01") +
                        sample(0:6939, n, replace = TRUE)),
    address         = paste0(sample(100:9999, n, replace = TRUE), " ",
                              sample(streets, n, replace = TRUE)),
    city            = sample(cities, n, replace = TRUE),
    zip_code        = stringr::str_pad(sample(10000:99999, n, replace = TRUE), 5L, pad = "0"),
    status          = sample(statuses, n, replace = TRUE),
    stringsAsFactors = FALSE
  )
}
