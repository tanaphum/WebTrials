# ============================================================
# R/validators.R
# Pure input-parsing and validation helpers (no Shiny, no I/O).
# ============================================================

# Parse "Drug A, Drug B, Control" -> c("Drug A","Drug B","Control")
parse_arms <- function(txt) {
  arms <- trimws(unlist(strsplit(txt, ",")))
  arms[nzchar(arms)]
}

# Parse "2,1,1" -> c(2L,1L,1L); NULL if not positive integers
parse_ratio <- function(txt) {
  x <- suppressWarnings(as.numeric(trimws(unlist(strsplit(txt, ",")))))
  if (any(is.na(x)) || any(x <= 0) || any(x != round(x))) return(NULL)
  as.integer(x)
}

# Validate the whole randomization configuration.
# Returns NULL if OK, otherwise a human-readable error message.
validate_rand_config <- function(method, arms, ratio, n_total, seed, block_sizes) {
  if (length(arms) < 2)                    return("Please enter at least 2 treatment arms.")
  if (any(duplicated(arms)))               return("Treatment arm names must be unique.")
  if (any(grepl("\\|", arms)))             return("Arm names must not contain the '|' character.")
  if (is.null(ratio))                      return("Allocation ratio must be positive whole numbers, e.g. 2,1.")
  if (length(ratio) != length(arms))       return("Allocation ratio must have one number per arm.")
  if (is.na(n_total) || n_total < 1)       return("Total list size must be at least 1.")
  if (is.na(seed) || seed != round(seed))  return("Seed must be a whole number.")

  if (method == "block") {
    if (is.null(block_sizes) || length(block_sizes) == 0)
      return("Please enter at least one block size, e.g. 4,8.")
    bad <- block_sizes[block_sizes %% sum(ratio) != 0]
    if (length(bad) > 0)
      return(paste0("Each block size must be divisible by the ratio total (",
                    sum(ratio), "). Invalid: ", paste(bad, collapse = ", ")))
  }
  NULL
}

# Screening ID must be a 5-digit number starting with "1".
check_screening_ID <- function(id) {
  if (is.na(id) || !is.numeric(id)) return(FALSE)
  xx <- unlist(strsplit(as.character(id), ""))
  xx[1] == "1" && length(xx) == 5
}

check_age <- function(age) !is.null(age) && !is.na(age) && is.numeric(age)

# Password policy: 8+ chars with upper, lower, digit, special.
check_password_policy <- function(pw) {
  e <- c()
  if (nchar(pw) < 8)              e <- c(e, "At least 8 characters")
  if (!grepl("[A-Z]", pw))        e <- c(e, "At least one uppercase letter")
  if (!grepl("[a-z]", pw))        e <- c(e, "At least one lowercase letter")
  if (!grepl("[0-9]", pw))        e <- c(e, "At least one digit")
  if (!grepl("[^A-Za-z0-9]", pw)) e <- c(e, "At least one special character (!@#$...)")
  list(ok = length(e) == 0, errors = e)
}
