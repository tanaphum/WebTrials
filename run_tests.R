# ============================================================
# run_tests.R
# Standalone test runner for the WebTrials test suite.
#
# Run any of these ways:
#   - In RStudio: open this file and click "Source"
#   - Console:    source("run_tests.R")
#   - Terminal:   Rscript "run_tests.R"
#
# It sets the working directory to this script's own folder, so
# it works regardless of where R was started from.
# ============================================================

# ── Locate this script's directory (works for Rscript & source) ──
this_file <- tryCatch({
  # When run via Rscript
  a <- commandArgs(trailingOnly = FALSE)
  f <- sub("^--file=", "", a[grep("^--file=", a)])
  if (length(f)) normalizePath(f) else NA_character_
}, error = function(e) NA_character_)

if (is.na(this_file)) {
  # When run via source() in RStudio/console
  this_file <- tryCatch(normalizePath(sys.frame(1)$ofile), error = function(e) NA_character_)
}

app_dir <- if (!is.na(this_file)) dirname(this_file) else getwd()
setwd(app_dir)
message("[run_tests] Working directory: ", getwd())

# ── Ensure testthat is available ──────────────────────────────
if (!requireNamespace("testthat", quietly = TRUE)) {
  message("[run_tests] Installing testthat ...")
  install.packages("testthat")
}

# ── Run the suite ─────────────────────────────────────────────
res <- testthat::test_dir(
  "tests/testthat",
  reporter = testthat::MultiReporter$new(reporters = list(
    testthat::ProgressReporter$new(),
    testthat::CheckReporter$new()          # collects failures for the summary below
  )),
  stop_on_failure = FALSE
)

# ── Exit code for CI / Rscript (0 = all passed) ───────────────
df      <- as.data.frame(res)
n_fail  <- sum(df$failed)  + sum(df$error)
n_pass  <- sum(df$passed)
n_skip  <- sum(df$skipped)
message(sprintf("[run_tests] passed=%d  failed/error=%d  skipped=%d",
                n_pass, n_fail, n_skip))

if (!interactive()) quit(status = if (n_fail > 0) 1L else 0L)
