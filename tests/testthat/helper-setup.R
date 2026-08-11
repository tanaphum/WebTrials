# ============================================================
# helper-setup.R
# Loaded automatically by testthat before every test file.
#
# Sources ONLY the pure-function files under R/ — no app.R, so
# there are no top-level side-effects (drop_auth, key-file
# creation, shinyApp) in the test path.
# ============================================================

r_dir <- NULL
for (p in c("R", file.path("..", "..", "R"), file.path(getwd(), "R"))) {
  if (dir.exists(p)) { r_dir <- p; break }
}

if (!is.null(r_dir)) {
  for (f in list.files(r_dir, pattern = "\\.R$", full.names = TRUE)) {
    suppressWarnings(suppressMessages(source(f, local = FALSE)))
  }
} else {
  message("[TEST SETUP] Could not locate R/ - tests will be skipped.")
}

# Skip a whole test if a required function is missing.
need <- function(...) {
  fns <- c(...)
  missing <- fns[!vapply(fns, exists, logical(1), mode = "function")]
  if (length(missing))
    testthat::skip(paste("missing function(s):", paste(missing, collapse = ", ")))
}
