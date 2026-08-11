# ============================================================
# read_enc.R — decrypt and view WebTrials .enc files
#
# A .enc file is an RDS holding list(nonce, ct, ...) where `ct`
# is the payload encrypted with sodium using the 32-byte key in
# data/cred.key. This script reverses that: decrypt -> unserialize
# -> data.frame.
#
# Usage (command line):
#   Rscript read_enc.R credentials.enc
#   Rscript read_enc.R audit_trail.enc  data/cred.key
#
# Usage (inside R):
#   source("read_enc.R")
#   creds <- read_enc("credentials.enc")
#   creds[creds$user == "test2", c("user", "password_hash", "active")]
#
# NOTE: you must use the SAME data/cred.key that encrypted the file.
# If that key was lost or regenerated, the file cannot be decrypted.
# ============================================================

if (!requireNamespace("sodium", quietly = TRUE)) {
  stop("Package 'sodium' is required. Install it with install.packages('sodium').")
}

# Decrypt one .enc file and return the R object inside (usually a data.frame).
read_enc <- function(enc_path, key_path = "data/cred.key") {
  if (!file.exists(key_path))
    stop("Key file not found: ", key_path,
         "\n  -> point key_path at the cred.key used to encrypt this file.")
  if (!file.exists(enc_path))
    stop("Encrypted file not found: ", enc_path)

  key    <- readRDS(key_path)                 # 32-byte sodium key
  bundle <- readRDS(enc_path)                 # list(nonce, ct, schema_version, created)

  if (is.null(bundle$ct) || is.null(bundle$nonce))
    stop(enc_path, " does not look like a WebTrials .enc bundle ",
         "(missing 'ct' or 'nonce').")

  msg <- tryCatch(
    sodium::data_decrypt(bundle$ct, key, bundle$nonce),
    error = function(e)
      stop("Decryption failed — wrong key, or the file was altered.\n  ",
           conditionMessage(e))
  )
  unserialize(msg)
}

# ── Command-line entry point ────────────────────────────────
# Runs only when called via `Rscript read_enc.R ...`, not when sourced.
if (sys.nframe() == 0 && !interactive()) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) < 1) {
    cat("Usage: Rscript read_enc.R <file.enc> [path/to/cred.key]\n",
        "Example: Rscript read_enc.R credentials.enc\n", sep = "")
    quit(status = 1)
  }
  enc_path <- args[1]
  key_path <- if (length(args) >= 2) args[2] else "data/cred.key"

  obj <- read_enc(enc_path, key_path)

  cat("Decrypted:", enc_path, "\n")
  if (is.data.frame(obj)) {
    cat("Rows:", nrow(obj), " Columns:", ncol(obj), "\n")
    cat("Columns:", paste(names(obj), collapse = ", "), "\n\n")
    print(obj, row.names = FALSE)
  } else {
    str(obj)
  }
}


creds <- read_enc("credentials.enc")
creds[ c("user", "password_hash", "active")]

audit <- read_enc("audit_trail.enc")
audit[, c("timestamp", "action", "target", "actor", "chain_hash")]
