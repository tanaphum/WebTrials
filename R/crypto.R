# ============================================================
# R/crypto.R
# Encryption, decryption, and password hashing (no Shiny, no I/O
# at source time). The credential key is held in a small mutable
# environment: the app installs the persistent 256-bit key via
# set_cred_key(); tests get an ephemeral in-memory key on first
# use. This keeps key-file creation OUT of the test path.
# ============================================================

library(sodium)   # XSalsa20-Poly1305 authenticated encryption
library(bcrypt)   # bcrypt password hashing

.wt_key_env <- new.env(parent = emptyenv())

set_cred_key <- function(key) assign("key", key, envir = .wt_key_env)

get_cred_key <- function() {
  if (!exists("key", envir = .wt_key_env, inherits = FALSE))
    set_cred_key(sodium::random(32))   # ephemeral key (tests / no app key set)
  get("key", envir = .wt_key_env, inherits = FALSE)
}

# ── Encrypt / Decrypt (authenticated: tampering fails decrypt) ─
wt_encrypt <- function(obj, key = get_cred_key()) {
  msg   <- serialize(obj, NULL)
  nonce <- sodium::random(24)
  ct    <- sodium::data_encrypt(msg, key, nonce)
  list(nonce          = nonce,
       ct             = ct,
       schema_version = "3.0",
       created        = format(Sys.time(), tz = "UTC"))
}

wt_decrypt <- function(bundle, key = get_cred_key()) {
  msg <- sodium::data_decrypt(bundle$ct, key, bundle$nonce)
  unserialize(msg)
}

# ── Password hashing — bcrypt (cost = 12) ───────────────────
hash_password <- function(plain) {
  bcrypt::hashpw(as.character(plain), bcrypt::gensalt(log_rounds = 12))
}

verify_password <- function(plain, stored) {
  if (is.null(stored) || length(stored) == 0) return(FALSE)
  stored_str <- as.character(stored[1])
  if (is.na(stored_str) || nchar(stored_str) == 0) return(FALSE)
  if (!startsWith(stored_str, "$2")) return(FALSE)   # not a bcrypt hash
  tryCatch(isTRUE(bcrypt::checkpw(as.character(plain), stored_str)),
           error = function(e) FALSE)
}
