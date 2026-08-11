library(sodium)

obj <- readRDS("credentials.enc")   # gz is handled automatically by readRDS

# key must be the same 32-byte raw key used to encrypt.
# If it was password-derived, reproduce that step, e.g.:
#   key <- hash(charToRaw("your-passphrase"))   # sodium::hash -> 32 bytes
# If it was stored as hex:
#   key <- sodium::hex2bin("....")

plain <- data_decrypt(obj$ct, key, obj$nonce)

# The plaintext was probably serialized before encrypting, so:
creds <- unserialize(plain)      # if you used serialize()
# ...or, if it was plain text/JSON:
# cat(rawToChar(plain))