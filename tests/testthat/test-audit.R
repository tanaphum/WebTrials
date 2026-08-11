# ============================================================
# Group 4 - Audit Trail (tamper-evidence)
#
# Tests the hash-chain logic via a pure helper mirroring
# append_audit(), so no Dropbox I/O is needed.
# ============================================================

chain_hash <- function(prev_hash, action, target, actor, ts, details) {
  digest::digest(paste0(prev_hash,
    paste(action, target, actor, ts, details)), algo = "sha256")
}

test_that("entry แรก chain จาก GENESIS", {
  h <- chain_hash("GENESIS", "CREATE", "u1", "admin", "2026-01-01", "")
  expect_type(h, "character")
  expect_equal(nchar(h), 64)   # sha256 hex
})

test_that("hash chain ต่อเนื่องและตรวจจับการแก้ไขได้", {
  h1 <- chain_hash("GENESIS", "CREATE",  "u1", "admin", "t1", "")
  h2 <- chain_hash(h1,        "DISABLE", "u1", "admin", "t2", "")
  # แก้ payload ของ entry 1 -> hash เปลี่ยน -> chain ขาด
  h1_tampered <- chain_hash("GENESIS", "CREATE", "u1", "hacker", "t1", "")
  expect_false(identical(h1, h1_tampered))
  h2_recomputed <- chain_hash(h1_tampered, "DISABLE", "u1", "admin", "t2", "")
  expect_false(identical(h2, h2_recomputed))
})
