# ============================================================
# Group 3 - Security / Credentials
# ============================================================

test_that("hash/verify password ทำงานถูกต้อง", {
  need("hash_password", "verify_password")
  h <- hash_password("Abcd1234!")
  expect_true(verify_password("Abcd1234!", h))
  expect_false(verify_password("wrongpass", h))
})

test_that("verify_password ทน input ผิดรูปแบบโดยไม่ crash", {
  need("verify_password")
  expect_false(verify_password("x", "plaintext_not_bcrypt"))
  expect_false(verify_password("x", NULL))
  expect_false(verify_password("x", NA))
  expect_false(verify_password("x", ""))
})

test_that("encrypt/decrypt round-trip ได้ object เดิม", {
  need("wt_encrypt", "wt_decrypt")
  obj    <- list(a = 1:3, b = "trial")
  bundle <- wt_encrypt(obj)
  expect_equal(wt_decrypt(bundle), obj)
})

test_that("decrypt ล้มเหลวเมื่อ ciphertext ถูกแก้ (integrity/MAC)", {
  need("wt_encrypt", "wt_decrypt")
  bundle <- wt_encrypt(list(x = 1))
  bundle$ct[1] <- as.raw((as.integer(bundle$ct[1]) + 1) %% 256)
  expect_error(wt_decrypt(bundle))
})
