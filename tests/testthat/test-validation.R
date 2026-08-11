# ============================================================
# Group 2 - Parsing / Validation Helpers
# ============================================================

test_that("check_screening_ID: ต้อง 5 หลักขึ้นต้นด้วย 1", {
  need("check_screening_ID")
  expect_true(check_screening_ID(10000))
  expect_true(check_screening_ID(19999))
  expect_false(check_screening_ID(20000))   # ไม่ขึ้นต้นด้วย 1
  expect_false(check_screening_ID(1234))     # 4 หลัก
  expect_false(check_screening_ID(NA))
  expect_false(check_screening_ID("1abcd"))  # ไม่ใช่ตัวเลข
})

test_that("check_age: รับเฉพาะตัวเลขที่ไม่ว่าง", {
  need("check_age")
  expect_true(check_age(30))
  expect_false(check_age(NULL))
  expect_false(check_age(NA))
  expect_false(check_age("30"))
})

test_that("check_password_policy: ครบ 5 เงื่อนไข", {
  need("check_password_policy")
  expect_true(check_password_policy("Abcd1234!")$ok)
  expect_false(check_password_policy("short1!")$ok)    # สั้นไป
  expect_false(check_password_policy("abcd1234!")$ok)  # ไม่มีตัวใหญ่
  expect_false(check_password_policy("ABCD1234!")$ok)  # ไม่มีตัวเล็ก
  expect_false(check_password_policy("Abcdefgh!")$ok)  # ไม่มีเลข
  expect_false(check_password_policy("Abcd12345")$ok)  # ไม่มีอักขระพิเศษ
})

test_that("%||% คืน default เมื่อ NULL/ว่าง/NA", {
  need("%||%")
  expect_equal(NULL %||% 5, 5)
  expect_equal(character(0) %||% "x", "x")
  expect_equal(NA %||% 3, 3)
  expect_equal(7 %||% 99, 7)
})

# parse_arms / parse_ratio อยู่ในไฟล์ randomization.R
test_that("parse_ratio: ปฏิเสธค่าติดลบ/ไม่ใช่จำนวนเต็ม", {
  need("parse_ratio")
  expect_equal(parse_ratio("2,1,1"), c(2L, 1L, 1L))
  expect_null(parse_ratio("2,-1"))
  expect_null(parse_ratio("2,1.5"))
})

test_that("parse_arms: ตัด space และ token ว่าง", {
  need("parse_arms")
  expect_equal(parse_arms("Drug A, Drug B ,, Control"),
               c("Drug A", "Drug B", "Control"))
})
