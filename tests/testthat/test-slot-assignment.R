# ============================================================
# Group 5 - Regression tests for identified bugs
#
# REQUIRES REFACTOR: extract pure functions from the app first:
#   next_slot(rand_df, enrolled_df) ->
#       list(assigned, randomizationID, treatment)
#     - assigned = FALSE when slots are exhausted (npid >= n.rand)
#   can_overwrite(enrolled_df) -> FALSE when there are enrolled rows
#
# Until those exist, these tests skip cleanly.
# ============================================================

test_that("slot หมด: ไม่ assign และไม่คืน treatment เป็น NA", {
  need("next_slot")
  rand_df     <- data.frame(site = "a", Randomization = 1:3,
                            Treatment = c("A", "B", "A"))
  enrolled_df <- data.frame(screeningID = 1:3)   # เต็มแล้ว
  res <- next_slot(rand_df, enrolled_df)
  expect_false(res$assigned)
  expect_null(res$treatment)
})

test_that("ยังมี slot ว่าง: คืน slot ถัดไปถูกต้อง", {
  need("next_slot")
  rand_df     <- data.frame(site = "a", Randomization = 1:3,
                            Treatment = c("A", "B", "A"))
  enrolled_df <- data.frame(screeningID = 1L)    # ใช้ไป 1
  res <- next_slot(rand_df, enrolled_df)
  expect_true(res$assigned)
  expect_equal(res$randomizationID, 2)
  expect_equal(res$treatment, "B")
})

test_that("race condition: assign 2 ครั้งต่อเนื่องต้องได้ ID ต่างกัน", {
  need("next_slot")
  rand_df <- data.frame(site = "a", Randomization = 1:5,
                        Treatment = LETTERS[1:5])
  enr     <- data.frame(screeningID = integer(0))
  r1 <- next_slot(rand_df, enr)
  enr <- rbind(enr, data.frame(screeningID = 10001L))  # commit รายแรก
  r2 <- next_slot(rand_df, enr)
  expect_false(identical(r1$randomizationID, r2$randomizationID))
})

test_that("overwrite guard: ห้าม generate ทับ site ที่มีผู้ป่วยแล้ว", {
  need("can_overwrite")
  expect_false(can_overwrite(data.frame(screeningID = 1L)))
  expect_true(can_overwrite(data.frame(screeningID = integer(0))))
})
