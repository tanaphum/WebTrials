# ============================================================
# Group 1 - Randomization Methods
# ============================================================

test_that("ทุก method คืนผลลัพธ์ยาว n และอยู่ใน treatments", {
  need("method_simple", "method_block", "method_adaptive",
       "method_bar", "method_rabr", "method_dbcd")
  trts <- c("A", "B", "C")
  methods <- list(method_simple, method_block, method_adaptive,
                  method_bar, method_rabr, method_dbcd)
  for (fn in methods) {
    for (n in c(1L, 7L, 100L)) {
      set.seed(4821)
      out <- fn(n, trts, list())
      expect_length(out, n)
      expect_true(all(out %in% trts))
      expect_false(any(is.na(out)))
    }
  }
})

test_that("reproducibility: seed เดียวกันได้ลำดับเดียวกัน", {
  need("method_simple", "method_block", "method_adaptive",
       "method_bar", "method_rabr", "method_dbcd")
  trts <- c("A", "B")
  for (fn in list(method_simple, method_block, method_adaptive,
                  method_bar, method_rabr, method_dbcd)) {
    set.seed(731); a <- fn(50L, trts, list())
    set.seed(731); b <- fn(50L, trts, list())
    expect_identical(a, b)
  }
})

test_that("method_block รักษาสัดส่วน ratio ในแต่ละ block เต็ม", {
  need("method_block")
  trts <- c("A", "B")
  set.seed(159)
  out  <- method_block(20L, trts, list(ratio = c(3, 2)))
  blk1 <- out[1:5]; blk2 <- out[6:10]
  expect_equal(sum(blk1 == "A"), 3); expect_equal(sum(blk1 == "B"), 2)
  expect_equal(sum(blk2 == "A"), 3); expect_equal(sum(blk2 == "B"), 2)
})

test_that("method_block: n ไม่หารลงตัวกับ block ยังคืนครบ n", {
  need("method_block")
  set.seed(206)
  out <- method_block(7L, c("A", "B"), list(ratio = c(1, 1)))
  expect_length(out, 7)
})

test_that("edge: จำนวน arm สุดขั้ว 2 และ 6", {
  need("method_simple")
  for (k in c(2L, 6L)) {
    trts <- LETTERS[1:k]
    out  <- method_simple(30L, trts, list())
    expect_true(all(out %in% trts))
  }
})

test_that("adaptive burn-in จัดสรรเท่ากันก่อนเริ่ม adapt", {
  need("method_adaptive")
  set.seed(88)
  trts <- c("A", "B", "C")
  out  <- method_adaptive(9L, trts, list(min_initial = 3))
  expect_equal(as.vector(table(out)[trts]), c(3, 3, 3))
})
