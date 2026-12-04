# Temporary fork-only fixture: exercise changed-file lint and non-blocking findings, without modifying package functions or production code.
test_that("a basic expression evaluates as expected", {
  expect_identical(1L + 1L, 2L)
})
