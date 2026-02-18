test_that("returns true - both conditions hold", {
  expect_true(are_all_close(v = 1+5e-10, w = 1.0))
})


test_that("returns false - relative error is above rel_tol", {
  expect_false(are_all_close(v = 1e-7, w = 3e-7))
})


test_that("returns false - absolute error is above abs_tol", {
  expect_false(are_all_close(v = 10000.000002, w = 10000.000000))
})
