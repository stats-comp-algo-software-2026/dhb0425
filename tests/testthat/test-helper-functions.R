test_that("are_all_close correctly returns TRUE when vectors are close", {
  v <- c(1.0, 2.0, 3.0)
  w <- c(1.0000001, 2.0000001, 3.0000001)
  
  expect_true(are_all_close(v, w, abs_tol = 1e-5, rel_tol = 1e-5))
})

test_that("are_all_close correctly returns FALSE when relative error exceeds tolerance", {
  v <- c(1.0, 2.0, 3.0)
  w <- c(1.01, 2.01, 3.01)  # 1% relative error
  
  expect_false(are_all_close(v, w, abs_tol = 1.0, rel_tol = 1e-3))
})

test_that("are_all_close correctly returns FALSE when absolute error exceeds tolerance", {
  v <- c(0.0, 0.0, 0.0)
  w <- c(0.001, 0.001, 0.001)
  
  expect_false(are_all_close(v, w, abs_tol = 1e-5, rel_tol = 1.0))
})