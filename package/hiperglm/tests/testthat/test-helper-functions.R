test_that("are_all_close() correctly identifies close values", {
  # Identical values should return TRUE
  v <- c(1.0, 2.0, 3.0)
  w <- c(1.0, 2.0, 3.0)
  expect_true(are_all_close(v, w))
  
  # Values within both tolerances should return TRUE
  v <- c(1.0, 2.0, 3.0)
  w <- c(1.0 + 1e-7, 2.0 + 1e-7, 3.0 + 1e-7)
  expect_true(are_all_close(v, w, abs_tol = 1e-6, rel_tol = 1e-6))
})

test_that("are_all_close() correctly identifies values exceeding relative tolerance", {
  # Should return FALSE when relative error exceeds rel_tol

  v <- c(1.0, 2.0, 3.0)
  w <- c(1.0001, 2.0001, 3.0001)  # 0.01% relative error
  expect_false(are_all_close(v, w, abs_tol = 1e-3, rel_tol = 1e-6))
})

test_that("are_all_close() correctly identifies values exceeding absolute tolerance", {
  # Should return FALSE when absolute error exceeds abs_tol
  v <- c(1e10, 2e10, 3e10)  # Large values
  w <- c(1e10 + 1, 2e10 + 1, 3e10 + 1)  # Small relative error
  
  expect_false(are_all_close(v, w, abs_tol = 1e-6, rel_tol = 1e-4))
})

test_that("are_all_close() requires BOTH conditions to be satisfied", {
  v <- c(1.0)
  w <- c(1.0 + 1e-5)
  
  # abs_diff = 1e-5
  expect_false(are_all_close(v, w, abs_tol = 1e-4, rel_tol = 1e-6))
  
  expect_false(are_all_close(v, w, abs_tol = 1e-6, rel_tol = 1e-4))
  
  #Passes both
  expect_true(are_all_close(v, w, abs_tol = 1e-4, rel_tol = 1e-4))
})