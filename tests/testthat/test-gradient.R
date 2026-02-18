test_that("Analytical gradient matches numerical gradient", {
  set.seed(425)
  data <- simulate_data(n_obs = 50, n_pred = 3, seed = 101)
  
  # Random coefficient vector 
  beta_test <- rnorm(ncol(data$design))
  
  # Analytical gradient
  grad_analytical <- gradient_linear(beta_test, data$design, data$outcome)
  # Numerical gradient
  ll_func <- function(beta) {
    log_likelihood_linear(beta, data$design, data$outcome)
  }
  grad_numerical <- approx_grad(ll_func, beta_test)
  
  expect_true(
    are_all_close(grad_analytical, grad_numerical, abs_tol = 1e-5, rel_tol = 1e-5)
  )
})