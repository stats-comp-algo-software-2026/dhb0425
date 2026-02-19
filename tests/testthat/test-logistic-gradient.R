test_that("Logistic gradient matches numerical gradient", {
  set.seed(123)
  data <- simulate_data(n_obs = 50, n_pred = 3, model = 'logit', intercept = 1, seed = 123)
  
  # Test at several coefficient values
  test_coefs <- list(
    rep(0, ncol(data$design)),  # At zero
    data$coef_true,             # At true values
    rnorm(ncol(data$design))    # At random values
  )
  
  for (coef in test_coefs) {
    # Analytical gradient
    grad_analytical <- gradient_logistic(coef, data$design, data$outcome)
    
    # Numerical gradient using your existing approx_grad function
    ll_func <- function(beta) {
      loglik_logistic(beta, data$design, data$outcome)
    }
    grad_numerical <- approx_grad(ll_func, coef)
    
    expect_true(
      are_all_close(grad_analytical, grad_numerical, abs_tol = 1e-5, rel_tol = 1e-5)
    )
  }
})