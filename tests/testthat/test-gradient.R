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

test_that("Logistic gradient matches numerical gradient", {
  set.seed(123)
  data <- simulate_data(n_obs = 50, n_pred = 3, model = 'logit', intercept = 1, seed = 123)
  
  test_coefs <- list(
    rep(0, ncol(data$design)),
    data$coef_true,
    rnorm(ncol(data$design))
  )
  
  for (coef in test_coefs) {
    grad_analytical <- gradient_logistic(coef, data$design, data$outcome)
    
    ll_func <- function(beta) {
      loglik_logistic(beta, data$design, data$outcome)
    }
    grad_numerical <- approx_grad(ll_func, coef)
    
    expect_true(
      are_all_close(grad_analytical, grad_numerical, abs_tol = 1e-5, rel_tol = 1e-5)
    )
  }
})


test_that("Logistic hessian matches numerical hessian", {
  n_obs <- 50
  n_pred <- 3
  
  data <- simulate_data(n_obs, n_pred, model = 'logit', intercept = 1, seed = 456)
  design <- data$design
  outcome <- data$outcome
  
  test_coefs <- list(
    rep(0, ncol(design)),
    data$coef_true,
    rnorm(ncol(design))
  )
  
  for (coef in test_coefs) {
    hess_analytical <- hessian_logistic(coef, design, outcome)
    
    # Test H*v for several random vectors
    for (i in 1:3) {
      v <- rnorm(ncol(design))
      hv_analytical <- as.vector(hess_analytical %*% v)
      
      # Numerical H*v using finite differences of gradient
      grad_func <- function(beta) gradient_logistic(beta, design, outcome)
      eps <- 1e-7
      hv_numerical <- (grad_func(coef + eps * v) - grad_func(coef - eps * v)) / (2 * eps)
      
      expect_true(are_all_close(
        hv_analytical, hv_numerical, abs_tol = 1e-4, rel_tol = 1e-4
      ))
    }
  }
})