test_that("MLE via pseudo-inverse matches MLE via BFGS", {
  set.seed(425)
  data <- simulate_data(n_obs = 100, n_pred = 5, intercept = 2.0, seed = 456)
  
  # For linear model, Newton method uses pseudo_inverse
  fit_pinv <- hiper_glm(data$design, data$outcome, model = "linear")
  fit_bfgs <- hiper_glm(data$design, data$outcome, model = "linear", 
                        option = list(mle_solver = "BFGS"))
  
  expect_true(
    are_all_close(coef(fit_pinv), coef(fit_bfgs), abs_tol = 1e-4, rel_tol = 1e-4)
  )
})