hiper_glm <- function(design, outcome, model = "linear", option = list()) {
  
  # Extract mle_solver from option
  mle_solver <- option$mle_solver
  if (is.null(mle_solver)) {
    mle_solver <- "Newton"  # Default
  }
  
  if (model == "linear") {
    # Use existing linear code with pseudo_inverse as default
    if (mle_solver == "Newton") {
      # For linear, Newton = pseudo_inverse
      coefficients <- fit_via_pseudo_inverse(design, outcome)
    } else if (mle_solver == "BFGS") {
      coefficients <- fit_via_bfgs(design, outcome)
    } else {
      stop("mle_solver must be 'Newton' or 'BFGS'")
    }
    
  } else if (model == "logit") {
    
    if (mle_solver == "Newton") {
      max_iter <- option$max_iter
      if (is.null(max_iter)) max_iter <- 100
      
      abs_tol <- option$abs_tol
      if (is.null(abs_tol)) abs_tol <- 1e-8
      
      rel_tol <- option$rel_tol
      if (is.null(rel_tol)) rel_tol <- 1e-6
      
      # Initialize and run Newton's method
      n_coef <- ncol(design)
      init_coef <- rep(0, n_coef)
      
      result <- newton_logistic(
        init_coef, design, outcome,
        max_iter = max_iter,
        abs_tol = abs_tol,
        rel_tol = rel_tol
      )
      
      if (!result$converged) {
        warning("Newton's method did not converge")
      }
      
      coefficients <- result$par
  
    } else if (mle_solver == "BFGS") {
      n_coef <- ncol(design)
      init_coef <- rep(0, n_coef)
      
      result <- optim(
        par = init_coef,
        fn = loglik_logistic,
        gr = gradient_logistic,
        design = design,
        outcome = outcome,
        method = "BFGS"
      )
      
      if (result$convergence != 0) {
        warning("BFGS did not converge. Code: ", result$convergence)
      }
      
      coefficients <- result$par
    } else {
      stop("mle_solver must be 'Newton' or 'BFGS'")
    }
    
  } else {
    stop("model must be 'linear' or 'logit'")
  }
  
  structure(
    list(
      coefficients = coefficients,
      vcov = NULL,
      design = design,
      model = model,
      mle_solver = mle_solver,
      outcome = outcome
    ),
    class = "hiperglm"
  )
}


fit_via_pseudo_inverse <- function(design, outcome) {
  as.vector(solve(crossprod(design), crossprod(design, outcome)))
}

log_likelihood_linear <- function(beta, design, outcome, noise_var = 1) {
  residuals <- outcome - as.vector(design %*% beta)
  -.5 * sum(residuals^2) / noise_var
}

gradient_linear <- function(beta, design, outcome, noise_var = 1) {
  residuals <- outcome - as.vector(design %*% beta)
  as.vector(crossprod(design, residuals)) / noise_var
}

fit_via_bfgs <- function(design, outcome, ...) {
  n_coef <- ncol(design)
  init_coef <- rep(0, n_coef)
  
  result <- optim(
    par = init_coef,
    fn = function(beta) -log_likelihood_linear(beta, design, outcome),
    gr = function(beta) -gradient_linear(beta, design, outcome),
    method = "BFGS"
  )
  
  if (result$convergence != 0) {
    warning("BFGS optimization did not converge. Convergence code: ", 
            result$convergence, 
            if (!is.null(result$message)) paste(". Message:", result$message) else "")
  }
  
  return(result$par)
}

hessian_logistic <- function(coef, design, outcome) {
  eta <- as.vector(design %*% coef)
  prob <- 1 / (1 + exp(-eta))
  
  # Weights: p(1-p)
  weights <- prob * (1 - prob)
  
  # Hessian of negative log-likelihood: X^T W X (positive definite)
  hessian <- t(design) %*% (weights * design)
  
  return(hessian)  # this is the Hessian of -loglik
}

newton_logistic <- function(coef_init, design, outcome, 
                           max_iter = 100, abs_tol = 1e-8, rel_tol = 1e-6) {
  coef_current <- coef_init
  
  # Calculate initial log-likelihood
  loglik_current <- -loglik_logistic(coef_current, design, outcome)
  
  for (iter in 1:max_iter) {
    # Compute gradient and Hessian
    grad <- gradient_logistic(coef_current, design, outcome)
    hess <- hessian_logistic(coef_current, design, outcome)
    
    # Newton step: solve Hessian * delta = gradient
    delta <- tryCatch(
      solve(hess, grad),
      error = function(e) {
        warning("Hessian is singular at iteration ", iter, 
                ". Possible complete separation.")
        return(NULL)
      }
    )
    
    if (is.null(delta)) {
      # Hessian singular
      return(list(
        par = coef_current,
        converged = FALSE,
        iterations = iter
      ))
    }
    
    # Update coefficients
    coef_new <- coef_current - delta
    
    # Calculate new log-likelihood
    loglik_new <- -loglik_logistic(coef_new, design, outcome)
    
    # Task 6: Check convergence based on log-likelihood change
    loglik_change <- abs(loglik_new - loglik_current)
    loglik_change_rel <- loglik_change / (abs(loglik_current) + 1e-10)
    
    if (loglik_change < abs_tol && loglik_change_rel < rel_tol) {
      # Converged!
      return(list(
        par = coef_new,
        converged = TRUE,
        iterations = iter
      ))
    }
    
    # Update for next iteration
    coef_current <- coef_new
    loglik_current <- loglik_new
  }
  
  # Task 7: Max iterations reached without convergence
  warning("Newton's method did not converge within ", max_iter, " iterations")
  return(list(
    par = coef_current,
    converged = FALSE,
    iterations = max_iter
  ))
}
