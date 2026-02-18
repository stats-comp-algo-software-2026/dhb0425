hiper_glm <- function(design, outcome, method = "pseudo_inverse") {
    coefficients <- if (method == "pseudo_inverse") {
    fit_via_pseudo_inverse(design, outcome)
  } else if (method == "bfgs") {
    fit_via_bfgs(design, outcome)
  } else {
    stop("bfgs or pseudo_inverse please!")
  }
  
  structure(
    list(
      coefficients = coefficients,
      vcov = NULL,
      design = design,
      method = method,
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