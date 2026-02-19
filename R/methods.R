#' Coefficient Method for hiperglm Objects
#'
#' @param object A hiperglm object
#' @param ... Additional arguments
#'
#' @return Coefficient vector
#' @export
coef.hiperglm <- function(object, ...) {
  return(object$coefficients)
}

#' Variance-Covariance Method for hiperglm Objects
#'
#' @param object A hiperglm object
#' @param ... Additional arguments
#'
#' @return Variance-covariance matrix
#' @export
vcov.hiperglm <- function(object, ...) {
  return(object$vcov)
}

#' Print Method for hiperglm Objects
#'
#' @param x A hiperglm object
#' @param ... Additional arguments
#'
#' @return Invisibly returns the object
#' @export
print.hiperglm <- function(x, ...) {
  cat("High-Performance GLM Model\n")
  if (!is.null(x$model)) {
    cat("Model:", x$model, "\n")
  }
  if (!is.null(x$mle_solver)) {
    cat("Solver:", x$mle_solver, "\n")
  }
  cat("\nCoefficients:\n")
  print(x$coefficients)
  invisible(x)
}