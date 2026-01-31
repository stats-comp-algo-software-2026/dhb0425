#' Coefficient Method for hiperglm Objects
#'
#' @param object A hiperglm object
#' @param ... Additional arguments
#'
#' @return Coefficient vector
#' @export
coef.hiperglm <- function(object, ...) {
  warning("coef.hiperglm() is not yet implemented")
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
  warning("vcov.hiperglm() is not yet implemented")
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
  warning("print.hiperglm() is not yet implemented")
  cat("High-Performance GLM (not yet implemented)\n")
  invisible(x)
}