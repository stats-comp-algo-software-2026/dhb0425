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
print.hiperglm <- function(object, ...) {
  cat("High-Performance GLM Model\n")
  cat("Model:", object$model, "\n")
  cat("Method:", object$method, "\n\n")
  cat("Coefficients:\n")
  print(object$coefficients)
  invisible(object)
}