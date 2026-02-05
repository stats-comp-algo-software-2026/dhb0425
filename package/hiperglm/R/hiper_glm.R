hiper_glm <- function(design, outcome, method = "pseudo_inverse", ...) {
  
  coefficients <- if (method == "pseudo_inverse") {
    fit_via_pseudo_inverse(design, outcome)
  } else if (method == "bfgs") {
    fit_via_bfgs(design, outcome, ...)
  } else {
    stop("Unknown method: ", method)
  }
  
  structure(
    list(
      coefficients = coefficients,
      vcov = NULL,
      design = design,
      outcome = outcome
    ),
    class = "hiperglm"
  )
}

fit_via_pseudo_inverse <- function(design, outcome) {
  stop("Not yet implemented")
}

fit_via_bfgs <- function(design, outcome, ...) {
  stop("Not yet implemented")
}