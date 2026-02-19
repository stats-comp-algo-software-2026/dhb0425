loglik_logistic <- function(coef, design, outcome) {
  eta <- as.vector(design %*% coef)
  loglik <- sum(outcome * eta - log(1 + exp(eta)))
  return(-loglik)
}

gradient_logistic <- function(coef, design, outcome) {
  eta <- as.vector(design %*% coef)
  prob <- 1 / (1 + exp(-eta))
  gradient <- t(design) %*% (outcome - prob)
  return(-as.vector(gradient))
}