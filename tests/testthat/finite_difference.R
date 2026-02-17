approx_grad <- function(func, x, h = .Machine$double.eps^(1 / 3)) {
  numerical_grad <- rep(0, length(x))
  
  for (i in 1:length(x)) {
    unit_step <- rep(0, length(x))
    unit_step[i] <- 1
    numerical_grad[i] <- (func(x + h * unit_step) - func(x - h * unit_step)) / (2 * h)
  }
  
  return(numerical_grad)
}