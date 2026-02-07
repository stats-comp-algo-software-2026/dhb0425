approx_grad <- function(func, x, h = .Machine$double.eps^(1/3)) {
  numerical_grad <- rep(0, length(x))
  
  for (i in 1:length(x)) {
    e_i <- rep(0, length(x))
    e_i[i] <- 1
    numerical_grad[i] <- (func(x + h * e_i) - func(x - h * e_i)) / (2 * h)
  }
  
  return(numerical_grad)
}