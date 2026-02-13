numerical_gradient <- function(func, x, step_size = 1e-6){
  n <- length(x)
  num_gradient <- numeric(n)

  for (i in 1:n) {
    x_plus <- x
    x_minus <- x

    x_plus[i] <- x[i] + step_size
    x_minus[i] <- x[i] - step_size

    num_gradient[i] <- (func(x_plus) - func(x_minus)) / (2*step_size)
  }
  return(num_gradient)
}


gradient_val <- function(beta, X, y, noise_var = 1) {
  residuals <- y - X %*% beta
  gradient <- as.vector(t(X) %*% residuals / noise_var)
  return(gradient)
}


logLikelihood <- function(beta, X, y, model = "linear", noise_var = 1) {
  n <- length(y)
  residuals <- y - X %*% beta
  RSS <- t(residuals) %*% (residuals)
  loglik <- -n/2 * log(2*pi) - n/2 * log(noise_var) - RSS / (2*noise_var)
  return(loglik)
}
