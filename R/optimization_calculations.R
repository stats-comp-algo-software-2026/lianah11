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


gradient_val <- function(beta, design, outcome, noise_var = 1) {
  residuals <- outcome - design %*% beta
  gradient <- as.vector(t(design) %*% residuals / noise_var)
  return(gradient)
}


log_likelihood_linear <- function(beta, design, outcome, noise_var = 1) {
  n <- length(outcome)
  residuals <- outcome - design %*% beta
  RSS <- t(residuals) %*% (residuals)
  loglik <- -n/2 * log(2*pi) - n/2 * log(noise_var) - RSS / (2*noise_var)
  return(loglik)
}


log_likelihood_logit <- function(beta, design, outcome){
  bx <- design%*%beta
  pi_var <- exp(bx) / (1 + exp(bx))

  sum(y*log(pi_var) + (1-y)*log(1 - pi_var))
}
