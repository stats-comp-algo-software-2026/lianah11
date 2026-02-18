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


gradient_linear <- function(beta, design, outcome, noise_var = 1) {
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

expit <- function(bx){
  p <- exp(bx) / (1 + exp(bx))
  return(p)
}

analytic_hessian <- function(beta, design, outcome) {
  bx <- as.vector(design %*% beta)
  pi_var <- expit(bx)

  W <- diag(pi_var*(1-pi_var))
  H <- -(t(design) %*% W %*% design)

  return(H)
}


gradient_logistic <- function(beta, design, outcome){
  bx <- as.vector(design %*% beta)
  pi_var <- expit(bx)
  t(design)%*%(outcome - pi_var)
}

# trying to calculate approximate hessian function using finite differences
# approx_hessian <- function(func, x, step_size = 1e-6){
#   v <- rnorm(length(x))
#
#   logLike <- log_likelihood_logistic(beta, design, outcome)
#   numerical_gradient(func = )
#
# }



log_likelihood_logistic <- function(beta, design, outcome){
  bx <- as.vector(design %*% beta)
  pi_var <- expit(bx)
  sum(outcome*log(pi_var) + (1-outcome)*log(1 - pi_var))
}
