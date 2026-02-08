numerical_gradient <- function(func, x, step_size = 1e-6){
  n <- length(x)
  num_gradient <- numeric(n)

  for (i in 1:n) {
    x_plus <- x
    x_minus <- x

    x_plus[i] <- x[i] + step_size
    x_minus[i] <- x[i] - step_size

    # Central difference formula
    num_gradient[i] <- (func(x_plus) - func(x_minus)) / (2*step_size)
  }
  return(num_gradient)
}

# test_that("gradient function matches numerical gradient", {
#   data_gen <- simulate_data(n_obs = 40L, n_pred = 4L, seed = 123)
#   beta_init <- rep(1, 4L)
#
#   loglike <- logLikelihood(beta, X = data_gen$design, y = data_gen$outcome)
#
#   grad_analytic <- gradient_descent(beta = beta_init, X = data_gen$design, y = data_gen$outcome)
#   grad_numeric <- numerical_gradient(func = logLikelihood, x = data_gen$design)
#
#   expect_true(are_all_close(grad_analytic, grad_numeric))
# })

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

test_that("gradient function matches numerical gradient", {
  data_gen <- simulate_data(n_obs = 40L, n_pred = 4L, seed = 123)
  X <- data_gen$design
  y <- data_gen$outcome

  beta_test <- rnorm(4)

  loglik_func <- function(beta) {
    logLikelihood(beta, X = X, y = y, noise_var = 1)
  }

  grad_analytic <- gradient_val(beta = beta_test, X = X, y = y, noise_var = 1)
  grad_numeric <- numerical_gradient(func = loglik_func, x = beta_test)

  # Compare
  expect_true(are_all_close(grad_analytic, grad_numeric,
                            abs_tol = 1e-5, rel_tol = 1e-5))
})
