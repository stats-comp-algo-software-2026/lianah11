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

  expect_true(are_all_close(grad_analytic, grad_numeric,
                            abs_tol = 1e-5, rel_tol = 1e-5))
})
