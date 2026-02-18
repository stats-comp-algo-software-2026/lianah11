test_that("gradient function matches numerical gradient for linear regression", {
  data_gen <- simulate_data(n_obs = 40L, n_pred = 4L, seed = 123)

  beta_test <- rnorm(4)

  loglik_func <- function(beta) {
    log_likelihood_linear(beta, design = data_gen$design, outcome = data_gen$outcome, noise_var = 1)
  }

  grad_analytic <- gradient_linear(beta = beta_test, design = data_gen$design, outcome = data_gen$outcome, noise_var = 1)
  grad_numeric <- numerical_gradient(func = loglik_func, x = beta_test)

  expect_true(are_all_close(grad_analytic, grad_numeric,
                            abs_tol = 1e-5, rel_tol = 1e-5))
})
