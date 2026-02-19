test_that("gradient function matches numerical gradient for logistic model", {
  data_gen <- simulate_data(n_obs = 40L, n_pred = 4L, seed = 123)

  beta_test <- rnorm(4)

  loglike_logit <- function(beta){
    log_likelihood_logistic(beta, design = data_gen$design, outcome = data_gen$outcome)
  }

  analytic_grad <- gradient_logistic(beta = beta_test, design = data_gen$design, outcome = data_gen$outcome)
  numeric_grad <- numerical_gradient(func = loglike_logit, x = beta_test)

  expect_true(are_all_close(analytic_grad, numeric_grad,
                            abs_tol = 1e-5, rel_tol = 1e-5))
})
