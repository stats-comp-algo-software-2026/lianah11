test_that("MLE estimates match between pseudo-inverse and BFGS for linear model", {
  dat <- simulate_data(n_obs = 40L, n_pred = 4L, seed = 123)

  pseudo_inv <- hiper_glm(design = dat$design, outcome = dat$outcome, optimizer = "pseudo-inverse")
  stats_optim <- hiper_glm(design = dat$design, outcome = dat$outcome, optimizer = "BFGS")

  expect_true(are_all_close(coef(pseudo_inv), coef(stats_optim)))
})
