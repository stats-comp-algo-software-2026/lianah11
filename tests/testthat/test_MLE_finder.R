test_that("MLE finding algorithm comparison", {
  dat <- simulate_data(n_obs = 40L, n_pred = 4L, seed = 123)

  # what to put for option?
  pseudo_inv <- hiper_glm(design = dat$design, outcome = dat$outcome, option = list(mle_finder = "pseudo inverse"))
  stats_optim <- hiper_glm(design = dat$design, outcome = dat$outcome, option = list(mle_finder = "BFGS"))

  expect_true(are_all_close(pseudo_inv, stats_optim))
})
