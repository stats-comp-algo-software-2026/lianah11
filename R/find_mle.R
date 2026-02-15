# need to redesign this function - want to return MLE after both if/else sttements have run
# function to find MLE for specific approaches
find_mle <- function(design, outcome, optimizer){
  if (optimizer == "pseudo-inverse"){
    mle <- solve(crossprod(design), crossprod(design, outcome))
  } else if (optimizer == "BFGS"){
    beta_init <- rep(0, ncol(design))

    logLike <- logLikelihood(beta = beta_init, design, outcome)
    grad <- gradient_val(beta = beta_init, design, outcome)

    result <- optim(
      par = beta_init,
      fn = function(beta) log_likelihood_linear(beta, design, outcome, noise_var = 1),
      gr = function(beta) gradient_val(beta, design, outcome, noise_var = 1),
      method = "BFGS",
      control = list(fnscale = -1))
  }
  # check if mle from BFGS has converged
  if (result$convergence != 0) {
    warning("BFGS has not converged")
  }

  mle <- result$par
  return(mle)
}
