# function to find MLE for specific approaches
find_mle <- function(X, y, optimizer){
  if (optimizer == "pseudo-inverse"){
    mle <- solve(crossprod(X), crossprod(X,y))
  } else if (optimizer == "BFGS"){
    beta_init <- rep(0, ncol(X))

    logLike <- logLikelihood(beta = beta_init, X, y)
    grad <- gradient_val(beta = beta_init, X, y)

    result <- optim(
      par = beta_init,
      fn = function(beta) logLikelihood(beta, X, y, noise_var = 1),
      gr = function(beta) gradient_val(beta, X, y, noise_var = 1),
      method = "BFGS",
      control = list(fnscale = -1))

  }

  # check if mle from BFGS has converged?
  mle <- result$par
  return(mle)
}
