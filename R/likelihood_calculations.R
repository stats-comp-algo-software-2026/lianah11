logLikelihood <- function(beta, X, y, model = "linear", noise_var = 1) {
  n <- length(y)
  residuals <- y - X %*% beta
  RSS <- t(residuals) %*% (residuals)
  loglik <- -n/2 * log(2*pi) - n/2 * log(noise_var) - RSS / (2*noise_var)
  return(loglik)
}

gradient_descent <- function(beta, X, y, noise_var = 1) {
  residuals <- y - X %*% beta
  gradient <- as.vector(t(X) %*% residuals / noise_var)
  return(gradient)
}


find_mle <- function(X, y, optimizer){
  if (optimizer == "pseudo-inverse"){
    mle <- solve(crossprod(X), crossprod(X,y))
    return(mle)
  } else if (optimizer == "BFGS"){
    beta_init <- rep(0, ncol(X))

    logLike <- logLikelihood(beta = beta_init, X, y)
    grad <- gradient_descent(beta = beta_init, X, y)

    optim <- optim(
      par = beta_init,
      fn = logLike,
      gr = grad,
      method = "BFGS",
      control = list(fnscale = -1)
      mle <- optim$par
    )
  }
  return(mle)
}
