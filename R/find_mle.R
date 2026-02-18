# function to find MLE for specific approaches

find_mle <- function(design, outcome, optimizer){
  beta <- rep(0, ncol(design))

  if (model == "linear"){
    if (optimizer == "pseudo-inverse"){
      mle <- solve(crossprod(design), crossprod(design, outcome))
    } else if (optimizer == "BFGS"){

      # logLike <- log_likelihood_linear(beta = beta_init, design, outcome)
      # grad <- gradient_val(beta = beta_init, design, outcome)

      result <- optim(
        par = beta,
        fn = function(beta) log_likelihood_linear(beta, design, outcome, noise_var = 1),
        gr = function(beta) gradient_val(beta, design, outcome, noise_var = 1),
        method = "BFGS",
        control = list(fnscale = -1))

      if (result$convergence != 0) {
        warning("BFGS has not converged")
      }
    }


  } else if (model == "logit"){
    if (optimizer == "Newton"){
      mle <- newton_raphson(beta, design, outcome)

    } else if (optimizer == "BFGS"){
      result <- optim(
        par = beta,
        fn = log_likelihood_logit,
        gr = gradient_logit,
        design = design,
        outcome = outcome,
        method = "BFGS",
        control = list(fnscale = -1))

      if (result$convergence != 0){
        warning("BFGS has not converged")
      }
    }
  }
  mle <- result$par

  return(mle)
}
