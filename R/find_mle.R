# function to find MLE for specific approaches

find_mle <- function(design, outcome, model, optimizer){
  beta <- rep(0, ncol(design))

  if (model == "linear"){
    if (optimizer == "pseudo-inverse"){
      mle <- solve(crossprod(design), crossprod(design, outcome))
    } else if (optimizer == "BFGS"){

      lin_result <- optim(
        par = beta,
        fn = function(beta) log_likelihood_linear(beta, design, outcome, noise_var = 1),
        gr = function(beta) gradient_linear(beta, design, outcome, noise_var = 1),
        method = "BFGS",
        control = list(fnscale = -1))

      if (lin_result$convergence != 0) {
        warning("BFGS has not converged")
      }
      mle <- lin_result$par
    }


  } else if (model == "logit"){
    if (optimizer == "Newton"){
      mle <- newton_raphson(beta, design, outcome)

    } else if (optimizer == "BFGS"){
      log_result <- optim(
        par = beta,
        fn = log_likelihood_logistic,
        gr = gradient_logistic,
        design = design,
        outcome = outcome,
        method = "BFGS",
        control = list(fnscale = -1))

      if (log_result$convergence != 0){
        warning("BFGS has not converged")
      }
      mle <- log_result$par
    }

  }

  return(mle)
}
