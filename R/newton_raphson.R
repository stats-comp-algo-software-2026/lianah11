newton_raphson <- function(beta, design, outcome, max_iter = 100, tolerance = 1e-8){
  design <- as.matrix(design)
  outcome <- as.vector(outcome)

  distance <- 100000
  iter <- 0

  while(distance > tolerance && iter < max_iter){
    iter <- iter + 1

    hessian <- analytic_hessian(beta, design, outcome)
    gradient <- gradient_logistic(beta, design, outcome)

    beta_new <- beta - solve(hessian, gradient)

    distance <- max(abs(beta_new - beta))

    beta <- beta_new
  }

  if (distance > tolerance) {
    warning("Maximum iterations reached without convergence")
  } else {
    cat("Converged in", iter, "iterations\n")
  }

  return(beta)
}
