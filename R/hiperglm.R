#' Output of GLM
#'
#' @param design Design matrix (X).
#' @param outcome Outcome variable (Y).
#' @param optimizer Type of optimization method
#' @return List containing the output of the generalized linear model
#' @export
hiper_glm <- function(design, outcome, model = "linear", optimizer) {
  supported_models <- c("linear", "logit")
  if (!(model %in% supported_models)){
    stop("Sorry, model is not supported.")
  }

  optimizers = c("pseudo-inverse", "BFGS")
  if (!(optimizer %in% optimizers)){
    stop("Sorry, that optimizer is not supported.")
  }

  mle <- find_mle(X = design, y = outcome, optimizer)

  hglm_out <- list(coefficients = mle)
  class(hglm_out) <- "hglm"
  return(hglm_out)
}
