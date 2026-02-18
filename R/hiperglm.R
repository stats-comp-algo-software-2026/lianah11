#' Output of GLM
#'
#' @param design Design matrix (X).
#' @param outcome Outcome variable (Y).
#' @param optimizer Type of optimization method - type: "pseudo-inverse" or "BFGS"
#' @return hglm object containing the output of the generalized linear model
#' @export
hiper_glm <- function(design, outcome, model, optimizer) {
  supported_models <- c("linear", "logit")
  if (!(model %in% supported_models)){
    stop("Sorry, model is not supported.")
  }

  optimizers <- c("pseudo-inverse", "BFGS")
  if (!(optimizer %in% optimizers)){
    stop("Sorry, that optimizer is not supported.")
  }

  if (model == "linear"){
    mle <- find_mle(design, outcome, optimizer)
  } else if (model == "logit"){
    mle <- find_mle(design, outcome, optimizer)
  }

  hglm_out <- list(coefficients = mle)
  class(hglm_out) <- "hglm"
  return(hglm_out)
}
