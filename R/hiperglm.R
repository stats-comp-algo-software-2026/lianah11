#' Output of GLM
#'
#' @param design Design matrix (X).
#' @param outcome Outcome variable (Y).
#' @return List containing the output of the generalized linear model
#' @export
hiper_glm <- function(design, outcome) {
  warning("This function has yet to be implemented.")
  hglm_out <- list()
  class(hglm_out) <- "hglm"
  return(hglm_out)
}
