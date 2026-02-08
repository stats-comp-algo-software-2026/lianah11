#' Coefficients of GLM Output
#'
#' @param glm output
#' @return Nothing important yet
#' @export
coef.hglm <- function(hglm_out){
  model_coefs <- hglm_out$coefficients
  return(model_coefs)
}
