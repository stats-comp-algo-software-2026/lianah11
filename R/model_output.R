#' Coefficients of GLM Output
#'
#' @param hglm object
#' @return Nothing important yet
#' @export
coef.hglm <- function(hglm_out){
  model_coefs <- hglm_out$coefficients
  return(model_coefs)
}


#' Covariance of GLM Output
#'
#' @param hglm object
#' @return Nothing important yet

#' @export
vcov.hglm <- function(hglm_out){
  warning("This function has yet to be implemented.")
}



#' Print GLM Output
#'
#' @param hglm object
#' @return Nothing important yet
#' @export
print.hglm <- function(hglm_out){
  cat("Output of hiper_glm. \n")
}
