#' Simple linear regression package wrapper
#'
#' @useDynLib SimpLin, .registration = TRUE
#' @importFrom Rcpp sourceCpp
#' @name SimpLin-package
NULL

#' Simple linear regression using RcppArmadillo
#' 
#' Fits a simple linear regression model of y on x using C++ backend.
#' 
#' @param x Numeric vector of predictors.
#' @param y Numeric vector of responses, same length as 'x'.
#' 
#' @return A list with elements:
#' \describe{
#'    \item{Coefs}{Estimated beta_0, and beta_1 coefficients, and their standard errors.}
#'    \item{CIs}{Lower and Upper bounds for the 95 percent confidence intervals of the estimates.}
#'    \item{Residuals}{Residuals.}
#'    \item{Predicted}{Fitted Values.}
#'    }
#'    
#' @name SimpLin
#' @author
#' Adon Osimo <ajosimo88@gmail.com>
#' 
#' 
#' @examples
#' # Simple Example
#' x <- 1:10
#' y <- 2*x + rnorm(10)
#' fit <- SimpLinR(x, y)
#' fit
#' @export
SimpLinR <- function(x,y){
  #Defense
  if(!is.numeric(x)){
    stop("The vector 'x' must be numeric.", call. = FALSE)
  }
  if(!is.numeric(y)){
    stop("The vector 'y' must be numeric.", call. = FALSE)
  }  
  if(length(x) != length(y)){
    stop("The vectors 'x' and 'y' must be the same length.", call. = FALSE)
  }
  if(length(x) < 3){
    stop("For confidence intervals, we need x and y to contain at least 3 elements")
  }
  
  #Everything is good 
  SimpLinCpp(x,y)
}