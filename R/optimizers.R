#' @title Set optimizer method
#'
#' @param method the name of the method
#' @param type the type of optimizer this is, "ml" or "bayes"
#' @param fn the function that will be called to do the optimizer. See details.
#'
#' @details The "fn" needs to have the following signature:
#' fn <- function(par, lfun, inst, ftypes, ftindex, options, ...)
#'
#' The function can be anonymous.
#'
#' The parameters are the initial parameters for the function (can go unused),
#' lfun is the wrapper function that will handle covariates, ftypes is a
#' sanitized ftype list, ft_index is the ftype list that shows the index of the
#' parameters in the par vector, options are options for the optimizer, and ...
#' gives additional parameters passed through to the likelihood function. The
#' "options" list should have items for "iterations" governing a stopping
#' condition for iterations, and "report" to determine if or how much verbosity
#' the optimizers should display while solving.
#'
#' @export set_opt
set_opt <- function(method, type = "ml", fn = NULL) {

  if (! all(is.character(method))) {
    stop("The name(s) listed in the 'method' argument must all be strings")
  }
  opt_types <- c("ml", "bayes")
  if (! type %in% opt_types) {
    stop("The 'type' argument must be either 'ml' for Maximum Likelihood, or 'bayes' for Baysian")
  }
  fn <- compiler::cmpfun(fn)

  assign(x = method, value = list(type = type, fn = fn), envir = optimizer_env)
}

#' @title Get optimizer method
#' @export get_opt
get_opt <- function(method) {
  if (! method %in% ls(envir = optimizer_env)) {
    stop("The method '", method, "' is not avaialable. Did you forget to set it?")
  }
  print(method)
  get(method, envir = optimizer_env)
}
