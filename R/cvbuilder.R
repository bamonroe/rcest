#' @title Set covar builder function
#'
#' @param names the names applied to this builder
#' @param fn the function called when this builder is invoked
#' @export set_cvb
set_cvb <- function(names, fn) {
  # Check the arguments
  if (! is.character(names)) {
    stop("'names' must be a character vector")
  }
  if (! is.function(fn)) {
    stop("'fn' must be a function")
  }
  # Check that the function has all the necessary parameters defined
  req_args <- c("inst")
  fn_check(fn, req_args, "fn")

  # The default name for this cvb
  def_name <- names[1]
  # Create the environment elements if they're not there
  for (v in c("maps", "fn")) {
    if (! v %in% ls(envir = top_env$covar_env)) {
      top_env$covar_env[[v]] <- list()
    }
  }
  # All names map to the def_name
  for (n in names) {
    top_env$covar_env[["maps"]][[n]] <- def_name
  }
  # The function is mapped to the def_name only
  top_env$covar_env[["fn"]][[def_name]] <- fn
}

#' @title Covar builder function
#'
#' @description This function can be called in a covars list to generate
#' temporary varibales for the inst for use in estimation.
#'
#' @param name the name of the builder function
#' @param ... named variables passed to the function
#' @export cvb
cvb <- function(name, ...) {
  out <- list(name = name, dotargs = list(...))
  class(out) <- "cvb"
  out
}
# "is" function for cvb
is.cvb <- function(x) "cvb" %in% class(x)
