res_check <- function(res = NULL) {
  if (is.null(res)) {
    stop("You need to pass in the result of the rcest function")
  }

  if (! "ftypes" %in% names(res)) {
    stop("You need to pass a 'res' argument that contains an 'ftypes' list")
  }

  if (! "covars" %in% names(res)) {
    stop("You need to pass a 'res' argument that contains an 'covars' list")
  }

  if (! "transforms" %in% names(res)) {
    stop("You need to pass a 'res' argument that contains an 'transforms' list")
  }
}

inst_check <- function(inst = NULL) {
  if (! is.data.frame(inst)) {
    stop("'inst' needs to be a data.frame, not a '", class(inst), "'")
  }
}
