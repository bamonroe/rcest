grad_checker <- function(o) {
  if (! is.numeric(o)) {
    stop("The function passed to 'grad' does a numeric value at the inital parameters")
  }
}

#' @title Find the gradient of a function
#'
#' @description Get the gradient of a function using a 2-sided delta method.
#'
#' @param fn the function being derived
#' @param x the parameters at which the gradient is being calulated
#' @param step the size of the step used for the delta. Can be a vector where
#' each element matches to a corresponding x
#' @param ... named variables passed directly to the function
#' @export grad
grad <- function(fn, x, step = .Machine$double.eps ^ (1 / 3), ...) {
  # Step can be a vector of different sized steps for the different x's
  yu <- x + step
  yd <- x - step
  # Ensure step is a vector
  step <- yu - x

  gchecker <- T

  # There is scope to parallelize this function here if need be
  out <- lapply(seq_along(x), function(i) {
    y    <- x

    y[i] <- yu[i]
    a    <- fn(y, ...)

    # Run the checker, but only once
    if (gchecker) grad_checker(a)
    gchecker <- F

    y[i] <- yd[i]
    b    <- fn(y, ...)

    (a - b) / (2 * step[i])
  })
  out <- do.call(cbind, out)
  # Collapse the dimensions
  if (nrow(out) == 1) out <- c(out)
  out
}

#' @title Find the hessian of a function
#'
#' @description Get the hessian of a function using a 2-sided delta method. The
#' hessian is the gradient of the gradient, so this function mainly provides a
#' convienience wrapper around calls to grad.
#'
#' @param fn the function being derived
#' @param x the parameters at which the gradient is being calulated
#' @param step the size of the step used for the delta. Can be a vector where
#' each element matches to a corresponding x
#' @param ... named variables passed directly to the function
#' @export hess
hess <- function(fn, x, step = .Machine$double.eps ^ (1 / 4), ...) {
  gwrap <- function(x, ...) grad(fn, x, step = step, ...)
  grad(gwrap, x, step = step, ...)
}
