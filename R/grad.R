grad_checker <- function(o, allow_multi_value) {
  if (! all(is.numeric(o))) {
    stop("The function passed to 'grad' does not return a numeric value at " %+%
         "the inital parameters")
  }

  if (! allow_multi_value & length(o) > 1) {
    stop("The function passed to 'grad' does not return a scalar value." %+%
         " Maybe you need 'jacobian'?")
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
#' @lapply The lapply function to use when calculating gradients, defaults to
#' base lapply
#' @param ... named variables passed directly to the function
#' @export grad
grad <- function(fn,
                 x,
                 step = .Machine$double.eps ^ (1 / 3),
                 lapply = base::lapply,
                 ...) {

  # Step can be a vector of different sized steps for the different x's
  yu <- x + step
  yd <- x - step
  # Ensure step is a vector
  step <- yu - x

  gchecker <- T
  # Allow multi-valued objective functions only sometimes. When using grad
  # directly, it isn't meant to allow non-scalar outputs, but with hessian or
  # jacobian it is.
  if (exists("allow_multi_value", envir = parent.frame(), inherits = FALSE)) {
    allow_multi_value <- get("allow_multi_value",
                             envir = parent.frame(),
                             inherits = FALSE)
  } else {
    allow_multi_value <- FALSE
  }

  # Pre allocate the sets of parameters to calculate over
  sets <- base::lapply(seq_along(x), function(i) {
    upper    <- x
    upper[i] <- yu[i]
    lower    <- x
    lower[i] <- yd[i]
    list(u = upper, l = lower, s = step[i])
  })

  #if (gchecker) grad_checker(a, allow_multi_value)
  #gchecker <- F

  gfun <- function(pvec, ...) {
    a    <- fn(pvec$u, ...)
    # Run the checker, but only once
    b    <- fn(pvec$l, ...)
    (a - b) / (2 * pvec$s)
  }

  # There is scope to parallelize this function here if need be
  out <- lapply(sets, gfun, ...)
  out <- do.call(cbind, out)
  # Collapse the dimensions
  if (nrow(out) == 1) out <- c(out)
  out
}

#' @title Find the jacobian of a function
#'
#' @description Get the jacobian of a function using a 2-sided delta method.
#' The jacobian is the gradient at every observation, so this function mainly
#' provides a convienience wrapper around grad to allow non-scalar functions.
#'
#' @param fn the function being derived
#' @param x the parameters at which the gradient is being calulated
#' @param step the size of the step used for the delta. Can be a vector where
#' each element matches to a corresponding x
#' @lapply The lapply function to use when calculating gradients, defaults to
#' base lapply
#' @param ... named variables passed directly to the function
#' @export jacobian
jacobian <- function(fn,
                     x,
                     step = .Machine$double.eps ^ (1 / 4),
                     lapply = base::lapply,
                     ...) {
  allow_multi_value <- TRUE
  grad(fn, x, step = step, lapply = lapply, ...)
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
#' @lapply The lapply function to use when calculating gradients, defaults to
#' base lapply
#' @param ... named variables passed directly to the function
#' @export hessian
hessian <- function(fn,
                    x,
                    step = .Machine$double.eps ^ (1 / 4),
                    hlapply = base::lapply,
                    glapply = base::lapply,
                    ...) {
  gwrap <- function(x, ...) {
    allow_multi_value <- FALSE
    grad(fn, x, step = step, lapply = glapply, ...)
  }
  allow_multi_value <- TRUE
  grad(gwrap, x, step = step, lapply = hlapply, ...)
}
