#' @title Newton-Rhapson Optimizer
#'
#' @description Finds the maximum of a function
#'
#' @param x the initial parameters of the function
#' @param fn the objective function being maximized
#' @param optopt a list of options for the optimizer
#' @param ... named variables passed directly to the objective function
#' @export nr
nr <- function(x, fn, optopt = list(), ...) {

  if (! "grad_break" %in% names(optopt)) {
    optopt$grad_break <- 0.00001
  }
  if (! "lambda_break" %in% names(optopt)) {
    optopt$lambda_break <- 0.00001
  }
  if (! "lambda_scale" %in% names(optopt)) {
    optopt$lambda_scale <- 2
  }
  if (! "iterations" %in% names(optopt)) {
    optopt$iterations <- Inf
  }
  if (! "report" %in% names(optopt)) {
    optopt$report <- F
  }

  # iteration break
  ibreak <- F
  # lambda break
  lbreak <- F
  # gradient break
  gbreak <- F

  # Initial values
  x0 <- x
  l0 <- fn(x0, ...)
  lambda <- 1
  count  <- 0
  while (TRUE) {
    # Test if we're breaking iterations
    if (count >= optopt$iterations) {
      ibreak <- T
      break
    }
    # Calculate the gradient
    g  <- grad(fn, x0, ...)
    if (all(abs(g) < optopt$grad_break)) {
      gbreak <- T
      break
    }
    # Increment the count if we haven't broken out
    count <- count + 1

    if (optopt$report) cat("Iteration:", count, ", fn:", l0, "\n")

    h  <- hessian(fn, x0, ...)
    x1 <- x0 + lambda * solve(-h) %*% g
    l1 <- fn(x1, ...)

    if (l1 > l0) {
      x0 <- x1
      l0 <- l1
      lambda <- lambda * optopt$lambda_scale
    } else {
      lambda <- lambda / optopt$lambda_scale
    }
    if (lambda < optopt$lambda_break) {
      lbreak <- T
      break
    }
  }

  retcode <- 0
  if (gbreak) {
    retcode <- 0
  } else if (lbreak) {
    retcode <- 1
  } else if (ibreak) {
    retcode <- 2
  }

  list(par = c(x0), value = l0, grad = g,
       init = x, iterations = count, retcode = retcode)
}

# Function for set_optimizer
nr_opt <- function(pars, lfun, wrap_opts, method, optopt) {
  if (! "iterations" %in% names(optopt)) {
    optopt$iterations <- 100
  }
  if (! "grad_break" %in% names(optopt)) {
    optopt$grad_break <- 0.00001
  }
  if (! "lambda_break" %in% names(optopt)) {
    optopt$lambda_break <- 0.00001
  }
  if (! "lambda_scale" %in% names(optopt)) {
    optopt$lambda_scale <- 2
  }
  if (! "report" %in% names(optopt)) {
    optopt$report <- F
  }
  out <- nr(x = pars,
            fn = rcest::lfun_wrap,
            optopt = optopt,
            sum_res = TRUE,
            wrap_opts = wrap_opts,
            lfun = lfun)

  list(estimates = out$pars, likelihood = out$value)
}
