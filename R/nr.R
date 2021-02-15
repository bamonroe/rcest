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
  if (! "trace" %in% names(optopt)) {
    optopt$trace <- 0
  }

  # iteration break
  ibreak <- F
  # lambda break
  lbreak <- F
  # gradient break
  gbreak <- F

  # Initial values
  x0 <- x
  xp <- NA
  l0 <- fn(x0, ...)
  lambda <- 1
  count  <- 0
  while (TRUE) {
    # Test if we're breaking iterations
    if (count >= optopt$iterations) {
      ibreak <- T
      break
    }

    # If we're adjusting lambda, we don't need to re-calculate g and h
    x0p <- if (!is.finite(xp[1])) T else any(xp != x0)

    # Calculate the gradient
    if (x0p) g <- grad(fn, x0, ...)
    if (all(abs(g) < optopt$grad_break)) {
      gbreak <- T
      break
    }
    # Increment the count if we haven't broken out
    count <- count + 1

    if (optopt$report && x0p) cat(paste0("Iteration: ", count, ", fn:", l0), "\n")

    if (x0p) {
      h  <- hessian(fn, x0, ...)
      fi <- solve(-h)
    }
    p <- c(fi %*% g)
    # Calculate next step
    x1 <- x0 + lambda * p
    l1 <- fn(x1, ...)
    l1 <- if (!is.finite(l1)) -Inf else l1

    if (optopt$trace == 1) {
      cat("\n\n")
      cat("g:",  g,  "\n")
      cat("h:\n")
      print(h)
      cat("s(h):\n")
      print(solve(-h))
      cat("p:",  p,  "\n")
      cat("x0:", x0, "\n")
      cat("x1:", x1, "\n")
      cat("l0:", l0, "\n")
      cat("l1:", l1, "\n")
    }

    xp <- x0
    if (l1 > l0) {
      x0 <- x1
      l0 <- l1
      lambda <- lambda * optopt$lambda_scale
      lambda <- if (lambda < 1) 1 else lambda
    } else {
      count  <- count - 1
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
  if (! "trace" %in% names(optopt)) {
    optopt$trace <- 0
  }

  out <- nr(x = pars,
            fn = rcest::lfun_wrap,
            optopt = optopt,
            sum_res = TRUE,
            wrap_opts = wrap_opts,
            lfun = lfun)

  list(estimates = out$par,
       likelihood = out$value,
       retcode = out$retcode,
       grad = out$grad,
       iterations = out$iterations)
}
