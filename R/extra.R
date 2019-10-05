## Set up environments for set/fetch functions
## For optimizers
optimizer_env <- new.env()
## For ftypes
parser_env <- new.env()
## For transforms
trans_env  <- new.env()
## For reginsts
regex_profile_env <- new.env()

# An optimizer based on the optim function shipped with base R
optim_fn <- function(pars, lfun, wrap_opts, method, optopt) {
  if (!"iterations" %in% names(optopt)) {
    optopt$iterations <- 1000
  }
  if (! "report" %in% names(optopt)) {
    optopt$report <- TRUE
  }
  if (optopt$report) {
    trace <- 1
  } else {
    trace <- 0
  }
  controls <- list(fnscale = -1, trace = trace, maxit = optopt$iterations)
  opt_res <- optim(par = pars,
                   fn = lfun_wrap,
                   method = method,
                   hessian = FALSE,
                   lfun = lfun,
                   wrap_opts = wrap_opts,
                   sum_res = TRUE,
                   control = controls)

  list(estimates = opt_res$par, likelihood = opt_res$value)
}

.onLoad <- function(libname, pkgname) {
  # Set some optimizers that use the build-in optim function
  set_opt(method = c("Nelder-Mead"), type = "ml", fn = optim_fn)
  set_opt(method = c("BFGS"), type = "ml", fn = optim_fn)
  set_opt(method = c("CG"), type = "ml", fn = optim_fn)
  set_opt(method = c("SANN"), type = "ml", fn = optim_fn)
}
