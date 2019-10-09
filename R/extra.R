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

  set_transform(name = "none",
                g    = function(x) {x},
                gi   = function(x) {x},
                gp   = function(x) {1})

  set_transform(name = "exp",
                g    = function(x) {exp(x)},
                gi   = function(x) {log(x)},
                gp   = function(x) {exp(x)})

  # Set some regex
  set_reginst_profile(
    name = "standard",
    outcomes = reginst_setup_fn,
    probabilities = reginst_setup_fn,
    times  = reginst_setup_fn,
    covars = reginst_setup_covar_fn,
    choice  = function(inst, fname, layout, ...) { inst$choice },
    task    = function(inst, fname, layout, ...) {
      if ("task" %in% names(inst)) {
        inst$task
      } else {
        rep(NA, nrow(inst))
      }
    },
    cluster = function(inst, fname, layout, ...) { matrix(inst$ID, ncol = 1) }
  )

  set_reginst_profile(
    name = "AB",
    outcomes = AB_reginst_setup_fn,
    probabilities = AB_reginst_setup_fn,
    times  = AB_reginst_setup_fn,
    covars = reginst_setup_covar_fn,
    choice  = function(inst, fname, layout, ...) { inst$choice },
    task    = function(inst, fname, layout, ...) {
      if ("task" %in% names(inst)) {
        inst$task
      } else {
        rep(NA, nrow(inst))
      }
    },
    cluster = function(inst, fname, layout, ...) { matrix(inst$ID, ncol = 1) }
  )
}
