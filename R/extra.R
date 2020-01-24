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

  if (!"iterations" %in% names(optopt)) optopt$iterations <- 1000
  if (! "report"    %in% names(optopt)) optopt$report     <- TRUE
  if (! "lower"     %in% names(optopt)) optopt$lower      <- -Inf
  if (! "upper"     %in% names(optopt)) optopt$upper      <- Inf

  if (optopt$report) trace <- 1
  else               trace <- 0

  controls <- list(fnscale = -1, trace = trace, maxit = optopt$iterations)
  opt_res <- optim(par = pars,
                   fn = lfun_wrap,
                   method = method,
                   lower = optopt$lower,
                   upper = optopt$upper,
                   hessian = FALSE,
                   lfun = lfun,
                   wrap_opts = wrap_opts,
                   sum_res = TRUE,
                   control = controls)

  list(estimates = opt_res$par, likelihood = opt_res$value)
}

runonce_fn <- function(pars, lfun, wrap_opts, method, optopt) {
  out <- lfun_wrap(par = pars, lfun = lfun, wrap_opts = wrap_opts, sum_res = TRUE)
  list(estimates = pars, likelihood = out)
}

.onLoad <- function(libname, pkgname) {
  # Set some optimizers that use the build-in optim function
  set_opt(method = c("Nelder-Mead", "nelder-mead"), type = "ml", fn = optim_fn)
  set_opt(method = c("BFGS", "bfgs"),               type = "ml", fn = optim_fn)
  set_opt(method = c("CG", "cg"),                   type = "ml", fn = optim_fn)
  set_opt(method = c("SANN", "sann"),               type = "ml", fn = optim_fn)
  set_opt(method = c("Brent", "brent"),             type = "ml", fn = optim_fn)
  set_opt(method = c("L-BFGS-B", "l-bfgs-b"),       type = "ml", fn = optim_fn)

  set_opt(method = c("runonce", "RUN_ONCE"),        type = "ml", fn = runonce_fn)

  set_transform(name = "none",
                g    = function(x) x,
                gi   = function(x) x,
                gp   = function(x) 1)

  set_transform(name = "exp",
                g    = function(x) exp(x),
                gi   = function(x) log(x),
                gp   = function(x) exp(x))

  # Set some regex
  set_reginst_profile(
    name = "standard",
    outcomes = reginst_setup_fn,
    probabilities = reginst_setup_fn,
    times  = reginst_setup_fn,
    choice = function(inst, fname, layout, ...) which(colnames(inst) == "choice"),
    task   = function(inst, fname, layout, ...) which(colnames(inst) == "task"),
    ID     = function(inst, fname, layout, ...) which(colnames(inst) == "ID")
  )

  set_reginst_profile(
    name = "AB",
    outcomes = AB_reginst_setup_fn,
    probabilities = AB_reginst_setup_fn,
    times  = AB_reginst_setup_fn,
    covars = reginst_setup_covar_fn,
    choice  = function(inst, fname, layout, ...) inst$choice,
    task    = function(inst, fname, layout, ...) {
      if ("task" %in% names(inst)) {
        inst$task
      } else {
        rep(NA, nrow(inst))
      }
    },
    cluster = function(inst, fname, layout, ...) matrix(inst$ID, ncol = 1)
  )
}
