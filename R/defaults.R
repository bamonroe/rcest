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

#' @title Set default environment options for rcest
#'
#' @description Since set_rcenv can clear the default environments, this
#' function provides a way to quickly recover them
#'
#' @export set_rcdefault
set_rcdefault <- function() {

  # Set some optimizers that use the build-in optim function
  set_optimizer(method = c("Nelder-Mead", "nelder-mead"), type = "ml", fn = optim_fn)
  set_optimizer(method = c("BFGS", "bfgs"),               type = "ml", fn = optim_fn)
  set_optimizer(method = c("CG", "cg"),                   type = "ml", fn = optim_fn)
  set_optimizer(method = c("SANN", "sann"),               type = "ml", fn = optim_fn)
  set_optimizer(method = c("Brent", "brent"),             type = "ml", fn = optim_fn)
  set_optimizer(method = c("L-BFGS-B", "l-bfgs-b"),       type = "ml", fn = optim_fn)
  # Optimizers hand-implemented in this package
  set_optimizer(method = c("runonce", "RUN_ONCE"),        type = "ml", fn = runonce_fn)
  set_optimizer(method = c("Newton-Rhapson", "NR", "nr"), type = "ml", fn = nr_opt)

  set_transform(name = "none",
                g    = function(x) x,
                gi   = function(x) x,
                gp   = function(x) 1)

  set_transform(name = "exp",
                g    = function(x) exp(x),
                gi   = function(x) log(x),
                gp   = function(x) exp(x))

  set_transform(name = "logit",
                g    = function(x) 1 / (1 + exp(-x)),
                gi   = function(x) -log((1 / x) - 1),
                gp   = function(x) exp(-x) / (exp(-x) + 1)^2)

  # Set some regex
  set_profile(
    name = "standard",
    outcomes = profile_setup_fn,
    probabilities = profile_setup_fn,
    times  = profile_setup_fn,
    choice = function(inst, fname, layout, ...) which(colnames(inst) == "choice"),
    task   = function(inst, fname, layout, ...) which(colnames(inst) == "task"),
    ID     = function(inst, fname, layout, ...) which(colnames(inst) == "ID"),
    Max    = function(inst, fname, layout, ...) which(colnames(inst) == "Max"),
    Min    = function(inst, fname, layout, ...) which(colnames(inst) == "Min")
  )

  set_profile(
    name = "AB",
    outcomes = AB_profile_setup_fn,
    probabilities = AB_profile_setup_fn,
    times  = AB_profile_setup_fn,
    choice  = function(inst, fname, layout, ...) which(colnames(inst) == "choice"),
    task    = function(inst, fname, layout, ...) which(colnames(inst) == "task"),
    ID      = function(inst, fname, layout, ...) which(colnames(inst) == "ID"),
    Max     = function(inst, fname, layout, ...) which(colnames(inst) == "Max"),
    Min     = function(inst, fname, layout, ...) which(colnames(inst) == "Min")
  )

  # Set default cvb
  set_cvb(c("identity", "id"), function(inst, ...) {
    dargs  <- list(...)

    arenum    <- sapply(dargs, is.numeric)
    fnames    <- names(dargs)
    num_named <- all(fnames[arenum] != "")
    if (!num_named)
      stop("Some arguments to the 'identity' cvb are numeric, but not named")

    arechar     <- sapply(dargs, is.character)
    are_numchar <- all(arechar | arenum)
    if (!are_numchar)
      stop("Some arguments to the 'identity' cvb are not numeric or character")

    ivec <- cvar_vec_to_numeric(unlist(dargs))
    ivec <- ivec[match(unique(names(ivec)), names(ivec))]

    vnames      <- names(ivec)
    check_names <- vnames[!vnames %in% colnames(inst)]
    if (length(check_names) > 0) {
      check_names <- paste0("'", check_names, "'")
      check_names <- paste(check_names, collapse = ", ")
      msg <- paste0("Covariate names ",
                    check_names,
                    " were passed to the identity cvb, but these don't exist in the inst")
      stop(msg)
    }

    cnames <- names(ivec)
    out    <- list(vars = inst[, cnames, drop = F], init = ivec)
    out
  })

}
