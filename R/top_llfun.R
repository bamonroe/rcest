#' @title Top level handling of generic likelihood functions
#'
#' This function is meant to be called from another function which does the
#' necessary prep to make sure that the layout is acceptable, and especially
#' that the ftypes of the pars and covars or acceptable.
#'
#' @param like_fun a user supplied likelihood function meeting the
#' requirements.
#' @param inst an unregistered instrument with all the necessary data
#' @param pars the initial parameters of each ftype
#' @param covars a list of ftypes with sets of covariates
#' @param layout the instrument's layout in rcguts syntax
#' @param transforms a numeric vector of transforms for the base parameters,
#' again, rcguts style
#' @param pnames ftype list of names of base parameters
#' @param method the method used for the optimizer
#' @param iterations the iterations allowed for the method
#' @param report show output the method provides during optimization
#' @param control a list of options passed to the optimizer, not the likelihood
#' function
#' @param sum_fun override the function that picks whether to log or sum(log) of
#' the output of the like_fun
#' @param cluster_var cluster the standard errors by some variable, either "ID"
#' or a variable in "Other_Vars" of a reginst
#' @param ... named variables passed directly to the likelihood function
#' @export top_llfun
top_llfun <- function(like_fun,
                      inst,
                      pars,
                      covars,
                      layout,
                      transforms,
                      pnames,
                      method,
                      iterations,
                      report,
                      control     = list(),
                      sum_fun     = NULL,
                      cluster_var = NULL,
                      fun_eval    = FALSE,
                      ...) {

  # Make an environment to keep track of errors
  error_env <- new.env()
  assign("ERROR", F, envir = error_env)

  # Safe values for iterations
  if ((!is.numeric(iterations)) | (iterations < 1)) {
    iterations <- 150
  }
  iterations <- round(iterations)

  # Available method
  if (! method %in% method_available())
    stop(paste("The 'method' chosen,", method, "is not avaialble."))

  # Drop any ftypes that don't give any parameters
  keep_ft <- lapply(pars, length) > 0

  par_keep <- keep_ft[(names(keep_ft) %in% names(pars))]
  pars     <- pars[par_keep]

  pnames_keep <- keep_ft[(names(keep_ft) %in% names(pnames))]
  pnames      <- pnames[keep_ft]

  covars_keep <- keep_ft[(names(keep_ft) %in% names(covars))]
  covars      <- covars[covars_keep]

  transforms_keep <- keep_ft[(names(keep_ft) %in% names(transforms))]
  transforms      <- transforms[transforms_keep]

  # Not sure if this is too simplified for a general function
  pnames      <- do.call(c, pnames)

  covar_props      <- covar_handler(pars, covars, transforms)
  covar_props$init <- transform_input_full(covar_props$raw_init, transforms, covar_props$cov_index)

  # The parsed names of the fullpar vector
  full_names <- parsed_names(pnames, covar_props)
  names(covar_props$init)     <- full_names
  names(covar_props$raw_init) <- full_names

  # If some covars having missing values, drop the whole row
  if (length(covar_props$ucov_names) != 1){
    covar_inst <- inst[, covar_props$ucov_names]
  } else {
    covar_inst <- matrix(inst[, covar_props$ucov_names], ncol = length(covar_props$ucov_names))
  }

  covar_num_na <- apply(covar_inst, 2, function(col) {
                          length(which(is.na(col)))
               })
  row_keep <- apply(covar_inst, 1, function(row) {
                          !any(is.na(row))
               })
  # Drop em
  inst <- inst[which(row_keep), ]
  # Save the number of rows
  covar_props$row_num <- nrow(inst)

  inst        <- rcguts::reginst(inst, layout)
  covar_inst  <- as.matrix(inst$Other_Vars[, covar_props$ucov_names],
                           ncol = length(covar_props$ucov_names))

  if (ncol(covar_inst) == 0) covar_inst <- matrix(1)

  # Some arguments need to be reused if hessian, gradient, or jacobian wrappers
  # are called, so lets just make it happen in one place for now
  basic_args <- arg_setup(like_fun    = like_fun,
                          covar_inst  = covar_inst,
                          covar_props = covar_props,
                          transforms  = transforms,
                          sum_fun     = sum_fun,
                          ...)

  basic_args$dot_args$inst <- inst

  middle_args               <- basic_args
  middle_args$method        <- method
  middle_args$report        <- report
  middle_args$iterations    <- iterations
  middle_args$optim.control <- control

  # Sanitize the sum_fun for the optimization process
  middle_args$sum_fun <- sum_like_fun(sum_fun, method)

  if (!fun_eval) {
    ## Call the optimizer
    m <- do.call(middle_llfun, middle_args)
    # Get the main bits from the raw optim (m) object, this is different for
    #different optimizers
    n <- optim_results(m, method, covar_props)
  } else {
    lfun_args     <- basic_args
    lfun_args$par <- lfun_args$covar_props$init
    likelihood    <- tryCatch(sum(do.call(lfun_wrap, lfun_args)), error = function(x){x})
    m <- NULL
    n <- list(estimates  = lfun_args$par,
              likelihood = likelihood,
              convcode   = 0)
  }

  hess_info  <- calc_hessian(basic_args, n$estimates, report, cluster_var)
  n$hessian  <- hess_info$hessian
  n$covmat   <- hess_info$covmat
  n$clusters <- hess_info$clusters

  p_res <- transform_output_full(n$estimates,
                                 n$covmat,
                                 covar_props$raw_init,
                                 transforms,
                                 covar_props$cov_pindex)

  # Add in names
  rownames(p_res)     <- full_names
  rownames(n$hessian) <- full_names
  colnames(n$hessian) <- full_names
  rownames(n$covmat)  <- full_names
  colnames(n$covmat)  <- full_names

  # results list
  res <- list(parsed     = p_res,
              estimates  = n$estimates,
              hessian    = n$hessian,
              vcov       = n$covmat,
              clusters   = n$clusters,
              likelihood = -abs(n$likelihood),
              convcode   = n$convcode,
              method     = method,
              transforms = rcguts::get_transform_set(transforms),
              nl_texts   = n$nl_texts,
              N          = covar_props$row_num)

  res$messages <- list()
  if (sum(covar_num_na) > 0) {
    res$messages$CovarsDropped <- covar_num_na
  }

  res$ERROR       <- !all(is.finite(p_res[, "pval"]))
  return(res)
}

middle_llfun <- function(like_fun,
                         covar_inst,
                         covar_props,
                         transforms = NULL,
                         sum_fun = NULL,
                         method,
                         report = F,
                         iterations = NULL,
                         optim.control = list(),
                         dot_args) {

  # Look in optimizer_config.R for optimizer specific funcitons
  opt.config <- optimizer_config(method        = method,
                                 init          = covar_props$init,
                                 optim.control = optim.control,
                                 report        = report,
                                 iterations    = iterations)

  opt.fn   <- opt.config[["optim.use"]]
  opt.args <- opt.config[["optim.args"]]


  opt.args$like_fun    <- like_fun
  opt.args$covar_inst  <- covar_inst
  opt.args$transforms  <- transforms
  opt.args$covar_props <- covar_props
  opt.args$dot_args    <- dot_args
  opt.args$sum_fun     <- sum_fun

  m <- tryCatch(do.call(opt.fn, opt.args), error = function(e) {e})

  return(m)
}
