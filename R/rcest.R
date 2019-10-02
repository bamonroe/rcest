#' @title Top level handling of generic likelihood functions
#'
#' This function is meant to be called from another function which does the
#' necessary prep to make sure that the layout is acceptable, and especially
#' that the ftypes of the pars and covars or acceptable.
#'
#' @param inst a data.frame or list with relavant data. Must have elements "ID", and "covars"
#' @param init the initial parameters of each ftype
#' @param lfun the user defined function to maximize
#' @param ftypes the list of function types
#' @param covars a list of ftypes with sets of covariates
#' @param transforms a numeric vector of transforms for the base parameters,
#' again, rcguts style
#' @param method the method used for the optimizer
#' @param optopt options for use with the optimizer
#' @param ... named variables passed directly to the likelihood function
#' @export rcest
rcest <- function(inst, init, lfun,
                  ftypes = list(), covars = list(), transforms = list(),
                  method, optopt, ...) {

  # Sanatize the ftypes
  ftypes <- ftype_sanitize(ftypes = ftypes)
  # Sanatize the transforms
  transforms <- trans_sanitize(ftypes, transforms = transforms)
  # Fetch the transform objects
  made_transforms <- trans_make(ftypes = ftypes, transforms = transforms)
  # Sanatize the initial values
  init <- init_sanitize(ftypes = ftypes, init = init)
  # Apply transforms to initial values
  made_init <- mkinit(ftypes, init = init, transforms = transforms)
  # Sanatize the covariates
  covars <- covar_sanitize(covars = covars, ftypes = ftypes)
  # Apply the transforms to initial covariate values
  made_covars <- mkcovars(ftypes, init = init, covars = covars, transforms = transforms)
  # The index of the base pars
  ft_index <- ftype_index(ftypes = ftypes)
  # The index of the covars
  cv_index <- covar_index(covars = covars, ftypes = ftypes)

  # The pars are just the unlisted sanitized init and covars
  pars <- c(unlist(made_init), unlist(made_covars))
  names(pars) <- NULL

  opt <- get_opt(method)

  wrap_opts <- list(inst = inst,
                    ftypes = ftypes,
                    ft_index = ft_index,
                    covars = made_covars,
                    cv_index = cv_index,
                    transforms = made_transforms,
                    dot_args = list(...))

  opt_out <- opt$fn(pars = pars, lfun = lfun, wrap_opts = wrap_opts,
                    method = method, optopt = optopt)
  opt_out$ftypes     <- ftypes
  opt_out$covars     <- covars
  opt_out$transforms <- transforms
  opt_out$method     <- method
  opt_out
}



#' @title Top level handling of generic likelihood functions
#'
#' This function is meant to be called from another function which does the
#' necessary prep to make sure that the layout is acceptable, and especially
#' that the ftypes of the pars and covars or acceptable.
#'
#' @param par the raw parameter vector
#' @param lfun the user supplied function to maximize
#' @param inst a data.frame or list with relavant data. Must have elements "ID", and "covars"
#' @param ftypes the ftype list
#' @param ft_index the index list of the ftypes
#' @param covars a list of ftypes with sets of covariates
#' @param cv_index the list of the indexes of the covariates in the full par vector
#' @param transforms a numeric vector of transforms for the base parameters,
#' again, rcguts style
#' @param ... named variables passed directly to the likelihood function
#' @export lfun_wrap
lfun_wrap <- function(par, lfun, wrap_opts, sum_res = TRUE) {

  inst       <- wrap_opts$inst
  ftypes     <- wrap_opts$ftypes
  ft_index   <- wrap_opts$ft_index
  covars     <- wrap_opts$covars
  cv_index   <- wrap_opts$cv_index
  transforms <- wrap_opts$transforms
  dot_args   <- wrap_opts$dot_args

  # Switch major parameters to a matrix
  pmat <- matrix(par, nrow = length(inst$ID), ncol = length(par), byrow = TRUE)

  # Adjust the pmat for the covars
  for (ft in names(covars)) {
    # Par index bits for this ftype
    fi  <- ft_index[[ft]]
    # If the index is zero, there are no parameters here
    if (fi[1] == 0) next
    # Covar bits for this ftype
    cf   <- cv_index[[ft]]
    lcf  <- length(cf)
    ilcf <- is.list(cf)

    # Go through each parameter for function type ft
    for (i in seq_along(fi)) {
      # The index value for base parater i for function type ft
      bi <- fi[i]

      if (ilcf) {
        ci <- cf[[i]]
        cn <- names(covars[[ft]][[i]])
      } else {
        ci <- cf
        cn <- names(covars[[ft]])
      }

      # If this base parameter doesn't have covars, move on
      if (is.null(ci)) next

      if (length(cn) > 1) {
        pmat[, bi] <- pmat[, bi] + rowSums(pmat[, ci] * inst$covars[, cn])
      } else {
        pmat[, bi] <- pmat[, bi] + pmat[, ci] * inst$covars[, cn]
      }

    }
  }

  # Add the transformation to the now summed parameter
  for (ft in names(ft_index)) {
    # Par index bits for this ftype
    fi  <- ft_index[[ft]]
    # If the index is 0, there are no parameters so move along
    if (fi[1] == 0) next
    # Transforms for this ftype
    tf <- transforms[[ft]]
    for (i in seq_along(fi)) {
      # The index value for base parater i for function type ft
      ti <- tf[[i]]
      pmat[, fi[i]] <- ti$g(pmat[, fi[i]])
    }
  }

  bpars <- unique(unlist(ft_index))
  bpars <- length(which(bpars > 0))
  pmat <- pmat[, 1:bpars]
  # Run the user-supplied likelihood funciton
  if (length(dot_args) > 1) {
    ll <- lfun(pmat, inst, ftypes, ft_index, unlist(dot_args, recursive = FALSE))
  } else {
    ll <- lfun(pmat, inst, ftypes, ft_index)
  }
  if (sum_res) {
    ll <- sum(ll)
  }
  ll
}
