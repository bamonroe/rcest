#' @title Top level handling of generic likelihood functions
#'
#' This function is meant to be called from another function which does the
#' necessary prep to make sure that the layout is acceptable, and especially
#' that the ftypes of the pars and covars or acceptable.
#'
#' @param inst a data.frame or list with relavant data. Must have elements "ID", and "covars"
#' @param init the initial parameters of each ftype
#' @param covars a list of ftypes with sets of covariates
#' @param transforms a numeric vector of transforms for the base parameters,
#' again, rcguts style
#' @param method the method used for the optimizer
#' @param ... named variables passed directly to the likelihood function
#' @export make_parsed
make_parsed <- function(ftypes = list(), covars = list(), estimates, covmat) {

  # Sanatize the ftypes
  ftypes <- rcguts::ftype_sanitize(ftypes = ftypes)
  # Sanatize the transforms
  transforms <- trans_sanitize(ftypes, transforms = transforms)
  # Fetch the transform objects
  made_transforms <- rcguts::trans_make(ftypes = ftypes, transforms = transforms)
  # Sanatize the covariates
  covars <- covar_sanitize(covars = covars, ftypes = ftypes)
  # The index of the base pars
  ft_index <- rcguts::ftype_index(ftypes = ftypes)
  # The index of the covars
  cv_index <- covar_index(covars = covars, ftypes = ftypes)

  nftypes <- est_ftypes(estimates = estimates,
                        ftypes = ftypes,
                        covars = covars,
                        transforms = transforms,
                        no_trans = TRUE)

  out_base <- lapply(names(nftypes$init), function(ft) {
    fp <- nftypes$init[[ft]]
    if (length(fp) == 0) return()

    val <- lapply(1:length(fp), function(fi) {
      tr <- made_transforms[[ft]][[fi]]
      est <- res$estimates[ft_index[[ft]][fi]]
      delta_parsed(tr$g, est, sigma = covmat[fi, fi], gp = tr$gp)
    })
    val <- as.data.frame(do.call(rbind, val))

    val$par <- names(fp)
    val$covar <- "_constant"
    val
  })
  out_base <- do.call(rbind, out_base)
  rownames(out_base) <- NULL

  return(out_base)
}

