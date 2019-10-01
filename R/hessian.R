deriv_wrap <- function(deriv_type, par, lfun, inst,
                       ftypes, ft_index, covars, cv_index,
                       transforms, ...) {
  if (deriv_type == "grad") {
    deriv_fun <- numDeriv::grad
    sum_res <- TRUE
  } else if (deriv_type == "hessian") {
    deriv_fun <- numDeriv::hessian
    sum_res <- TRUE
  } else if (deriv_type == "jacobian") {
    deriv_fun <- numDeriv::jacobian
    sum_res <- FALSE
  } else {
    stop(paste0("'", deriv_type, "' was passed as a deriv type and this doesn't make sense."))
  }
  deriv_out <- deriv_fun(
                  func        = lfun_wrap,
                  x           = par,
                  method      = "Richardson",
                  lfun        = lfun,
                  inst        = inst,
                  ftypes      = ftypes,
                  ft_index    = ft_index,
                  covars      = covars,
                  cv_index    = cv_index,
                  transforms  = transforms,
                  sum_res     = sum_res,
                  ...)

}

#' @title Calculate hessian
#'
#' @param opt_res the result of the rcest optimization
#' @param inst the inst passed to rcest
#' @param lfun the lfun passed to rcest
#' @param ftypes the ftypes passed to rcest
#' @param covars the covars passed to rcest
#' @param ... the ... passed to rcest
#'
#' @export calc_hessian
calc_hessian <- function(opt_res, inst, lfun, ftypes, covars, report = TRUE, ...) {

  # Sanatize the ftypes
  ftypes <- rcguts::ftype_sanitize(ftypes = ftypes)
  # Sanatize the covariates
  covars <- covar_sanitize(covars = covars, ftypes = ftypes)
  # Sanatize the transforms
  transforms <- rcguts::trans_make(ftypes = ftypes, transforms = transforms)

  # The index of the base pars
  ft_index <- rcguts::ftype_index(ftypes = ftypes)
  # The index of the covars
  cv_index <- covar_index(covars = covars, ftypes = ftypes)

  # The variable to cluser on
  cluster_var <- inst$ID
  UIDs <- unique(cluster_var)
  clusters <- length(UIDs)

  # Implement a Sandwich, Huber & White clustered estimator for the covariance matrix
  # Bread %*% Meat %*% Bread
  # The Bread is the inverse of the hessian over the whole likelihood function
  # The Meat is the summed crossproduct of the gradient at each cluster

  # First the bread
  # Some Reports
  cat("Calculating Hessian\n")

  hessian <- deriv_wrap(deriv_type = "hessian",
                        par = opt_res$estimates,
                        lfun = lfun,
                        inst = inst,
                        ftypes = ftypes,
                        ft_index = ft_index,
                        covars = covars,
                        cv_index = cv_index,
                        transforms = transforms,
                        ...)

  # Inverse of the hessian (Also the non-corrected standard errors)
  covmat <- tryCatch(solve(-hessian), error = function(e) { NA })
  if (report & is.na(covmat[1])) {
    cat("Hessian not positive semi-definite\n")
    return(list(hessian = hessian, covmat = covmat, clusters = clusters))
  }

  if (! is.null(cluster_var)) {
    if (report) cat("Clustering by ID\n")
    # Implement a sandwich estimator
    # Calculate the Jacobian for the full dataset
    if (report) cat("Solving Jacobian\n")

    jacobian <- deriv_wrap(deriv_type = "jacobian",
                          par = opt_res$estimates,
                          lfun = lfun,
                          inst = inst,
                          ftypes = ftypes,
                          ft_index = ft_index,
                          covars = covars,
                          cv_index = cv_index,
                          transforms = transforms,
                          ...)

    # Now for each cluster, reduce the jabobian to the gradient, just a colsum
    Meat <- lapply(UIDs, function(uid) {
        # Which rows of the jacobian belong to the cluster
        rkeep <- which(cluster_var == uid)
        # The gradient is just the element sum of the jacobian fore every observation
        # If there is only one observation for a cluster, than the jacobian of that observation
        # is the gradient. But I think it's probably a mistake if this occurs, so warn.
        if (length(rkeep) == 1) {
          warning(paste0("Cluster var has only one observation for uid: ", uid))
          ngrad <- jacobian[rkeep, ]
        } else {
          ngrad <- colSums(jacobian[rkeep, ])
        }
        # Cross product
        -ngrad %*% t(-ngrad)
      })
    Meat <- Reduce(f = "+", x = Meat) # Sum all the cross products by element

    # Implement the sandwich and save it
    covmat <- covmat %*% Meat %*% covmat

    # I'm not clear what the Stata manual reccommends as an adjustment to the
    # covariance matrix.  It seems to suggest that the following correction
    # should be used ONLY if "robust" standard errors are being calculated. But
    # the robust standard error correction shouldn't be used for maximum
    # likelihood so I'm going to leave out this adjustment for now. It changes
    # the standard errors by a little more than 1% of their value if there are
    # 100 clusters.
    #
    #M <- length(UIDs) n$covmat  <- n$covmat * (M / (M - 1))
  }
  return(list(hessian = hessian, covmat = covmat, clusters = clusters))
}
