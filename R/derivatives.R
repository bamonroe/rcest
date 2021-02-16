deriv_selector <- function(deriv_type) {
  deriv_prov <- getOption("rcest_deriv", default = "rcest")

  if (deriv_type == "grad") {
    if      (deriv_prov == "rcest")    deriv_fun <- rcest::grad
    else if (deriv_prov == "numDeriv") deriv_fun <- numDeriv::grad
    else if (deriv_prov == "pracma")   deriv_fun <- pracma::grad
    sum_res <- TRUE
  } else if (deriv_type == "hessian") {
    if      (deriv_prov == "rcest")    deriv_fun <- rcest::hessian
    else if (deriv_prov == "numDeriv") deriv_fun <- numDeriv::hessian
    else if (deriv_prov == "pracma")   deriv_fun <- pracma::hessian
    sum_res <- TRUE
  } else if (deriv_type == "jacobian") {
    if      (deriv_prov == "rcest")    deriv_fun <- rcest::jacobian
    else if (deriv_prov == "numDeriv") deriv_fun <- numDeriv::jacobian
    else if (deriv_prov == "pracma")   deriv_fun <- pracma::jacobian
    sum_res <- FALSE
  } else {
    stop(paste0("'", deriv_type, "' was passed as a deriv type and this doesn't make sense."))
    deriv_fun
}

deriv_wrap <- function(deriv_type, par, lfun, wrap_opts, ...) {
  deriv_fun <- deriv_selector(deriv_type)

  if (deriv_prov == "rcest") {
    deriv_out <- deriv_fun(fn        = lfun_wrap,
                           x         = par,
                           lfun      = lfun,
                           wrap_opts = wrap_opts,
                           sum_res   = sum_res,
                           ...)
  } else if (deriv_prov == "numDeriv") {
    deriv_out <- deriv_fun(func      = lfun_wrap,
                           x         = par,
                           method    = "Richardson",
                           lfun      = lfun,
                           wrap_opts = wrap_opts,
                           sum_res   = sum_res,
                           ...)
  } else if (deriv_prov == "pracma") {
    deriv_out <- deriv_fun(f         = lfun_wrap,
                           x0        = par,
                           lfun      = lfun,
                           wrap_opts = wrap_opts,
                           sum_res   = sum_res,
                           ...)
  }
  deriv_out
}

#' @title Calculate Numeric Derivitives of Likelihood Function
#'
#' @param res the result of the rcest optimization
#' @param inst the inst passed to rcest
#' @param lfun the lfun passed to rcest
#' @param deriv the type of derivitive, "grad", "jacobian", or "hessian"
#' @param ... the ... passed to rcest
#'
#' @export calc_deriv
calc_deriv <- function(res = NULL, inst = NULL, lfun = NULL, deriv = "grad", ...) {

  # Check the res obj
  res_check(res)
  # Check the inst obj
  inst_check(inst)

  if (is.null(lfun)) stop("You need to pass in the lfun used in the rcest function")

  if (! deriv %in% c("grad", "jacobian", "hessian")) {
    stop("'derive' must be one of 'grad', 'jacobian', or 'hessian'")
  }

  wrap_opts <- get_wrap_opts(inst = inst,
                             ftypes = res$ftypes,
                             covars = res$covars,
                             transforms = res$transforms,
                             init = list(), ...)

  out_deriv <- deriv_wrap(deriv_type = deriv,
                          par = res$estimates,
                          lfun = lfun,
                          wrap_opts = wrap_opts)

  out_deriv

}

#' @title Calculate the Covariance Matrix
#'
#' @description Calculate the covariance matrix of a set of estimates,
#' optionally clustering on multiple variables.
#'
#' @param res the result of the rcest optimization
#' @param inst the inst passed to rcest
#' @param lfun the lfun passed to rcest
#' @param cluster the variables to cluster on
#' @param ... the ... passed to rcest
#'
#' @export calc_covmat
calc_covmat <- function(res = NULL, inst = NULL, lfun = NULL,
                         cluster = NULL, ...) {

  # Check the res obj
  res_check(res)
  # Check the inst obj
  inst_check(inst)

  if (is.null(lfun)) stop("You need to pass in the lfun used in the rcest function")

  if (! is.null(cluster)) {
    if (! all(cluster %in% colnames(inst))) {
      stop(paste0("cluster variable '",
                  cluster[! cluster %in% colnames(inst)],
                  "' is not in the inst"))
    }
  }

  wrap_opts <- get_wrap_opts(inst = inst,
                             ftypes = res$ftypes,
                             covars = res$covars,
                             transforms = res$transforms,
                             init = list(), ...)

  # Implement a Sandwich, Huber & White clustered estimator for the covariance
  # matrix
  # Bread %*% Meat %*% Bread
  # The Bread is the inverse of the hessian over the whole likelihood function
  # The Meat is the summed crossproduct of the gradient at each cluster

  # First the bread
  # Some Reports
  hessian <- deriv_wrap(deriv_type = "hessian", par = res$estimates,
                        lfun = lfun, wrap_opts = wrap_opts)

  # Inverse of the hessian (Also the non-corrected standard errors)
  covmat <- tryCatch(solve(-hessian), error = function(e) NA)
  if (is.na(covmat[1])) {
    return(NA)
  }

  if (! is.null(cluster)) {
    for (c_var in cluster) {
      # The variable to cluser on
      cluster_var <- inst[[c_var]]
      uids        <- unique(cluster_var)
      clusters    <- length(uids)
      # Implement a sandwich estimator
      # Calculate the Jacobian for the full dataset
      jacobian <- deriv_wrap(deriv_type = "jacobian", par = res$estimates,
                            lfun = lfun, wrap_opts = wrap_opts)

      # Now for each cluster, reduce the jabobian to the gradient, just a colsum
      meat <- lapply(uids, function(uid) {
          # Which rows of the jacobian belong to the cluster
          rkeep <- which(cluster_var == uid)
          # The gradient is just the element sum of the jacobian for every observation
          # If there is only one observation for a cluster, than the jacobian of that observation
          # is the gradient. But I think it's probably a mistake if this occurs, so warn.
          if (length(rkeep) == 1) {
            warning(paste0("Cluster var has only one observation for uid: ", uid))
            ngrad <- jacobian[rkeep, ]
          } else {
            ngrad <- colSums(jacobian[rkeep, ])
          }
          # Cross product
          tcrossprod(-ngrad, -ngrad)
        })
      meat <- Reduce(f = "+", x = meat) # Sum all the cross products by element

      # Implement the sandwich and save it so it can be used with the next cluster
      # variable, if there is one, or returned.
      covmat <- covmat %*% meat %*% covmat

      # I'm not clear what the Stata manual reccommends as an adjustment to the
      # covariance matrix.  It seems to suggest that the following correction
      # should be used ONLY if "robust" standard errors are being calculated. But
      # the robust standard error correction shouldn't be used for maximum
      # likelihood so I'm going to leave out this adjustment for now. It changes
      # the standard errors by a little more than 1% of their value if there are
      # 100 clusters.
      #
      # M <- length(UIDs)
      # covmat  <- covmat * (M / (M - 1))
    }
  }

  return(covmat)
}
