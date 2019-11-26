deriv_wrap <- function(deriv_type, par, lfun, wrap_opts, ...) {
  deriv_prov <- getOption("rcest_deriv", default = "numDeriv")
  if (deriv_type == "grad") {
    if (deriv_prov == "numDeriv")    deriv_fun <- numDeriv::grad
    else if (deriv_prov == "pracma") deriv_fun <- pracma::grad
    sum_res <- TRUE
  } else if (deriv_type == "hessian") {
    if (deriv_prov == "numDeriv")    deriv_fun <- numDeriv::hessian
    else if (deriv_prov == "pracma") deriv_fun <- pracma::hessian
    sum_res <- TRUE
  } else if (deriv_type == "jacobian") {
    if (deriv_prov == "numDeriv")    deriv_fun <- numDeriv::jacobian
    else if (deriv_prov == "pracma") deriv_fun <- pracma::jacobian
    sum_res <- FALSE
  } else {
    stop(paste0("'", deriv_type, "' was passed as a deriv type and this doesn't make sense."))
  }

  if (deriv_prov == "numDeriv") {
    deriv_out <- deriv_fun(func        = lfun_wrap,
                           x           = par,
                           method      = "Richardson",
                           lfun        = lfun,
                           wrap_opts   = wrap_opts,
                           sum_res     = sum_res,
                           ...)
  } else if (deriv_prov == "pracma") {
    deriv_out <- deriv_fun(f = lfun_wrap,
                           x0 = par,
                           lfun = lfun,
                           wrap_opts = wrap_opts,
                           sum_res = sum_res,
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

  if (is.null(res))  stop("You need to pass in the result of the rcest function")
  if (is.null(inst)) stop("You need to pass in the instrument used in the rcest function")
  if (is.null(lfun)) stop("You need to pass in the lfun used in the rcest function")

  if ("ftypes" %in% names(res)) {
    ftypes <- res$ftypes
  } else {
    stop("You need to pass a 'res' argument that contains an 'ftypes' list")
  }

  if ("covars" %in% names(res)) {
    covars <- res$covars
  } else {
    stop("You need to pass a 'res' argument that contains an 'covars' list")
  }

  if ("transforms" %in% names(res)) {
    transforms <- res$transforms
  } else {
    stop("You need to pass a 'res' argument that contains an 'transforms' list")
  }

  if (! is.data.frame(inst)) {
    stop("'inst' needs to be a data.frame, not a '", class(inst), "'")
  }

  if (! deriv %in% c("grad", "jacobian", "hessian")) {
    stop("'derive' must be one of 'grad', 'jacobian', or 'hessian'")
  }

  wrap_opts <- get_wrap_opts(inst = inst,
                             ftypes = ftypes,
                             covars = covars,
                             transforms = transforms,
                             init = list(), ...)

  out_deriv <- deriv_wrap(deriv_type = deriv, par = res$estimates,
                        lfun = lfun, wrap_opts = wrap_opts)

  out_deriv

}

#' @title Calculate hessian
#'
#' @param res the result of the rcest optimization
#' @param inst the inst passed to rcest
#' @param lfun the lfun passed to rcest
#' @param cluster the variable to cluster on
#' @param ... the ... passed to rcest
#'
#' @export calc_hessian
calc_hessian <- function(res = NULL, inst = NULL, lfun = NULL,
                         cluster = "cluster", ...) {

  if (is.null(res))  stop("You need to pass in the result of the rcest function")
  if (is.null(inst)) stop("You need to pass in the instrument used in the rcest function")
  if (is.null(lfun)) stop("You need to pass in the lfun used in the rcest function")

  if ("ftypes" %in% names(res)) {
    ftypes <- res$ftypes
  } else {
    stop("You need to pass a 'res' argument that contains an 'ftypes' list")
  }

  if ("covars" %in% names(res)) {
    covars <- res$covars
  } else {
    stop("You need to pass a 'res' argument that contains an 'covars' list")
  }

  if ("transforms" %in% names(res)) {
    transforms <- res$transforms
  } else {
    stop("You need to pass a 'res' argument that contains an 'transforms' list")
  }

  if (! is.data.frame(inst)) {
    stop("'inst' needs to be a data.frame, not a '", class(inst), "'")
  }

  if (! is.null(cluster)) {
    if (! cluster %in% colnames(inst)) {
      stop(paste0("cluster variable '", cluster, "' is not in the inst"))
    }
  }

  wrap_opts <- get_wrap_opts(inst = inst,
                             ftypes = ftypes,
                             covars = covars,
                             transforms = transforms,
                             init = list(), ...)


  # Implement a Sandwich, Huber & White clustered estimator for the covariance
  # matrix
  # Bread %*% Meat %*% Bread
  # The Bread is the inverse of the hessian over the whole likelihood function
  # The Meat is the summed crossproduct of the gradient at each cluster

  # First the bread
  # Some Reports
  cat("Calculating Hessian\n")

  hessian <- deriv_wrap(deriv_type = "hessian", par = res$estimates,
                        lfun = lfun, wrap_opts = wrap_opts)

  # Inverse of the hessian (Also the non-corrected standard errors)
  covmat <- tryCatch(solve(-hessian), error = function(e) { NA })
  if (is.na(covmat[1])) {
    cat("Hessian not positive semi-definite\n")
    return(list(hessian = hessian, covmat = NA, clusters = NA))
  }


  if (! is.null(cluster)) {
    # The variable to cluser on
    cluster_var <- inst[[cluster]]
    UIDs        <- unique(cluster_var)
    clusters    <- length(UIDs)
    cat(paste0("Clustering by '", cluster, "'. Solving Jacobian\n"))
    # Implement a sandwich estimator
    # Calculate the Jacobian for the full dataset

    jacobian <- deriv_wrap(deriv_type = "jacobian", par = res$estimates,
                          lfun = lfun, wrap_opts = wrap_opts)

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
    return(list(hessian = hessian, covmat = covmat, clusters = clusters))
  } else {
    return(list(hessian = hessian, covmat = covmat, clusters = 1))
  }
}
