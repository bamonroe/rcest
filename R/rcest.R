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
#' @export rcest
rcest <- function(inst, init, lfun,
                  ftypes = list(), covars = list(), transforms = list(),
                  method, optopt, ...) {

  # Sanatize the ftypes
  ftypes <- ftype_sanitize(ftypes = ftypes)
  # Sanatize the initial values
  init <- init_sanitize(ftypes = ftypes, init = init)
  # Sanatize the covariates
  covars <- covar_sanitize(covars = covars, ftypes = ftypes)
  # Sanatize the transforms
  transforms <- rcguts::trans_make(ftypes = ftypes, transforms = transforms)

  # The index of the base pars
  ft_index <- ftype_index(ftypes = ftypes)
  # The index of the covars
  cv_index <- covar_index(covars = covars, ftypes = ftypes)

  # The pars are just the unlisted sanitized init and covars
  pars <- c(unlist(init), unlist(covars))
  names(pars) <- NULL

  opt <- get_opt(method)

  opt$fn(
      pars       = pars,
      lfun       = lfun,
      inst       = inst,
      ftypes     = ftypes,
      ft_index   = ft_index,
      covars     = covars,
      cv_index   = cv_index,
      transforms = transforms,
      optopt     = optopt,
      ...)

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
#' @export lfun_wrap2
lfun_wrap2 <- function(par, lfun, inst,
                       ftypes, ft_index, covars, cv_index,
                       transforms, sum_res = TRUE, ...) {
  # Switch major parameters to a matrix
  pmat <- matrix(par, nrow = length(inst$ID), ncol = length(par), byrow = TRUE)

  # Adjust the pmat for the covars
  for (ft in names(ft_index)) {
    fi <- ft_index[[ft]]
    tf <- transforms[[ft]]

    cf <- cv_index[[ft]]

    # Check if there are covars for this ft, if not, just move along
    if (length(cf) == 0) {
      next
    }

    # Go through each parameter for function type ft
    for (i in 1:length(fi)) {
      # The index value for base parater i for function type ft
      bi <- fi[i]
      # The index values for covars associated with base parameter i for function type ft
      if (is.list(cf)) {
        ci <- cv_index[[ft]][[i]]
        cn <- names(covars[[ft]][[i]])
      } else {
        ci <- cv_index[[ft]]
        cn <- names(covars[[ft]])
      }
      ti <- tf[[i]]
      if (length(cn) > 1) {
        pmat[, bi] <- pmat[, bi] + rowSums(pmat[, ci] * inst$covars[, cn])
      } else {
        pmat[, bi] <- pmat[, bi] + pmat[, ci] * inst$covars[, cn]
      }
      pmat[, bi] <- ti$g(pmat[, bi])
    }
  }
  bpars <- length(unique(unlist(ft_index)))
  pmat <- pmat[, 1:bpars]
  # Run the user-supplied likelihood funciton
  ll <- lfun(pmat, inst, ftypes, ft_index, ...)
  if (sum_res) {
    ll <- sum(ll)
  }
  ll
}

jacobian_wrap2 <- function(par, lfun, inst,
                       ftypes, ft_index, covars, cv_index,
                       transforms, sum_res = TRUE, ...) {
  hess_out <- numDeriv::jacobian(
                  func        = lfun_wrap2,
                  x           = par,
                  method      = "Richardson",
                  lfun        = lfun,
                  inst        = inst,
                  ftypes      = ftypes,
                  ft_index    = ft_index,
                  covars      = covars,
                  cv_index    = cv_index,
                  transforms  = transforms,
                  sum_res = FALSE,
                  ...)

  return(hess_out)
}

hess_wrap2 <- function(par, lfun, inst,
                       ftypes, ft_index, covars, cv_index,
                       transforms, sum_res = TRUE, ...) {
  hess_out <- numDeriv::hessian(
                  func        = lfun_wrap2,
                  x           = par,
                  method      = "Richardson",
                  method.args = list(r = 6, v = 2),
                  lfun    = lfun,
                  inst    = inst,
                  ftypes  = ftypes,
                  ft_index   = ft_index,
                  covars     = covars,
                  cv_index   = cv_index,
                  transforms = transforms,
                  sum_res = TRUE,
                  ...)

  return(hess_out)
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
#' @export calc_hessian2
calc_hessian2 <- function(opt_res, inst, lfun, ftypes, covars, report = TRUE, ...) {

  # Sanatize the ftypes
  ftypes <- ftype_sanitize(ftypes = ftypes)
  # Sanatize the covariates
  covars <- covar_sanitize(covars = covars, ftypes = ftypes)
  # Sanatize the transforms
  transforms <- rcguts::trans_make(ftypes = ftypes, transforms = transforms)

  # The index of the base pars
  ft_index <- ftype_index(ftypes = ftypes)
  # The index of the covars
  cv_index <- covar_index(covars = covars, ftypes = ftypes)

  # The variable to cluser on
  cluster_var <- inst$ID

  # Implement a Sandwich, Huber & White clustered estimator for the covariance matrix
  # Bread %*% Meat %*% Bread
  # The Bread is the inverse of the hessian over the whole likelihood function
  # The Meat is the summed crossproduct of the gradient at each cluster

  # First the bread
  # Some Reports
  cat("Calculating Hessian\n")

  hessian <- hess_wrap2(par = opt_res$estimates,
                        lfun = lfun,
                        inst = inst,
                        ftypes = ftypes,
                        ft_index = ft_index,
                        covars = covars,
                        cv_index = cv_index,
                        transforms = transforms,
                        sum_res = TRUE,
                        ...)

  # Inverse of the hessian (Also the non-corrected standard errors)
  covmat <- tryCatch(solve(-hessian), error = function(e) { NA })
  if (report & is.na(covmat[1])) {
    cat("Hessian not positive semi-definite\n")
  }
  # If a clustervar is specified, this will be overridden
  clusters <- 1

  if (! is.null(cluster_var)) {
    if (report) cat("Clustering by ID\n")
    # Implement a sandwich estimator
    # Calculate the Jacobian for the full dataset
    if (report) cat("Solving Jacobian\n")

    jacobian <- jacobian_wrap2(
                          par = opt_res$estimates,
                          lfun = lfun,
                          inst = inst,
                          ftypes = ftypes,
                          ft_index = ft_index,
                          covars = covars,
                          cv_index = cv_index,
                          transforms = transforms,
                          sum_res = TRUE,
                          ...)


    # Now for each cluster, reduce the jabobian to the gradiant, just a colsum
    UIDs <- unique(cluster_var)
    clusters <- length(UIDs)

    Meat   <- lapply(UIDs, function(uid) {
        # Which rows of the jacobian belong to the cluster
        rkeep <- which(cluster_var == uid)
        # The gradient is just the element sum of the jacobian fore every observation
        # If there is only one observation for a cluster, than the jacobian of that observation
        # is the gradient. But I think it's probably a mistake if this occurs, so warn.
        tryCatch({
        if (length(rkeep) == 1) {
          warning(paste0("Cluster var has only one observation for uid: ", uid))
          ngrad <- jacobian[rkeep, ]
        } else {
          ngrad <- colSums(jacobian[rkeep, ])
        }
        },
        error = function(e) {
          cat("Meat:\n")
          print(head(jacobian))
          print(nrow(jacobian))
          cat("rkeep:\n")
          print(head(rkeep))
          print(length(rkeep))
          stop("Error when calculating Sandwhich estimator.")
        })
        # Cross product
        -ngrad %*% t(-ngrad)
      }) %>%
      Reduce(f = "+") # Sum all the cross products by element

    # Implement the sandwich and save it
    covmat   <- covmat %*% Meat %*% covmat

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
