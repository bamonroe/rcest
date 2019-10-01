calc_hessian <- function(hess_args, estimates, report, cluster_var) {
  # Implement a Sandwich, Huber & White clustered estimator for the covariance matrix
  # Bread %*% Meat %*% Bread
  # The Bread is the inverse of the hessian over the whole likelihood function
  # The Meat is the summed crossproduct of the gradient at each cluster

  # First the bread
  hess_args$x <- estimates
  # Some Reports
  if (report) cat("Calculating Hessian\n")

  if (getOption("rcmle_hess", default = "") == "pracma") {
    hessian <- do.call(hess_wrap_pracma, hess_args)
  } else {
    hessian <- do.call(hess_wrap, hess_args)
  }

  # Inverse of the hessian (Also the non-corrected standard errors)
  covmat <- tryCatch(solve(-hessian), error = function(e) { NA })
  if (report & is.na(covmat[1])) {
    cat("Hessian not positive semi-definite\n")
  }
  # If a clustervar is specified, this will be overridden
  clusters <- 1

  if (! is.null(cluster_var)) {
    if (report) cat("Clustering by", cluster_var, "\n")
    # Implement a sandwich estimator
    # Calculate the Jacobian for the full dataset
    if (report) cat("Solving Jacobian\n")
    jacobian <- do.call(jacobian_wrap, hess_args)

    if (cluster_var == "ID") {
      cluster_var <- hess_args$dot_args$inst$ID
    } else if (cluster_var %in% colnames(hess_args$dot_args$inst$Other_Vars)) {
      cluster_var <- hess_args$dot_args$inst$Other_Vars[[cluster_var]]
    } else {
      stop("Clustervar specified isn't 'ID' or an 'Other_Var' in the instrument")
    }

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



