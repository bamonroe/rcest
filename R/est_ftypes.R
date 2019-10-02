#' @title Return estimates of parameters as ftype and covars list
#'
#' @param estimates the estimates of a rcest model
#' @param ftypes the ftype list
#' @param covars a list of ftypes with sets of covariates
#' @param no_trans option to skip applying the transforms
#' @export est_ftypes
est_ftypes <- function(estimates, ftypes, covars = list(), transforms = list(), no_trans = FALSE) {

  # Sanatize the ftypes
  ftypes <- rcguts::ftype_sanitize(ftypes = ftypes)
  # Get the names
  ft_names <- rcguts::ftype_parnames(ftypes)
  # Sanatize the covariates
  covars <- covar_sanitize(covars = covars, ftypes = ftypes)
  # Sanatize the transforms
  transforms <- rcguts::trans_make(ftypes = ftypes, transforms = transforms)
  # The index of the base pars
  ft_index <- rcguts::ftype_index(ftypes = ftypes)
  # The index of the covars
  cv_index <- covar_index(covars = covars, ftypes = ftypes)

  # Get the base pars
  init <- lapply(names(ftypes), function(ft) {
    fi <- ft_index[[ft]]
    if (fi[1] == 0) return()
    ests <- estimates[fi]
    pnames <- ft_names[[ft]]
    for (ei in seq_along(ests)) {
      tr <- transforms[[ft]][[ei]]
      if (! no_trans) {
        ests[ei] <- tr$g(ests[ei])
      }
    }
    names(ests) <- pnames
    ests
  })
  names(init) <- names(ftypes)

  # Now the covariate
  cv_init <- lapply(names(covars), function(ft) {
    ci <- covars[[ft]]
    if (length(ci) == 0) return()
    # The index of the base_par
    fi <- ft_index[[ft]]
    # The base_par estimates
    bp_ests <- estimates[fi]
    # The index in the full par vector
    cvi <- cv_index[[ft]]
    cv_out <- lapply(seq_along(bp_ests), function(bi) {
      # Transforms for this parameter
      tr <- transforms[[ft]][[bi]]
      if (is.list(cvi)) {
        ce <- cvi[[bi]]
      } else {
        ce <- cvi
      }
      ovec <- sapply(ce, function(ci) {
        cv <- estimates[ci]
        ee <- estimates[fi]
        if (! no_trans) {
          tr$g(cv + ee) - tr$g(ee)
        } else {
          cv
        }
      })
      names(ovec) <- names(ci)
      ovec
    })
    if (length(cv_out) == 1) cv_out <- cv_out[[1]]
    cv_out
  })
  names(cv_init) <- names(covars)

  list(init = init, covars = cv_init)
}
