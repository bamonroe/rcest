#' @title Adjust initial values for transforms
#'
#' @param ftypes the list of function types
#' @param init the initial parameters of each ftype
#' @param transforms the ftype list of transforms
#' @param ... named variables passed directly to the likelihood function
#' @export mkinit
mkinit <- function(ftypes, init = list(), transforms = list()) {
  # Sanatize the initial values
  init <- rcguts::init_sanitize(ftypes = ftypes, init = init)
  # Sanatize the transforms
  transforms <- rcguts::trans_make(ftypes = ftypes, transforms = transforms)
  init_out <- lapply(names(init), function(ft) {
    ii <- init[[ft]]
    if (length(ii) == 0) return()

    sapply(1:length(ii), function(fi) {
      tr <- transforms[[ft]][[fi]]
      tr$gi(ii[fi])
    })
  })
  names(init_out) <- names(init)
  init_out
}

#' @title Adjust covariates for transforms
#'
#' @param ftypes the list of function types
#' @param init the initial parameters of each ftype
#' @param covars the covariate list for each ftypes
#' @param transforms the ftype list of transforms
#' @param ... named variables passed directly to the likelihood function
#' @export mkcovars
mkcovars <- function(ftypes, init = list(), covars = list(), transforms = list()) {
  # Sanatize the initial values
  init <- rcguts::init_sanitize(ftypes = ftypes, init = init)
  # Sanatize the covariates
  covars <- covar_sanitize(covars = covars, ftypes = ftypes)
  # Sanatize the transforms
  transforms <- rcguts::trans_make(ftypes = ftypes, transforms = transforms)
  covars_out <- lapply(names(covars), function(ft) {
    # Get the covariates for this ftype
    ct <- covars[[ft]]
    if (length(ct) == 0) return()
    # Get the base parameters for this ftype
    ii <- init[[ft]]

    cout <- lapply(1:length(ii), function(fi) {
      if (is.list(ct)) cf <- ct[[fi]]
      else cf <- ct
      tr <- transforms[[ft]][[fi]]
      val <- sapply(1:length(cf), function(ci) {
        tr$gi(ii[fi] + cf[ci]) - tr$gi(ii[fi])
      })
      names(val) <- names(cf)
      val
    })
    if (length(cout) == 1) cout <- cout[[1]]
    cout
  })
  names(covars_out) <- names(covars)
  covars_out
}
