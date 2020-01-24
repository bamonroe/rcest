#' @title Return estimates of parameters as ftype and covars list
#'
#' @param res the result of the rcest optimization
#' @export est_ftypes
est_ftypes <- function(res) {
  # Check the res obj
  res_check(res)

  # Sanatize the ftypes
  ftypes <- ftype_sanitize(ftypes = res$ftypes)
  # Sanatize the covariates
  covars <- covar_sanitize(covars = res$covars, ftypes = ftypes)
  # Sanatize the transforms
  transforms <- trans_make(ftypes = ftypes, transforms = res$transforms)
  # The index of the base pars
  ft_index <- ftype_index(ftypes = ftypes)
  # The index of the covars
  cv_index <- covar_index(covars = covars, ftypes = ftypes)

  # Get the base pars
  init <- lapply(names(ftypes), function(ft) {
    fi <- ft_index[[ft]]
    if (fi[1] == 0) return()
    ests <- res$estimates[fi]

    pobj <- get_parser(ftype = ft, fname = ftypes[[ft]])

    for (ei in seq_along(ests)) {
      tr <- transforms[[ft]][[ei]]
      ests[ei] <- tr$g(ests[ei])
    }
    names(ests) <- pobj$par_names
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
    bp_ests <- res$estimates[fi]
    # The index in the full par vector
    cvi <- cv_index[[ft]]

    cv_out <- lapply(seq_along(bp_ests), function(bi) {
      # Transforms for this parameter
      tr <- transforms[[ft]][[bi]]

      if (is.list(cvi)) {
        ce <- cvi[[bi]]
        cn <- names(ci[[bi]])
      } else {
        ce <- cvi
        cn <- names(ci)
      }

      ovec <- sapply(ce, function(ci) {
        cv <- res$estimates[ci]
        ee <- res$estimates[fi[bi]]
        out <- tr$g(cv + ee) - tr$g(ee)
        out
      })
      names(ovec) <- cn
      ovec
    })

    # The parser object gives the names of the parameters
    pobj <- get_parser(ftype = ft, fname = ftypes[[ft]])

    names(cv_out) <- pobj$par_names
    if (length(cv_out) == 1) cv_out <- cv_out[[1]]
    cv_out
  })
  names(cv_init) <- names(covars)

  list(init = init, covars = cv_init)
}
