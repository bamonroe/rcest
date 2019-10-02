#' @title Top level handling of generic likelihood functions
#'
#' @description This function is meant to be called from another function which
#' does the necessary prep to make sure that the layout is acceptable, and
#' especially that the ftypes of the pars and covars or acceptable.
#'
#' @param inst a data.frame or list with relavant data. Must have elements
#' "ID", and "covars"
#' @param init the initial parameters of each ftype
#' @param covars a list of ftypes with sets of covariates
#' @param transforms a numeric vector of transforms for the base parameters,
#' again, rcguts style
#' @param method the method used for the optimizer
#' @param ... named variables passed directly to the likelihood function
#' @export make_parsed
make_parsed <- function(estimates = NULL, covmat = NULL, ftypes = list(), covars = list()) {

  if (is.null(estimates)) stop("You need to pass the estimates given by the rcest function")
  if (is.null(covmat))    stop("You need to pass the covmat given by the calc_hessian")

  # Sanatize the ftypes
  ftypes <- ftype_sanitize(ftypes = ftypes)
  # Sanatize the transforms
  transforms <- trans_sanitize(ftypes, transforms = transforms)
  # Fetch the transform objects
  made_transforms <- trans_make(ftypes = ftypes, transforms = transforms)
  # Sanatize the covariates
  covars <- covar_sanitize(covars = covars, ftypes = ftypes)
  # The index of the base pars
  ft_index <- ftype_index(ftypes = ftypes)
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

    val <- lapply(seq_along(fp), function(fi) {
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

  out_cv <- lapply(names(nftypes$covars), function(ft) {
    fp <- nftypes$init[[ft]]
    ci <- nftypes$covars[[ft]]
    if (length(ci) == 0) return()
    # The index of the base_par
    fi <- ft_index[[ft]]
    # The base_par estimates
    bp_ests <- estimates[fi]
    # The index in the full par vector
    cvi <- cv_index[[ft]]
    cv_out <- lapply(seq_along(bp_ests), function(bi) {
      # Transforms for this parameter
      tr <- made_transforms[[ft]][[bi]]
      # Get the raw index of this particular parameter
      fibi <- fi[bi]

      if (is.list(cvi)) {
        ce <- cvi[[bi]]
        cn <- names(ci[[bi]])
      } else {
        ce <- cvi
        cn <- names(ci)
      }
      omat <- lapply(ce, function(ci) {
        cv <- estimates[ci]
        ee <- estimates[fibi]
        ng <- function(par) {
          tr$g(sum(par)) - tr$g(par[1])
        }
        cmat <- matrix(c(covmat[fibi, fibi], covmat[fibi, ci],
                         covmat[ci,   fibi], covmat[ci,   ci]),
                       byrow = T, nrow = 2, ncol = 2)
        delta_parsed(g = ng, mu = c(ee, cv), sigma = cmat)
      })
      omat <- as.data.frame(do.call(rbind, omat))
      if (nrow(omat) == 0) return(NULL)
      omat$par <- names(fp)[bi]
      omat$covar <- cn
      omat
    })
    cv_out <- do.call(rbind, cv_out)
    cv_out
  })
  out_cv <- do.call(rbind, out_cv)
  out <- rbind(out_base, out_cv)
  rownames(out) <- NULL
  cnames <- colnames(out)
  fvars <- c("par", "covar")
  out <- out[, c(fvars, cnames[which(!cnames %in% fvars)])]


  return(out)
}
