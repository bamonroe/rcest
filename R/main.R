#' ML function for EUT
#'
#' This function provides Maximum Likelihood estimation on lottery choice data
#' commonly collected in economic experiments. Currently, only binary chocie
#' data is supported in the form of a single data.frame, with the outcomes of
#' options named as "A0, A1, ..., Ax" and "B0, B1, ..., Bx", and the
#' probabilities of the associated outcomes as "pA0, pA1, ..., pAx" and "pB0,
#' pB1, ..., pBx". The variable designating a choice must be named "choice",
#' and a variable designating different individuals must be named "ID".  These
#' needn't be rank ordered, the argument "clean = T" will do this for RDU
#' models.
#'
#' @param init the intitial base parameters for the likelihood function.
#' @param inst the instrument containing the choices, options and probabilities.
#' @param covars make the parameters a linear function of these covariates
#' @param ftypes an ftypes list of functions to estimate
#' @param pfun probability weighting funciton type, EUT fornone
#' @param ufun utility function type, "CRRA" for x^(1-r)/(1-r) and "pow" for x^r
#' @param sfun stochastic function type, "contextual" for Wilcox (2008)
#' contextual utility, "strong" for "Fechner" Utility
#' @param dfun cummulative distrubution function used as linking function,
#' "logit" or "normal"
#' @param method The optimization routine: BFGS, Nelder-Mead, nlm, NR
#' @param iterations The maximum number of iterations
#' @param report logical, display optimization progress or not
#' @param control A list passed to optimizer as "control", this is different
#' for c("BFGS", "Nelder-Mead", "nlm"), which uses optimx, and c("NR"), which
#' uses maxLik.
#' @param transforms an 'ftype' list of transforms values to override the defaults
#' @param cluster the name of a variable used to cluster standard errors, either
#' "ID" or a variable in "Other_Vars" of a registered instrument.
#' @param ... names parameters passed directly to the optimizer, which may in
#' turn pass them directly to the likelihood function
#' @export ML.optim
ML.optim <- function(init       = NULL,
                     inst       = NULL,
                     layout     = NULL,
                     covars     = list(),
                     pfun       = "eut",
                     ufun       = "crra",
                     sfun       = "contextual",
                     dfun       = "logit",
                     ftypes     = NULL,
                     method     = "NR",
                     iterations = NA,
                     report     = TRUE,
                     control    = list(),
                     transforms = NULL,
                     cluster    = NULL,
                     fun_eval   = FALSE,
                     ...) {

  ## Check for necessary values
  # need to pass an instrument
  if (is.null(inst)) {
    stop("inst is empty, need to specifiy an instrument to do the optimization")
  }
  if (is.null(layout)) {
    stop("layout is empty, need to specifiy an instrument layout to do the optimization")
  }

  # Parse the functions
  # This function also checks the avialability of the functions
  if (is.null(ftypes)) {
    ftypes <- list(ufun = ufun, pfun = pfun, sfun = sfun, dfun = dfun)
  }

  ftypes <- rcguts::ftype_parser(ftypes)

  # For the "nonpar" utiltiy function, we need to redefine the non-par
  # parser to handle the number of utilities we're going to estimate
  if (ftypes$ufun == "nonpar") {

    # Get the regex profile for this layout
    re_profile <- rcguts::get_regex_profile(layout)
    inst_regex <- re_profile$inst_regex
    out_regex  <- re_profile$out_regex

    # Get the instrument variables
    opt_names   <- colnames(inst)[grep(pattern = inst_regex, x = colnames(inst))]
    opts        <- opt_names[grep(pattern = out_regex, x = opt_names)]
    # Get the unique outcomes
    unique_outs <- sort(unique(unlist(inst[, opts])))
    num_non_par <- length(unique_outs)

    rcguts::set_parser(
            ftype      = "ufun",
            fname      = c("nonpar", "nopar", "nonparametric", "non-parametric"),
            transforms = rep("none", num_non_par - 2),
            def_pars   = seq(from = 0, to = 1, length.out = num_non_par)[2:(num_non_par - 1)],
            par_names  = paste0("u", 2:(num_non_par - 1)),
            description = "Non-parmetric utility function"
            )
  }

  # The default parameters
  default_pars <- rcguts::ftype_initial(ftypes)
  if (!is.null(init)) {
    default_pars <- listmerge(init, default_pars)
  }

  # How are these parameters transformed
  def_tansforms <- rcguts::ftype_transforms(ftypes)
  if (is.null(transforms)) {
    transforms <- def_tansforms
  } else {
    transforms <- listmerge(transforms, def_tansforms)
  }

  # Names of the parameters
  pnames    <- rcguts::ftype_parnames(ftypes)
  # Get the index values for the ftypes
  par_index <- rcguts::ftype_index(ftypes)

  res <- tryCatch(
    top_llfun(
      like_fun          = rcguts::mlgeneral,
      inst              = inst,
      pars              = default_pars,
      covars            = covars,
      layout            = layout,
      transforms        = transforms,
      pnames            = pnames,
      method            = method,
      iterations        = iterations,
      report            = report,
      control           = control,
      cluster_var       = cluster,
      fun_eval          = fun_eval,
      sum_fun           = "log",

      fun_types         = ftypes,
      par_index         = par_index
    ),
    error = function(e) {
      list(ERROR = TRUE, e = e)
    })
  # Add ftypes
  res$ftypes <- ftypes

  if (exists("unique_outs")) {
    res$unique_outs <- unique_outs
  }

  return(res)
}
