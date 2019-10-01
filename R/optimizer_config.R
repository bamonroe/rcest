set_optimizer <- function(opt_fn, namespace, init, lfun_name, method, iterations, neg_fn, control, report, def_controls, ...){
	# Check if necessary lists exist
	if (!exists("optimizers", envir = optimizer_env)) {
		optimizer_env[["optimizers"]] <- list()
	}

	ocfg <- list(namespace    = namespace,
							 init         = init,
							 lfun_name    = lfun_name,
							 method       = method,
							 neg_fn       = neg_fn,
							 iterations   = iterations,
							 control      = control,
							 report       = report,
							 def_controls = def_controls,
							 dots         = list(...))

	optimizer_env[["optimizers"]][[opt_fn]] <- ocfg
}

set_method <- function(method, opt_fn, option = NULL, properties = NULL) {
	# Check if necessary lists exist
	if (!exists("opt_methods", envir = optimizer_env)) {
		optimizer_env[["opt_methods"]] <- list(aliases = list(), maps = list(), options = list())
	}
	if (! opt_fn %in% names(optimizer_env[["optimizers"]])) {
		stop(paste0("Optimizer '", opt_fn, "' is not available. Did you forget to set it first with 'set_optimizer'?"))
	}

	# The default method name
	mname <- method[1]
	# Should be able to call same method without knowing optimizer specific name
	# convention
	for (mn in method) {
		optimizer_env[["opt_methods"]][["aliases"]][[mn]] <- mname
	}
	# The default name is the one that'll actually map to the optimizer function
	optimizer_env[["opt_methods"]][["maps"]][[mname]] <- opt_fn

	# Some options will need to override the default
	optimizer_env[["opt_methods"]][["options"]][[mname]] <- option

	# Some methods also have special things that need to happen elsewhere
	optimizer_env[["opt_methods"]][["props"]][[mname]] <- properties
}

fetch_optimizer <- function(method, init, control, report, iterations ) {
	if (!exists("opt_methods", envir = optimizer_env)) {
		stop(paste0("No methods are set, something is likely very wrong for you to have seen this."))
	} else if (! method %in% names(optimizer_env[["opt_methods"]][["aliases"]])) {
		stop(paste0("Method '", method, "' is not available. Did you forget to set it?"))
	}

	# Get the method details
	mname    <- optimizer_env[["opt_methods"]][["aliases"]][[method]]
	opt_fn   <- optimizer_env[["opt_methods"]][["maps"]][[mname]]
	opt_over <- optimizer_env[["opt_methods"]][["options"]][[mname]]

	# Get the optimizer details
	opt_opts <- optimizer_env[["optimizers"]][[opt_fn]]

	# Override default controls with passed in controls
	def_controls <- opt_opts[["def_controls"]]

	# Override default controls with passed in controls
	control <- listmerge(control, def_controls)
	# Per-Method options can overrule this method
	control <- listmerge(control, opt_over)

	# Some optimizers require iterations to be set in control
	if (opt_opts[["iterations"]][1] == "control") {
		control[[opt_opts[["iterations"]][2]]] <- iterations
	}

	if (opt_opts[["method"]][1] == "control") {
		control[[opt_opts[["method"]][2]]] <- mname
	}


	# Report is a special control
	if (report) {
		control[[opt_opts[["report"]][[1]]]] <- opt_opts[["report"]][[2]]
	} else {
		control[[opt_opts[["report"]][[1]]]] <- opt_opts[["report"]][[3]]
	}

	## ASSEMBLE!!!
	opt_args <- list()
	opt_args[[opt_opts[["init"]]]] <- init

	# Some optimziers don't do maximization, so we can force it
	if (opt_opts$neg_fn) {
		opt_args[[opt_opts[["lfun_name"]]]]  <- function(...) {-lfun_wrap(...)}
	} else {
		opt_args[[opt_opts[["lfun_name"]]]]  <- lfun_wrap
	}
	if (opt_opts[["method"]][1] != "control") {
		opt_args[[opt_opts[["method"]][2]]] <- mname
	}
	opt_args[[opt_opts[["control"]]]]    <- control
	# Some optimizers set iterations directly
	if (opt_opts[["iterations"]][1] == ".") {
		opt_args[[opt_opts[["iterations"]][2]]] <- iterations
	}

	# Fill in the rest of the args
	dot_args <- opt_opts[["dots"]]
	for (dn in names(dot_args)) {
		opt_args[[dn]] <- dot_args[[dn]]
	}

	outlist <- list(optim.use = getFromNamespace(opt_fn, ns = opt_opts[["namespace"]]),
									optim.args = opt_args)

	return(outlist)
}


optimizer_config <- function(method, init, optim.control, report, iterations) {
  # Some methods require a vector of log-likelihoods, other methods
  # require a summed log likedlihood
	return(fetch_optimizer(method, init, optim.control, report, iterations))
}

#' @title Return the names of the optimizer methods available
#'
#' @export method_available
method_available <- function(no_alias = FALSE) {
  if (!no_alias) {
    names(optimizer_env[["opt_methods"]][["aliases"]])
  } else {
    unlist(unique(optimizer_env[["opt_methods"]][["aliases"]]))
  }
}

method2optim <- function(method) {
	mn <- optimizer_env[["opt_methods"]][["aliases"]][[method]]
	return(optimizer_env[["opt_methods"]][["maps"]][[mn]])

  if (method %in% c("BFGS", "Nelder-Mead", "nlm")) {
    optimizer <- "optimx"
  } else if (method %in% c("NR", "CG", "BHHH")) {
    optimizer <- "maxLik"
  } else if (method %in% c("NLOPT_GN_DIRECT")) {
    optimizer <- "nloptr"
  } else {
    stop(paste(method, "is not an available method."))
  }
  return(optimizer)
}

optim_results <- function(m, method, covar_props) {
    # Define our own convcode. 0 is best, 1 means non-small gradient, 2 is
    # iteration limit, then rest is default
  if (method2optim(method) == "optimx") {
    estimates       <- unlist(m[1:length(covar_props$init)])
    likelihood      <- m$value
    convcode        <- m$convcode
    kkt             <- ifelse(is.na(m$kkt1), F, m$kkt1)
    if (kkt & convcode == 0) {
      convcode <- 0
    } else if (convcode == 0) {
      convcode <- 1
    } else if (convcode == 1) {
      convcode <- 2
    }
  } else if (method2optim(method) == "maxLik") {
    estimates       <- m$estimate
    likelihood      <- m$maximum
    convcode        <- m$code

    if (convcode == 1)       convcode <- 0
    else if (convcode == 2)  convcode <- 1
    else if (convcode == 4)  convcode <- 2
  } else if (method2optim(method) == "nloptr") {
    estimates       <- m$solution
    likelihood      <- m$objective
    convcode        <- m$status
  } else if (method2optim(method) == "m_randwalk") {
    estimates       <- m$estimates
    likelihood      <- m$likelihood
    convcode        <- m$convcode
  }

  enames <- names(estimates)
  list(estimates = estimates, likelihood = likelihood, convcode = convcode)
}
