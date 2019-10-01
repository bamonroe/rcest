#' Maximum Likelihood Optimization for Jointly Estimating Time and Risk Preferences
#'
#' This function provides Maximum Likelihood estimation on lottery choice data
#' commonly collected in economic experiments. The variable designating a
#' choice must be named "choice", and a variable designating different
#' individuals must be named "ID".

#' @param init an ftype list of intitial parameters of the constants
#' @param inst the instrument containing the choices, options and probabilities.
#' @param covars an ftype list of covariates with optional initial values.
#' @param ftypes an ftypes list of functions to estimate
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
#' @export rctime_optim
rctime_optim <- function(init       = NULL,
                         inst       = NULL,
                         layout     = NULL,
                         covars     = list(),
                         ftypes     = NULL,
                         qids       = list(risk = NULL, time = NULL),
                         method     = "NR",
                         iterations = NA,
                         report     = TRUE,
                         control    = list(),
                         transforms = NULL,
                         cluster    = NULL,
                         fun_eval   = FALSE,
                         debug      = FALSE,
                         ...) {

	## Check for necessary values
	# need to pass an instrument
	if (is.null(inst)) {
		stop("inst is empty, need to specifiy an instrument to do the optimization")
	}
	if (is.null(layout)) {
		stop("layout is empty, need to specifiy an instrument layout to do the optimization")
	}

	if (is.null(qids[["risk"]]) | is.null(qids[["time"]])) {
		stop("You must specify the quid list(risk = <risk_qid>, time = <time_qid>)")
	}

	## First, set up the new "tsfun" as a clone of "sfun"
	rcguts::set_parser(ftype    = "tsfun",
	                   inherits = "sfun")

	if (! "tsfun" %in% ftypes) ftypes$tsfun <- ftypes$sfun

	ftypes <- rcguts::ftype_parser(ftypes)
	# Get the names of the parameters
	pnames <- rcguts::ftype_parnames(ftypes)
	# The default parameters
	default_pars <- rcguts::ftype_initial(ftypes)
	# The transforms for the given functions
	if (is.null(transforms)) {
		transforms <- rcguts::ftype_transforms(ftypes)
	}
	# The index of the pars mat
	par_index <- rcguts::ftype_index(ftypes)

	# Replace default pars with passed init pars
	for (ftn in names(init)) {
		if (ftn %in% names(default_pars)) {
			default_pars[[ftn]] <- init[[ftn]]
		}
	}

	debug_env <- new.env()
	if (debug[1]) {
		debug_env$debug <- TRUE
		debug_env$current_fcall <- 0
		debug_env$every_fcall <- debug[2]
	} else {
		debug_env$debug <- FALSE
		debug_env$current_fcall <- 0
		debug_env$every_fcall   <- 0
	}

  # Get the likelihoods
	res <- tryCatch(
		rcmle::top_llfun(
			like_fun    = time_like_fun,
			inst        = inst,
			pars        = default_pars,
			covars      = covars,
			layout      = layout,
			transforms  = transforms,
			pnames      = pnames,
			method      = method,
			iterations  = iterations,
			report      = report,
			control     = control,
			ftypes      = ftypes,
			ft_index    = rcguts::ftype_index(ftypes),
			sum_fun     = "log",
			cluster_var = cluster,

			## additional variables used just in the function
			qids        = qids,
			debug_env   = debug_env
		),
		error = function(e) {
			list(ERROR = e)
		})
	res$ftypes <- ftypes
	res
}

time_like_fun <- function(pmat,
												  inst,
												  ftypes,
												  ft_index,
												  qids,
												  debug_env) {

	# Increment the number of times this funciton has been called
	debug_env$current_fcall <- debug_env$current_fcall + 1

	# Split the instrument into its constituant parts
	inst_split <- rcguts::splitinst(inst)
	# Get the individual pieces
	risk_inst <- inst_split[[qids[["risk"]]]]$inst
	time_inst <- inst_split[[qids[["time"]]]]$inst
	# Which rows of the inst belong to each instrument
	risk_rows <- inst_split[[qids[["risk"]]]]$rows
	time_rows <- inst_split[[qids[["time"]]]]$rows

	# risk utility parameters
	risk_upars <- pmat[risk_rows, ]
	# risk ftypes needs to drop tfun
	risk_ftypes        <- ftypes
	risk_ftypes$tfun   <- "none"
	risk_ft_index      <- ft_index
	risk_ft_index$tfun <- 1
	## Calculate the likelihood for the risk task
	risk_likelihood <- rcguts::mlgeneral(risk_upars, risk_inst, risk_ftypes, risk_ft_index)

	# time utility parameters
	time_upars <- pmat[time_rows, ]
	# time ftypes needs to set sfun to tsfun
	time_ftypes      <- ftypes
	time_ftypes$sfun <- time_ftypes$tsfun
	# And the index needs to be changed as well
	time_ft_index      <- ft_index
	time_ft_index$sfun <- ft_index$tsfun

	## Calculate the likelihood for the risk task
	time_likelihood <- rcguts::mlgeneral(time_upars, time_inst, time_ftypes, time_ft_index)

	## Join the likelihoods together in the same rows that they came in
	like <- vector(mode = "numeric", length = length(risk_likelihood) + length(time_likelihood))
	like[risk_rows] <- risk_likelihood
	like[time_rows] <- time_likelihood

	rll <- sum(log(risk_likelihood))
	tll <- sum(log(time_likelihood))

	debugger(debug_env, "\n")
	debugger(debug_env, "fcall:   ", debug_env$current_fcall)
	debugger(debug_env, "pmat:    ", colMeans(pmat))
	debugger(debug_env, "Risk:    ", rll)
	debugger(debug_env, "Time:    ", tll)
	debugger(debug_env, "Like:    ", rll + tll)

	like
}

debugger <- function(debug_env, ...) {
	if (debug_env$debug) {
		if (debug_env$current_fcall %% debug_env$every_fcall == 0) {
			do.call(cat, list(...))
			cat("\n")
		}
	}
}
