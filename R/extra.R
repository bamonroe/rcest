## Setup environments for set/fetch functions
# For optimizers
optimizer_env <- new.env()
newopt_env <- new.env()

.onLoad <- function(libname, pkgname) {
	## Set default options

	## Setup optimizers
	# optimx optimizer
	set_optimizer(opt_fn       = "optimx",
								namespace    = "optimx",
								init         = "par",
								lfun_name    = "fn",
								method       = c(".", "method"),
								iterations   = c(".", "itnmax"),
								neg_fn       = FALSE,
								control      = "control",
								report       = list("trace", 2, 0),
								def_controls = list(
									trace       = 2,
									REPORT      = 1,
									kkt         = TRUE,
									usenumDeriv = TRUE,
									dowarn      = FALSE,
									maximize    = TRUE
								),
								hessian = FALSE
	)

	# maxLik optimizer
	set_optimizer(opt_fn       = "maxLik",
								namespace    = "maxLik",
								init         = "start",
								lfun_name    = "logLik",
								method       = c(".", "method"),
								iterations   = c("control", "iterlim"),
								neg_fn       = FALSE,
								control      = "control",
								report       = list("printLevel", 2, 0),
								def_controls = list(
									printLevel  = 2
								),
								finalHessian = FALSE
	)

	# nloptr
	set_optimizer(opt_fn       = "nloptr",
								namespace    = "nloptr",
								init         = "x0",
								lfun_name    = "eval_f",
								method       = c("control", "algorithm"),
								iterations   = c("control", "maxeval"),
								neg_fn       = TRUE,
								control      = "opts",
								report       = list("print_level", 2, 0),
								def_controls = list(
								)
	)

	# nloptr
	set_optimizer(opt_fn       = "m_randwalk",
								namespace    = "mopt",
								init         = "init",
								lfun_name    = "fn",
								method       = c(".", "method"),
								iterations   = c(".", "iterations"),
								neg_fn       = FALSE,
								control      = "control",
								report       = list("report", TRUE, FALSE),
								def_controls = list()
	)

	## Setup method associations
	set_method(method = c("BFGS", "bfgs"),
						 opt_fn = "optimx")
	set_method(method = c("Nelder-Mead", "NM", "nm"),
						 opt_fn = "optimx")
	set_method(method = c("nlm"),
						 opt_fn = "optimx")

	set_method(method = c("NR", "Newton-Rhapson", "nr"),
						 opt_fn = "maxLik")
	set_method(method = c("CG", "Conjugate-Gradient", "cg"),
						 opt_fn = "maxLik",
						 properties = list(no_sum = TRUE))
	set_method(method = c("BHHH", "bhhh"),
						 opt_fn = "maxLik",
						 properties = list(no_sum = TRUE))

	set_method(method = c("NLOPT_LN_SBPLX", "sbplx"),
						 opt_fn = "nloptr")
	set_method(method = c("NLOPT_LN_BOBYQA", "bobyqa"),
						 opt_fn = "nloptr")
	set_method(method = c("NLOPT_LN_COBYLA", "cobyla"),
						 opt_fn = "nloptr")
	set_method(method = c("NLOPT_LN_NELDERMEAD", "neldermead"),
						 opt_fn = "nloptr")
	set_method(method = c("NLOPT_LN_PRAXIS", "praxis"),
						 opt_fn = "nloptr")
	set_method(method = c("NLOPT_LN_NEWUOA", "newuoa"),
						 opt_fn = "nloptr")

	set_method(method = c("rwalk"),
						 opt_fn = "m_randwalk")

}
