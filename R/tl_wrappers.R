sum_like_fun <- function(sum_fun, method) {
	# Every function has its log-likelihood summed by default
	# a method needs to have the no_sum property set to FALSE
	# to just use the default sum_fun
	mn     <- optimizer_env[["opt_methods"]][["aliases"]][[method]]
	mprops <- optimizer_env[["opt_methods"]][["props"]][[mn]]
  if ("no_sum" %in% names(mprops)) {
		if (mprops$no_sum) {
			return(sum_fun)
		}
	}
	return(c(sum_fun, "sum"))
}

jacobian_wrap <- function(x, like_fun, covar_inst, transforms, covar_props, sum_fun, dot_args) {

	sum_fun <- sum_fun[which(sum_fun != "sum")]

  jacobian_out <- tryCatch(numDeriv::jacobian(
                  func        = lfun_wrap,
                  x           = x,
                  method      = "Richardson",
                  like_fun    = like_fun,
                  sum_fun     = sum_fun,
                  covar_inst  = covar_inst,
                  covar_props = covar_props,
                  transforms  = transforms,
                  dot_args    = dot_args), error = function(e) {e})

  return(jacobian_out)
}

grad_wrap <- function(x, like_fun, covar_inst, transforms, covar_props, sum_fun, dot_args) {
  if (sum_fun[length(sum_fun)] != "sum") {
    sum_fun <- c(sum_fun, "sum")
  }
  grad_out <- numDeriv::grad(
                  func        = lfun_wrap,
                  x           = x,
                  method      = "Richardson",
                  like_fun    = like_fun,
                  sum_fun     = sum_fun,
                  covar_inst  = covar_inst,
                  covar_props = covar_props,
                  transforms  = transforms,
                  dot_args    = dot_args)

  return(grad_out)
}

hess_wrap_pracma <- function(x, like_fun, covar_inst, transforms, covar_props, sum_fun, dot_args) {
  if (sum_fun[length(sum_fun)] != "sum") {
    sum_fun <- c(sum_fun, "sum")
  }
  hess_out <- pracma::hessian(
                  f           = lfun_wrap,
                  x0          = x,
                  like_fun    = like_fun,
                  sum_fun     = sum_fun,
                  covar_inst  = covar_inst,
                  covar_props = covar_props,
                  transforms  = transforms,
                  dot_args    = dot_args)

  return(hess_out)
}

hess_wrap <- function(x, like_fun, covar_inst, transforms, covar_props, sum_fun, dot_args) {
  if (sum_fun[length(sum_fun)] != "sum") {
    sum_fun <- c(sum_fun, "sum")
  }
  hess_out <- numDeriv::hessian(
                  func        = lfun_wrap,
                  x           = x,
                  method      = "Richardson",
                  method.args = list(r = 6, v = 2),
                  like_fun    = like_fun,
                  sum_fun     = sum_fun,
                  covar_inst  = covar_inst,
                  covar_props = covar_props,
                  transforms  = transforms,
                  dot_args    = dot_args)

  return(hess_out)
}

lfun_wrap <- function(par, like_fun, covar_inst, covar_props, transforms, sum_fun, dot_args) {
  covar_props$init <- par
  pmat <- rcguts::par_covar_adjust(covar_props = covar_props,
                                   transforms  = transforms,
                                   covar_inst  = covar_inst)
  dot_args$pmat <- pmat
  ## Get the likelihoods
  ll <- tryCatch(do.call(like_fun, dot_args), error = function(e) {e})

  for (s in sum_fun) {
    if (s == "sum") {
      ll <- sum(ll)
    } else if (s == "log") {
      ll <- log(ll)
    }
  }
 ll
}
