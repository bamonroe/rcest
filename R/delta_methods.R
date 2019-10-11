#' @title Get Standard Errors of Statistic Using Delta Method
#'
#' @param g function to transform parameters
#' @param mu vector of parameters used to derive statistic
#' @param sigma covariance matrix of parameters used to derive statistic
#' @param gp optional gradient function of g, otherwise numDeriv is used
#' @param ... aditional arguments to g function
#' @export delta_se
delta_se <- function(g, mu, sigma, gp = NULL, ...) {
  if (is.null(gp)) {
    gp <- numDeriv::grad(func = g, x = mu, ...)
  } else {
    gp <- gp(mu)
  }
  val <- 0
  sigma <- as.matrix(sigma)
  for (j in seq_len(nrow(sigma))) {
    for (k in seq_len(ncol(sigma))) {
      val <- val + (gp[j] * gp[k] * sigma[j, k])
    }
  }
  val
}

#' @title Get Two-Tailed p-Value of Statistic Using Delta Method
#'
#' @param g function to transform parameters
#' @param mu vector of parameters used to derive statistic
#' @param sigma covariance matrix of parameters used to derive statistic
#' @param h0 Null hypothesis value
#' @param ... aditional arguments to g function
#' @export delta_pval
delta_pval <- function(g, mu, sigma, gp = NULL, h0 = 0, ...) {
  gx <- g(mu, ...)
  se <- sqrt(delta_se(g, mu, sigma, ...))
  z <- abs((gx - h0) / (se))
  pnorm(z, lower.tail = FALSE) * 2
}

#' @title Get Two-Tailed Confidence Interval of Statistic Using Delta Method
#'
#' @param g function to transform parameters
#' @param mu vector of parameters used to derive statistic
#' @param sigma covariance matrix of parameters used to derive statistic
#' @param ... aditional arguments to g function
#' @export delta_conf
delta_conf <- function(g, mu, sigma, gp = NULL, ...) {
  gx <- g(mu, ...)
  se <- sqrt(delta_se(g, mu, sigma, ...))

  ul <- abs(qnorm((1 - .95) / 2))

  lv <- gx - se * ul
  uv <- gx + se * ul

  out <- c(lv, uv)
  names(out) <- c("L95", "U95")
  out
}

#' @title Generate Parsed Matrix of Statistic Using Delta Method
#'
#' @description Generates a data.frame row for a single statistic containing the estimate,
#'              the standard error, lower and upper bounds of the confidence interval,
#'              a null hypothesis and a pval of the null. Uses the delta method to transform
#'              parameters.
#' @param g function to transform parameters
#' @param mu vector of parameters used to derive statistic
#' @param sigma covariance matrix of parameters used to derive statistic
#' @param ... aditional arguments to g function
#' @export delta_parsed
delta_parsed <- function(g, mu, sigma, h0 = 0, gp = NULL, ...) {
  gx   <- g(mu, ...)
  se   <- sqrt(delta_se(g, mu, sigma, gp, ...))
  conf <- delta_conf(g, mu, sigma, gp, ...)
  pval <- delta_pval(g, mu, sigma, gp, h0, ...)
  val  <- data.frame(gx, se, conf[1], conf[2], h0, pval)

  names(val) <- c("Est", "SE", "L95", "U95", "h0", "pval")
  val
}
