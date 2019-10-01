transform_input_full <- function(full_pars, transforms, covar_par_index) {
  # Collapse the transforms into a single vector
  transforms <- do.call(c, transforms)
  # How many base pars do we have
  ntran <- length(transforms)
  # How man total pars do we have
  npar <- length(full_pars)
  # the parameters we're ultimately going to return
  out_pars <- rep(NA, length(full_pars))
  # First transform the base_pars
  for (i in 1:ntran) {
    # What is the transform set for the base_par
    bt <- rcguts::get_transform(transforms[i])
    # Work out the inverse transform of the initial value for the base_par
    out_pars[i] <- bt$gi(full_pars[i])
  }
  # Next transform the covariates
  if (npar > ntran) {
    for (i in 1:(npar - ntran)) {
      # What's the position of this covar in the full_pars
      j  <- ntran + i
      # What's the position of the associated base_par
      ci <- covar_par_index[i]
      # What is the base par
      base_par <- full_pars[ci]
      # What is the transform set for the base_par
      bt <- rcguts::get_transform(transforms[ci])
      # What is the initial value of the covariate
      covar_par   <- full_pars[j]
      # Work out the inverse transform of the initial value for the covariate
      out_pars[j] <- bt$gi(base_par + covar_par) - bt$gi(base_par)
    }
  }
  out_pars
}

transform_output_full <- function(est, vcov, h0, transforms, covar_par_index) {
  # Collapse the transforms into a single vector
  transforms <- do.call(c, transforms)
  # How many base pars do we have
  ntran <- length(transforms)
  # How man total pars do we have
  npar <- length(est)
  # First transform the base_pars
  base_pars <- lapply(1:ntran, function(i) {
    bt <- rcguts::get_transform(transforms[i])
    delta_parsed(bt$g, est[i], vcov[i, i], h0 = h0[i], bt$gp)
  })
  out <- do.call(rbind, base_pars)

  # Next transform the covariates
  if (npar > ntran) {
    covar_pars <- lapply(1:(npar - ntran), function(i) {
      # What's the position of this covar in the full_pars
      j  <- ntran + i
      # What's the position of the associated base_par
      bi <- covar_par_index[i]
      # Joint index
      bij <- c(bi, j)

      # estimates
      mu    <- est[bij]
      sigma <- vcov[bij, bij]

      # What is the transform set for the base_par
      bt <- rcguts::get_transform(transforms[bi])

      g <- function(x) {
        bt$g(x[1] + x[2]) - bt$g(x[1])
      }

      delta_parsed(g, mu, sigma, h0 = h0[j])
    })
    covar_pars <- do.call(rbind, covar_pars)
    out <- rbind(out, covar_pars)
  }
  out
}
