## Functions to parse the results
optim_parsed <- function(n, transforms, covar_props) {

transform_output_full(n$estimates, transforms, covar_props$cov_pindex)

print("@@ Dbug: 0")
  print(transforms)
print("@@ Dbug: 1")


  q()

  # What degree of confidence are we looking for
  conf <- .95
  # Get the confidence
  out <- data.frame(
        nlWaldTest::nlConfint(
          texts = n$nl_texts,
          coeff = n$estimates,
          Vcov  = n$covmat,
          level = conf)
    )
  # Two Tailed t score
  t <- abs(qt((1-conf) / 2, Inf))*2
  # Standard errors from confidence interval values
  se <- (out[, 3] - out[, 2]) / t
  # Reassemble out to have standard errors before CI
  out <- cbind(out[, 1], se, out[, 2], out[, 3])
  # Rename the columns
  colnames(out) <- c("Est", "SE", paste0("L", conf*100), paste0("U", conf*100))
  return(out)
}

parsed_names <- function(pname, covar_props) {
  # If there's a -1 in index[1], there were no covars
  if (covar_props$index[1] == -1) return(pname)
  # Pre-allocation is best practice
  out <- vector(mode = "character", length = length(covar_props$raw_init))
  # First parameters are always base parameters
  bnum <- covar_props$base_num
  out[1:bnum] <- pname
  # How long is the longest base par name
  maxchar <- max(nchar(pname))
  # Loop throught the covars - if we've made it this far, there is at least 1
  for (i in 1:length(covar_props$index)) {
    # base_par index
    bp_ind  <- covar_props$index[i]
    # number of characters in the base par name
    ncpname <- nchar(pname[bp_ind])
    # How much padding do we need
    padnum  <- maxchar - ncpname
    # Add the padding
    padname <- paste(c(pname[bp_ind], rep(" ", padnum)), collapse = "")
    # Paste the covariate to its proper base par name
    out[i + bnum] <- paste0(padname, " : ", covar_props$cov_names[i])
  }
  return(out)
}
