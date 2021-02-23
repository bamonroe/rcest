cvb_identity <- function(inst, ...) {
  dargs  <- list(...)

  arenum    <- sapply(dargs, is.numeric)
  fnames    <- names(dargs)
  num_named <- all(fnames[arenum] != "")
  if (!num_named)
    stop("Some arguments to the 'identity' cvb are numeric, but not named")

  arechar     <- sapply(dargs, is.character)
  are_numchar <- all(arechar | arenum)
  if (!are_numchar)
    stop("Some arguments to the 'identity' cvb are not numeric or character")

  ivec <- cvar_vec_to_numeric(unlist(dargs))
  ivec <- ivec[match(unique(names(ivec)), names(ivec))]

  vnames      <- names(ivec)
  check_names <- vnames[!vnames %in% colnames(inst)]
  if (length(check_names) > 0) {
    check_names <- paste0("'", check_names, "'")
    check_names <- paste(check_names, collapse = ", ")
    msg <- paste0("Covariate names ",
                  check_names,
                  " were passed to the identity cvb, but these don't exist in the inst")
    stop(msg)
  }

  cnames <- names(ivec)
  out    <- list(vars = inst[, cnames, drop = F], init = ivec)
  out
}

cvb_dummy <- function(inst, ...) {
  dargs  <- list(...)
  vars <- lapply(seq_along(dargs), function(i) {
    nvec <- c()
    da   <- dargs[[i]]
    dvar <- sort(unique(inst[, da]))

    vars <- matrix(0, nrow = nrow(inst), ncol = length(dvar) - 1)
    vars <- as.data.frame(vars)

    for (j in 2:length(dvar)) {
      dv <- dvar[j]
      nname <- paste0(da, "@", dv)
      nvec <- c(nvec, nname)
      vars[, j - 1] <- ifelse(inst[, da] == dv, 1, 0)
    }
    colnames(vars) <- nvec
    vars
  })

  vars <- do.call(cbind, vars)
  ivec <- colnames(vars)
  ivec <- cvar_vec_to_numeric(ivec)

  out <- list(vars = vars, init = ivec)
  out
}
