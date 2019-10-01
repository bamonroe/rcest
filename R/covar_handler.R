cov_ft2pars <- function(ftn, cset) {
    ftype <- cset[[ftn]]
    out <- lapply(ftype, "[[", "val")
    out <- do.call(c, out)
    out[which(!is.na(out))]
  }

covar_handler <- function(pars = list(), covars = list(), transforms) {
  # The main elements must have names
  if (any(nchar(names(pars)) == 0))   stop("Every element in pars must be named")
  if (any(nchar(names(covars)) == 0)) stop("Every element in covars must be named")

  # Get the initial values of every parameter
  # Getting the base pars is easy
  base_pars <- do.call(c, pars)
  # The ftypes of the pars
  par_ftypes <- names(pars)
  # The ftypes of the covarspars
  cov_ftypes <- names(covars)
  cov_sets   <- lapply(names(covars), covar_checker, covars, pars)
  names(cov_sets) <- names(covars)

  # Covars is not so bad
  cov_pars <- lapply(cov_ftypes, cov_ft2pars, cset  = cov_sets)
  cov_pars <- do.call(c, cov_pars)
  full_pars <- c(base_pars, cov_pars)

  # Get the index of the base pars
  base_pindex <- lapply(pars, function(par) {
    if (length(par) > 0)
    seq(from = 1, to = length(par))
  })
  for (i in 1:length(base_pindex)) {
    if (i > 1) {
      base_pindex[[i]] <- base_pindex[[i]] + last_alive
    }
    if (length(base_pindex[[i]]) >  0) {
      last_alive <- max(base_pindex[[i]])
    }
  }

  # Now Get the index for every parameter
  cov_pindex <- lapply(cov_ftypes, function(ftn) {
    ftype <- cov_sets[[ftn]]
    bpind <- base_pindex[[ftn]]
    out <- lapply(ftype, "[[", "val")
    for (j in 1:length(out)) {
      out[[j]] <- rep(bpind[j], length(out[[j]]))
    }
    out <- do.call(c, out)
    out[which(!is.na(out))]
  })
  cov_pindex <- do.call(c, cov_pindex)

  # Now Get the names of the covars
  cov_names <- lapply(cov_ftypes, function(ftn) {
    ftype <- cov_sets[[ftn]]
    out <- lapply(ftype, "[[", "cname")
    out <- do.call(c, out)
    out[which(!is.na(out))]
  })
  cov_names  <- do.call(c, cov_names)
  ucov_names <- unique(cov_names)

  # Where are the covariate names in the vector of unique
  # names of covariates
  cov_index <- match(cov_names, ucov_names)
  base_num <- length(full_pars) - length(cov_pindex)

  # Check for NULL values
  if (is.null(cov_pindex))    cov_pindex <- -1
  if (is.null(cov_names))     cov_names  <- ""
  if (length(cov_index) == 0) cov_index  <- -1


  list(raw_init   = full_pars,
       index      = cov_pindex,
       base_num   = base_num,
       cov_names  = cov_names,
       ucov_names = ucov_names,
       cov_index  = cov_index)
}

covar_checker <- function(ftname, covars, pars) {
  # ftname is the name of the function type,
  # pars has the base paramters, covars is the set of covariates applied to them

  # cov_par is the set of covariates for this ftype
  cov_ft  <- covars[[ftname]]
  # base_par is the set of parameters for this ftype
  base_ft <- pars[[ftname]]

  # There are 3 types of covars
  # a list, a character vector, a numeric vector
  # A list, per base parameter covariates
  # A character vector, just repeat the covariates for each base parameter
  # A numeric vector, just repeat the covariates for each base parameter

  if (is.list(cov_ft)) {
    out <- lapply(1:length(cov_ft), function(i) {
      cft <- cov_ft[[i]]
      if (all(is.character(cft))) {
        cov_ft_type_1(cft)
      } else if (all(is.numeric(cft))) {
        cov_ft_type_2(cft)
      }
    })
  } else if (all(is.character(cov_ft))) {
    out <- lapply(base_ft, function(bft) {
      cov_ft_type_1(cov_ft)
    })
  } else if (all(is.numeric(cov_ft))) {
    out <- lapply(base_ft, function(bft) {
      out <- cov_ft_type_2(cov_ft)
    })
  } else {
    # This is an empty covar
    out <- lapply(base_ft, function(i) {
      list(cname = NA, val = NA)
    })
  }
  out
}

cov_ft_type_1 <- function(cov) {
  cname <- cov
  val   <- rep(0, length(cov))
  return(list(cname = cname, val = val))
}

cov_ft_type_2 <- function(cov) {
  cname <- names(cov)
  val   <- cov
  return(list(cname = cname, val = val))
}

char_2_covar <- function(cvar, ci) {
  ci <- length(ci)
  if (ci > 1) {
    val <- lapply(1:ci, function(i) {
      val <- rep(0, length(cvar))
      names(val) <- cvar
      val
    })
  } else {
    val <- rep(0, length(cvar))
    names(val) <- cvar
  }
  val
}

num_2_covar <- function(cvar, ci) {
  ci <- length(ci)
  if (ci > 1) {
    val <- lapply(1:ci, function(i) {
      val <- rep(0, length(cvar))
      names(val) <- cvar
      val
      cvar
    })
  } else {
    val <- cvar
  }
  val
}

#' @title Covariate Sanitizer
#' 
#' @description
#' Make a simple covar initial list into a full covar initial list
#' @param covars the simple covar list
#' @param ft_index the ftindex of the full estimated model
#' @param ftypes the ftypes of the full estimated model
#' @return A covar list with every element initialized
#' @export covar_sanitize
covar_sanitize <- function(covars, ft_index = NA, ftypes = NA) {
  if (!is.na(ftypes[1])) {
    ft_index <- rcguts::ftype_index(ftypes)
    cvar_index <- ft_index
  } else if (!is.na(ft_index[1])) {
    cvar_index <- ft_index
  } else {
    stop("You need to supply either 'ft_index' or 'ftypes'")
  }

  for (cn in names(covars)) {
    cvar <- covars[[cn]]

    if (is.list(cvar)) {
      if (length(cvar) < length(cvar_index[[cn]])) {
        stop("In covars, you've set a list with fewer elements than parameters")
      }

      cvar_index[[cn]] <- lapply(1:length(cvar), function(cv) {
        cval <- cvar[[cv]]
        if (all(is.character(cval))) {
          out <- char_2_covar(cval, cvar_index[[cn]][[cv]])
        } else if (all(is.numeric(cval))) {
          out <- num_2_covar(cval, cvar_index[[cn]][[cv]])
        } else {
          out <- c()
        }
        out
      })
    } else if (all(is.character(cvar))) {
      cvar_index[[cn]] <- char_2_covar(cvar, cvar_index[[cn]])
    } else if (all(is.numeric(cvar))) {
      cvar_index[[cn]] <- num_2_covar(cvar, cvar_index[[cn]])
    }
  }
  cvar_index[names(covars)]
}

#' @title Covar Index
#' 
#' @description
#' ft_index-like list indexing the covars
#' @param covars the simple covar list
#' @param ft_index the ftindex of the full estimated model
#' @param ftypes the ftypes of the full estimated model
#' @return A covar list with every element initialized
#' @export covar_index
covar_index <- function(covars, ft_index = NA, ftypes = NA) {
  if (length(covars) == 0) return(list())

  if (!is.na(ftypes[1])) {
    ft_index <- rcguts::ftype_index(ftypes)
    cvar_index <- ft_index
  } else if (!is.na(ft_index[1])) {
    cvar_index <- ft_index
  } else {
    stop("You need to supply either 'ft_index' or 'ftypes'")
  }

  covars      <- covar_sanitize(covars, ft_index)
  start_cvars <- max(unlist(ft_index))
  index <- covars

  cvi <- 1:length(unlist(covars)) + start_cvars

  count <- 1
  # Loop through each covar ftype
  for (cn in names(covars)) {
    cvar <- covars[[cn]]
    # If this ftype has multiple parameters (is a list), loop through each parameter
    if (is.list(cvar)) {
      for (i in 1:length(cvar)) {
        # Get this parameter, so we can know how many covars were attached to it.
        cvar_i <- cvar[[i]]
        lcvi <- length(cvar_i)
        if (lcvi > 0) {
          # Get the cv index for the number of covars for this parameter
          index[[cn]][[i]] <- cvi[count:(count + lcvi - 1)]
          count <- count + lcvi
        }
      }
    } else {
        lcvi <- length(cvar)
        if (lcvi > 0) {
          # Get the cv index for the number of covars for this parameter
          index[[cn]] <- cvi[count:(count + lcvi - 1)]
          count <- count + lcvi
        }
    }
  }

  index[names(covars)]
}

#' @title Covar Names
#' 
#' @description
#' A list giving the names of the covariates for a full covar list
#' @param covars the simple covar list
#' @param ft_index the ftindex of the full estimated model
#' @param ftypes the ftypes of the full estimated model
#' @return A covar list with every element initialized
#' @export covar_names
covar_names <- function(covars, ft_index = NA, ftypes = NA) {
  if (length(covars) == 0) return(list())

  if (!is.na(ftypes[1])) {
    ft_index <- rcguts::ftype_index(ftypes)
    cvar_index <- ft_index
  } else if (!is.na(ft_index[1])) {
    cvar_index <- ft_index
  } else {
    stop("You need to supply either 'ft_index' or 'ftypes'")
  }
  covars <- covar_sanitize(covars, ft_index)
  cnames <- covars
  for (cn in names(covars)) {
    cvar <- covars[[cn]]
    if (is.list(cvar)) {
      for (i in 1:length(cvar)) {
        cnames[[cn]][[i]] <- names(cvar[[i]])
      }
    } else {
      cnames[[cn]] <- names(cvar)
    }
  }
  cnames[names(covars)]
}
