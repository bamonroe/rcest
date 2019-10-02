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
#' @description Make a simple covar initial list into a full covar initial list
#'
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

      cvar_index[[cn]] <- lapply(seq_along(cvar), function(cv) {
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
#' @description ft_index-like list indexing the covars
#'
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

  cvi <- seq_along(unlist(covars)) + start_cvars

  count <- 1
  # Loop through each covar ftype
  for (cn in names(covars)) {
    cvar <- covars[[cn]]
    # If this ftype has multiple parameters (is a list), loop through each parameter
    if (is.list(cvar)) {
      for (i in seq_along(cvar)) {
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
#' @description A list giving the names of the covariates for a full covar list
#'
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
      for (i in seq_along(cvar)) {
        cnames[[cn]][[i]] <- names(cvar[[i]])
      }
    } else {
      cnames[[cn]] <- names(cvar)
    }
  }
  cnames[names(covars)]
}
