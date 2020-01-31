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
#' @param ftypes the ftypes of the full estimated model
#' @return A covar list with every element initialized
#' @export covar_sanitize
covar_sanitize <- function(covars = list(), ftypes = list()) {
  # Sanatize the ftypes
  ftypes <- ftype_sanitize(ftypes = ftypes)
  # The index of the base pars
  ft_index <- ftype_index(ftypes = ftypes)

  if (!is.list(covars)) stop("'covars' needs to be a ftype list")

  for (fn in names(ft_index)) {
    if ((ft_index[[fn]][1] == 0) & (fn %in% names(covars))) {
      stop(paste0("ftype '", fn, "' is in the covars, but the '",
                  ftypes[[fn]], "' function doesn't have any parameters."))
    }
  }

  # Check that covar ftypes are in ftype list
  if (! all(names(covars) %in% names(ftypes))) {
    not_in <- paste("'", names(covars)[! names(covars) %in% names(ftypes)], "'",
                    sep = "", collapse = ", ")
    msg <- paste0("ftypes ", not_in, " are in covars but not in ftypes.")
    stop(msg)
  }

  cvar_index <- ft_index

  for (fn in names(covars)) {
    cvar <- covars[[fn]]
    if (is.list(cvar)) {
      if (length(cvar) < length(cvar_index[[fn]])) {
        stop("In covars, you've set a list with fewer elements than parameters")
      }

      cvar_index[[fn]] <- lapply(seq_along(cvar), function(cv) {
        cval <- cvar[[cv]]
        if (all(is.character(cval))) {
          out <- char_2_covar(cval, cvar_index[[fn]][[cv]])
        } else if (all(is.numeric(cval))) {
          out <- num_2_covar(cval, cvar_index[[fn]][[cv]])
        } else {
          out <- c()
        }
        out
      })
    } else if (all(is.character(cvar)) | all(is.numeric(cvar))) {
      if (all(is.character(cvar))) {
        cval <- char_2_covar(cvar, cvar_index[[fn]])
      } else {
        cval <- num_2_covar(cvar, cvar_index[[fn]])
      }
      cvar_index[[fn]] <- cval
    } else if (is.null(cvar)) {
      cvar_index[[fn]] <- NULL
      covars[[fn]] <- NULL
    } else {
      stop("'covars' are misspecified.")
    }
  }
  cvar_index[names(covars)]
}

#' @title Covar Index
#'
#' @description ft_index-like list indexing the covars
#'
#' @param covars the simple covar list
#' @param ftypes the ftypes of the full estimated model
#' @return A covar list with every element initialized
#' @export covar_index
covar_index <- function(covars = list(), ftypes = list()) {
  if (length(covars) == 0) return(list())

  # Sanatize the ftypes
  ftypes <- ftype_sanitize(ftypes = ftypes)
  # The index of the base pars
  ft_index <- ftype_index(ftypes = ftypes)
  # Sanatize the covars
  covars <- covar_sanitize(covars, ftypes)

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
#' @param ftypes the ftypes of the full estimated model
#' @return A covar list with every element initialized
#' @export covar_names
covar_names <- function(covars = list(), ftypes = list()) {
  if (length(covars) == 0) return(list())

  # Sanatize the ftypes
  ftypes <- ftype_sanitize(ftypes = ftypes)
  # The index of the base pars
  ft_index <- ftype_index(ftypes = ftypes)
  # Sanatize the covars
  covars <- covar_sanitize(covars, ftypes)
  # Make a copy of the covars to be filled with just names
  cnames <- covars

  for (cn in names(covars)) {
    cvar <- covars[[cn]]
    # If this is a multi-parameter covar, it needs special handling
    if (is.list(cvar)) {
      for (i in seq_along(cvar)) {
        if (is.null(cvar[[i]])) {
          in_val <- vector(mode = "character", length = 0)
        } else {
          in_val <- names(cvar[[i]])
        }
        cnames[[cn]][[i]] <- in_val
      }
    } else {
      cnames[[cn]] <- names(cvar)
    }
  }
  cnames[names(covars)]
}
