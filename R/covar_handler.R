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

covar_vec_check_names <- function(cvec, amsg = "") {
  # The 'c()' function will coerce a vector with mixed element types into
  # a vector with a single type. This can lead to problems if users specify
  # initial values for some covars and not others within a parameter

  # Check the length of the names of each element
  nvec <- names(cvec)
  if (is.null(nvec[1])) {
    nam_vec <- 0
  } else if (!is.na(nvec[1])) {
    nam_vec <- nchar(nvec)
  } else {
    nam_vec <- 0
  }
  if (any(nam_vec == 0) & (! all(nam_vec == 0))) {
    with_name <- which(nam_vec > 0)
    wout_name <- which(nam_vec == 0)

    with_val  <- cvec[with_name]
    with_name <- nvec[with_name]
    wout_name <- cvec[wout_name]

    with_val_s  <- paste("'", with_val,  "'",  sep = "", collapse = ", ")
    with_name_s <- paste("'", with_name, "'",  sep = "", collapse = ", ")
    wout_name_s <- paste("'", wout_name, "'",  sep = "", collapse = ", ")

    do_does <- "do"
    value_a_value1 <- "have values"
    value_a_value2 <- "values"
    name_names <- "Names"


    if (length(with_name) == 1) {
      value_a_value1 <- "has a value"
      name_names <- "Name"
    }

    if (length(wout_name) == 1) {
      do_does <- "does"
      value_a_value2 <- "a value"
    }

    if (nchar(amsg) > 0) {
      name_names <- paste0("In ", amsg, ", ", tolower(name_names))
    }

    msg <- paste0(name_names, " ", with_name_s, " ", value_a_value1, " ", with_val_s,
                  " but ", wout_name_s, " ", do_does, " not have ", value_a_value2, ". ",
                  "Either assign values to all names or to none."
    )
    stop(msg)
  }
}

check_named_numeric <- function(cvec, amsg = "") {
  if (all(is.numeric(cvec))) {
    if (length(names(cvec)) == 0) {
      if (nchar(amsg) > 0) {
        amsg <- paste0("In ", amsg, ", ")
      }
      msg <- paste0(amsg, "numeric vector in covars needs to be named")
      stop(msg)
    }
  }
}

check_cvec_class <- function(cvec, amsg = "", fail = TRUE) {
  ccvec <- class(cvec)
  if ((! "NULL" %in% ccvec) & (!all(ccvec %in% c("character", "numeric")))) {
    msg <- "covar vectors need to be numeric or character, nothing else"
    if (nchar(amsg) > 0) {
      msg <- paste0("In ", amsg, ", ", msg)
    }
    if (fail) {
      stop(msg)
    } else {
      return(FALSE)
    }
  }
  return(TRUE)
}

check_ftypes_covars <- function(ftypes, ft_index, covars) {
  # Make sure covars are lists
  if (!is.list(covars)) stop("'covars' needs to be a ftype list")

  # Check that covars aren't specified for non-parameters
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
}

# Ensure cvar vecs have the correct form
cvar_vec_to_numeric <- function(cvar) {
  all_char <- is.character(cvar) & length(names(cvar)) == 0
  mix_char <- is.character(cvar) & length(names(cvar)) != 0
  is_empty <- length(cvar) == 0
  # No need to do conversion on fully named numeric vectors
  outvec <- cvar

  if (is_empty) {
    # Empty outvecs are made NULL types
    outvec <- NULL
  } else if (all_char) {
    outvec <- rep(0, length(outvec))
    names(outvec) <- cvar
  } else if (mix_char) {
    # Figure out which elements were unnamed
    ncvar <- names(cvar)
    nname <- which(ncvar == "")
    ncvar[nname] <- cvar[nname]
    # Replace elements that don't initialize with 0s
    outvec <- cvar
    outvec[nname] <- "0"
    # And covert to numeric
    outvec <- as.numeric(outvec)
    names(outvec) <- ncvar
  }

  outvec
}

# Ensure cvar vecs are expanded to full lists for a given param type
cvar_vec_to_list <- function(cvar, ft, ftypes) {
  pnames <- ftype_names(ft, ftypes)
  out    <- cvar_vec_to_numeric(cvar)
  out    <- lapply(pnames, function(x) out)
  names(out) <- pnames
  out
}

# Ensure cvar lists are expanded to full lists for a given param type
cvar_list_to_list <- function(clist, ft, ftypes) {
  # The names of the parameters for this ftype
  pnames     <- ftype_names(ft, ftypes)
  out        <- vector(mode = "list", length = length(pnames))
  names(out) <- pnames

  # Which named parameters have been declared
  in_names <- names(clist)
  in_names <- in_names[in_names != ""]
  ipnames  <- in_names %in% pnames

  # Check we're not accepting bad names
  if (!all(ipnames)) {
    bad_names <- paste(in_names[!ipnames], collapse = ", ")
    stop("Named pars '" %+% bad_names %+%
         "', are not parameters for function '" %+% ftypes[[ft]])
  }
  # Check that too many parameters haven't been specified
  if (length(clist) > length(pnames)) {
    lcl <- length(clist)
    lpn <- length(pnames)
    stop(lcl %+% " parameters were specified for '" %+%
         ftypes[[ft]] %+% "', this function only accepts " %+% lpn)
  }

  # If we have named parameters assign them
  if (length(in_names) > 0) {
    enames      <- in_names[ipnames]
    out[enames] <- clist[enames]
  }

  # Figure out the remaining initial values to distribute
  if (is.null(in_names)) {
    r_pars <- clist
  } else {
    r_pars <- clist[which(names(clist) == "")]
  }

  i <- 0
  # Go through any remaining list elements and assign them in order of pnames
  for (p in seq_along(pnames)) {
    if (is.null(out[[p]])) {
      i <- i + 1
      if (i <= length(r_pars)) {
        if (!is.null(r_pars[[i]])) {
          out[[p]] <- r_pars[[i]]
        }
      }
    }
  }

  # Sanitize the list of covars
  out <- lapply(out, cvar_vec_to_numeric)
  out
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

  # Check that covar ftypes are in ftype list
  check_ftypes_covars(ftypes, ft_index, covars)

  cvar_index <- ft_index

  for (fn in names(covars)) {
    cvar <- covars[[fn]]
    if ("list" %in% class(cvar)) {
      if (length(cvar) < length(cvar_index[[fn]])) {
        stop("In covars, you've set a list with fewer elements than parameters")
      }
      cvar_index[[fn]] <- lapply(seq_along(cvar), function(cv) {
        cval <- cvar[[cv]]
        # Check this covar vec
        check_cvec_class(cval, fn, fail = TRUE)
        covar_vec_check_names(cval, fn)
        if (all(is.character(cval))) {
          out <- char_2_covar(cval, cvar_index[[fn]][[cv]])
        } else if (all(is.numeric(cval))) {
          check_named_numeric(cval, fn)
          out <- num_2_covar(cval, cvar_index[[fn]][[cv]])
        } else {
          out <- c()
        }
        out
      })
    } else if (all(is.character(cvar)) | all(is.numeric(cvar))) {
      # Check this covar vec
      covar_vec_check_names(cvar, fn)
      if (all(is.character(cvar))) {
        cval <- char_2_covar(cvar, cvar_index[[fn]])
      } else {
        check_named_numeric(cvar, fn)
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
