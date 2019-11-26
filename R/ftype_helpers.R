#' Available Functions
#'
#' Return the functions available to use
#'
#' @param fcheck which type of function to check for availability: ufun, pfun, sfun
#' @export avail_functions
avail_functions <- function(fcheck, unmapped = FALSE) {
  if (exists(fcheck, envir = parser_env)) {
    full_names <- names(parser_env[[fcheck]][["fmaps"]])
    if (unmapped) {
      fnames <- lapply(full_names, function(fn) {
        parser_env[[fcheck]][["fmaps"]][[fn]]
      })
      full_names <- unique(do.call(c, fnames))
    }
    full_names
  }
}

#' Main parameter index for different fun types
#'
#' @param ftypes list of ufun, pfun, sfun, tfun, dfun
#' @export ftype_index
ftype_index <- function(ftypes) {
  ftypes     <- ftype_parser(ftypes)
  fpars      <- ftype_initial(ftypes)
  fpars_len  <- lapply(fpars, length)

  index <- fpars_len

  for (i in seq_len(length(fpars_len))) {
    if (i == 1) {
      if (fpars_len[[1]] > 0) {
        index[[1]] <- 1:fpars_len[[1]]
      } else {
        index[[1]] <- 0
      }
    } else {
      j <- index[[i - 1]]
      index[[i]] <- max(j)
      if (fpars_len[[i]] > 0) {
        index[[i]] <- max(j) + 1:fpars_len[[i]]
      } else {
        index[[i]] <- max(j)
      }
    }
  }

  for (i in seq_len(length(fpars_len))) {
    if (fpars_len[[i]] == 0) {
      index[[i]] <- 0
    }
  }

  return(index)
}

#' Filetype Parser
#'
#' Normalize the names of the the different funciton types into 3-character, lower-case initilisms.
#'
#' @param ftypes list of ufun, pfun, sfun
#' @export ftype_parser
ftype_parser <- function(ftypes) {
  ftypes <- ftype_sanitize(ftypes)
  doparse(ftypes)
}

#' Get Transforms
#'
#' Normalize the names of the the different funciton types into 3-character, lower-case initilisms.
#'
#' @param ftypes list of ufun, pfun, sfun
#' @export ftype_transforms
ftype_transforms <- function(ftypes) {
  ftypes <- ftype_sanitize(ftypes)
  doparse(ftypes, tform = TRUE)
}

#' Get Initial Values
#'
#' Normalize the names of the the different funciton types into 3-character, lower-case initilisms.
#'
#' @param ftypes list of ufun, pfun, sfun
#' @export ftype_initial
ftype_initial <- function(ftypes) {
  ftypes <- ftype_sanitize(ftypes)
  doparse(ftypes, default_parameter = TRUE)
}

#' Get Names of Parameters
#'
#' Normalize the names of the the different funciton types into 3-character, lower-case initilisms.
#'
#' @param ftypes list of ufun, pfun, sfun
#' @export ftype_parnames
ftype_parnames <- function(ftypes) {
  ftypes <- ftype_sanitize(ftypes)
  doparse(ftypes, parnames = TRUE)
}


doparse <- function(ftypes, tform = FALSE, default_parameter = FALSE, parnames = FALSE) {
  type_names <- names(ftypes)
  out <- lapply(type_names, function(ftn) {
      ft         <- ftypes[[ftn]]
      parser_out <- fetch_parser(ftn, ft)
      if (tform) {
        return(parser_out$transforms)
      } else if (default_parameter) {
        return(parser_out$def_pars)
      } else if (parnames) {
        return(parser_out$par_names)
      } else {
        return(parser_out$fname)
      }
  })
  names(out) <- type_names
  out
}

#' @title Set ftype parser
#'
#' @description Return the functions available to use
#'
#' @param ftype the name of the new ftype
#' @param fname a character vector of names to define this function
#' @param transforms a vector of transforms for each parameter in the function
#' @param def_pars a vector of default parameters for the function
#' @param par_names a vector or names for the parameters in the function
#' @param description an optional description applied to all fnames
#' @param clone an optional name of another ftype that this one clones. Changes
#' to to parent are reflected here.
#' @param inherits  an optional name of another ftype that this one copies.
#' Changes to the parent are not reflected here.
#' @export set_parser
set_parser <- function(ftype, fname,
                       transforms  = NA,
                       def_pars    = NA,
                       par_names   = NA,
                       description = NA,
                       clone       = NA,
                       inherits    = NA,
                       set_default = FALSE) {
  # foptions is actually the meat of the thing. A named list of fnames fmaps
  # tells you which foption to actually look for because there are several
  # names allowed fdefault tells you what is the default fname for thie ftype
  # ftclone tells you if this ftype is actually a clone of another ftype, in
  # which case, just use the other ftype listed as the ftype and proceed.

  if (! ftype %in% ls(envir = parser_env)) {
    parser_env[[ftype]] <- list(fmaps    = list(),
                                foptions = list(),
                                fdefault = NA,
                                ftclone  = NA)
  }
  if (! is.na(clone)) {
    parser_env[[ftype]][["ftclone"]] <- clone
  } else if (! is.na(inherits)) {
    parser_env[[ftype]] <- parser_env[[inherits]]
  } else {
    # Fill out foptions as if it's good to go
    foptions <- list(fname       = fname[1],
                    transforms   = transforms,
                    def_pars     = def_pars,
                    par_names    = par_names,
                    description  = par_names)

    # Check if a default function is set
    if (is.na(parser_env[[ftype]][["fdefault"]])) {
      # if not, set everything
      def_name <- fname[1]
      parser_env[[ftype]][["fmaps"]][[fname[1]]]    <- def_name
      parser_env[[ftype]][["foptions"]][[fname[1]]] <- foptions
      parser_env[[ftype]][["fdefault"]]             <- def_name
      parser_env[[ftype]][["ftclone"]]              <- NA
    } else {
      def_name <- fname[1]
      parser_env[[ftype]][["fmaps"]][[fname[1]]]    <- def_name
      parser_env[[ftype]][["foptions"]][[fname[1]]] <- foptions
      parser_env[[ftype]][["ftclone"]]              <- NA
      if (set_default) {
        parser_env[[ftype]][["fdefault"]]           <- def_name
      }
    }

    # The remaining fnames map to the first one
    for (fn in fname[-1]) {
      parser_env[[ftype]][["fmaps"]][[fn]] <- def_name
    }
  }
}

#' @title Fetch ftype parser
#'
#' @description Return the functions available to use
#'
#' @param ftype the name of the new ftype
#' @param fname the function name of ftype to be fetched
#' @export fetch_parser
fetch_parser <- function(ftype, fname) {
  if (exists(ftype, envir = parser_env)) {
    # Check if this ftype is a clone
    if (! is.na(parser_env[[ftype]][["ftclone"]])) {
      # If it was, just use the clone ftype
      ftype <- parser_env[[ftype]][["ftclone"]]
    }
    if (fname %in% names(parser_env[[ftype]][["fmaps"]])) {
      fmap <- parser_env[[ftype]][["fmaps"]][[fname]]
      out  <- parser_env[[ftype]][["foptions"]][[fmap]]
      return(out)
    } else {
      stop(paste0("fname '", fname, "' is not listed as an available fname for ", ftype,
                 ". Did you forget to set it first?"))
    }
  } else {
    stop(paste0("ftype '", ftype, "' is not listed in the parser_env.",
               " Did you forget to set it first?"))
  }
}
