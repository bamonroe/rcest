#' @title Set covar builder function
#'
#' @param names the names applied to this builder
#' @param fn the function called when this builder is invoked
#' @export set_cvb
set_cvb <- function(names, fn) {
  # Check the arguments
  if (! is.character(names)) {
    stop("'names' must be a character vector")
  }
  if (! is.function(fn)) {
    stop("'fn' must be a function")
  }
  # Check that the function has all the necessary parameters defined
  req_args <- c("inst", "init")
  fn_check(fn, req_args, "fn")

  # The default name for this cvb
  def_name <- names[1]
  # Create the environment elements if they're not there
  for (v in c("maps", "fn")) {
    if (! v %in% ls(envir = top_env$covar_env)) {
      top_env$covar_env[[v]] <- list()
    }
  }
  # All names map to the def_name
  for (n in names) {
    top_env$covar_env[["maps"]][[n]] <- def_name
  }
  # The function is mapped to the def_name only
  top_env$covar_env[["fn"]][[def_name]] <- fn
}

get_cvb <- function(name) {
  # Check the arguments
  if (! is.character(name)) {
    stop("cvbuilder 'name' must be a character vector")
  }
  name <- top_env$covar_env$maps[[name]]
  fn   <- top_env$covar_env$fn[[name]]
  fn
}

avail_cvb <- function() {
  names(unlist(top_env$covar_env$maps))
}

#' @title Covar Builder class
#'
#' @description
#' This class is recognized as a special element of a covars list which
#' indicates the inst needs to be adjusted depeding on the contents
#'
#' @import methods
#' @exportClass  cvb
setClass("cvb", slots = c("name" = "character", "dargs" = "list"))

#' @title Covar Builder List
#'
#' @description
#' This is a list of cvb elements which is recognized by covar_sanitize as a
#' cvar vector, and is applied to parameters accordingly.
#'
#' @import methods
#' @exportClass  cbvec
setClass("cbvec", slots = c("values" = "list"))

#' @title Union type for combine methods
#'
#' @import methods
#' @exportClass  cbunion
setClassUnion("cbunion", c("cvb", "numeric", "character"))

#' @title Combine, 'c', method when a "cvb" object is in dots
#' @import methods
#' @export
setMethod(f = "c",
          signature = "cbunion",
          definition = function(x, ...) {
            da <- list(x, ...)
            nda <- names(da)
            da <- lapply(seq_along(da), function(i) {
                    v <- da[[i]]
                    nv <- nda[i]
                    if (is.numeric(v)) {
                      if (nv == "") {
                        stop(paste0("Argument '", i, "' is numeric but needs to be named"))
                      }
                      o <- list("identity", v)
                      names(o) <- c("name", nv)
                      do.call(cvb, o)
                    } else if (is.character(v)) {
                      o <- list("identity", 0)
                      names(o) <- c("name", v)
                      do.call(cvb, o)
                    } else if (is(v, "cvb")) {
                      v
                    } else {
                      stop(paste0("Cannot combine argument '", i, "' with remaining vector."))
                    }
                  })
            new("cbvec", values = da)
})

#' @title Covar builder placeholder
#'
#' @description This function can be called in a covars list to generate
#' placeholders for covars which will be filled in by a covar builder
#'
#' @param name the name of the builder function
#' @param ... named variables passed to the function
#' @export cvb
cvb <- function(name, ...) {
  if (! name %in% avail_cvb()) {
    stop(paste0("cvb '", name, "' not in covar environment. Did you forget to set it?"))
  }
  new("cvb", name = name, dargs = list(...))
}
