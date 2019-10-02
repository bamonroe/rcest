#' @title Set a transform function for parameters
#' @param name the name of the function that transforms a parameter
#' @param g the function that transforms a parameter
#' @param gi the inverse of the function that transforms a parameter
#' @param gp the option first derivative of the function that transforms a parameter
#' @export set_transform
set_transform <- function(name, g, gi, gp = NULL) {
  glist <-  list(name = name, g = g, gi = gi, gp = gp)
  assign(x = name, value = glist, envir = trans_env)
}

#' @title Get a transform function for parameters
#' @param name the name of the function that transforms a parameter
#' @export get_transform
get_transform <- function(name) {
  if (length(name) == 0) {
    stop("The name passed to 'get_transform' is of length 0. Something is wrong here.")
  }
  if (name %in% ls(envir = trans_env)) {
    get(x = name, envir = trans_env)
  } else {
    stop(paste0("Transform '", name,
                "' not in trans_env. Did you forget to set it with set_transform()?"))
  }
}

#' @title Get a transform function for parameters
#' @param transforms the ftype list of transform names
#' @export get_transform_set
get_transform_set <- function(transforms) {
  out <- lapply(transforms, function(ft) {
    lapply(ft, function(tn) {
      get_transform(tn)
    })
  })
  names(out) <- names(transforms)
  out
}

#' @title Get a list of available transforms
#' @export avail_transform
avail_transform <- function() {
  ls(envir = trans_env)
}
