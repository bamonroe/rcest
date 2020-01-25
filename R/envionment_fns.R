#' @title Get a list of internal environments
#'
#' @export get_rcenv
get_rcenv <- function() {
  list("optimizer"     = get("optimizer_env", envir = top_env),
       "parser"        = get("parser_env", envir = top_env),
       "trans"         = get("trans_env", envir = top_env),
       "regex_profile" = get("regex_profile_env", envir = top_env))
}

#' @title Set the set of internal environments
#'
#' @export set_rcenv
set_rcenv <- function(rcenv = list()) {

  env_types <- c("optimizer", "parser", "trans", "regex_profile")

  if (! is.list(rcenv)) stop("'rcenv' must be a list.")
  if (! all(names(rcenv) %in% env_types)) {
      vals <- paste("'", names(rcenv)[! names(rcenv) %in% env_types], "'",
                    sep = "", collapse = ", ")
    stop(paste0("Elements: ", vals, " do not belong in the rcenv"))
  }
  for (et in names(rcenv)) {
    if (! is.environment(rcenv[[et]])) stop(paste0("'", et, "' is not an environment."))
  }

  for (et in env_types) {
    if (! et %in% names(rcenv)) {
      assign(paste0(et, "_env"), new.env(), envir = top_env)
    } else {
      assign(paste0(et, "_env"), rcenv[[et]], envir = top_env)
    }
  }
}
