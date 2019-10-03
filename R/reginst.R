#' @title Register the instrument
#'
#' @param inst the dataframe containing the choice data
#' @param layout list of regex/varnames of important instrument properties
#' @param covars optional covar ftype list to make a covars entry
#' @export nreginst
nreginst <- function(inst, layout, ...) {
  # Either passing through a layout list or a profile name
  profile <- get_reginst_profile(layout)

  cnames <- colnames(inst)

  out <- lapply(names(profile), function(pn) {
    profile[[pn]](inst = inst, fname = pn, layout = layout, ...)
  })
  names(out) <- names(profile)

  return(out)
}

reg_checker <- function(rinst) {

  check_names <- c("outcomes", "probabilities", "cluster", "choice")
  cn_in_rn <- check_names %in% names(rinst)
  if (! all(cn_in_rn)) {
    stop(paste0("Elements '",
                paste(check_names[!cn_in_rn], sep = ", "),
                "' are not in the passed 'rinst' and need to be"))
  }

  out_inst <- rank_inst(out_inst)

  return(out_inst)
}

#' @title Rank the instrument
#'
#' @param inst from reginst
#' @export rank_inst
rank_inst <- function(inst) {

  outcomes      <- inst[["outcomes"]]
  probabilities <- inst[["probabilities"]]
  times         <- inst[["times"]]

  non_zero_mat <- matrix(NA,
                         nrow = nrow(outcomes[[1]]),
                         ncol = (ncol(outcomes[[1]]) * length(outcomes)))

  # Go through every option
  for (opt in seq_along(outcomes)) {
    # For every row, order outcomes from greatest to least,
    # Put probabilities and times in the same order
    out_num  <- ncol(outcomes[[opt]])
    opt_rank <- apply(outcomes[[opt]], 1, order, decreasing = TRUE)
    nrank    <- opt_rank + sort(rep(seq(from = 0, to = ((ncol(opt_rank) - 1) * nrow(opt_rank)),
                                        by = nrow(opt_rank)), nrow(opt_rank)))

    outcomes[[opt]]      <- matrix(t(outcomes[[opt]])[nrank], ncol = out_num, byrow = T)
    probabilities[[opt]] <- matrix(t(probabilities[[opt]])[nrank], ncol = out_num, byrow = T)
    times[[opt]]         <- matrix(t(times[[opt]])[nrank], ncol = out_num, byrow = T)

    start <- (opt - 1) * out_num + 1
    end   <- opt * out_num

    non_zero_mat[, start:end] <- ifelse(probabilities[[opt]] != 0, outcomes[[opt]], NA)
  }

  max_val <- apply(non_zero_mat, 1, max, na.rm = TRUE)
  min_val <- apply(non_zero_mat, 1, min, na.rm = TRUE)

  inst[["outcomes"]]      <- outcomes
  inst[["probabilities"]] <- probabilities
  inst[["times"]]         <- times
  inst[["Max_Min"]]       <- cbind(max_val, min_val)

  return(inst)
}


#' @title Convert registered inst to standard layout inst
#'
#' @param inst an inst to convert to standard
#' @param layout layout profile
#' @export layout_convert
layout_convert <- function(inst, layout) {

  # breakdown the instrument given in
  in_inst <- reginst(inst, layout)
  in_inst <- sanitize_stdinst(in_inst)

  # Name all the options according to this thing
  nopts <- length(in_inst$outcomes)

  for (opt in 1:nopts) {
      colnum  <- ncol(in_inst$outcomes[[opt]])
      colnames(in_inst$outcomes[[opt]])      <- paste0("opt", opt, "_out", 1:colnum)
      colnames(in_inst$probabilities[[opt]]) <- paste0("opt", opt, "_prob", 1:colnum)
      colnames(in_inst$times[[opt]])         <- paste0("opt", opt, "_time", 1:colnum)
  }

  outcomes      <- do.call(cbind, in_inst$outcomes)
  probabilities <- do.call(cbind, in_inst$probabilities)
  times         <- do.call(cbind, in_inst$times)

  dat <- cbind(ID      = in_inst$ID,
               task    = in_inst$task,
               Max_out = in_inst$Max_Min[, 1],
               Min_out = in_inst$Max_Min[, 2],
               choice  = in_inst$choice,
               probabilities,
               outcomes,
               times,
               in_inst$Other_Vars)

  return(dat)

}

## Make environment containing regex profiles

#' @title Set up Regex Profile
#'
#' @param name the name of this profile
#' @param ... named functions that are performed on the instrument
#' @export set_reginst_profile
set_reginst_profile <- function(name, ...) {
  dotargs <- list(...)
  if (name %in% ls(envir = regex_profile_env)) {
    rprof <- get_reginst_profile(name)
    for (oname in names(dotargs)) {
      rprof[[oname]] <- dotargs[[oname]]
    }
  } else {
    rprof <- dotargs
  }
  regex_profile_env[[name]] <- rprof
}


#' @title Delete a Regex Profile
#'
#' @param name the name of this profile
#' @export del_reginst_profile
del_reginst_profile <- function(name) {
  if (name %in% ls(envir = regex_profile_env)) {
    regex_profile_env[[name]] <- NULL
    TRUE
  } else {
    FALSE
  }
}

#' @title Delete a Regex Profile Element
#'
#' @param name the name of this profile
#' @param ... named functions to delete from this profile
#' @export del_reginst_element
del_reginst_element <- function(name, ...) {
  dotargs <- list(...)
  rprof <- get_reginst_profile(name)
  for (n in names(dotargs)) {
    if (n %in% name(rprof)) {
      regex_profile_env[[name]] <- NULL
    }
  }
}

#' @title Get Regex Profile
#'
#' @param name the name of the profile
#' @export get_reginst_profile
get_reginst_profile <- function(name) {
  if (! name %in% ls(envir = regex_profile_env)) {
    stop(paste0("Profile name '", name, "' is not a set profile name"))
  }
  return(regex_profile_env[[name]])
}

