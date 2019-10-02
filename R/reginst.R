#' get the unique list of options from an inst
get_option <- function(re, text) {
  opts <- lapply(text, function(i) {
    gsub(pattern = re, replacement = "\\1", x = i)
  })
  unique(unlist(opts))
}


#' @title Register the instrument
#'
#' @param inst the dataframe containing the choice data
#' @param layout list of regex/varnames of important instrument properties
#' @param covars optional covar ftype list to make a covars entry
#' @export reginst
reginst <- function(inst, layout, covars = NULL, ftypes = list()) {
  # Either passing through a layout list or a profile name
  profile <- get_regex_profile(layout)

  if (is.null(profile)) {
    stop("You need to choose a registered profile")
  }

  # The names of the passed through data.frame
  ninst <- names(inst)

  # Get the names of everything in the instrument
  inst_names <- grep(profile[["inst_regex"]], ninst)
  inst_names <- ninst[inst_names]

  option_names <- get_option(profile[["opt_regex"]], inst_names)

  # Store the important stuff in list elements
  fields <- c("outcomes", "probabilities", "times")
  out_inst <- lapply(fields, function(fn) {
    field <- lapply(option_names, function(on) {
      if      (fn == "outcomes")      re <- profile[["out_regex"]]
      else if (fn == "probabilities") re <- profile[["prob_regex"]]
      else if (fn == "times")         re <- profile[["time_regex"]]
      opt_names <- inst_names[grep(pattern = on, x = inst_names)]
      fnames <- opt_names[grep(pattern = re, x = opt_names)]
      as.matrix(inst[, fnames])
    })
    names(field) <- option_names
    field
  })
  names(out_inst) <- fields

  # The names of all the variables from inst now captured in a reginst
  inst_names <- lapply(out_inst, function(f) {
    unique(unlist(lapply(f, colnames)))
  })
  inst_names <- unique(unlist(inst_names))

  # Fill in some fields if they're empty in the instrment.
  for (oname in names(out_inst[["outcomes"]])) {
    oout  <- out_inst[["outcomes"]][[oname]]
    # If the outcomes are NA replace them with 1
    out_inst[["outcomes"]][[oname]] <- ifelse(is.na(oout), 1, oout)
    # Fill in missing probabilities
    while (ncol(oout) > ncol(out_inst[["probabilities"]][[oname]])) {
      out_inst[["probabilities"]][[oname]] <- cbind(out_inst[["probabilities"]][[oname]], 0)
    }
    # If the probabilities are NA replace them with 0
    out_inst[["probabilities"]][[oname]] <- ifelse(is.na(out_inst[["probabilities"]][[oname]]),
                                                   0, out_inst[["probabilities"]][[oname]])

    while (ncol(oout) > ncol(out_inst[["times"]][[oname]])) {
      out_inst[["times"]][[oname]] <- cbind(out_inst[["times"]][[oname]], 0)
    }
    # If the times are NA replace them with 0
    out_inst[["times"]][[oname]] <- ifelse(is.na(out_inst[["times"]][[oname]]),
                                           0, out_inst[["times"]][[oname]])
  }

  ## Get the other bits
  out_inst$ID <- inst[, profile[["id_var"]]]

  if (! profile[["choice_var"]] %in% colnames(inst)) {
    inst[[profile[["choice_var"]]]] <- NA
  }
  out_inst$choice <- unlist(inst[, profile[["choice_var"]]], use.names = FALSE)

  if (! profile[["task_var"]] %in% colnames(inst)) {
    inst[[profile[["task_var"]]]] <- NA
  }
  out_inst$task <- unlist(inst[, profile[["task_var"]]], use.names = FALSE)

  all_names <- c(profile[["id_var"]],
                 profile[["choice_var"]],
                 profile[["task_var"]],
                 inst_names,
                 "Max",
                 "Min")
  out_inst$Other_Vars <- inst[, (! names(inst) %in% all_names)]

  out_inst <- new_rank(out_inst)

  if (! is.null(covars)) {
    covars <- covar_sanitize(covars = covars, ftypes = ftypes)
    ucnames <- unique(unlist(gnames(covars)))
    out_inst$covars <- as.matrix(out_inst$Other_Vars[, ucnames])
    colnames(out_inst$covars) <- ucnames
  }

  return(out_inst)
}


#' @title Un-Register the instrument
#' @export unreginst
unreginst <- function(inst) {
  nopts <- length(inst[["outcomes"]])
  out_num  <- ncol(inst[["outcomes"]][[1]])

  inst[["outcomes"]] <- lapply(seq_along(inst[["outcomes"]]), function(oi) {
    out <- inst[["outcomes"]][[oi]]
    colnames(out) <- paste0("opt", oi, "_out", seq_len(out_num))
    out
  })
  inst[["probabilities"]] <- lapply(seq_along(inst[["probabilities"]]), function(oi) {
    out <- inst[["probabilities"]][[oi]]
    colnames(out) <- paste0("opt", oi, "_prob", seq_len(out_num))
    out
  })
  inst[["times"]] <- lapply(seq_along(inst[["times"]]), function(oi) {
    out <- inst[["times"]][[oi]]
    colnames(out) <- paste0("opt", oi, "_time", seq_len(out_num))
    out
  })

  outs <- do.call(cbind, inst[["outcomes"]])
  prob <- do.call(cbind, inst[["probabilities"]])
  time <- do.call(cbind, inst[["times"]])

  out        <- as.data.frame(cbind(outs, prob, time))
  out$ID     <- inst$ID
  if ("choice" %in% names(inst)) {
    out$choice <- inst$choice
  } else {
    out$choice <- NA
  }
  out$task   <- inst$task
  out$Max <- inst[["Max_Min"]][, 1]
  out$Min <- inst[["Max_Min"]][, 2]
  out <- cbind(out, inst$Other_Vars)
  rownames(out) <- NULL
  out
}


#' @title Rank the instrument
#'
#' @param inst from reginst
#' @export new_rank
new_rank <- function(inst) {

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

  Max <- apply(non_zero_mat, 1, max, na.rm = TRUE)
  Min <- apply(non_zero_mat, 1, min, na.rm = TRUE)

  inst[["outcomes"]]      <- outcomes
  inst[["probabilities"]] <- probabilities
  inst[["times"]]         <- times
  inst[["Max_Min"]]       <- cbind(Max, Min)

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
#' @param inst_regex regex that caputres all outcomes, probabilities, and times
#' @param out_regex regex that caputres just outcomes
#' @param prob_regex regext that captures just the probabilities
#' @param time_regex regext that captures just the times
#' @param opt_regex regex that differentiates options
#' @param choice_var the choice variable
#' @param task_var the variable that differentiates tasks
#' @param id_var the variable that differentiates subject ids
#' @export set_regex_profile
set_regex_profile <- function(name, inst_regex, out_regex, prob_regex, time_regex, opt_regex,
                              choice_var, task_var, id_var) {
  outlist <- list(
    inst_regex = inst_regex,
    out_regex  = out_regex,
    prob_regex = prob_regex,
    time_regex = time_regex,
    opt_regex  = opt_regex,
    choice_var = choice_var,
    task_var   = task_var,
    id_var     = id_var
  )
  regex_profile_env[[name]] <- outlist
}

# Some layouts are used so often that we can predefine the regex here
# and just call it by a named reference


#' @title Get Regex Profile
#'
#' @param name the name of the profile
#' @export get_regex_profile
get_regex_profile <- function(name = "AB") {
  return(regex_profile_env[[name]])
}

std_profile_opt <- function(inames) {
  opt_regex <- "opt[0-9]+_"
  inames <- inames[grep(opt_regex, inames)]
  inames <- strsplit(inames, "_")
  inames <- lapply(inames, function(x) {x[1]})
  inames <- do.call(c, inames)
  inames <- unique(inames)
  inames <- paste0(inames, "_")
}

#' @title Clean a Registered Instrument
#' @description  Drop from a reginst any option which has all 0 probabilities
#' @param inst the dataframe containing the choice data
#' @export reginst_clean
reginst_clean <- function(inst) {

  fields <- c("outcomes", "probabilities", "times")

  probfield <- lapply(inst[["probabilities"]], function(x) {
    all(x ==  0)
  })
  probfield <- which(do.call(what = c, probfield))

  for (field in fields) {
    inst[[field]][probfield] <- NULL
  }
  inst
}


gnames <- function(i) {
  if (is.list(i)) {
    lapply(i, gnames)
  } else {
    names(i)
  }
}

