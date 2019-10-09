## These functions are to setup some reginst profiles that are common in my
## work

reginst_setup_fn <- function(inst, fname, layout, ...) {
  cnames <- colnames(inst)

  if (layout == "standard") {
    option_reg <- "opt[0-9]+_.*"
    uopts <- "opt([0-9]+)_.*"
    if (fname == "outcomes") {
      val <- "_out"
    } else if (fname == "probabilities") {
      val <- "_prob"
    } else if (fname == "times") {
      val <- "_time"
    }
    pat_fun <- function(opt, val) {
      paste0("^opt", opt, val)
    }
  } else if (layout == "AB") {
    option_reg <- "p*[AB][0-9]+"
    uopts <- "p*([AB])[0-9]+"
    if (fname == "outcomes") {
      val <- ""
    } else if (fname == "probabilities") {
      val <- "p"
    } else if (fname == "times") {
      val <- "t"
    }
    pat_fun <- function(opt, val) {
      paste0(val, opt)
    }
  }

  onames <- cnames[grep(pattern = option_reg, x = cnames)]
  opts <- unique(gsub(pattern = uopts, replacement = "\\1", x = onames))
  out <- lapply(opts, function(opt) {
    reg <- grep(pattern = pat_fun(opt, val), x = cnames)
    inst[, reg]
  })
  names(out) <- opts
  out
}

AB_reginst_setup_fn <- function(inst, fname, layout, ...) {
  cnames <- colnames(inst)

  option_reg <- "p*[AB][0-9]+"
  uopts <- "p*([AB])[0-9]+"
  if (fname == "outcomes") {
    val <- "^"
  } else if (fname == "probabilities") {
    val <- "^p"
  } else if (fname == "times") {
    val <- "^t"
  }

  onames <- cnames[grep(pattern = option_reg, x = cnames)]
  opts <- unique(gsub(pattern = uopts, replacement = "\\1", x = onames))

  out <- lapply(opts, function(opt) {
    reg <- grep(pattern = paste0(val, opt, "[0-9]+$"), x = cnames, perl = TRUE)
    inst[, reg]
  })
  names(out) <- opts
  out
}

reginst_setup_covar_fn <- function(inst, fname, layout, ...) {
  dots <- list(...)
  # Check for covars and ftypes
  if (! "covars" %in% names(dots)) return()
  if (! "ftypes" %in% names(dots)) dots$ftypes <- list()
  covars  <- rcest::covar_sanitize(covars = dots$covars, ftypes = dots$ftypes)
  gnames <- function(i) {
    if (is.list(i)) lapply(i, gnames)
    else names(i)
  }
  ucnames <- unique(unlist(gnames(covars)))
  if (! all(ucnames %in% colnames(inst))) {
    bad_names <- ! ucnames %in% colnames(inst)
    bad_names <- ucnames[bad_names]
    bad_names <- paste(bad_names, collapse = ", ")
    msg <- paste0("Covars '", bad_names, "' are not in the instument")
    stop(msg)
  }
  covars  <- as.matrix(inst[, ucnames])
  colnames(covars) <- ucnames
  covars
}
