library(testthat)
library(rcest)

###### Parser setting is checked in previous test #####
## Clear the initial environments
set_rcenv()

set_parser(ftype = "test_fun1",
           fname = c("fun12", "FUN12"),
           transforms = c("exp", "none"),
           def_pars = c(1, 0),
           par_names = c("p1", "p2"),
           description = "This is a test function with 2 parameters")

set_parser(ftype = "test_fun2",
           fname = c("fun21", "FUN21"),
           transforms = c("exp", "none"),
           def_pars = c(1, 2),
           par_names = c("p1", "par2"),
           description = "This is a second test function with 2 parameters")

set_parser(ftype = "test_fun3",
           fname = c("fun31", "FUN31"),
           transforms = c("none"),
           def_pars = c(1),
           par_names = c("p1"),
           description = "This is a third test function with 1 parameter - exp")

set_parser(ftype = "test_fun4",
           fname = c("fun41", "FUN41"),
           transforms = rep("none", 3),
           def_pars = seq_len(3),
           par_names = paste0("p", seq_len(3)),
           description = "This is a third test function with 1 parameter - exp")

##### Check All Sanitizers other the ftype_sanitize #####

# covars are ftype like lists. The names of the toplevel elements are the names
# of ftypes. The elements themselves are either lists where each element
# corresponds to a parameter of the ftype (named and order-agnostic or unnamed
# and order-dependent), or a vector of covariates to be applied to every
# parameter in the ftype.

# Some internals
test_that("vectors of cvars are turned into named numeric vectors", {

  # Check character vectors are initialized at 0
  cvar     <- c("dem1", "dem2")
  expected <- c("dem1" = 0, "dem2" = 0)
  have     <- rcest:::cvar_vec_to_numeric(cvar)
  expect_equal(expected, have)

  # Check numeric vectors are just passed through
  cvar     <- c("dem1" = -1, "dem2" = .3)
  expected <- c("dem1" = -1, "dem2" = .3)
  have     <- rcest:::cvar_vec_to_numeric(cvar)
  expect_equal(expected, have)

  # Check mixed vectors have non-initialized elements set to 0
  # And initialized elements correctly set
  cvar     <- c("dem1" = 1, "dem2",     "dem3" = 2)
  expected <- c("dem1" = 1, "dem2" = 0, "dem3" = 2)
  have     <- rcest:::cvar_vec_to_numeric(cvar)
  expect_equal(expected, have)

  # Check empty and null vectors return null vectors
  # And initialized elements correctly set
  cvar     <- c()
  expected <- c()
  have     <- rcest:::cvar_vec_to_numeric(cvar)
  expect_equal(expected, have)

  cvar     <- vector(mode = "numeric", length = 0)
  expected <- c()
  have     <- rcest:::cvar_vec_to_numeric(cvar)
  expect_equal(expected, have)
})

test_that("vector cvars are turned into lists", {

  ftypes   <- list("test_fun1" = "fun12",
                   "test_fun3" = "fun31")

  covars   <- list("test_fun1" = c("dem1",     "dem2"),
                   "test_fun3" = c("dem1" = 2, "dem2" = 1))

  # First test that a character vec cvar is turned into a list
  fname    <- "test_fun1"
  expected <- list("p1" = c("dem1" = 0, "dem2" = 0),
                   "p2" = c("dem1" = 0, "dem2" = 0))
  have     <- rcest:::cvar_vec_to_list(covars[[fname]], fname, ftypes)
  expect_equal(expected, have)

  # Next test that a numeric vec cvar is turned into a list
  fname    <- "test_fun3"
  expected <- list("p1"   = c("dem1" = 2, "dem2" = 1))
  have     <- rcest:::cvar_vec_to_list(covars[[fname]], fname, ftypes)
  expect_equal(expected, have)

})

ftypes   <- list("test_fun1" = "fun12",
                  "test_fun2" = "fun21",
                  "test_fun3" = "fun31",
                  "test_fun4" = "fun41")

test_that("a fully named list is filled out and expanded", {
  covars   <- list("test_fun1" = list("p1" = c("dem1", "dem2"),
                                      "p2" = c("dem3", "dem4")))

  ftype    <- "test_fun1"
  expected <- list("p1" = c("dem1" = 0, "dem2" = 0),
                   "p2" = c("dem3" = 0, "dem4" = 0))
  have <- rcest:::cvar_list_to_list(covars[[ftype]], ftype, ftypes)
  expect_equal(expected, have)
})

test_that("a partially named list is filled out and expanded", {
  covars   <- list("test_fun4" = list("p1" = c("dem1", "dem2"),
                                             c("dem3", "dem4"),
                                             c("dem5", "dem6")
                                             ))

  ftype    <- "test_fun4"
  expected <- list("p1" = c("dem1" = 0, "dem2" = 0),
                   "p2" = c("dem3" = 0, "dem4" = 0),
                   "p3" = c("dem5" = 0, "dem6" = 0))
  have <- rcest:::cvar_list_to_list(covars[[ftype]], ftype, ftypes)

  expect_equal(expected, have)
})

test_that("list with fewer parameters than expected is filled out", {
  covars   <- list("test_fun4" = list(c("dem1")))

  ftype    <- "test_fun4"
  expected <- list("p1" = c("dem1" = 0),
                   "p2" = c(),
                   "p3" = c())
  have <- rcest:::cvar_list_to_list(covars[[ftype]], ftype, ftypes)

  expect_equal(expected, have)
})

test_that("an initialized list is filled out and expanded", {
  covars   <- list("test_fun4" = list(c("dem1" = 1.1, "dem2" = 2.2),
                                      c(),
                                      c("dem5" = 5.5, "dem6" = 6.6)
                                      ))

  ftype    <- "test_fun4"
  expected <- list("p1" = c("dem1" = 1.1, "dem2" = 2.2),
                   "p2" = c(),
                   "p3" = c("dem5" = 5.5, "dem6" = 6.6))
  have <- rcest:::cvar_list_to_list(covars[[ftype]], ftype, ftypes)

  expect_equal(expected, have)
})

test_that("an out-of-order initialized list is filled out and expanded", {
  covars   <- list("test_fun4" = list(c(),
                                      c("dem5" = 5.5, "dem6" = 6.6),
                                      "p1" = c("dem1" = 1.1, "dem2" = 2.2)
                                      ))

  ftype    <- "test_fun4"
  expected <- list("p1" = c("dem1" = 1.1, "dem2" = 2.2),
                   "p2" = c(),
                   "p3" = c("dem5" = 5.5, "dem6" = 6.6))
  have <- rcest:::cvar_list_to_list(covars[[ftype]], ftype, ftypes)

  expect_equal(expected, have)

})

# covar_sanitize
test_that("correctly specified covar_sanitize returns sanitized covariates for estimation.", {

    covars <- list("test_fun1" = c("dem1", "dem2"))
    cvar <- covar_sanitize(covars = covars)
    # Only "test_fun1" is in the covars
    expect_setequal(names(cvar), c("test_fun1"))
    # There are two parameters for that set
    expect_length(cvar[["test_fun1"]], 2)
    # That the two demographics are returned as 0
    expect_equal(cvar[["test_fun1"]][[1]], c(dem1 = 0, dem2 = 0))
    expect_equal(cvar[["test_fun1"]][[2]], c(dem1 = 0, dem2 = 0))

    covars <- list("test_fun1" = c(dem1 = 1, dem2 = 0))
    cvar <- covar_sanitize(covars = covars)
    # That the two demographics are returned as 0
    expect_equal(cvar[["test_fun1"]][[1]], c(dem1 = 1, dem2 = 0))
    expect_equal(cvar[["test_fun1"]][[2]], c(dem1 = 1, dem2 = 0))

    covars <- list("test_fun1" = c(dem1 = 1, dem2 = 0),
                   "test_fun2" = c("dem1", "dem2", "dem3"))
    cvar <- covar_sanitize(covars = covars)
    # Only "test_fun1" is in the covars
    expect_setequal(names(cvar), c("test_fun1", "test_fun2"))
    # That there are 3 covariates given for each parameter
    expect_length(cvar[["test_fun2"]][[1]], 3)
    expect_length(cvar[["test_fun2"]][[2]], 3)

    covars <- list("test_fun1" = c(dem1 = 1, dem2 = 0),
                   "test_fun2" = list(c(), c("dem1", "dem2", "dem3")))
    cvar <- covar_sanitize(covars = covars)
    # Only "test_fun1" is in the covars
    expect_setequal(names(cvar), c("test_fun1", "test_fun2"))
    # That there are 0 covars for the first parameter of the second function
    expect_length(cvar[["test_fun2"]][[1]], 0)
    # That there are 3 covariates given for the second parameter
    expect_length(cvar[["test_fun2"]][[2]], 3)

})
