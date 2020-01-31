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
           description = "This is a second test function with 1 parameter - exp")


##### Check All Sanitizers other the ftype_sanitize #####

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

