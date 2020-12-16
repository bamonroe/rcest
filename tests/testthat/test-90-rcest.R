library(testthat)
library(rcest)

# ensure the default environment is set
set_rcdefault()

# Some simulated data. The equation that generated this is
# y ~ dem1 + dem2 + dem3
inst <- data.frame(dem1 = c(0L, 0L, 0L, 0L, 0L, 0L, 0L, 1L, 1L, 1L, 0L, 0L,
                            0L, 1L, 0L, 0L, 1L, 0L, 0L, 0L, 0L, 0L, 0L, 1L,
                            0L, 0L, 0L, 0L, 0L, 0L, 0L, 1L, 0L, 1L, 0L, 1L,
                            1L, 1L, 1L, 0L, 0L, 1L, 0L, 0L, 0L, 1L, 1L, 0L,
                            0L, 1L),
                   dem2 = c(-0.65, -0.92, 0.36, -0.76, -0.95, 1.71, -0.79,
                            -0.45, -1.71, -1.72, -0.76, -0.45, 0.81, 0.34,
                            0.32, -1.52, 1.96, -0.15, -0.36, 0.01, -1.14,
                            0.84, 1.5, -1.11, 1.1, -0.61, 0.23, -0.45,
                            -0.83, -1.01, -0.12, -0.73, 1.5, -0.26, 1.15,
                            0.33, -0.28, -0.1, -0.1, 1.19, 1.67, -0.09,
                            1.38, -1.08, -1.22, 0.5, -0.49, -0.01, -0.97,
                            -0.16),
                   dem3 = c(0L, 1L, 0L, 1L, 1L, 1L, 1L, 0L, 1L, 1L, 0L, 1L,
                            0L, 1L, 0L, 1L, 1L, 1L, 1L, 0L, 1L, 0L, 0L, 1L,
                            0L, 0L, 1L, 1L, 1L, 1L, 0L, 0L, 1L, 0L, 0L, 1L,
                            0L, 0L, 0L, 1L, 1L, 1L, 0L, 1L, 1L, 0L, 0L, 1L,
                            1L, 0L),
                   y = c(1, 0, 1, 0, 0, 0, 1, 1, 1, 1, 0, 1, 1, 1, 1, 1, 1,
                         0, 1, 0, 1, 1, 0, 1, 1, 1, 0, 1, 1, 1, 0, 1, 1, 1,
                         1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 0, 1, 0, 1, 0, 0))

# Set the parser for a logistic regression
set_parser(ftype = "logit",
           fname = "logit",
           transforms = c("none"),
           def_pars = 0,
           par_names = "y0",
           description = "Logit regression",
           set_default = F)

# Define the likelihood function
logit_like <- function(pmat, inst, ftypes, ft_index) {
  yhat <- 1 / (1 + exp(-pmat[, ft_index$logit]))
  log(ifelse(inst$y == 1, yhat, 1 - yhat))
}

test_that("rcest returns the same results as glm for a logit", {
  # Estimate the likelihood
  ftypes <- list(logit = "logit")
  init   <- list(logit = c(0.5))
  covars <- list(logit = c("dem1" = .5, "dem2" = -.25, "dem3" = .3))
  # Optimizer Options
  optopt <- list(report = F, iterations = 10000)
  method <- "BFGS"
  # Do the estimation

  res    <- rcest(inst = inst, lfun = logit_like,
                  init = init, ftypes = ftypes,
                  covars = covars, method = method,
                  optopt = optopt)
  # Recover the covariance matrix, with clustering
  covmat <- calc_covmat(res, lfun = logit_like, inst = inst)
  # Make the results presentable
  parsed <- make_parsed(res, covmat)

  mod <- glm(y ~ dem1 + dem2 + dem3, data = inst, family = binomial(link = "logit"))

  est_glm <- mod$coefficients
  est_res <- res$estimates

  expect_true(all(round(est_res, 4) - round(est_glm, 4) == 0))

  cov_glm <- summary(mod)$cov.scaled
  cov_res <- covmat

  expect_true(all(round(cov_res, 4) - round(cov_glm, 4) == 0))

  se_glm <- sqrt(diag(summary(mod)$cov.scaled))
  se_res <- parsed$SE

  expect_true(all(round(se_res, 4) - round(se_glm, 4) == 0))
})
