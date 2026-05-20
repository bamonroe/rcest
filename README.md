# rcest

An R package for structural model estimation, particularly maximum likelihood. Provides a framework for defining "function types" (ftypes) — modular, composable function specifications — along with tools for optimization, covariate parameterization, clustered standard errors, and delta method inference.

## Installation

```r
devtools::install_github("bamonroe/rcest")
```

Zero dependencies out of the box.

## Features

- **Function types (ftypes)**: Define structural model components (utility functions, probability weighting functions, etc.) as composable building blocks
- **Covariate parameterization**: Easily make any parameter a linear function of observable covariates
- **Parameter transforms**: Built-in support for unconstrained, positive (`exp`), and unit-interval (`logit`) parameter constraints, with an API for custom transforms
- **Pluggable optimizers**: Base-R optimizers work out of the box; add any optimizer via `set_optimizer()`
- **Clustered standard errors**: Correct the covariance matrix for clustering in the data
- **Delta method**: Arbitrary nonlinear Wald tests on estimated parameters

## Example

```r
library(rcest)

# Define function types for your structural model
ftypes <- list(ufun = "crra", pfun = "eut")

# Estimate
result <- estimate(data, ftypes, ...)

# Delta method for nonlinear hypothesis tests
delta_method(result, transformation_fn)
```

## Ecosystem

`rcest` serves as the estimation backbone for several companion packages:

- [mopt](https://github.com/bamonroe/mopt) — Additional optimizers (random walk, MCMC, nloptr, maxLik)
- [rcbelief](https://github.com/bamonroe/rcbelief) — Belief recovery from QSR tasks
- [rcmle](https://github.com/bamonroe/rcmle) — Maximum likelihood estimation models
- [rcgen](https://github.com/bamonroe/rcgen) — Data generation utilities

## License

MIT
