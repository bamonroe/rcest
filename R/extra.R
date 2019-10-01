## Setup environments for set/fetch functions
# For optimizers
optimizer_env <- new.env()
newopt_env <- new.env()

.onLoad <- function(libname, pkgname) {
	## Set default options
}
