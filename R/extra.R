## Set up environments for set/fetch functions
## For optimizers
optimizer_env <- new.env()
## For ftypes
parser_env <- new.env()
## For transforms
trans_env  <- new.env()
## For reginsts
regex_profile_env <- new.env()

.onLoad <- function(libname, pkgname) {
	## Set default options
}
