#### Install some packages if they dont exit
local({
	gtl <- system2("git", c("rev-parse", "--show-toplevel"), stdout=T)
	rlib.path <- file.path(gtl, "tests", "Rlib")
	if (!dir.exists(rlib.path)) {
	dir.create(rlib.path, recursive = TRUE)
	}
	# Set my local lib
	.libPaths(c(rlib.path, .libPaths()))
})
