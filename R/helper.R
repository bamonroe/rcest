# Function to merge a new list and an old list, with the items in the new list
# overwritting the old list if they share a name
listmerge <- function(new, old) {
  # Go through the old list, return items in new list that share
  # a name, otherwise return old list items
  o1 <- lapply(names(old), function(x) {
              if (x %in% names(new)) {
                new[[x]]
              }else {
                old[[x]]
              }
  })
  names(o1) <- names(old)

  # Find the elements that are in the new list, but not the old
  logic <- ! names(new) %in% names(old)
  # Make a subset of these "new-only" elements
  o2 <- new[which(logic)]

  # combine the rewritten old list with the new-only list
  c(o1, o2)
}

# Check if all or no objects are a list
list_check <- function(obj) {
  test1 <- lapply(obj, is.list)
  all_list <- do.call(all, test1)
  any_list <- do.call(any, test1)
  if      (all_list)  return(1)
  else if (!any_list) return(0)
  else                return(NA)
}

# There is probably a better way to do this
arg_setup <- function(like_fun, covar_inst, covar_props, transforms, sum_fun, ...) {

  dot_args <- list(...)

  transforms <- unlist(transforms)
  transform_sets <- lapply(transforms, function(tf) {
    rcguts::get_transform(tf)
  })

  outsetup <- list(like_fun    = like_fun,
                   covar_inst  = covar_inst,
                   covar_props = covar_props,
                   transforms  = transform_sets,
                   sum_fun     = sum_fun,
                   dot_args    = dot_args)

  outsetup
}

