.onLoad <- function(libname, pkgname) {
  op <- options()
  op_nfhs1 <- list(
    nfhs1.data_dir = NULL
  )
  to_set <- !(names(op_nfhs1) %in% names(op))
  if (any(to_set)) options(op_nfhs1[to_set])
  invisible()
}
