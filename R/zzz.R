.onLoad <- function(libname, pkgname) {
  op <- options()
  op_nfhs5 <- list(
    nfhs5.data_dir = NULL
  )
  to_set <- !(names(op_nfhs5) %in% names(op))
  if (any(to_set)) options(op_nfhs5[to_set])
  invisible()
}
