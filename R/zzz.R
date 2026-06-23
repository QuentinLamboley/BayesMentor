.onLoad <- function(libname, pkgname) {
  op <- options()
  op.bayesmentor <- list(
    bayesmentor.default_chains = 4,
    bayesmentor.default_adapt_delta = 0.9
  )
  toset <- !(names(op.bayesmentor) %in% names(op))
  if (any(toset)) options(op.bayesmentor[toset])
  invisible()
}
