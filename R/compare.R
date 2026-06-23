# Predictive comparison and sensitivity -----------------------------------

#' Compute PSIS-LOO when a CmdStan model exposes pointwise log likelihood
#'
#' @param fit A CmdStanR-backed bayes_mentor_fit object.
#' @return A loo object.
#' @export
bayes_loo <- function(fit) {
  if (!inherits(fit, "bayes_mentor_fit")) .bm_abort("'fit' must be a bayes_mentor_fit object.")
  if (!identical(fit$backend, "cmdstanr")) .bm_abort("PSIS-LOO is currently implemented for CmdStanR fits.")
  .bm_require("loo", "PSIS-LOO comparison")
  fit$raw_fit$loo(variables = "log_lik")
}

#' Compare multiple CmdStanR BayesMentor fits with PSIS-LOO
#'
#' @param ... Named bayes_mentor_fit objects.
#' @return A loo_compare matrix.
#' @export
bayes_compare <- function(...) {
  fits <- list(...)
  if (length(fits) < 2L) .bm_abort("Provide at least two named fits to compare.")
  if (is.null(names(fits)) || any(!nzchar(names(fits)))) .bm_abort("Name each fit, for example bayes_compare(baseline = fit1, rich = fit2).")
  .bm_require("loo", "PSIS-LOO comparison")
  loos <- lapply(fits, bayes_loo)
  do.call(loo::loo_compare, loos)
}

#' Fit a transparent set of prior variants for sensitivity analysis
#'
#' @param model A template bayes_mentor_model object.
#' @param variants Named list of bayes_mentor_prior_set objects.
#' @param ... Arguments passed to bayes_fit().
#' @return A named list of bayes_mentor_fit objects.
#' @export
bayes_prior_sensitivity <- function(model, variants, ...) {
  if (!inherits(model, "bayes_mentor_model") || !identical(model$type, "template")) .bm_abort("'model' must be a template model from bayes_model().")
  if (!is.list(variants) || !length(variants) || is.null(names(variants)) || any(!nzchar(names(variants)))) {
    .bm_abort("'variants' must be a named non-empty list of bayes_prior_set objects.")
  }
  out <- vector("list", length(variants))
  names(out) <- names(variants)
  for (nm in names(variants)) {
    p <- variants[[nm]]
    if (!inherits(p, "bayes_mentor_prior_set")) .bm_abort("Each prior variant must be a bayes_mentor_prior_set object.")
    variant <- model
    variant$priors <- p
    variant$name <- paste0(model$name, "-prior-", .bm_safe_name(nm))
    out[[nm]] <- bayes_fit(variant, ...)
  }
  out
}
