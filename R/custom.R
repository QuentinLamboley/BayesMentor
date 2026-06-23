# Custom engine bridges ----------------------------------------------------

#' Define a custom Stan, JAGS, or NIMBLE model for BayesMentor orchestration
#'
#' @param code Stan/JAGS source code as one character string or NIMBLE code created by nimble::nimbleCode().
#' @param data Data list supplied to the selected engine.
#' @param backend One of cmdstanr, rjags, or nimble.
#' @param parameters Monitored parameter names for JAGS/NIMBLE.
#' @param constants Constants passed to NIMBLE.
#' @param inits Optional initial values.
#' @param name Artifact name.
#' @param notes Human-readable scientific notes kept in reports.
#' @return A bayes_mentor_model object of type custom.
#' @export
bayes_custom <- function(code, data = list(),
                         backend = c("cmdstanr", "rjags", "nimble"),
                         parameters = NULL, constants = list(), inits = NULL,
                         name = "bayesmentor-custom", notes = NULL) {
  backend <- match.arg(backend)
  name <- .bm_scalar_character(name, "name")
  if (!is.list(data)) .bm_abort("'data' must be a named list for custom models.")
  if (!is.list(constants)) .bm_abort("'constants' must be a named list for custom NIMBLE models.")
  if (backend %in% c("cmdstanr", "rjags")) {
    if (!is.character(code) || length(code) != 1L || !nzchar(code)) {
      .bm_abort("Custom Stan and JAGS code must be supplied as one non-empty character string.")
    }
  }
  if (identical(backend, "nimble") && !inherits(code, "nimbleCode")) {
    .bm_abort("For NIMBLE, 'code' must be created by nimble::nimbleCode(). This keeps advanced programmable models native to NIMBLE.")
  }
  if (!is.null(parameters) && (!is.character(parameters) || !length(parameters))) {
    .bm_abort("'parameters' must be NULL or a non-empty character vector.")
  }
  structure(list(
    type = "custom",
    created_at = .bm_now(),
    name = name,
    backend = backend,
    code = code,
    data = data,
    constants = constants,
    inits = inits,
    parameters = parameters,
    notes = notes,
    data_hash = .bm_hash_object(list(data = data, constants = constants))
  ), class = c("bayes_mentor_model", "list"))
}
