# Model fitting ------------------------------------------------------------

.bm_choose_backend <- function(model, backend = "auto") {
  if (!identical(backend, "auto")) return(backend)
  if (identical(model$type, "custom")) return(model$backend)
  if (requireNamespace("cmdstanr", quietly = TRUE)) return("cmdstanr")
  .bm_abort("Template models require CmdStanR. Install 'cmdstanr' and CmdStan, or use bayes_custom() with a supported alternative engine.")
}

.bm_fit_cmdstan <- function(model, chains, parallel_chains, iter_warmup, iter_sampling,
                            seed, adapt_delta, max_treedepth, refresh, output_dir, quiet) {
  .bm_require("cmdstanr", "CmdStanR fitting")
  dir <- .bm_make_fit_dir(model$name, output_dir)
  code <- if (identical(model$type, "template")) bayes_stan_code(model) else model$code
  stan_file <- file.path(dir, paste0(.bm_safe_name(model$name), ".stan"))
  .bm_write_text(stan_file, code)
  cmd_model <- cmdstanr::cmdstan_model(stan_file, quiet = quiet)
  data_list <- if (identical(model$type, "template")) bayes_stan_data(model) else model$data
  raw_fit <- cmd_model$sample(
    data = data_list,
    seed = seed,
    chains = chains,
    parallel_chains = parallel_chains,
    iter_warmup = iter_warmup,
    iter_sampling = iter_sampling,
    adapt_delta = adapt_delta,
    max_treedepth = max_treedepth,
    refresh = refresh,
    output_dir = dir
  )
  list(raw_fit = raw_fit, artifact_dir = dir, stan_file = stan_file, code = code)
}

.bm_fit_rjags <- function(model, chains, iter_warmup, iter_sampling, thin, output_dir, quiet) {
  .bm_require("rjags", "JAGS fitting")
  .bm_require("coda", "JAGS fitting")
  if (is.null(model$parameters)) .bm_abort("Custom JAGS models need 'parameters' to monitor.")
  dir <- .bm_make_fit_dir(model$name, output_dir)
  model_file <- file.path(dir, paste0(.bm_safe_name(model$name), ".bug"))
  .bm_write_text(model_file, model$code)
  raw_model <- rjags::jags.model(
    file = model_file, data = model$data, inits = model$inits,
    n.chains = chains, quiet = quiet
  )
  stats::update(raw_model, n.iter = iter_warmup)
  samples <- rjags::coda.samples(
    model = raw_model, variable.names = model$parameters,
    n.iter = iter_sampling, thin = thin
  )
  list(raw_fit = samples, artifact_dir = dir, stan_file = NULL, code = model$code)
}

.bm_fit_nimble <- function(model, chains, iter_warmup, iter_sampling, thin, seed, output_dir, quiet) {
  .bm_require("nimble", "NIMBLE fitting")
  if (is.null(model$parameters)) .bm_abort("Custom NIMBLE models need 'parameters' to monitor.")
  dir <- .bm_make_fit_dir(model$name, output_dir)
  if (!is.null(seed)) set.seed(seed)
  nm_model <- nimble::nimbleModel(
    code = model$code,
    constants = model$constants,
    data = model$data,
    inits = model$inits,
    calculate = FALSE
  )
  conf <- nimble::configureMCMC(nm_model, monitors = model$parameters)
  mcmc <- nimble::buildMCMC(conf)
  c_model <- nimble::compileNimble(nm_model, showCompilerOutput = !quiet)
  c_mcmc <- nimble::compileNimble(mcmc, project = nm_model, showCompilerOutput = !quiet)
  samples <- nimble::runMCMC(
    c_mcmc,
    niter = iter_warmup + iter_sampling,
    nburnin = iter_warmup,
    thin = thin,
    nchains = chains,
    setSeed = !is.null(seed),
    samples = TRUE,
    summary = FALSE
  )
  list(raw_fit = samples, artifact_dir = dir, stan_file = NULL, code = NULL, compiled_model = c_model)
}

#' Fit a BayesMentor model
#'
#' @param model A template or custom bayes_mentor_model object.
#' @param backend Inference backend; auto selects the template default or custom model backend.
#' @param chains Number of independent chains.
#' @param parallel_chains Number of concurrent CmdStan chains.
#' @param iter_warmup Warmup/adaptation iterations.
#' @param iter_sampling Post-warmup iterations per chain.
#' @param thin Thinning for JAGS/NIMBLE custom models.
#' @param seed Reproducibility seed.
#' @param adapt_delta CmdStan target acceptance probability.
#' @param max_treedepth CmdStan maximum tree depth.
#' @param refresh CmdStan console refresh interval.
#' @param output_dir Persistent artifact directory. Defaults to a timestamped folder under bayesmentor-fits/.
#' @param quiet Suppress backend compilation output where supported.
#' @return A bayes_mentor_fit object.
#' @export
bayes_fit <- function(model, backend = c("auto", "cmdstanr", "rjags", "nimble"),
                      chains = 4, parallel_chains = getOption("mc.cores", 1),
                      iter_warmup = 1000, iter_sampling = 1000, thin = 1,
                      seed = 1234, adapt_delta = 0.9, max_treedepth = 12,
                      refresh = 100, output_dir = NULL, quiet = TRUE) {
  if (!inherits(model, "bayes_mentor_model")) .bm_abort("'model' must be created by bayes_model() or bayes_custom().")
  backend <- match.arg(backend)
  backend <- .bm_choose_backend(model, backend)
  chains <- as.integer(.bm_scalar_numeric(chains, "chains", lower = 1, strict = FALSE))
  parallel_chains <- as.integer(.bm_scalar_numeric(parallel_chains, "parallel_chains", lower = 1, strict = FALSE))
  iter_warmup <- as.integer(.bm_scalar_numeric(iter_warmup, "iter_warmup", lower = 0, strict = FALSE))
  iter_sampling <- as.integer(.bm_scalar_numeric(iter_sampling, "iter_sampling", lower = 1, strict = FALSE))
  thin <- as.integer(.bm_scalar_numeric(thin, "thin", lower = 1, strict = FALSE))
  adapt_delta <- .bm_scalar_numeric(adapt_delta, "adapt_delta", lower = 0, strict = TRUE)
  if (adapt_delta >= 1) .bm_abort("'adapt_delta' must be strictly below 1.")
  max_treedepth <- as.integer(.bm_scalar_numeric(max_treedepth, "max_treedepth", lower = 1, strict = FALSE))

  fitted <- switch(backend,
    cmdstanr = .bm_fit_cmdstan(model, chains, parallel_chains, iter_warmup, iter_sampling, seed, adapt_delta, max_treedepth, refresh, output_dir, quiet),
    rjags = .bm_fit_rjags(model, chains, iter_warmup, iter_sampling, thin, output_dir, quiet),
    nimble = .bm_fit_nimble(model, chains, iter_warmup, iter_sampling, thin, seed, output_dir, quiet),
    .bm_abort("Unsupported backend: ", backend)
  )
  result <- structure(list(
    model = model,
    backend = backend,
    raw_fit = fitted$raw_fit,
    artifact_dir = fitted$artifact_dir,
    code_file = fitted$stan_file,
    code = fitted$code,
    settings = list(
      chains = chains, parallel_chains = parallel_chains,
      iter_warmup = iter_warmup, iter_sampling = iter_sampling,
      thin = thin, seed = seed, adapt_delta = adapt_delta,
      max_treedepth = max_treedepth
    ),
    created_at = .bm_now(),
    session = .bm_capture_session()
  ), class = c("bayes_mentor_fit", "list"))
  result$diagnostics <- tryCatch(bayes_diagnose(result), error = function(e) list(error = conditionMessage(e)))
  result
}

#' @export
print.bayes_mentor_fit <- function(x, ...) {
  cat("BayesMentor fit\n")
  cat("  Model: ", x$model$name, "\n", sep = "")
  cat("  Backend: ", x$backend, "\n", sep = "")
  cat("  Artifact directory: ", x$artifact_dir, "\n", sep = "")
  if (inherits(x$diagnostics, "bayes_mentor_diagnostics")) {
    cat("  Diagnostic status: ", x$diagnostics$status, "\n", sep = "")
  }
  invisible(x)
}

#' @export
summary.bayes_mentor_fit <- function(object, ...) {
  if (identical(object$backend, "cmdstanr")) return(object$raw_fit$summary())
  if (identical(object$backend, "rjags")) return(summary(object$raw_fit))
  if (identical(object$backend, "nimble")) return(summary(object$raw_fit))
  NULL
}

#' Extract posterior draws from a BayesMentor fit
#'
#' @param fit A bayes_mentor_fit object.
#' @param variables Optional variables for CmdStanR.
#' @param format Draws format used by CmdStanR.
#' @return Backend-native draws object.
#' @export
bayes_draws <- function(fit, variables = NULL, format = "draws_array") {
  if (!inherits(fit, "bayes_mentor_fit")) .bm_abort("'fit' must be a bayes_mentor_fit object.")
  if (identical(fit$backend, "cmdstanr")) return(fit$raw_fit$draws(variables = variables, format = format))
  fit$raw_fit
}
