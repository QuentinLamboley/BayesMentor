# Diagnostics and adaptive guidance --------------------------------------

.bm_cmdstan_diagnostics <- function(fit) {
  raw <- fit$raw_fit
  summary_table <- raw$summary()
  issues <- character()
  rhat_col <- intersect(c("rhat", "Rhat"), names(summary_table))
  ess_bulk_col <- intersect(c("ess_bulk", "Bulk_ESS"), names(summary_table))
  if (length(rhat_col)) {
    rhat <- summary_table[[rhat_col[1]]]
    if (any(is.finite(rhat) & rhat > 1.01)) issues <- c(issues, "At least one parameter has R-hat > 1.01.")
  } else rhat <- numeric()
  if (length(ess_bulk_col)) {
    ess <- summary_table[[ess_bulk_col[1]]]
    if (any(is.finite(ess) & ess < 400)) issues <- c(issues, "At least one parameter has bulk ESS < 400.")
  } else ess <- numeric()
  sampler <- raw$diagnostic_summary(quiet = TRUE)
  divergences <- sum(sampler$num_divergent %||% 0)
  treedepth <- sum(sampler$num_max_treedepth %||% 0)
  ebfmi <- sampler$ebfmi %||% numeric()
  if (divergences > 0) issues <- c(issues, paste0(divergences, " divergent transitions were reported."))
  if (treedepth > 0) issues <- c(issues, paste0(treedepth, " transitions reached maximum treedepth."))
  if (length(ebfmi) && any(is.finite(ebfmi) & ebfmi < 0.3)) issues <- c(issues, "At least one chain has E-BFMI < 0.3.")
  list(
    summary = summary_table,
    max_rhat = if (length(rhat)) max(rhat, na.rm = TRUE) else NA_real_,
    min_bulk_ess = if (length(ess)) min(ess, na.rm = TRUE) else NA_real_,
    divergences = divergences,
    max_treedepth_hits = treedepth,
    ebfmi = ebfmi,
    issues = issues
  )
}

.bm_jags_diagnostics <- function(fit) {
  .bm_require("coda", "JAGS diagnostics")
  gd <- tryCatch(coda::gelman.diag(fit$raw_fit, autoburnin = FALSE, multivariate = FALSE), error = function(e) NULL)
  es <- tryCatch(coda::effectiveSize(fit$raw_fit), error = function(e) NULL)
  max_rhat <- if (!is.null(gd)) max(gd$psrf[, "Point est."], na.rm = TRUE) else NA_real_
  min_ess <- if (!is.null(es)) min(es, na.rm = TRUE) else NA_real_
  issues <- character()
  if (is.finite(max_rhat) && max_rhat > 1.01) issues <- c(issues, "At least one JAGS parameter has Gelman-Rubin PSRF > 1.01.")
  if (is.finite(min_ess) && min_ess < 400) issues <- c(issues, "At least one JAGS parameter has ESS < 400.")
  list(summary = summary(fit$raw_fit), max_rhat = max_rhat, min_bulk_ess = min_ess, divergences = NA_integer_, max_treedepth_hits = NA_integer_, ebfmi = NA_real_, issues = issues)
}

#' Diagnose convergence and sampler behaviour
#'
#' @param fit A bayes_mentor_fit object.
#' @return A bayes_mentor_diagnostics object.
#' @export
bayes_diagnose <- function(fit) {
  if (!inherits(fit, "bayes_mentor_fit")) .bm_abort("'fit' must be a bayes_mentor_fit object.")
  metrics <- switch(fit$backend,
    cmdstanr = .bm_cmdstan_diagnostics(fit),
    rjags = .bm_jags_diagnostics(fit),
    nimble = list(summary = summary(fit$raw_fit), max_rhat = NA_real_, min_bulk_ess = NA_real_, divergences = NA_integer_, max_treedepth_hits = NA_integer_, ebfmi = NA_real_, issues = "NIMBLE diagnostics should be evaluated with chain-aware monitors and model-specific checks."),
    .bm_abort("Unknown backend: ", fit$backend)
  )
  status <- if (length(metrics$issues)) "needs_review" else "no_automatic_alert"
  structure(c(metrics, list(
    backend = fit$backend,
    created_at = .bm_now(),
    status = status,
    note = "No automatic alert is not proof of scientific adequacy. Inspect chains, posterior predictive checks, and substantive plausibility."
  )), class = c("bayes_mentor_diagnostics", "list"))
}

#' @export
print.bayes_mentor_diagnostics <- function(x, ...) {
  cat("BayesMentor diagnostics\n")
  cat("  Backend: ", x$backend, "\n", sep = "")
  cat("  Status: ", x$status, "\n", sep = "")
  if (is.finite(x$max_rhat)) cat("  Max R-hat: ", round(x$max_rhat, 4), "\n", sep = "")
  if (is.finite(x$min_bulk_ess)) cat("  Min bulk ESS: ", round(x$min_bulk_ess, 1), "\n", sep = "")
  if (is.finite(x$divergences)) cat("  Divergences: ", x$divergences, "\n", sep = "")
  if (length(x$issues)) for (issue in x$issues) cat("  - ", issue, "\n", sep = "")
  cat("  Note: ", x$note, "\n", sep = "")
  invisible(x)
}

#' Recommend the next defensible refinement after a fit
#'
#' @param fit A bayes_mentor_fit object.
#' @param diagnostics Optional diagnostic object.
#' @return A bayes_mentor_refinement object. It never changes a model automatically.
#' @export
bayes_refine <- function(fit, diagnostics = NULL) {
  if (!inherits(fit, "bayes_mentor_fit")) .bm_abort("'fit' must be a bayes_mentor_fit object.")
  diagnostics <- diagnostics %||% bayes_diagnose(fit)
  actions <- c()
  computational <- c()
  scientific <- c(
    "Run posterior predictive checks before treating convergence as model adequacy.",
    "Report the prior, likelihood, computational settings, diagnostics, and sensitivity analyses together."
  )
  new_settings <- list()
  if (is.finite(diagnostics$divergences) && diagnostics$divergences > 0) {
    computational <- c(computational,
      "Inspect geometry and parameterization; do not merely raise adapt_delta without understanding the model.",
      "For a hierarchical funnel, consider a non-centred parameterization or stronger scientifically defensible scale priors."
    )
    new_settings$adapt_delta <- min(0.99, max(fit$settings$adapt_delta + 0.05, 0.95))
  }
  if (is.finite(diagnostics$max_treedepth_hits) && diagnostics$max_treedepth_hits > 0) {
    computational <- c(computational, "Inspect posterior geometry; selectively consider a higher max_treedepth after checking whether sampling is exploring relevant regions.")
    new_settings$max_treedepth <- max(fit$settings$max_treedepth + 2L, 14L)
  }
  if (is.finite(diagnostics$max_rhat) && diagnostics$max_rhat > 1.01) {
    computational <- c(computational, "Increase effective sampling only after resolving non-convergence; more iterations alone do not cure an unidentified or poorly scaled model.")
    new_settings$iter_sampling <- max(fit$settings$iter_sampling * 2L, 2000L)
  }
  if (is.finite(diagnostics$min_bulk_ess) && diagnostics$min_bulk_ess < 400) {
    computational <- c(computational, "Consider more post-warmup draws after R-hat and sampler pathologies have been addressed.")
  }
  if (!length(computational)) computational <- "No automatic computational alert was detected; continue with visual diagnostics and predictive checking."
  actions <- c(computational, scientific)
  structure(list(
    created_at = .bm_now(),
    fit_backend = fit$backend,
    recommended_settings = new_settings,
    computational_actions = computational,
    scientific_actions = scientific,
    actions = actions,
    safeguard = "BayesMentor does not auto-change priors, likelihoods, or sampling settings. Every change should be documented and revalidated."
  ), class = c("bayes_mentor_refinement", "list"))
}

#' @export
print.bayes_mentor_refinement <- function(x, ...) {
  cat("BayesMentor refinement guidance\n")
  if (length(x$recommended_settings)) {
    cat("  Candidate computational settings:\n")
    for (nm in names(x$recommended_settings)) cat("    ", nm, " = ", x$recommended_settings[[nm]], "\n", sep = "")
  }
  cat("  Actions:\n")
  for (item in x$actions) cat("    - ", item, "\n", sep = "")
  cat("  Safeguard: ", x$safeguard, "\n", sep = "")
  invisible(x)
}
