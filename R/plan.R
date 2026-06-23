# Data inspection and model planning -------------------------------------

.bm_infer_family <- function(y) {
  if (is.factor(y) || is.character(y) || is.logical(y)) {
    n_levels <- length(unique(y[!is.na(y)]))
    if (n_levels == 2L) return("bernoulli")
    return("categorical")
  }
  if (.bm_is_binary(y)) return("bernoulli")
  if (.bm_is_count(y)) {
    if (max(y, na.rm = TRUE) <= 1L) return("bernoulli")
    return("count")
  }
  "gaussian"
}

.bm_outcome_summary <- function(y, inferred_family) {
  result <- list(
    inferred_family = inferred_family,
    n = length(y),
    missing = sum(is.na(y)),
    class = class(y)[1]
  )
  if (is.numeric(y)) {
    result$min <- min(y, na.rm = TRUE)
    result$max <- max(y, na.rm = TRUE)
    result$mean <- mean(y, na.rm = TRUE)
    result$sd <- stats::sd(y, na.rm = TRUE)
    result$zero_fraction <- mean(y == 0, na.rm = TRUE)
  } else {
    result$levels <- sort(unique(as.character(y[!is.na(y)])))
    result$counts <- table(y, useNA = "ifany")
    if (identical(inferred_family, "bernoulli") && length(result$levels) == 2L) {
      result$mean <- unname(result$counts[2] / sum(result$counts))
    }
  }
  result
}

.bm_family_candidates <- function(inferred, y) {
  if (identical(inferred, "bernoulli")) {
    return(data.frame(
      family = c("bernoulli", "beta_binomial"),
      when = c("Binary observations", "Clustered binary data with extra-binomial variation"),
      stringsAsFactors = FALSE
    ))
  }
  if (identical(inferred, "count")) {
    variance_ratio <- if (mean(y) > 0) stats::var(y) / mean(y) else NA_real_
    return(data.frame(
      family = c("poisson", "neg_binomial", "zero_inflated_count"),
      when = c(
        "Counts with variance close to the mean",
        paste0("Counts with likely over-dispersion (variance/mean = ", round(variance_ratio, 2), ")"),
        "Excess structural zeros supported by a scientific mechanism"
      ),
      stringsAsFactors = FALSE
    ))
  }
  if (identical(inferred, "gaussian")) {
    return(data.frame(
      family = c("gaussian", "student_t", "lognormal"),
      when = c(
        "Approximately symmetric continuous outcome",
        "Continuous outcome with credible heavy tails or outliers",
        "Strictly positive, right-skewed continuous outcome"
      ),
      stringsAsFactors = FALSE
    ))
  }
  data.frame(
    family = c("categorical", "ordinal", "custom"),
    when = c(
      "Nominal outcome with more than two levels",
      "Ordered outcome with meaningful thresholds",
      "Model-specific likelihood or latent structure"
    ),
    stringsAsFactors = FALSE
  )
}

.bm_backend_recommendation <- function(group, time, spatial, inferred) {
  complex_structure <- !is.null(group) || !is.null(time) || !is.null(spatial)
  if (isTRUE(spatial) || !is.null(time)) {
    return(list(
      backend = "cmdstanr",
      rationale = "CmdStanR is recommended for structured hierarchical, temporal, spatial, or custom-gradient models."
    ))
  }
  if (complex_structure || inferred %in% c("gaussian", "bernoulli", "count")) {
    return(list(
      backend = "cmdstanr",
      rationale = "CmdStanR is the default engine for BayesMentor templates and exposes sampler diagnostics."
    ))
  }
  list(
    backend = "cmdstanr",
    rationale = "CmdStanR is recommended by default; custom JAGS or NIMBLE models remain available through bayes_custom()."
  )
}

#' Inspect a dataset and plan a Bayesian workflow
#'
#' @param data A data frame.
#' @param outcome Outcome column name.
#' @param predictors Optional predictor column names.
#' @param group Optional grouping column name for a random intercept.
#' @param time Optional time column name.
#' @param spatial Optional logical flag or spatial structure descriptor.
#' @param goal Inferential goal: explanation, prediction, causal, or description.
#' @return A bayes_mentor_plan object.
#' @export
bayes_plan <- function(data, outcome, predictors = NULL, group = NULL, time = NULL,
                       spatial = NULL,
                       goal = c("explanation", "prediction", "causal", "description")) {
  .bm_check_data_frame(data)
  outcome <- .bm_scalar_character(outcome, "outcome")
  if (!outcome %in% names(data)) .bm_abort("Outcome column not found: ", outcome)
  goal <- match.arg(goal)

  if (is.null(predictors)) predictors <- setdiff(names(data), c(outcome, group, time))
  if (!is.character(predictors) || !all(predictors %in% names(data))) {
    .bm_abort("'predictors' must be existing column names.")
  }
  if (!is.null(group)) {
    group <- .bm_scalar_character(group, "group")
    if (!group %in% names(data)) .bm_abort("Grouping column not found: ", group)
  }
  if (!is.null(time)) {
    time <- .bm_scalar_character(time, "time")
    if (!time %in% names(data)) .bm_abort("Time column not found: ", time)
  }

  y <- data[[outcome]]
  inferred <- .bm_infer_family(y)
  n_missing <- colSums(is.na(data[, unique(c(outcome, predictors, group, time)), drop = FALSE]))
  numeric_predictors <- predictors[vapply(data[predictors], is.numeric, logical(1))]
  scale_table <- if (length(numeric_predictors)) {
    data.frame(
      variable = numeric_predictors,
      mean = vapply(data[numeric_predictors], mean, numeric(1), na.rm = TRUE),
      sd = vapply(data[numeric_predictors], stats::sd, numeric(1), na.rm = TRUE),
      min = vapply(data[numeric_predictors], min, numeric(1), na.rm = TRUE),
      max = vapply(data[numeric_predictors], max, numeric(1), na.rm = TRUE),
      stringsAsFactors = FALSE
    )
  } else {
    data.frame(variable = character(), mean = numeric(), sd = numeric(), min = numeric(), max = numeric())
  }

  correlation_alerts <- data.frame(variable_1 = character(), variable_2 = character(), correlation = numeric())
  if (length(numeric_predictors) >= 2L) {
    cor_mat <- suppressWarnings(stats::cor(data[numeric_predictors], use = "pairwise.complete.obs"))
    upper <- which(abs(cor_mat) >= 0.8 & upper.tri(cor_mat), arr.ind = TRUE)
    if (nrow(upper)) {
      correlation_alerts <- data.frame(
        variable_1 = rownames(cor_mat)[upper[, 1]],
        variable_2 = colnames(cor_mat)[upper[, 2]],
        correlation = cor_mat[upper],
        stringsAsFactors = FALSE
      )
    }
  }

  backend <- .bm_backend_recommendation(group, time, spatial, inferred)
  warnings <- character()
  if (any(n_missing > 0L)) warnings <- c(warnings, "Missing values were detected. Define a missing-data strategy before fitting.")
  if (nrow(correlation_alerts)) warnings <- c(warnings, "Strong predictor correlations were detected. Consider scientific reduction, regularization, or an explicit latent structure.")
  if (identical(inferred, "count") && mean(y == 0, na.rm = TRUE) > 0.5) warnings <- c(warnings, "More than half of count observations are zero. Assess whether zeros have one or multiple scientific generating mechanisms.")
  if (identical(inferred, "gaussian") && is.numeric(y) && min(y, na.rm = TRUE) > 0 && (max(y, na.rm = TRUE) / min(y, na.rm = TRUE)) > 30) warnings <- c(warnings, "The positive outcome spans a wide ratio. Compare Gaussian, Student-t, and lognormal likelihoods using predictive checks.")

  structure(list(
    created_at = .bm_now(),
    data_hash = .bm_hash_data(data),
    outcome = outcome,
    predictors = predictors,
    group = group,
    time = time,
    spatial = spatial,
    goal = goal,
    outcome_summary = .bm_outcome_summary(y, inferred),
    inferred_family = inferred,
    family_candidates = .bm_family_candidates(inferred, y),
    predictor_scale = scale_table,
    missing = n_missing,
    correlation_alerts = correlation_alerts,
    backend = backend,
    warnings = warnings,
    next_steps = c(
      "State the estimand and data-generating mechanism before selecting a likelihood.",
      "Obtain prior candidates with bayes_prior_advice() and inspect prior predictions.",
      "Fit a transparent baseline, diagnose computation, then evaluate posterior predictive adequacy."
    )
  ), class = c("bayes_mentor_plan", "list"))
}

#' @export
print.bayes_mentor_plan <- function(x, ...) {
  cat("BayesMentor plan\n")
  cat("  Outcome: ", x$outcome, "\n", sep = "")
  cat("  Inferred family: ", x$inferred_family, "\n", sep = "")
  cat("  Goal: ", x$goal, "\n", sep = "")
  cat("  Recommended engine: ", x$backend$backend, "\n", sep = "")
  cat("  Rationale: ", x$backend$rationale, "\n", sep = "")
  if (length(x$warnings)) {
    cat("  Alerts:\n")
    for (item in x$warnings) cat("    - ", item, "\n", sep = "")
  }
  invisible(x)
}

#' @export
summary.bayes_mentor_plan <- function(object, ...) {
  list(
    outcome = object$outcome_summary,
    candidate_likelihoods = object$family_candidates,
    missingness = object$missing,
    correlation_alerts = object$correlation_alerts,
    backend = object$backend,
    warnings = object$warnings
  )
}

#' Report availability of supported optional backends
#'
#' @return A data frame.
#' @export
bayes_backend_status <- function() {
  data.frame(
    backend = c("cmdstanr", "rjags", "nimble", "loo", "bayesplot"),
    installed = vapply(c("cmdstanr", "rjags", "nimble", "loo", "bayesplot"), requireNamespace, logical(1), quietly = TRUE),
    role = c(
      "Default HMC/NUTS engine for BayesMentor templates and custom Stan programs",
      "Custom BUGS/JAGS model bridge",
      "Custom programmable hierarchical-model bridge",
      "Predictive comparison and PSIS-LOO",
      "Posterior and prior predictive visualization"
    ),
    stringsAsFactors = FALSE
  )
}
