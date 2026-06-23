# Guided workflow facade ---------------------------------------------------

#' Start a non-destructive guided Bayesian workflow
#'
#' @param data A data frame.
#' @param outcome Outcome column name.
#' @param predictors Optional predictor column names.
#' @param group Optional random-intercept grouping column.
#' @param goal Inferential goal.
#' @param family Optional family supplied to prior advice.
#' @return A bayes_mentor_assistant object containing a plan, prior advice, and next steps.
#' @export
bayes_assist <- function(data, outcome, predictors = NULL, group = NULL,
                         goal = c("explanation", "prediction", "causal", "description"),
                         family = NULL) {
  goal <- match.arg(goal)
  plan <- bayes_plan(data, outcome, predictors = predictors, group = group, goal = goal)
  advice <- tryCatch(
    bayes_prior_advice(plan, family = family),
    error = function(e) list(error = conditionMessage(e))
  )
  structure(list(
    plan = plan,
    prior_advice = advice,
    workflow = c(
      "1. Review the likelihood candidates against the data-generating mechanism.",
      "2. Review each prior candidate; replace generic values with external scientific knowledge where available.",
      "3. Construct bayes_model(), then run bayes_prior_predictive().",
      "4. Fit with bayes_fit(), inspect bayes_diagnose(), then use bayes_refine() only as documented guidance.",
      "5. Use bayes_report() and bayes_export_manifest() to retain a reproducible audit trail."
    ),
    safeguard = "BayesMentor proposes and documents. It does not silently choose a likelihood, accept a prior, or alter a fitted model for the user."
  ), class = c("bayes_mentor_assistant", "list"))
}

#' @export
print.bayes_mentor_assistant <- function(x, ...) {
  print(x$plan)
  if (inherits(x$prior_advice, "bayes_mentor_prior_advice")) print(x$prior_advice)
  cat("Workflow:\n")
  for (step in x$workflow) cat("  ", step, "\n", sep = "")
  cat("Safeguard: ", x$safeguard, "\n", sep = "")
  invisible(x)
}
