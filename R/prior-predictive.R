# Prior predictive simulation ---------------------------------------------

.bm_prior_eta <- function(model, draws, include_random_effects = TRUE) {
  n <- length(model$y)
  alpha <- .bm_prior_sample(model$priors$intercept, draws)
  eta <- matrix(rep(alpha, each = n), nrow = n, ncol = draws)
  if (ncol(model$X) > 0L) {
    beta <- matrix(.bm_prior_sample(model$priors$slopes, draws * ncol(model$X)), nrow = draws, ncol = ncol(model$X))
    eta <- eta + model$X %*% t(beta)
  }
  if (include_random_effects && !is.null(model$group_index)) {
    g_sd <- .bm_prior_sample(model$priors$group_sd, draws)
    z <- matrix(stats::rnorm(length(model$group_levels) * draws), nrow = length(model$group_levels), ncol = draws)
    group_effect <- z * matrix(rep(g_sd, each = nrow(z)), nrow = nrow(z), ncol = draws)
    eta <- eta + group_effect[model$group_index, , drop = FALSE]
  }
  eta
}

#' Simulate outcomes from model priors before fitting
#'
#' @param model A template bayes_mentor_model object.
#' @param draws Number of prior draws.
#' @param seed Optional RNG seed.
#' @param include_random_effects Include random-intercept variation.
#' @return A bayes_mentor_prior_predictive object.
#' @export
bayes_prior_predictive <- function(model, draws = 1000, seed = 1234,
                                   include_random_effects = TRUE) {
  if (!inherits(model, "bayes_mentor_model") || !identical(model$type, "template")) {
    .bm_abort("Prior predictive simulation currently supports template models from bayes_model().")
  }
  draws <- as.integer(.bm_scalar_numeric(draws, "draws", lower = 20, strict = FALSE))
  if (!is.null(seed)) set.seed(seed)
  eta <- .bm_prior_eta(model, draws, include_random_effects)
  n <- nrow(eta)
  y_rep <- switch(model$family,
    gaussian = {
      sigma <- .bm_prior_sample(model$priors$sigma, draws)
      matrix(stats::rnorm(n * draws, mean = as.vector(eta), sd = rep(sigma, each = n)), nrow = n, ncol = draws)
    },
    bernoulli = matrix(stats::rbinom(n * draws, size = 1, prob = as.vector(.bm_inv_logit(eta))), nrow = n, ncol = draws),
    poisson = matrix(stats::rpois(n * draws, lambda = pmin(exp(as.vector(eta)), 1e12)), nrow = n, ncol = draws),
    neg_binomial = {
      phi <- .bm_prior_sample(model$priors$dispersion, draws)
      matrix(stats::rnbinom(n * draws, mu = pmin(exp(as.vector(eta)), 1e12), size = rep(phi, each = n)), nrow = n, ncol = draws)
    }
  )
  checks <- bayes_validate_prior(y_rep, observed = model$y)
  structure(list(
    model_name = model$name,
    family = model$family,
    draws = draws,
    seed = seed,
    eta = eta,
    y_rep = y_rep,
    observed = model$y,
    validation = checks,
    created_at = .bm_now()
  ), class = c("bayes_mentor_prior_predictive", "list"))
}

#' Validate whether simulated prior predictions are plausible
#'
#' @param y_rep A matrix with observations in rows and predictive draws in columns.
#' @param observed Optional observed outcome vector, used only for contextual comparison.
#' @return A list of numerical checks and warnings.
#' @export
bayes_validate_prior <- function(y_rep, observed = NULL) {
  if (!is.matrix(y_rep) || ncol(y_rep) < 2L) .bm_abort("'y_rep' must be a matrix with at least two predictive draws.")
  draw_mean <- colMeans(y_rep)
  draw_sd <- apply(y_rep, 2, stats::sd)
  draw_min <- apply(y_rep, 2, min)
  draw_max <- apply(y_rep, 2, max)
  warnings <- character()
  if (any(!is.finite(y_rep))) warnings <- c(warnings, "Prior predictions contain non-finite values.")
  if (stats::quantile(abs(draw_max), 0.95, na.rm = TRUE) > 1e8) warnings <- c(warnings, "At least 5% of prior predictive datasets contain extremely large values. Tighten or rethink the prior scale if scientifically implausible.")
  comparison <- NULL
  if (!is.null(observed)) {
    comparison <- list(
      observed_mean = mean(observed),
      observed_min = min(observed),
      observed_max = max(observed),
      predictive_mean_interval = stats::quantile(draw_mean, c(0.025, 0.5, 0.975), na.rm = TRUE),
      predictive_max_interval = stats::quantile(draw_max, c(0.025, 0.5, 0.975), na.rm = TRUE)
    )
  }
  list(
    predictive_mean = stats::quantile(draw_mean, c(0.025, 0.5, 0.975), na.rm = TRUE),
    predictive_sd = stats::quantile(draw_sd, c(0.025, 0.5, 0.975), na.rm = TRUE),
    predictive_min = stats::quantile(draw_min, c(0.025, 0.5, 0.975), na.rm = TRUE),
    predictive_max = stats::quantile(draw_max, c(0.025, 0.5, 0.975), na.rm = TRUE),
    observed_comparison = comparison,
    warnings = warnings,
    note = "Compare these simulated outcomes with what could plausibly have been observed before using the study data as evidence."
  )
}

#' Plot a compact prior predictive check
#'
#' @param x A bayes_mentor_prior_predictive object.
#' @param max_draws Number of predictive draws to display.
#' @return Invisibly returns x.
#' @export
bayes_plot_prior_predictive <- function(x, max_draws = 100) {
  if (!inherits(x, "bayes_mentor_prior_predictive")) .bm_abort("'x' must be a bayes_mentor_prior_predictive object.")
  max_draws <- min(as.integer(max_draws), ncol(x$y_rep))
  graphics::boxplot(x$y_rep[, seq_len(max_draws), drop = FALSE], outline = FALSE,
                    main = paste("Prior predictive outcomes:", x$model_name),
                    xlab = "Prior predictive dataset", ylab = "Outcome")
  if (!is.null(x$observed)) graphics::abline(h = mean(x$observed), lty = 2)
  invisible(x)
}

#' @export
print.bayes_mentor_prior_predictive <- function(x, ...) {
  cat("BayesMentor prior predictive simulation\n")
  cat("  Model: ", x$model_name, "\n", sep = "")
  cat("  Family: ", x$family, "\n", sep = "")
  cat("  Draws: ", x$draws, "\n", sep = "")
  cat("  Predictive mean 2.5/50/97.5%: ", paste(round(x$validation$predictive_mean, 4), collapse = ", "), "\n", sep = "")
  if (length(x$validation$warnings)) for (w in x$validation$warnings) cat("  - ", w, "\n", sep = "")
  invisible(x)
}
