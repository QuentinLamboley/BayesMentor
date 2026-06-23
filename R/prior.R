# Prior elicitation --------------------------------------------------------

#' Create an explicit prior declaration
#'
#' @param distribution Distribution name.
#' @param location Location parameter for applicable distributions.
#' @param scale Scale parameter for applicable distributions.
#' @param rate Rate parameter for exponential or gamma distributions.
#' @param shape Shape parameter for gamma distributions.
#' @param df Degrees of freedom for Student-t distributions.
#' @param parameter Optional human-readable target parameter.
#' @param rationale Scientific rationale for this prior.
#' @return A bayes_mentor_prior object.
#' @export
bayes_prior <- function(distribution = c("normal", "student_t", "exponential", "gamma", "cauchy", "beta"),
                        location = NULL, scale = NULL, rate = NULL, shape = NULL,
                        df = NULL, parameter = NULL, rationale = NULL) {
  distribution <- match.arg(distribution)
  if (!is.null(parameter)) parameter <- .bm_scalar_character(parameter, "parameter")
  if (!is.null(rationale)) rationale <- .bm_scalar_character(rationale, "rationale")

  if (distribution %in% c("normal", "cauchy")) {
    location <- .bm_scalar_numeric(location %||% 0, "location")
    scale <- .bm_scalar_numeric(scale, "scale", lower = 0, strict = TRUE)
  }
  if (identical(distribution, "student_t")) {
    df <- .bm_scalar_numeric(df %||% 3, "df", lower = 0, strict = TRUE)
    location <- .bm_scalar_numeric(location %||% 0, "location")
    scale <- .bm_scalar_numeric(scale, "scale", lower = 0, strict = TRUE)
  }
  if (identical(distribution, "exponential")) {
    rate <- .bm_scalar_numeric(rate, "rate", lower = 0, strict = TRUE)
  }
  if (identical(distribution, "gamma")) {
    shape <- .bm_scalar_numeric(shape, "shape", lower = 0, strict = TRUE)
    rate <- .bm_scalar_numeric(rate, "rate", lower = 0, strict = TRUE)
  }
  if (identical(distribution, "beta")) {
    shape <- .bm_scalar_numeric(shape, "shape", lower = 0, strict = TRUE)
    rate <- .bm_scalar_numeric(rate, "rate", lower = 0, strict = TRUE)
  }

  structure(list(
    distribution = distribution,
    location = location,
    scale = scale,
    rate = rate,
    shape = shape,
    df = df,
    parameter = parameter,
    rationale = rationale
  ), class = c("bayes_mentor_prior", "list"))
}

#' Combine priors for a BayesMentor model
#'
#' @param intercept Prior for the intercept.
#' @param slopes Prior shared by standardized slope coefficients.
#' @param sigma Prior for Gaussian residual scale.
#' @param group_sd Prior for a random-intercept standard deviation.
#' @param dispersion Prior for negative-binomial dispersion.
#' @return A bayes_mentor_prior_set object.
#' @export
bayes_prior_set <- function(intercept = NULL, slopes = NULL, sigma = NULL,
                            group_sd = NULL, dispersion = NULL) {
  values <- list(
    intercept = intercept,
    slopes = slopes,
    sigma = sigma,
    group_sd = group_sd,
    dispersion = dispersion
  )
  for (nm in names(values)) {
    if (!is.null(values[[nm]]) && !inherits(values[[nm]], "bayes_mentor_prior")) {
      .bm_abort("'", nm, "' must be created with bayes_prior().")
    }
  }
  structure(values, class = c("bayes_mentor_prior_set", "list"))
}

#' @export
print.bayes_mentor_prior <- function(x, ...) {
  bits <- switch(x$distribution,
    normal = paste0("normal(", .bm_format_number(x$location), ", ", .bm_format_number(x$scale), ")"),
    student_t = paste0("student_t(", .bm_format_number(x$df), ", ", .bm_format_number(x$location), ", ", .bm_format_number(x$scale), ")"),
    exponential = paste0("exponential(", .bm_format_number(x$rate), ")"),
    gamma = paste0("gamma(", .bm_format_number(x$shape), ", ", .bm_format_number(x$rate), ")"),
    cauchy = paste0("cauchy(", .bm_format_number(x$location), ", ", .bm_format_number(x$scale), ")"),
    beta = paste0("beta(", .bm_format_number(x$shape), ", ", .bm_format_number(x$rate), ")")
  )
  cat(bits)
  if (!is.null(x$parameter)) cat(" for ", x$parameter, sep = "")
  if (!is.null(x$rationale)) cat(" [", x$rationale, "]", sep = "")
  cat("\n")
  invisible(x)
}

#' @export
print.bayes_mentor_prior_set <- function(x, ...) {
  cat("BayesMentor prior set\n")
  for (nm in names(x)) {
    if (!is.null(x[[nm]])) {
      cat("  ", nm, ": ", sep = "")
      print(x[[nm]])
    }
  }
  invisible(x)
}

.bm_prior_strength_scale <- function(strength) {
  switch(strength,
    conservative = 0.5,
    moderate = 1,
    wide = 2,
    1
  )
}

.bm_default_prior_set <- function(family, y, has_group = FALSE, strength = "moderate") {
  strength <- match.arg(strength, c("conservative", "moderate", "wide"))
  multiplier <- .bm_prior_strength_scale(strength)
  y_sd <- stats::sd(y)
  if (!is.finite(y_sd) || y_sd <= 0) y_sd <- max(abs(mean(y)), 1)
  y_mean <- mean(y)

  if (identical(family, "gaussian")) {
    return(bayes_prior_set(
      intercept = bayes_prior("normal", location = y_mean, scale = 2.5 * y_sd * multiplier,
                              parameter = "intercept", rationale = "Outcome-scale weakly informative prior"),
      slopes = bayes_prior("normal", location = 0, scale = y_sd * multiplier,
                           parameter = "standardized slopes", rationale = "One outcome SD per standardized predictor under a moderate prior"),
      sigma = bayes_prior("exponential", rate = 1 / (y_sd * multiplier),
                          parameter = "residual SD", rationale = "Positive scale regularization"),
      group_sd = if (has_group) bayes_prior("exponential", rate = 1 / (y_sd * multiplier),
                                             parameter = "group SD", rationale = "Positive partial-pooling scale") else NULL
    ))
  }

  if (identical(family, "bernoulli")) {
    baseline <- mean(y)
    return(bayes_prior_set(
      intercept = bayes_prior("normal", location = .bm_logit(baseline), scale = 1.5 * multiplier,
                              parameter = "log-odds intercept", rationale = "Centres the prior on the observed baseline only as a provisional starting point"),
      slopes = bayes_prior("normal", location = 0, scale = 1 * multiplier,
                           parameter = "log-odds slopes", rationale = "Regularizes implausibly large odds-ratio changes"),
      group_sd = if (has_group) bayes_prior("exponential", rate = 1 / multiplier,
                                             parameter = "group SD", rationale = "Partial pooling on the log-odds scale") else NULL
    ))
  }

  if (family %in% c("poisson", "neg_binomial")) {
    base_rate <- max(mean(y), 1e-4)
    return(bayes_prior_set(
      intercept = bayes_prior("normal", location = log(base_rate), scale = 1.5 * multiplier,
                              parameter = "log-rate intercept", rationale = "Provisional baseline count-rate prior"),
      slopes = bayes_prior("normal", location = 0, scale = 0.7 * multiplier,
                           parameter = "log-rate slopes", rationale = "Regularizes rate-ratio changes for standardized predictors"),
      group_sd = if (has_group) bayes_prior("exponential", rate = 1 / multiplier,
                                             parameter = "group SD", rationale = "Partial pooling on the log-rate scale") else NULL,
      dispersion = if (identical(family, "neg_binomial")) bayes_prior("exponential", rate = 1,
                                                                         parameter = "negative-binomial dispersion", rationale = "Positive over-dispersion regularization") else NULL
    ))
  }
  .bm_abort("No automatic default priors are implemented for family '", family, "'. Use bayes_custom() and explicit priors.")
}

#' Obtain transparent prior candidates from a Bayesian plan
#'
#' @param plan A bayes_mentor_plan object.
#' @param family Optional explicit family.
#' @param strength Prior width: conservative, moderate, or wide.
#' @param baseline_probability Optional external baseline probability for binary outcomes.
#' @param expected_effect User expectation: small, moderate, large, or unknown.
#' @return A bayes_mentor_prior_advice object. Suggestions are not automatically applied.
#' @export
bayes_prior_advice <- function(plan, family = NULL,
                                strength = c("moderate", "conservative", "wide"),
                                baseline_probability = NULL,
                                expected_effect = c("unknown", "small", "moderate", "large")) {
  if (!inherits(plan, "bayes_mentor_plan")) .bm_abort("'plan' must be generated by bayes_plan().")
  strength <- match.arg(strength)
  expected_effect <- match.arg(expected_effect)
  if (!is.null(family)) family <- match.arg(family, c("gaussian", "bernoulli", "poisson", "neg_binomial"))
  family <- family %||% if (identical(plan$inferred_family, "count")) "neg_binomial" else plan$inferred_family
  if (!is.null(baseline_probability)) {
    baseline_probability <- .bm_scalar_numeric(baseline_probability, "baseline_probability", lower = 0, strict = FALSE)
    if (baseline_probability > 1) .bm_abort("'baseline_probability' must be between 0 and 1.")
  }
  if (!family %in% c("gaussian", "bernoulli", "poisson", "neg_binomial")) {
    .bm_abort("Automatic advice currently supports gaussian, bernoulli, poisson, and neg_binomial models.")
  }

  # Construct an outcome vector surrogate from summary information only for defaults.
  if (identical(family, "gaussian")) {
    mean_y <- plan$outcome_summary$mean
    sd_y <- plan$outcome_summary$sd
    if (!is.finite(sd_y) || sd_y <= 0) sd_y <- 1
    # Two points at +/- sd/sqrt(2) have sample SD equal to sd_y.
    y_proxy <- c(mean_y - sd_y / sqrt(2), mean_y + sd_y / sqrt(2))
  } else if (identical(family, "bernoulli")) {
    p <- baseline_probability %||% plan$outcome_summary$mean
    p <- pmin(pmax(p, 1e-6), 1 - 1e-6)
    n_zero <- as.integer(round(1000 * (1 - p)))
    y_proxy <- c(rep(0, n_zero), rep(1, 1000 - n_zero))
  } else {
    rate <- max(plan$outcome_summary$mean %||% 1, 1e-4)
    y_proxy <- c(0, max(1, round(rate * 2)))
  }

  priors <- .bm_default_prior_set(family, y_proxy, has_group = !is.null(plan$group), strength = strength)
  effect_scale <- switch(expected_effect, small = 0.5, moderate = 1, large = 2, unknown = 1)
  if (!is.null(priors$slopes)) {
    if (identical(family, "gaussian")) {
      priors$slopes$scale <- max(stats::sd(y_proxy), 1e-6) * effect_scale * .bm_prior_strength_scale(strength)
    } else {
      priors$slopes$scale <- effect_scale * .bm_prior_strength_scale(strength)
    }
  }

  questions <- c(
    "What range of outcomes or effect sizes would be scientifically implausible before observing these data?",
    "Are continuous predictors expressed on interpretable scales or intentionally standardized?",
    "Does external evidence provide a baseline risk/rate, a plausible effect range, or an upper bound?",
    "Should the reported conclusion remain stable under conservative, moderate, and wide prior variants?"
  )
  if (identical(family, "bernoulli") && is.null(baseline_probability)) {
    questions <- c("For a pre-data binary prior, supply baseline_probability from external evidence rather than using the observed event proportion.", questions)
  }

  alternatives <- list(
    conservative = .bm_default_prior_set(family, y_proxy, has_group = !is.null(plan$group), strength = "conservative"),
    moderate = .bm_default_prior_set(family, y_proxy, has_group = !is.null(plan$group), strength = "moderate"),
    wide = .bm_default_prior_set(family, y_proxy, has_group = !is.null(plan$group), strength = "wide")
  )

  structure(list(
    created_at = .bm_now(),
    plan_hash = .bm_hash_object(plan),
    family = family,
    strength = strength,
    expected_effect = expected_effect,
    priors = priors,
    alternatives = alternatives,
    questions = questions,
    caveat = "These are explicit starting candidates, not universal defaults or automatically justified priors. Approve or replace each prior using subject-matter knowledge and prior predictive simulation."
  ), class = c("bayes_mentor_prior_advice", "list"))
}

#' @export
print.bayes_mentor_prior_advice <- function(x, ...) {
  cat("BayesMentor prior advice\n")
  cat("  Family: ", x$family, "\n", sep = "")
  cat("  Strength: ", x$strength, "\n", sep = "")
  cat("  Expected effect: ", x$expected_effect, "\n", sep = "")
  print(x$priors)
  cat("  Important: ", x$caveat, "\n", sep = "")
  invisible(x)
}

.bm_prior_sample <- function(prior, n) {
  if (is.null(prior)) .bm_abort("A prior is required for prior predictive simulation.")
  switch(prior$distribution,
    normal = stats::rnorm(n, prior$location, prior$scale),
    student_t = prior$location + prior$scale * stats::rt(n, df = prior$df),
    exponential = stats::rexp(n, rate = prior$rate),
    gamma = stats::rgamma(n, shape = prior$shape, rate = prior$rate),
    cauchy = prior$location + prior$scale * stats::rcauchy(n),
    beta = stats::rbeta(n, shape1 = prior$shape, shape2 = prior$rate),
    .bm_abort("Unsupported prior distribution: ", prior$distribution)
  )
}

.bm_prior_to_stan <- function(prior, target) {
  if (is.null(prior)) return(character())
  switch(prior$distribution,
    normal = paste0(target, " ~ normal(", .bm_format_number(prior$location), ", ", .bm_format_number(prior$scale), ");"),
    student_t = paste0(target, " ~ student_t(", .bm_format_number(prior$df), ", ", .bm_format_number(prior$location), ", ", .bm_format_number(prior$scale), ");"),
    exponential = paste0(target, " ~ exponential(", .bm_format_number(prior$rate), ");"),
    gamma = paste0(target, " ~ gamma(", .bm_format_number(prior$shape), ", ", .bm_format_number(prior$rate), ");"),
    cauchy = paste0(target, " ~ cauchy(", .bm_format_number(prior$location), ", ", .bm_format_number(prior$scale), ");"),
    .bm_abort("Prior distribution '", prior$distribution, "' cannot be translated to the current Stan template.")
  )
}
