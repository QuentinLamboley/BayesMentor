\name{BayesMentor}
\alias{BayesMentor}
\alias{bayes_assist}
\alias{bayes_backend_status}
\alias{bayes_compare}
\alias{bayes_custom}
\alias{bayes_diagnose}
\alias{bayes_draws}
\alias{bayes_export_manifest}
\alias{bayes_fit}
\alias{bayes_loo}
\alias{bayes_model}
\alias{bayes_model_card}
\alias{bayes_plan}
\alias{bayes_plot_prior_predictive}
\alias{bayes_prior}
\alias{bayes_prior_advice}
\alias{bayes_prior_predictive}
\alias{bayes_prior_sensitivity}
\alias{bayes_prior_set}
\alias{bayes_refine}
\alias{bayes_report}
\alias{bayes_stan_code}
\alias{bayes_stan_data}
\alias{bayes_validate_prior}
\title{BayesMentor: guided and reproducible Bayesian workflows}
\description{
BayesMentor provides a transparent workflow layer for Bayesian modelling in R. It plans common research models, produces auditable Stan source for supported templates, supports custom Stan/JAGS/NIMBLE programs, records explicit priors, runs prior predictive checks, diagnoses computation, and writes reproducibility reports.
}
\usage{
bayes_plan(data, outcome, predictors = NULL, group = NULL, time = NULL, spatial = NULL, goal = c("explanation", "prediction", "causal", "description"))
bayes_prior(distribution = c("normal", "student_t", "exponential", "gamma", "cauchy", "beta"), ...)
bayes_prior_set(intercept = NULL, slopes = NULL, sigma = NULL, group_sd = NULL, dispersion = NULL)
bayes_prior_advice(plan, family = NULL, strength = c("moderate", "conservative", "wide"), baseline_probability = NULL, expected_effect = c("unknown", "small", "moderate", "large"))
bayes_model(formula, data, family = c("auto", "gaussian", "bernoulli", "poisson", "neg_binomial"), group = NULL, priors = NULL, backend = c("auto", "cmdstanr"), standardize = TRUE, name = "bayesmentor-model")
bayes_custom(code, data = list(), backend = c("cmdstanr", "rjags", "nimble"), parameters = NULL, constants = list(), inits = NULL, name = "bayesmentor-custom", notes = NULL)
bayes_fit(model, backend = c("auto", "cmdstanr", "rjags", "nimble"), ...)
bayes_prior_predictive(model, draws = 1000, seed = 1234, include_random_effects = TRUE)
bayes_diagnose(fit)
bayes_refine(fit, diagnostics = NULL)
bayes_report(fit, path = file.path(fit$artifact_dir, "bayesmentor-report.md"), include_code = TRUE)
bayes_export_manifest(fit, path = file.path(fit$artifact_dir, "bayesmentor-manifest.json"))
}
\arguments{
  \item{data}{A data frame for planning or model construction, or a named list for custom engines.}
  \item{outcome}{Outcome column name.}
  \item{predictors}{Optional predictor column names.}
  \item{group}{Optional grouping column for a random intercept.}
  \item{time, spatial}{Optional temporal or spatial structure descriptors used during planning.}
  \item{goal}{Scientific inferential goal.}
  \item{formula}{Two-sided model formula for an executable template.}
  \item{family}{Likelihood family or an explicit family selected for prior advice.}
  \item{priors}{A declared prior set or prior-advice result.}
  \item{backend}{Inference engine.}
  \item{code}{Native Stan/JAGS source or a NIMBLE code object.}
  \item{parameters}{Names of parameters to monitor in custom engines.}
  \item{constants, inits}{Constants and initial values for a custom model.}
  \item{model, fit}{BayesMentor model or fitted-model objects.}
  \item{draws, seed}{Number of predictive draws and random-number seed.}
  \item{path}{Output path for reports or manifests.}
  \item{...}{Additional documented arguments for the relevant helper.}
}

\details{
Version 0.1.0 includes executable CmdStanR templates for Gaussian, Bernoulli, Poisson, negative-binomial, and random-intercept models. Advanced likelihoods, spatial structures, missing-data models, state-space models, and custom samplers are supported through explicit Stan, JAGS, or NIMBLE programs. BayesMentor does not claim that generic priors are universally valid and does not change a model automatically.
}
\value{Functions return documented BayesMentor S3 objects, backend-native fitted objects, diagnostics, reports, or paths as appropriate.}
\examples{
set.seed(1)
d <- data.frame(y = rnorm(30), x = rnorm(30), site = gl(3, 10))
p <- bayes_plan(d, "y", c("x"), group = "site")
a <- bayes_prior_advice(p)
m <- bayes_model(y ~ x, d, group = "site", priors = a)
pp <- bayes_prior_predictive(m, draws = 100)
}
\author{Quentin Lamboley}
