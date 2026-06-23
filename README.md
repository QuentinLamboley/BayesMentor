# BayesMentor

> **Guided Bayesian modelling for researchers — explicit priors, transparent engines, reproducible decisions.**

[![R-CMD-check](https://github.com/QuentinLamboley/BayesMentor/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/QuentinLamboley/BayesMentor/actions/workflows/R-CMD-check.yaml)
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](LICENSE)

**BayesMentor** is a local-first R package for rigorous Bayesian workflows. It helps researchers move from data and a scientific question to an auditable modelling plan, explicit prior candidates, prior predictive checks, transparent code, computational diagnostics, sensitivity analyses, and a report that can accompany a manuscript or reproducibility archive.

It is deliberately **not** a black box and does **not** silently change priors, likelihoods, or sampling settings. BayesMentor is an orchestration layer above robust inference engines: it provides executable templates through CmdStanR and bridges for fully custom Stan, JAGS, and NIMBLE models.

## Why BayesMentor?

| Research need | BayesMentor response |
|---|---|
| I know my scientific question but not the right Bayesian workflow | `bayes_plan()` maps outcome type, structure, missingness, correlation alerts, likely likelihoods, and the next defensible steps. |
| I need help formulating a prior, not a hidden “default” | `bayes_prior_advice()` proposes visible candidates, asks the relevant elicitation questions, and creates sensitivity variants. |
| I need to know whether priors imply absurd data | `bayes_prior_predictive()` simulates the outcome before posterior fitting. |
| I need a conventional model fast | `bayes_model()` generates fully inspectable Stan programs for Gaussian, Bernoulli, Poisson, negative-binomial, and random-intercept models. |
| My model is much more complex | `bayes_custom()` records and runs explicit Stan, JAGS, or NIMBLE code without forcing a simplified abstraction. |
| I need to diagnose sampling, not just obtain a p-value analogue | `bayes_diagnose()` and `bayes_refine()` turn computational warnings into documented, non-automatic recommendations. |
| I need a trail for a paper, reviewers, or future me | `bayes_model_card()`, `bayes_report()`, and `bayes_export_manifest()` preserve the statistical and computational contract. |

## Design principles

- **Scientific control remains with the researcher.** A recommendation is never a silent choice.
- **Priors are treated as models.** They are declared, simulated, challenged, and sensitivity-tested.
- **No forced lock-in.** Standard templates target CmdStanR; advanced models keep native Stan/JAGS/NIMBLE code.
- **Reproducible by default.** Data hashes, model source, settings, diagnostics, session details, and manifests are retained.
- **Research-grade safeguards.** Computational convergence is separated from predictive adequacy and scientific plausibility.

## Installation

### Development version from GitHub

```r
install.packages("remotes")
remotes::install_github("QuentinLamboley/BayesMentor")
library(BayesMentor)
```

### Core package only

The planning, prior elicitation, prior predictive simulation, Stan-code generation, and report utilities run with the package imports. Fitting requires one of the optional engines.

```r
# Recommended default engine
install.packages("cmdstanr", repos = c("https://stan-dev.r-universe.dev", getOption("repos")))
cmdstanr::install_cmdstan()

# Optional custom-model engines
install.packages(c("rjags", "nimble"))
```

## Five-minute scientific workflow

```r
library(BayesMentor)

# Example: binary tick exposure outcome with a site-level random intercept
set.seed(42)
d <- data.frame(
  exposed = rbinom(120, 1, 0.30),
  vegetation = rnorm(120),
  temperature = rnorm(120, 12, 3),
  site = factor(sample(paste0("site_", 1:12), 120, TRUE))
)

# 1. Explore the modelling decision, not merely the syntax
plan <- bayes_plan(
  data = d,
  outcome = "exposed",
  predictors = c("vegetation", "temperature"),
  group = "site",
  goal = "explanation"
)
print(plan)

# 2. Obtain explicit candidates, then challenge them scientifically
advice <- bayes_prior_advice(
  plan,
  expected_effect = "small",
  baseline_probability = 0.25
)
print(advice)

# 3. Define the model and simulate implications before using the data likelihood
model <- bayes_model(
  exposed ~ vegetation + temperature,
  data = d,
  family = "bernoulli",
  group = "site",
  priors = advice,
  name = "tick-exposure-site-model"
)

prior_check <- bayes_prior_predictive(model, draws = 1000)
print(prior_check)
bayes_plot_prior_predictive(prior_check)

# 4. Inspect the exact Stan code that will be compiled
cat(bayes_stan_code(model))

# 5. Fit only after priors are judged plausible
fit <- bayes_fit(model, chains = 4, iter_warmup = 1000, iter_sampling = 1000)

# 6. Diagnose, improve transparently, and archive the decision trail
bayes_diagnose(fit)
bayes_refine(fit)
bayes_report(fit)
bayes_export_manifest(fit)
```

## Current executable templates

| Template | Likelihood | Hierarchical support | Engine |
|---|---|---:|---|
| Linear regression | Gaussian | Random intercept | CmdStanR |
| Binary regression | Bernoulli-logit | Random intercept | CmdStanR |
| Count regression | Poisson-log | Random intercept | CmdStanR |
| Overdispersed count regression | Negative-binomial-log | Random intercept | CmdStanR |

The template layer is intentionally narrow and inspectable. The advanced layer is intentionally open-ended:

```r
# Any valid Stan program, including spatial, occupancy, HMM, joint, missing-data,
# state-space, survival, measurement-error, mixture, or bespoke likelihood models.
custom <- bayes_custom(
  code = your_stan_program,
  data = your_stan_data,
  backend = "cmdstanr",
  name = "my-advanced-model",
  notes = "Model rationale and pre-specified estimand"
)
fit <- bayes_fit(custom)
```

JAGS and NIMBLE models are supported through `bayes_custom()` with their native syntax or code objects. BayesMentor preserves the model source and records the run; it does not pretend that a thin wrapper makes every advanced model automatically safe.

## Priors: what BayesMentor does and does not do

`bayes_prior_advice()` uses outcome scale, link scale, standardization status, and declared effect expectations to construct **starting candidates**. It also returns conservative/moderate/wide variants for sensitivity analysis.

It does **not** claim that a generic prior is objectively correct. Before fitting:

1. state what values would have been implausible before seeing the data;
2. use external evidence where it exists;
3. run `bayes_prior_predictive()`;
4. retain the approved priors and alternatives in the model card.

## Complex workflows

BayesMentor has been designed around workflows frequently required in epidemiology, ecology, veterinary medicine, public health, and quantitative biology:

- multi-level and partial-pooling models;
- overdispersed / zero-heavy counts;
- spatial and spatio-temporal structures via custom Stan or NIMBLE;
- occupancy, detection, state-space, HMM, measurement-error, causal, joint, and survival models via custom engine programs;
- prior sensitivity, posterior predictive checks, PSIS-LOO, and model comparisons;
- reproducibility reports for peer review, appendices, supplements, or data-management plans.

## Diagnostics are not a checkbox

For CmdStanR fits, BayesMentor captures R-hat, bulk ESS, divergences, maximum-treedepth hits, and E-BFMI where supplied by the engine. `bayes_refine()` separates **computational actions** from **scientific actions** and never changes the model automatically.

A model with no computational alert is not automatically well specified. Convergence, posterior predictive adequacy, calibration, external validation, domain plausibility, and sensitivity to prior/model assumptions are different questions.

## Reproducibility outputs

```r
bayes_model_card(model)                 # Markdown lines; easy to commit or include in a supplement
bayes_report(fit)                       # Full Markdown report in fit artifact directory
bayes_export_manifest(fit)              # JSON computational manifest
bayes_prior_sensitivity(model, advice$alternatives)
bayes_compare(baseline = fit_a, rich = fit_b)  # PSIS-LOO, when applicable
```

## Scope and roadmap

Version **0.1.0** is an operational foundation, not a claim to replace Stan, JAGS, or NIMBLE. Its value is a guided, transparent, reproducible layer that makes sophisticated engines easier to use correctly and keeps escape hatches open for expert models.

Planned next milestones include a Shiny/RStudio workflow companion, validated domain templates, spatial adjacency and Gaussian-process helpers, missing-data utilities, simulation-based calibration, richer posterior predictive diagnostics, Quarto reporting, and engine plugins.

See [ROADMAP.md](ROADMAP.md) and [CONTRIBUTING.md](CONTRIBUTING.md).

## Citation

Please cite the package release and the inference engine actually used. A `CITATION.cff` file is included for GitHub citation support.

## License

MIT. See [LICENSE](LICENSE).
