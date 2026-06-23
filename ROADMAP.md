# BayesMentor roadmap

## v0.2 — Workflow depth

- Simulation-based calibration helpers.
- Structured posterior predictive checks and `bayesplot` adapters.
- Quarto report templates.
- Prior elicitation from quantiles, odds ratios, risk ratios, and expert ranges.
- Model registry and project-level artifact index.

## v0.3 — Advanced research templates

- Random slopes, crossed effects, ordinal/multinomial outcomes, hurdle/zero-inflated count models.
- Survival, longitudinal, and measurement-error templates.
- Missing-data formulation helpers that generate explicit joint models.
- Validated spatial adjacency / CAR / BYM2 and Gaussian-process construction helpers.

## v0.4 — Extensible engine ecosystem

- Plugin API for external engines and custom diagnostics.
- NIMBLE sampler configuration recipes and multi-chain diagnostics.
- JAGS code linting and monitoring helpers.
- Compute profiles for local workstations, clusters, and reproducible containers.

## Governance principle

New convenience features must improve transparency, preserve native model access, and never turn inferential recommendations into hidden automatic decisions.
