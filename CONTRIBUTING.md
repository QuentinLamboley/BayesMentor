# Contributing to BayesMentor

Thank you for helping make Bayesian practice more transparent and reproducible.

## Core expectations

1. Preserve explicit model source and user control.
2. Never introduce a silent change to a prior, likelihood, transform, seed, or inference setting.
3. Add tests for new code and a worked example for new model templates.
4. Distinguish computational convergence from scientific validity.
5. State uncertainty and limitations in user-facing messages.

## Development setup

```r
install.packages(c("devtools", "testthat", "roxygen2"))
devtools::load_all()
devtools::test()
devtools::check()
```

Optional engine checks should be skipped gracefully when CmdStanR, JAGS, or NIMBLE are unavailable.

## Pull requests

- Keep one scientific or technical concern per pull request where possible.
- Explain the statistical target, assumptions, and expected failure modes.
- Include a prior predictive check for each new high-level template.
- Do not expose user data, credentials, or private paths in examples or test fixtures.
