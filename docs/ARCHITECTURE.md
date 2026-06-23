# BayesMentor architecture

## Layer 1 — Scientific planning

`bayes_plan()` inspects the data while leaving likelihood selection visible. It reports outcome structure, candidate likelihoods, missingness, high predictor correlations, and a backend recommendation.

## Layer 2 — Prior transparency

`bayes_prior()` and `bayes_prior_set()` make every prior inspectable. `bayes_prior_advice()` creates candidates, not decisions. `bayes_prior_predictive()` tests implications before the likelihood is used.

## Layer 3 — Open model source

Template models generate plain Stan. Advanced models retain native Stan, JAGS, or NIMBLE source/code objects through `bayes_custom()`.

## Layer 4 — Inference adapters

- CmdStanR is the default template execution path.
- rjags is supported for custom BUGS/JAGS source.
- NIMBLE is supported for native `nimbleCode()` objects and explicit monitors.

## Layer 5 — Diagnostics and audit

A fit retains source, data hash, settings, engine outputs, diagnostic summaries, Markdown report, and JSON manifest. The report is not a substitute for an analysis protocol or data archive.
