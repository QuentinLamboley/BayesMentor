# BayesMentor — guide français

**BayesMentor** est un package R d’accompagnement pour une démarche bayésienne transparente : plan de modèle, candidats de priors explicites, simulation prédictive a priori, génération de code Stan lisible, diagnostic de convergence, analyses de sensibilité et rapport de reproductibilité.

Il ne choisit jamais silencieusement un prior, une vraisemblance ou un réglage d’échantillonnage. Le chercheur garde le contrôle scientifique.

## Installation

```r
install.packages("remotes")
remotes::install_github("QuentinLamboley/BayesMentor")
library(BayesMentor)
```

Pour les modèles guidés, installer CmdStanR et CmdStan :

```r
install.packages("cmdstanr", repos = c("https://stan-dev.r-universe.dev", getOption("repos")))
cmdstanr::install_cmdstan()
```

## Démarrage

```r
plan <- bayes_plan(donnees, outcome = "cas", predictors = c("age", "exposition"), group = "site")
advice <- bayes_prior_advice(plan, expected_effect = "small")
model <- bayes_model(cas ~ age + exposition, data = donnees, group = "site", priors = advice)
prior_check <- bayes_prior_predictive(model)
fit <- bayes_fit(model)
bayes_diagnose(fit)
bayes_report(fit)
```

## Ce que couvre v0.1.0

- modèles gaussiens, Bernoulli, Poisson et binomial négatif ;
- intercept aléatoire non centré ;
- génération de code Stan auditable ;
- modèles libres Stan, JAGS et NIMBLE avec `bayes_custom()` ;
- aide aux priors et simulations a priori ;
- diagnostics, LOO, sensibilité aux priors, rapport Markdown et manifeste JSON.

Pour les modèles plus complexes (spatiaux, spatio-temporels, détection/occupation, HMM, survie, données manquantes, erreurs de mesure, modèles joints…), BayesMentor ne simplifie pas artificiellement le problème : il permet d’employer du code Stan/JAGS/NIMBLE explicite tout en conservant les outils de traçabilité et de rapport.
