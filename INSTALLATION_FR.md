# Installation de BayesMentor

## Installation depuis GitHub

```r
install.packages("remotes")
remotes::install_github("QuentinLamboley/BayesMentor")
library(BayesMentor)
```

## Installer le moteur recommandé : CmdStanR + CmdStan

```r
install.packages("cmdstanr", repos = c("https://stan-dev.r-universe.dev", getOption("repos")))
cmdstanr::install_cmdstan()
```

Vérification :

```r
BayesMentor::bayes_backend_status()
```

## Installation optionnelle de JAGS et NIMBLE

```r
install.packages(c("rjags", "nimble"))
```

`rjags` requiert l’installation système de JAGS avant l’installation du package R. NIMBLE peut nécessiter un compilateur C++ fonctionnel selon la plateforme.

## Contrôle de qualité avant usage scientifique

```r
install.packages(c("devtools", "testthat", "rcmdcheck"))
devtools::check()
```

Puis effectuer au minimum :

1. une simulation prédictive a priori ;
2. un contrôle des diagnostics ;
3. un contrôle prédictif a posteriori / une validation externe adaptée ;
4. une analyse de sensibilité aux priors et aux choix de structure importants.
