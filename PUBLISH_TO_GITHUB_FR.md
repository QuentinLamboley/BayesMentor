# Publier BayesMentor sur GitHub

## 1. Créer le dépôt

1. Ouvre `https://github.com/QuentinLamboley`.
2. Clique sur **New repository**.
3. Nom du dépôt : **BayesMentor**.
4. Mets-le en public ou privé selon ton choix.
5. Ne coche pas l’ajout automatique d’un README, d’une licence ou d’un `.gitignore` : ils sont déjà fournis.
6. Crée le dépôt.

## 2. Déposer les fichiers

Décompresse `BayesMentor_GitHub_v0.1.0.zip`.

Dépose **le contenu du dossier** `BayesMentor_GitHub_v0.1.0` à la racine du dépôt, de manière à avoir directement :

```text
BayesMentor/
├── DESCRIPTION
├── NAMESPACE
├── R/
├── man/
├── tests/
├── vignettes/
├── .github/
├── README.md
└── CITATION.cff
```

Ne dépose pas le dossier parent supplémentaire dans le dépôt.

## 3. Premier commit

Depuis l’interface GitHub : **Add file → Upload files**, sélectionne tout le contenu, puis crée le commit `Initial public release: BayesMentor v0.1.0`.

Ou depuis Git :

```bash
git init
git add .
git commit -m "Initial public release: BayesMentor v0.1.0"
git branch -M main
git remote add origin https://github.com/QuentinLamboley/BayesMentor.git
git push -u origin main
```

## 4. Vérifier l’intégration continue

Ouvre l’onglet **Actions**. Le workflow `R-CMD-check` teste le package sur Ubuntu, Windows et macOS avec les composants de base. Les backends CmdStanR/JAGS/NIMBLE sont volontairement optionnels afin que le dépôt reste testable sans dépendances système lourdes.

## 5. Installer depuis GitHub

```r
install.packages("remotes")
remotes::install_github("QuentinLamboley/BayesMentor")
```

## 6. Créer une release v0.1.0

Après validation des Actions :

1. Va dans **Releases → Draft a new release**.
2. Crée le tag `v0.1.0`.
3. Titre : `BayesMentor 0.1.0`.
4. Copie les éléments de `NEWS.md` dans les notes de version.
5. Publie. Le workflow `Release source package` construit et joint automatiquement une archive source `BayesMentor_*.tar.gz` à la release.

## 7. Avant toute diffusion scientifique

- Installer et tester CmdStanR + CmdStan sur Windows et Linux.
- Lancer `devtools::check()` localement.
- Vérifier un modèle de chaque famille sur données simulées.
- Tester les exemples JAGS et NIMBLE sur une machine qui possède leurs dépendances.
- Ne pas présenter v0.1.0 comme un remplacement de Stan, JAGS ou NIMBLE : c’est une couche guidée, transparente et reproductible au-dessus de ces moteurs.
