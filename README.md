# Tourisme en Tunisie : évolution et saisonnalité (2018–2025)

## Présentation du projet

Ce projet porte sur l'analyse exploratoire des données du tourisme en Tunisie sur la période 2018–2025. Il vise à étudier l'évolution des recettes liées au tourisme, à identifier les variations annuelles et à analyser la saisonnalité touristique.

## Problématique

Dans quelle mesure les recettes touristiques en Tunisie ont-elles évolué entre 2018 et 2025, et quelles relations peut-on observer entre cette évolution, la saisonnalité touristique et la croissance économique ?

## Objectifs

- Étudier l'évolution annuelle des recettes liées au tourisme.
- Identifier les périodes de hausse et de baisse.
- Analyser les variations saisonnières des recettes.
- Explorer la relation entre les recettes touristiques et la croissance du PIB.
- Présenter les résultats à travers des visualisations.

## Sources des données

Les données proviennent de sources institutionnelles :

- **Banque Centrale de Tunisie (BCT)** : données relatives aux services liés au tourisme.
- **Ministère du Tourisme** : données mensuelles sur les recettes touristiques.
- **Banque mondiale** : indicateur de croissance annuelle du PIB (NY.GDP.MKTP.KD.ZG).

Les recettes sont exprimées en millions de dinars tunisiens (MDT).

## Méthodologie

Le travail a été réalisé avec **R et RStudio**, en suivant les étapes suivantes :

1. Collecte et récupération des données.
2. Nettoyage et préparation des données.
3. Vérification de la qualité des données.
4. Analyse statistique descriptive.
5. Analyse des variations annuelles.
6. Étude de la saisonnalité.
7. Analyse de corrélation entre les recettes touristiques et la croissance du PIB.
8. Création de graphiques et interprétation des résultats.

## Principaux résultats

- Les recettes liées au tourisme ont fortement diminué en 2020.
- Une reprise importante est observée à partir de 2021.
- L'année 2022 présente une forte progression annuelle.
- Le mois d'août affiche la moyenne mensuelle la plus élevée dans les données étudiées.
- La corrélation de Pearson entre les recettes touristiques et la croissance du PIB est d'environ **0,372**. Cette relation n'est pas statistiquement significative au seuil de 5 %.

**Attention :** l'analyse de corrélation porte sur seulement huit observations annuelles. Elle ne permet pas de conclure à une relation de causalité.

## Organisation du dépôt

```text
tourisme-tunisie-2018-2025/
│
├── data/          # Données et sources
├── scripts/       # Scripts R
├── graphiques/    # Visualisations
├── resultats/     # Résultats exportés
├── poster/        # Poster scientifique PDF
│
└── README.md      # Présentation du projet
```

## Exécution du projet

1. Télécharger ou cloner le dépôt GitHub.
2. Ouvrir le projet dans RStudio.
3. Installer le package nécessaire :

```r
install.packages("tidyverse")
```

4. Exécuter les scripts dans l'ordre :

```r
source("scripts/01_recuperation_donnees.R")
source("scripts/02_analyse.R")
```

Les fichiers de résultats sont enregistrés dans le dossier `resultats/` et les graphiques dans `graphiques/`.

## Outils utilisés

- R
- RStudio
- Tidyverse
- GitHub
- LaTeX / Overleaf

## Livrable

Le poster scientifique présentant la démarche, les résultats et les conclusions est disponible dans le dossier `poster/`.
