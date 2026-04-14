# Bitcoin sous contrainte macro : ACP, corrélations et régimes de marché

Analyse statistique des déterminants macrofinanciers du Bitcoin sur la période 2010–2025.
Le projet étudie trois canaux d'influence : politique monétaire/liquidité, stress financier, et inflation.

---

## Structure du projet

```
crypto-analysis/
├── data/
│   ├── BTC.csv # Prix journaliers Bitcoin (Kaggle, 2010–2025)
│   ├── FEDFUNDS.csv # Taux directeur de la Fed (FRED)
│   ├── FSI.csv  # Financial Stress Index – St. Louis Fed (STLFSI4)
│   ├── VIXCLS.csv # Indice de volatilité VIX (CBOE)
│   ├── M2SL.csv # Masse monétaire M2 (FRED)
│   ├── inflation.csv # Inflation annuelle
│   ├── or.csv # Prix de l'or
│   └── exports_csv/ # CSV exportés pour les graphiques du rapport
├── scripts/
│   ├── 00-pretraitement.R # Chargement, nettoyage, harmonisation à la fréquence mensuelle
│   ├── 01-univariee.R  # Analyse univariée de chaque série
│   ├── 02-bivariee.R   # Corrélations, régressions simples, analyse par régimes
│   └── 03-multivariee.R  # ACP globale et par sous-périodes
└── Oscar Li - Les cryptomonnaies - Synthèse.pdf
```

---

## Méthodologie

**Prétraitement**
Toutes les séries sont harmonisées à la fréquence mensuelle. Les actifs financiers (BTC, S&P 500, or) sont transformés en rendements logarithmiques (log Pt/Pt−1). Les variables macro utilisent des transformations adaptées : variation du taux directeur, croissance logarithmique de M2. La volatilité du Bitcoin est calculée comme l'écart-type des rendements journaliers au sein de chaque mois.

**Analyse bivariée**
Corrélations de Pearson et régressions MCO entre le Bitcoin et chaque facteur macrofinancier. Construction de régimes qualitatifs (phases de resserrement/détente monétaire, stress élevé/faible) pour des analyses par boxplots et corrélations conditionnelles.

**Analyse multivariée (ACP)**
ACP sur variables centrées-réduites. Analyse des valeurs propres, charges factorielles, contributions et cos². L'ACP est répétée sur trois sous-périodes distinctes pour évaluer la stabilité des structures factorielles :
- 2018–2019 : resserrement monétaire
- 2020–2021 : QE massif (COVID)
- 2023–2024 : taux élevés / anticipations de pivot

---

## Données sources

| Variable | Source | Fréquence brute |
|---|---|---|
| Bitcoin (OHLCV) | Kaggle | Journalière |
| Fed Funds Rate | FRED | Mensuelle |
| Financial Stress Index | FRED (STLFSI4) | Hebdomadaire |
| VIX | CBOE via FRED | Journalière |
| M2 | FRED | Mensuelle |
| Inflation | — | Annuelle |
| Or | — | Journalière |

---

## Reproductibilité

**Prérequis R :** `dplyr`, `tidyverse`, `ggplot2`, `lubridate`, `FactoMineR`, `factoextra`, `quantmod`

```r
install.packages(c("dplyr", "tidyverse", "ggplot2", "lubridate",
                   "FactoMineR", "factoextra", "quantmod"))
```

Exécuter les scripts dans l'ordre depuis la racine du projet :

```r
source("scripts/00-pretraitement.R")
source("scripts/01-univariee.R")
source("scripts/02-bivariee.R")
source("scripts/03-multivariee.R")
```

---

## Auteur

Oscar Li 
