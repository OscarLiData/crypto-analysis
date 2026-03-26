# ============================================================
# Oscar LI - LES CRYPTOMONNAIES
# Dernière maj : 29 novembre 2025
# ============================================================

## SOMMAIRE
# 0. Chargement des packages
# 1. Prétraitement des données
#   1.1 Chargement des jeux de données
#   1.2 BTC au mois
#   1.3 FED mensuel
#   1.4 Fusion BTC
# 2. Analyse univariée
#   2.1 Bitcoin
#   2.2 Taux directeurs (FEDFUNDS)
#   2.3 Stress financier (FSI)
#   2.4 Marché actions (S&P 500)
#   2.5 Dollar (DTWEXBGS)
# 3. Analyse bivariée
#   3.1 Construction des dataframes bivariés
#   3.2 Corrélations (BTC vs facteurs)
#   3.3 Tests de corrélation (p-value)
#   3.4 Régressions linéaires simples
#   3.5 Graphiques
#   3.6 Variables qualitatives
#   3.7 BTC vs régimes (boxplots)
#   3.8 Régime FED vs phase actions
#   3.9 Corrélations par cycles
#   3.10 Focus stress : FSI/VIX vs volatilité BTC
# 4. Analyse multivariée
#   4.1 ACP globale
#   4.2 ACP par sous-périodes
#   4.3 Comparaison des contributions
# 5. Exports CSV (graphiques du compte-rendu)


## CHARGEMENT DES PACKAGES
library(dplyr)
library(ggplot2)
library(FactoMineR)
library(factoextra)
library(tidyverse)
library(lubridate)
# Je charge les libs principales : manipulation (dplyr/tidyverse), plots (ggplot2),
# ACP (FactoMineR/factoextra) et gestion des dates (lubridate).


## SOMMAIRE
# 0. Chargement des packages
# 1. Prétraitement des données
#   1.1 Chargement des jeux de données
#   1.2 BTC au mois
#   1.3 FED mensuel
#   1.4 Fusion BTC
# 2. Analyse univariée
#   2.1 Bitcoin
#   2.2 Taux directeurs (FEDFUNDS)
#   2.3 Stress financier (FSI)
#   2.4 Marché actions (S&P 500)
#   2.5 Dollar (DTWEXBGS)
# 3. Analyse bivariée
#   3.1 Construction des dataframes bivariés
#   3.2 Corrélations (BTC vs facteurs)
#   3.3 Tests de corrélation (p-value)
#   3.4 Régressions linéaires simples
#   3.5 Graphiques 
#   3.6 Variables qualitatives 
#   3.7 BTC vs régimes (boxplots)
#   3.8 Régime FED vs phase actions 
#   3.9 Corrélations par cycles
#   3.10 Focus stress : FSI/VIX vs volatilité BTC 
# 4. Analyse multivariée
#   4.1 ACP globale
#   4.2 ACP par sous-périodes
#   4.3 Comparaison des contributions
# 5. Exports CSV (graphiques du compte-rendu)

#--------------------------------
# 0. PRÉTRAITEMENT DES DONNÉES 
#--------------------------------

library(dplyr)
library(tidyr)
library(lubridate)
library(quantmod)
# Deuxième bloc de packages : ici c’est surtout pour le prétraitement (tidyr) et
# la récupération de séries financières (quantmod). (Oui il y a des doublons, mais ça ne gêne pas.)

# ============================================================
# 1. CHARGEMENT DES DONNÉES
# ============================================================

# Toutes les variable sont quantitatives continues
# Je pars sur l’idée que tout est numérique (prix, indices, taux, agrégats) avant de créer des variables
# qualitatives plus tard (régimes, phases, etc.).

# -BTC Kaggle
btc <- read.csv("~/Desktop/PROJET_CRYPTO/data/BTC.csv")
btc$date <- as.Date(btc$date)
# Bitcoin : données journalières.
# Je convertis la date tout de suite pour pouvoir regrouper au mois et faire les jointures.

# - Or Kaggle
or <- read.csv("~/Desktop/PROJET_CRYPTO/data/or.csv")
or$date <- as.Date(or$Date)
# Or : même logique, conversion de la date.
# L’objectif sera surtout de comparer (au moins en descriptif) avec BTC.

# FEDFUNDS fred
fed <- read.csv("~/Desktop/PROJET_CRYPTO/data/FEDFUNDS.csv")
fed <- fed %>% rename(date = observation_date)
fed$date <- as.Date(fed$date)
# FEDFUNDS : taux directeur.
# Je renomme observation_date en date pour homogénéiser toutes les séries.

# VIX fred
vix <- read.csv("~/Desktop/PROJET_CRYPTO/data/VIXCLS.csv")
vix <- vix %>% rename(date = observation_date)
vix$date <- as.Date(vix$date)
# VIX : proxy de stress court terme (volatilité anticipée du S&P500).

# FSI fred
fsi <- read.csv("~/Desktop/PROJET_CRYPTO/data/FSI.csv")
fsi <- fsi %>% rename(date = observation_date)
fsi$date <- as.Date(fsi$date)
fsi <- fsi %>% rename(FSI = STLFSI4)
# FSI : stress financier "macro".
# Dans mes résultats précédents, la moyenne est négative mais il y a des pics extrêmes (queue à droite).

# Inflation fred 
inflation <- read.csv("~/Desktop/PROJET_CRYPTO/data/inflation.csv")
inflation <- inflation %>% rename(date = observation_date)
inflation$date <- as.Date(inflation$date)
inflation <- inflation %>% rename(taux_inflation = FPCPITOTLZGUSA)
# Inflation : taux annuel (2011–2024).
# Je garde surtout pour analyses descriptives et/ou découpage en sous-périodes.

# S&P500
GSPC <- getSymbols("^GSPC", src = "yahoo", from = "2000-01-01", auto.assign = FALSE)
# S&P 500 : proxy d’appétit pour le risque.
# Attention : getSymbols renvoie un objet xts (pas un data.frame), donc il faudra convertir si besoin.

# DXY
DTWEXBGS <- getSymbols("DTWEXBGS", src = "FRED", auto.assign = FALSE)
# Dollar index large (FRED) : force du dollar / conditions financières internationales.
# Même remarque : c’est souvent un objet xts aussi.

# M2 fred
m2 <- read.csv("~/Desktop/PROJET_CRYPTO/data/M2SL.csv")
m2 <- m2 %>% rename(date = observation_date)
m2$date <- as.Date(m2$date)
# M2 : proxy de liquidité globale (dans l’idée : liquidité -> actifs risqués/crypto).


# ------------------------------------------------------------
# Construction des séries mensuelles et rendements
# ------------------------------------------------------------
# Ici je mets toutes les séries à une fréquence mensuelle (plus cohérent avec la macro),
# et je construis des rendements/croissances pour comparer les dynamiques.

# BTC mensuel (close + rendement log)
btc_mois <- btc %>%
  mutate(date = floor_date(date, "month")) %>%
  group_by(date) %>%
  summarise(close = last(close), .groups = "drop") %>%
  arrange(date) %>%
  mutate(btc_return = log(close / lag(close)))
# Je récupère la clôture du dernier jour de chaque mois,
# puis je calcule le rendement mensuel en log (standard, additif dans le temps).
# Le premier mois aura forcément un NA (pas de valeur précédente).

# Volatilité mensuelle BTC : écart-type des rendements journaliers dans le mois
btc_vol_mois <- btc %>%
  arrange(date) %>%
  mutate(ret_j = c(NA, diff(log(close)))) %>%
  filter(!is.na(ret_j)) %>%
  mutate(date = floor_date(date, "month")) %>%
  group_by(date) %>%
  summarise(btc_vol = sd(ret_j, na.rm = TRUE), .groups = "drop") %>%
  arrange(date)
# Ici je calcule d’abord les rendements journaliers log,
# puis je prends l’écart-type dans chaque mois -> volatilité réalisée mensuelle.
# Ça me donne une mesure de "turbulence" BTC à comparer avec FSI/VIX.

# FED mensuel
fed_mois <- fed %>%
  mutate(date = floor_date(date, "month")) %>%
  group_by(date) %>%
  summarise(fed_rate = mean(FEDFUNDS, na.rm = TRUE), .groups = "drop") %>%
  arrange(date) %>%
  mutate(d_fed_rate = fed_rate - lag(fed_rate))
# FEDFUNDS est déjà mensuel, mais je sécurise le regroupement.
# Je prends la moyenne sur le mois (ça revient souvent au niveau mensuel),
# puis je calcule la variation mensuelle d_fed_rate (différence simple).

# S&P500 mensuel
sp500_mois <- data.frame(
  date = as.Date(index(GSPC)),
  sp500 = as.numeric(Cl(GSPC))
) %>%
  mutate(date = floor_date(date, "month")) %>%
  group_by(date) %>%
  summarise(sp500 = last(sp500), .groups = "drop") %>%
  arrange(date) %>%
  mutate(sp500_return = log(sp500 / lag(sp500)))
# Conversion de l’objet xts en data.frame : je récupère la date (index) et la clôture (Cl).
# Ensuite je passe au mensuel (dernière clôture du mois) et je calcule le rendement log mensuel.

# DXY mensuel
dxy_mois <- data.frame(
  date = as.Date(index(DTWEXBGS)),
  dxy = as.numeric(DTWEXBGS)
) %>%
  mutate(date = floor_date(date, "month")) %>%
  group_by(date) %>%
  summarise(dxy = last(dxy), .groups = "drop") %>%
  arrange(date) %>%
  mutate(dxy_return = log(dxy / lag(dxy)))
# Même approche pour le dollar index :
# - je transforme en data.frame
# - je garde une valeur mensuelle (fin de mois)
# - je calcule un rendement log (variation relative).

# VIX mensuel (niveau + variation log)
vix_mois <- vix %>%
  mutate(date = floor_date(date, "month")) %>%
  group_by(date) %>%
  summarise(vix = mean(VIXCLS, na.rm = TRUE), .groups = "drop") %>%
  arrange(date) %>%
  mutate(vix_return = log(vix / lag(vix)))
# VIX : je prends la moyenne mensuelle (niveau moyen de stress),
# et je calcule aussi une variation log (utile si je veux regarder les "chocs" de volatilité).

# M2 mensuel (croissance log)
m2_mois <- m2 %>%
  mutate(date = floor_date(date, "month")) %>%
  group_by(date) %>%
  summarise(m2 = last(M2SL), .groups = "drop") %>%
  arrange(date) %>%
  mutate(m2_growth = log(m2 / lag(m2)))
# M2 : je prends le dernier point du mois (série macro),
# et je calcule la croissance log mensuelle (proxy de création/variation de liquidité).

# FSI mensuel (niveau)
fsi_mois <- fsi %>%
  mutate(date = floor_date(date, "month")) %>%
  group_by(date) %>%
  summarise(fsi = mean(FSI, na.rm = TRUE), .groups = "drop") %>%
  arrange(date)
# FSI : je passe au mensuel via la moyenne (niveau moyen de stress du mois).
# Je garde le niveau (pas de rendement) car l’interprétation est déjà "stress élevé vs faible".

