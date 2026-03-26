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


# ============================================================
# 0. CHARGEMENT DES PACKAGES
# ============================================================
library(dplyr)
library(tidyr)
library(ggplot2)
library(lubridate)
library(quantmod)
library(moments)
library(zoo)
library(tseries)
library(FactoMineR)
library(factoextra)

# Je charge ici les librairies dont j’ai besoin :
# - dplyr/tidyr : manipulation de données
# - ggplot2 : graphiques
# - lubridate : gestion des dates
# - quantmod : récupération de séries (Yahoo/FRED)
# - moments/tseries : stats + tests de séries temporelles
# - zoo : moyennes/écarts-types roulants
# - FactoMineR/factoextra : ACP + visu


# ============================================================
# 1. PRÉTRAITEMENT DES DONNÉES
# ============================================================

# ============================================================
# 1.1 CHARGEMENT DES DONNÉES
# ============================================================

# -BTC Kaggle
btc <- read.csv("~/Desktop/PROJET_CRYPTO/data/BTC.csv")
btc$date <- as.Date(btc$date)
# Dataset Bitcoin (Kaggle) : on passe la date au bon format pour pouvoir trier/joindre proprement.
# La variable "close" me servira ensuite pour les rendements (log-returns) et la volatilité réalisée.

# - Or Kaggle
or <- read.csv("~/Desktop/PROJET_CRYPTO/data/or.csv")
or$date <- as.Date(or$Date)
# Dataset Or (Kaggle) : même logique, conversion de la date.
# Ici je garde l’or surtout pour comparaison "valeur refuge" / proxy alternatif.

# FEDFUNDS fred
fed <- read.csv("~/Desktop/PROJET_CRYPTO/data/FEDFUNDS.csv")
fed <- fed %>% rename(date = observation_date)
fed$date <- as.Date(fed$date)
# FEDFUNDS (FRED) : taux directeur de la FED.
# Je renomme la colonne date pour avoir le même nom partout -> plus simple pour les jointures.

# VIX fred
vix <- read.csv("~/Desktop/PROJET_CRYPTO/data/VIXCLS.csv")
vix <- vix %>% rename(date = observation_date)
vix$date <- as.Date(vix$date)
# VIX (FRED) : volatilité implicite du S&P 500, proxy de stress de court terme / risk-off.

# FSI fred
fsi <- read.csv("~/Desktop/PROJET_CRYPTO/data/FSI.csv")
fsi <- fsi %>% rename(date = observation_date)
fsi$date <- as.Date(fsi$date)
fsi <- fsi %>% rename(FSI = STLFSI4)
# FSI (FRED) : indice composite de stress financier (St Louis Fed).
# Dans mes stats : moyenne négative (~ -0.25) -> la plupart du temps stress "sous la moyenne",
# mais avec des pics très marqués (max > 5), donc distribution asymétrique à droite.

# Inflation fred 
inflation <- read.csv("~/Desktop/PROJET_CRYPTO/data/inflation.csv")
inflation <- inflation %>% rename(date = observation_date)
inflation$date <- as.Date(inflation$date)
inflation <- inflation %>% rename(taux_inflation = FPCPITOTLZGUSA)
# Inflation (FRED) : ici c’est un taux annuel (2011-2024).
# Je la garde pour des comparaisons descriptives et potentiellement des sous-périodes.

# S&P500
GSPC <- getSymbols("^GSPC", src = "yahoo", from = "2000-01-01", auto.assign = FALSE)
# S&P 500 (Yahoo) : proxy appétit pour le risque.
# Attention : getSymbols renvoie un objet xts/zoo (pas un data.frame), donc dplyr::mutate direct ne marche pas.

# DXY
DTWEXBGS <- getSymbols("DTWEXBGS", src = "FRED", auto.assign = FALSE)
# DTWEXBGS (FRED) : dollar index large (pondéré par échanges).
# Utile pour la transmission internationale / conditions financières globales.

# M2 fred
m2 <- read.csv("~/Desktop/PROJET_CRYPTO/data/M2SL.csv")
m2 <- m2 %>% rename(date = observation_date)
m2$date <- as.Date(m2$date)
# M2 : proxy de liquidité.
# Dans la logique du projet : politique monétaire -> liquidité -> actifs risqués (dont crypto).


# -----------------------
# 1.2 BTC au mois (pour Excel / graphiques macro)
# -----------------------
btc_mois <- btc %>%
  mutate(date = floor_date(date, "month")) %>%
  group_by(date) %>%
  summarise(
    open  = first(open),
    high  = max(high, na.rm = TRUE),
    low   = min(low,  na.rm = TRUE),
    close = last(close),
    .groups = "drop"
  ) %>%
  arrange(date)
# Je passe le BTC en mensuel (OHLC) :
# - open = premier jour du mois
# - close = dernier jour du mois
# - high/low = extrêmes mensuels
# Ça me sert pour comparer plus facilement avec les variables macro souvent mensuelles.

# Export (optionnel)
# write.csv(btc_mois, "~/Desktop/PROJET_CRYPTO/data/BTC_mois.csv", row.names = FALSE)


# -----------------------
# 1.3 FED mensuel
# -----------------------
dates_complete <- data.frame(date = seq(min(btc$date), max(btc$date), by = "day"))
# Je crée une grille journalière complète sur toute la période BTC.
# Objectif : pouvoir "propager" le FEDFUNDS sur tous les jours (les séries FRED sont souvent mensuelles/irrégulières).

fed_jour <- dates_complete %>%
  left_join(fed, by = "date") %>%
  tidyr::fill(FEDFUNDS, .direction = "down")
# Ici je remplis les trous du FEDFUNDS en forward fill (down).
# Interprétation simple : entre deux dates d’observation, je considère le taux constant.


# -----------------------
# 1.4 Fusion BTC (mois) + FED (mois)
# -----------------------
btc_fed_mois <- btc_mois %>%
  left_join(fed, by = "date") %>%
  arrange(date)
# Jointure mensuelle : BTC (mensuel) + FEDFUNDS (mensuel).
# C’est un dataset "macro-friendly" pour Excel ou pour des graphiques propres.

# Export 
# write.csv(btc_fed_mois, "~/Desktop/PROJET_CRYPTO/data/BTC_FED.csv", row.names = FALSE)


# ============================================================
# 2. ANALYSE UNIVARIÉE
# ============================================================

# ============================================================
# 2.1 BITCOIN (BTC)
# ============================================================

# -----------------------
# 2.1.1 Statistiques descriptives (prix)
# -----------------------
stats_btc <- data.frame(
  Variable = c("open", "high", "low", "close"),
  Min    = sapply(btc[, c("open","high","low","close")], min, na.rm = TRUE),
  Q1     = sapply(btc[, c("open","high","low","close")], quantile, 0.25, na.rm = TRUE),
  Median = sapply(btc[, c("open","high","low","close")], median, na.rm = TRUE),
  Mean   = sapply(btc[, c("open","high","low","close")], mean, na.rm = TRUE),
  Q3     = sapply(btc[, c("open","high","low","close")], quantile, 0.75, na.rm = TRUE),
  Max    = sapply(btc[, c("open","high","low","close")], max, na.rm = TRUE),
  SD     = sapply(btc[, c("open","high","low","close")], sd, na.rm = TRUE)
)
stats_btc
# Lecture rapide de mes résultats :
# - très forte dispersion (SD ~ 28k sur close), ce qui colle à la croissance énorme du BTC sur la période
# - Min très proche de 0 (période early), et Max > 125k : distribution très asymétrique (queue à droite)
# - Median (~ 5k) << Mean (~ 18.5k) : confirme l’asymétrie (quelques années très hautes tirent la moyenne)

# -----------------------
# 2.1.2 Distributions (prix)
# -----------------------
ggplot(btc, aes(x = close)) +
  geom_histogram(bins = 40, fill = "blue") +
  labs(title = "Distribution du prix de clôture – BTC", x = "Prix de clôture", y = "Effectif")
# Histogramme close : je m’attends à une masse sur les niveaux "bas" + une longue queue à droite (bull runs).

ggplot(btc, aes(x = open)) +
  geom_histogram(bins = 40, fill = "red") +
  labs(title = "Distribution du prix d'ouverture – BTC", x = "Prix d'ouverture", y = "Effectif")
# Même idée sur open : juste pour vérifier que la distribution est cohérente avec close.

ggplot(btc, aes(y = close)) +
  geom_boxplot(fill = "orange") +
  labs(title = "BTC – Boxplot du prix de clôture", y = "Prix")
# Boxplot : permet de visualiser rapidement les outliers / la dissymétrie.

# -----------------------
# 2.1.3 Série temporelle (prix)
# -----------------------
ggplot(btc, aes(x = date, y = close)) +
  geom_line(color = "blue") +
  labs(title = "Évolution temporelle du prix de clôture – BTC",
       x = "Date", y = "Prix de clôture")
# Série temporelle : je visualise les cycles (bull/bear), et je repère les grandes phases de hausse/volatilité.

# -----------------------
# 2.1.4 Rendements et volatilité
# -----------------------
btc <- btc %>%
  arrange(date) %>%
  mutate(
    ret_btc = c(NA, diff(log(close))),            # rendements log
    amp_hl  = high - low,                         # amplitude High-Low
    vol_30  = zoo::rollapply(ret_btc, 30, sd, fill = NA, align = "right")
  )
# Rendements log : standard en finance (additifs dans le temps).
# amp_hl : volatilité "intraday" très simple (amplitude du jour).
# vol_30 : volatilité réalisée (écart-type roulant sur 30 jours).
# Les warnings vus sur tes plots sont normaux :
# - ret_btc a un NA au début -> 1 ligne retirée dans l’histogramme
# - vol_30 nécessite 30 valeurs -> ~30 premiers jours en NA -> lignes retirées dans le geom_line

ggplot(btc, aes(x = date, y = amp_hl)) +
  geom_line(color = "red") +
  labs(title = "Volatilité journalière (High-Low) – BTC", x = "Date", y = "Amplitude")
# Je regarde ici les périodes de stress / bull run où l’amplitude explose.

ggplot(btc, aes(x = ret_btc)) +
  geom_histogram(bins = 40, color = "black") +
  labs(title = "Distribution des rendements journaliers – BTC", x = "Rendements log", y = "Effectif")
# Distribution des rendements : utile pour voir l’asymétrie, les queues épaisses, et l’écart-type élevé.

ggplot(btc, aes(x = date, y = vol_30)) +
  geom_line(color = "darkgreen") +
  labs(title = "Volatilité réalisée (écart-type mobile 30j) – BTC", x = "Date", y = "SD des rendements")
# vol_30 : je repère les phases de turbulence, et je pourrai comparer avec VIX/FSI ensuite.


# ============================================================
# 2.2 TAUX (FEDFUNDS)
# ============================================================

# -----------------------
# 2.2.1 Statistiques descriptives
# -----------------------
summary(fed$FEDFUNDS)
# Résumé : Min = 0.05, Q1 = 0.10, Médiane = 0.36, Moyenne ~ 1.44, Max = 5.33.
# Donc on a beaucoup de périodes de taux très bas (proche de 0),
# et une remontée qui tire la moyenne vers le haut.

stats_fed <- data.frame(
  Min    = min(fed$FEDFUNDS, na.rm = TRUE),
  Q1     = quantile(fed$FEDFUNDS, 0.25, na.rm = TRUE),
  Median = median(fed$FEDFUNDS, na.rm = TRUE),
  Mean   = mean(fed$FEDFUNDS, na.rm = TRUE),
  Q3     = quantile(fed$FEDFUNDS, 0.75, na.rm = TRUE),
  Max    = max(fed$FEDFUNDS, na.rm = TRUE),
  SD     = sd(fed$FEDFUNDS, na.rm = TRUE),
  Var    = var(fed$FEDFUNDS, na.rm = TRUE)
)
stats_fed
# SD ~ 1.83 : dispersion importante, cohérente avec un régime "ZLB" puis resserrement (hausse forte).

q_fed <- quantile(
  fed$FEDFUNDS,
  probs = c(0.01, 0.05, 0.25, 0.5, 0.75, 0.95, 0.99),
  na.rm = TRUE
)
q_fed
# Les quantiles confirment :
# - 25% = 0.10 et médiane = 0.36 -> taux souvent bas
# - 95% et 99% = 5.33 -> la partie haute est très concentrée sur le max (plateau sur la borne haute)

# -----------------------
# 2.2.2 Visualisations
# -----------------------
ggplot(fed, aes(x = FEDFUNDS)) +
  geom_histogram(aes(y = ..density..), bins = 20) +
  geom_density() +
  labs(
    title = "FEDFUNDS : histogramme + densité",
    x     = "FEDFUNDS",
    y     = "Densité"
  )
# Histogramme + densité : je visualise les régimes de politique monétaire (taux bas vs cycles de hausse).

ggplot(fed, aes(x = date, y = FEDFUNDS)) +
  geom_line() +
  labs(
    title = "Évolution temporelle du taux des Fed Funds",
    x     = "Date",
    y     = "FEDFUNDS"
  )
# Série temporelle : j’identifie les phases de resserrement / assouplissement, utiles pour les analyses bivariées.


# ============================================================
# 2.3 STRESS FINANCIER (FSI)
# ============================================================

# -----------------------
# 2.3.1 Statistiques descriptives
# -----------------------
summary(fsi$FSI)
# Résumé : médiane ~ -0.36, moyenne ~ -0.25, max ~ 5.64.
# Donc l’indice est le plus souvent négatif (stress faible),
# mais il a des pics extrêmes (crises) -> asymétrie à droite.

stats_fsi <- data.frame(
  Min    = min(fsi$FSI, na.rm = TRUE),
  Q1     = quantile(fsi$FSI, 0.25, na.rm = TRUE),
  Median = median(fsi$FSI, na.rm = TRUE),
  Mean   = mean(fsi$FSI, na.rm = TRUE),
  Q3     = quantile(fsi$FSI, 0.75, na.rm = TRUE),
  Max    = max(fsi$FSI, na.rm = TRUE),
  SD     = sd(fsi$FSI, na.rm = TRUE),
  Var    = var(fsi$FSI, na.rm = TRUE)
)
stats_fsi
# SD ~ 0.57 : variabilité modérée en régime normal, mais la présence de pics impose de regarder la série temporelle.

# -----------------------
# 2.3.2 Visualisations
# -----------------------
ggplot(fsi, aes(x = FSI)) +
  geom_histogram(aes(y = ..density..), bins = 30) +
  geom_density() +
  labs(title = "FSI : histogramme + densité", x = "FSI", y = "Densité")
# Distribution FSI : je vérifie la forme (principalement négative + queue à droite).

ggplot(fsi, aes(x = date, y = FSI)) +
  geom_line() +
  labs(title = "Évolution temporelle du Financial Stress Index (FSI)", x = "Date", y = "FSI")
# Série temporelle FSI : je repère les périodes de crise / stress, à comparer ensuite avec BTC (rendements/volatilité).


# ============================================================
# 2.4 MARCHÉ ACTIONS (S&P 500)
# ============================================================

GSPC <- GSPC %>%
  mutate(ret_sp = c(NA, diff(log(close))),
         vol_sp_30 = zoo::rollapply(ret_sp, 30, sd, fill = NA, align = "right"))
# Ici j’ai tenté d’utiliser dplyr directement, mais GSPC est un objet xts/zoo (sortie de quantmod).
# Du coup mutate() ne s’applique pas -> erreur "no applicable method for 'mutate' ... xts/zoo".
# (Je garde la ligne telle quelle, je corrigerai plus tard en convertissant GSPC en data.frame si besoin.)

summary(GSPC$close)
# Résumé du niveau du S&P 500 : utile pour vérifier l’échelle, et repérer les changements de régime.

ggplot(GSPC, aes(x = close)) +
  geom_histogram(bins = 40) +
  labs(title = "Distribution du S&P 500 (clôture)", x = "Clôture", y = "Effectif")
# Histogramme : je vois la concentration sur les niveaux récents (effet tendance long terme).

ggplot(GSPC, aes(x = date, y = close)) +
  geom_line() +
  labs(title = "Évolution temporelle du S&P 500", x = "Date", y = "Clôture")
# Série temporelle : je repère les crashes / bull markets.

ggplot(GSPC, aes(x = date, y = vol_sp_30)) +
  geom_line() +
  labs(title = "Volatilité réalisée (30j) – S&P 500", x = "Date", y = "SD des rendements")
# Volatilité 30j : proxy de stress actions (à mettre en parallèle avec VIX et avec la volatilité BTC).


# ============================================================
# 2.5 DOLLAR (DTWEXBGS)
# ============================================================

summary(DTWEXBGS$DTWEXBGS)
# Résumé du dollar index (large) : je vérifie la plage de valeurs + éventuelles ruptures.

DTWEXBGS <- DTWEXBGS %>%
  mutate(ret_dxy = c(NA, diff(log(DTWEXBGS))),
         vol_dxy_30 = zoo::rollapply(ret_dxy, 30, sd, fill = NA, align = "right"))
# Même remarque que pour GSPC : DTWEXBGS est aussi un objet xts/zoo.
# mutate() peut poser problème selon la classe exacte (à corriger plus tard si besoin).

ggplot(DTWEXBGS, aes(x = DTWEXBGS)) +
  geom_histogram(bins = 40) +
  labs(title = "Distribution du Dollar Index (DTWEXBGS)", x = "DTWEXBGS", y = "Effectif")
# Distribution du dollar : je vois si l’indice est centré ou si certaines périodes dominent.

ggplot(DTWEXBGS, aes(x = date, y = DTWEXBGS)) +
  geom_line() +
  labs(title = "Évolution temporelle du Dollar Index (DTWEXBGS)", x = "Date", y = "DTWEXBGS")
# Série : utile pour tester l’idée "dollar fort = pression sur actifs risqués".

ggplot(DTWEXBGS, aes(x = date, y = vol_dxy_30)) +
  geom_line() +
  labs(title = "Volatilité réalisée (30j) – Dollar Index", x = "Date", y = "SD des rendements")
# Volatilité dollar : je regarde si les périodes de turbulence FX coïncident avec le stress crypto.


# ============================================================
# 2.6 OR
# ============================================================

# Structure 
str(or)
# Je vérifie les types (numériques vs caractères) et les noms de colonnes, surtout la colonne "Date".

# Couverture temporelle
summary(or$date)
# Je check la période disponible, pour voir si elle recouvre bien BTC et le reste des variables.

# Valeurs manquantes
print(colSums(is.na(or)))
# Comptage des NA : important avant de calculer rendements/volatilité.

# Aperçu des premières/dernières lignes
print(head(or, 5))
print(tail(or, 5))
# Quick check visuel : cohérence des dates, ordre, et valeurs plausibles.



