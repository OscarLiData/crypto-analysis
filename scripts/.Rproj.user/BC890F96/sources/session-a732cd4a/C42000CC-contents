# ============================================================
# OSCAR LI — LES CRYPTOMONNAIES
# Dernière maj : 20 décembre 2025
# ============================================================

# Dans cette partie, j’ai réalisé une analyse en composantes principales (ACP) sur l’ensemble 
# des variables macro-financières du projet afin de résumer l’information contenue dans des séries nombreuses et corrélées.
# Pour garantir la comparabilité des données, j’ai d’abord harmonisé toutes les séries à une fréquence mensuelle, 
# puis appliqué des transformations adaptées : rendements logarithmiques pour les prix d’actifs, variations pour les taux,
# et niveaux pour certains indices de stress.

# L’ACP est réalisée sur des variables centrées et réduites, ce qui permet d’éviter qu’une variable domine les autres
# uniquement par son échelle. J’ai ensuite analysé les valeurs propres, les charges factorielles, les contributions et 
# les cos carré afin d’identifier les facteurs macroéconomiques prédominants.

# L’objectif est de vérifier si les dynamiques du marché des cryptomonnaies peuvent être expliquées par quelques facteurs 
# communs, tels que le stress financier, la liquidité ou la politique monétaire, et de mieux comprendre la place du Bitcoin
# dans l’environnement macro-financier global.

# Enfin, j’ai répété l’ACP sur différentes sous-périodes afin d’évaluer la stabilité de ces facteurs dans le temps et d’observer 
# d’éventuels changements de régime macroéconomique.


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
# 0. PACKAGES
# ============================================================
library(dplyr)
library(ggplot2)
library(lubridate)
library(tidyr)
library(quantmod)
library(FactoMineR)
library(factoextra)
library(corrplot)

# ============================================================
# 1. CHARGEMENT DES DONNÉES
# ============================================================

# Toutes les variables sont quantitatives continues

# - BTC Kaggle
btc <- read.csv("~/Desktop/PROJET_CRYPTO/data/BTC.csv")
btc$date <- as.Date(btc$date)
# Prix du Bitcoin en dollars américains, utilisé pour calculer rendements et volatilité.

# - Or Kaggle
or <- read.csv("~/Desktop/PROJET_CRYPTO/data/or.csv")
or$date <- as.Date(or$Date)
# Prix de l’or en dollars américains (once), utilisé pour calculer rendements et volatilité.

# FEDFUNDS (FRED)
fed <- read.csv("~/Desktop/PROJET_CRYPTO/data/FEDFUNDS.csv")
fed <- fed %>% rename(date = observation_date)
fed$date <- as.Date(fed$date)
# Taux directeur de la FED (FEDFUNDS) : orientation de la politique monétaire.

# VIX (FRED)
vix <- read.csv("~/Desktop/PROJET_CRYPTO/data/VIXCLS.csv")
vix <- vix %>% rename(date = observation_date)
vix$date <- as.Date(vix$date)
# VIX : volatilité anticipée du marché actions US, proxy de stress de court terme.

# FSI (FRED)
fsi <- read.csv("~/Desktop/PROJET_CRYPTO/data/FSI.csv")
fsi <- fsi %>% rename(date = observation_date)
fsi$date <- as.Date(fsi$date)
fsi <- fsi %>% rename(FSI = STLFSI4)
# FSI : stress macro-financier global 
# positif = stress > moyenne historique

# Inflation (annuelle, 2011–2024)
inflation <- read.csv("~/Desktop/PROJET_CRYPTO/data/inflation.csv")
inflation <- inflation %>% rename(date = observation_date)
inflation$date <- as.Date(inflation$date)
inflation <- inflation %>% rename(taux_inflation = FPCPITOTLZGUSA)
# Inflation : taux d’inflation annuel, 2011–2024.

# S&P500 (Yahoo Finance)
GSPC <- getSymbols("^GSPC", src = "yahoo", from = "2000-01-01", auto.assign = FALSE)
# S&P 500 : proxy de l’appétit pour le risque.

# DXY large (FRED)
DTWEXBGS <- getSymbols("DTWEXBGS", src = "FRED", auto.assign = FALSE)
# Dollar index large : force du dollar / conditions financières internationales.

# M2 (FRED)
m2 <- read.csv("~/Desktop/PROJET_CRYPTO/data/M2SL.csv")
m2 <- m2 %>% rename(date = observation_date)
m2$date <- as.Date(m2$date)
# M2 : proxy de liquidité globale.

# ============================================================
# 2. PRÉPARATION DES VARIABLES (fréquence commune + transformations)
# ============================================================

# ------------------------------------------------------------
# 2.1 Fonctions utilitaires
# ------------------------------------------------------------

# Rendement log 
log_return <- function(p) {
  p <- as.numeric(p)
  c(NA, diff(log(p)))
}

# Variation simple 
d1 <- function(x) {
  x <- as.numeric(x)
  c(NA, diff(x))
}

# Volatilité rolling (écart-type des rendements)
roll_sd <- function(x, k = 12) {
  stats::filter(x^2, rep(1/k, k), sides = 1) %>% as.numeric() %>% sqrt()
}

# ------------------------------------------------------------
# 2.2 Choix méthodologique : fréquence MENSUELLE
# ------------------------------------------------------------

# Justification :
# - Variables hétérogènes (quotidien / hebdomadaire / mensuel /annuel)
# - ACP nécessite une matrice sans trous majeurs
# - on agrège au mois (fin de mois / moyenne) puis on calcule les rendements etvariations

# ------------------------------------------------------------
# 2.3 Construction des séries mensuelles
# ------------------------------------------------------------

# BTC : fin de mois + rendement mensuel
btc_m <- btc %>%
  arrange(date) %>%
  mutate(month = floor_date(date, "month")) %>%
  group_by(month) %>%
  summarise(btc_price = last(close), .groups = "drop") %>%
  arrange(month) %>%
  mutate(
    btc_return = log_return(btc_price),
    btc_vol    = roll_sd(btc_return, k = 12)  
  )

# Or : fin de mois + rendement mensuel
or_m <- or %>%
  arrange(date) %>%
  mutate(month = floor_date(date, "month")) %>%
  group_by(month) %>%
  summarise(or_price = last(Close), .groups = "drop") %>%
  arrange(month) %>%
  mutate(or_return = log_return(or_price))

# S&P500 : fin de mois + rendement mensuel
sp500_df <- data.frame(
  date = as.Date(index(GSPC)),
  sp500_price = as.numeric(Cl(GSPC))
)

sp500_m <- sp500_df %>%
  arrange(date) %>%
  mutate(month = floor_date(date, "month")) %>%
  group_by(month) %>%
  summarise(sp500_price = last(sp500_price), .groups = "drop") %>%
  arrange(month) %>%
  mutate(sp500_return = log_return(sp500_price))

# DXY : moyenne mensuelle + rendement mensuel
dxy_df <- data.frame(
  date = as.Date(index(DTWEXBGS)),
  dxy_level = as.numeric(DTWEXBGS)
)

dxy_m <- dxy_df %>%
  arrange(date) %>%
  mutate(month = floor_date(date, "month")) %>%
  group_by(month) %>%
  summarise(dxy_level = mean(dxy_level, na.rm = TRUE), .groups = "drop") %>%
  arrange(month) %>%
  mutate(dxy_return = log_return(dxy_level))

# FEDFUNDS : moyenne mensuelle + variation mensuelle
fed_m <- fed %>%
  arrange(date) %>%
  mutate(month = floor_date(date, "month")) %>%
  group_by(month) %>%
  summarise(fed_rate = mean(as.numeric(FEDFUNDS), na.rm = TRUE), .groups = "drop") %>%
  arrange(month) %>%
  mutate(d_fed_rate = d1(fed_rate))

# M2 : moyenne mensuelle 
m2_m <- m2 %>%
  arrange(date) %>%
  mutate(month = floor_date(date, "month")) %>%
  group_by(month) %>%
  summarise(m2_level = mean(as.numeric(M2SL), na.rm = TRUE), .groups = "drop") %>%
  arrange(month) %>%
  mutate(m2_return = log_return(m2_level))

# VIX : moyenne mensuelle + rendement mensuel du niveau (niveau de stress)
vix_m <- vix %>%
  arrange(date) %>%
  mutate(month = floor_date(date, "month")) %>%
  group_by(month) %>%
  summarise(vix_level = mean(as.numeric(VIXCLS), na.rm = TRUE), .groups = "drop") %>%
  arrange(month) %>%
  mutate(vix_return = log_return(vix_level))

# FSI : moyenne mensuelle (indice déjà centré autour d’une moyenne historique)
fsi_m <- fsi %>%
  arrange(date) %>%
  mutate(month = floor_date(date, "month")) %>%
  group_by(month) %>%
  summarise(fsi_level = mean(as.numeric(FSI), na.rm = TRUE), .groups = "drop") %>%
  arrange(month)

# Inflation annuelle : on la proprage sur les mois
infl_m <- inflation %>%
  transmute(year = year(date), infl_annual = as.numeric(taux_inflation))

infl_m <- data.frame(month = seq(min(btc_m$month, na.rm = TRUE),
                                 max(btc_m$month, na.rm = TRUE),
                                 by = "month")) %>%
  mutate(year = year(month)) %>%
  left_join(infl_m, by = "year") %>%
  select(month, infl_annual)

# ============================================================
# 3. ANALYSE MULTIVARIÉE — ACP (TOUTES variables du projet)
# ============================================================

# ------------------------------------------------------------
# 3.1 Construction de la matrice ACP (ACP globale complète)
# ------------------------------------------------------------

# Variables :
# - BTC : rendement + volatilité
# - Or : rendement
# - Politique monétaire : FEDFUNDS (variation)
# - Liquidité : M2 (log-diff)
# - Stress : VIX (log-diff) + FSI (niveau)
# - Appétit risque : S&P500 (rendement)
# - Dollar : DXY (rendement)
# - Inflation : taux annuel (propagé mensuellement)

df_acp_all <- btc_m %>%
  select(month, btc_return, btc_vol) %>%
  left_join(or_m    %>% select(month, or_return),    by = "month") %>%
  left_join(fed_m   %>% select(month, d_fed_rate),   by = "month") %>%
  left_join(m2_m    %>% select(month, m2_return),    by = "month") %>%
  left_join(vix_m   %>% select(month, vix_return),   by = "month") %>%
  left_join(fsi_m   %>% select(month, fsi_level),    by = "month") %>%
  left_join(sp500_m %>% select(month, sp500_return), by = "month") %>%
  left_join(dxy_m   %>% select(month, dxy_return),   by = "month") %>%
  left_join(infl_m  %>% select(month, infl_annual),  by = "month") %>%
  na.omit()

X_acp_all <- df_acp_all %>%
  select(
    btc_return, btc_vol,
    or_return,
    d_fed_rate, m2_return,
    vix_return, fsi_level,
    sp500_return, dxy_return,
    infl_annual
  )

# ------------------------------------------------------------
# 3.2 Matrices covariance / corrélation
# ------------------------------------------------------------

V <- cov(X_acp_all)  # Matrice des covariances
R <- cor(X_acp_all)  # Matrice des corrélations

corrplot::corrplot(R, type = "upper", method = "square", tl.col = "black", tl.srt = 45)

# ------------------------------------------------------------
# 3.3 ACP globale 
# ------------------------------------------------------------

res_pca_global <- PCA(
  X = X_acp_all,
  scale.unit = TRUE,
  ncp = 10,
  graph = FALSE
)

# Valeurs propres 
fviz_eig(res_pca_global, addlabels = TRUE)
# D'après la règle du coude, je vais étudier l'axe 1 et 2

# Cercle des corrélations sur le plan 1 et 2
fviz_pca_var(res_pca_global, axes = c(1, 2))

# - Sur Dim 1 (environ 25.4%), on voit un bloc ou cluster "conditions financières" : m2_return et fsi_level pointent clairement à droite.
# - À l’opposé (à gauche), d_fed_rate et infl_annual sont alignés : sur ce plan, ils portent une dynamique contraire à M2/FSI.
# - Sur Dim 2 (environ 20.7%), sp500_return est fortement positif (en haut) alors que vix_return et dxy_return sont plutôt négatifs (en bas).
#   Donc l’axe 2 on a les actions en haut et le stress/dollar en bas.

# - btc_return est du même côté que sp500_return (en haut) : ça suggère que les rendements BTC suivent davantage la dynamique "marché/risque"
#   que la politique monétaire pure sur ce plan.

# - vix_return et dxy_return sont proches et orientés pareil (bas-droite), ce qui indique qu’ils évoluent souvent dans le même sens ici.
#   Et ils sont plutôt opposés à sp500_return, ce qui correspond à l’idée : stress/dollar fort = actions plus faibles

# - btc_vol est proche de l’origine : il est moins bien représenté sur le plan (1,2)
#   il faut plutôt aller voir Dim 3 pour l’expliquer.
# - or_return est plutôt du côté positif de Dim 2 (en haut) mais près de l’axe vertical : il semble davantage lié au facteur "marché"
#   qu’au facteur "conditions financières" sur Dim 1.


#Nuage des individus (mois)
fviz_pca_ind(res_pca_global, axes = c(1, 2), geom = "point")

# Qualité de représentation et contributions
res_pca_global$var$cos2[, 1:3]
res_pca_global$var$contr[, 1:3]

# Sur l’ACP globale, l’axe 1 est surtout porté par fsi_level, d_fed_rate et m2_return :
# cet axe résume principalement les conditions financières et la politique monétaire.

# fsi_level et d_fed_rate sont très bien représentés sur l’axe 1 (cos2 environ 0.61 et environ 0.60),
# ce qui confirme qu’ils structurent fortement la première dimension.

# m2_return contribue aussi beaucoup à l’axe 1 (environ 18 %) et est bien expliqué par cet axe (cos2 environ 0.46),
# ce qui va dans le sens d’un facteur “liquidité/conditions monétaires”.

# L’axe 2 est dominé par sp500_return et vix_return (environ 28 % et environ 17 %),
# donc il correspond surtout à un facteur “appétit pour le risque / risk-on risk-off”.

# btc_return est davantage lié à l’axe 2 qu’à l’axe 1 (cos2 environ 0.30 sur Dim.2 contre environ 0.01 sur Dim.1),
# ce qui suggère que les rendements BTC suivent plutôt la dynamique de marché (actions/risque) que la macro “pure”.

# L’axe 3 est très fortement dominé par btc_vol (environ 46 % de contribution, cos2 environ 0.57),
# donc il capture principalement une dimension “volatilité propre au Bitcoin”.

# L’inflation (infl_annual) reste secondaire dans l’ACP globale :
# elle ne domine aucun axe et ses contributions restent modérées (environ 8 à environ 11 % sur les trois premières dimensions).

#  qualité individus sur le plan 1et 2
apply(res_pca_global$ind$cos2[, 1:2], 1, sum)

# ------------------------------------------------------------
# 3.4 ACP par sous-périodes 
# ------------------------------------------------------------

run_pca_periode <- function(data, start_date, end_date) {
  df_sub <- data %>%
    filter(month >= as.Date(start_date),
           month <= as.Date(end_date)) %>%
    select(-month) %>%
    na.omit()
  
  PCA(df_sub, scale.unit = TRUE, ncp = 10, graph = FALSE)
}

# Grâce au contexte, je separe l'ACP sous trois périodes macro distinctes 

# 3.4.1 2018–2019 : resserrement
pca_2018_2019 <- run_pca_period(df_acp_all, "2018-01-01", "2019-12-31")
fviz_pca_var(pca_2018_2019, axes = c(1, 2))

# - Sur cette période, l’axe 1 (environ 30.4 %) est principalement structuré par d_fed_rate, btc_vol et infl_annual,
#   ce qui traduit un environnement dominé par la politique monétaire et les conditions financières

# - d_fed_rate et infl_annual sont orientés dans le même sens sur Dim 1,
# suggérant que le resserrement monétaire s’accompagne d’une dynamique inflation/taux commune sur cette période.

# - btc_vol est également alignée sur cet axe, ce qui indique que la volatilité du Bitcoin est plus sensible
#   aux conditions monétaires que son rendement en phase de resserrement.
# - L’axe 2 (environ 20.3 %) oppose clairement sp500_return (fortement négatif)
#   à vix_return et fsi_level (positifs), ce qui correspond à une opposition nette
#   entre appétit pour le risque et stress financier.

# - btc_return est proche de l’origine :il est faiblement expliqué par les deux premiers axes,
#   ce qui suggère que les rendements du Bitcoin sont moins structurés par la macro
#   durant cette phase de resserrement


# - m2_return et or_return sont orientés du même côté sur Dim 1,
#   indiquant une dynamique commune de liquidité et d’actifs réels, mais secondaire
#   par rapport au rôle central des taux et du stress.


# 3.4.2 2020–2021 : QE massif
pca_2020_2021 <- run_pca_period(df_acp_all, "2020-01-01", "2021-12-31")
fviz_pca_var(pca_2020_2021, axes = c(1, 2))

# - Sur cette période, l’axe 1 (environ 36.2 %) est dominé par fsi_level et m2_return,
#   ce qui reflète un régime fortement marqué par la liquidité abondante
#   et les conditions financières exceptionnelles liées au QE
#
# - d_fed_rate est fortement opposé à ces variables sur Dim 1,
#    ce qui est cohérent avec une phase d’assouplissement monétaire
#   et des taux maintenus à des niveaux très bas.
#
# - L’axe 2 (environ 25.2 %) oppose btc_vol et infl_annual (négatifs)
#   à sp500_return, btc_return et or_return (positifs),
#   ce qui distingue une dynamique de marché haussier
#   d’une dynamique de risque et de volatilité.
#
# - btc_return est clairement aligné avec sp500_return,
#   ce qui suggère que le Bitcoin se comporte principalement comme un actif risqué durant la 
#  phase de QE massif.
#
# - vix_return et dxy_return sont proches et orientés dans le même sens,
#  indiquant une dynamique commune entre stress de marché et dollar,
#   mais secondaire par rapport au rôle central de la liquidité


# 3.4.3 2023–2024 : taux élevés / anticipations
pca_2023_2024 <- run_pca_period(df_acp_all, "2023-01-01", "2024-12-31")
fviz_pca_var(pca_2023_2024, axes = c(1, 2))

# - Sur cette période, l’axe 1 (environ 35 %) est principalement structuré par fsi_level,
#  btc_vol, btc_return et or_return, ce qui indique un régime dominé par le stress,
#   la volatilité et les comportements d’actifs refuges ou alternatifs.

# - btc_return et or_return sont très proches et orientés dans le même sens sur Dim 1,
#   suggérant une dynamique commune entre Bitcoin et or dans un contexte de taux élevés
#   et d’incertitude macroéconomique.

# - fsi_level et btc_vol sont également fortement alignés sur Dim 1,
#   ce qui confirme que le stress financier se transmet surtout via la volatilité
#   du Bitcoin plutôt que via son rendement moyen
#
# - L’axe 2 (environ 25.6 %) oppose sp500_return (négatif) à dxy_return et vix_return (positifs),
#   ce qui correspond à une configuration typique de repli du marché actions
#   associé à un renforcement du dollar et du stress de marché.


# - d_fed_rate et infl_annual se situent dans une position intermédiaire,
#    indiquant que la politique monétaire et l’inflation restent présentes
#   mais jouent un rôle secondaire par rapport au stress et à la volatilité

# - m2_return est orientée à l’opposé du reste des actifs risqués,
#   ce qui suggère que la dynamique de liquidité n’est plus le facteur central
#   dans cette phase de normalisation monétaire.


# Les contributions sur l’axe 1 changent fortement selon les sous-périodes,
# ce qui indique que les facteurs dominants ne sont pas stables dans le temps.

# En 2020–2021, d_fed_rate et fsi_level pèsent très lourd sur l’axe 1 (environ 23 % chacun),
# ce qui est cohérent avec une période où politique monétaire et stress structurent davantage les marchés.

# En 2023–2024, fsi_level, btc_vol et or_return deviennent très importants sur l’axe 1 (environ 19 %, environ 16 % et environ 15 %),
# ce qui suggère un régime où le stress et la volatilité prennent plus de place, et où l’or apparaît plus structurant.

# En 2018–2019, infl_annual est très contributive sur l’axe 1 (environ 28 %),
# mais ce résultat doit être interprété avec prudence car l’inflation varie peu et la période est plus courte.

# ------------------------------------------------------------
# 3.5 Comparaison des contributions 
# ------------------------------------------------------------

data.frame(
  Variable   = colnames(X_acp_all),
  C2018_2019 = pca_2018_2019$var$contr[, 1],
  C2020_2021 = pca_2020_2021$var$contr[, 1],
  C2023_2024 = pca_2023_2024$var$contr[, 1]
)

# Conclusion générale
# - L’ACP montre que le Bitcoin n’est pas expliqué par un seul facteur macroéconomique,
#   mais par plusieurs dimensions qui changent selon le contexte économique.

# - Sur l’ensemble de la période , on distingue un axe lié aux conditions financières
#   et à la politique monétaire (FSI, taux FED, M2) et un autre axe plutôt lié
#   à l’appétit pour le risque et aux marchés financiers (S&P 500, VIX, dollar).

# - Les rendements du Bitcoin sont plus proches de ceux des actifs risqués
#   que des variables macro “classiques”, ce qui confirme que le Bitcoin
#   se comporte surtout comme un actif risqué sur la période étudiée.

# - La volatilité du Bitcoin apparaît comme une dimension spécifique :
#   elle est fortement liée au stress financier et devient centrale
#   lors des périodes de tension sur  les marchés.

# - L’analyse par sous-périodes montre que les facteurs dominants ne sont pas stables :
#   la liquidité et la politique monétaire jouent un rôle majeur pendant le QE,
#   alors que le stress et la volatilité deviennent plus importants
#   dans les phases de taux élevés.

# -L’inflation ne structure pas les premiers axes de l’ACP de manière claire,
# ce qui est cohérent avec les analyses précédentes montrant que le Bitcoin
#   n’est pas une couverture fiable contre l’inflation.

# - Dans l’ensemble, ces résultats montrent que le Bitcoin est bien connecté
#   à l’environnement macro-financier, mais que cette relation dépend fortement
#   du régime économique

