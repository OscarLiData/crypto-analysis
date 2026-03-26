# ============================================================
# Oscar LI — LES CRYPTOMONNAIES
# Dernière maj : 17 décembre 2025
# ============================================================



# Le choix de l’analyse bivariée est directement lié à l’objectif du projet,
# qui est de comprendre comment le Bitcoin évolue par rapport à son environnement macroéconomique et financier. 
# Cette étape permet de faire le lien entre
# l’analyse univariée, qui décrit chaque variable séparément,
# et l’analyse multivariée qui étudie l’ensemble des variables simultanément.

# Les variables utilisées correspondent aux trois canaux définis dans le projet.
# Le premier canal concerne la politique monétaire et la liquidité,
# avec la variation du taux directeur de la FED et la croissance de la masse
# monétaire M2 .
# Le deuxième canal est celui du stress financier et de l’appétit pour le risque,
# représenté par le VIX, le FSI et les rendements du S&P 500.
# Le troisième canal est celui de l’inflation, étudié séparément afin d’évaluer
# si le Bitcoin peut se comporter comme une couverture contre l’inflation.

# D’un point de vue plus technique, cette analyse nécessite un travail important
# de prétraitement des données. Les séries initiales n’ont pas toutes la même
# fréquence (quotidienne, mensuelle ou annuelle).
# Pour les rendre comparables, toutes les séries sont ramenées à une fréquence
# mensuelle, ce qui est cohérent avec une analyse macroéconomique .

# Pour les actifs financiers (Bitcoin, S&P 500, DXY),
# je conserve un prix de fin de mois et je calcule des rendements logarithmiques
# (log(P_t / P_{t-1})).
# Pour les variables macroéconomiques, j’utilise des transformations adaptées,
# comme la variation mensuelle du taux directeur de la FED
# ou la croissance logarithmique de M2, afin de travailler sur des séries plus
# stables et comparables.

# Le prétraitement inclut également la construction d’indicateurs spécifiques.
# Pour le Bitcoin, je distingue clairement le rendement et la volatilité.
# La volatilité mensuelle est calculée comme l’écart-type des rendements
# journaliers observés au sein de chaque mois,
# ce qui permet de mesurer le risque indépendamment de la performance moyenne .

# Sur cette base, je construis des jeux de données bivariés reliant
# le rendement du Bitcoin aux facteurs macro-financiers du projet,
# ainsi qu’un jeu de données spécifique dédié à l’analyse du stress financier,
# qui relie à la fois le rendement et la volatilité du Bitcoin
# aux indices FSI et VIX.

# L’analyse repose ensuite sur des outils statistiques simples,
# cohérents avec l’objectif exploratoire du projet.
# Je calcule des corrélations de Pearson afin de mesurer
# le sens et l’intensité des relations linéaires,
# puis je complète cette approche par des régressions linéaires simples
# estimées par moindres carrés ordinaires.

# Enfin, l’étude du canal inflation est traitée séparément
# afin de répondre à une question précise du projet :
# le Bitcoin peut-il être considéré comme une couverture contre l’inflation ?
# Cette approche permet de comparer les résultats obtenus pour le Bitcoin
# avec ceux de l’or, et de mieux situer le rôle du Bitcoin
# dans un contexte macroéconomique plus large .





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
#   3.10 Focus sur le stress : FSI/VIX vs volatilité BTC 
# 4. Analyse multivariée
#   4.1 ACP globale
#   4.2 ACP par sous-périodes
#   4.3 Comparaison des contributions
# 5. Exports CSV (graphiques pour compte-rendu)


# ============================================================
# 0. PACKAGES
# ============================================================
library(dplyr)
library(ggplot2)
library(tidyr)
library(lubridate)
library(quantmod)
library(zoo)

# ============================================================
# 1. CHARGEMENT DES DONNÉES
# ============================================================

# Toutes les variable sont quantitatives continues

# -BTC Kaggle
btc <- read.csv("~/Desktop/PROJET_CRYPTO/data/BTC.csv")
btc$date <- as.Date(btc$date)
# Prix du Bitcoin en dollars américains, utilisé pour calculer rendements et volatilité.

# - Or Kaggle
or <- read.csv("~/Desktop/PROJET_CRYPTO/data/or.csv")
or$date <- as.Date(or$Date)
# Prix de l’or en dollars américains (once), utilisé pour calculer rendements et volatilité.

# FEDFUNDS fred
fed <- read.csv("~/Desktop/PROJET_CRYPTO/data/FEDFUNDS.csv")
fed <- fed %>% rename(date = observation_date)
fed$date <- as.Date(fed$date)
# Taux directeur de la FED (FEDFUNDS) : orientation de la politique monétaire.

# VIX fred
vix <- read.csv("~/Desktop/PROJET_CRYPTO/data/VIXCLS.csv")
vix <- vix %>% rename(date = observation_date)
vix$date <- as.Date(vix$date)
# VIX : volatilité anticipée du marché actions US, proxy de stress de court terme.

# FSI fred
fsi <- read.csv("~/Desktop/PROJET_CRYPTO/data/FSI.csv")
fsi <- fsi %>% rename(date = observation_date)
fsi$date <- as.Date(fsi$date)
fsi <- fsi %>% rename(FSI = STLFSI4)
# FSI : stress macro-financier global (indice composite), positif = stress > moyenne historique.

# Inflation fred 
inflation <- read.csv("~/Desktop/PROJET_CRYPTO/data/inflation.csv")
inflation <- inflation %>% rename(date = observation_date)
inflation$date <- as.Date(inflation$date)
inflation <- inflation %>% rename(taux_inflation = FPCPITOTLZGUSA)
# Inflation : taux d’inflation (IPC), variation du niveau général des prix
# Taux annuel de 2011 à 2024

# S&P500
GSPC <- getSymbols("^GSPC", src = "yahoo", from = "2000-01-01", auto.assign = FALSE)
# S&P 500 : proxy de l’appétit pour le risque.

# DXY
DTWEXBGS <- getSymbols("DTWEXBGS", src = "FRED", auto.assign = FALSE)
# Dollar index large : force du dollar / conditions financières internationales.

# M2 fred
m2 <- read.csv("~/Desktop/PROJET_CRYPTO/data/M2SL.csv")
m2 <- m2 %>% rename(date = observation_date)
m2$date <- as.Date(m2$date)
# M2 : proxy de liquidité globale.

# ============================================================
# 2. ANALYSE BIVARIÉE
# ============================================================

# ------------------------------------------------------------
# 2.1 Construction des séries mensuelles et rendements
# ------------------------------------------------------------

# BTC mensuel (close + rendement log)
btc_mois <- btc %>%
  mutate(date = floor_date(date, "month")) %>%
  group_by(date) %>%
  summarise(close = last(close), .groups = "drop") %>%
  arrange(date) %>%
  mutate(btc_return = log(close / lag(close)))

# Volatilité mensuelle BTC : écart-type des rendements journaliers dans le mois
btc_vol_mois <- btc %>%
  arrange(date) %>%
  mutate(ret_j = c(NA, diff(log(close)))) %>%
  filter(!is.na(ret_j)) %>%
  mutate(date = floor_date(date, "month")) %>%
  group_by(date) %>%
  summarise(btc_vol = sd(ret_j, na.rm = TRUE), .groups = "drop") %>%
  arrange(date)

# FED mensuel
fed_mois <- fed %>%
  mutate(date = floor_date(date, "month")) %>%
  group_by(date) %>%
  summarise(fed_rate = mean(FEDFUNDS, na.rm = TRUE), .groups = "drop") %>%
  arrange(date) %>%
  mutate(d_fed_rate = fed_rate - lag(fed_rate))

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

# VIX mensuel (niveau + variation log)
vix_mois <- vix %>%
  mutate(date = floor_date(date, "month")) %>%
  group_by(date) %>%
  summarise(vix = mean(VIXCLS, na.rm = TRUE), .groups = "drop") %>%
  arrange(date) %>%
  mutate(vix_return = log(vix / lag(vix)))

# M2 mensuel (croissance log)
m2_mois <- m2 %>%
  mutate(date = floor_date(date, "month")) %>%
  group_by(date) %>%
  summarise(m2 = last(M2SL), .groups = "drop") %>%
  arrange(date) %>%
  mutate(m2_growth = log(m2 / lag(m2)))

# FSI mensuel (niveau)
fsi_mois <- fsi %>%
  mutate(date = floor_date(date, "month")) %>%
  group_by(date) %>%
  summarise(fsi = mean(FSI, na.rm = TRUE), .groups = "drop") %>%
  arrange(date)

# ------------------------------------------------------------
# 2.2 Dataframes bivariés
# ------------------------------------------------------------

# Bivarié "macro" (rendements BTC vs facteurs)
df_biv <- btc_mois %>%
  left_join(fed_mois,   by = "date") %>%
  left_join(m2_mois,    by = "date") %>%
  left_join(sp500_mois, by = "date") %>%
  left_join(dxy_mois,   by = "date") %>%
  left_join(vix_mois,   by = "date") %>%
  select(date, btc_return, d_fed_rate, m2_growth,
         sp500_return, dxy_return, vix_return) %>%
  na.omit()

X <- c("d_fed_rate", "m2_growth", "sp500_return", "dxy_return", "vix_return")

# Bivarié (stress & volatilité : FSI/VIX vs BTC)
df_q2 <- btc_mois %>%
  left_join(btc_vol_mois, by = "date") %>%
  left_join(fsi_mois,     by = "date") %>%
  left_join(vix_mois %>% select(date, vix), by = "date") %>%
  select(date, btc_return, btc_vol, fsi, vix) %>%
  na.omit()

# ============================================================
# 2.3 Corrélations (macro : BTC vs facteurs)
# ============================================================
corr <- sapply(X, function(x) cor(df_biv$btc_return, df_biv[[x]]))
corr

tests <- lapply(X, function(x) {
  ct <- cor.test(df_biv$btc_return, df_biv[[x]], method = "pearson")
  data.frame(X = x, cor = unname(ct$estimate), p_value = ct$p.value)
})
bind_rows(tests)

# ============================================================
# 2.4 Régressions linéaires simples (macro)
# ============================================================
reg <- lapply(X, function(x) {
  m <- lm(as.formula(paste("btc_return ~", x)), data = df_biv)
  s <- summary(m)
  data.frame(
    X = x,
    beta1 = coef(m)[2],
    p_value = s$coefficients[2, 4],
    R2 = s$r.squared
  )
})
bind_rows(reg)

# ============================================================
# 2.5 Graphiques bivariés (macro)
# ============================================================
plot_biv <- function(varx) {
  ggplot(df_biv, aes(x = .data[[varx]], y = btc_return)) +
    geom_point(alpha = 0.5) +
    geom_smooth(method = "lm", se = FALSE) +
    labs(title = paste("BTC vs", varx),
         x = varx,
         y = "btc_return") +
    theme_minimal()
}

plot_biv("d_fed_rate")
plot_biv("sp500_return")
plot_biv("dxy_return")
plot_biv("vix_return")
plot_biv("m2_growth")

# ============================================================
# 2.6 Variables qualitatives (macro)
# ============================================================
df_biv <- df_biv %>%
  mutate(
    regime_fed = case_when(
      d_fed_rate > 0  ~ "Resserrement",
      d_fed_rate < 0  ~ "Assouplissement",
      TRUE            ~ "Stable"
    ),
    regime_vix = case_when(
      vix_return > quantile(vix_return, 0.66) ~ "Volatilité élevée",
      vix_return < quantile(vix_return, 0.33) ~ "Volatilité faible",
      TRUE                                    ~ "Volatilité moyenne"
    ),
    regime_sp500 = ifelse(sp500_return > 0, "Marché haussier", "Marché baissier")
  )

# ============================================================
# 2.7 BTC vs régimes (macro)
# ============================================================
ggplot(df_biv, aes(x = regime_fed, y = btc_return)) +
  geom_boxplot() +
  labs(title = "Rendement du Bitcoin selon le régime monétaire",
       x = "Régime FED", y = "btc_return") +
  theme_minimal()

ggplot(df_biv, aes(x = regime_vix, y = btc_return)) +
  geom_boxplot() +
  labs(title = "Rendement du Bitcoin selon le régime de volatilité (VIX)",
       x = "Régime VIX", y = "btc_return") +
  theme_minimal()

# ============================================================
# 2.8 Qualitatif et qualitatif (macro)
# ============================================================
tab_regimes <- table(df_biv$regime_fed, df_biv$regime_sp500)

mosaicplot(
  tab_regimes,
  main = "Régime FED vs Phase du marché actions",
  xlab = "Régime FED",
  ylab = "Marché actions",
  color = TRUE
)

chisq.test(tab_regimes)

# ============================================================
# 2.9 Corrélations BTC–FED par cycles (macro)
# ============================================================
df_biv_cycles <- df_biv %>%
  mutate(
    cycle = case_when(
      date >= as.Date("2018-01-01") & date <  as.Date("2020-03-01") ~ "Cycle 1 : 2018–début 2020",
      date >= as.Date("2020-03-01") & date <= as.Date("2021-12-31") ~ "Cycle 2 : 2020–2021",
      date >= as.Date("2021-01-01") & date <= as.Date("2023-12-31") ~ "Cycle 3 : 2021–2023",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(cycle))

corr_cycles <- df_biv_cycles %>%
  group_by(cycle) %>%
  summarise(
    n_obs = n(),
    corr = cor(btc_return, d_fed_rate, use = "complete.obs"),
    p_value = cor.test(btc_return, d_fed_rate, method = "pearson")$p.value,
    .groups = "drop"
  ) %>%
  arrange(cycle)

print(corr_cycles)

# ============================================================
# 2.10 QUESTION 2 — STRESS FINANCIER (FSI) & VOLATILITÉ (VIX)
# ============================================================

# 2.10.1 Corrélations : rendements BTC
cor.test(df_q2$btc_return, df_q2$fsi, method = "pearson")
cor.test(df_q2$btc_return, df_q2$vix, method = "pearson")

# 2.10.2 Corrélations : volatilité BTC 
cor.test(df_q2$btc_vol, df_q2$fsi, method = "pearson")
cor.test(df_q2$btc_vol, df_q2$vix, method = "pearson")

# 2.10.3 Régressions simples : volatilité BTC ~ FSI / VIX
m_vol_fsi <- lm(btc_vol ~ fsi, data = df_q2)
m_vol_vix <- lm(btc_vol ~ vix, data = df_q2)

summary(m_vol_fsi)
summary(m_vol_vix)

# 2.10.4 Graphiques bivariés (FSI/VIX vs volatilité BTC)
ggplot(df_q2, aes(x = fsi, y = btc_vol)) +
  geom_point(alpha = 0.45) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(title = "Volatilité du Bitcoin vs FSI",
       x = "FSI (moyenne mensuelle)",
       y = "Volatilité BTC (écart-type intra-mois)") +
  theme_minimal()

ggplot(df_q2, aes(x = vix, y = btc_vol)) +
  geom_point(alpha = 0.45) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(title = "Volatilité du Bitcoin vs VIX",
       x = "VIX (moyenne mensuelle)",
       y = "Volatilité BTC (écart-type intra-mois)") +
  theme_minimal()

# 2.10.5 Corrélations roulantes (12 mois) : volatilité BTC et FSI/VIX
w <- 12
df_q2 <- df_q2 %>%
  arrange(date) %>%
  mutate(
    cor_roll_vol_fsi = zoo::rollapply(
      cbind(btc_vol, fsi), width = w,
      FUN = function(x) cor(x[,1], x[,2], use = "complete.obs"),
      by.column = FALSE, align = "right", fill = NA
    ),
    cor_roll_vol_vix = zoo::rollapply(
      cbind(btc_vol, vix), width = w,
      FUN = function(x) cor(x[,1], x[,2], use = "complete.obs"),
      by.column = FALSE, align = "right", fill = NA
    )
  )

ggplot(df_q2, aes(x = date, y = cor_roll_vol_fsi)) +
  geom_line() +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(title = "Corrélation roulante (12 mois) : volatilité BTC ↔ FSI",
       x = "Date", y = "Corrélation") +
  theme_minimal()

ggplot(df_q2, aes(x = date, y = cor_roll_vol_vix)) +
  geom_line() +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(title = "Corrélation roulante (12 mois) : volatilité BTC ↔ VIX",
       x = "Date", y = "Corrélation") +
  theme_minimal()

# 2.10.6 Régimes de stress (FSI>0) : comparaison de volatilité BTC
df_q2 <- df_q2 %>%
  mutate(regime_fsi = ifelse(fsi > 0, "Stress élevé (FSI>0)", "Stress faible (FSI<=0)"))

ggplot(df_q2, aes(x = regime_fsi, y = btc_vol)) +
  geom_boxplot() +
  labs(title = "Volatilité du Bitcoin selon le régime de stress (FSI)",
       x = "Régime FSI", y = "Volatilité BTC (intra-mois)") +
  theme_minimal()

# L’analyse bivariée menée entre la volatilité du Bitcoin et les indicateurs de stress financier (FSI) 
# et de volatilité de marché (VIX) ne met pas en évidence de relation linéaire significative sur l’ensemble de la période étudiée. Les coefficients estimés dans les régressions simples sont positifs, ce qui suggère qu’une hausse du 
# stress financier ou de la volatilité anticipée des marchés 
# actions est associée à une augmentation de la volatilité du Bitcoin, mais ces effets restent statistiquement non significatifs et faiblement explicatifs.
# Les corrélations roulantes montrent toutefois que cette relation varie fortement dans le temps. Des épisodes de corrélation positive marquée apparaissent
# lors de phases de stress systémique, tandis que d’autres périodes sont caractérisées par un découplage, voire une relation inverse. 
# Ces résultats suggèrent que la transmission du stress financier vers le marché des cryptomonnaies est intermittente et dépendante des régimes macro-financiers, plutôt qu’un phénomène structurel stable.

# ============================================================
# Régression conditionnelle (FSI > 0)
# ============================================================

df_q2_stress <- df_q2 %>%
  filter(fsi > 0)

nrow(df_q2_stress)   # pour vérifier la taille de l'échantillon

# Régression : volatilité BTC ~ FSI (uniquement en période de stress)
m_vol_fsi_stress <- lm(btc_vol ~ fsi, data = df_q2_stress)
summary(m_vol_fsi_stress)

# Régression : volatilité BTC ~ VIX (uniquement en période de stress)
m_vol_vix_stress <- lm(btc_vol ~ vix, data = df_q2_stress)
summary(m_vol_vix_stress)

# Lorsque l’analyse est restreinte aux périodes de stress financier élevé (FSI > 0), la relation entre la volatilité du Bitcoin et la volatilité anticipée des marchés actions devient significative. Le coefficient associé au VIX est positif et statistiquement significatif (p < 0,001), 
# et le modèle explique près d’un quart de la variance de la volatilité du Bitcoin. 
# Ce résultat suggère que la transmission du stress de marché vers le marché des cryptomonnaies opère principalement lors des épisodes de tension systémique, confirmant le caractère régime-dépendant de cette relation.


# 1) Fusion
btc_m2 <- btc_mois %>%
  select(date, close) %>%
  inner_join(m2 %>% select(date, M2SL), by = "date") %>%
  arrange(date) %>%
  filter(date >= as.Date("2023-01-01"))

# 2) Standardisation (z-score)
btc_m2 <- btc_m2 %>%
  mutate(
    btc_z = scale(close)[,1],
    m2_z  = scale(M2SL)[,1]
  )

# 3) Rebase visuelle (base 100)
btc_m2 <- btc_m2 %>%
  mutate(
    btc_vis = 100 + 10 * btc_z,
    m2_vis  = 100 + 10 * m2_z
  )

# 4) Graphique
ggplot(btc_m2, aes(x = date)) +
  geom_line(aes(y = btc_vis, color = "Bitcoin"), linewidth = 1) +
  geom_line(aes(y = m2_vis,  color = "M2"), linewidth = 1) +
  labs(
    title = "Bitcoin et liquidité globale",
    subtitle = "Séries standardisées (lecture en co-mouvements)",
    x = NULL,
    y = "Indice visuel",
    color = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  )

# Dataset final utilisé pour le graphique
btc_m2_export <- btc_m2 %>%
  select(
    date,
    btc_vis,
    m2_vis
  )

write.csv(
  btc_m2_export,
  file = "~/Desktop/PROJET_CRYPTO/data/BTC_M2_liquidite.csv",
  row.names = FALSE
)

# ============================================================
# 2.11 QUESTION 3 — BITCOIN ET INFLATION
# ============================================================

# ------------------------------------------------------------
# 2.11.1 Inflation mensuelle
# ------------------------------------------------------------

# Le dataset est en annuel de base

inflation_mois <- inflation %>%
  mutate(date = floor_date(date, "month")) %>%
  group_by(date) %>%
  summarise(
    inflation = mean(taux_inflation, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(date)

# ------------------------------------------------------------
# 2.11.2 BTC mensuel : rendements annualisés
# ------------------------------------------------------------

btc_inf <- btc_mois %>%
  select(date, btc_return) %>%
  mutate(
    btc_ret_ann = btc_return * 12   # annualisation cohérente (mensuel → annuel)
  )

# ------------------------------------------------------------
# 2.11.3 Fusion BTC – inflation
# ------------------------------------------------------------

df_inf <- btc_inf %>%
  inner_join(inflation_mois, by = "date") %>%
  na.omit()

# ------------------------------------------------------------
# 2.11.4 Corrélation BTC – inflation
# ------------------------------------------------------------

cor.test(
  df_inf$btc_ret_ann,
  df_inf$inflation,
  method = "pearson"
)
# Résultat de la régression BTC et inflation :
# - Le coefficient associé à l’inflation est très faible (0.054)
# - Il n’est pas statistiquement significatif (p-value = 0.91)
# - Le R² est quasi nul (0.1 %), le modèle n’explique pratiquement rien
# - L’inflation n’a donc pas de pouvoir explicatif sur les rendements du Bitcoin

# Interprétation :
# - Les variations de l’inflation ne se traduisent pas par des variations
#   systématiques des rendements du Bitcoin
# - Le Bitcoin ne se comporte pas comme une couverture contre l’inflation
# - Les performances du Bitcoin semblent découplées de la dynamique inflationniste
#   et davantage liées à d’autres facteurs.


# ------------------------------------------------------------
# 2.11.5 Régression bivariée
# ------------------------------------------------------------

m_inf <- lm(btc_ret_ann ~ inflation, data = df_inf)
summary(m_inf)

# ------------------------------------------------------------
# 2.11.6 Graphique bivarié
# ------------------------------------------------------------

ggplot(df_inf, aes(x = inflation, y = btc_ret_ann)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    title = "Rendement annualisé du Bitcoin et inflation",
    x = "Inflation (taux annuel)",
    y = "Rendement BTC annualisé"
  ) +
  theme_minimal()

# Lecture du graphique BTC – inflation :
# - Les points sont très dispersés, sans structure claire
# - La droite de régression est presque horizontale
# - Cela confirme l’absence de relation linéaire entre inflation et rendement du Bitcoin

# Interprétation :
# - Le rendement annualisé du Bitcoin ne réagit pas de manière systématique
#   aux variations du taux d’inflation
# - Des rendements positifs comme négatifs sont observés pour des niveaux
#   d’inflation similaires
# - Le Bitcoin ne se comporte pas comme un actif de couverture inflation

# Conclusion graphique :
# - Le lien inflation – Bitcoin est faible, instable et non structuré

# ------------------------------------------------------------
# 2.11.7 Analyse par régimes d’inflation
# ------------------------------------------------------------

# Création de 3 régimes (faible / moyen / élevé)
q33 <- quantile(df_inf$inflation, 1/3, na.rm = TRUE)
q66 <- quantile(df_inf$inflation, 2/3, na.rm = TRUE)

df_inf <- df_inf %>%
  mutate(
    regime_inflation = case_when(
      inflation <= q33 ~ "Inflation faible",
      inflation <= q66 ~ "Inflation moyenne",
      TRUE             ~ "Inflation élevée"
    )
  )

# Statistiques simples par régime
stats_regimes_inf <- df_inf %>%
  group_by(regime_inflation) %>%
  summarise(
    n = n(),
    mean_btc = mean(btc_ret_ann, na.rm = TRUE),
    sd_btc = sd(btc_ret_ann, na.rm = TRUE),
    mean_infl = mean(inflation, na.rm = TRUE),
    .groups = "drop"
  )

stats_regimes_inf


# Volatilité très élevée dans tous les régimes
# - sd_btc entre ~2.3 et ~3.8
# Les différences de moyennes peuvent venir du bruit, pas d’un effet inflation

# Interprétation :
# - Le Bitcoin ne montre pas de comportement stable de couverture inflation
# - On observe des rendements très variables quel que soit le niveau d’inflation
# - Au mieux, il peut y avoir des épisodes favorables en inflation élevée,
#   mais ce n’est pas régulier ni robuste avec si peu d’observations

# Conclusion : il n'y a définitivement pas de lien entre Bitcoin et inflation même en période de forte inflation 


# Boxplot BTC selon régimes d’inflation
ggplot(df_inf, aes(x = regime_inflation, y = btc_ret_ann)) +
  geom_boxplot() +
  labs(
    title = "Rendement BTC annualisé selon le régime d’inflation",
    x = "Régime d’inflation",
    y = "Rendement BTC annualisé"
  ) +
  theme_minimal()

# - Les distributions des rendements BTC se chevauchent fortement
#   entre les trois régimes d’inflation
# - Il n’y a pas de décalage clair et systématique des rendements
#   lorsque l’inflation passe d’un régime faible à élevé

# Détail par régime :
# - Inflation élevée : rendements médians positifs mais très dispersés
# - Inflation faible : forte volatilité, avec des rendements positifs et négatifs
# - Inflation moyenne : médiane légèrement négative, dispersion comparable

# Interprétation économique :
# - Le niveau d’inflation ne permet pas de discriminer clairement
#   les performances du Bitcoin
# - La variabilité intra-régime est plus forte que les différences
#   entre régimes
# - Le Bitcoin ne présente pas un comportement typique de couverture
#   inflation, contrairement à ce qui est observé pour l’or

# Conclusion graphique :
# - L’effet inflation sur les rendements du Bitcoin est faible,
#   instable et non structuré


# ============================================================
# 2.12 QUESTION 3 — OR ET INFLATION 
# ============================================================

# ------------------------------------------------------------
# 2.12.1 Inflation mensuelle
# ------------------------------------------------------------

# Le dataset est en annuel de base
inflation_mois <- inflation %>%
  mutate(date = floor_date(date, "month")) %>%
  group_by(date) %>%
  summarise(
    inflation = mean(taux_inflation, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(date)

# ------------------------------------------------------------
# 2.12.2 OR mensuel 
# ------------------------------------------------------------

# Nettoyage des données de l’or :
# - Renommage des colonnes pour cohérence (date, close_or)
# - Conversion de la date au bon format
# - Tri chronologique
or_clean <- or %>%
  rename(close_or = Close) %>%
  mutate(date = as.Date(date)) %>%
  arrange(date)

# Construction de la série mensuelle de l’or :
# - Passage du journalier au mensuel
# - Conservation du dernier prix du mois (close)
# - Calcul du rendement logarithmique mensuel
or_mois <- or_clean %>%
  mutate(date = floor_date(date, "month")) %>%
  group_by(date) %>%
  summarise(close_or = last(close_or), .groups = "drop") %>%
  arrange(date) %>%
  mutate(or_return = log(close_or / lag(close_or)))

# Annualisation des rendements de l’or :
# - Rendement mensuel × 12
# - Permet une comparaison directe avec l’inflation annuelle
or_inf <- or_mois %>%
  select(date, or_return) %>%
  mutate(or_ret_ann = or_return * 12)


# ------------------------------------------------------------
# 2.12.3 Fusion OR – inflation
# ------------------------------------------------------------

df_or_inf <- or_inf %>%
  inner_join(inflation_mois, by = "date") %>%
  na.omit()

# ------------------------------------------------------------
# 2.12.4 Corrélation OR – inflation
# ------------------------------------------------------------

cor.test(
  df_or_inf$or_ret_ann,
  df_or_inf$inflation,
  method = "pearson"
)

# Commentaire :
# - La corrélation est négative et relativement forte (~ -0.68)
# - Elle est statistiquement significative (p-value ≈ 0.03)
# - Quand l’inflation augmente, les rendements de l’or ont tendance à diminuer
# - Ce résultat va à l’encontre de l’idée d’un hedge inflation mécanique à court terme
# - Attention toutefois à la taille très réduite de l’échantillon


# ------------------------------------------------------------
# 2.12.5 Régression bivariée
# ------------------------------------------------------------

m_or_inf <- lm(or_ret_ann ~ inflation, data = df_or_inf)
summary(m_or_inf)

# Commentaire :
# - Le coefficient de l’inflation est négatif (-0.13) et significatif
# - Une hausse de l’inflation est associée à une baisse du rendement de l’or
# - Le modèle explique environ 46 % de la variabilité des rendements de l’or
# - Le résultat est économiquement interprétable mais fragile
# - L’or ne réagit pas positivement à l’inflation sur cette période précise


# ------------------------------------------------------------
# 2.12.6 Graphique bivarié
# ------------------------------------------------------------

ggplot(df_or_inf, aes(x = inflation, y = or_ret_ann)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    title = "Rendement annualisé de l’or et inflation",
    x = "Inflation (taux annuel)",
    y = "Rendement or annualisé"
  ) +
  theme_minimal()


# ------------------------------------------------------------
# 2.12.7 Analyse par régimes d’inflation
# ------------------------------------------------------------

q33_or <- quantile(df_or_inf$inflation, 1/3, na.rm = TRUE)
q66_or <- quantile(df_or_inf$inflation, 2/3, na.rm = TRUE)

df_or_inf <- df_or_inf %>%
  mutate(
    regime_inflation = case_when(
      inflation <= q33_or ~ "Inflation faible",
      inflation <= q66_or ~ "Inflation moyenne",
      TRUE                ~ "Inflation élevée"
    )
  )

# Statistiques simples par régime
stats_regimes_or <- df_or_inf %>%
  group_by(regime_inflation) %>%
  summarise(
    n = n(),
    mean_or = mean(or_ret_ann, na.rm = TRUE),
    sd_or = sd(or_ret_ann, na.rm = TRUE),
    mean_infl = mean(inflation, na.rm = TRUE),
    .groups = "drop"
  )

stats_regimes_or

# Commentaire :
# - Le rendement moyen de l’or diminue quand on passe d’une inflation faible
#   à une inflation élevée
# - La volatilité augmente avec le niveau d’inflation
# - Ces résultats suggèrent que l’or ne protège pas systématiquement
#   contre l’inflation à court terme


# Boxplot OR selon régimes d’inflation
ggplot(df_or_inf, aes(x = regime_inflation, y = or_ret_ann)) +
  geom_boxplot() +
  labs(
    title = "Rendement de l’or annualisé selon le régime d’inflation",
    x = "Régime d’inflation",
    y = "Rendement or annualisé"
  ) +
  theme_minimal()

# - Les distributions des rendements de l’or diffèrent visuellement
#   selon le régime d’inflation
# - En inflation faible, les rendements de l’or sont globalement plus élevés
#   et plus concentrés autour de valeurs positives

# Détail par régime :
# - Inflation faible : rendements médians positifs et relativement stables
# - Inflation moyenne : rendements positifs mais plus dispersés
# - Inflation élevée : rendements plus faibles, parfois négatifs,
#   avec une forte variabilité

# Interprétation :
# - L’or semble offrir de meilleurs rendements en environnement
#   d’inflation faible à modérée
# - Son rôle de protection apparaît davantage lié à la stabilité macroéconomique
#   qu’au niveau élevé de l’inflation

# Conclusion graphique :
# - L’or n’est pas une couverture inflation de court terme systématique
# - Son comportement reste plus stable et lisible que celui du Bitcoin,
#   mais dépend fortement du régime macroéconomique






# LISTE DE DATASETS À EXPORTER POUR LES GRAPHIQUES DU COMPTE-RENDU POUR LA QUESTION 2

write.csv(
  fsi_mois %>% select(date, fsi),
  file = "~/Desktop/PROJET_CRYPTO/data/fsi_temps.csv",
  row.names = FALSE
)
write.csv(
  btc_vol_mois %>% select(date, btc_vol),
  file = "~/Desktop/PROJET_CRYPTO/data/btc_vol_temps.csv",
  row.names = FALSE
)
write.csv(
  btc_vol_mois %>% select(btc_vol),
  file = "~/Desktop/PROJET_CRYPTO/data/btc_vol_distribution.csv",
  row.names = FALSE
)
btc_vol_regime_fsi <- df_q2 %>%
  mutate(regime_fsi = ifelse(fsi > 0, "Stress élevé", "Stress faible")) %>%
  select(regime_fsi, btc_vol)

write.csv(
  btc_vol_regime_fsi,
  file = "~/Desktop/PROJET_CRYPTO/data/btc_vol_par_stress.csv",
  row.names = FALSE
)
btc_vol_vix_stress <- df_q2 %>%
  filter(fsi > 0) %>%
  select(vix, btc_vol)

btc_vol_vix_stress <- df_q2 %>%
  filter(fsi > 0) %>%
  select(vix, btc_vol)

write.csv(
  btc_vol_vix_stress,
  file = "~/Desktop/PROJET_CRYPTO/data/btc_vol_vs_vix_stress.csv",
  row.names = FALSE
)

sp500_vol <- sp500_mois %>%
  mutate(sp500_vol = abs(sp500_return)) %>%
  select(date, sp500_vol)

write.csv(
  sp500_vol,
  file = "~/Desktop/PROJET_CRYPTO/data/sp500_vol.csv",
  row.names = FALSE
)

# Comparaison Bitcoin et Inflation 

# Dataset pour le nuage de points BTC et inflation
btc_infl_scatter <- df_inf %>%
  select(
    date,
    inflation,
    btc_ret_ann
  )
btc
write.csv(
  btc_infl_scatter,
  "~/Desktop/PROJET_CRYPTO/data/nuage_bitcoin_inflation.csv",
  row.names = FALSE
)

nuage_or_inflation <- df_or_inf %>%
  select(date, inflation, or_ret_ann) %>%
  na.omit()

write.csv(
  nuage_or_inflation,
  "~/Desktop/PROJET_CRYPTO/data/nuage_or_inflation.csv",
  row.names = FALSE
)

library(ggplot2)

#  données régionales (estimation basée sur adoption Chainalysis 2025)
crypto_region <- data.frame(
  region = c(
    "Asie-Pacifique",
    "Amérique Latine",
    "Afrique subsaharienne",
    "Europe",
    "MENA",
    "Amérique du Nord"
  ),
  adoption_growth = c(69, 63, 52, 42, 33, 30)  # en % YOY (estimé)
)

ggplot(crypto_region, aes(x = region, y = adoption_growth, fill = region)) +
  geom_col() +
  labs(
    title = "Croissance de l’adoption des cryptomonnaies par région (2025)",
    x = "Région",
    y = "Croissance adoption YOY (%)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")


# Export CSV
write.csv(
  crypto_region,
  "~/Desktop/PROJET_CRYPTO/data/adoption_crypto_par_region.csv",
  row.names = FALSE
)


