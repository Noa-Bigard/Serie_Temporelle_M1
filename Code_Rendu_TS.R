#Librairie utilisées :
library(tidyverse)
library(readxl) # lire les fichiers excel
library(dplyr)  #L'opérateur "pipe" %>%, fonctions "mutate", "filter"...
library(tidyquant) # données financières
library(ggfortify) # package "autoplot"
library(ggplot2) # graphiques jolies
library(tseries) # test de Phillips-Perron, test KPSS, Test de Jarque-Bera
library(urca) # test de ADF
library(forecast) # ggAcf, ggPacf
library(gridExtra) # poser ensemble les graphiques (dans ce code ggAcf, ggPacf)
library(broom) # Tableaux des résultats pour ARIMA
library(lmtest) # test de DW
library(FinTS) # test ARCH
library(rugarch) # Garch model

#Chemin pour les bases de données :
setwd("C:/users/Alix/Desktop/M1/TS/Données")

#Base de données initiales
df = read.csv2("AAA.csv")

#Statistique de commerce international de marchandises de la France 
#de 1970 à 2024, avec des observations mensuelles en millard d'$, 
#taux de change converti et corrigé des variations saisonnières 
#et des effets de calendrier

###############################################
######Données et Représentation graphique######
###############################################


#Rename de la colonne X en Date
colnames(df)[1]="Date"

# Convertir les colonnes en format approprié
df$Date <- as.Date(df$Date, format="%m%Y")
df$Balance <- as.numeric(gsub(",", ".", df$Balance))

# Création d'un index numérique pour la représentation graphique
df$Date <- 1:nrow(df)

# Créer le graphique avec ggplot2
ggplot(df, aes(x = Date, y = Balance)) +
  geom_line(color = "black") +
  labs(title = "Évolution de la balance commerciale de la France de 1970 à 2022", 
       x = "Année", y = "Solde de la Balance Commerciale") +
  theme_minimal()

###############################################
############Test de racine unitaire###########
###############################################

# Réalisation d'un test de Dickey Fuller.
ADF = ur.df(df$Balance,type="trend",selectlags = "BIC")
summary(ADF)

#Sans la tendance, selon les résultats
ADF2 = ur.df(df$Balance,type = 'drift',selectlags = "BIC")
summary(ADF2)

#Sans le constante, selon les résultats
ADF3 = ur.df(df$Balance,type = 'none',selectlags = "BIC")
summary(ADF3)


# Extraction des résidus de la régression du test ADF
#residuals_df <- ADF@res
#residuals_df <- ADF2@res
residuals_df <- ADF3@res

# Graphique des résidus
#residuals_plot <- ggplot(data = data.frame(Temps = 1:length(residuals_df), Résidus = residuals_df), 
  #                   aes(x = Temps, y = Résidus)) +
  # geom_line(color = "black") +
  # geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
  # ggtitle("Résidus de la régression ADF") +
  # xlab("Temps") +
  # ylab("Résidus") +
  # theme_minimal()

#residuals_plot


# Mise en formet série temporelle
balance_ts <- ts(df$Balance, start = c(1970, 1), frequency = 12)

# Graphiques de la corrélogramme et corrélogramme partiel pour la Balance Commerciale
acf_plot <- ggAcf(balance_ts, lag.max = 50) + theme_bw() + ggtitle("Corrélogramme de l’évolution de la variation du solde commercial de la France")
acf_plot


pacf_plot <- ggPacf(balance_ts, lag.max = 50) + theme_bw() + ggtitle("Corrélogramme partiel de l’évolution de la variation du solde commercial de la France")
pacf_plot


#grid.arrange(acf_plot, pacf_plot, ncol = 2)



# Graphiques de l'ACF et PACF des résidus
# acf_plot <- ggAcf(residuals_df) + ggtitle("Autocorrélations des résidus")
# pacf_plot <- ggPacf(residuals_df) + ggtitle("Autocorrélations partielles des résidus")

# Affichage des graphiques
# grid.arrange(residuals_plot, acf_plot, pacf_plot, nrow = 2)


#Test stationnarité
pp_test <- pp.test(balance_ts)
print(pp_test)
#Test nul, on le prend pas car on voit comme la série est non stationnaire#


# Teste si la série est stationnaire autour d'une tendance
kpss_test <- kpss.test(balance_ts, null = "Trend") 
print(kpss_test)


###############################################
####Stationarisation de la série temporelle####
###############################################

balance_ts.diff <- diff(balance_ts)

# Vérifier la série différenciée
plot(balance_ts.diff, type = "l", main = "Balance différenciée")


#Test ADF pour la stationnarité
ADFdiff = ur.df(balance_ts.diff,type="trend",selectlags = "BIC")
summary(ADFdiff)
#Série stationnaire mais pas de tendance significative

ADFdiff = ur.df(balance_ts.diff,type="drift",selectlags = "BIC")
summary(ADFdiff)
#Constante non significative

ADFdiff = ur.df(balance_ts.diff,type="none",selectlags = "BIC")
summary(ADFdiff)

#Constat : Serie stationnaire sans constante ni tendance

# residualsdiff=ADFdiff@res

# residualsdiff_plot <- ggplot(data = data.frame(Temps = 1:length(residualsdiff), Résidus = residualsdiff), 
#                      aes(x = Temps, y = Résidus)) +
# geom_line(color = "black") +
# geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
# ggtitle("Résidus de la régression ADFdiff") +
# xlab("Temps") +
# ylab("Résidus") +
# theme_minimal()

# residualsdiff_plot

# ACF et PACF 
acf_plot <- ggAcf(balance_ts.diff, lag.max = 50) + theme_bw() + ggtitle("Corrélogramme stationnarisé de la variation du solde commercial de la France")
acf_plot 

pacf_plot <- ggPacf(balance_ts.diff, lag.max = 50) + theme_bw() + ggtitle("Corrélogramme partiel stationnarisé de la variation du solde commercial de la France")
pacf_plot


# Disposer les graphiques côte à côte
#grid.arrange(acf_plot, pacf_plot, ncol = 2)

# ACF et PACF des résidus
#acf_plot <- ggAcf(residualsdiff) + ggtitle("Autocorrélations des résidus")
#pacf_plot <- ggPacf(residualsdiff) + ggtitle("Autocorrélations partielles des résidus")

# Affichage des graphiques 
#grid.arrange(residuals_plot, acf_plot, pacf_plot, nrow = 2)

#Philips Perron test
pp_testdiff=pp.test(balance_ts.diff)
print(pp_testdiff)

#KPSS test
kpss_testdiff=kpss.test(balance_ts.diff)
print(kpss_testdiff)

###############################################
###############Identification##################
###############################################

# Dans le PACF on observe une chute brutale après le lag 1, nous conduisant à considérer un processus AR(1). 
#Malgré tout, nous ne voulons pas ignorer les deux lag suivants qui paraissent significatifs également et donc nous 
# allons également considérer un processus AR(3)

# Dans le ACF, chute brutale après le lag 1, conduisant à un processus MA 1.

# Nous allons tester les 5 modèles suivants : MA(1), AR(1), ARMA(1,1), AR(3), ARMA(3,1)

###############################################
################Estimation#####################
###############################################

ARIMA00_BC = arima(balance_ts.diff, order = c(0, 0, 0)) ## Analyse du processus sans AR et MA
summary(ARIMA00_BC)
ARIMA10_BC = arima(balance_ts.diff, order = c(1, 0, 0)) ## Analyse du processus AR(1)
summary(ARIMA10_BC)
ARIMA01_BC = arima(balance_ts.diff, order = c(0, 0, 1)) ## Analyse du processus MA(1)
summary(ARIMA01_BC)
ARIMA11_BC = arima(balance_ts.diff, order = c(1, 0, 1)) ## Analyse du processus ARMA(1,1)
summary(ARIMA11_BC)
ARIMA02_BC = arima(balance_ts.diff, order = c(0, 0, 2)) ## Analyse du processus MA(2)
summary(ARIMA02_BC)
ARIMA22_BC = arima(balance_ts.diff, order = c(2, 0, 2)) ## Analyse du processus ARMA(2,2)
summary(ARIMA22_BC)
ARIMA21_BC = arima(balance_ts.diff, order = c(2, 0, 1)) ## Analyse du processus ARMA(2,1)
summary(ARIMA21_BC)

ARIMA30_BC = arima(balance_ts.diff, order = c(3, 0, 0)) ## Analyse du processus AR(3)
summary(ARIMA30_BC)
ARIMA31_BC = arima(balance_ts.diff, order = c(3, 0, 1)) ## Analyse du processus ARMA(3,1)
summary(ARIMA31_BC)

models = list(AR1 =ARIMA10_BC, AR3 = ARIMA30_BC , MA1 = ARIMA01_BC, 
              MA2 = ARIMA02_BC, ARMA11 = ARIMA11_BC,ARMA21 = ARIMA21_BC,
              ARMA22 = ARIMA22_BC, ARMA31 = ARIMA31_BC )

sapply(models,AIC)
sapply(models,BIC)

# Ouais le MA(1) pete sa mère
# On considère le processus MA(1)

##########################################################################################
##Validation : Tester l’autocorrélation, l’homoscédasticité, et la normalité des résidus##
##########################################################################################

#Test d'autocorrélation : Box-Ljung test
Box.test(residuals(ARIMA01_BC), type="Ljung-Box") # Test de Ljung-Box pour MA(1)
#p-value > 0.05 donc autocorrélation dans les résidus

#Homoscédasticité
Box.test(residuals(ARIMA01_BC)^2, type="Ljung-Box") # Test de Ljung-Box pour MA(1) avec résidus au carré

#Normalité
shapiro.test(residuals(ARIMA01_BC)) # Test de normalité pour MA(1)


###############################################
################Prévision######################
###############################################

# Prévisions pour les 5 prochaines années avec le meilleur modèle

forecast_MA1 <- forecast(ARIMA01_BC, h=60) # Prévisions pour les 5 prochaines années
print(forecast_MA1) # Afficher les prévisions
plot(forecast_MA1)
