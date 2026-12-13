setwd("~/Desktop/Master Économie Appliquée/Semestre 3/Modeles non linéaires /Projet")

library(dplyr)
library(tidyr)
library(tseries)
library(tsibble)
library(moments)


data <- read.csv("DEXUSUK-2.csv")

# Transformer des date et supprimer NA
data <- data %>%
  mutate(DATE = as.Date(observation_date)) %>%
  drop_na()

# Fin de période trimestrielle : on garde la dernière date de chaque trimestre comme dans l'article 
quarterly <- data %>%
  mutate(Quarter = yearquarter(observation_date)) %>%
  group_by(Quarter) %>%
  slice_tail(n = 1) %>%   # prend la dernière observation du trimestre
  ungroup()

# transformation de la variable comme dans l'article 
quarterly <- quarterly %>%
  mutate(
    ln_rate = log(DEXUSUK),
    pct_change = 100 * (ln_rate - lag(ln_rate))
  )


quarterly_study <- quarterly %>%
  filter(Quarter >= yearquarter("1973 Q4"),
         Quarter <= yearquarter("1988 Q1"))



y_uk1 <- ts(quarterly_study$pct_change,
           start = c(1973, 4),
           frequency = 4)
y_uk <- na.omit(y_uk1)

# Statistiques descriptives
desc_base <- tibble(
  n          = sum(!is.na(y_uk)),
  mean       = mean(y_uk, na.rm=TRUE),            
  median     = median(y_uk, na.rm=TRUE),          
  sd         = sd(y_uk, na.rm=TRUE),              
  mad        = mad(y_uk, na.rm=TRUE),             
  min        = min(y_uk, na.rm=TRUE),             
  q25        = quantile(y_uk, .25, na.rm=TRUE),   # le premier quartile est de -4,61%
  q75        = quantile(y_uk, .75, na.rm=TRUE),   # le 3éme est de 2,55% 
  max        = max(y_uk, na.rm=TRUE),             
  iqr        = IQR(y_uk, na.rm=TRUE),
  pos_share  = mean(y_uk > 0, na.rm=TRUE),        # part d'observations > 0, on a donc legerement plus d'observations + que - 
  zero_share = mean(y_uk == 0, na.rm=TRUE)        # = 0 pas de rendements nuls 
)

# moyenne legerement négative mais une médiane positive, on a donc plus de périodes positives que négatives 
# on a un écart-type de de 5,55 donc une volatilité de 5,55% 
# on possede un min de -14,56% et un max de 14,90 => amplitudes assez symétriques, avec un creux postif un peu plus marqué.
# IQR = 7.17 → la moitié centrale des rendements est entre Q25 ≈ −3.79% et Q75 ≈ +3.87%.



plot(y_uk, main="Variation en % du log du taux de change du $ au £", type="l",ylab="Variation en %",xlab="Année",
     sub="Source. Federal reserve bank of St Louis")
# Interpretation dans le rapport 

hist(y_uk, main="Histogramme de la variable variation en % du log du taux de change du $ au £", type="l",ylab="Frequence",xlab="Variation en % du log du taux de change du $ au £")
# Interpretation dans le rapport 

adf.test(y_uk)
# série non stationnaire car p-value sup à 1,5 et 10% 

acf(y_uk,main="ACF de la variation en % du log du taux de change")
# les rendements sont peu corrélés entre eux car c'est seulement en t=0 ou la barre n'est pas dans le seuil 


Box.test(y_uk, lag=20, type = "Ljung-Box")
# Il existe de pas l’autocorrélation globale dans les rendements quand on considère les 20 premiers retards à 1%.

for(retard in 1:20) {
  LB<-Box.test(y_uk, lag = retard, type=c("Ljung-Box"))
  print(paste0("lag", as.character(retard),
               " , LB =", as.character(round(unname(LB$statistic),2)),
               " , p=", as.character(round(LB$p.value,3))
  ))
}
# 1 à 15 toutes les p-value sont sup à 5% donc pas d'auto-correlation mais à partir de l'ordre 16 oui il y a de l'autocorrélation 

# rendements 
# ici la varaible est deja le rendement de taux de change il n'est donc pas nécessaire de déterminer les rendements en revanche 
# on peut mettre la variable au carré pour voir si les rendements au carré sont bien autocorrélé entre eux sachant que les rendements aux carrés sont des mesures de bruitée et de variance 
y_carre<-y_uk^2
acf(y_carre,main="ACF des rendements au carre")
# les bornes sont assez grandes dans les 2 ACF car elles sont mesurée en fonction du nombre d'observations, plus le nbr d'obs est grand plus les bornes seront réduites 
# Tout comme les rendements, les rendements^2 sont peu corréle entre eux 

# on peut faire un test de ljung box pour mesurer l'autocorrélation à l'ordre k
Box.test(y_carre, lag=20, type = "Ljung-Box")
# ici on accepte H0 il n'y a pas d'autocorrélation des résidus au carré, la variance conditionnelle est donc à peu prés constante
# Donc un AR/MA/ARMA à variance constante suffit

for(retard in 1:20) {
  LB<-Box.test(y_carre, lag = retard, type=c("Ljung-Box"))
  print(paste0("lag", as.character(retard),
               " , LB =", as.character(round(unname(LB$statistic),2)),
               " , p=", as.character(round(LB$p.value,3))
  ))
}
# toutes les p-value sont > à 10% on accepte H0 => pas d'autocorrélation 

#asymétrie des rendements 
agostino.test(y_uk)
# p-value > à 1% donc il n'y a pas d'asymétrie 
# Skew est legerment positif mais pas significatif, pas d'asymétrie detectable 

K_k = moments::kurtosis(y_uk)
K_k -3
# permet de vérifier l'aplatissement de la série 
# on a ici un kurtose totale de 3,10 et un kurtose excedentaire de 0,10
# distribution légèrement leptokurtique : un petit pic central un peu plus marqué et queues un peu plus épaisses qu’une normale.

plot(y_carre, type='l', main="Volatilité", ylab="variation en % du log du taux de change au carré", xlab="Année", caption="Source. Federal reserve bank of St Louis")
# Interpretation dans le rapport 

# utiliser la cette formule va permettre de rendre la série stationnaire 
diff_y <- diff(y_uk)
adf.test(diff_y)
# ici la série est bien stationnaire car ca p-value est bien inférieur à 1,5 et 10% 

pacf(diff_y,main="PACF de la variation en % du log du taux de change",lag.max = 12)
# graphique presentant l'autocorrélation partiel de la variation en pourcentage du log du taux de change
# il nous montres que nous allons estimer un modele AR(1) car ce modele se base uniquement sur le retard 1 (lag 1) pour prédire la série à un moment donné, ce qui est en accord avec le PACF qui montre une seule corrélation significative au lag 1.

acf(diff_y,main= "ACF de variation en % du log du taux de change",lag.max = 12)
# on va estimer un modele MA(1), ici l'autocorrélation à lag 1 est significativement positive, ce qui pourrait suggérer un effet de moyenne mobile. 
# Cependant, après le lag 1, les valeurs de l'ACF sont proches de zéro, ce qui est également typique d'un modèle MA(1)


# Le 3éme modele qui va etre estimé est un modele ARMA (somme des 2 modeles), 

# on va tester le 1er retard de AR pour voir s'il est singifiatif et le 1er retard pour MA. S'il ne le sont pas alors on recule jusqu'à ce que la valeur soit significatifs 
# modele ARMA(1,0,0): 1= coefficient de AR, 0 = veut dire que la série est stationnaire et 0=  coeff de MA 
(ar1<-arima(diff_y,c(1,0,0)))

res_ar1<-residuals(ar1)

for(retard in 1:12) {
  LB<-Box.test(res_ar1, lag = retard, type=c("Ljung-Box"))
  print(paste0("lag", as.character(retard),
               " , LB =", as.character(round(unname(LB$statistic),2)),
               " , p=", as.character(round(LB$p.value,3))
  ))
}

# on divise -0,3628/0,1298 le résultat est supérieur à 1,96 donc c'est bien significatif. 
# On determine maintenait si tous les résidus sont significatif on voit que non donc le modele AR(1) n'est pas bon, 
# certains résidus sont auto-corréles entre eux car il y a des p inférieur à 5% 
# aic = 369.97
# le modele n'est donc pas bon 

# Modele MA(0,0,1): 0 = coefficient de AR, 0 = veut dire que la série est stationnaire et 1 =  coeff de MA 
(ma1<-arima(diff_y,c(0,0,1)))

res_ma1<-residuals(ma1)

for(retard in 1:12) {
  LB<-Box.test(res_ma1, lag = retard, type=c("Ljung-Box"))
  print(paste0("lag", as.character(retard),
               " , LB =", as.character(round(unname(LB$statistic),2)),
               " , p=", as.character(round(LB$p.value,3))
  ))
}
# on divise -0,7789/0,1105 le résultat est supérieur à 1,96 donc c'est bien significatif. 
# On détermine maintenant si tous les résidus sont significatifs. On voit que non donc le modèle MA(1) est donc bon, tous les résidus ne sont pas auto-corrélés entre eux car il n'y a pas de p-values inférieures à 5%, 
# les résidus sont donc des bruits blancs. On peut donc garder le modele 
# aic = 357,02


# Modele ARMA(1,0,1): 1 = coefficient de AR, 0 = veut dire que la série est stationnaire et 1 =  coeff de MA 
(arma11<-arima(diff_y,c(1,0,1)))

res_arma11<-residuals(arma11)

for(retard in 1:12) {
  LB<-Box.test(res_arma11, lag = retard, type=c("Ljung-Box"))
  print(paste0("lag", as.character(retard),
               " , LB =", as.character(round(unname(LB$statistic),2)),
               " , p=", as.character(round(LB$p.value,3))
  ))
}

# Le coeff ma1 est significatif car lorsque l'on divise -1/0,0673, la valeur est bien supérieure à 1,96 
# pareil pour ar1 le coeff est supérieur à 1,96, on a donc un modele arma(1,0,1) 
# Aic= 357,05
# On détermine maintenant si tous les résidus sont significatifs. On voit que oui donc le modèle ARMA(1,0,1) est donc bon, les résidus sont pas auto-corrélés entre eux car il y a aucunes des p-values inférieures à 5%, 
# les résidus sont des bruit blancs. 

# Choix entre MA(1) et ARMA(1,0,1)
# Nous avons donc 2 modèles, ARMA(1,0,1) et MA(1). Pour déterminer lequel choisir on regarde les AIC. 
# Le AIC de ARMA(0,0,1) est de (357,05) et celui de MA(1) est de (357,02) 
# On prend le AIC des 2 modeles que nous allons comparer avec celui du Markov switching 


# Modele MS
library(MSwM)
library(tidyverse)


# Modèle de base : intercept only
mod0 <- lm(y_uk ~ 1)
summary(mod0)

# Estimation Markov Switching : 2 régimes
mod.msm1 <- msmFit(mod0, k = 2, p = 0 , sw = c(TRUE, FALSE), control = list(parallel = FALSE))
summary(mod.msm1)

# interpretation: 
# dans le régime 1: le signe du coef est négatif est significatif à 1% donc on constate une baisse de la livre et une appréciation du dollar
# alors que dans le régime 2: le signe du coef est positif est significatif à 5% on a donc une hausse de la livre et une dépréciation du dollar 
# on posséde donc bien 2 tendances opposées qui capture les "long swings" mis en avant par les auteurs

# la proba de rester dans l'état 1 alors que l'on est dans l'état 1 est de 0,8840
# et pour l'état 2 est de 0,9183
# le régime 1 dure en moyenne 8,6 trimestres (1/1-0,8840) et régime 2 dure environ 12,2 trimestres
# les regimes durent donc entre 2 et 3 ans ce qui est cohérent avec les longues périodes d'appréciation ou de dépreciation du dollar et est proche des durées trouvées dans l'article entre 11 et 14 trimestres 

# on a également des variances identique pour le 2 régimes 
# ici la variance est identique pour les 2 régimes car la commande fait que seul la moyenne varie et non pas la variance qui reste commune pour les 2 régimes


### Comparaison entre le modele MS et le modele  ARMA(1,0,1) 
# pour le AR(1), on a un coef de 0,27 => leger persistance du taux de change 
# pour MA(-1) => modèle proche d’un ARIMA(0,1,1)
# les résidus sont pas corréles entre eux  
# Volatilité constante avec aucune prise en compte des changements structurels

# pour le ARMA on a un logLik de -174,52 et un aic de 357,05
# Pour le MS on a un logLik de -173,54 et un aic de 351,08
# AIC plus faible → Markov Switching préféré 
# logLik meilleur → Markov Switching préféré 
# Même si le MS a plus de paramètres → il améliore significativement l’ajustement.

# le modele MS capture clairement les crises et les turbulances, modelise bien les heteroscedasticidé, 
# possede de meilleur critéres de AIC et logLik et la volatilité conditionnelle change selon les régimes alors quelle est constante pour le ARMA



### Comparaison entre le modele MS et le modele MA(1)
# MA(1) a un coef significatif, un AIC de 357,02, un logLik de -175,51 et une abscence d'autocorrélation résiduelle 
# Pour le MS, les coef sont significatifs, les régimes sont de longues durée, le AIC est de 351,08 et le logLik de -173,54
# Le modele MS possede un meilleur logLik et un Aic plus faible il est donc meilleur 
# du point de vue statistique et une interpretation éco trés forte 
# il detecte chocs de change majeurs ainsi que les changements structurels liés à
# Fin de Bretton Woods
# Choc monétaire de Volcker (~1980)
# Accord du Plaza (1985)
# Ces événements ne sont pas visibles dans le MA(1).

plotDiag(mod.msm1,  which=1)

# ce sont des résidus standardisés et “poolés” sur tous les régimes 
# ce graphique nous montres des résidus trés dispersés, il y a donc une forte volatilité qui montre qu'un seul régime ne suffit pas 
# il y a également des pics négatifs importants ainsi que positifs 
# mais pas de tendance marquée 

plotDiag(mod.msm1,  which=2)

# le pricipe ici est que les points qui sont les résidus suivent la diagonale
# Le centre colle bien à la droite → moyenne/variance bien calibrées
# à gauche, certains points sous la droite → queue gauche plus lourde ;
# à droite, points au-dessus → queue droite plus lourde et légère asymétrie à droite.


plotDiag(mod.msm1,  which=3)

# pour l'ACF des résidus, le grapique permet de verifier l'autocorrelation 
# toutes les barres sauf celle à 0 sont bien comprises entre les bandes donc pas d'autocorrélation résiduelle
# la dynamique moyenne est globalement bien captée 

# pour le PACF des résidus: vérifier des liens directs à des lags spécifiques.
# rien de significatif → pas de structure AR manquante évidente.

# pour ACF des résidus au carré: tester l’autocorrélation de la variance
# barres dans les bandes donc les résidus au carré ne sont pas autocorrelés entre eux 

# PACF des résidus au carré : préciser à quels lags apparaîtraient d’éventuels effets de volatilité conditionnelle.
# barres dans les bandes: confirme l’absence d’hétéroscédasticité conditionnelle résiduelle.



plotProb(mod.msm1, which=1)

# montre les proba de chaque régime selon le régime 
# on distingue 2 panneaux: le régime 1 (haut) et le régime 2 (bas)
# les bandes noires sont les probas filtrées : qui sont les estimations "en temps réel" avec l'info dispo jusqu'à t
# la courbe rouge represente les proba lissées: qui sont les estimations a posteriori en utilisant toute la série
# À chaque date, les deux régimes se complètent (si Regime 1 ≈ 0.9 alors Regime 2 ≈ 0.1).
# à t=1 jusqu'à 5: régime 2
# de t=6 à 11 on passe en régime 1 
# de t=11 à 29 on passe en régime 2 
# de t=30 à 44 on repasse en régime 1 avec un leger passage en régime 2 en t=32  
# et t=45 à 50 et plus on est en régime 2

plotProb(mod.msm1, which=2)

plotProb(mod.msm1, which=3)

# la courbe noire represente la série. les zones grises indiquent les dates où la proba lissées d'etre dans un des régimes est eleve  
# le petit graphe en bas trace les probas lissées pour chaque régime 
# Comme il y a 2 régimes, les probabilités se complètent : quand le Régime 1 est gris (proba haute), le Régime 2 ne l’est pas, et inversement. 
# Donc les deux planches sont en grande partie des miroirs l’une de l’autre.
# la valeur verticale presente les valeurs de yt 
# La différence ici est que l'on determiner pour chaque régime comment la série se comporte dans les régimes 

# Pour le régime 1: 
# les variations sont plus petites que dans le regime 2, oscillant autour de 0 
# les résidus sont relativement petits, la variance est plus basse avec une durée de persistance plus longue 
# le marché de change est plus stable avec une faible volatilité 

# Pour le régime 2: les variations sont plus fortes et les mouvements sont brusques 
# variations violentes avec des ics supérieurs à plus ou moins 10%
# queus épaisses, augmentation nette de la volatilité conditionnelle et durée de persistance plus courte
# il ya des chocs sur le marché, incertitude forte → haute volatilité



p_reg2 <- mod.msm1@Fit@smoProb[,2]
# va permmetre extrait la probabilité lissée (smoothed probability) que l’observation au temps t appartienne au régime 2
# C’est ce qui permet de dater les changements de régime, quand cette proba dépasse 0,5 → régime 2 est dominant
# Quand elle est en dessous → c’est le régime 1
# Sans ça on ne peux pas dire quand le dollar change de phase

# Graphique : 
plot(p_reg2, type="l", ylab="P(régime 2 | Y)", xlab="temps"); abline(h=0.5, lty=2)
op <- par(mfrow = c(2,1), mar = c(3,4,1.5,1))

t0  <- start(y_uk)                
T   <- length(p_reg2)
idx <- seq(from = as.yearqtr(paste0(t0[1]," Q",t0[2])), by=0.25, length.out=T)

ticks <- seq(1, T, by=8)
labs  <- paste0(format(idx, "%Y"), "Q", quarters(idx, abbreviate = FALSE))


plot(p_reg2, type="l", xaxt="n", ylab="P(régime 2 | Y)", xlab="Trimestres")
abline(h=.5, lty=2)
axis(1, at=ticks, labels=labs[ticks], las=2, cex.axis=.8)

# interpretation: 
# du 4er semestre 1973 - 1er semestre 1975, on est dans un régime 2, la livre est forte, le dollar se déprecie
# du 2eme semestre 1975 - 1er semestre 1977 c'est l'inverse, la livre est faible et le dollar se déprecie   
# du 2eme semestre 1977 au 1er semestre 1981, on a une phase durable de force de la livre 
# du 2eme semestre 1981 au 1er semestre 1985, c'est le dollar qui est en hause 
# puis apres 1985, il y a un rebond de la livre 

# On retrouve exactement les grandes phases historiques connues :
# montée violente du dollar au début des années 80 (Volcker + Reaganomics)
# ainsi que l'affaiblissement après les accords du Plaza 1985
# surtout ces régimes durent plusieurs années → long swings, c'est le résultat central de l'article

