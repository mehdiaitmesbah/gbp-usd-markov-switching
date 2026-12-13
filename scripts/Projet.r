setwd("~/Desktop/Master Économie Appliquée/Semestre 3/Modeles non linéaires /Projet")


library(tseries)



# importation de la base de données 
BDD<-read.csv("BDD2.csv", sep=";",
                    dec = ",")
View(BDD)
# Nous avons 1 variable: 
# taux qui correspond à la variation en % du log du taux de change.
# pour créer cette variable nous avons utilsé une variable qui correspond au taux de change du $ par unité de £
# puis on a crée e_USD.GBP qui correspond à 100x le log de ce taux de change 
# et pour finir on crée la variable taux qui est la variable qui va nous interesser et qui est donc la variation en % de la variable e_USD.GPD
# taux = (e_USD.GBP en t) - (e_USD.GBP en t-1)


# trnaformation de la série en série temporelle 
Taux <- ts(BDD,
              start = c(1973,1),
              frequency = 4)
# on a donc une série temporelle du variation en % du log du taux de change

# Statistiques descriptives
desc_base <- tibble(
  n          = sum(!is.na(Taux)),
  mean       = mean(Taux, na.rm=TRUE),            
  median     = median(Taux, na.rm=TRUE),          
  sd         = sd(Taux, na.rm=TRUE),              
  mad        = mad(Taux, na.rm=TRUE),             
  min        = min(Taux, na.rm=TRUE),             
  q25        = quantile(Taux, .25, na.rm=TRUE),   # le premier quartile est de -3,79%
  q75        = quantile(Taux, .75, na.rm=TRUE),   # le 3éme est de 3,87% 
  max        = max(Taux, na.rm=TRUE),             
  iqr        = IQR(Taux, na.rm=TRUE),
  pos_share  = mean(Taux > 0, na.rm=TRUE),        # part d'observations > 0, on a donc legerement plus d'observations + que - 
  zero_share = mean(Taux == 0, na.rm=TRUE)        # = 0 pas de rendements nuls 
)

# moyenne legerement négative mais une médiane plus négative que la moyenne, on a donc plus de périodes négatives que positives
# on a un écart-type de de 5,25 donc une volatilité de 5,25% 
# on possede un min de 12,35% et un max de 11,7 => amplitudes assez symétriques, avec un creux négatif un peu plus marqué.
# le premier quartile est de -3,79% et le 3éme de 3,87%
# IQR = 7.66 → la moitié centrale des rendements est entre Q25 ≈ −3.79% et Q75 ≈ +3.87%.



plot(Taux, main="Variation en % du log du taux de change du $ au £", type="l",ylab="Variation en %",xlab="Année",
     sub="Source. Federal reserve bank of St Louis")
#### INTERPRETATION
# En 1975, les fluctuations trimestrielles du taux de change montrent une forte volatilité, probablement liée à l'instabilité économique mondiale, avec des facteurs comme la crise pétrolière de 1973, la volatilité montre que le marché réagissait aux tensions liées à l'inflation élevée et à l'incertitude des prix du pétrole.
# Les fortes fluctuations trimestrielles observées en 1980 pourraient être le résultat des politiques monétaires restrictives mises en place par Paul Volcker pour lutter contre l'inflation. L'augmentation des taux d’intérêt a provoqué des oscillations du dollar, avec des périodes d'appréciation suivies de baisses, illustrant les ajustements économiques imposés par ces mesures.
# En 1985, les variations du taux de change deviennent plus modérées, ce qui indique une stabilisation après les années de politique monétaire stricte. Cependant le taux reste plus élevé, ce qui pourrait être en partie expliqué par l'accord de Plaza, visant à affaiblir le dollar et contribuant à réduire la volatilité et à rétablir un certain équilibre sur les marchés des changes, bien que d’autres ajustements économiques mondiaux aient aussi joué un rôle dans cette stabilisation.
# De prime à bord la série ne semble pas etre stationnaire.


hist(Taux, main="Histogramme de la variable variation en % du log du taux de change du $ au £", type="l",ylab="Frequence",xlab="Variation en % du log du taux de change du $ au £")
# Nous observons en premier que la majorité des observations se situent entre -5 et +5% avec une distribution centrée sur 0
# Cela siginfie que le taux de change bouge peu d'un trimestre à l'autre. De plus, une sysmétrie approximative des données autour de 0 confirment l'hypothése que les rendements du taux de change n'ont pas de tendance nette. 
# Nous observons également des extremes (-15%, +15%), traduisant des périodes de fortes appréciation et dépréciation à un instant t. 
# L'histogramme montre une répartition assez équilibré entre hausse et baisse de la variation en % du log du taux de change, signifiant que les appréciations et dépréciations du dollar face à la livre s'équilibrent globalement, sans tendance claire. 



adf.test(Taux)
# série non stationnaire car p-value sup à 1,5 et 10% 


acf(Taux,main="ACF de la variation en % du log du taux de change")
# les rendements sont peu corrélés entre eux car c'est seulement en t=0 ou la barre n'est pas dans le seuil 

Box.test(Taux, lag=20, type = "Ljung-Box")
# Il existe de l’autocorrélation globale dans les rendements quand on considère les 20 premiers retards.
# la moyenne n'est donc pas seulement un bruit blanc

for(retard in 1:20) {
  LB<-Box.test(Taux, lag = retard, type=c("Ljung-Box"))
  print(paste0("lag", as.character(retard),
               " , LB =", as.character(round(unname(LB$statistic),2)),
               " , p=", as.character(round(LB$p.value,3))
  ))
}
# 1 à 15 toutes les p-value sont sup à 5% donc pas d'auto-correlation mais à partir de l'ordre 16 oui il y a de l'autocorrélation 


# rendements 
# ici la varaible est deja le rendement de taux de change il n'est donc pas nécessaire de déterminer les rendements en revanche 
# on peut mettre la variable au carré pour voir si les rendements au carré sont bien autocorrélé entre eux sachant que les rendements aux carrés sont des mesures de bruitée et de variance 
taux_carre<-Taux^2
acf(taux_carre,main="ACF des rendements au carre")
# les bornes sont assez grandes dans les 2 ACF car elles sont mesurée en fonction du nombre d'observations, plus le nbr d'obs est grand plus les bornes seront réduites 
# Tout comme les rendements, les rendements^2 sont peu corréle entre eux 

# on peut faire un test de ljung box pour mesurer l'autocorrélation à l'ordre k
Box.test(taux_carre, lag=20, type = "Ljung-Box")
# ici on accepte H0 il n'y a pas d'autocorrélation des résidus au carré, la variance conditionnelle est donc à peu prés constante
# Donc un AR/MA/ARMA à variance constante suffit

for(retard in 1:20) {
  LB<-Box.test(taux_carre, lag = retard, type=c("Ljung-Box"))
  print(paste0("lag", as.character(retard),
               " , LB =", as.character(round(unname(LB$statistic),2)),
               " , p=", as.character(round(LB$p.value,3))
  ))
}
# toutes les p-value sont > à 5% on accepte H0 => pas d'autocorrélation sauf au lag 1 


#asymétrie des rendements 
agostino.test(Taux)
# p-value > à 1% donc il n'y a pas d'asymétrie 
# Skew est legerment négatif mais pas significatif, pas d'asymétrie detectable 

K_k = moments::kurtosis(Taux)
K_k -3
# permet de vérifier l'aplatissement de la série 
# on a ici un kurtose totale de 2,48 et un kurtose excedentaire de -0,52
# platykurtique : distribution un peu plus plate et avec des queues moins lourdes que la normale.
# Nos rendements ne suivent pas une distribution gaussienne.


plot(taux_carre, type='l', main="Volatilité", ylab="variation en % du log du taux de change au carré", xlab="Année", caption="Source. Federal reserve bank of St Louis")
# La courbe est très proche de 0 la plupart du temps, avec quelques pics isolés
# fort pic au 1er trimestre 1985 et en 1981 et des pics un peu plus faibles en fin d'année 1975 et en 1976
# Pas de longues « plateformes » élevées : peu de persistance → pas de volatility clustering marqué.
# Les pics signalent des jours/périodes de chocs (grosses variations de change).
# Le fait que les pics soient isolés colle avec le test de Ljung–Box effectué au débur sur 
# les rendements ^2 non significatif
# si taux^2 = 150 alors la variation du log du taux de change = racine carré de 150 = 12,2%




# utiliser la cette formule va permettre de rendre la série stationnaire 
diff_taux<-Taux-lag(Taux,1)
diff_taux <- diff(Taux)
adf.test(diff_taux)
# ici la série est bien stationnaire car ca p-value est bien inférieur à 1,5 et 10% 

pacf(diff_taux,main="PACF de la variation en % du log du taux de change",lag.max = 12)
# graphique presentant l'autocorrélation partiel de la variation en pourcentage du log du taux de change
# il nous montres que nous allons estimer un modele AR(1) car ce modele se base uniquement sur le retard 1 (lag 1) pour prédire la série à un moment donné, ce qui est en accord avec le PACF qui montre une seule corrélation significative au lag 1.

acf(diff_taux,main= "ACF de variation en % du log du taux de change",lag.max = 12)
# on va estimer un modele MA(1), ici l'autocorrélation à lag 1 est significativement positive, ce qui pourrait suggérer un effet de moyenne mobile. 
# Cependant, après le lag 1, les valeurs de l'ACF sont proches de zéro, ce qui est également typique d'un modèle MA(1)


# Le 3éme modele qui va etre estimé est un modele ARMA (somme des 2 modeles), 

# on va tester le 1er retard de AR pour voir s'il est singifiatif et le 1er retard pour MA. S'il ne le sont pas alors on recule jusqu'à ce que la valeur soit significatifs 


# modele ARMA(1,0,0): 1= coefficient de AR, 0 = veut dire que la série est stationnaire et 0=  coeff de MA 
(ar1<-arima(diff_taux,c(1,0,0)))

res_ar1<-residuals(ar1)

for(retard in 1:12) {
  LB<-Box.test(res_ar1, lag = retard, type=c("Ljung-Box"))
  print(paste0("lag", as.character(retard),
               " , LB =", as.character(round(unname(LB$statistic),2)),
               " , p=", as.character(round(LB$p.value,3))
  ))
}

# on divise -0,4305/0,1195 le résultat est supérieur à 1,96 donc c'est bien significatif. 
# On determine maintenait si tous les résidus sont significatif on voit que non donc le modele AR(1) n'est pas bon, 
# certains résidus sont auto-corréles entre eux car il y a des p inférieur à 5% 
# aic = 400.92
# le modele n'est donc pas bon 

# Modele MA(0,0,1): 0 = coefficient de AR, 0 = veut dire que la série est stationnaire et 1 =  coeff de MA 
(ma1<-arima(diff_taux,c(0,0,1)))

res_ma1<-residuals(ma1)

for(retard in 1:12) {
  LB<-Box.test(res_ma1, lag = retard, type=c("Ljung-Box"))
  print(paste0("lag", as.character(retard),
               " , LB =", as.character(round(unname(LB$statistic),2)),
               " , p=", as.character(round(LB$p.value,3))
  ))
}
# on divise -0,7889/0,1156 le résultat est supérieur à 1,96 donc c'est bien significatif. 
# On détermine maintenant si tous les résidus sont significatifs. On voit que non donc le modèle MA(1) est donc bon, tous les résidus ne sont pas auto-corrélés entre eux car il n'y a pas de p-values inférieures à 5%, 
# les résidus sont donc des bruits blancs. On peut donc garder le modele 
# aic = 389.26


# Modele ARMA(1,0,1): 1 = coefficient de AR, 0 = veut dire que la série est stationnaire et 1 =  coeff de MA 
(arma11<-arima(diff_taux,c(1,0,1)))

res_arma11<-residuals(arma11)

for(retard in 1:12) {
  LB<-Box.test(res_arma11, lag = retard, type=c("Ljung-Box"))
  print(paste0("lag", as.character(retard),
               " , LB =", as.character(round(unname(LB$statistic),2)),
               " , p=", as.character(round(LB$p.value,3))
  ))
}

# Le coeff ma1 est significatif car lorsque l'on divise -1/0,0585, la valeur est bien supérieure à 1,96 
# en revanche pour ar1 le coeff est inférieur à 1,96, on a donc un modele arma(0,0,1) qui est donc un modele MA(0,0,1)
# Aic= 388.84
# On détermine maintenant si tous les résidus sont significatifs. On voit que oui donc le modèle ARMA(0,0,1) est donc bon, les résidus sont pas auto-corrélés entre eux car il y a aucunes des p-values inférieures à 5%, 
# les résidus sont des bruit blancs. 



# Choix entre MA(1) et ARMA(0,0,1)
# Nous avons donc 2 modèles, ARMA(0,0,1) et MA(1). Pour déterminer lequel choisir on regarde les AIC. 
# Le AIC de ARMA(0,0,1) est de (388.84) et celui de MA(1) est de (389.26) 
# On prend le AIC le plus faible donc on prend le ARMA(0,0,1). 

# Modele MS
library(MSwM)
library(tidyverse)

y <- BDD$taux 

# Modèle de base : intercept only
mod1 <- lm(y ~ 1)
summary(mod1)


# Estimation Markov Switching : 2 régimes
mod.msm0 <- msmFit(mod1, k = 2, p = 0 , sw = c(TRUE, TRUE), control = list(parallel = FALSE))
summary(mod.msm0)

# interpretation: 
# dans le régime 1: le signe du coef est négatif est significatif à 1% donc on constate une baisse de la livre et une appréciation du dollar
# alors que dans le régime 2: le signe du coef est positif est significatif à 5% on a donc une hausse de la livre et une dépréciation du dollar 
# on posséde donc bien 2 tendances opposées qui capture les "long swings" mis en avant par les auteurs

# la proba de rester dans l'état 1 alors que l'on est dans l'état 1 est de 0,8877 
# et pour l'état 2 est de 0,9195
# le régime 1 dure en moyenne 8,9 trimestres (1/1-0,8877) et régime 2 dure environ 12,4 trimestres
# les regimes durent donc entre 2 et 3 ans ce qui est cohérent avec les longues périodes d'appréciation ou de dépreciation du dollar et est proche des durées trouvées dans l'article entre 11 et 14 trimestres 

# on a également des variances assez proche, pour le régime 1 = 3,8 et pour le régime 2 = 4,3
# ici la variance est assez proche entre les 2 régimes car la commande fait que seul la moyenne varie et non pas la variance qui reste commune pour les 2 régimes

### PAS OUBLIER DE COMPARER LE MS AVEC LE MODELE ARMA(0,0,1)


plotDiag(mod.msm0,  which=1)

# ce sont des résidus standardisés et “poolés” sur tous les régimes 
# Les résidus sont globalement centrés autour de zéro :
# La moyenne de chaque régime est correctement estimée et il n’y a pas de biais systématique dans les prévisions du modèle.
# en revanche la dispersion des résidus n’est pas constante dans le temps : certaines périodes montrent de fortes amplitudes (ex : autour de l’observation 50), d’autres sont nettement plus calmes.
# la variance n'est donc pas homogenes dans le temps 


plotDiag(mod.msm0,  which=2)
# le pricipe ici est que les points qui sont les résidus du modele MS suivent la diagonale (distribution normale)
# Le centre ne colle pas à la droite → la moyenne et la variance ne sont pas trés bien calibrées
# à gauche, les points sont sur la droite à l'exception des points extremes;
# et à droite pareil que pour la gauche 



plotDiag(mod.msm0,  which=3)

# pour l'ACF des résidus, le grapique permet de verifier l'autocorrelation 
# toutes les barres sauf celle à 0 sont bien comprises entre les bandes donc pas d'autocorrélation résiduelle
# la dynamique moyenne est globalement bien captée 

# pour le PACF des résidus: vérifier des liens directs à des lags spécifiques.
# rien de significatif → pas de structure AR manquante évidente.

# pour ACF des résidus au carré: tester l’autocorrélation de la variance
# barres dans les bandes donc les résidus au carré ne sont pas autocorrelés entre eux 

# PACF des résidus au carré : préciser à quels lags apparaîtraient d’éventuels effets de volatilité conditionnelle.
# barres dans les bandes: confirme l’absence d’hétéroscédasticité conditionnelle résiduelle.

plotProb(mod.msm0, which=1)
# montre les proba de chaque régime selon le régime 
# on distingue 2 panneaux: le régime 1 (haut) et le régime 2 (bas)
# les bandes noires sont les probas filtrées : qui sont les estimations "en temps réel" avec l'info dispo jusqu'à t
# la courbe rouge represente les proba lissées: qui sont les estimations a posteriori en utilisant toute la série
# À chaque date, les deux régimes se complètent (si Regime 1 ≈ 0.9 alors Regime 2 ≈ 0.1).
# à t=1 jusqu'à 10: régime 2, attention à t=5 on passe au régime 1 puis on repart sur le régime 2
# de t=10 à 15 on passe en régime 1 
# de t=16 à 32 on repasse en régime 2 
# de t=33 à 48, c'est le régime 1 
# et t=49 à 60 on est en régime 2



plotProb(mod.msm0, which=2)

plotProb(mod.msm0, which=3)

# la courbe noire represente la série. les zones grises indiquent les dates où la proba lissées d'etre dans un des régimes est eleve  
# le petit graphe en bas trace les probas lissées pour chaque régime 
# Comme il y a 2 régimes, les probabilités se complètent : quand le Régime 1 est gris (proba haute), le Régime 2 ne l’est pas, et inversement. 
# Donc les deux planches sont en grande partie des miroirs l’une de l’autre.
# la valeur verticale presente les valeurs de yt 
# La différence ici est que l'on determiner pour chaque régime comment la série se comporte dans les régimes 

# dans le Régime 1 : 
# on voit qu'il s'agit de la période où: les variations sont plus négatives et plus modérées donc une baise de la livre
# il y a egalement une faible volatilité comparée au regime 2
# Le régime 1 capture donc un régime de faible croissance / dépréciation du GBP, relativement stable mais défavorable.

# Régime 2: 
# on remarque des variations plus forte de y, avec une volatilité notablement plus élevée : donc pics positifs et négatifs
# ainsi que des oscillations beaucoup plus amples
# Cela signifie que : Régime 2 = régime turbulent / très volatil plus que le régime 1





plotProb(mod.msm0, which=1)
plotReg(mod.msm0,expl="x", regime=1)

plotProb(mod.msm0, which=1)
plotReg(mod.msm0,expl="x", regime=2)


p_reg1 <- mod.msm0@Fit@smoProb[,2]
# va permmetre extrait la probabilité lissée (smoothed probability) que l’observation au temps t appartienne au régime 2
# C’est ce qui permet de dater les changements de régime, quand cette proba dépasse 0,5 → régime 2 est dominant
# Quand elle est en dessous → c’est le régime 1
# Sans ça → tu ne peux pas dire quand le dollar change de phase

# Graphique : 
plot(p_reg1, type="l", ylab="P(régime 2 | Y)", xlab="temps"); abline(h=0.5, lty=2)
op <- par(mfrow = c(2,1), mar = c(3,4,1.5,1))

t0  <- start(Taux)                 # ex: c(1973, 4)
T   <- length(p_reg1)
idx <- seq(from = as.yearqtr(paste0(t0[1]," Q",t0[2])), by=0.25, length.out=T)

ticks <- seq(1, T, by=8)
labs  <- paste0(format(idx, "%Y"), "Q", quarters(idx, abbreviate = FALSE))


plot(p_reg1, type="l", xaxt="n", ylab="P(régime 2 | Y)", xlab="Trimestres")
abline(h=.5, lty=2)
axis(1, at=ticks, labels=labs[ticks], las=2, cex.axis=.8)

# interpretation: 
# du 1er semestre 1973 - 1er semestre 1975, on est dans un régime 2, la livre est forte, le dollar se déprecie
# du 2eme semestre 1975 - 1er semestre 1977 c'est l'inverse, la livre est faible et le dollar se déprecie   
# du 2eme semestre 1977 au 1er semestre 1981, on a une phase durable de force de la livre 
# du 2eme semestre 1981 au 1er semestre 1985, c'est le dollar qui est en hause 
# puis apres 1985, il y a un rebond de la livre 

# On retrouve exactement les grandes phases historiques connues :
#montée violente du dollar au début des années 80 (Volcker + Reaganomics)
# ainsi que l'affaiblissement après les accords du Plaza 1985
# surtout ces régimes durent plusieurs années → long swings, c'est le résultat central de l'article

# Tester le Random Walk:
# Impossible de récuperer la log-vraisemblance du MS donc pas possible de tester le random walk comme dans l'article

# Previsions et comparaison entre le modele MS et RW: 
# Pas possible à réaliser, on ne posséde pas les codes pour les réaliser 
# les prévisions comme dans l'artcile 


# Tests de diagnostic des résidus, autocorrélation: 

library(FinTS)
library(tseries)

y_used <- model.response(model.frame(mod1))
Tn     <- length(y_used)


sp <- mod.msm0@Fit@smoProb
if (is.null(sp) || nrow(sp) != Tn) sp <- mod.msm0@Fit@filtProb
stopifnot(nrow(sp) == Tn)


fit_t <- as.numeric(sp[,1]*-4.2 + sp[,2]*2.2)  # attention changer ici -4,2 et 2,2 par les nouveaux modeles du MS 
res   <- as.numeric(y_used - fit_t)


res <- res[is.finite(res)]
stopifnot(length(res) > 0)

safe_lb <- function(x, lag = 8){
  x <- x[is.finite(x)]
  if (length(x) <= lag) return(list(stat = NA_real_, p = NA_real_))
  bx <- Box.test(x, lag = lag, type = "Ljung-Box")
  list(stat = unname(bx$statistic), p = bx$p.value)
}
safe_arch <- function(x, lags = 8){
  x <- x[is.finite(x)]
  if (length(x) <= lags + 5) return(list(stat = NA_real_, p = NA_real_))
  at <- ArchTest(x, lags = lags)
  list(stat = unname(at$statistic), p = at$p.value)
}
safe_jb <- function(x){
  x <- x[is.finite(x)]
  if (length(x) < 3) return(list(stat = NA_real_, p = NA_real_))
  jb <- jarque.bera.test(x)
  list(stat = unname(jb$statistic), p = jb$p.value)
}

lb4   <- safe_lb(res, 4)
lb8   <- safe_lb(res, 8)
lb12  <- safe_lb(res, 12)
arch4 <- safe_arch(res, 4)
arch8 <- safe_arch(res, 8)
jb    <- safe_jb(res)
lb8sq <- safe_lb(res^2, 8)

diag_results <- list(
  LjungBox_res = list(lag4 = lb4, lag8 = lb8, lag12 = lb12),
  ARCH_LM      = list(lag4 = arch4, lag8 = arch8),
  JarqueBera   = jb,
  LjungBox_res2_lag8 = lb8sq
)
diag_results

# interpretation: 
# Pour Ljung Box: on posséde un lag 4 : p = 0.954 ; lag 8 : p = 0.340 ; lag 12 : p = 0.586
# il y a aucune autocorrélation résiduelle détectée : la dynamique moyenne est bien capturée.

# Pour les résidus du test d'engle: 
# on possede un lag 4 : p = 0.0011 et  lag 8 : p = 0.0123
# il y a donc une hétéroscédasticité conditionnelle significative donc de la volatilité qui varie dans le temps.

# pour le test Jarque-Bera: on a une p = 0,912,
# la normalité non rejetée alors la spécification MS est adéquate

# Pour le Ljung-Box sur résidus au carré: on a un lag 8: p= 0,0477
# on possede donc du clustering de volatilité: des périodes calmes (faible variance) qui se suivent, puis des périodes agitées (forte variance) qui se suivent
# La variance n'est pas constante dans le temps or dans notre modele MS, la variance est commune pour les 2 régimes. 


#Les tests de Ljung-Box sur les résidus ne rejettent pas l’absence d’autocorrélation, indiquant que la dynamique moyenne du MS(2) est adéquate. 
#En revanche, le test d’Engle (ARCH) et le Ljung-Box sur les résidus au carré pointent une volatilité conditionnelle non modélisée. 
#Cela suggère d’autoriser la variance à changer selon le régime (comme dans l’article) ou d’introduire une dynamique de variance (type GARCH).


# donner par chat à laisser que si on trouve pas, pour une variance différente selon les régimes différentes de MS 
library(depmixS4)

df <- data.frame(y = y)
mod <- depmix(y ~ 1, data = df, nstates = 2, family = gaussian())
fit <- fit(mod)  # EM
summary(fit) 



