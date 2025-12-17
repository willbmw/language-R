#exo6
install.packages ("FactoMineR")
ex6 = read.table("~/Desktop/DecathlonData.txt", header = T, row.names = 1, dec = ",")
ex6
library(FactoMineR)
ex6.pca =PCA(ex6[,1:10])
ex6.pca
#1.
ex6.pca$eig #valeur propres (variance cumalitive)
# pour obtenir 70% de l'inertie totale, il faut prendre les 4 premières variables
#2
#a) Les petites valeurs pour ces variables correspondent à un score (points élevé)
#b) Les variables 100m et long. jump sont corrélées négativement, (donc plus qql saute loin, plus il a un temps bas en course )
#c) tu essaies de regrouper les variables qui vont ensemble (vitesse, sauts, lancers, endurance).
head(sort(ex6.pca$var$contrib [,1], decreasing = T)) 
# axe 1 correspond aux gens qui cours vite et sont puissant
head(sort(ex6.pca$var$contrib [,2], decreasing = T))
#axe2
library(factoextra)
fviz_contrib(ex6.pca, choice = "var", axes = 1)
fviz_contrib(ex6.pca, choice = "var", axes = 2)
#3.a.
#a on voit que lorenzo est faibe et pas rapide 
#on regarde
plot(ex6.pca, choix = "var")
which(row.names(ex6)=="Lorenzo")
ex6[37,]
# on voit que Serble est devant, donc on théorise que la compétition favorise la puissance
#nombre total de participants
dim(ex6)

#b)
#c)
ехб.pca2= PCA(ex6[,1:12], quanti.sup = c(11,12))

#d)
ехб.pca3= PCA(ex6[,1:13], quanti.sup = c(11,12), quali.sup = 13)
plot(ехб.pca3, choix="ind")
# on voit que OlympicG a des coordonnée plus élevés sur l'axe 1 que décastar , donc les personnes qui participent aux olympique (ou au 2) ont des meilleurs rsultats aux olympiques
# cependant l'inertie des deux axes est › à 70% et 3 variables sont mal représentées






#exo7
exo7 = read.table("~/Desktop/EconomieEuropData.txt", header = T, dec = ".", sep = ";", row.names = 1)
exo7
library(FactoMineR)
exo7.pca =PCA(exo7[,1:7], quanti.sup = 6, quali.sup = 7)
exo7.pca
#1.a. 68%
exo7.pca$eig #valeur propres (variance cumalitive)
#b. 3
#c. Groupe 1: tx 1,3 non corrélé avec le groupe 2: tx2, DME, corréle négativement avec Groupe 3: PIB
#d
plot(exo7.pca, choix = "ind")

exo7.pca =PCA(exo7[,1:7], quanti.sup = 6, quali.sup = 7, ind.sup = c(17,13))

