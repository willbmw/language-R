#TD AFC

exo1=read.table("~/Desktop/Marketing.txt", header=T, row.names=1, dec=".", sep = "\t")
exo1
exo1= as.matrix(exo1)

LinMoy= colSums(exo1)/sum(exo1) #profil ligne moyenne
LinMoy
#(linI- linMoy)^2/linMoy
Lin=prop.table(exo1,1) # 1= lignes
Lin
dim(exo1)
x=c()
for(i in 1:11){
  x[i]=sum(((Lin[i,]-LinMoy)^2)/LinMoy)
}
x
# zodiaque et Orly sont les qualificatifs qui s'éloignent le plus du profil moyen 
ColMoy= rowSums(exo1)/sum(exo1) #profil ligne moyenne
ColMoy
Col=prop.table(exo1,2) # 2=colones
y=c()
for(i in 1:12){
  y[i]=sum(((Col[,i]-ColMoy)^2)/ColMoy)
}
y #  corsaire et hotesse sont les noms qui s'éloignent le plus du profil colone moyenne

#c)
#test khi2
res= chisq.test(exo1)
res$statistic #distance khi 2 
var=max(res$residuals^2)
which(res$residuals^2 == var) # compter les positions en verticale  (30 =3ème colone 8ème ligne )

#2)
library(FactoMineR)
#a)
CA= CA(exo1)
CA
CA$eig #pour des variables qualitatives, les variables=khi2
# il faut retenir 4 axes

#b)
CA$row$contrib [,1] #Distingué, cocasse et vulgaire
library(factoextra)
fviz_contrib(CA, choice = "row", axes = 1)    
plot(CA) 
#c)
fviz_contrib(CA, choice = "col", axes = 1)    #corsaire, hotesse, zodiaque
#d)

#e) [ligne,colone]
CA$col$cos2[,1]+CA$col$cos2[,2] #alezan est mal représenté malgrès la distance
CA$col$cos2[2,] # on trouve que alezan est bien représenté sur la dimention 3


#exo2
exo2=read.table("~/Desktop/Nobel.txt", header=T)
exo2
exo2= as.matrix(exo2)
exo2=exo2[-7,]
exo2
LinMoy= colSums(exo2)/sum(exo2) #profil ligne moyenne
LinMoy
#(linI- linMoy)^2/linMoy
Lin=prop.table(exo2,1) # 1= lignes
Lin
dim(exo2)
x2=c()
for(i in 1:6){
  x2[i]=sum(((Lin[i,]-LinMoy)^2)/LinMoy)
}
x2
mosaicplot(rbind(Lin,LinMoy))

#profil colonne
colMoy= rowSums (exo2)/sum(exo2) #profil ligne moyenne
colMoy
#(linI- linMoy)^2/TinMoy
Col=prop.table(exo2,2) # 1= lignes
Col
y2=c()
for (i in 1:9){
  y2[i]=sum(((Col[,i]-colMoy)^2)/colMoy)
}
y2
mosaicplot(t(cbind(Col,colMoy))

CA= CA(exo2) #Pour faire le AFC (Analyse factorielle des composants)
CA           
CA$eig

library(factoextra)
fviz_contrib(CA, choice = "row", axes = 1) # on regarde la contribution de chaque ligne à l'axe 1
fviz_contrib(CA, choice = "row", axes = 2) # on regarde la contribution de chaque ligne à l'axe 2
plot(CA)
fviz_contrib(CA, choice = "col", axes = 1) #La France et la Suède ont des profils similaires
