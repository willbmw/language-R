#exo5
#3.a)
install.packages ("FactoMineR")
ex5 = read.table("~/Desktop/EspVieACPData.txt", header = T, row.names = 1, dec = ".")
ex5
# nuage de points (deux par deux les variables quanti)
dim(ex5)
str(ex5)
pairs(ex5[,-7]) # enlever 7ime variables car c'est variable quantitative
#b)
scale (ex5[,-7])# centré réduite
# 4. ACP
library(FactoMineR)
#a)
ex5.pca = PCA(ex5[,-7])
#b)
ex5.pca$eig # valeurs propres 
# avec axe1 et axe2, 93.12% de variances sont présentée
install.packages("factoextra") # pour faire les graphiques
library(factoextra)
fviz_eig(ex5.pca, addlabels = T)
#5
sum(ex5.pca$var$cos2[1,])# somme cos2 de TNAT =100%
ex5.pca$var$cos2[2,]# TMORT bien représentée sur axe 2 (89%)
ex5.pca$var$contrib [,1]# TNAT, NBENF, EV, TCR contribuent le plus sur axe1
fviz_contrib(ex5.pca, choice = "var", axes = 1)

# individus 
# Bangladesh 
which(row.names(ex5)=="Bangladesh") # 17ime ligne
ex5.pca$ind$cos2[17,]# Bangladesh est bien représenté sur axe2 et axe 3
# distribution moyenne d'un pays  = 1/196 *100% 
dim(ex5) # 196 pays

head(sort(ex5.pca$ind$contrib [,1], decreasing = T)) # pays dépassent la moyenne (sur axe 1)
# head = prendre les premiers valeurs
# sort = ordonner la suite à l'ordre décroissante (decreasing = T)
# Niger, Afghanistan, Tchat, dépasse la moyenne

fviz_contrib(ex5.pca, choice = "ind", axes = 1)
# supprimer Niger 
# méthode 1 : créer nouveau data en supprimant Niger
ex5sup = subset(ex5, row.names(ex5)!= "Niger")
# faire ACP avec ex5sup (vous faites vous même)
which(row.names(ex5)== "Niger")
# méthode 2: mettre Niger hors de calcul (considérer comme individu supplémentaire)
ex5sup.pca = PCA (ex5, ind.sup = 127, quali.sup = 7)
# résultat ne change pas, donc Niger n'est pas un individus atypique

