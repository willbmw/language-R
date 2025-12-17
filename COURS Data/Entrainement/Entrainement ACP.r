#Excercice 5
#1)
install.packages("FactoMineR")

#2)
ex5 = read.table("~/Desktop/EspVieACPData.txt", header = T, row.names = 1, dec = ".")
ex5
#3)
#a)
dim(ex5)
str(ex5)
pairs(ex5[,-7]) #nuage de point 

#b)
scale (ex5[,-7]) #centré et réduite

#4) ACP
#a) 
library(FactoMineR)
#b)
ex5.pca = PCA(ex5[,-7]) #ACP
#c)
ex5.pca$eig #valeur propre
install.packages("factoextra") # pour faire les graphiques
library(factoextra)
fviz_eig(ex5.pca, addlabels = T) #Diagramme des valeurs propres

#5)
#a)
sum(ex5.pca$var$cos2[1,]) #somme du cos2 de TNAT, on peut voir que TNAT est à la premier position grâce à str
#b)
ex5.pca$var$cos2[2,] # TMORT bien représentée sur axe 2 (89%)
#c)
ex5.pca$var$contrib [,1] # TNAT, NBENF, EV, TCR contribuent le plus sur axe1
fviz_contrib(ex5.pca, choice = "var", axes = 1) # Pas obligatoire

#6)
#a)
which(row.names(ex5)=="Bangladesh") #Quel ligne ce trouve ce nom: "..."
# ligne 17
ex5.pca$ind$cos2[17,]# Bangladesh est bien représenté sur axe2 et axe 3
#b)
# distribution moyenne d'un pays  = 1/196 *100% 
dim(ex5) # 196 pays
#c)
head(sort(ex5.pca$ind$contrib [,1], decreasing = T)) # pays dépassent la moyenne (sur axe 1)
# head = prendre les premiers valeurs
# sort = ordonner la suite à l'ordre décroissante (decreasing = T)
# Niger, Afghanistan, Tchat, dépasse la moyenne
#d)
fviz_contrib(ex5.pca, choice = "ind", axes = 1)
# supprimer Niger 
which(row.names(ex5)== "Niger")
#mettre Niger hors de calcul (considérer comme individu supplémentaire)
library(FactoMineR)
ex5sup.pca = PCA (ex5, ind.sup = 127, quali.sup = 7)
# résultat ne change pas, donc Niger n'est pas un individus atypique


