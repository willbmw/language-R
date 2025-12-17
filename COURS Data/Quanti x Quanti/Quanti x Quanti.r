#TD2 exercice 3

tab <- read.table("DepensesEduData.csv",header=T,sep=";",dec=",")
summary(tab)
boxplot(tab$nbEleves, tab$Depenses)
## nuage de points
plot(tab$nbEleves,tab$Depenses)
text(tab$nbEleves, tab$Depenses, row.names(tab),cex=0.8)
#cex=taille de la police

cor(tab) #calcule la corrélation entre les variables
cor(tab$nbEleves, tab$Depenses) #0.72 deux variables sont corrélées positivement

#hypothèse sur les résidus, les résidues standardisés doit dans [-2;2]
RegLin = lm(tab$Depenses~tab$nbEleves) #construit le modèle de régression linéaire/lm=linear model
RegLin
RegLin$residuals
summary(RegLin)  #résume toutes les carractéristiques du modèles
attributes(RegLin) #donne touts les attributs de l'objet "lm"
restd = rstandard(RegLin) #première légèrement dépasser 2, le 26ème est beaucoup loin de -2
restd
#graphiquement

plot(RegLin$fitted,restd, ylim=range(-2,2,restd),main="Résidus standardisés")



### supprimer paymagique (individu atypique)
tab1= tab[-26,] #enlever 26ème pays
tab2 = subset(tab, row.names(tab)!="PaysMagique") #copie tous les éléments du tableau dans tab2 sauf PaysMagique 
tab1
tab2


#On suprimme le pays atypique et on recalcule corrélation+ droite
tab2 = tab[-26,]
tab2
RegLin2 = ln(Depenses~)



#Exo 4

tab <- read.table("Commandes.csv",header=T,sep=";",dec=",")
tab
plot(tab)
cor(tab)
Quentin=lm(tab$Vente~tab$Prix)
#Y=-0.38*Prix+112,74+e
summary(Quentin) # <80
Quentin$residuals
restd=rstandard(Quentin)
restd #entre
u=log(tab$Prix)
v=log(tab$Vente)
cor(u,v)
Reg=lm(v~u)
Reg
summary(Reg)