Notes=c(4,5,7,8,10,12,12,5,13,14,15,5,16,18,19)
temps= c(0,0,1,5,2,3,3,3,5,3,5,4,4.5,4.5,5)

cov(Notes,temps) #covariance

cor(Notes,temps) # coef de corrélation: 0,97, 2 variables sont bien corrélées positivement
plot(Notes,temps) # nuage de points

#modèle linéaire
mod = lm(temps ~ Notes) # a = cov(x,y) / var(x); b = moyenne (y) - a* moyenne (x)
mod$coefficients # coefficient b et a

#Temps = 0.3621 * Notes - 1.6211 + epsilon
Notes
mod$fitted.values # valeurs prédites

mod$residuals #résidues = y-y^
mean(mod$residuals) #A.5 * 10^{-17}= 0

abline(mod$coefficients[2], mod$coefficient[1], col= "red", lwd=2)

#vérifier avec les calculs
a = cov (Notes, temps)/ (sd(Notes^2))
a # 0.3621
b = mean(temps) - a*mean(Notes)
b # -1.6211
mod$coefficients



#############
#Exo 3

tab <- read.table("~/Desktop/DepensesEduData(in).csv",header=T,sep=";",dec=",")
summary(tab)
dim(tab); names(tab); head(tab)
x <- as.vector(tab$nbEleves)
y <- as.vector(tab$Depenses)
boxplot(tab$nbEleves,tab$Depenses)
### nuage de points
plot(tab$nbEleves, tab$Depenses)
text(tab$nbEleves, tab$Depenses, row.names(tab), cex=0.8)
#cex= taile de la police

cor(tab) #calcule la corrélation entre les variables
cor(tab$nbEleves, tab$Depenses)

#hypothèse sur les résidus, les résidues standadisé doit être dans [-2,2]
modele = lm(tab$Depenses~tab$nbEleves)
modele$residuals
rstandard(modele)

##graphiquement

plot(modele$fitted, rstandard, ylim=range(-2,2,restd), main="Résidus standartisés")
# range donne le min et le max d’une série de nombres
abline(h=2,col="red",lwd=2) # ajoute les lignes pour détecter les observations atypiques
abline(h=-2,col="red",lwd=2)
text(modele$fitted, rstandard ,row.names(tab)) # ajoute le nom des pays 


### 5) On supprime le pays atypique et on refait corrélation + droite

tab2 <- tab[-idx_out]
tab2

