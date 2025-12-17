exo2=read.table("WineQuality(in).csv", header=T,sep=';')
exo2
dim(exo2) # 6497 individus 13 variables
names(exo2)
exo2$color= as.factor(exo2$color)
levels(exo2$color)= c("Blanc", "Rouge")
barplot(table(exo2$color))
pie(table(exo2$color))

exo2$sulphates
summary(exo2$sulphates)
hist(exo2$sulphates)
boxplot(exo2$sulphates)
summary(exo2$quality)
qualsup= hist(exo2$quality,breaks = c(3,6,9))
barplot(qualsup$counts, names.arg=c("Inf, Sup"))
qualsup$counts #effectifs/tableau de contingence


#### exo 3
exo3=read.table("SalariesData(in).csv", header=T,sep=';')
summary(exo3)
summary(exo3$Salaire)
quantile(exo3$Salaire,probs= c(0.1,0.9))
table(exo3$Categorie)
prop.table(table(exo3$Categorie))
barplot(table(exo3$Categorie))
pie(table(exo3$Categorie))
table(exo3$Etablissement)
prop.table(table(exo3$Etablissement))
barplot(table(exo3$Etablissement))
pie(table(exo3$Etablissement))
###
summary(exo3$Age)
boxplot(exo3$Age)
summary(exo3$Salaire)
boxplot(exo3$Salaire)
money = hist(exo3$Salaire, breaks= c(18, 23, 42, 59, 140))
barplot(money$counts, names.arg= c("FAIBLE", "MODÉRÉ", "HAUTE", "TRÈS ÉLEVÉ"))
money$counts
moyenne =1 / sum(money$counts) * sum(money$counts*money$mids)
moyenne

nbre= hist(exo3$Age, breaks= c(18, 28, 59))
barplot(nbre$counts, names.arg= c("JEUNE", "ADULTE"))
nbre$counts
moyenne =1 / sum(nbre$counts) * sum(nbre$counts*nbre$mids)
moyenne

