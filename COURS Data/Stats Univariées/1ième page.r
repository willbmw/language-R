Dataset <- read.table("FrenchCities(in).csv", header = TRUE, sep = ";", row.names = 1)
Dataset #comme une matrice
dim(Dataset) #32 villes, 34 variables
Dataset[,2] # 2ième colonne
Dataset$SUNSHINE
str(Dataset)
# Permet d’obtenir le nom des observations
row.names(Dataset)
# Selectionner les lignes 10, 11 et 12
Dataset[10:12,]
# Supprimer les lignes 1, 4 et 7
Dataset[-c(1,4,7),]A
# Créer un sous-ensemble de lignes suivant une expression logique
subset(Dataset,NO2>50)
# Sélectionner une ligne à l’aide de son nom
subset(Dataset,row.names(Dataset)=="Paris") 
# Transforme la variable CLIMAT en factor
Dataset$CLIMAT=as.factor(Dataset$CLIMAT)
is.factor(Dataset$CLIMAT)
# Renomme ses modalités
levels(Dataset$CLIMAT) # Affiche les modalités actuelles
levels(Dataset$CLIMAT)=c("CONT","MED","OCEAN","SEMI_OCEAN")
levels(Dataset$CLIMAT) # Affiche les nouvelles modalités
mean(Dataset$NO2) # valeur moyenne
median(Dataset$NO2) # Médiane
quantile(Dataset$NO2) # Quantiles 
boxplot(Dataset$NO2)
hist(Dataset$NO2)
#Exercice
summary(Dataset$NO2)
summary(Dataset$NO2+10)
#les valeurs de position ont augmenté de 10

sd(Dataset$NO2) # Ecart-type (Standard Deviation) 
sd(Dataset$NO2+10)# Ecart-type (Standard Deviation), ne change pas de valeur avec le plus 10
sd(Dataset$NO2*2)

tab= table(Dataset$CLIMAT) #effectifs
prop.table(tab)#fréquence
pie(tab)

x= c(Dataset$NO2,25)
summary(x)
sd(x)

###
Dataset$TEMP
boxplot(Dataset$TEMP)
dim(Dataset)
Dataset[-32,]$TEMP #enlever ville Error
boxplot(Dataset[-32,]$TEMP)

subset(Dataset, Dataset$TEMP>0) #enlever ville Error aussi
which(row.names(Dataset)=="Error") #position de ville Error

##### Transformer varianle quanti vers quali
summary(Dataset$SUNSHINE)
SUN= hist(Dataset$SUNSHINE,breaks=c(0,1793,2085,2917))
# 0 = min SUNSHINE
# 2917 = max SUNSHINE
# breaks = faire des tranches
# classe 1 = [0, 1793] = peu soleillé
# classe 2= [1793, 2085] = modéré
# classe 3 = [2085,2917]= très soleillé

#variable SUNSHINE (quantative) devients SUN (qualitative)
SUN$counts # effectifs dans chaque classe
barplot(SUN,names.arg=c("PEU","MODERE","TRES")) 
pie(SUN$counts)

## comme exo 4 TD (superficie)
moyenne =1 / sum(SUN$counts) * sum(SUN$counts*SUN$mids)
moyenne
mean(Dataset$SUNSHINE)
