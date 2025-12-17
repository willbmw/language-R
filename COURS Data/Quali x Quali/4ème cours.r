A= matrix(c(15,20,56,72,
            9,10,15,26,
            17,35,63,62), nrow = 3, byrow = T)
row.names(A)= c("bleus", "verts", "marrons")
colnames(A)= c("bruns", "chatains", "roux", "blonds")
A # donnés dans exemple CM (tableau des effectifs)

prop.table(A)# tableau fréquences

Lin= prop.table(A, 1)# profils lignes
rowSums(Lin)# sommes des lignes = 1

Col = prop.table(A,2) # profils colonnes
colSums(Col) # vérifier sommes des cols = 1

addmargins(A) # effectifs marginales

LinMoy = colSums(A)/sum(A) # profil ligne moyenne
rbind(Lin, LinMoy) # ajouter profil ligne moyenne dans matrice profils lignes
mosaicplot(rbind(Lin, LinMoy)) # graphique

ColMoy = rowSums(A)/sum(A)# profil col moyen
cbind(Col, ColMoy)
mosaicplot(t(cbind(Col, ColMoy))) # graphique ! oubliez pas de transposer la matrice !

# test khi 2 
res= chisq.test(A) # test khi-2
res$statistic # khi-2
res$parameter # ddl
qchisq(0.95, 6) # seuil avec niveau de confiance 95% et ddl = 6
res$expected # effectifs théoriques
# khi 2 = 8.04 < seuil = 12.59 donc deux variables sont indépendentes! 
# vérifier les conditions:
sum(A) # n =400 > 30
res$expected # effectifs théoriques # t_ij > 5

# Le test est fiable: on peut dire que couleur de cheveux est ind. de couleur de yeux 
# avec niveau de confiance 95%


#TD QUALI QUALI 

B=matrix(c(45,49,16,11,4,6), nrow=3 ,byrow = T )
B
row.names(B)=c("Bac+3","Bac+5","Bac+8")
B
colnames(B)=c("F","H")
B
addmargins(B) #effectif marginales 
prop.table(B)#tableau des frequences 
Lin1= prop.table(B,1)#1=lignes
Lin
col1=prop.table(B,2)#2=colonnes
col1

LinMoy =colSums(B)/sum(B)#profile lignes moyenne
rbind(Lin1,LinMoy)
mosaicplot(rbind(Lin1,LinMoy))

ColMoy =rowSums(B)/sum(B)#profile lignes moyenne
ColMoy
rbind(col1,ColMoy)
mosaicplot(t(cbind(col1,ColMoy))) #quand on fait les colonnes on est obligé de transposée 

#test ki-2
res= chisq.test(B) # test khi-2
res$statistic # khi-2
res$parameter # ddl
qchisq(0.95, 2) # seuil avec niveau de confiance 95% et ddl = 2
res$expected # effectifs théoriques
sum(B) # n =400 > 30
res$expected # effectifs théoriques # t_ij > 5
#Le test du khi-deux n’est pas valide car au moins un effectif théorique est inférieur à 5.
#On ne peut donc pas conclure sur l’indépendance des variables. 



#exo 3
Lenses= read.table("~/Desktop/Lenses.txt", header = T)
Lenses
tab <- table(Lenses$Recommendation, Lenses$Age)
tab
prop.table(tab)
Lin= prop.table(tab, 1)# profils lignes
rowSums(Lin)
Col = prop.table(tab,2) # profils colonnes
colSums(Col)
LinMoy = colSums(tab)/sum(tab)
rbind(Lin, LinMoy) # ajouter profil ligne moyenne dans matrice profils lignes
mosaicplot(rbind(Lin, LinMoy)) # graphique
mosaicplot(Lin)
ColMoy = rowSums(tab)/sum(tab)# profil col moyen
cbind(Col, ColMoy)
mosaicplot(t(cbind(Col, ColMoy))) # graphique ! oubliez pas de transposer la matrice !
res= chisq.test(tab)
res$expected
prop.table(res$expected)
res$statistic # khi-2
res$parameter # ddl
qchisq(0.95, 4)
res$expected #resultat inferieur a 5 alors pas fiable

#exo 2

exo2 = read.table("~/Desktop/Chomage.txt", header = T, sep = ";", dec = ".")
exo2
A14.24 = exo2$H15.24 + exo2$F15.24
A25.49 = exo2$H25.49 + exo2$F25.49
A50plus = exo2$H50et. + exo2$F50et.

CA = matrix (c(A14.24, A25.49, A50plus), ncol = 3, byrow = F)
CA
row.names(CA)= row.names(exo2)
colnames(CA) = c("A14-24", "A15-49", "A50plus")
CA = CA [-6, ] # enlever la ligne "Total"
CA

# profils linges/ profils colonnes / test khi 2 (comme d'hab)
# question 4 Sexe et Durée de chomage
exo2
SC =cbind(exo2$HTotal, exo2$FTotal)
SC
row.names(SC)= row.names(exo2)
colnames(SC) = c("H", "F")
SC = SC [-6, ] # enlever la ligne "Total"
Lin= prop.table(SC)# profils lignes
rowSums(SC)
LinMoy = colSums(SC)/sum(SC) # profil ligne moyenne
rbind(Lin, LinMoy) # ajouter profil ligne moyenne dans matrice profils lignes
mosaicplot(rbind(Lin, LinMoy)) # graphique

