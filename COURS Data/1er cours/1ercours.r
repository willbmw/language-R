10+2+23

#créer un vecteur 

x = c() # un vecteur
2*x+3
length(x)  #longueur de x
x=c(2,4,4,7,6,
    4,5,2,4,4,
    4,3,5,5,4,
    3,4,3,5,8,
    4,0,6,6,6,
    7,5,4,3,3,
    4,4,1,8,4,
    7,3,2,1,2) #veceur nombre de jours absence
table(x) #tableau effectifs
prop.table(table(x))#fréquences
summary(x)
min(x)
max(x)
mean(x)#moyenne
sd(x)#écart-type
#écart interquatile= Q3-Q1= 5-3=2
quantile(x, probs =c(0.25,0.5,0.75))#déciles, probs=probabilté
boxplot(x) #boite à moustache
barplot(x) #graphique à barre mais pas intéressant car n=50>20
hist(x) #histograme car n>20
#exo 4

y= c(0,5,8,11,13,17,25)
eff=c(15,18,17,30,27,19,24)
xi =c() #valeur représentative de classe
for (i in 1: length(y))
  { xi[i] = (y[i+1]+y[i]/2)}
xi
xi =xi[-8] #enlever 8ième valeur
xi

#data complète
data = rep(xi, eff) # fonction rép
mean(data)
var(data)
sd(data)
summary(data)



#######
#exemple de cours
notes= c(4,7,8,10,12,12.5,13,14,15.5,16,18,19)
eff= c(1,2,1,10,15,17,20,14,15,12,6,5)
data=rep(notes,eff)
data
summary(data)
sd(data)
quantile(data,probs=c(0.85,0.9))
