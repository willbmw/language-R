### Exo 2 SalaireData.txt
exo2 = read.table("~/Desktop/SalairesData.txt", header = T)
exo2
boxplot(exo2$Salaire ~ exo2$Categorie)
# salaire dépend de catégorie

fit = lm(exo2$Salaire ~ as.factor(exo2$Categorie))
anova(fit)
# interperation comme dans chapitre quanti * quanti
# 83548 / n = var inter
# 4229 / n = var intra
eta = 83548 / (83548 + 4229) #(inter / total)
# 95% variabilité de salaire est expliquées selon les modalités de catégorie
### Salaire et etablissement
### Age et caté

boxplot(exo2$age ~ exo2$Categorie)
fit = lm(exo2$age ~ as.factor(exo2$Categorie))
anova(fit)
eta= 8692.1/ (8629.1+9882.7)
eta

boxplot(exo2$age ~ exo2$Etablissement)
fit = lm(exo2$age ~ as.factor(exo2$Etablissement))
anova(fit)
eta= 303.1/(303.1+18271.7)
eta


### Exo 3 SuperieurData
exo3 = read.table("~/Desktop/EnsSuperieur.txt", header = T)
exo3
dim(exo3) 
length(exo3$Pays)
# Vinter = 1/n sum(n_i*(yibar - ybar)^2)
ybar = mean(exo3$Homme + exo3$Femme)
Vinter = 1/66 * (33*(mean(exo3$Homme)-ybar)^2 + 33*(mean(exo3$Femme)-ybar)^2)
# Vintra  = 1/n sum(ni*s_i^2)
Vintra = 1/66 * (33 *var(exo3$Homme) + 33 * var(exo3$Femme))
eta= Vinter/(Vinter+Vintra)
eta # 39%

TauxH = (exo3$Homme/exo3$Population.totale)
TauxF = (exo3$Femme/exo3$Population.totale)
ybar = mean(TauxH + TauxF)
Vinter = 1/66 * (33*(mean(TauxH)-ybar)^2 + 33*(mean(TauxF)-ybar)^2)
# Vintra  = 1/n sum(ni*s_i^2)
Vintra = 1/66 * (33 *var(TauxH) + 33 * var(TauxF))
eta= Vinter/(Vinter+Vintra)
eta #90% 