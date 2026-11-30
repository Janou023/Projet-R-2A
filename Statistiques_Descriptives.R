##BUT : expliquer le score mémoire (sur échellle de 0 à 100)
  #P1 : analyse descr des donnees (stat descr + ACP)
  #P2 : reg lin multiple (simplifier jeu de donnees)
    # méythodes : AIC, approche pas à pas asc ou desc
  #P3 : commenter resultat (lien psycho cog (cf feuille))



#importer donnees
install.packages("readxl")
library(readxl)
donnees <- read_excel("donnees-projet-modelisation-stat-2026-2027.xlsx")
donnees <- as.data.frame(donnees)

head(donnees)
summary(donnees)

plot(donnees)
library(PCAmixdata)
resPCA<-PCAmix(donnees,graph=FALSE)
round(resPCA$eig,digits=2)
#Pour déterminer le nombre de composantes à retenir, nous avons appliqué le critère de Kaiser. Ce dernier suggère de ne conserver que les axes dont la valeur propre (Eigenvalue) est supérieure à 1
#on pourrait donc enlever dim 14,13,12,11,10 ET peut être 9,8,7 
round(resPCA$quanti$cos2, digits=2)
#jsp pas trop à quoi ça sert, mettre les 2 en lien ?

#enlever id

plot(resPCA,choice="cor")
plot(resPCA,choice="ind")


#ancien tp (tp2_ozone)
res0<-lm(maxO3~,data=ozone[,1:11]) #compléter ?
summary(res0)
step (res0)

res1<-lm(formula=maxO3~T12+Ne9+Vx9+maxO3v, data=ozone[,1:11])
summary(res1) #modèle simplifié