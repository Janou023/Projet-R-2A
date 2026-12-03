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
sd(donnees$Score_memoire)

plot(donnees)
install.packages("PCAmixdata")
library(PCAmixdata)
donnees$ID <- NULL 
donnees$Chronotype <- as.factor(donnees$Chronotype)
X <- donnees[, names(donnees) != "Score_memoire"]
resPCA <- PCAmix(X[, sapply(X, is.numeric)], graph = FALSE)
round(resPCA$eig,digits=2)

#Eigenvalue Proportion Cumulative
# dim 1        1.59      14.41      14.41
# dim 2        1.48      13.44      27.85
# dim 3        1.19      10.81      38.66
# dim 4        1.15      10.45      49.11
# dim 5        1.06       9.66      58.77
# dim 6        0.98       8.93      67.69
# dim 7        0.91       8.30      76.00
# dim 8        0.81       7.40      83.40
# dim 9        0.78       7.11      90.51
# dim 10       0.61       5.57      96.09
# dim 11       0.43       3.91     100.00

#Pour déterminer le nombre de composantes à retenir, nous avons appliqué le critère de Kaiser. Ce dernier suggère de ne conserver que les axes dont la valeur propre (Eigenvalue) est supérieure à 1
#on pourrait donc enlever dim 14,13,12,11,10 ET peut être 9,8,7 

#NOTE IMPORTANTE : j'ai refit l'ACP pour enlever l'id qui servait a rien et triater score memoire a part et jai transformé chronotype en qualitatif parce que sinon ça le prenait pas en compte snif
#en consequence on pourrait retenir que les 5  premiers axes -> ils expliquent 58.8% de la variance totale
#puisque le prmeier axe n'explique que 14.4%, les variables explicatives sont peu corrélées entre elles 
round(resPCA$quanti$cos2, digits=2)

#jsp pas trop à quoi ça sert, mettre les 2 en lien ?


plot(resPCA,choice="cor")
plot(resPCA,choice="ind")
# RAPPEL
# Flèche longue, proche du bord du cercle : variable bien représentée.
# Flèche courte, proche du centre : mal représentée, on n'interprète pas.
# Deux flèches proches : variables corrélées positivement.
# Deux flèches opposées : corrélées négativement.
# Deux flèches perpendiculaires : variables à peu près indépendantes.

#pour le cercle de correlation on voit que le sommeil et la qualite du sommeil sont bien representees et correlees positivement
#ces deux varibales sont a peu pres independantes des variables de stress et de charge congitives qui elle ssont bien representees et correlees entre elles positivement
#ces deux varibales sont egalement a peu pres independantes a l'attention
#l'attention est plutot bien representee et est correlee negativement au stress et a la charge cognitive -> cad que plus de l'un = moins de l'autre


##### P2 : REGRESSION LINEAIRE MULTIPLE #####


res0 <- lm(Score_memoire ~ ., data = donnees)
summary(res0)

res_back <- step(res0, direction = "backward")

res_null <- lm(Score_memoire ~ 1, data = donnees)
res_forw <- step(res_null, scope = formula(res0), direction = "forward")

res_both <- step(res0, direction = "both")

formula(res_back)
formula(res_forw)
formula(res_both)

res_bic <- step(res0, direction = "both", k = log(nrow(donnees)))
formula(res_bic)

