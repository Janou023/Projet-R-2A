##BUT : expliquer le score mémoire (sur échellle de 0 à 100)
  #P1 : analyse descr des donnees (stat descr + ACP)
  #P2 : reg lin multiple (simplifier jeu de donnees)
    # méythodes : AIC, approche pas à pas asc ou desc
  #P3 : commenter resultat (lien psycho cog (cf feuille))


#importer des donnees et préparation
install.packages("readxl")
library(readxl)

set.seed(123)
donnees <- read_excel("donnees-projet-modelisation-stat-2026-2027.xlsx")
donnees <- as.data.frame(donnees)
y <- "Score_memoire"
chrono <- as.factor(donnees$Chronotype)

#donnees$ID <- NULL #enlever identifiant du modèle

# --- Univarié ---
head(donnees)
summary(donnees)
sd(donnees$Score_memoire)
apply(donnees, 2, sd)
table(chrono)

par(mfrow = c(3, 5)); for (v in names(donnees)) hist(donnees[[v]], main = v, xlab = "")
par(mfrow = c(3, 5)); for (v in names(donnees)) boxplot(donnees[[v]], main = v)
par(mfrow = c(1, 1))

# --- Bivarié ---
round(cor(donnees), 2)
round(cor(donnees)[y, ], 2) # corrélations avec le score
pairs(donnees[, c(y, "Attention", "Stress", "Charge_cognitive",
                  "Sommeil_h", "Qualite_sommeil")])

# --- Par chronotype ---
plot(Score_memoire ~ chrono, data = donnees)
tapply(donnees$Score_memoire, chrono, summary)
bartlett.test(donnees$Score_memoire, chrono)
t.test(Score_memoire ~ chrono, data = donnees)

# --- Estimation finale (à adapter selon le modèle de C) ---
res <- lm(Score_memoire ~ Sommeil_h + Qualite_sommeil + Stress + Attention +
            Charge_cognitive + Age + Activite_physique + Motivation,
          data = donnees)
summary(res) # coefficients, tests de Student, R² ajusté
confint(res) # intervalles de confiance à 95 %



#FAIT AVANT
plot(donnees)
install.packages("PCAmixdata")
library(PCAmixdata)
donnees$ID <- NULL 
#donnees$Chronotype <- as.factor(donnees$Chronotype)
X <- donnees[, setdiff(names(donnees), c("Score_memoire", "Chronotype"))]
resPCA <- PCAmix(X, graph = FALSE)
round(resPCA$eig,digits=2)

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

