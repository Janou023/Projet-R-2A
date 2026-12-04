##BUT : expliquer le score mémoire (sur échellle de 0 à 100)
  #P1 : analyse descr des donnees (stat descr + ACP)
  #P2 : reg lin multiple (simplifier jeu de donnees)
    # méythodes : AIC, approche pas à pas asc ou desc
  #P3 : commenter resultat (lien psycho cog (cf feuille))


#importer des donnees et préparation
library(readxl)

set.seed(123)
donnees <- read_excel("donnees-projet-modelisation-stat-2026-2027.xlsx")
donnees <- as.data.frame(donnees)
y <- "Score_memoire"
chrono <- as.factor(donnees$Chronotype)

donnees$ID <- NULL #enlever identifiant du modèle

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
library(PCAmixdata)
library(ClustOfVar)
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

# Eboulis des valeurs propres : le seuil de Kaiser est indique par la ligne rouge.
barplot(resPCA$eig[, 1], names.arg = seq_len(nrow(resPCA$eig)),
        xlab = "Dimension", ylab = "Valeur propre",
        main = "Eboulis des valeurs propres")
abline(h = 1, col = "red", lty = 2)

# Chronotype est supplementaire : il ne participe pas au calcul des axes.
# On projette les barycentres des groupes sur le plan des individus.
scores_ind <- resPCA$ind$coord[, 1:2, drop = FALSE]
barycentres_chrono <- aggregate(
  scores_ind,
  by = list(Chronotype = chrono),
  FUN = mean
)
plot(scores_ind[, 1], scores_ind[, 2],
     xlab = "Dimension 1", ylab = "Dimension 2",
     main = "Individus et barycentres par chronotype",
     pch = 16, col = "grey70")
points(barycentres_chrono[, 2], barycentres_chrono[, 3],
       pch = 19, col = c("blue", "orange"), cex = 1.5)
text(barycentres_chrono[, 2], barycentres_chrono[, 3],
     labels = barycentres_chrono$Chronotype, pos = 3)

# Clustering des variables : la stabilite aide a choisir le nombre de groupes.
arbre_variables <- ClustOfVar::hclustvar(X.quanti = X)
plot(arbre_variables)
stab_variables <- ClustOfVar::stability(arbre_variables, B = 100, graph = FALSE)
k_candidats <- 2:(ncol(X) - 1)
plot(stab_variables, nmax = ncol(X) - 1)
k_variables <- k_candidats[
  which.max(stab_variables$meanCR[seq_along(k_candidats)])
]
partition_variables <- ClustOfVar::cutreevar(arbre_variables, k = k_variables)
k_variables
partition_variables$cluster
summary(partition_variables)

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

AIC(res0, res_back, res_forw, res_both, res_bic)
BIC(res0, res_back, res_forw, res_both, res_bic)
#modele aic retire 3 variables alors que le bic en retire 4 (on les voit dans formula res_back et formula res_bic)
#y a 3 avraibles communes qui sont enlevees et c'est fratrie_nombre, cafeine_tasses et reseaux_sociaux_1h. Bic enleve aussi le chronotype (p value a 0.093 -> effet possible mais incertain)
#pour voir si ça a bien un role faut faire une anova

drop1(res0, test = "F")                      
add1(res_null, scope = formula(res0), test = "F") #pour montrer ce que j'ai expliqué au dessus -> permet de voir si par rapport a leurs criteres l'aic et le bic selectionnent les variables ou non

res_chrono <- lm(Score_memoire ~ Sommeil_h + Qualite_sommeil + Stress + Attention +
                   Charge_cognitive + Age + Activite_physique + Motivation + Chronotype,
                 data = donnees)
summary(res_chrono)
#les vesperaux ont en moyenne un point de moins que les matinaux (pour savoir ça en gros R prends les matinaux comme reference et les comparent aux vesperaux
#dans chronotype 1 (dans les resultats les vesperaux ont -1.25))
#donc en gros une personne du meme age meme genre etc tout pareil mais qui est vesperale et pas matinale bah elle aura en moyenne -1 point au test score memoire
#apres l'erreur montre que 300 personnes c'est pas suffisant pour etre sur à 100% parce qu'elle est assez haute (0.78) par rapport a l'effet
#la pvalue montre ça d'ailleurs : en gros son relsulat de 0.115 montre que la chance d'observer 1 point est assez faible. C'est pas totalement du hasard mais c'est vraiment pas en dessous du seuil (0.05) qui montre que ça a un effet reel
#du coup on fait ce que bic a dit -> on ecarte le chronotyyyyype


res_inter <- lm(Score_memoire ~ (Sommeil_h + Stress + Attention) * Chronotype +
                  Qualite_sommeil + Charge_cognitive + Age + Activite_physique + Motivation,
                data = donnees)
anova(res_chrono, res_inter)
#l'anova teste ça : est-ce que laisser l'effet du sommeil (et du stress, et de l'attention) être différent selon le chronotype améliore le modèle ?
#elle crée alors deux modeles : un qui dit que l'effet du sommeil/stress/attention est le meme pour tout le monde (M1) et un qui dit que c'est different selon le chronotype (M2)
#il y a un peu moins d'erreur (RSS) dans le deuxieme modele. Cad qu'il se trompe un peu moins (mais la difference est vraiment minimine)



##### PARTIE B : VALIDATION ET PREDICTION #####

# Modele retenu par la selection BIC (a remplacer si le groupe en valide un autre).
modele_final <- res_bic

# Graphique residus / valeurs ajustees : rechercher une repartition aleatoire
# autour de zero et une dispersion a peu pres constante.
par(mfrow = c(1, 2))
plot(modele_final$fitted, modele_final$residuals,
     xlab = "Valeurs ajustees", ylab = "Residus",
     main = "Residus en fonction des valeurs ajustees")
abline(h = 0, col = 2)
hist(modele_final$residuals, main = "Histogramme des residus",
     xlab = "Residus")
par(mfrow = c(1, 1))

# Le graphique des residus studentises aide a reperer les observations atypiques.
residus_studentises <- rstudent(modele_final)
plot(residus_studentises, ylab = "Residus studentises",
     ylim = c(-3.5, 3.5))
abline(h = c(-2, 0, 2), lty = c(2, 1, 2))

# Test de normalite des residus (a interpreter avec le graphique et la taille
# de l'echantillon).
shapiro.test(modele_final$residuals)

# Predictions pour les observations du jeu de donnees. L'intervalle de
# confiance concerne la moyenne estimee ; l'intervalle de prediction concerne
# une observation individuelle. Aucun resultat n'est exporte dans un fichier.
predictions_IC <- predict(modele_final, newdata = donnees,
                          interval = "confidence")
head(predictions_IC)

previsions_PI <- predict(modele_final, newdata = donnees,
                         interval = "prediction")
head(previsions_PI)
