########################################################
##
###   Étude des déterminants de la performance environnementale des entreprises de EUROSTOXX 600
####  ngbinetou
##
#######################################################



########################################################
##
###   Objectif: Étudier les déterminants de la performance
##              environnementale en fonction des performances économiques,  
##              financières et de gouvernance des entreprises.
##
#######################################################


###########################
##### Installation et chargement des packages nécessaires
###########################

# Installation des packages nécessaires
install.packages(c("ggplot2", "readxl", "lmtest", "normtest",
                    "corrplot", "reshape2","rcompanion"))

# Chargement des packages
library(ggplot2) 
library(readxl)
library(lmtest) 
library(normtest)
library(corrplot)
library(reshape2)


# Supprimer tous les objets
#rm(list = ls())

###########################
##### Importation et aperçu des données
###########################

eurostoxx_data <- read_excel("variables_EuroStoxx600.xlsx")
head(eurostoxx_data)
colnames(eurostoxx_data)
str(eurostoxx_data)



#####################################################################################
#     Dans cette étude, nous allons nous limiter à la première variable comme mesure de la 
#     performance environnementale de l’entreprise. Pourquoi on exclut la variable 
#     2(Carbon Intensity per Energy Produced)
####################################################################################


# Selection des entreprises avec la colonne "Carbon Intensity per Energy Produced" renseignée
carbon_energy_data <- eurostoxx_data[eurostoxx_data$`Carbon Intensity per Energy Produced` != "NA", ]

# Affichage des noms des entreprises correspondant 
carbon_energy_data$`Company Name`

#La variable "Carbon Intensity per Energy Produced" présente une faible variabilité, car seule
#une entreprise (Naturgy Energy Group SA) a une valeur (301), ce qui la rend peu informative 
#pour l'analyse globale de la performance environnementale des entreprises de l'EuroStoxx 600. 
#De plus, cette mesure est plus spécifique à la pollution donc son exclusion permet de se 
#concentrer sur un indicateur plus robuste et pertinent (EPS) et assure la validité du modèle
#économétrique. 



#####################################################################################
#           Etude ACP afin d’identifier le(s) facteur(s) important(s) qui 
#           peuvent synthétiser les variations des variables selectionnées
####################################################################################

#Installons et chargons les librairies complémentaires à l'ACP
install.packages("FactoMineR")
library(FactoMineR)
install.packages ("factoextra")
library(factoextra)


# Sélection des colonnes pour l'ACP
variables_prix <- eurostoxx_data[, c("1-day Price PCT Change\r\n(Σ=Avg)",
                                     "5-day Price PCT Change\r\n(Σ=Avg)",
                                     "4-week Price PCT Change\r\n(Σ=Avg)",
                                     "13-week Price PCT Change\r\n(Σ=Avg)",
                                     "26-week Price PCT Change\r\n(Σ=Avg)",
                                     "YTD Price PCT Change\r\n(Σ=Avg)",
                                     "52-week Price PCT Change\r\n(Σ=Avg)",
                                     "Price 52 Week High\r\n(Σ=Avg)")]

# Renommer les colonnes pour plus de lisibilité
colnames(variables_prix) <- c("1_day", "5_day", "4_week", "13_week", "26_week", 
                              "YTD", "52_week", "Price_52_week_high")
# Suppression des lignes avec des valeurs manquantes
variables_prix <- na.omit(variables_prix)

# Apperçu des données pour l'ACP
summary(variables_prix)
str(variables_prix)

# Calcul de la matrice de corrélation
matrice_correlation <- cor(variables_prix, use = "complete.obs")

# Heatmap de la matrice de corrélation 
corrplot(matrice_correlation,
         method = "color",                         
         type = "upper",                            
         order = "hclust",                           
         tl.col = "black",                           
         tl.srt = 45,                               
         tl.cex = 0.6,
         addCoef.col = "black",                     
         number.cex = 0.6,                           
         col = colorRampPalette(c("#FF4E07",         
                                  "#E7B800",         
                                  "#00FF00"))(200),  
         cl.cex = 0.6,                               
         cl.lim = c(-1, 1))                          



# Réalisons l'ACP sur les données
acp_eurostoxx <- PCA(variables_prix, scale.unit = TRUE, graph = F)
names(acp_eurostoxx)
acp_eurostoxx$eig
acp_eurostoxx$var
# Résumé des résultats
summary(acp_eurostoxx)

# Visualisation des valeurs propres
barplot(acp_eurostoxx$eig[, 2],
        names.arg = 1:nrow(acp_eurostoxx$eig),
        main = "Pourcentage de Variance Expliquée",
        xlab = "Composantes Principales",
        ylab = "Pourcentage de Variance Expliquée",
        col = "steelblue")
lines(x = 1:nrow(acp_eurostoxx$eig), acp_eurostoxx$eig[, 2], type = "b", pch = 19, col = "red")


# Cercle de corrélation
fviz_pca_var(acp_eurostoxx,
             col.var = "cos2",
             gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
             repel = TRUE,
             title = "Cercle de Corrélation des Variables")



# Contribution des variables à la premiere composante
fviz_contrib(acp_eurostoxx, choice = "var", axes = 1, top = 8)


# Visualiser les individus avec la couleur en fonction du cos² (qualité de la représentation)
fviz_pca_ind(acp_eurostoxx, col.ind = "cos2") +
  scale_color_gradient2(low = "blue", mid = "white", high = "red", midpoint = 0.50) +
  theme_minimal()


# Extraction de la première composante
variables_prix$Fi <- acp_eurostoxx$ind$coord[, 1]

# Affichage de la nouvelle variable Fi
head(variables_prix$Fi)






#####################################################################################
#     Les statistiques descriptives et les graphes importants en
#     différenciant les variables qualitatives des variables quantitatives 
####################################################################################


#####################################################################################
# Nettoyage des données et conversion des variables numériques
#####################################################################################

# Fonction pour convertir et traiter les erreurs de type.
convert_to_numeric <- function(x) {
  x <- gsub("[^0-9.-]", "", x)  
  as.numeric(x)  
}  

# Application de la fonction sur les colonnes à convertir
eurostoxx_data$`EMPLOYEES` <- convert_to_numeric(eurostoxx_data$`EMPLOYEES`)
eurostoxx_data$`OPERATING PROFIT MARGIN` <- convert_to_numeric(eurostoxx_data$`OPERATING PROFIT MARGIN`)
eurostoxx_data$`NET SALES OR REVENUES` <- convert_to_numeric(eurostoxx_data$`NET SALES OR REVENUES`)
eurostoxx_data$`RETURN ON INVESTED CAPITAL` <- convert_to_numeric(eurostoxx_data$`RETURN ON INVESTED CAPITAL`)
eurostoxx_data$`Environment Pillar Score` <- convert_to_numeric(eurostoxx_data$`Environment Pillar Score`)
eurostoxx_data$`Value - Board Structure/Independent Board Members` <-
  convert_to_numeric(eurostoxx_data$`Value - Board Structure/Independent Board Members`)
eurostoxx_data$`OPERATING INCOME` <- convert_to_numeric(eurostoxx_data$`OPERATING INCOME`)
eurostoxx_data$`Value - Board Structure/Strictly Independent Board Members` <- 
  convert_to_numeric(eurostoxx_data$`Value - Board Structure/Strictly Independent Board Members`)
eurostoxx_data$`Carbon Intensity per Energy Produced` <-
  convert_to_numeric(eurostoxx_data$`Carbon Intensity per Energy Produced`)

# Sélection des colonnes nécessaires et suppression des valeurs manquantes
colonnes_utiles <- c("Environment Pillar Score", "EMPLOYEES", "OPERATING PROFIT MARGIN",
                     "NET SALES OR REVENUES", "Market Cap\r\n(Σ=Avg)", "RETURN ON INVESTED CAPITAL", 
                     "CSR Sustainability Committee", "Value - Board Structure/Independent Board Members", 
                     "COUNTRY OF DOMICIL")

# Identifie les lignes valides (sans NA) dans le jeu de données principal
valid_rows <- complete.cases(eurostoxx_data[, colonnes_utiles])

# Crée `eurostoxx_data_valid_rows` avec uniquement les lignes valides
eurostoxx_data_valid_rows <- eurostoxx_data[valid_rows, ]

# Aligne Fi sur les lignes valides
eurostoxx_data_valid_rows$Fi <- variables_prix$Fi[valid_rows]

dim(eurostoxx_data_valid_rows) 
#On voit que la variable a été bien ajouté aux lignes valides (28 variables maintenant)

###########################
##### Analyse descriptive des variables quantitatives
###########################

# Statistiques descriptives pour la variable "Environment Pillar Score"
mean(eurostoxx_data_valid_rows$`Environment Pillar Score`, na.rm = TRUE)
var(eurostoxx_data_valid_rows$`Environment Pillar Score`, na.rm = TRUE)
sd(eurostoxx_data_valid_rows$`Environment Pillar Score`, na.rm = TRUE)
summary(eurostoxx_data_valid_rows$`Environment Pillar Score`)

#L'EPS varie de manière significative entre les entreprises de l'EuroStoxx 600.
#La médiane élevée par rapport à la moyenne confirme également que plusieurs entreprises obtiennent de bons 
#scores en matière de performance environnementale, bien que quelques entreprises aient des scores faibles.

# Statistiques descriptives des autres variables quantitatives pertinentes
summary(eurostoxx_data_valid_rows$`Market Cap\r\n(Σ=Avg)`)
summary(eurostoxx_data_valid_rows$`NET SALES OR REVENUES`)
summary(eurostoxx_data_valid_rows$`OPERATING INCOME`)
summary(eurostoxx_data_valid_rows$`OPERATING PROFIT MARGIN`)
summary(eurostoxx_data_valid_rows$`RETURN ON INVESTED CAPITAL`)

# Nous avons une forte hétérogénéité dans les caractéristiques financières des entreprises de l'EuroStoxx 600. Ces résultats 
#mettent en lumière la diversité des entreprises en termes de taille, de revenus et 
#de rentabilité, ce qui pourrait influencer leur score de performance environnementale (EPS).


# Visualisation : Histogramme de "Environment Pillar Score"
ggplot(eurostoxx_data_valid_rows, aes(x=`Environment Pillar Score`)) +
  geom_histogram(binwidth = 1, fill = "skyblue", color = "black") +
  ggtitle("Histogramme de l'Environment Pillar Score")
#L'histogramme permet de voir comment l’Environment Pillar Score (EPS) est réparti 
#parmi les entreprises,les classes de scores les plus fréquentes se retrouvent entre 50 et 100.

# Visualisation avec couleur par pays
ggplot(data = eurostoxx_data_valid_rows, aes(x = 1:nrow(eurostoxx_data_valid_rows), y = `Environment Pillar Score`,
                                             colour = `COUNTRY OF DOMICIL`)) + 
  geom_point(size = 4)
#Nous comparons visuellement les scores environnementaux des entreprises 
#de différents pays et nous remarquons qu'ils varient meme au sein d'un meme pays.

# Boxplot pour observer la distribution des scores environnementaux par pays
ggplot(data = eurostoxx_data_valid_rows, aes(x = 1:nrow(eurostoxx_data_valid_rows), y = `Environment Pillar Score`, 
                                             colour = `COUNTRY OF DOMICIL`)) + 
  geom_boxplot()
#Chaque boxplot représente la distribution des scores environnementaux pour les entreprises dans chaque pays. Il montre la médiane, l'intervalle interquartile 
#, ainsi que les valeurs aberrantes qui sont trés peu.

# Graphique avec faceting par comité de durabilité
ggplot(data = eurostoxx_data_valid_rows, aes(x = `Environment Pillar Score`, y = `Market Cap\r\n(Σ=Avg)`)) + 
  geom_point() + facet_grid(`CSR Sustainability Committee` ~ .)
#Ce scatter plot visualise les relations entre les scores environnementaux et la taille des entreprises 
#en fonction de leur engagement dans les pratiques de durabilité CSR (avec les modalités oui ou non).


# Nuage de points pour la relation entre "Environment Pillar Score" et "Market Cap"
ggplot(data = eurostoxx_data_valid_rows, aes(x = `Environment Pillar Score`, y = `Market Cap\r\n(Σ=Avg)`)) + 
  geom_point(color = "blue") + 
  geom_smooth(method = "lm", color = "red") +
  ggtitle("Relation entre Performance Environnementale et Market Cap")
#Ce graphe nous nous offre un apercu sur la corrélation potentielle entre la performance 
#environnementale des entreprises et leur capitalisation boursière qui ne semble pas forte.

# Nuage de points pour la relation entre "Environment Pillar Score" et "OPERATING INCOME"
ggplot(data = eurostoxx_data_valid_rows, aes(x = `Environment Pillar Score`, y = `OPERATING INCOME`)) + 
  geom_point(color = "green") + 
  geom_smooth(method = "lm", color = "red") +
  ggtitle("Relation entre Performance Environnementale et Operating Income")
#Ce graphe nous permet de voir que les entreprises ayant des pratiques environnementales 
#solides ont tendances à etre rentables.



# Statistiques descriptives pour Fi
summary(eurostoxx_data_valid_rows$Fi)

# Histogramme de Fi
ggplot(eurostoxx_data_valid_rows, aes(x = Fi)) +
  geom_histogram(binwidth = 1, fill = "skyblue", color = "black") +
  ggtitle("Histogramme de la composante principale Fi")
# Interprétation : Cet histogramme montre la distribution de Fi (une mesure synthétique des variations des prix).


###########################
##### Calcul de la corrélation pour les variables quantitatives
###########################

# Sélection des variables quantitatives
quant_vars <- eurostoxx_data_valid_rows[, c("Environment Pillar Score", "Market Cap\r\n(Σ=Avg)", "OPERATING INCOME", "NET SALES OR REVENUES","Fi")]

# Calcul de la matrice de corrélation
cor_matrix <- cor(quant_vars, use = "complete.obs")
cor_matrix


# Visualisation de la matrice de corrélation
cor_matrix_melted <- melt(cor_matrix)
ggplot(cor_matrix_melted, aes(x=Var1, y=Var2, fill=value)) +
  geom_tile() +
  scale_fill_gradient2(midpoint=0, low="blue", high="red", mid="white") +
  theme_minimal() +
  ggtitle("Matrice de Corrélation")

#La matrice de corrélation montre que l'Environment Pillar Score a des liens faibles à modérés avec les 
#performances financières des entreprises. Les variables financières sont, quant à elles, fortement corrélées entre elles.


###########################
##### Analyse descriptive des variables qualitatives
###########################


# Conversion des variables qualitatives en facteurs pour une bonne gestion.
eurostoxx_data_valid_rows$`COUNTRY OF DOMICIL` <- factor(eurostoxx_data_valid_rows$`COUNTRY OF DOMICIL`)
eurostoxx_data_valid_rows$`CSR Sustainability Committee` <- factor(eurostoxx_data_valid_rows$`CSR Sustainability Committee`)

# Tableau de contingence entre le pays de domicile et le comité CSR
table_csr_country <- table(eurostoxx_data_valid_rows$`COUNTRY OF DOMICIL`, eurostoxx_data_valid_rows$`CSR Sustainability Committee`)

prop_table_csr_country <- prop.table(table_csr_country, 1)

round(prop_table_csr_country, 2) 

#Le tableau de contingence analyse la répartition des entreprises de l'EuroStoxx 600 en fonction de 
#leur pays de domicile et de la présence d'un comité RSE (CSR Sustainability Committee). 
#Certains pays comme la France, l'Italie, le Maroc, et le Portugal ont quasi toutes leurs 
#entreprises avec un comité RSE. D'autres pays comme le Luxembourg et la Pologne montrent des 
#proportions plus faibles d'entreprises avec un comité RSE (respectivement 43 % et 29 %).
#Les pays du Sud de l'Europe (Espagne, France, Italie) ont généralement des taux élevés 
#d'entreprises avec un comité RSE (plus de 70 %).

# Affichage du graphique mosaïque pour la relation entre le pays et le comité CSR
mosaicplot(table_csr_country, main = "Relation entre Pays et Comité CSR",
           xlab = "Pays", ylab = "Comité CSR", color = TRUE, shade=TRUE )

# Test du chi carré pour la relation entre le pays et le comité CSR
chi_squared_test <- chisq.test(table_csr_country)
chi_squared_test
#On a p_value < 1% donc il existe une relation statistiquement significative 
#entre le pays de domicile et l'appartenance au comité CSR

# Résidus du test de Chi-carré
chi_squared_residuals <- chi_squared_test$residuals
chi_squared_residuals
#Les résidus montrent qu'il y a des différences notables entre les pays en termes de leur 
#participation dans le comité CSR par rapport à ce qui serait attendu sous l'hypothèse 
#d'indépendance entre le pays et la présence dans le comité. 

###########################
##### Le V de Cramer
###########################

cv.valeur <- function(x, y) {
  n <- sum(table(x, y))
  CV <- sqrt(chisq.test(table(x, y), simulate.p.value = TRUE)$statistic /
               (n * (min(nlevels(factor(x)), nlevels(factor(y))) - 1)))
  print.noquote("Cramer V:")
  return(as.numeric(CV))
}

# Calcul du V de Cramer pour le tableau de contingence
cv.valeur(eurostoxx_data_valid_rows$`COUNTRY OF DOMICIL`, eurostoxx_data_valid_rows$`CSR Sustainability Committee`)
#La valeur de Cramér's V est de 0.34, ce qui indique une association forte entre les deux variables : 
#le pays de domicile et la présence dans le comité CSR

###########################
##### Tests statistiques : Tests de normalité et de corrélation
###########################

# Test de normalité pour "Environment Pillar Score"
shapiro.test(eurostoxx_data_valid_rows$`Environment Pillar Score`)
#La p-value est faible, ce qui indique que la variable "Environment Pillar Score" 
#ne suit pas une distribution normale.

# Test de corrélation entre "Environment Pillar Score" et "OPERATING INCOME"
cor.test(eurostoxx_data_valid_rows$`Environment Pillar Score`, eurostoxx_data_valid_rows$`OPERATING INCOME`,
         use = "complete.obs")
#On a une corrélation faible mais significative. Ce qui suggère qu'il existe une légère relation positive 
#entre l'EPS et le revenu d'exploitation des entreprises de l'EuroStoxx 600.


#####################################################################################
#     Interprétations des résultats empiriques de notre estimation par
#     la regression linéaire multiple 
####################################################################################



# Le modèle de la régression linéaire
mod1 <- lm(`Environment Pillar Score` ~ `COUNTRY OF DOMICIL` + EMPLOYEES + 
             `OPERATING PROFIT MARGIN` + `NET SALES OR REVENUES` + 
             `Market Cap\r\n(Σ=Avg)` + `RETURN ON INVESTED CAPITAL` + 
             `CSR Sustainability Committee` + `Value - Board Structure/Independent Board Members`+`Fi`, 
           data = eurostoxx_data)

# Le modèle de la régression linéaire avec Fi

mod2 <- lm(`Environment Pillar Score` ~ `COUNTRY OF DOMICIL` + EMPLOYEES + 
             `OPERATING PROFIT MARGIN` + `NET SALES OR REVENUES` + 
             `Market Cap\r\n(Σ=Avg)` + `RETURN ON INVESTED CAPITAL` + 
             `CSR Sustainability Committee` + `Value - Board Structure/Independent Board Members` + Fi, 
           data = eurostoxx_data_valid_rows)

#Résumé du modèle
summary(mod2)


#Cherchons le pays de référence
levels(eurostoxx_data_valid_rows$`COUNTRY OF DOMICIL`)
#Le pays de reference etait Bangladesh

#Prenons la france comme pays de référence
eurostoxx_data_valid_rows$`COUNTRY OF DOMICIL` <- relevel(eurostoxx_data_valid_rows$`COUNTRY OF DOMICIL`, ref = "FR")
levels(eurostoxx_data_valid_rows$`COUNTRY OF DOMICIL`)

# Résumé du modèle
summary(mod1)
#Nous avons une F-statistic de 10.85. Le test global du modèle est très significatif (p-value < 2.2e-16),
#indiquant que le modèle est bien ajusté et que les variables explicatives ensemble ont une relation significative avec 
#la variable dépendante.

#En revanche, on a un petit R-carré se qui montre qu'il y aurait d'autres  facteurs.

#Interprétations des coefficients

#Pays de domicile : Certains pays comme l'Espagne et la France ont un "Environment Pillar Score" plus élevé.
#Variables économiques : Un bénéfice d'exploitation plus élevé est associé à un score plus bas, tandis que des revenus nets 
#plus élevés et une capitalisation boursière plus grande sont positivement liés au score environnemental.
#Gouvernance : La présence d'un comité CSR est fortement associée à un meilleur score environnemental,
#tout comme une structure de conseil indépendante.


# Test de la significativité globale du modèle
anova(mod1)
#Le test ANOVA du modèle linéaire révèle que plusieurs variables sont significativement liées au "Environment Pillar Score", 
#indiquant leur influence sur la performance environnementale des entreprises. Parmi les variables significatives, on retrouve 
#investi,le pays de domicile, le nombre d'employés, la marge bénéficiaire d'exploitation, les revenus nets, le retour sur le capital  
# très faible, ce qui suggère qu'elles jouent un rôle le comité CSR, et la structure du conseil d'administration, toutes ayant des p-valeurs 
#important dans l'explication de la variance du score environnemental. En revanche, la capitalisation boursière ne s'avère pas 
#significativement liée à ce score, ce qui suggère qu'elle n'a pas d'impact direct sur la performance environnementale dans ce modèle. 
#Ainsi, bien que de nombreux facteurs influencent la performance environnementale des entreprises, la capitalisation boursière semble en 
#être un facteur négligeable dans ce contexte.


# Test de l'effet global de Country of domicil dans le modèle car cette fonction nous permet de voir l'impact global de chaque 
#variable du modele
drop1(mod1, . ~ ., test = "F")
#En résumé, les variables les plus importantes pour expliquer la performance environnementale 
#des entreprises sont le pays de domicile et le comité CSR, tandis que d'autres variables, bien que significatives, peuvent être supprimées 
#sans détériorer de manière substantielle la qualité du modèle.


#Analyse de la multicolinéarité
vif(mod1)  
#Tous les VIF dans ton modèle sont faibles à modérés et ne suggèrent pas de problèmes graves de colinéarité. 


# Analyse des résidus
par(mfrow = c(2, 2))
plot(mod1)
#Le premier graphe Residuals vs Fitted nous montre les résidus en fonction des valeurs ajustées. Les points semblent 
#légèrement dispersés avec un motif, ce qui suggère que la variance des résidus  n'est pas constante. 

#Le deuxieme Q-Q Residuals  compare les résidus standardisés aux quantiles théoriques d'une distribution normale. 
#Les points suivent approximativement une ligne droite mais dévient légèrement aux extrémités, indiquant que les résidus ne
# sont pas bien distribués normalement. 

#Le Scale-Location vérifie l'homoscédasticité des erreurs. Les points ne semblent pas se disperser de manière 
# significative par rapport aux valeurs ajustées, cependant il y a une certaine variabilité. 

#Le Residuals vs Leverage montre les résidus standardisés en fonction de la leverage. Quelques points tombent en dehors 
#des lignes de Cook, indiquant des observations potentiellement influentes ou des valeurs aberrantes. 



# Test de normalité des résidus Test de Jarque-Bera
jb.norm.test(resid(mod1))
#l'hypothèse nulle de normalité des résidus est rejetée ,la valeur du test de 16.302 
#et la p-value de 0.003.

# Test de Shapiro-Wilk
shapiro.test(resid(mod1))
#Comme avec le test précédent, on rejette l'hypothèse nulle de normalité car W = 0.98568 
#et la p-value de 2.956e-05. 



# Calcul de la statistique du test de White pour vérifier l'hétéroscédasticité

# Calculer la régression de White avec les données 
white <- lm(resid(mod1)^2 ~ fitted(mod1) + I(fitted(mod1)^2), data = eurostoxx_data_valid_rows)

# R2 de la régression de White
Ru2 <- summary(white)$r.squared

# Calcul de la statistique LM
LM <- nrow(eurostoxx_data_valid_rows) * Ru2

# Calcul de la p-value du test de White
p.value <- 1 - pchisq(LM, 2)

# Résultats du test de White
Test_het_White <- c(LM, p.value)
Test_het_White

#La p-value associée à la statistique LM est significativement inférieure au seuil conventionnel 
#de 0.05 donc on rejette l'hypothèse nulle d'homoscédasticité.


# Correction de l'hétéroscédasticité avec l'estimateur robuste
# Estimation des coefficients avec un estimateur robuste
robust_se <- vcovHC(mod1, type = "HC0")

# Affichage des coefficients du modèle avec les erreurs standards robustes
coeftest(mod1, vcov = robust_se)

# Test de White pour l'hétéroscédasticité
white_test <- bptest(mod1)
white_test

#On ne peut plus rejeter l'hypothése nulle d'homoscédasticité. L'hétéroscédasticité est corrigé.
