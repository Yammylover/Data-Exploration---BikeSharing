library(FactoMineR)

base <- read.table("dataset/day.csv", header = TRUE, row.names = 1, sep = ",", dec = ".")

# retrait de cnt (redondant)
dataset <- base[, -15]

# remise aux unités réelles
dataset$temp<- dataset$temp * 41
dataset$atemp<- dataset$atemp * 50
dataset$hum <- dataset$hum * 100
dataset$windspeed <- dataset$windspeed * 67


dataset$season <- factor(dataset$season, levels = 1:4,labels = c("Hiver", "Printemps", "Été", "Automne"))
dataset$yr <- factor(dataset$yr, levels = 0:1, labels = c("2011", "2012"))
dataset$workingday <- factor(dataset$workingday, levels = 0:1, labels = c("NON", "OUI"))
dataset$weathersit <- factor(dataset$weathersit, levels = 1:3,labels = c("Découvert", "Nuageux", "Pluie/Neige"))

# on retire l'observation aberrante hum = 0 
dataset <- subset(dataset, hum > 0)


# 1. Clustering sur 5 variables quantitatives

# Matrice de corrélation : temp et atemp sont corrélées à 0.99 -> on retire atemp
round(cor(dataset[, c("temp", "atemp", "hum", "windspeed", "casual", "registered")]), 2)

vars_5 <- c("temp", "hum", "windspeed", "casual", "registered")
X <- scale(dataset[, vars_5])

# 1.1 Choix du nombre de clusters k
set.seed(0)
R2 <- c()
for (k in 2:10) {
  cl <- kmeans(X, centers = k, nstart = 20)
  R2[k - 1] <- cl$betweenss / cl$totss
}

plot(2:10, R2 * 100, type = "b", pch = 19, col = "steelblue",
     xlab = "Nombre de clusters (k)",
     ylab = "Inertie expliquée R² (%)",
     main = "Évolution du R² en fonction de k")

# 1.2 nombre de clusters k-means retenue (k = 4)
km4 <- kmeans(X, centers = 4, nstart = 20)
km4$size
round(km4$betweenss / km4$totss * 100, 1)   # R² = 49.3 %

dataset$cluster <- factor(km4$cluster, labels = c("Cluster 1", "Cluster 2", "Cluster 3", "Cluster 4"))

# 1.3 Validation par CAH
d <- dist(X, "euclidean")
cah <- hclust(d, "ward.D2")

plot(cah, labels = FALSE, hang = -1,
     main = "Dendrogramme de la CAH (Ward)",
     xlab = "730 journées", sub = "")
par(lwd = 3)
rect.hclust(cah, k = 4, border = c("red", "steelblue", "forestgreen", "purple"))
par(lwd = 1)

cah4 <- cutree(cah, k = 4)
tab_comp <- table(Kmeans = km4$cluster, CAH = cah4)
tab_comp

# Taux de concordance entre k-means et CAH
concordance <- sum(apply(tab_comp, 1, max)) / nrow(dataset) * 100
round(concordance, 1)   # 77.7 %


# 2. Analyse quantitative et projection sur l'ACP

# Moyennes par cluster
c1 <- subset(dataset, cluster == "Cluster 1")[, vars_5]
c2 <- subset(dataset, cluster == "Cluster 2")[, vars_5]
c3 <- subset(dataset, cluster == "Cluster 3")[, vars_5]
c4 <- subset(dataset, cluster == "Cluster 4")[, vars_5]

moyennes <- rbind(
  "Cluster 1" = apply(c1, 2, mean),
  "Cluster 2" = apply(c2, 2, mean),
  "Cluster 3" = apply(c3, 2, mean),
  "Cluster 4" = apply(c4, 2, mean)
)
round(moyennes, 1)

# Boîtes à moustaches par cluster
couleurs <- c("red", "steelblue", "forestgreen", "purple")
par(mfrow = c(2, 3))
boxplot(temp ~ cluster, data = dataset, col = couleurs, main = "Température (°C)", las = 2)
boxplot(hum ~ cluster, data = dataset, col = couleurs, main = "Humidité (%)", las = 2)
boxplot(windspeed ~ cluster, data = dataset, col = couleurs, main = "Vent (km/h)", las = 2)
boxplot(casual ~ cluster, data = dataset, col = couleurs, main = "Occasionnels (casual)", las = 2)
boxplot(registered ~ cluster, data = dataset, col = couleurs, main = "Abonnés (registered)", las = 2)
plot(dataset$registered, dataset$casual, col = couleurs[km4$cluster], pch = 19, cex = 0.7,
     xlab = "Abonnés (registered)", ylab = "Occasionnels (casual)",
     main = "Occasionnels vs Abonnés")
par(mfrow = c(1, 1))

# Projection des 4 clusters sur le plan ACP (Axes 1 et 2)
dataset_acp <- dataset[, c(vars_5, "cluster")]
dataset_acp[, vars_5] <- scale(dataset_acp[, vars_5])
ACP <- PCA(dataset_acp, ncp = 5, quali.sup = 6, graph = FALSE)
round(ACP$eig, 2) # Inertie par axe : Dim 1 (41.6 %), Dim 2 (24.3 %), Dim 4 (12.0 %)

# Plan (1, 2)
plot.PCA(ACP, choix = "ind", axes = c(1, 2), habillage = 6, label = "quali", cex = 0.8,
         title = "Projection des 4 clusters sur l'ACP\n(Axes 1 et 2 : 66,0 %)")

# Plan (1, 4)
plot.PCA(ACP, choix = "ind", axes = c(1, 4), habillage = 6, label = "quali", cex = 0.8,
         title = "Projection des 4 clusters sur l'ACP\n(Axes 1 et 4 : 53,6 %)")


# 3. Analyse qualitative

# 3.1 Jour travaillé (workingday)
tab_work <- table(dataset$cluster, dataset$workingday)
tab_work
round(prop.table(tab_work, 1) * 100, 1)
round(prop.table(table(dataset$workingday)) * 100, 1)

barplot(t(prop.table(tab_work, 1)) * 100, col = c("orange", "steelblue"),
        ylim = c(0, 125), ylab = "Pourcentage (%)",
        main = "Jour travaillé selon le cluster",
        legend.text = TRUE, args.legend = list(x = "top", horiz = TRUE, bty = "n"))
chisq.test(tab_work)

# 3.2 Saison
tab_saison <- table(dataset$cluster, dataset$season)
tab_saison
round(prop.table(tab_saison, 1) * 100, 1)
round(prop.table(table(dataset$season)) * 100, 1)

barplot(t(prop.table(tab_saison, 1)) * 100,
        col = c("lightblue", "lightgreen", "salmon", "gold"),
        ylim = c(0, 140), ylab = "Pourcentage (%)",
        main = "Saison selon le cluster",
        legend.text = TRUE, args.legend = list(x = "top", horiz = TRUE, bty = "n",inset = c(0, -0.15), cex = 0.9,xpd = TRUE))
chisq.test(tab_saison)

# 3.3 Météo (weathersit)
# Note : "Pluie/Neige" n'a que 20 jours (effectif théorique < 5 dans le plus petit cluster),
# donc on interprète les pourcentages sans chisq.test
tab_meteo <- table(dataset$cluster, dataset$weathersit)
tab_meteo
round(prop.table(tab_meteo, 1) * 100, 1)
round(prop.table(table(dataset$weathersit)) * 100, 1)


barplot(t(prop.table(tab_meteo, 1)) * 100,
        col = c("khaki", "lightgray", "cornflowerblue"),
        ylim = c(0, 130), ylab = "Pourcentage (%)",
        main = "Météo selon le cluster",
        legend.text = TRUE, args.legend = list(x = "top", horiz = TRUE, bty = "n",inset = c(0, -0.15),xpd = TRUE))



# 4. Clustering recentré sur 3 variables (tmp,casual,registered)

vars_3 <- c("temp", "casual", "registered")
X3 <- scale(dataset[, vars_3])

set.seed(0)
km4_3var <- kmeans(X3, centers = 4, nstart = 20)
km4_3var$size
round(km4_3var$betweenss / km4_3var$totss * 100, 1)   # R² = 71.2 %

dataset$cluster3 <- factor(km4_3var$cluster, labels = c("Cluster 1", "Cluster 2", "Cluster 3", "Cluster 4"))

# validation par CAH
cah3 <- hclust(dist(X3, "euclidean"), "ward.D2")
cah4_3var <- cutree(cah3, k = 4)
tab_comp3 <- table(Kmeans = km4_3var$cluster, CAH = cah4_3var)
round(sum(apply(tab_comp3, 1, max)) / nrow(dataset) * 100, 1)   # 83.0 %

# Moyennes par cluster
m1 <- subset(dataset, cluster3 == "Cluster 1")[, vars_3]
m2 <- subset(dataset, cluster3 == "Cluster 2")[, vars_3]
m3 <- subset(dataset, cluster3 == "Cluster 3")[, vars_3]
m4 <- subset(dataset, cluster3 == "Cluster 4")[, vars_3]
round(rbind("Cluster 1" = apply(m1, 2, mean),
            "Cluster 2" = apply(m2, 2, mean),
            "Cluster 3" = apply(m3, 2, mean),
            "Cluster 4" = apply(m4, 2, mean)), 1)

# Nuage de points casual vs registered
plot(dataset$registered, dataset$casual, col = couleurs[km4_3var$cluster], pch = 19, cex = 0.75,
     xlab = "Abonnés (registered)", ylab = "Occasionnels (casual)",
     main = "Occasionnels vs Abonnés par cluster")
legend("topright", legend = levels(dataset$cluster3), col = couleurs, pch = 19, cex = 0.85)

# Croisements qualitatifs du modèle à 3 variables
tab_work3 <- table(dataset$cluster3, dataset$workingday)
round(prop.table(tab_work3, 1) * 100, 1)
chisq.test(tab_work3)

tab_saison3 <- table(dataset$cluster3, dataset$season)
round(prop.table(tab_saison3, 1) * 100, 1)
chisq.test(tab_saison3)
