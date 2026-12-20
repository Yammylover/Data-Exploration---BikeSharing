# 1. Chargement et nettoyage (aligné sur clean.r et clustering.R)
base <- read.table("day.csv", header = TRUE, row.names = 1, sep = ",", dec = ".")
dataset <- base[, -15] # retrait de cnt (redondant)

# Retrait de l'observation aberrante hum = 0 (cohérence avec univariée.R et clustering.R)
dataset <- subset(dataset, hum > 0)

# Recodage des variables qualitatives avec les labels du projet
dataset$season <- factor(dataset$season,
                         levels = 1:4,
                         labels = c("Hiver", "Printemps", "Été", "Automne"))

dataset$weathersit <- factor(dataset$weathersit,
                             levels = 1:3,
                             labels = c("Découvert", "Nuageux", "Pluie/Neige"))

# 2. Tableau de contingence (effectifs et fréquences)
cont <- table(dataset$weathersit, dataset$season)
cont.tot <- addmargins(cont)
print(cont.tot)

freq <- cont / sum(cont)
freq.tot <- addmargins(freq)
print(round(freq.tot, 3))

# 3. Profils lignes (répartition des saisons selon la météo)
prof.lignes <- prop.table(cont, 1)
print(round(addmargins(prof.lignes, 2), 3)) # vérification somme par ligne = 1

prof.moy.lignes <- freq.tot[nrow(freq.tot), 1:ncol(cont)]
new.prof.lignes <- as.table(rbind(prof.lignes, "Profil moyen" = prof.moy.lignes))
print(round(new.prof.lignes, 3))

plot(new.prof.lignes,
     main = "Profils lignes : Météo x Saison",
     col = c("lightblue", "lightgreen", "salmon", "gold"))

# 4. Profils colonnes (répartition de la météo selon la saison)
prof.col <- prop.table(cont, 2)
print(round(addmargins(prof.col, 1), 3)) # vérification somme par colonne = 1

prof.moy.col <- freq.tot[1:nrow(cont), ncol(freq.tot)]
new.prof.col <- as.table(cbind(prof.col, "Profil moyen" = prof.moy.col))
print(round(new.prof.col, 3))

plot(t(new.prof.col),
     main = "Profils colonnes : Saison x Météo",
     col = c("khaki", "lightgray", "cornflowerblue"))

# 5. Test d'indépendance du Chi-deux
resultat <- chisq.test(cont)
print(resultat)
print(round(resultat$expected, 2)) # Vérification effectifs théoriques >= 5
print(resultat$statistic)          # Distance du Chi-deux
print(resultat$parameter)          # Degrés de liberté = (3-1)*(4-1) = 6

