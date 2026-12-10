library(FactoMineR)
#on utilisera 12 ou 14 limit, en fonction de la pertinence de comparaison avec les 2 dernieres colonnes
limit=14
pairs(dataset[,9:limit])

scaled=dataset
scaled[,9:limit]<-scale(scaled[,9:limit])
#Scaling: est-ce que j'exploite base, ou je rescale à partir de dataset
#le deuxième je pense. Mais je peux faire les deux et comparer

ACP<-PCA(scaled[,9:limit],ncp=3,graph=T,axes=c(1,2,3))
ACP$eig
barplot(ACP$eig[,2],main="Pourcentage de variance par axe",col=rainbow(100))
round(ACP$var$cos,2)
round(ACP$var$contrib,2)
#coordonnées selon les dimensions de chaque observation
coord=ACP$ind$coord
round(coord,2)

#subset:
#d'abord on récupère un tableau contenant les indices/dates dont les variables valent la valeur voulue des weekday, ou workday, etc
#ensuite, on réapplique l'acp sur ce tableau
subset(coord,coord())