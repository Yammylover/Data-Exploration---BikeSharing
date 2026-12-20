dataset<-read.table("day.csv",header=T,row.names=1,sep=',',dec='.')
library(FactoMineR)
#on utilisera 12 ou 14 limit, en fonction de la pertinence de comparaison avec les 2 dernieres colonnes
limit=13
pairs(dataset[,9:limit])

#Centrée et réduite
scaled=dataset
scaled[,9:limit]<-scale(scaled[,9:limit])
#Possibilité de comparer avec un central-réduit de hour.csv

#Création de l'acp, graphe
ACP<-PCA(scaled[,9:limit],ncp=3,graph=T,axes=c(1,2,3))
ACP$eig
barplot(ACP$eig[,2],main="Pourcentage de variance par axe (acp de base)",col=rainbow(100))

#Affichage des coordonnées et contribution en arrondi
round(ACP$var$cos,2)
round(ACP$var$contrib,2)
#coordonnées selon les dimensions de chaque observation
coord=ACP$ind$coord
b.round=round(coord,2)

#subset:
#d'abord on récupère un tableau contenant les indices/dates dont les variables valent la valeur voulue des weekday, ou workday, etc
#ensuite, on réapplique l'acp sur ce tableau

#Type de jour
#Pour les jours travaillés
WK.data=subset(dataset,dataset$workingday=="OUI")
pairs(WK.data[,9:limit])
WK.scaled=WK.data
WK.scaled[,9:limit]<-scale(WK.scaled[,9:limit])
WK.ACP<-PCA(WK.scaled[,9:limit],ncp=3,graph=T,axes=c(1,2,3))
WK.ACP$eig
barplot(WK.ACP$eig[,2],main="Pourcentage de variance par axe (ACP Jours travaillés)",col=rainbow(1))

#Pour les jours non-travaillés
NWK.data=subset(dataset,dataset$workingday=="NON")
pairs(NWK.data[,9:limit])
NWK.scaled=NWK.data
NWK.scaled[,9:limit]<-scale(NWK.scaled[,9:limit])
NWK.ACP<-PCA(NWK.scaled[,9:limit],ncp=3,graph=T,axes=c(1,2,3))
NWK.ACP$eig
barplot(NWK.ACP$eig[,2],main="Pourcentage de variance par axe (ACP Jours non travaillés",col=rainbow(1))

#Saisons
#Hiver
SH.data=subset(dataset,dataset$season=="Hiver")
pairs(SH.data[,9:limit])
SH.scaled=SH.data
SH.scaled[,9:limit]<-scale(SH.scaled[,9:limit])
SH.ACP<-PCA(SH.scaled[,9:limit],ncp=3,graph=T,axes=c(1,2,3))
SH.ACP$eig
barplot(SH.ACP$eig[,2],main="Pourcentage de variance par axe (ACP Hiver)",col=rainbow(1))

#Printemps
SP.data=subset(dataset,dataset$season=="Printemps")
pairs(SP.data[,9:limit])
SP.scaled=SP.data
SP.scaled[,9:limit]<-scale(SP.scaled[,9:limit])
SP.ACP<-PCA(SP.scaled[,9:limit],ncp=3,graph=T,axes=c(1,2,3))
SP.ACP$eig
barplot(SP.ACP$eig[,2],main="Pourcentage de variance par axe (ACP Printemps)",col=rainbow(1))

#Été
SE.data=subset(dataset,dataset$season=="Été")
pairs(SE.data[,9:limit])
SE.scaled=SE.data
SE.scaled[,9:limit]<-scale(SE.scaled[,9:limit])
SE.ACP<-PCA(SE.scaled[,9:limit],ncp=3,graph=T,axes=c(1,2,3))
SE.ACP$eig
barplot(SE.ACP$eig[,2],main="Pourcentage de variance par axe (ACP Été)",col=rainbow(1))

#Automne
SA.data=subset(dataset,dataset$season=="Automne")
pairs(SA.data[,9:limit])
SA.scaled=SA.data
SA.scaled[,9:limit]<-scale(SA.scaled[,9:limit])
SA.ACP<-PCA(SA.scaled[,9:limit],ncp=3,graph=T,axes=c(1,2,3))
SA.ACP$eig
barplot(SA.ACP$eig[,2],main="Pourcentage de variance par axe (ACP Automne)",col=rainbow(1))

#Météo
#Découvert
MD.data=subset(dataset,dataset$weathersit=="Découvert")
pairs(MD.data[,9:limit])
MD.scaled=MD.data
MD.scaled[,9:limit]<-scale(MD.scaled[,9:limit])
MD.ACP<-PCA(MD.scaled[,9:limit],ncp=3,graph=T,axes=c(1,2,3))
MD.ACP$eig
barplot(MD.ACP$eig[,2],main="Pourcentage de variance par axe (ACP Découvert)",col=rainbow(1))

#Nuageux
MN.data=subset(dataset,dataset$weathersit=="Nuageux")
pairs(MN.data[,9:limit])
MN.scaled=MN.data
MN.scaled[,9:limit]<-scale(MN.scaled[,9:limit])
MN.ACP<-PCA(MN.scaled[,9:limit],ncp=3,graph=T,axes=c(1,2,3))
MN.ACP$eig
barplot(MN.ACP$eig[,2],main="Pourcentage de variance par axe (ACP Nuageux)",col=rainbow(1))

#Précipitations légères
MLG.data=subset(dataset,dataset$weathersit=="Précipitations légères")
pairs(MLG.data[,9:limit])
MLG.scaled=MLG.data
MLG.scaled[,9:limit]<-scale(MLG.scaled[,9:limit])
MLG.ACP<-PCA(MLG.scaled[,9:limit],ncp=3,graph=T,axes=c(1,2,3))
MLG.ACP$eig
barplot(MLG.ACP$eig[,2],main="Pourcentage de variance par axe (ACP Précipitations légères)",col=rainbow(1))

#Précipitations lourdes
MLD.data=subset(dataset,dataset$weathersit=="Précipitations lourdes")
#L'ensemble est vide, on ne fera pas d'analyse

#Année
#2011
A11.data=subset(dataset,dataset$yr==2011)
pairs(A11.data[,9:limit])
A11.scaled=A11.data
A11.scaled[,9:limit]<-scale(A11.scaled[,9:limit])
A11.ACP<-PCA(A11.scaled[,9:limit],ncp=3,graph=T,axes=c(1,2,3))
A11.ACP$eig
barplot(A11.ACP$eig[,2],main="Pourcentage de variance par axe (ACP 2011)",col=rainbow(1))

#2012
A12.data=subset(dataset,dataset$yr==2012)
pairs(A12.data[,9:limit])
A12.scaled=A12.data
A12.scaled[,9:limit]<-scale(A12.scaled[,9:limit])
A12.ACP<-PCA(A12.scaled[,9:limit],ncp=3,graph=T,axes=c(1,2,3))
A12.ACP$eig
barplot(A12.ACP$eig[,2],main="Pourcentage de variance par axe (ACP 2012)",col=rainbow(1))

#ACP:
limit=12
pairs(dataset2[,9:limit])
#Centrée et réduite
scaled2=dataset2
scaled2[,9:limit]<-scale(scaled2[,9:limit])
#Création de l'acp, graphe
ACP2<-PCA(scaled2[,9:limit],ncp=3,graph=T,axes=c(1,2,3))
ACP2$eig
barplot(ACP2$eig[,2],main="Pourcentage de variance par axe (acp de base)",col=rainbow(100))

#Affichage des coordonnées et contribution en arrondi
round(ACP$var$cos,2)
round(ACP$var$contrib,2)

#Graphes supplémentaires
barplot(ACP$var$contrib[,1],main="Pourcentage de contribution à la composante 1",col=rainbow(1))
barplot(WK.ACP$var$contrib[,1],main="Pourcentage de contribution à la composante 1",col=rainbow(1))
barplot(NWK.ACP$var$contrib[,1],main="Pourcentage de contribution à la composante 1",col=rainbow(1))







########Nouveau graphe avec couleurs associées à la catégorie des individus

#Mois
#initialisation :
#la variable qui va servir pour la couleur est mise dans variable -> il suffit de lui donner comme valeur la colonne
variable=dataset$mnth

factors=as.factor(variable)
nbr.values=length(levels(factors))
my_colors <- rainbow(nbr.values)
plot(main="Coordonnées des individus selon les 2 premières composantes",ACP$ind$coord[,2],ACP$ind$coord[,3],col = my_colors[factors],pch = 19,xlab="Composante1",ylab="Composante2",axes=T)

#création du nuage de points utilisant les coordonnées selon les 2 premières composantes de l'acp
#les couleurs sont attribuées en fonction des valeurs du facteur décidé
plot(main="Coordonnées des individus selon les 2 premières composantes",ACP$ind$coord[,2],ACP$ind$coord[,3],col = my_colors[factors],pch = 19,xlab="Composante1",ylab="Composante2",axes=T)
#ajout des couleurs en fonctions 
legend("topleft", legend = levels(factors), col = my_colors, pch = 19)



#Saison
variable=dataset$season

factors=as.factor(variable)
nbr.values=length(levels(factors))
my_colors <- rainbow(nbr.values)

plot(main="Coordonnées des individus selon les 2 premières composantes",ACP$ind$coord[,2],ACP$ind$coord[,3],col = my_colors[factors],pch = 19,xlab="Composante1",ylab="Composante2")

legend("topleft", legend = levels(factors), col = my_colors, pch = 19)

#Année
variable=dataset$yr

factors=as.factor(variable)
nbr.values=length(levels(factors))
my_colors <- rainbow(nbr.values)

plot(main="Coordonnées des individus selon les 2 premières composantes",ACP$ind$coord[,2],ACP$ind$coord[,3],col = my_colors[factors],pch = 19,xlab="Composante1",ylab="Composante2")

legend("topleft", legend = levels(factors), col = my_colors, pch = 19)


#WorkingDay
variable=dataset$workingday

factors=as.factor(variable)
nbr.values=length(levels(factors))
my_colors <- rainbow(nbr.values)

plot(ACP$ind$coord[,2],ACP$ind$coord[,3],col = my_colors[factors],pch = 19,xlab="Composante1",ylab="Composante2")

legend("topleft", legend = levels(factors), col = my_colors, pch = 19)
