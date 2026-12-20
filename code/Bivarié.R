#---Analyse bivariée quanti-quanti---

cor(dataset$atemp, dataset$registered)
plot(registered ~ atemp, data=dataset,
     main="Locations selon le ressenti par des abonnés",
     xlab="Température ressenti",
     ylab="Nombre de locations ",
     col="blue",
     pch=19)
reg=lm(registered ~ atemp, data=dataset)
abline(reg, col="red", lwd=2)
coef(reg)

cor(dataset$atemp, dataset$casual)
plot(casual ~ atemp, data=dataset,
     main="Locations occasionnellesl selon le ressenti ",
     xlab="Température ressenti",
     ylab="Nombre de locations occasionnelles",
     col="blue",
     pch=19)
reg=lm(casual ~ atemp, data=dataset)
abline(reg, col="red", lwd=2)
coef(reg)
#fin casual


boites <- boxplot(registered ~ workingday, data = dataset,
                  main = "Locations par des abonnés selon le jour 
                  ",
                  names = c("Jours non ouvrés", "Jours ouvrés"),
                  ylab = "Nombre de locations par jour",
                  col = c("blue", "orange"),
                  medcol = "red", medlwd =2 )

medianes <- boites$stats[3, ]

text(x = seq_along(medianes), y = medianes,
     labels = format(medianes, trim = TRUE, decimal.mark = ",", big.mark = " "),
     pos = 3, col = "red")


#fin abonnés
#debut casual


boites <- boxplot(casual ~ workingday, data = dataset,
                  main = "Locations occasionnelles par type de jour
                  ",
                  names = c("Jours non ouvrés", "Jours ouvrés"),
                  ylab = "Nombre de locations par jour",
                  col = c("blue", "orange"),
                  medcol = "red", medlwd =2 )

medianes <- boites$stats[3, ]

text(x = seq_along(medianes), y = medianes,
     labels = format(medianes, trim = TRUE, decimal.mark = ",", big.mark = " "),
     pos = 3, col = "red")

#fin casual
#debut saison

dataset$saison <- factor(
  dataset$season,
  levels = c("Hiver", "Printemps", "Été", "Automne")
)
boites <- boxplot(
  casual ~ saison,
  data = dataset,
  main = "Locations occasionnelles selon la saison",
  xlab = "Saison",
  ylab = "Nombre de locations par jour",
  col = c("lightblue", "lightgreen", "gold", "orange"),
  medcol = "red",
  medlwd = 2
)
medianes <- boites$stats[3, ]
text(
  x = seq_along(medianes),
  y = medianes,
  labels = format(medianes, trim = TRUE, decimal.mark = ",", big.mark = " "),
  pos = 3,
  col = "red"
)
#fin saison


#debut saison abonnés
dataset$saison <- factor(
  dataset$season,
  levels = c("Hiver", "Printemps", "Été", "Automne")
)
boites <- boxplot(
  registered ~ saison,
  data = dataset,
  main = "Locations selon la saison par des abonnés",
  xlab = "Saison",
  ylab = "Nombre de locations par jour",
  col = c("lightblue", "lightgreen", "gold", "orange"),
  medcol = "red",
  medlwd = 2
)
medianes <- boites$stats[3, ]
text(
  x = seq_along(medianes),
  y = medianes,
  labels = format(medianes, trim = TRUE, decimal.mark = ",", big.mark = " "),
  pos = 3,
  col = "red"
) 

#boxplot abonnés / conditions météo

velo <- dataset
velo$weathersit <- factor(
  velo$weathersit,
  levels = c("Découvert", "Nuageux", "Précipitations légères")
)
par(mfrow = c(1, 1))
boites <- boxplot(
  registered ~ weathersit, data = velo,
  main = "Locations des abonnés selon la météo",
  xlab = "Conditions météo",
  ylab = "Nombre de locations par jour",
  names = c("Découvert", "Nuageux", "Précipitations légères"),
  col = c("#F5BC7B", "#8EC5E8", "#A9A2D8"),
  medcol = "red", medlwd = 3
)

medianes <- boites$stats[3, ]

text(x = seq_along(medianes), y = medianes,
     labels = format(medianes, trim = TRUE, decimal.mark = ",", big.mark = " "),
     pos = 3, col = "red")

moyennes=vector(mode="numeric",length=4)
moyennes[1]=mean(subset(dataset,dataset$weathersit=="Découvert")$registered)
moyennes[2]=mean(subset(dataset,dataset$weathersit=="Nuageux")$registered)
moyennes[3]=mean(subset(dataset,dataset$weathersit=="Précipitations légères")$registered)
moyennes[4]=mean(subset(dataset,dataset$weathersit=="Précipitations lourdes")$registered)
moyennes



