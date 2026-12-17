Dataset = read.table('day.csv', header=TRUE, sep=",", dec=".")

names(Dataset)
str(Dataset)  #nbre de var
summary(Dataset)

#---transformation des qualis---

Dataset$season=as.factor(Dataset$season)
levels(Dataset$season)=c('HIVER','PRINTEMPS','ETE','AUTOMNE')

Dataset$yr=as.factor(Dataset$yr)
levels(Dataset$yr)=c('2011','2012')

Dataset$holiday=as.factor(Dataset$holiday)
levels(Dataset$holiday)=c('NON','OUI')

Dataset$workingday=as.factor(Dataset$workingday)
levels(Dataset$workingday)=c('NON','OUI')

Dataset$weathersit=as.factor(Dataset$weathersit)
levels(Dataset$weathersit)=c('BEAU','BRUME','PLUIE')

#---Affichage---

Effe=table(Dataset$holiday) # effectif de chaque modalité
Effe

pie(Effe,main='Vacances',col=heat.colors(2))
barplot(Effe,legend=TRUE,col=heat.colors(2))

Effe=table(Dataset$workingday) # effectif de chaque modalité
Effe

pie(Effe,main='Jour travaillé',col=heat.colors(2))
barplot(Effe,legend=TRUE,col=heat.colors(2))

Effe=table(Dataset$weathersit) # effectif de chaque modalité
Effe

pie(Effe,main='Météo',col=heat.colors(3))
barplot(Effe,legend=TRUE,col=heat.colors(3))

#---Variables quantis--------------

#cnt
mean(Dataset$cnt)
median(Dataset$cnt)
quantile(Dataset$cnt)

Q1=quantile(Dataset$cnt)[2]
Q3=quantile(Dataset$cnt)[4]
m=Q1-1.5*(Q3-Q1)
M=Q3+1.5*(Q3-Q1)
subset(Dataset,cnt<m | cnt>M) # (aucun individu aberrant)

h=hist(Dataset$cnt,plot=FALSE) # calcule l'histogramme sans le tracer

couleurs=rgb(1,1-h$counts/max(h$counts),1-h$counts/max(h$counts)) # uon calcule les barres pour definir la couleur de chacune

hist(Dataset$cnt,main='histogramme de la variable cnt',xlab='cnt',ylab='freq',col=couleurs)
boxplot(Dataset$cnt,main='Box Plot Total vélos loués',ylab='nombre vélo',col='pink')
points(mean(Dataset$cnt),col='blue',cex=0.5) # ajoute la moyenne

#casual
mean(Dataset$casual)
median(Dataset$casual)
quantile(Dataset$casual)

Q1=quantile(Dataset$casual)[2]
Q3=quantile(Dataset$casual)[4]
m=Q1-1.5*(Q3-Q1)
M=Q3+1.5*(Q3-Q1)
subset(Dataset,casual<m | casual>M) #44 vals aberrantes

h=hist(Dataset$casual,plot=FALSE) # calcule l'histogramme sans le tracer

couleurs=rgb(1,1-h$counts/max(h$counts),1-h$counts/max(h$counts)) # on calcule les barres pour definir la couleur de chacune

hist(Dataset$casual,main='histogramme de la variable casual',xlab='casual',ylab='freq',col=couleurs)
boxplot(Dataset$casual,main='Box Plot',ylab='casual',col='pink')
points(mean(Dataset$casual),col='blue',cex=0.5)

#registered
mean(Dataset$registered)
median(Dataset$registered)
quantile(Dataset$registered)

Q1=quantile(Dataset$registered)[2]
Q3=quantile(Dataset$registered)[4]
m=Q1-1.5*(Q3-Q1)
M=Q3+1.5*(Q3-Q1)
subset(Dataset,registered<m | registered>M)#aucune valeur aberrante

h=hist(Dataset$registered,plot=FALSE) # calcule l'histogramme sans le tracer

couleurs=rgb(1,1-h$counts/max(h$counts),1-h$counts/max(h$counts)) # uon calcule les barres pour definir la couleur de chacune

hist(Dataset$registered,main='histogramme de la variable registered',xlab='registered',ylab='freq',col=couleurs)
boxplot(Dataset$registered,main='Box Plot',ylab='registered',col='pink')
points(mean(Dataset$registered),col='blue',cex=0.5)

#temp
mean(Dataset$temp)
median(Dataset$temp)
quantile(Dataset$temp)

Q1=quantile(Dataset$temp)[2]
Q3=quantile(Dataset$temp)[4]
m=Q1-1.5*(Q3-Q1)
M=Q3+1.5*(Q3-Q1)
subset(Dataset,temp<m | temp>M)#aucune valeur aberrante

h=hist(Dataset$temp,plot=FALSE) # calcule l'histogramme sans le tracer

couleurs=rgb(1,1-h$counts/max(h$counts),1-h$counts/max(h$counts)) # uon calcule les barres pour definir la couleur de chacune

hist(Dataset$temp,main='histogramme de la variable temp',xlab='temp',ylab='freq',col=couleurs)
boxplot(Dataset$temp,main='Box Plot',ylab='temp',col='pink')
points(mean(Dataset$temp),col='blue',cex=0.5)

#hum
mean(Dataset$hum)
median(Dataset$hum)
quantile(Dataset$hum)

Q1=quantile(Dataset$hum)[2]
Q3=quantile(Dataset$hum)[4]
m=Q1-1.5*(Q3-Q1)
M=Q3+1.5*(Q3-Q1)
subset(Dataset,hum<m | hum>M)#2 valeurs aberrantes

h=hist(Dataset$hum,plot=FALSE) # calcule l'histogramme sans le tracer

couleurs=rgb(1,1-h$counts/max(h$counts),1-h$counts/max(h$counts)) # uon calcule les barres pour definir la couleur de chacune


hist(Dataset$hum,main='histogramme de la variable hum',xlab='hum',ylab='freq',col=couleurs)
boxplot(Dataset$hum,main='Box Plot',ylab='hum',col='pink')
points(mean(Dataset$hum),col='blue',cex=0.5)

# ! On a une humidité à 0 donc on refait l'histo et box plot sans elle

Dataset_clean = subset(Dataset, hum > 0)

h = hist(Dataset_clean$hum, plot = FALSE)
couleurs = rgb(1, 1 - h$counts / max(h$counts), 1 - h$counts / max(h$counts))

hist(Dataset_clean$hum, main = "Histogramme de la variable hum (sans hum = 0)", xlab = "hum", ylab = "freq", col = couleurs)

boxplot(Dataset_clean$hum, main = "Box Plot (sans hum = 0)", ylab = "hum", col = "pink")
points(mean(Dataset_clean$hum), col = "blue", cex = 0.5)


#windspeed
mean(Dataset$windspeed)
median(Dataset$windspeed)
quantile(Dataset$windspeed)

Q1=quantile(Dataset$windspeed)[2]
Q3=quantile(Dataset$windspeed)[4]
m=Q1-1.5*(Q3-Q1)
M=Q3+1.5*(Q3-Q1)
subset(Dataset,windspeed<m | windspeed>M)#13 valeurs aberrantes

h=hist(Dataset$windspeed,plot=FALSE) # calcule l'histogramme sans le tracer

couleurs=rgb(1,1-h$counts/max(h$counts),1-h$counts/max(h$counts)) # uon calcule les barres pour definir la couleur de chacune

hist(Dataset$windspeed,main='histogramme de la variable windspeed',xlab='windspeed',ylab='freq',col=couleurs)
boxplot(Dataset$windspeed,main='Box Plot',ylab='windspeed',col='pink')
points(mean(Dataset$windspeed),col='blue',cex=0.5)
