Dataset = read.table('day.csv', header=TRUE, sep=",", dec=".")

names(Dataset)
str(Dataset)  #nbre de var
summary(Dataset)

#---transformation des qualis--- (pas necessaire apres clean)

# Dataset$season=as.factor(Dataset$season)
# levels(Dataset$season)=c('HIVER','PRINTEMPS','ETE','AUTOMNE')
# 
# Dataset$yr=as.factor(Dataset$yr)
# levels(Dataset$yr)=c('2011','2012')
# 
# Dataset$holiday=as.factor(Dataset$holiday)
# levels(Dataset$holiday)=c('NON','OUI')
# 
# Dataset$workday=as.factor(Dataset$workday)
# levels(Dataset$workday)=c('NON','OUI')
# 
# Dataset$weathersit=as.factor(Dataset$weathersit)
# levels(Dataset$weathersit)=c('BEAU','BRUME','PLUIE')

#---Affichage---

par(mar=c(5,5,4,2))  # (aide ia) pour élargir les marges pour que les axes des légendes ne soient plus coupés

Effe=table(Dataset$holiday) # effectif de chaque modalité
Effe

pie(Effe,main='Jours fériés',col=c('grey75','steelblue'),labels=paste0(names(Effe),' (',round(100*prop.table(Effe),1),'%)'))
bp=barplot(Effe,main='Jours fériés',xlab='Jour férié',ylab='nombre de jours',col='steelblue',ylim=c(0,1.1*max(Effe)))
text(bp,Effe,labels=Effe,pos=3) # effectif au-dessus de chaque barre

Effe=table(Dataset$workingday) # effectif de chaque modalité
Effe

pie(Effe,main='Jours travaillés',col=c('grey75','steelblue'),labels=paste0(names(Effe),' (',round(100*prop.table(Effe),1),'%)'))
bp=barplot(Effe,main='Jours travaillés',xlab='Jour travaillé',ylab='nombre de jours',col='steelblue',ylim=c(0,1.1*max(Effe)))
text(bp,Effe,labels=Effe,pos=3) # effectif au-dessus de chaque barre

Effe=table(Dataset$weathersit) # effectif de chaque modalité
Effe

pie(Effe,main='Météo',col=c('steelblue4','steelblue','lightsteelblue'),labels=paste0(names(Effe),' (',round(100*prop.table(Effe),1),'%)'))
bp=barplot(Effe,main='Météo',xlab='Météo',ylab='nombre de jours',col='steelblue',ylim=c(0,1.1*max(Effe)))
text(bp,Effe,labels=Effe,pos=3) # effectif au-dessus de chaque barre

#---Variables quantis--------------

# #cnt (n'existe plus après clean)
# mean(Dataset$cnt)
# median(Dataset$cnt)
# quantile(Dataset$cnt)
# 
# Q1=quantile(Dataset$cnt)[2]
# Q3=quantile(Dataset$cnt)[4]
# m=Q1-1.5*(Q3-Q1)
# M=Q3+1.5*(Q3-Q1)
# subset(Dataset,cnt<m | cnt>M) # (aucun individu aberrant)
# 
# h=hist(Dataset$cnt,plot=FALSE) # calcule l'histogramme sans le tracer
# 
# couleurs=rgb(1,1-h$counts/max(h$counts),1-h$counts/max(h$counts)) # uon calcule les barres pour definir la couleur de chacune
# 
# hist(Dataset$cnt,main='histogramme de la variable cnt',xlab='cnt',ylab='fréquence (jours)',col=couleurs)
# boxplot(Dataset$cnt,main='Box Plot Total vélos loués',ylab='nombre de vélos',col='pink')
# points(mean(Dataset$cnt),col='blue',cex=0.5) # ajoute la moyenne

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

hist(Dataset$casual,main='histogramme de la variable casual',xlab='casual',ylab='fréquence (jours)',col=couleurs)
boxplot(Dataset$casual,main='Box Plot de casual',ylab='locations occasionnelles',col='pink')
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

hist(Dataset$registered,main='histogramme de la variable registered',xlab='registered',ylab='fréquence (jours)',col=couleurs)
boxplot(Dataset$registered,main='Box Plot de registered',ylab='locations abonnés',col='pink')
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

hist(Dataset$temp,main='histogramme de la variable temp',xlab='temp',ylab='fréquence (jours)',col=couleurs)
boxplot(Dataset$temp,main='Box Plot de temp',ylab='température normalisée',col='pink')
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


hist(Dataset$hum,main='histogramme de la variable hum',xlab='hum',ylab='fréquence (jours)',col=couleurs)
boxplot(Dataset$hum,main='Box Plot de hum',ylab='humidité normalisée',col='pink')
points(mean(Dataset$hum),col='blue',cex=0.5)

# ! On a une humidité à 0 donc on refait l'histo et box plot sans elle

Dataset_clean = subset(Dataset, hum > 0)

h = hist(Dataset_clean$hum, plot = FALSE)
couleurs = rgb(1, 1 - h$counts / max(h$counts), 1 - h$counts / max(h$counts))

hist(Dataset_clean$hum, main = "Histogramme de la variable hum (sans hum = 0)", xlab = "hum", ylab = "fréquence (jours)", col = couleurs)

boxplot(Dataset_clean$hum, main = "Box Plot de hum (sans hum = 0)", ylab = "humidité normalisée", col = "pink")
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

hist(Dataset$windspeed,main='histogramme de la variable windspeed',xlab='windspeed',ylab='fréquence (jours)',col=couleurs)
boxplot(Dataset$windspeed,main='Box Plot de windspeed',ylab='vent normalisé',col='pink')
points(mean(Dataset$windspeed),col='blue',cex=0.5)

