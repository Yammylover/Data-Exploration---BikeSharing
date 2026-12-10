base<-read.table("day.csv",header=T,row.names=1,sep=',',dec='.')
str(base)
#on enlève la colonne cnt
#dataset=base[-c(501:731),-15]
dataset=base[,-15]
#Quantitative
#atemp / température ressentie, ramenée à son ordre de grandeur originel
dataset$atemp=dataset$atemp*50
#temp / température effective, idem
dataset$temp=dataset$atemp*41
#hum / humidité, idem
dataset$hum=dataset$hum*100
#windspeed / vitesse du vent, idem
dataset$windspeed=dataset$windspeed*67

#Qualitative
#weathersit / Tendance météo
levels(dataset$weathersit)=c(1:4)#1:Découvert,2:Nuageux,3:Précipitations légères,4:Précipitations lourdes
dataset$weathersit=as.factor(dataset$weather)
levels(dataset$weathersit)=c("Découvert","Nuageux","Précipitations légères","Précipitations lourdes")
#workingday / jour travaillé
levels(dataset$workingday)=c(0,1)#binaire working day
dataset$workingday=as.factor(dataset$workingday)
levels(dataset$workingday)=c("NON",'OUI')
#holiday / jour de vacance
levels(dataset$holiday)=c(0,1)#binaire vacance
dataset$holiday=as.factor(dataset$holiday)
levels(dataset$holiday)=c("NON",'OUI')
#weekday / Jours de la semaine
levels(dataset$weekday)=c(0:6)#(Dimanche à samedi)
dataset$weekday=as.factor(dataset$weekday)
levels(dataset$weekday)=c("Dimanche","Lundi","Mardi","Mercredi","Jeudi","Vendredi","Samedi")
#mnth / Mois de l'année
levels(dataset$mnth)=c(1:12)#(Janvier à Décembre)
dataset$mnth=as.factor(dataset$mnth)
levels(dataset$mnth)=c("Janvier","Février","Mars","Avril","Mai","Juin","Juillet","Août","Septembre","Octobre","Novembre","Decembre")
#yr / Année
levels(dataset$yr)=c(0,1) #0:2011,1:2012
dataset$yr=as.factor(dataset$yr)
levels(dataset$yr)=c("2011","2012")
#season / Saison
levels(dataset$season)=c(1,2,3,4)#1:Hiver,2:Printemps,3:Été,4:Automne
dataset$season=as.factor(dataset$season)
levels(dataset$season)=c("Hiver","Printemps","Été","Automne")

#A faire:
#Définir les niveaux des var qualitatives///
#Renommer les niveaux des var qualitatives///
#Recalculer les var quantitaives///

