# Chargement des donnees d'electricite
elec<-read.csv('Electricity_WHE.csv', sep=',', header=TRUE)
head(elec)
# les variables et les types
str(elec)
# les dimension de la table
# Nombre de ligne
Nbre_ligne<-dim(elec)[1]
Nbre_ligne
nrow(elec)
row.names(elec)

# Nombre de colonne
Nbre_colonne<-dim(elec)[2]
Nbre_colonne
colnames(elec)

# Nom des Variables
colnames(elec)
Nbre_ligne
# valeurs nulles

# Chargement des donnees de gaz
gaz<-read.csv('NaturalGas_WHG.csv', sep=',', header=TRUE)
head(gaz)
names(gaz)
# les variables et les types
str(gaz)
# les dimension de la table
# Nombre de ligne
Nbre_ligne<-dim(gaz)[1]
Nbre_ligne
# Nombre de colonne
Nbre_colonne<-dim(gaz)[2]
Nbre_colonne
# Nom des Variables
colnames(gaz)


# Chargement des donnees d'eau
eau <-read.csv('Water_WHW.csv', sep=',', header=TRUE)
head(eau)
# les variables et les types
str(eau)
# les dimension de la table
# Nombre de ligne
Nbre_ligne<-dim(eau)[1]
Nbre_ligne
# Nombre de colonne
Nbre_colonne<-dim(eau)[2]
Nbre_colonne
# Nom des Variables
colnames(eau)

# Chargement des donnees des donnee meteo
meteo <-read.csv('Climate_HourlyWeather.csv', sep=',', header=TRUE)
head(meteo)
# les variables et les types
str(meteo)
# les dimension de la table
# Nombre de ligne
Nbre_ligne<-dim(meteo)[1]
Nbre_ligne
# Nombre de colonne
Nbre_colonne<-dim(meteo)[2]
Nbre_colonne
# Nom des Variables
colnames(meteo)

######

# fonction consommation 
# pour chaque table on determine la consomation a chaque minute
# difference entre l'index de consommation de rang i et de rang i+1
# la fonction prend en parametre la table et retourne une 
# nouvelle colonne qui est consommation/minute
consommation<-function(table){
  consommation=c()
  for( i in 1:length(table)){
    if(i==1){
      consommation[1]=0
    }
    else{
      consommation[i]=table[i]-table[i-1]
    }
  }
  return (consommation)
}

# Puissance active consommee/ minute
elec$Pt_cons<-consommation(elec$Pt)
head(elec[,c('unix_ts','Pt','Pt_cons')])
# taille
length(elec$Pt_cons)

# Puissance reactive consommee/ minute
elec$Qt_cons<-consommation(elec$Qt)
head(elec[,c('unix_ts','Qt','Qt_cons')])
# taille
length(elec$Qt_cons)

# Puissance apparente consommee/ minute
elec$St_cons<-consommation(elec$St)
head(elec[,c('unix_ts','St','St_cons')])
# taille
length(elec$St_cons)

# Consommation de gaz em litre/minute
gaz$cons<-consommation(gaz$counter)
head(gaz)
# valeur de consommation non nulle
gaz[gaz$cons !=0,]
nrow(gaz[gaz$cons !=0,])
# la taille
nrow(gaz)

# Consommation d'eau em litre/minute
eau$cons<-consommation(eau$counter)
head(eau)
# la taille
nrow(eau)

# Développement des données météo en minutes
minutes <- function(tableau) {
  # Chaque ligne de "tableau" est répétée 60 fois
  # pour correspondre aux 60 pulsations
  meteo_minute <- tableau[rep(1:nrow(tableau), each = 60), ]
  return(meteo_minute)
}


# Exemple d'utilisation
meteo_minute<- minutes(meteo)
head(meteo_minute)
nrow(meteo_minute)

### Statistique descriptive et exploration des donnees ###
### Analyse de donnees de consommation d'electricite
summary(elec$St_cons)
table(elec$St_cons)
boxplot(elec$St_cons, main="Diagrame des Quartiles d'electricite", 
        ylab="St : Energie totale consommee en kwh ", outline = FALSE )
#moyenne
mean(elec$St_cons)

# ecart type
sd(elec$St_cons)

####
# fonction de calcul histogragramme
histogramme=function(tableau, titre_x, titre_y, titre){
tab<-table(tableau) 

# Conversion en data.frame pour plus de flexibilité
freq <- data.frame(
  valeur = as.numeric(names(tab)),
  frequence = as.numeric(tab)
)

# Tracer un graphique 
plot(freq$valeur, freq$frequence,
     type = "h",                     # barres verticales
     ylim=c(1,max(tab)),
     main = titre,
     xlab = titre_x,
     ylab = titre_y ,
     log = "y",                     
     col = "blue",
     lwd = 2)

# Ajouter les points sur les sommets
points(freq$valeur, freq$frequence,
       pch = 19,           # type de point plein
       col = "red",
       cex = 0.5) 

}

# histogramme des consommation d'electricite
tableau<-elec$St_cons
titre="Diagramme des consommations d'electricite"
titre_x=" Valeur de Consommation (St)"
titre_y="Frequence"
# application 
histogramme(tableau,titre_x, titre_y, titre)

# fonction de tracer la courbe de consommation
# pour identifier les valeurs extreme 
max_index<-nrow(elec)-1 # index maximal
# elec$minute<-0:max_index # colonne des minutes
#Fonction pour le graphique
courbe_cons<-function(table_x,table_y, titre_x, titre_y, titre){
 plot(table_x, 
      table_y,
      type="l",
      main=titre,
      xlab=titre_x,
      ylab=titre_y,
      lwd=1,
      col="red") 
 
  
}

### application construction du diagramme de consommation 
### d'electricite dans le temps

table_x<-elec$unix_ts
table_y<-elec$St_cons
titre<-"Evolution de la consommation d'electricite dans le temps"
titre_x<-"instant en minutes"
titre_y<-"Consommation en kwh"
courbe_cons(table_x, table_y, titre_x, titre_y, titre) 

### Analyse de donnees de consommation d'eau
#statistique
summary(eau$cons)

#moyenne
mean(eau$cons)

#l'ecart type
sd(eau$cons)

#Diagramme des quartilles
boxplot(table(eau$cons), main="Diagramme des quartiles d'eau",
        ylab="Consommation d'eau", outline=FALSE )

# les consommations d'eau et leur frequences
table(eau$cons)

# Diagramme de la quantite d'eau consommee
# appel de la fonction hystogramme ci-haut
tableau<-eau$cons
titre<-"Diagramme des consommations d'eau"
titre_x<-"Consommation"
titre_y<-"Frequence"

#application construction du graphique
histogramme(tableau, titre_x, titre_y, titre)

### application construction du diagramme de consommation 
### d'eau dans le temps
table_x<-eau$unix_ts
table_y<-eau$cons
titre<-"Evolution de la consommation d'eau dans le temps"
titre_x<-"instant en minutes"
titre_y<-"Consommation en litre"
courbe_cons(table_x, table_y, titre_x, titre_y, titre)

### Analyse de donnees de consommation de gaz
#statistique
summary(gaz$cons)

#moyenne
mean(gaz$cons)

#l'ecart type
sd(gaz$cons)

#Diagramme des quartiles
boxplot(table(gaz$cons), main="Diagramme des quartiles de gaz",
        ylab="Consommation de gaz", outline = FALSE )

# les consommations de gaz et leur frequences
table(gaz$cons)

# Diagramme de la quantite de gz consommee
# appel de la fonction hystogramme ci-haut
tableau<-gaz$cons
titre<-"Diagramme des consommations de gaz"
titre_x<-"Consommation"
titre_y<-"Frequence"

#application construction du graphique
histogramme(tableau, titre_x, titre_y, titre)

### application construction du diagramme de consommation 
### de gaz dans le temps
table_x<-gaz$unix_ts
table_y<-gaz$cons
titre<-"Evolution de la consommation de gaz dans le temps"
titre_x<-"instant en minutes"
titre_y<-"Consommation en litre"
courbe_cons(table_x, table_y, titre_x, titre_y, titre)

### agregation des donnees meteo
# on conserve toutes les varibale numeriques
# liees au climat comme la temperature, l'humidite 
# et la vitesse du vent.
# les variables environnementales numeriques
str(meteo_minute)



#Fonction de recherche de valeurs non definies NA :

non.definies <- function(dataframe) {
  code=0
  
  for (i in seq_along(dataframe)) {
    
    if(any(is.na(dataframe[, i]))) {
      colonne <- colnames(dataframe)[i]
      nb_na <- sum(is.na(dataframe[, i]))
      
      cat(
        "La colonne", colonne,
        "possède des valeurs manquantes.\n",
        "le type est : ",typeof(dataframe[,i]),"\n",
        "Il y a :", nb_na, "valeur(s) manquante(s)\n\n"
      )
      code=code+1
    
    }
    
  }
  
  if(code==0){
    cat("Le dataframe ne possede aucune valeur manquante")
  }
  
}

non.definies(elec)
non.definies(gaz )
non.definies(eau )
non.definies(meteo)

# nouveau data frame qui contient
# les variables explicatives avec des donnees significatives
# de type integer ou numeric
meteo_var_environ<-meteo_minute[,c("Temp..C.",
                                   "Dew.Point.Temp..C.",
                                   "Rel.Hum....",
                                   "Wind.Dir..10s.deg.",
                                   "Wind.Spd..km.h.",
                                   "Visibility..km.",
                                  "Stn.Press..kPa.")]
# ou bien : meteo_var_environ<-meteo_minute)[,c(7,9, 11, 13,15, 19)] 

str(meteo_var_environ)

# transformation en donnee numeriques
 meteo_var_environ[,3]<-as.numeric(meteo_var_environ[,3])
 meteo_var_environ[,4]<-as.numeric(meteo_var_environ[,4])
 meteo_var_environ[,5]<-as.numeric(meteo_var_environ[,5])
 str(meteo_var_environ)
 
#combinaison des donnees meteo aux donnees electectrique
elec_comb<-cbind(elec, meteo_var_environ)
row.names(elec_comb)=1:nrow(elec)

#combinaisaon aux donnees d'eau
eau_comb<-cbind(eau, meteo_var_environ)
row.names(eau_comb)=1:nrow(eau)

#combinaisaon aux donnees de gaz
gaz_comb<-cbind(gaz, meteo_var_environ)
row.names(gaz_comb)=1:nrow(gaz)

#### suppression des variables avg_rate et inst_rate 
#gaz
colonne<-colnames(gaz_comb)
gaz_comb<-gaz_comb[,-c(3,4)]
colnames(gaz_comb)
#eau
colonne<-colnames(eau_comb)
eau_comb<-eau_comb[,-c(3,4)]
colnames(eau_comb)


#### traitement de valeurs aberantes: consommation negative et index de compteur null
# consommation negative
# ou index du compteur null 
# ou consommation superieur a 200 kwh selon la tendance generale
elec_valeurs_aberrantes<-elec_comb[(elec_comb$St_cons<0)|(elec_comb$St==0)|(elec_comb$St_cons >200),]

# verification 
unique(elec_valeurs_aberrantes$St_cons)

#index valeurs aberrantes
index_valeurs_aberrantes<- as.numeric(row.names(elec_valeurs_aberrantes))
str(index_valeurs_aberrantes)
index_valeurs_aberrantes
### tableau nettoye
elec_epure<-elec_comb[-index_valeurs_aberrantes,]

# verification
unique(elec_epure$St_cons)

#suppression des valeurs aberrantes dans les donnees d'eau
eau_epure<-eau_comb[-index_valeurs_aberrantes,]
unique(eau_epure$cons)

#suppression des valeurs aberrantes dans les donnees de gaz
gaz_epure<-gaz_comb[-index_valeurs_aberrantes,]
unique(gaz_epure$cons)


# analyse apres suppression des valeurs aberrantes
# electricite
# diagramme des quartiles
boxplot(elec_epure$St_cons, main="Diagramme des quartiles donnees d'electricite",
        ylab="Consommations (kwh)", outline = FALSE )
# diagramme de la consommation d'electricite dans le temps 
# sans valeurs aberarantes
table_x<-elec_epure$unix_ts
table_y<-elec_epure$St_cons
titre<-"Evolution de la consommation d'electricite dans le temps"
titre_x<-"instant en minutes"
titre_y<-"Consommation en kwh"
courbe_cons(table_x, table_y, titre_x, titre_y, titre)

#### Variable reponse et Variables explicatives
#### Electricite

str(elec_epure)
colnames(elec_epure)
# on va enlever les variables index de mesure
# unix_ts, Qt, Pt et St
# on trouve les indices des variables
ind<-colnames(elec_epure) %in% c("unix_ts","Qt","Pt","St")
colnames(elec_epure)[ind]
# on supprimme les colonnes
electricite <- elec_epure[,!ind]
str(electricite)
colnames(electricite)
# la variable reponse : la consommation "St_cons"
# les variables explicatives : toutes les autres
# les parametre electriques: 
# V, DPF, Q, Qt_cons, I, f, APF, P, S, 
# les parametres environnementalles
# le reste des parametres a savoir les parametres :
# "Temp..C.", Dew.Point.Temp..C.", "Rel.Hum...." , "Wind.Dir..10s.deg."
# "Wind.Spd..km.h.", "Visibility..km.", "Stn.Press..kPa." 

### eau
str(eau_epure)
# variables
colnames(eau_epure)
# on supprimme les variables index de mesure "unix_ts" et "counter"
# indice des variables non desirables
ind<- colnames(eau_epure) %in% c("unix_ts","counter")
ind
# suppression de variables
eau_consommee <- eau_epure[,!ind]
colnames(eau_consommee)

# varaible reponse "cons" qui donne la consommation

### gaz
str(gaz_epure)

# variables
colnames(gaz_epure)
# on supprimme les variables index de mesure "unix_ts" et "counter"
# indice des variables non desirables
ind<- colnames(gaz_epure) %in% c("unix_ts","counter")
ind
# suppression de variables
gaz_consommee <- gaz_epure[,!ind]
colnames(gaz_consommee)
# varaible reponse "cons" qui donne la consommation


# Fonction de pour supprimer les entrees avec
# des non definies NA :
remove.na <- function(dataframe) {
  dataframe[complete.cases(dataframe), , drop = FALSE]
}


# application
elec2<-remove.na(electricite)

#### Les Modeles D'apprentissages Machines
#*************************************************#
#### Repartisiotn des donnees d'apprentissage et donnee test
# Validation croissee 75% pour l'apprentissage et 25% pour le test

# index des donnees d'entrainement
index_train<-sample(1:dim(electricite)[1],dim(electricite)[1]*0.75)

# ensmeble d'entrainement 
electricite_train<-electricite[index_train,] # electricite
eau_consommee_train<-eau_consommee[index_train,] # eau
gaz_consommee_train<-gaz_consommee[index_train,] # gaz

# ensemble de test
electricite_test<-electricite[-index_train,] #electricite
eau_consommee_test<-eau_consommee[-index_train,] #eau
gaz_consommee_test<-gaz_consommee[-index_train,] #gaz

#### Modele de Regression
#### electricite
model_reg_elec<-lm(St_cons~., data=electricite_train, na.action = na.omit)
summary(model_reg_elec)

# eau
model_reg_eau<-lm(cons~., data=eau_consommee_train)
summary(model_reg_eau)

# gaz 
model_reg_gaz<-lm(cons~., data=gaz_consommee_train)
summary(model_reg_gaz)

#### les tests

#electricite
predict_reg_elec<-predict(model_reg_elec, electricite_test) # electricite

#eau
predict_reg_eau<-predict(model_reg_eau, eau_consommee_test) # eau

#gaz
predict_reg_gaz<-predict(model_reg_gaz, gaz_consommee_test) # gaz

### les residus

#electricite 
#valeur manquantes 
table(is.na(predict_reg_elec))
#dataframe RMSE_elec
RMSE_elect.df<-data.frame(predict=predict_reg_elec, test=electricite_test$St_cons)
# enlever les valeurs manquantes
RMSE_elect.df<- na.omit(RMSE_elect.df)
# verification
table(is.na(RMSE_elect.df$test))
table(is.na(RMSE_elect.df$predict))
res_elec<-abs(RMSE_elect.df$predict-RMSE_elect.df$test ) # electricite

#eau
#dataframe RMSE_eau
RMSE_eau.df<-data.frame(predict=predict_reg_eau, test=eau_consommee_test$cons )
# enlever les valeurs manquantes
RMSE_eau.df<- na.omit(RMSE_eau.df)
res_eau<-abs(RMSE_eau.df$predict - RMSE_eau.df$test ) # eau

#gaz
# dataframe RMSE_gaz
RMSE_gaz.df<-data.frame(predict=predict_reg_gaz, test=gaz_consommee_test$cons )
# enlever les valeurs manquantes
RMSE_gaz.df<- na.omit(RMSE_gaz.df)
res_gaz<-abs(RMSE_gaz.df$predict - RMSE_gaz.df$test ) # eau


# statique des residus 
summary(res_elec) #electricite
summary(res_eau) #eau
summary(res_gaz) #gaz

# RMSE de regression electicite
RMSE_reg_elect<-sqrt(sum(res_elec^2)/length(res_elec))
RMSE_reg_elect

# RMSE de regression eau
RMSE_reg_eau<-sqrt(sum(res_eau^2)/length(res_eau))
RMSE_reg_eau

# RMSE de regression eau
RMSE_reg_gaz<-sqrt(sum(res_gaz^2)/length(res_gaz))
RMSE_reg_gaz

######### model de foret aleatoire avec la fonction ranger()
# ranger() est plus leger en memoire que randonForest()
# compte tenu de la taille de l'echantillon
#### electricite
install.packages("ranger")
library(ranger)
set.seed(123)
model_rf_elec<-ranger(St_cons~., data=electricite_train)
model_rf_elec
model_rf_elec$r.squared
str(model_rf_elec)

# eau
model_rf_eau<-ranger(cons~., data=eau_consommee_train)
model_rf_eau
# gaz 
model_rf_gaz<-ranger(cons~., data=gaz_consommee_train)
model_rf_gaz

#### les tests

#electricite
predict_rf_elec<-predict(model_rf_elec, electricite_test) # electricite
#exploration
str(predict_rf_elec)

#eau
predict_rf_eau<-predict(model_rf_eau, eau_consommee_test) # eau
#exploration
str(predict_rf_eau)

#gaz
predict_rf_gaz<-predict(model_rf_gaz, gaz_consommee_test) # gaz
#exploration
str(predict_rf_gaz)
### les residus

#electricite 
#valeur manquantes 
table(is.na(predict_rf_elec$predictions))

#dataframe RMSE_elec
RMSE_elect_rf.df<-data.frame(predict=predict_rf_elec$predictions, test=electricite_test$St_cons)
# enlever les valeurs manquantes
RMSE_elect_rf.df <- na.omit(RMSE_elect_rf.df)
# verification
table(is.na(RMSE_elect_rf.df$test))
table(is.na(RMSE_elect_rf.df$predict))
res_elec_rf<-abs(RMSE_elect_rf.df$predict-RMSE_elect_rf.df$test ) # electricite

#eau
#dataframe RMSE_eau
RMSE_eau_rf.df<-data.frame(predict=predict_rf_eau$predictions, test=eau_consommee_test$cons )
# enlever les valeurs manquantes
RMSE_eau_rf.df<- na.omit(RMSE_eau_rf.df)
res_eau_rf<-abs(RMSE_eau_rf.df$predict - RMSE_eau_rf.df$test ) # eau

#gaz
# dataframe RMSE_gaz
RMSE_gaz_rf.df<-data.frame(predict=predict_rf_gaz$predictions, test=gaz_consommee_test$cons )
# enlever les valeurs manquantes
RMSE_gaz_rf.df<- na.omit(RMSE_gaz.df)
res_gaz_rf<-abs(RMSE_gaz.df$predict - RMSE_gaz.df$test ) # eau


# statique des residus 
summary(res_elec_rf) #electricite
summary(res_eau_rf) #eau
summary(res_gaz_rf) #gaz

# RMSE de regression electicite
RMSE_rf_elect<-sqrt(sum(res_elec_rf^2)/length(res_elec_rf))
RMSE_rf_elect

# RMSE de regression eau
RMSE_rf_eau<-sqrt(sum(res_eau_rf^2)/length(res_eau_rf))
RMSE_rf_eau

# RMSE de regression gaz
RMSE_rf_gaz<-sqrt(sum(res_gaz_rf^2)/length(res_gaz_rf))
RMSE_rf_gaz

### Recherche des periodes consommation maximales
###***********************************************

# construstion du dataframe pour l'analyse des peridoes de consommation maximales
consommations<-data.frame(time_unix=elec$unix_ts, electricite=elec$St_cons, 
                          eau=eau$cons, gaz=gaz$cons )
# supprimer les valeur aberrante du dataframe
consommations<-consommations[-index_valeurs_aberrantes,]
# resumer du dataframe
str(consommations)
colnames(consommations)

# conversions de temps unix en date comprehensible
install.packages("data.table")
library(data.table)

# creation de la variable date
# as.POSIXct convertir time_unix en date POSIXct
consommations$date <- as.POSIXct(consommations$time_unix,
                                     origin = "1970-01-01", 
                                     tz = "UTC")
#observation
head(consommations$date)

# creation de la variable heure et mois.
# grace a la bibliotheque data.table
# nous pouvons facillement manipuler les colonnes 
# des tables (creation, aggregation)

setDT(consommations) # le dataframe est transformer en data.table
# variable Heure
#la fonction format() sert a extraire une caracteristique
# de la donnees colonne: %H% pour l'heure et %m% pour le mois
consommations[, heure:= as.integer(format(date, "%H"))]
# variable mois
consommations[, mois:= as.integer(format(date, "%m"))]
colnames(consommations)
# Verfications
# heure
head(consommations$heure)
table(consommations$heure)
# mois
head(consommations$mois)
table(consommations$mois)

# Nous allons commencer par ecrire deux fonctions 
# essentielles.

# Fonction pour tracer un graphique de consommation
# admettons un dataframe avec deux variables
# le temps et la consommation agregee sur le temps
tracer_consommation <- function(tableau, titre) {
  x<-as.numeric(tableau[[1]]) # recuperer la premiere colonne en vecteur
  y<-as.numeric(tableau[[2]]) # recuperer la deuxieme colonne en vecteur
  
  plot(0, 0, type = "n",
       main = titre,
       xlab = colnames(tableau)[1],
       ylab = colnames(tableau)[2],
       xaxt = "n",
       xlim = c(min(tableau[, 1]),max(tableau[, 1])),
       ylim = c(min(tableau[, 2]),max(tableau[, 2]))
  )
  
  # Définir l'axe X correctement
  axis(side = 1,
       at =0:length(x) ,
       labels =0:length(x))
  
  # Tracer les points (cercles pleins)
  points(x, y,
         col = "red",
         pch = 16,
         cex = 1)
}

# fonction de detection de pics a 75%
pic_75<-function(tableau){
  x<-as.numeric(tableau[[2]])# recuperer la colonne de consommation en vecteur
  # et non en liste
  seuil<-quantile(x,0.75)
  return(tableau[x>=seuil,])
  
}

### consommation moyenne par plage d'heure 
# on fait l'agregation des donnees de consommation 
# par heure
#electricite
conso_heure_elec <- consommations[, .(
  moy_elec_heure = mean(electricite)
), by = heure][order(-moy_elec_heure)]
# Verification
conso_heure_elec
# Tracer des consommations Electrique par heure
titre="Plages de consommations moyennes electrque horaire"
tracer_consommation(conso_heure_elec, titre)
# pic pour electricite par heure
pic_75(conso_heure_elec)

#eau
conso_heure_eau <- consommations[, .(
  moy_eau_heure = mean(eau)
), by = heure][order(-moy_eau_heure)]
# verification
conso_heure_eau
# Tracer eau par heure
titre="Plages de consommations moyennes eau horaire"
tracer_consommation(conso_heure_eau, titre)
# pic pour eau par heure
pic_75(conso_heure_eau)

#gaz
conso_heure_gaz <- consommations[, .(
  moy_gaz_heure = mean(gaz)
), by = heure][order(-moy_gaz_heure)]
# verification
conso_heure_gaz
# Tracer gaz par heure
titre="Plages de consommations moyennes gaz horaire"
tracer_consommation(conso_heure_gaz, titre)
# pic pour gaz par heure
pic_75(conso_heure_gaz)

# consommation moyenne par mois
# on fait l'aggregation des donnees de consommation
# par mois 

#electricite
conso_mois_elec<- consommations[, .(
  moy_elec_mois = mean(electricite)
), by = mois][order(-moy_elec_mois)]
#verification
conso_mois_elec
# Tracer Electrique par mois
titre="Plages de consommations moyennes electrque mensuelle"
tracer_consommation(conso_mois_elec, titre)
# pic pour electricite par mois
pic_75(conso_mois_elec)

#eau
conso_mois_eau<- consommations[, .(
  moy_eau_mois = mean(eau)
), by = mois][order(-moy_eau_mois)]
# Verification
conso_mois_eau
# Tracer eau par mois 
titre="Plages de consommations moyennes eau mensuelle"
tracer_consommation(conso_mois_elec, titre)
# pic pour eau par mois
pic_75(conso_mois_eau)

#gaz
conso_mois_gaz<- consommations[, .(
  moy_gaz_mois = mean(gaz)
), by = mois][order(-moy_gaz_mois)]
# Verification
conso_mois_gaz
#Tracer gaz par mois
titre="Plages de consommations moyennes gaz mensuelle"
tracer_consommation(conso_mois_gaz, titre)
# pic pour gaz par mois
pic_75(conso_mois_gaz)

### Determination des correlations
###********************************
# electricite et eau
cor.test(consommations$electricite, consommations$eau)

# electricite et gaz
cor.test(consommations$electricite, consommations$gaz)

# gaz et eau
cor.test(consommations$gaz, consommations$eau)

