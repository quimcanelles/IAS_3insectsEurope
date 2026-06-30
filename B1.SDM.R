############################-
### B1. SDM ###

#Library
library(dplyr); library(ggplot2); library(corrplot);library(HH); #library(caret);
library(raster); library(sf); library(sp); library(rnaturalearth); 
library(dismo); library(ecospat); library(rJava)

#Sp
isp = "Vespa velutina"; isp.v2 = "VesVel"
isp = "Cydalima perspectalis"; isp.v2 = "CydPer"
isp = "Halyomorpha halys"; isp.v2 = "HalyoHaly"
# isp = "Dreissena polymorpha"; isp.v2 = "DreiPoly"
# isp = "Ambrosia artemisiifolia"; isp.v2 = "Ambrosia"
# isp = "Procyon lotor"; isp.v2 = "Racoon"
# isp = "Agave americana"; isp.v2 = "Agave"
# isp = "Fallopia baldschuanica"; isp.v2 = "Fallopia"

source("scripts/funcs.R")

##########################################-
#### 1. Presence/absence observations ####

#Load gbif_clean
gbif_clean <- readRDS(paste0("dades/GBIF/gbifclean_",isp.v2,".rds"))

##### 1.1. Cleaning data ####
## Cleaning data according to precision and resolution
##!!!*** Selecting Resolution data and distances would depend on climatic variable resolution
#Load climaic variable
var1 = raster("C:/Users/Quim/OneDrive - Universitat de Girona/Dades/Climate/worldclim/Historic/wc2.1_2.5m_bio/wc2.1_2.5m_bio_1.tif")
var1
#resolution ~ 4.63km

#Points in var1
gbif_clean$var1 = extract(var1, gbif_clean[,c(3,2)])
gbif_clean <- filter(gbif_clean, !is.na(var1))

##Filter according precision
gbif_clean$coordinatePrecision<-as.numeric(gbif_clean$coordinatePrecision)
gbif_clean$coordinateUncertaintyInMeters<-as.numeric(gbif_clean$coordinateUncertaintyInMeters)
#1km
length(gbif_clean$coordinatePrecision[gbif_clean$coordinatePrecision<=707])
length(gbif_clean$coordinateUncertaintyInMeters[gbif_clean$coordinateUncertaintyInMeters<=1000])
#10km 
length(gbif_clean$coordinatePrecision[gbif_clean$coordinatePrecision<=7071])
length(gbif_clean$coordinateUncertaintyInMeters[gbif_clean$coordinateUncertaintyInMeters<=10000])
#4km 
length(gbif_clean$coordinateUncertaintyInMeters[gbif_clean$coordinateUncertaintyInMeters<=4000])


# plot
# Europe
eu_gbif <- gbif_clean[gbif_clean$lat >= 35 & gbif_clean$lat <= 70 & gbif_clean$lon >= -10 & gbif_clean$lon <= 40, ]
europa <- ne_countries(scale = "medium", continent = "Europe", returnclass = "sf")

ggplot() + geom_sf(data = europa, fill = "lightblue")+
  scale_x_continuous(limits = c(-10, 40)) +
  scale_y_continuous(limits = c(35, 70))+
  geom_point(data = eu_gbif[eu_gbif$coordinateUncertaintyInMeters > 4000, ], aes(x = lon, y = lat), color = "red")+
  geom_point(data = eu_gbif[eu_gbif$coordinateUncertaintyInMeters <= 4000, ], aes(x = lon, y = lat), color = "forestgreen")

#Global  
ggplot() +
  geom_point(data = gbif_clean[gbif_clean$coordinateUncertaintyInMeters > 4000, ], aes(x = lon, y = lat), color = "red")+
  geom_point(data = gbif_clean[gbif_clean$coordinateUncertaintyInMeters <= 4000, ], aes(x = lon, y = lat), color = "forestgreen")

#Filter
gbif_sdm = filter(gbif_clean, coordinateUncertaintyInMeters<=10000) #10000 vespa velutina
gbif_sdm = filter(gbif_clean, coordinateUncertaintyInMeters<=10000) #10000 Raccoon
gbif_sdm = filter(gbif_clean, coordinateUncertaintyInMeters<=4000) #4000 Cydalima
gbif_sdm = filter(gbif_clean, coordinateUncertaintyInMeters<=4000) #10000 Halyomorpha

## Cleaning duplicated points
gbif_sdm$dupl<-duplicated(gbif_sdm[ , c("lat", "lon")])
gbif_sdm2<-subset(gbif_sdm, gbif_sdm$dupl=="FALSE")


## Cleaning data by points to close
#min.dist = resoltuion(raster)*nº empty cells we want
dist.min<-xres(var1)*1
#Function ReduceSpatialClustering
gbif_sdm3 <- ReduceSpatialClustering(data=gbif_sdm2, minimum.distance=dist.min)

##Cleaning plots out of the territory
# var1 = raster("C:/Users/Quim/OneDrive - Universitat de Girona/Dades/Climate/worldclim/Historic/wc2.1_2.5m_bio/wc2.1_2.5m_bio_1.tif")
# gbif_sdm3$kk = extract(var1, gbif_sdm3[,c(2,3)])
# gbif_sdm3 = gbif_sdm3[!is.na(gbif_sdm3$kk), ]
# gbif_sdm3 <- gbif_sdm3[, !names(gbif_sdm3) %in% "kk"]


# Europe
europa <- ne_countries(scale = "medium", continent = "Europe", returnclass = "sf")
ggplot() + 
  geom_sf(data = europa, fill = "lightblue") +
  scale_x_continuous(limits = c(-10, 40)) +
  scale_y_continuous(limits = c(35, 70)) +
  geom_point(data = gbif_sdm3[gbif_sdm3$lat >= 35 & gbif_sdm3$lat <= 70 & gbif_sdm3$lon >= -10 & gbif_sdm3$lon <= 40, ], aes(x = lon, y = lat), color = "forestgreen")


## Split and save
gbif_sdm3$presence<-1
gbif_sdm3<-data.frame(gbif_sdm3$scientificName, gbif_sdm3$lon, gbif_sdm3$lat, gbif_sdm3$year,gbif_sdm3$month,gbif_sdm3$country,gbif_sdm3$presence)
names(gbif_sdm3)<-c("specie","x","y", "year","month","country","presence")

ggplot() +  geom_point(data = gbif_sdm3, aes(x = x, y = y), color = "forestgreen")
gbif_sdm3$area = ifelse(gbif_sdm3$x>-10 & gbif_sdm3$x<40 & gbif_sdm3$y>35 & gbif_sdm3$y<70, "inv", "nat")

write.csv(gbif_sdm3, file = paste0("sdm/sdm_data/presences_",isp.v2,".csv"), row.names = FALSE)




##### 1.2. Background ####
#load
gbif <- read.csv(paste0("sdm/sdm_data/presences_",isp.v2,".csv"))
var1 = raster("C:/Users/Quim/OneDrive - Universitat de Girona/Dades/Climate/worldclim/Historic/wc2.1_2.5m_bio/wc2.1_2.5m_bio_1.tif")

## Generate background points (10000 points)
var1_inv<-crop(var1,y=c(-15, 50, 35, 70))
var1_nat<-crop(var1,y=c(90, 150, 10, 45)) #adapt to each native area

bg_inv <- as.data.frame(randomPoints(mask=var1_inv, n=5000),xy=T) 
bg_nat <- as.data.frame(randomPoints(mask=var1_nat, n=5000),xy=T)

bg_inv$area = "inv";  bg_nat$area = "nat"
bg = rbind(bg_inv, bg_nat)

#Complete de bg dataframe
bg$presence<-0
bg$specie<- isp
bg$V6<-0
bg<-data.frame(bg$specie,bg$x,bg$y,bg$V6,bg$V6,bg$V6,bg$presence, bg$area)
colnames(bg)<-c("specie","x","y","year","month","country","presence","area" )

#rbind presences and bg
presences_bg<-rbind(gbif, bg)

#Plot
plot(var1, ext=c(-15,150,20,70)) #according each sp
points(presences_bg$x[presences_bg$presence == 0], presences_bg$y[presences_bg$presence == 0], col = "grey20", pch = 19, cex = 0.5)
points(presences_bg$x[presences_bg$presence == 1], presences_bg$y[presences_bg$presence == 1], col = "darkred", pch = 19)


#save
write.csv(presences_bg, file = paste0("sdm/sdm_data/presences_bg_",isp.v2,".csv"), row.names = FALSE)


###split training data???





##########################################-
#### 2. Variables ####
#load

gbif <- read.csv(paste0("sdm/sdm_data/presences_",isp.v2,".csv"))

list.vars <- list.files(path="C:/Users/Quim/OneDrive - Universitat de Girona/Dades/Climate/worldclim/Historic/wc2.1_2.5m_bio",pattern='*.tif', full.names=TRUE)
variables <- stack(list.vars)
names(variables)
names(variables) = c("bio_1","bio_10","bio_11","bio_12","bio_13","bio_14","bio_15","bio_16","bio_17","bio_18","bio_19","bio_2","bio_3","bio_4","bio_5","bio_6","bio_7","bio_8","bio_9")

variables$bio_1
plot(variables[["bio_1"]])

## Select variables according correlation and cluster
vars.df<-as.data.frame(extract(variables,gbif[,c(2,3)]))
vars.df<-na.omit(vars.df)

#Correlation
M <-cor(vars.df)
corrplot(M, method = "circle", type = "upper", order = "hclust")

#Cluster
vars.dist<-as.dist(abs(M))
vars.cluster<-hclust(1-vars.dist)
par(mfrow=c(1,1))
plot(vars.cluster)
abline(h=0.25, col="red")

vars.df2 <- vars.df[, c("bio_3", "bio_9", "bio_1", "bio_19", "bio_4", "bio_15","bio_17", "bio_8", "bio_10", "bio_2", "bio_12")] #VespVel; according to each sp
vars.df2 <- vars.df[, c("bio_18", "bio_8", "bio_5", "bio_7", "bio_9", "bio_3","bio_6", "bio_19", "bio_12", "bio_2", "bio_15")] #Raccoon; according to each sp
vars.df2 <- vars.df[, c("bio_18", "bio_12", "bio_19", "bio_14", "bio_9", "bio_1","bio_3", "bio_8", "bio_4", "bio_15", "bio_2", "bio_5")] #Cydalima; according to each sp
vars.df2 <- vars.df[, c("bio_12", "bio_15", "bio_1", "bio_5", "bio_3", "bio_9", "bio_19", "bio_8")] #HalyoHaly; according to each sp


## VIF
HH::vif(vars.df2)
vars.df2$bio_3 = NULL  #according each sp; VesVel
vars.df2$bio_7 = NULL  #according each sp; Raccoon
vars.df2$bio_5 = NULL;vars.df2$bio_3 = NULL;vars.df2$bio_19 = NULL;vars.df2$bio_14 = NULL  #according each sp; Cydalima

vars_sp<-stack(variables[[c( "bio_1", "bio_2","bio_4","bio_8","bio_9","bio_12","bio_15","bio_19")]])#according each sp; VesVel
vars_sp<-stack(variables[[c( "bio_2", "bio_4","bio_5","bio_6","bio_8","bio_9","bio_12","bio_15","bio_18")]])#according each sp; Raccoon
vars_sp<-stack(variables[[c( "bio_1", "bio_2","bio_4","bio_8","bio_9","bio_12","bio_15","bio_18")]])#according each sp; Cydalima
vars_sp<-stack(variables[[c("bio_12", "bio_15", "bio_1", "bio_5", "bio_3", "bio_9", "bio_19", "bio_8")]])#HalyoHaly; according to each sp

## Extract vars and generate df for modelling
presences_bg <- read.csv(paste0("sdm/sdm_data/presences_bg_",isp.v2,".csv"))
presences_bg = presences_bg[,c(1:8)]
presences_bg[,c(9:(nlayers(vars_sp)+8))] = extract(vars_sp, presences_bg[,c(2,3)])
colnames(presences_bg)[c(9:(nlayers(vars_sp)+8))] = names(vars_sp)
presences_bg = na.omit(presences_bg)
  presences_bg = filter(presences_bg, y>20 & y<70 & x>-15 & x<150) #cydalima
  
#save
write.csv(presences_bg, file = paste0("sdm/sdm_data/presences_bg_",isp.v2,".csv"), row.names = FALSE)



##########################################-
#### 3. Model GLOBAL ####
#load
presences_bg <- read.csv(paste0("sdm/sdm_data/presences_bg_",isp.v2,".csv"))

list.vars <- list.files(path="C:/Users/quimc/OneDrive - Universitat de Girona/Dades/Climate/worldclim/Historic/wc2.1_2.5m_bio",pattern='*.tif', full.names=TRUE)
#list.vars <- list.files(path="C:/Users/Quim/OneDrive - Universitat de Girona/Dades/Climate/worldclim/Historic/wc2.1_2.5m_bio",pattern='*.tif', full.names=TRUE)
variables <- stack(list.vars)
names(variables) = c("bio_1","bio_10","bio_11","bio_12","bio_13","bio_14","bio_15","bio_16","bio_17","bio_18","bio_19","bio_2","bio_3","bio_4","bio_5","bio_6","bio_7","bio_8","bio_9")

vars_sp<-stack(variables[[c( "bio_1", "bio_2","bio_4","bio_8","bio_9","bio_12","bio_15","bio_19")]]) #according each sp; VesVel
vars_sp_cropped = crop(vars_sp, extent(-15,140,-10,80))

vars_sp<-stack(variables[[c( "bio_2", "bio_4","bio_5","bio_6","bio_8","bio_9","bio_12","bio_15","bio_18")]])#according each sp; Raccoon
vars_sp_cropped = crop(vars_sp, extent(-150,25,0,80))

vars_sp<-stack(variables[[c( "bio_1", "bio_2","bio_4","bio_8","bio_9","bio_12","bio_15","bio_18")]])#according each sp; Cydalima
vars_sp_cropped = crop(vars_sp, extent(-15,150,20,80))

vars_sp<-stack(variables[[c( "bio_1", "bio_3","bio_5","bio_8","bio_9","bio_12","bio_15","bio_19")]])#according each sp; HalyoHaly
vars_sp_cropped = crop(vars_sp, extent(-15,150,20,80))


## Split datatrain i datatest
set.seed(123)  # Assegura la reproducibilitat
index_presence1 <- which(presences_bg$presence == 1)
index_presence0 <- which(presences_bg$presence == 0)
index_train_presence1 <- sample(index_presence1, floor(0.7 * length(index_presence1)))
index_train_presence0 <- sample(index_presence0, floor(0.7 * length(index_presence0)))

index_train <- c(index_train_presence1, index_train_presence0)

data_train <- presences_bg[index_train, ]
data_test <- presences_bg[-index_train, ]


## Maxent (dismo+rJava): GLOBAL
me_model <- maxent(vars_sp_cropped, 
                       p = data_train[data_train$presence == 1, c("x", "y")],   # Dades de presència
                       a = data_train[data_train$presence == 0, c("x", "y")],   # Dades de background
                       args = c("betamultiplier=3",  # Factor per ajustar el cost de la penalització per sobreajust
                                "threshold=FALSE",     # Desactiva el límit de freqüència mínima per a les variables de prediccions
                                "writeplotdata=TRUE",  # Escriure dades per a la visualització del model
                                "replicates=10",   #10    # Nombre de rèpliques del model
                                "replicatetype=crossvalidate",  # Tipus de rèpliques (validació creuada)
                                "outputgrids=TRUE",   # Guardar gràfics de sortida
                                "appendtoresultsfile=TRUE",  # Afegir resultats al fitxer existent (si n'hi ha)
                                "responsecurves=TRUE",        # Calcular corbes de resposta
                                "jackknife=TRUE"),            # Utilitzar validació jackknife
                       path = paste0("sdm/maxent_outputs/",isp," GLOBAL"))        # Carpeta de sortida dels resultats
#save
save(me_model,file=paste0("sdm/maxent_outputs/",isp," GLOBAL/model/me_",isp.v2,".Rdata"))
load(paste0("sdm/maxent_outputs/",isp," GLOBAL/model/me_",isp.v2,".Rdata"))


## Projection
maxent.ref <- predict(me_model, vars_sp_cropped, args=c( "doclamp=TRUE", "writeclampgrid=TRUE"))
maxent.ref.avg <- mean(maxent.ref[["layer.1"]],maxent.ref[["layer.2"]],maxent.ref[["layer.3"]],
                       maxent.ref[["layer.4"]],maxent.ref[["layer.5"]],maxent.ref[["layer.6"]],
                       maxent.ref[["layer.7"]],maxent.ref[["layer.8"]],maxent.ref[["layer.9"]],
                       maxent.ref[["layer.10"]])

plot(maxent.ref.avg, main= paste0("MAXENT ", isp), cex.main=0.8)
points(data_train$x[data_train$presence == 0], data_train$y[data_train$presence == 0], pch=19, col="grey20", cex=0.2)
points(data_train$x[data_train$presence == 1], data_train$y[data_train$presence == 1], pch=19, col="darkred", cex=0.8)

#save
writeRaster(maxent.ref.avg, filename= paste0("sdm/maxent_outputs/",isp," GLOBAL/model/maxent_",isp.v2,".tif"), format="GTiff", overwrite=TRUE)
maxent.ref.avg = raster(paste0("sdm/maxent_outputs/",isp," GLOBAL/model/maxent_",isp.v2,".tif"))


## Model evalutaion
data_test$sdm = extract(maxent.ref.avg, data_test[, c("x","y")])

#AUC
valores.presencias<-data_test[data_test$presence==1, "sdm"]
valores.ausencias<-data_test[data_test$presence==0, "sdm"]
evaluacion<-dismo::evaluate(p=valores.presencias, a=valores.ausencias)
evaluacion

par(mfrow=c(1,3), mar=c(2,2,4,2), oma=c(3,3,5,3))
density(evaluacion)
boxplot(evaluacion, col=c("aquamarine3", "darkred"))
plot(evaluacion, "ROC")

#Kappa
hist(data_test$sdm[data_test$presence==1], col="aquamarine3")
hist(data_test$sdm[data_test$presence==0], add=T, col="darkred")
kappa_value <- CalculateKappa(data_test$presence, data_test$sdm, threshold=0.5)
print(kappa_value)

#Boyce
suit_vals_background <- raster::getValues(maxent.ref.avg)
suit_vals_background <- suit_vals_background[!is.na(suit_vals_background)]
suit_vals_presence <- data_test$sdm

boyce_result <- ecospat.boyce(fit = suit_vals_background,
                              obs = suit_vals_presence,
                              nclass = 0,     # pots posar un enter per definir nº de bins
                              window.w = "default",
                              res = 100,
                              PEplot = TRUE)
boyce_index <- boyce_result$cor; print(boyce_index)




##########################################-
#### 3.2. Model NATIVE ####
#load
presences_bg <- read.csv(paste0("sdm/sdm_data/presences_bg_",isp.v2,".csv"))

list.vars <- list.files(path="C:/Users/Quim/OneDrive - Universitat de Girona/Dades/Climate/worldclim/Historic/wc2.1_2.5m_bio",pattern='*.tif', full.names=TRUE)
variables <- stack(list.vars)
names(variables) = c("bio_1","bio_10","bio_11","bio_12","bio_13","bio_14","bio_15","bio_16","bio_17","bio_18","bio_19","bio_2","bio_3","bio_4","bio_5","bio_6","bio_7","bio_8","bio_9")

vars_sp<-stack(variables[[c( "bio_1", "bio_2","bio_4","bio_8","bio_9","bio_12","bio_15","bio_19")]]) #according each sp
vars_sp_cropped = crop(vars_sp, extent(-15,140,-10,70))

## Split datatrain i datatest
set.seed(123)  # Assegura la reproducibilitat
index_presence1 <- which(presences_bg$presence == 1 & presences_bg$x > 65)
index_presence0 <- which(presences_bg$presence == 0 & presences_bg$x > 65)
index_train_presence1 <- sample(index_presence1, floor(0.7 * length(index_presence1)))
index_train_presence0 <- sample(index_presence0, floor(0.7 * length(index_presence0)))

index_train <- c(index_train_presence1, index_train_presence0)

data_train <- presences_bg[index_train, ]
data_test <- presences_bg[-index_train, ]
data_test_inv <- subset(presences_bg, presences_bg$x < 65)


## Maxent (dismo+rJava): GLOBAL
me_model <- maxent(vars_sp_cropped, 
                   p = data_train[data_train$presence == 1, c("x", "y")],   # Dades de presència
                   a = data_train[data_train$presence == 0, c("x", "y")],   # Dades de background
                   args = c("betamultiplier=3",  # Factor per ajustar el cost de la penalització per sobreajust
                            "threshold=FALSE",     # Desactiva el límit de freqüència mínima per a les variables de prediccions
                            "writeplotdata=TRUE",  # Escriure dades per a la visualització del model
                            "replicates=10",   #10    # Nombre de rèpliques del model
                            "replicatetype=crossvalidate",  # Tipus de rèpliques (validació creuada)
                            "outputgrids=FALSE",   # No guardar gràfics de sortida
                            "appendtoresultsfile=TRUE",  # Afegir resultats al fitxer existent (si n'hi ha)
                            "responsecurves=TRUE",        # Calcular corbes de resposta
                            "jackknife=TRUE"),            # Utilitzar validació jackknife
                   path = paste0("sdm/maxent_outputs/",isp," NAT/"))        # Carpeta de sortida dels resultats
#save
save(me_model,file=paste0("sdm/maxent_outputs/",isp," NAT/model/me_",isp.v2,".Rdata"))
load(paste0("sdm/maxent_outputs/",isp," NAT/model/me_",isp.v2,".Rdata"))


## Projection
maxent.ref <- predict(me_model, vars_sp_cropped, args=c( "doclamp=TRUE", "writeclampgrid=TRUE"))
maxent.ref.avg <- mean(maxent.ref[["layer.1"]],maxent.ref[["layer.2"]],maxent.ref[["layer.3"]],
                       maxent.ref[["layer.4"]],maxent.ref[["layer.5"]],maxent.ref[["layer.6"]],
                       maxent.ref[["layer.7"]],maxent.ref[["layer.8"]],maxent.ref[["layer.9"]],
                       maxent.ref[["layer.10"]])

plot(maxent.ref.avg, main= paste0("MAXENT NAT ", isp), cex.main=0.8)
points(data_train$x[data_train$presence == 0], data_train$y[data_train$presence == 0], pch=19, col="grey20", cex=0.2)
points(data_train$x[data_train$presence == 1], data_train$y[data_train$presence == 1], pch=19, col="darkred", cex=0.8)

#save
writeRaster(maxent.ref.avg, filename= paste0("sdm/maxent_outputs/",isp," NAT/model/maxent_",isp.v2,".tif"), format="GTiff", overwrite=TRUE)
maxent.ref.avg = raster(paste0("sdm/maxent_outputs/",isp," NAT/model/maxent_",isp.v2,".tif"))


## Model evalutaion
data_test_inv$sdm = extract(maxent.ref.avg, data_test_inv[, c("x","y")])

#AUC
valores.presencias<-data_test_inv[data_test_inv$presence==1, "sdm"]
valores.ausencias<-data_test_inv[data_test_inv$presence==0, "sdm"]
evaluacion<-dismo::evaluate(p=valores.presencias, a=valores.ausencias)
evaluacion

par(mfrow=c(1,3), mar=c(2,2,4,2), oma=c(3,3,5,3))
density(evaluacion)
boxplot(evaluacion, col=c("aquamarine3", "darkred"))
plot(evaluacion, "ROC")

#Kappa
hist(data_test_inv$sdm[data_test_inv$presence==1], col="aquamarine3")
hist(data_test_inv$sdm[data_test_inv$presence==0], add=T, col="darkred")
kappa_value <- CalculateKappa(data_test_inv$presence, data_test_inv$sdm, threshold=0.5)
print(kappa_value)

