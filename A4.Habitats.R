############################-
### A4. Habitat data ###


library(readxl); library(rnaturalearth);library(rnaturalearthdata);library(ggplot2); library(terra)
library(dplyr); library(dismo); library(geosphere); library(sf); library(terra); library(raster)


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

#########################-
### 1. Buxus sempervirens ####

##*10.1016/j.ppees.2012.07.001 DiDomenico_2012
##*Caudullo, G., Welk, E., San-Miguel-Ayanz, J., 2017. Chorological maps for the main European woody species. Data in Brief 12, 662-666. DOI: https://doi.org/10.1016/j.dib.2017.05.007
##*

#Download gbif observations
gbif_full <- read.csv("dades/GBIF/gbiffull_BuxusSempervirens.csv", header = T, sep = "\t")

gbif_clean <- gbif_full[, c("gbifID", "decimalLatitude", "decimalLongitude", "year", "month","day","countryCode","species",
                            "scientificName","coordinatePrecision","coordinateUncertaintyInMeters")]

## Remove rows without latlon info
gbif_clean <- gbif_clean %>%  rename( lat = decimalLatitude,  lon = decimalLongitude)
gbif_clean<-gbif_clean[!is.na(gbif_clean$lat), ]
gbif_clean<-gbif_clean[!is.na(gbif_clean$lon), ]
table(is.na(gbif_clean$lat))
table(is.na(gbif_clean$lat[!is.na(gbif_clean$lon)]))#para ver si hay valores con una sola de las dos coordenadas
gbif_clean$lat2=as.numeric(as.character(gbif_clean$lat))

## Remove other species
table(gbif_clean$scientificName)
#no removals since all are synonims
# Unify scientific and original name
gbif_clean$scientificName <- "Buxus sempervirens"


#Data from Caudullo
buxus_pnts <- st_read("dades/GBIF/Buxus_sempervirens_shp/Buxus_sempervirens_pnt.shp")
buxus_plgn <- st_read("dades/GBIF/Buxus_sempervirens_shp/Buxus_sempervirens_plg.shp")



# 1. Convertir a sf
gbif_sf <- st_as_sf(gbif_clean, coords = c("lon", "lat"), crs = 4326)

# 2. Fer raster base (2 km de resolució)
bbox <- st_bbox(gbif_sf)
rast_base <- rast(xmin = bbox$xmin, xmax = bbox$xmax,
                  ymin = bbox$ymin, ymax = bbox$ymax,
                  resolution = 0.018, crs = "EPSG:4326")  # ~2 km a l'equador

# 3. Rasteritzar presència
boix_raster <- rasterize(gbif_sf, rast_base, field = 1, fun = "max", background = 0)

# 4. Carregar països
europa <- ne_countries(scale = "medium", continent = "Europe", returnclass = "sf")

# 5. Comptar cel·les amb valor 1 per país
resultats <- europa %>%
  st_transform(crs = crs(boix_raster)) %>%
  mutate(km2_boix = purrr::map_dbl(geometry, function(g) {
    r_crop <- crop(boix_raster, g)
    r_mask <- mask(r_crop, vect(g))
    sum(values(r_mask) == 1, na.rm = TRUE) * (res(boix_raster)[1]^2) * 111^2
  })) %>%
  st_drop_geometry() %>%
  dplyr::select(admin, km2_boix)


write.csv(resultats, file = paste0("dades/InputData/BuxusFreq.csv"), row.names = FALSE)


#########################-
### 2. CORINE ####

# corine = rast("dades/InputData/CORINE/u2018_clc2018_v2020_20u1_raster100m/DATA/U2018_CLC2018_V2020_20u1.tif")
# corine = project(corine,"+proj=longlat +datum=WGS84 +no_defs")
# writeRaster(corine, filename= "dades/InputData/CORINE/CorineEdited.tif", overwrite=TRUE)
corineKK = raster("dades/InputData/CORINE/CorineEdited.tif")

presences <- readRDS(paste0("dades/GBIF/gbifclean_",isp.v2,".rds"))

#Habitats distribution
presences$ID = extract(corineKK, presences[,c("lon","lat")])

att <- levels(corineKK)[[1]]
presences <- presences %>% left_join(att[,c(1,2,3)], by = c("ID" = "ID"))
colnames(presences)[c(13,14,15)] = c("corineID", "corineLabel", "CorineCode18")

table(presences$corineLabel)
ggplot(presences, aes(x = corineLabel)) +
  geom_bar() +
  coord_flip() +  # Gira el gràfic per millorar la llegibilitat
  labs(x = "Hàbitat (CorineLabel)", y = "Nombre d'observacions") +
  theme_minimal()

## According to observations, species are identified in Disc and Cont urban fabric, pastures, and agriculture
## But expert opinion is more important than that
## For Cyd we select forest habitats: 22, 23, 24, 25
## For VesVel no habitat limitation
## For HalyoHaly we select fruit plantations and temperate woodlands: 16, 21, 22, 23, 24, 25, 29



# Suitable habitats
corine <- rast("dades/InputData/CORINE/CorineEdited.tif")
valors_favorables <- c(16, 21, 22, 23, 24, 25, 29)
habitat_favorable <- classify(corine, rcl = matrix(c(valors_favorables, rep(1, length(valors_favorables))), ncol = 2), others = NA)

# Europe countries
countries <- c("Albania", "Andorra", "Austria", "Belarus", "Belgium", "Bosnia and Herzegovina","Bulgaria", "Croatia", "Cyprus", 
               "Czech Republic", "Denmark", "Estonia", "Finland", "France", "Germany", "Greece", "Hungary", "Iceland", "Ireland", 
               "Italy", "Kosovo", "Latvia", "Liechtenstein", "Lithuania", "Luxembourg", "Macedonia", "Malta", "Moldova", "Monaco", 
               "Montenegro", "Netherlands", "Norway", "Poland", "Portugal", "Romania", "Russia", "San Marino", "Serbia", "Slovakia", 
               "Slovenia", "Spain", "Sweden", "Switzerland", "Ukraine", "United Kingdom")

europa <- ne_countries(scale = "medium", returnclass = "sf") %>%
  filter(name %in% countries)


# km2 per country
pix_km2 <- (res(habitat_favorable)[1] * 111.32) * (res(habitat_favorable)[2] * 111.32)  # superfície de cada píxel en km² (aproximació amb graus a 1.28km)

# Function per country
calcular_habitat <- function(pais_geom) {
  # Retalla el raster a l’extensió del país
  hab_crop <- crop(habitat_favorable, vect(pais_geom))
  hab_mask <- mask(hab_crop, vect(pais_geom))
  
  # Compta cel·les amb valor 1
  n_pix <- global(hab_mask == 1, fun = "sum", na.rm = TRUE)[1,1]
  
  # Multiplica pels km² per cel·la
  return(n_pix * pix_km2)
}

# Apply function
resultats <- europa %>%
  rowwise() %>%
  mutate(HabitatFav_km2 = calcular_habitat(geometry))  %>%
  st_drop_geometry() %>%
  dplyr::select(admin, HabitatFav_km2)

#resultats = resultats[,c(10,170)]

#Save
write.csv(resultats, file = paste0("dades/InputData/CORINE/HabSuit_",isp.v2,".csv"), row.names = FALSE)


#Statistics
hab = read.csv2("dades/InputData/BuxusFreq.csv", header = T, sep = ","); hab$admin[hab$admin=="Czechia"]="Czech Republic"; colnames(hab)=c("country","Habitat")
hab = read.csv2("dades/InputData/CORINE/HabSuit_HalyoHaly.csv", header=T, sep=","); hab$admin[hab$admin=="Czechia"]="Czech Republic"; colnames(hab)=c("country","Habitat")

hab = hab %>% filter((country %in% c("Albania","Andorra","Austria","Belarus", "Belgium","Bosnia and Herzegovina", "Bulgaria","Croatia",               
                                     "Czech Republic","Denmark", "Estonia","Finland" ,"France","Germany","Greece","Hungary",               
                                     "Iceland","Ireland","Italy","Latvia","Lithuania","Luxembourg","Malta","Moldova",               
                                     "Montenegro","Netherlands","Norway","Poland","Portugal","Romania","Russia","Serbia",
                                     "Slovakia","Slovenia","Spain","Sweden","Switzerland","Ukraine","United Kingdom")))

hab$Habitat2 = as.numeric(hab$Habitat)
round(mean(hab$Habitat2, na.rm = TRUE),3)
round(sd(hab$Habitat2, na.rm = TRUE),3)


