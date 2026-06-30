############################-
### A2. GBIF Data ###


#Library
library(readxl); library(rnaturalearth);library(rnaturalearthdata);library(ggplot2); library(dplyr); library(dismo); library(geosphere); library(sf)
#library(rgbif)

#Sp
isp = "Vespa velutina"; isp.v2 = "VesVel"
isp = "Cydalima perspectalis"; isp.v2 = "CydPer"
isp = "Halyomorpha halys"; isp.v2 = "HalyoHaly"
isp = "Dreissena polymorpha"; isp.v2 = "DreiPoly"
isp = "Ambrosia artemisiifolia"; isp.v2 = "Ambrosia"
isp = "Procyon lotor"; isp.v2 = "Racoon"
isp = "Agave americana"; isp.v2 = "Agave"
isp = "Fallopia baldschuanica"; isp.v2 = "Fallopia"


#########################-
### 1. DOWNLOAD GBIF ####

#Download
#gbif_full <- gbif("Vespa", "velutina*", geo=T)
#gbif_full <- gbif(strsplit(isp, " ")[[1]][1], strsplit(isp, " ")[[1]][2], geo=T)
# saveRDS(gbif_full,  file = paste0("dades/GBIF/gbiffull_",isp.v2,".rds"))
gbif_full <- readRDS(paste0("dades/GBIF/gbiffull_",isp.v2,".rds"))

#Cleaning gbif data
gbif_clean <- gbif_full[, c("datasetID", "lat", "lon", "year", "month","day","country","species",
                        "originalNameUsage","scientificName","coordinatePrecision","coordinateUncertaintyInMeters")]

## Remove rows without latlon info
gbif_clean<-gbif_clean[!is.na(gbif_clean$lat), ]
gbif_clean<-gbif_clean[!is.na(gbif_clean$lon), ]
table(is.na(gbif_clean$lat))
table(is.na(gbif_clean$lat[!is.na(gbif_clean$lon)]))#para ver si hay valores con una sola de las dos coordenadas

## Remove other species
table(gbif_clean$scientificName)
table(gbif_clean$originalNameUsage)
  #no removals since all are synonims
#gbif_clean = filter(gbif_clean, scientificName!="BOLD:AAA7409") #Raccoon

# Unify scientific and original name
gbif_clean$scientificName <- isp
gbif_clean$originalNameUsage <- isp


#Save
# saveRDS(gbif_clean,  file = paste0("dades/GBIF/gbifclean_",isp.v2,".rds"))





#####################################-
### 2. First Record ####

FirstRecords <- read_excel("dades/InputData/IAS/FirstRecord_QC.xlsx")
FirstRecords = filter(FirstRecords, TaxonName==isp)



#####################################-
### 3. Distances per country/year ####

#load
gbif_clean <- readRDS(paste0("dades/GBIF/gbifclean_",isp.v2,".rds"))
eu_gbif <- gbif_clean[gbif_clean$lat >= 35 & gbif_clean$lat <= 70 & gbif_clean$lon >= -10 & gbif_clean$lon <= 40, ]
europa <- ne_countries(scale = "medium", continent = "Europe", returnclass = "sf")
europa$admin[europa$admin=="Czechia"]="Czech Republic"


FirstRecords2 <- FirstRecords[, c("TaxonName", "Region", "FirstRecord", "lat", "lon")]
names(FirstRecords2) <- c("species", "country", "year", "lat", "lon")
eu_gbif <- bind_rows(eu_gbif, FirstRecords2)




#create df
countries <- c("Albania", "Andorra", "Austria", "Belarus", "Belgium", "Bosnia and Herzegovina","Bulgaria", "Croatia", "Cyprus", "Czech Republic", "Denmark", "Estonia", "Finland", 
               "France", "Germany", "Greece", "Hungary", "Iceland", "Ireland", "Italy", "Kosovo","Latvia", "Liechtenstein", "Lithuania", "Luxembourg", "Macedonia", "Malta", "Moldova", "Monaco", 
               "Montenegro", "Netherlands", "Norway", "Poland", "Portugal", "Romania", "Russia", "San Marino", "Serbia", "Slovakia", "Slovenia", "Spain", 
               "Sweden", "Switzerland", "Ukraine", "United Kingdom")
years <- seq(min(na.omit(FirstRecords$FirstRecord)), max(na.omit(FirstRecords$FirstRecord)))

dist_df <- expand.grid(country = countries, year = seq(min(na.omit(FirstRecords$FirstRecord)), max(na.omit(FirstRecords$FirstRecord)))) 
dist_df$presence <- 0
for (i in 1:nrow(dist_df)) {
  if (dist_df$year[i] %in% FirstRecords$FirstRecord[FirstRecords$Region == dist_df$country[i]]) {
    dist_df$presence[i] <- 1
  }
}

#Calculate distances
## Borders
country_borders <- ne_countries(scale = "medium", returnclass = "sf")
country_borders$name[country_borders$name=="Bosnia and Herz."]="Bosnia and Herzegovina"
country_borders$name[country_borders$name=="Czechia"]="Czech Republic"

dist_df$min_dist = NA
# Loop per year and country
for(irow in 1:nrow(dist_df)){
  #get year and country
  year_i=dist_df$year[irow]
  country_i=dist_df$country[irow]
  
  #Skip Macedona
  if (country_i == "Macedonia") {
    next  # Passa a la següent iteració
  }
  #Skip first year
  if (year_i == 2004 & country_i %in% c("Switzerland", "Liechtenstein")) { #2004 & France - VespaVelutina; 2007 & Germany - Cydalima; 2004 in Switzerland and Liechestein - HalyoHaly
    next  # Passa a la següent iteració
  }
  
  #observation outside country per every year
  gbif_outside_country <- eu_gbif %>%
    filter(year < year_i, !country %in% country_i)
  
  #get distances
  country_border_coords <- as.matrix(st_coordinates(country_borders[country_borders$name == country_i, ]))

  shortest_distances <- apply(gbif_outside_country[, c("lon", "lat")], 1, function(observation) {
    shortest_distance <- min(geosphere::distGeo(observation, country_border_coords[,c(1,2)]))
  })
  
  dist_df$min_dist[irow]=min(shortest_distances)
  
  print(paste(irow, "of", nrow(dist_df)))
}


#Real FirstRecord
calculate_min_distance <- function(lat, lon, lat_list, lon_list) {
  distances <- distGeo(c(lon, lat), cbind(lon_list, lat_list))
  min_distance <- min(distances)
  return(min_distance)
}


dist_df$min_dist_FirstRecord = NA

# Loop per year and country
for (i in 1:nrow(dist_df)) {
  if (dist_df$presence[i] == 1 & !(dist_df$country[i] %in% c("Switzerland", "Liechtenstein"))) { #France; Germany; Switzerland & Liechestein
    # Obtenir les coordenades de la regió corresponent a partir de FirstRecords
    region_coords <- FirstRecords %>%
      filter(Region == dist_df$country[i]) %>%
      dplyr::select(lat, lon) %>%
      unique()
    
    # Filtrar eu_gbif per anys anteriors al de dist_df
    if(dist_df$year[i]==min(dist_df$year)){
      filtered_gbif <- eu_gbif %>%
      filter(country %in% c("Switzerland", "Liechtenstein") & year == min(dist_df$year))} #France; Germany; Switzerland & Liechestein
    else{
      filtered_gbif <- eu_gbif %>%
      filter(year < dist_df$year[i])}
    
        # Calcular la distància mínima per a cada punt de eu_gbif respecte a region_coords
    distances <- sapply(1:nrow(filtered_gbif), function(j) {
      calculate_min_distance(region_coords$lat, region_coords$lon,
                             filtered_gbif[j, "lat"], filtered_gbif[j, "lon"])
    })
    
    # Assignar la distància mínima a dist_df$min_dist_FirstRecord
    dist_df$min_dist_FirstRecord[i] <- min(distances)
  }
  print(paste(dist_df$country[i], i, "of", nrow(dist_df)))
}
  






write.csv(dist_df, file = paste0("dades/InputData/DistObs_",isp.v2,".csv"), row.names = FALSE)













