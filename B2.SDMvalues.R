#################################-
### B2. SDM value per country ###

#Library
library(dplyr); library(raster); library(geodata); library(rnaturalearth);library(readxl); library(terra)

#Sp
isp = "Vespa velutina"; isp.v2 = "VesVel"
isp = "Cydalima perspectalis"; isp.v2 = "CydPer"
isp = "Halyomorpha halys"; isp.v2 = "HalyoHaly"
isp = "Dreissena polymorpha"; isp.v2 = "DreiPoly"
isp = "Ambrosia artemisiifolia"; isp.v2 = "Ambrosia"
isp = "Procyon lotor"; isp.v2 = "Racoon"
isp = "Agave americana"; isp.v2 = "Agave"
isp = "Fallopia baldschuanica"; isp.v2 = "Fallopia"



#### 1. SDM per country ####
#load
sdm.r = raster(paste0("sdm/maxent_outputs/",isp," GLOBAL/model/maxent_",isp.v2,".tif"))

presences_bg <- read.csv(paste0("sdm/sdm_data/presences_bg_",isp.v2,".csv"))
presences = filter(presences_bg, presence==1)

#Threshold value
presences$SDM = extract(sdm.r, presences[,c("x","y")])
th50 = as.numeric(quantile(presences$SDM, 0.5))
th75 = as.numeric(quantile(presences$SDM, 0.75))
th25 = as.numeric(quantile(presences$SDM, 0.25))
th5 = as.numeric(quantile(presences$SDM, 0.05))

#Countries
countries <- c("Albania", "Andorra", "Austria", "Belarus", "Belgium", "Bosnia and Herzegovina","Bulgaria", "Croatia", "Cyprus", "Czech Republic", "Denmark", "Estonia", "Finland", 
               "France", "Germany", "Greece", "Hungary", "Iceland", "Ireland", "Italy", "Kosovo","Latvia", "Liechtenstein", "Lithuania", "Luxembourg", "Macedonia", "Malta", "Moldova", "Monaco", 
               "Montenegro", "Netherlands", "Norway", "Poland", "Portugal", "Romania", "Russia", "San Marino", "Serbia", "Slovakia", "Slovenia", "Spain", 
               "Sweden", "Switzerland", "Ukraine", "United Kingdom")


# Europe borders
europa <- ne_countries(scale = "medium", continent = "Europe", returnclass = "sf")

# Matrix to save results
results <- matrix(NA, nrow = nrow(europa), ncol = 6, dimnames = list(NULL, c("country", "SDMmax", "SDMarea_th5", "SDMarea_th25", "SDMarea_th50", "SDMarea_th75")))

#Function calc_area_per_cell
calc_area_per_cell <- function(lat, res_x, res_y) {
  earth_radius <- 6371
  res_x_rad <- res_x * (pi / 180)
  res_y_rad <- res_y * (pi / 180)
  area <- (earth_radius^2) * res_x_rad * res_y_rad * cos(lat * (pi / 180))
  return(area)
}


# 
for (i in 1:nrow(europa)) {
  
  country_name <- europa$admin[i]
  
  #Mask
  mask <- rasterize(europa[i,], sdm.r)
  sdm_country <- mask(sdm.r, mask)
  
  #Max value per country
  max_value <- max(na.omit(values(sdm_country)))
  
  #Area above threshold
  raster_th50 <- sdm_country > th50
  raster_th75 <- sdm_country > th75
  raster_th25 <- sdm_country > th25
  raster_th5 <- sdm_country > th5
  
  coords <- xyFromCell(sdm_country, 1:ncell(sdm_country))
  area_per_cell <- calc_area_per_cell(coords[, 2],  res(sdm_country)[1], res(sdm_country)[2]) #Function in func.R
  
  area_th50 <- sum(na.omit(area_per_cell[raster_th50[] == 1]))
  area_th75 <- sum(na.omit(area_per_cell[raster_th75[] == 1]))
  area_th25 <- sum(na.omit(area_per_cell[raster_th25[] == 1]))
  area_th5 <- sum(na.omit(area_per_cell[raster_th5[] == 1]))
  
  
  # Save values to results matrix
  results[i, ] <- c(country_name, max_value, area_th5,area_th25,area_th50,area_th75)
  
  print(paste(i,"of",nrow(europa)))
}

# Save
results_df <- as.data.frame(results)
results_df$country[results_df$country=="Czechia"]="Czech Republic"
results_df$country[results_df$country=="Republic of Serbia"]="Serbia"
write.csv(results_df, file = paste0("dades/InputData/SDM/SDMcountry_",isp.v2,".csv"), row.names = FALSE)




#### 2. SDM per real observation ####

#load
FirstRecords <- read_excel("dades/InputData/IAS/FirstRecord_QC.xlsx")
FirstRecords = filter(FirstRecords, TaxonName==isp)
sdm.r = raster(paste0("sdm/maxent_outputs/",isp," GLOBAL/model/maxent_",isp.v2,".tif"))

FirstRecords$SDMFirstRecord = extract(sdm.r, FirstRecords[,c("lon","lat")])

#merge amb taula Results
FirstRecords$country = FirstRecords$Region
results_df2 = merge(results_df, FirstRecords[,c("country","SDMFirstRecord")], by="country", all.x=T, all.y=T)

#Save
write.csv(results_df2, file = paste0("dades/InputData/SDM/SDMcountry_",isp.v2,".csv"), row.names = FALSE)




#### 3. Ranges and variabiliy ####
sdm.r_Velutina <- rast("sdm/maxent_outputs/Vespa velutina GLOBAL/model/maxent_VesVel.tif")
sdm.r_Cydalima <- rast("sdm/maxent_outputs/Cydalima perspectalis GLOBAL/model/maxent_CydPer.tif")
sdm.r_Halys    <- rast("sdm/maxent_outputs/Halyomorpha halys GLOBAL/model/maxent_HalyoHaly.tif")

#Crop Europe
countries <- c("Albania","Andorra","Austria","Belarus","Belgium","Bosnia and Herzegovina","Bulgaria","Croatia","Cyprus",
               "Czech Republic","Denmark","Estonia","Finland","France","Germany","Greece","Hungary","Iceland","Ireland","Italy",
               "Kosovo","Latvia","Liechtenstein","Lithuania","Luxembourg","Macedonia","Malta","Moldova","Monaco","Montenegro",
               "Netherlands","Norway","Poland","Portugal","Romania","San Marino","Serbia","Slovakia","Slovenia", #Russia?
               "Spain","Sweden","Switzerland","Ukraine","United Kingdom")

world <- geodata::world(path = tempdir())
europe <- world[world$NAME_0 %in% countries, ]
europe_union <- aggregate(europe)


clip_to_europe <- function(r, mask) {
  
  # assegura mateix CRS
  mask <- project(mask, crs(r))
  
  # crop + mask
  r_crop <- crop(r, mask)
  r_mask <- mask(r_crop, mask)
  
  return(r_mask)
}

sdm_Velutina_eu <- clip_to_europe(sdm.r_Velutina, europe_union)
sdm_Cydalima_eu <- clip_to_europe(sdm.r_Cydalima, europe_union)
sdm_Halys_eu    <- clip_to_europe(sdm.r_Halys, europe_union)


#Estatistics
#funtion
get_raster_stats <- function(r, species_name) {
  vals <- values(r, na.rm = TRUE)
  
  data.frame(species = species_name,
    mean = round(mean(vals, na.rm = TRUE),3),
    sd = round(sd(vals, na.rm = TRUE),3),
    min = round(min(vals, na.rm = TRUE),3),
    max = round(max(vals, na.rm = TRUE),3),
    cv = round(sd(vals, na.rm = TRUE) / mean(vals, na.rm = TRUE),3),
    p05 = round(quantile(vals, 0.05, na.rm = TRUE),3),
    p50 = round(quantile(vals, 0.50, na.rm = TRUE),3),
    p95 = round(quantile(vals, 0.95, na.rm = TRUE),3))
}

#Stats continental
stats_all <- bind_rows(get_raster_stats(sdm_Velutina_eu, "Velutina"),
  get_raster_stats(sdm_Cydalima_eu, "Cydalima"),
  get_raster_stats(sdm_Halys_eu, "Halys"))

#Comparation between species
df_all <- bind_rows(
  data.frame(species = "Velutina",value   = as.vector(values(sdm_Velutina_eu))),
  data.frame(species = "Cydalima",value   = as.vector(values(sdm_Cydalima_eu))),
  data.frame(species = "Halys",value   = as.vector(values(sdm_Halys_eu))))

ggplot(df_all, aes(x = species, y = value)) +
  geom_boxplot() +
  theme_minimal() +
  labs(
    x = "Species",
    y = "Suitability",
    title = "Spatial variability of suitability across Europe"
  )

