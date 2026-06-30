############################-
### D1. PLOTS ###

#Library
library(dplyr); library(tidyr); library(ggplot2);library(raster); library(sf); library(sp); library(rnaturalearth); 
library(dismo); library(rJava); library(readxl); library(rnaturalearthdata); library(gridExtra); library(fmsb); library(RColorBrewer)
library(purrr); library(stringr); library(terra); library(scales); library(forcats)

#Sp
isp = "Vespa velutina"; isp.v2 = "VesVel"; FirstCountry = "France"
isp = "Cydalima perspectalis"; isp.v2 = "CydPer"; FirstCountry = "Germany"
isp = "Halyomorpha halys"; isp.v2 = "HalyoHaly"; FirstCountry = c("Switzerland","Liechtenstein")



### 1. Mapa invasio ####
FirstRecords <- read_excel("dades/InputData/IAS/FirstRecord_QC.xlsx")
FirstRecords = filter(FirstRecords, TaxonName==isp)
FirstRecords$Region[FirstRecords$Region=="Czech Republic"]="Czechia"
FirstRecords$Region[FirstRecords$Region=="Bosnia and Herzegovina"]="Bosnia and Herz."
FirstRecords = filter(FirstRecords, Region!="Turkey"); FirstRecords = filter(FirstRecords, Region!="Russia")

countries <- c("Albania", "Andorra", "Austria", "Belarus", "Belgium", "Bosnia and Herz.","Bulgaria", 
               "Croatia", "Cyprus", "Czechia", "Denmark", "Estonia", "Finland", "France", "Germany", 
               "Greece", "Hungary", "Ireland", "Italy", "Kosovo","Latvia", "Liechtenstein", 
               "Lithuania", "Luxembourg", "North Macedonia", "Malta", "Moldova", "Monaco", "Montenegro", 
               "Netherlands", "Norway", "Poland", "Portugal", "Romania", "San Marino", "Serbia", 
               "Slovakia", "Slovenia", "Spain", "Sweden", "Switzerland", "Ukraine", "United Kingdom")

# Carrega les dades geogràfiques d'Europa
world <- ne_countries(scale = "medium", returnclass = "sf")
europe <- world %>% filter(name %in% countries)

# Marca els països presents a FirstRecords
europe <- europe %>%
  mutate(
    is_present = ifelse(name=="Germany", "Arrival",ifelse(name %in% FirstRecords$Region, "Present", "Absent")),
    first_record = ifelse(name %in% FirstRecords$Region, FirstRecords$FirstRecord[match(name, FirstRecords$Region)], NA)
  )


library(ggrepel)
ggplot(data = europe) +
  geom_sf(aes(fill = is_present), color = "white", size = 0.5) +
  scale_fill_manual(values = c("Present" = "#33B9B4", "Absent" = "#97FFD7", "Arrival" = "#207672"), name = "Presence") +
 # geom_sf_text(aes(label = adm0_a3), size = 3, hjust = 0.5, vjust = 0.5, fontface = "bold") +
  geom_point(data = FirstRecords, aes(x = lon, y = lat), color = "black", size = 3, shape = 21, fill = "coral3") +
  geom_text_repel(data = FirstRecords, aes(x = lon, y = lat, label = FirstRecord), size = 4, box.padding = 0.5, fontface = "bold", color = "black") +
  xlim(-15, 40) + ylim(35, 70) +
  theme_minimal() + 
  guides(fill = FALSE) +
  theme(panel.grid = element_blank(), axis.text = element_blank(), axis.title = element_blank(), axis.ticks = element_blank()) +
  labs(title = paste0("Presence of ", isp, " in European Countries"))


colors <- brewer.pal(8, "YlGnBu")
ggplot(data = europe) +
  geom_sf(aes(fill = first_record), color = "grey", size = 0.5) +
  scale_fill_gradientn(colors = rev(colors), 
                       limits = c(2004, 2024), 
                       na.value = "white",
                       name = "Year of Arrival") +
   #geom_sf_text(aes(label = adm0_a3), size = 3, hjust = 0.5, vjust = 0.5, fontface = "bold") +
  geom_point(data = FirstRecords, aes(x = lon, y = lat), color = "black", size = 3, shape = 21, fill = "coral3") +
  geom_text_repel(data = FirstRecords, aes(x = lon, y = lat, label = FirstRecord), size = 4, box.padding = 0.5, fontface = "bold", color = "black") +
  xlim(-15, 40) + ylim(35, 70) +
  theme_minimal() + 
 # guides(fill = FALSE) +
  theme(panel.grid = element_blank(), axis.text = element_blank(), axis.title = element_blank(), axis.ticks = element_blank()) +
  labs(title = paste0(isp))



####################-
### 2. SDM ####

#### 2.1. Mapa SDM ####
SDM_r = raster(paste0("sdm/maxent_outputs/",isp," GLOBAL/model/maxent_",isp.v2,".tif"))
#SDM_r <- projectRaster(SDM_r, crs = "+init=EPSG:4326")


countries <- c("Albania", "Andorra", "Austria", "Belarus", "Belgium", "Bosnia and Herz.","Bulgaria", 
               "Croatia", "Cyprus", "Czechia", "Denmark", "Estonia", "Finland", "France", "Germany", 
               "Greece", "Hungary", "Ireland", "Italy", "Kosovo","Latvia", "Liechtenstein", 
               "Lithuania", "Luxembourg", "North Macedonia", "Malta", "Moldova", "Monaco", "Montenegro", 
               "Netherlands", "Norway", "Poland", "Portugal", "Romania", "San Marino", "Serbia", 
               "Slovakia", "Slovenia", "Spain", "Sweden", "Switzerland", "Ukraine", "United Kingdom")

# Carrega les dades geogràfiques d'Europa
world <- ne_countries(scale = "medium", returnclass = "sf")
europe <- world %>% filter(name %in% countries)
world_eu <- world %>% filter(!name %in% countries)

# Study extent (IMPORTANT: defineix el teu rectangle)
bbox <- st_bbox(c(xmin = -15, xmax = 45, ymin = 35, ymax = 70), crs = st_crs(world))
sea_bg <- st_as_sfc(bbox)

# Raster to df
SDM_df <- as.data.frame(SDM_r, xy = TRUE)
colnames(SDM_df)[3] <- "layer"

# Crear el plot amb ggplot2
color_palette <- rev(brewer.pal(10, "RdYlBu"))

#Opció 1
ggplot() +
  geom_raster(data = SDM_df, aes(x = x, y = y, fill = layer)) + #maxent_HalyoHaly
  #scale_fill_gradient(low = "#D9F2D0", high = "darkred", name = "SDM Value",na.value = "white") +
  scale_fill_gradientn(colors = color_palette, name = "SDM Value", na.value = "white") +
  geom_sf(data = world_eu, fill = "white", color = "white", size = 1) +
  geom_sf(data = europe, fill = NA, color = "black", size = 0.5) +
  xlim(-15, 45) + ylim(35, 70) +
  theme_void() +
  #guides(fill = FALSE) +
  labs(title = paste0("SDM for ", isp))

#Opció 2
ggplot() +
  geom_sf(data = sea_bg, fill = "azure3", color = NA) + #mar
  geom_raster(data = SDM_df, aes(x = x, y = y, fill = layer)) +
  scale_fill_gradientn(colors = color_palette, name = "SDM Value", na.value = "transparent") + #SDM
  geom_sf(data = world, fill = NA, color = "black", size = 0.7) + #Fronteres
  coord_sf(xlim = c(-15, 45), ylim = c(35, 70), expand = FALSE) +
  theme_void() +
  guides(fill = FALSE) +
  labs(title = paste0("SDM for ", isp))



#### 2.2. Mapa clima binari ####

SDM_df$binary = ifelse(SDM_df$layer>0.3317751, 1, 0)
#@VesVel = 0.3356566; Cyd = 0.3317751; Halys = 0.3181015

#Opció 2
ggplot() +
  geom_sf(data = sea_bg, fill = "azure3", color = NA) + # mar
  geom_raster(data = SDM_df, aes(x = x, y = y, fill = factor(binary))) +
  geom_sf(data = world, fill = NA, color = "black", size = 0.7) + # fronteres
  coord_sf(xlim = c(-15, 45), ylim = c(35, 70), expand = FALSE) +
  scale_fill_manual(values = c("0" = "white", "1" = "#A50026"),na.value = NA) +
  theme_void() +
  guides(fill = "none") +
  labs(title = paste0("SDM for ", isp))





#### 2.3. Corba resposta ####

# Load model
load(paste0("sdm/maxent_outputs/", isp, " GLOBAL/model/me_", isp.v2, ".Rdata"))

# Load environmental variables
list.vars <- list.files(path = "C:/Users/quimc/OneDrive - Universitat de Girona/Dades/Climate/worldclim/Historic/wc2.1_2.5m_bio", 
                        pattern = '\\.tif$', full.names = TRUE)
variables <- rast(list.vars)
names(variables) <- c("bio_1", "bio_10", "bio_11", "bio_12", "bio_13", "bio_14", "bio_15", "bio_16", "bio_17", "bio_18", 
                      "bio_19", "bio_2", "bio_3", "bio_4", "bio_5", "bio_6", "bio_7", "bio_8", "bio_9")

# Subset i crop
vars_sp <- variables[[c("bio_1", "bio_2", "bio_4", "bio_8", "bio_9", "bio_12", "bio_15", "bio_19")]]  # according each sp; Velutina
env_stack <- crop(vars_sp, ext(-15, 140, -10, 80))

vars_sp<-variables[[c( "bio_1", "bio_2","bio_4","bio_8","bio_9","bio_12","bio_15","bio_18")]]#according each sp; Cydalima
env_stack = crop(vars_sp, ext(-15,150,20,80))

vars_sp<-variables[[c( "bio_1", "bio_3","bio_5","bio_8","bio_9","bio_12","bio_15","bio_19")]]#according each sp; HalyoHaly
env_stack = crop(vars_sp, ext(-15,150,20,80))

# Calcular mitjanes
mean_vals <- global(env_stack, fun = mean, na.rm = TRUE)[,1] %>% as.numeric() %>% as.list()
names(mean_vals) <- names(env_stack)

# Variables
vars <- names(env_stack)
response_list <- list()

# Bucle per fer corbes resposta
for (var in vars) {
  var_range <- terra::minmax(env_stack[[var]])
  var_seq <- seq(var_range[1], var_range[2], length.out = 100)
  
  # Data frame amb totes les altres variables al seu valor mitjà
  data_vals <- as.data.frame(matrix(rep(unlist(mean_vals), each = 100), nrow = 100, byrow = FALSE))
  names(data_vals) <- names(mean_vals)
  data_vals[[var]] <- var_seq
  
  # Prediccions amb cada model (escala logística)
  all_preds <- sapply(me_model@models, function(mod) {
    predict(mod, data_vals, args = c("outputformat=logistic"))
  })
  
  # Calcular mitjana i sd
  pred_mean <- rowMeans(all_preds)
  pred_sd   <- apply(all_preds, 1, sd)
  pred_min  <- apply(all_preds, 1, min)
  pred_max  <- apply(all_preds, 1, max)
  
  # Estandarditzar a [0,1]
  pred_mean <- (pred_mean - min(pred_mean)) / (max(pred_mean) - min(pred_mean))
  pred_sd   <- pred_sd / (max(pred_mean) - min(pred_mean))  # SD en proporció del rang
  
  response_list[[var]] <- data.frame(
    variable = var,
    var_value = var_seq,
    suitability = pred_mean,
    ymin = pmax(pred_mean - pred_sd, 0),
    ymax = pmin(pred_mean + pred_sd, 1)
  )
}

# Combinar resultats
response_df <- bind_rows(response_list)

# WorldClim friendly names
pretty_names <- c(
  bio_1 = "b1: Annual Mean Temp. (ºC)",
  bio_2 = "b2: Mean Diurnal Range (ºC)",
  bio_3 = "b3: Isothermality",
  bio_4 = "b4: Temp. Seasonality (ºC)",
  bio_5 = "b5. Max Temp. of Warmest mth (ºC)",
  bio_6 = "b6: Min Temp. of Coldest mth (ºC)",
  bio_7 = "b7: Temp. Annual Range (ºC)",
  bio_8 = "b8: Mean Temp. of Wettest qt. (ºC)",
  bio_9 = "b9: Mean Temp. of Driest qt. (ºC)",
  bio_10 = "b10: Mean Temp. of Warmest qt. (ºC)",
  bio_11 = "b11: Mean Temp. of Coldest qt. (ºC)",
  bio_12 = "b12: Annual Prep. (mm)",
  bio_13 = "b13: Prep. of Wettest mth (mm)",
  bio_14 = "b14: Prep. of Driest mth (mm)",
  bio_15 = "b15: Prep. Seasonality (%)",
  bio_16 = "b16: Prep. of Wettest qt. (mm)",
  bio_17 = "b17: Prep. of Driest qt. (mm)",
  bio_18 = "b18: Prep. of Warmest qt. (mm)",
  bio_19 = "b19: Prep. of Coldest qt. (mm)"
)
response_df$variable <- pretty_names[response_df$variable]

#Ordre variables
response_df$var_id <- stringr::str_extract(response_df$variable, "b[0-9]+")
response_df$var_id <- factor(response_df$var_id,
                             levels = paste0("b", 1:19))

#Apanyus xlim
response_df <- response_df %>%
  mutate(var_value = ifelse(var_id == "b4",var_value/100,var_value)) %>% 
  mutate(var_value = ifelse(var_id == "b12",pmin(var_value, 5000),var_value)) %>% 
  mutate(var_value = ifelse(var_id == "b18",pmin(var_value, 250),var_value)) %>% 
  mutate(var_value = ifelse(var_id == "b19",pmin(var_value, 250),var_value)) 
  

# Plot
ggplot(response_df, aes(x = var_value, y = suitability)) +
  geom_ribbon(aes(ymin = ymin, ymax = ymax), fill = "grey70", alpha = 0.4) +
  geom_line(color = "darkred", size = 1) +
  facet_wrap(~ var_id,scales = "free_x",ncol = 4,
             labeller = as_labeller(setNames(response_df$variable, response_df$var_id))) +
  labs(x = "", y = "Suitability") +
  theme_minimal(base_size = 13) +
  theme(strip.text = element_text(face = "bold"))




### 3. Habitat map ####

#### Cydalima ####
buxus_plgn <- st_read("dades/GBIF/Buxus_sempervirens_shp/Buxus_sempervirens_plg.shp")

countries <- c("Albania", "Andorra", "Austria", "Belarus", "Belgium", "Bosnia and Herz.","Bulgaria", 
               "Croatia", "Cyprus", "Czechia", "Denmark", "Estonia", "Finland", "France", "Germany", 
               "Greece", "Hungary", "Ireland", "Italy", "Kosovo","Latvia", "Liechtenstein", 
               "Lithuania", "Luxembourg", "North Macedonia", "Malta", "Moldova", "Monaco", "Montenegro", 
               "Netherlands", "Norway", "Poland", "Portugal", "Romania", "San Marino", "Serbia", 
               "Slovakia", "Slovenia", "Spain", "Sweden", "Switzerland", "Ukraine", "United Kingdom")

# Base geogràfica
world <- ne_countries(scale = "medium", returnclass = "sf")
europe <- world %>% filter(name %in% countries)

# Extensió de treball
bbox <- st_bbox(c(xmin = -15, xmax = 45,ymin = 35, ymax = 70),crs = st_crs(world))
sea_bg <- st_as_sfc(bbox)

# Assegurar mateix CRS
buxus_plgn <- st_transform(buxus_plgn, st_crs(world))

#Retallar
bbox_sf <- st_as_sfc(europe)
buxus_plgn_eu <- st_intersection(st_make_valid(buxus_plgn),bbox_sf)

# Plot
ggplot() +
  geom_sf(data = sea_bg,fill = "azure3",color = NA) +
  geom_sf(data = europe,fill = "white",color = NA) +
  geom_sf(data = buxus_plgn_eu,fill = "#207672",color = NA) +
  geom_sf(data = europe,fill = NA,color = "black",linewidth = 0.4) +
  coord_sf(xlim = c(-15, 45),ylim = c(35, 70),expand = FALSE) +
  theme_void()




#### Halyomorpha ####

corine <- rast("dades/InputData/CORINE/CorineEdited.tif")
valors_favorables <- c(16, 21, 22, 23, 24, 25, 29)

# Raster binari (1 = favorable)
halys_habitat <- corine %in% valors_favorables
# Reduir resolució per fer el plot més lleuger
halys_habitat <- aggregate(halys_habitat, fact = 5, fun = max)

#Only Europe
countries <- c("Albania", "Andorra", "Austria", "Belarus", "Belgium", "Bosnia and Herz.","Bulgaria", 
               "Croatia", "Cyprus", "Czechia", "Denmark", "Estonia", "Finland", "France", "Germany", 
               "Greece", "Hungary", "Ireland", "Italy", "Kosovo","Latvia", "Liechtenstein", 
               "Lithuania", "Luxembourg", "North Macedonia", "Malta", "Moldova", "Monaco", "Montenegro", 
               "Netherlands", "Norway", "Poland", "Portugal", "Romania", "San Marino", "Serbia", 
               "Slovakia", "Slovenia", "Spain", "Sweden", "Switzerland", "Ukraine", "United Kingdom")

world <- ne_countries(scale = "medium", returnclass = "sf")
europe <- world %>%filter(name %in% countries)
europe_vect <- vect(st_transform(europe, crs(halys_habitat)))

halys_habitat <- crop(halys_habitat, europe_vect)
halys_habitat <- mask(halys_habitat, europe_vect)


# Raster -> data.frame
halys_df <- as.data.frame(halys_habitat,xy = TRUE,na.rm = TRUE)
colnames(halys_df)[3] <- "habitat"
halys_df <- halys_df %>%filter(habitat == 1)

# Fons marí
bbox <- st_bbox(c(xmin = -15,xmax = 45,ymin = 35,ymax = 70),crs = st_crs(world))
sea_bg <- st_as_sfc(bbox)

# Plot
ggplot() +
  geom_sf(data = sea_bg,fill = "azure3",color = NA) +
  geom_sf(data = europe,fill = "white",color = NA) +
  geom_raster(data = halys_df,aes(x = x, y = y),fill = "#207672") +
  geom_sf(data = europe,fill = NA,color = "black",linewidth = 0.4) +
  coord_sf(xlim = c(-15, 45),ylim = c(35, 70),expand = FALSE) +
  theme_void()





### 4. Binomial plot ####
##atemp_df
atemp_df <- read.csv(paste0("dades/ModelData/modeldataatemp_",isp.v2,".csv"),stringsAsFactor=F)
atemp_df = filter(atemp_df, country!=FirstCountry)
atemp_df = atemp_df%>%
  rename(mgmtUSD=MGMT_Raw_cost_estimate_2017_USD_exchange_rate,
         mgmtPPP=MGMT_Raw_cost_estimate_2017_USD_PPP,
         mgmtUSD_peryear=MGMT_Cost_estimate_per_year_2017_USD_exchange_rate,
         mgmtPPP_peryear=MGMT_Cost_estimate_per_year_2017_USD_PPP,
         prevUSD=PREV_Raw_cost_estimate_2017_USD_exchange_rate,
         prevPPP=PREV_Raw_cost_estimate_2017_USD_PPP,
         prevUSD_peryear=PREV_Cost_estimate_per_year_2017_USD_exchange_rate,
         prevPPP_peryear=PREV_Cost_estimate_per_year_2017_USD_PPP,
         mgmtUSD_log=MGMT_Raw_cost_estimate_2017_USD_exchange_rate_log,     
         mgmtPPP_log=MGMT_Raw_cost_estimate_2017_USD_PPP_log,               
         mgmtUSD_peryear_log=MGMT_Cost_estimate_per_year_2017_USD_exchange_rate_log,
         mgmtPPP_peryear_log=MGMT_Cost_estimate_per_year_2017_USD_PPP_log,          
         prevUSD_log=PREV_Raw_cost_estimate_2017_USD_exchange_rate_log,     
         prevPPP_log=PREV_Raw_cost_estimate_2017_USD_PPP_log,               
         prevUSD_peryear_log=PREV_Cost_estimate_per_year_2017_USD_exchange_rate_log,
         prevPPP_peryear_log=PREV_Cost_estimate_per_year_2017_USD_PPP_log)
atemp_scaled <- atemp_df
atemp_scaled[,c(4:ncol(atemp_scaled))] <- scale(atemp_df[,c(4:ncol(atemp_scaled))])


#Encara que l'analisi és sobre data_df, el plot es fa sobre atemp!!!
#Data
data_df <- read.csv(paste0("dades/ModelData/modeldataclean_",isp.v2,".csv"),stringsAsFactor=F)
data_df = filter(data_df, country!=FirstCountry)
data_df = data_df%>%
  rename(mgmtUSD=MGMT_Raw_cost_estimate_2017_USD_exchange_rate,
         mgmtPPP=MGMT_Raw_cost_estimate_2017_USD_PPP,
         mgmtUSD_peryear=MGMT_Cost_estimate_per_year_2017_USD_exchange_rate,
         mgmtPPP_peryear=MGMT_Cost_estimate_per_year_2017_USD_PPP,
         prevUSD=PREV_Raw_cost_estimate_2017_USD_exchange_rate,
         prevPPP=PREV_Raw_cost_estimate_2017_USD_PPP,
         prevUSD_peryear=PREV_Cost_estimate_per_year_2017_USD_exchange_rate,
         prevPPP_peryear=PREV_Cost_estimate_per_year_2017_USD_PPP,
         mgmtUSD_log=MGMT_Raw_cost_estimate_2017_USD_exchange_rate_log,     
         mgmtPPP_log=MGMT_Raw_cost_estimate_2017_USD_PPP_log,               
         mgmtUSD_peryear_log=MGMT_Cost_estimate_per_year_2017_USD_exchange_rate_log,
         mgmtPPP_peryear_log=MGMT_Cost_estimate_per_year_2017_USD_PPP_log,          
         prevUSD_log=PREV_Raw_cost_estimate_2017_USD_exchange_rate_log,     
         prevPPP_log=PREV_Raw_cost_estimate_2017_USD_PPP_log,               
         prevUSD_peryear_log=PREV_Cost_estimate_per_year_2017_USD_exchange_rate_log,
         prevPPP_peryear_log=PREV_Cost_estimate_per_year_2017_USD_PPP_log)#Reescale
data_df_scaled <- data_df
data_df_scaled[,c(4:6,8:ncol(data_df_scaled))] <- scale(data_df[,c(4:6,8:ncol(data_df_scaled))])
#Apanyu, doblar representació de 1
df_replicated <- data_df_scaled %>%
  dplyr::filter(presence == 1) %>%
  slice(rep(1:n(), each = 5))
df_final <- bind_rows(data_df_scaled, df_replicated)


#Variables
variables <- c("SDMarea_th5_log", "min_dist_binomial", "SharedKm_paired_log", "PopDensity_log", "gdp",
               "import_paired_log","AirTourism_paired_log", 
               "prevUSD_log","Survey_log")
sig_var = c("min_dist_binomial","import_paired_log","prevUSD_log")#Vespa
sig_var = c("min_dist_binomial","SDMarea_th5_log","SharedKm_paired_log","gdp")#Cydalima
sig_var = c("min_dist_binomial","import_paired_log","AirTourism_paired_log")#HHalys

#Plot
plots <- lapply(variables, function(var) {
  ggplot(df_final, aes_string(x = var, y = "presence")) + #per VesVel atemp_scaled
    geom_point(alpha = 1, size = 3) + #alpha 0.5
    geom_smooth(method = "glm", method.args = list(family = "binomial"),
                level = 0.95, size = 2, color = ifelse(var %in% sig_var, "coral3","#207672")) +
    labs(x = var) +  # Eliminar l'etiqueta de l'eix de les y
    ylab(NULL) +     # No mostrar etiqueta de l'eix y
    scale_y_continuous(breaks = c(0, 1)) +  # Fixar els valors de l'eix y
    theme_minimal() +
    theme(
      axis.text.y = element_text(size = 15),  # Augmentar la mida del text de l'eix y
      axis.text.x = element_text(size = 15),  # Augmentar la mida del text de l'eix x
      panel.border = element_rect(color = "black", fill = NA)  # Afegir un requadre al voltant del plot
    )
})

#Grid
grid.arrange(grobs = plots, ncol = 5)




### 5. AIC importance ####
#Data contribution
load(file=paste0("outputs/models/AIC_Importance_",isp.v2,".RData"))
kk <- as.data.frame(kk)

#Edit df
kk2 <- kk %>%
  dplyr::select(parm, w.plus, w.minus) %>%
  rename(A.w.plus = w.plus, B.w.minus = w.minus) %>%  # Renombrar les columnes
  pivot_longer(cols = c(A.w.plus, B.w.minus), names_to = "ref", values_to = "val") %>%
  rename(var = parm)

kk2$val = as.numeric(kk2$val)
#kk2$val[kk2$ref=="w.minus"] = kk2$val[kk2$ref=="w.minus"] * -1
kk2$var <- unlist(kk2$var);kk2$var <- as.factor(kk2$var)

#Afegir sampling
kk2 = kk2 %>%
  add_row(var = "sampling", ref = "A.w.plus", val = 0.5)%>%
  add_row(var = "sampling", ref = "B.w.minus", val = 0.5)

#as.dataframe
kk2 <- as.data.frame(kk2)

#Noms ordenats
kk2$var <- recode(kk2$var,
                  "min_dist_binomial1" = "b.min_dist",
                  "SDMarea_th5_log" = "a.SDMarea_th5_log",
                  "mgmtUSD_log" = "h.mgmtUSD_log",
                  "prevUSD_log" = "i.prevUSD_log",
                  "PopDensity_log" = "d.PopDensity_log",
                  "gdp" = "e.GDP",
                  "AirTourism_paired_log" = "f.IntTourists_log",
                  "SharedKm_paired_log" = "c.SharedKm_paired_log",
                  "import_paired_log" = "g.TotalImports_log",
                  "sampling" = "j.sampling")


#Plot
f4 =ggplot(kk2, aes(x = var, y = val, fill = ref)) +
  geom_bar(stat = "identity", position = "dodge", width = 0.7) +
  scale_fill_manual(values = c("#207672", "#ABFADF")) +
  scale_y_continuous(breaks = c(0, 0.5, 1)) +  # Només 0, 0.5 i 1 en l'eix de les y
  labs(y = "AIC rel. imp.", x = NULL) +  # Sense etiqueta a l'eix de les x
  theme_minimal(base_size = 15) +
  theme(
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1, size = 12),  # Etiquetes en vertical
    axis.text.y = element_text(size = 20),
    panel.background = element_rect(fill = "white", colour = "grey10", linewidth = 1.2),
    panel.grid.major.y = element_line(color = "grey"),
    panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(), 
    legend.position = "none")
f4

#ggsave(paste0("C:/Users/Quim/OneDrive - Universitat de Girona/Publicacions/NeobiotaLisbon2024/plots/f4_",isp.v2,".png"), plot = f4, width = 30, height = 6, units = "cm")


#### Radar/spider plot ####
load(file=paste0("outputs/models/AIC_Importance_",isp.v2,".RData"))
kk <- as.data.frame(kk)

kk_radar = kk[,c(2,3)]
kk_radar$w.plus = as.numeric(kk_radar$w.plus); kk_radar$w.minus = as.numeric(kk_radar$w.minus) 
kk_radar = as.data.frame(t(kk_radar))
kk_radar <- rbind(rep(1,9) , rep(0,9) , kk_radar)

# Crear el gràfic
radarchart(kk_radar, 
           axistype = 1, 
           pcol = c("#207672", "coral3"),  # Colors de les línies
           pfcol = c(rgb(32/255, 118/255, 114/255, 0.3), rgb(255/255, 114/255, 86/255, 0.3)),  # Omplir amb transparència
           plwd = 2,  # Amplada de les línies
           cglcol = "grey50",  # Color de la quadrícula
           cglty = 1,  # Tipus de línia de la quadrícula
           axislabcol = "black",  # Color de les etiquetes
           caxislabels = seq(0, 1, 0.2),  # Etiquetes dels eixos
           title = "Radar Plot of w.plus and w.minus")



### 6. Relative importance ####
load(paste0("C:/Users/quimc/OneDrive - udl.cat/UdG/StudyCases/outputs/models/VarPart_Importance_",isp.v2,".RData"))
results$label <- c("1.Distance", "2.ClimateSuit", "3.Habitat", "9.Prevention", "910.Samp.Effort",
                   "7.GDP", "4.PopDens", "6.Tourism", "5.SharedBorder", "8.Trade")

results$label <- c("1.Distance", "2.ClimateSuit", "8.Prevention", "9.Samp.Effort",
                   "6.GDP", "3.PopDens", "5.Tourism", "4.SharedBorder", "7.Trade")


#Bar plot
results_long <- pivot_longer(results, cols = c("independent", "conjoint"), names_to = "type", values_to = "value")

ggplot(results_long, aes(x = label, y = value, fill = type)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = c("independent" = "#C7E9B4", "conjoint" = "#225EA8")) +
  labs(x = "", y = "Contribution to deviance explained (%)", fill = "Type") +
  theme_minimal() +
  #guides(fill = FALSE) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


#Radarchart
# Elimina valors negatius (cap a 0)
results2 <- results %>%
  mutate(
    independent = pmax(0, independent),
    conjoint = pmax(0, conjoint)
  )

# Rescala entre 0 i 1
results2 <- results2 %>%
  mutate(
    independent_rescaled = rescale(independent, to = c(0,1)),
    conjoint_rescaled = rescale(conjoint, to = c(0,1))
  )

# Prepara data frame per radar chart
radar_data <- as.data.frame(rbind(
  rep(1, nrow(results2)),         # màxims (necessari per a fmsb)
  rep(0, nrow(results2)),         # mínims
  results2$conjoint_rescaled,    # primera sèrie
  results2$independent_rescaled  # segona sèrie
))

# Afegeix noms de files i columnes
colnames(radar_data) <- results2$label
rownames(radar_data) <- c("Max", "Min", "Conjoint", "Independent")

# Plot
radarchart(radar_data,
           axistype = 1,
           pcol = c("#C7E9B4", "#225EA8"),
           pfcol = c(rgb(199, 233, 180, maxColorValue = 255, alpha = 127),  # verd clar 50% opacitat
                     rgb(34, 94, 168, maxColorValue = 255, alpha = 127)),   # blau 50% opacitat
           plwd = 2,
           cglcol = "grey", cglty = 1,
           axislabcol = "grey", caxislabels = c("0", "0.25", "0.5", "0.75", "1"), cglwd = 0.8,
           vlcex = 0.9,
           title = "Relative contribution (rescaled)"
)
legend("topright", legend = c("Conjoint", "Independent"),
       col = c("blue", "orange"), lty = 1, lwd = 2, bty = "n")



### 7. GLMM forest plot ####

df = read_excel("outputs/models/glmm_outputs.xlsx")
df= df[,c(1:6)]
#df[c("Estimate","Std.Error","zvalue","pvalue")] <- sapply(df[c("Estimate","Std.Error","zvalue","pvalue")],as.numeric)

df_plot <- df %>%
  mutate(ci_low  = Estimate - 1.96 * Std.Error,
    ci_high = Estimate + 1.96 * Std.Error,
    signif  = pvalue < 0.05,
    direction = ifelse(Estimate >= 0,"Facilitates invasion","Slows invasion")) %>%
  filter(Variable != "(Intercept)") %>% 
  mutate(Variable = dplyr::recode(Variable, #!!! fer canvis de noms
                                  min_dist_binomial1 = "N. Distance",
                                  SDMarea_th5_log  = "N. Climatic suitability",
                                  PRE_mgmt_log  = "M. Pre-Invasion",
                                  POST_mgmt_log  = "M. Post-Invasion",
                                  Survey_log      = "Sampling effort",
                                  gdp   = "A. GDP",
                                  PopDensity_log  = "A. Population density",
                                  AirTourism_paired_log = "A. Tourism",
                                  SharedKm_paired_log = "A. Shared border",
                                  import_paired_log = "A. Trade",
                                  b2004_direct_log = "Historical IAS",
                                  Habitat_log = "N. Habitat"))

#Order variables
df_plot <- df_plot %>%
  group_by(Species) %>%
  mutate(Variable = fct_reorder(Variable, Estimate)) %>%
  ungroup()

df_plot$Variable <- factor(df_plot$Variable,
                           levels = c("N. Distance","N. Climatic suitability","N. Habitat",
                                      "A. Population density","A. Shared border", "A. Tourism","A. GDP","A. Trade",               
                                      "M. Pre-Invasion","M. Post-Invasion", "Sampling effort","Historical IAS"))
df_plot <- df_plot %>%
  mutate(Variable = factor(Variable,levels = rev(sort(unique(Variable)))))

df_plot$Species <- factor(df_plot$Species,
                           levels = c("Vespa velutina","Cydalima perspectalis","Halyomorpha halys"))


#Plot
ggplot(df_plot,aes(x = Estimate,y = Variable,color = direction,alpha = signif)) +
  geom_vline(xintercept = 0,linetype = "dashed",linewidth = 0.4,color = "grey40") +
  geom_segment(aes(x = ci_low, xend = ci_high,yend = Variable),linewidth = 1) +
  geom_point(size = 3) +
  facet_wrap(~Species, ncol = 3) +
  scale_color_manual(values = c("Slows invasion" = "#225EA8","Facilitates invasion" = "#C04F15")) +
  scale_alpha_manual(values = c("TRUE" = 1, "FALSE" = 0.35),guide = "none") +
  labs(x = "Standardized effect size",y = NULL,color = NULL) +
  theme_bw(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank(),
    strip.background = element_blank(),
    strip.text = element_text(face = "italic", size = 11),
    legend.position = "none",
    axis.text.y = element_text(size = 9),
    axis.title.x = element_text(size = 11),
    panel.spacing = unit(1, "lines"))
