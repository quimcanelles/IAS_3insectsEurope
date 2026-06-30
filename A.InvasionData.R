############################-
### A. Data preparation ###


#Library
library(readxl); library(dplyr); library(tidyr)

#Sp
isp = "Vespa velutina"; isp.v2 = "VesVel"
isp = "Cydalima perspectalis"; isp.v2 = "CydPer"
isp = "Halyomorpha halys"; isp.v2 = "HalyoHaly"
# isp = "Dreissena polymorpha"; isp.v2 = "DreiPoly"
# isp = "Ambrosia artemisiifolia"; isp.v2 = "Ambrosia"
# isp = "Procyon lotor"; isp.v2 = "Racoon"
# isp = "Agave americana"; isp.v2 = "Agave"
# isp = "Fallopia baldschuanica"; isp.v2 = "Fallopia"


# Countries
countries <- c("Albania", "Andorra", "Austria", "Belarus", "Belgium", "Bosnia and Herzegovina","Bulgaria", "Croatia", "Cyprus", "Czech Republic", "Denmark", "Estonia", "Finland", 
               "France", "Germany", "Greece", "Hungary", "Iceland", "Ireland", "Italy", "Kosovo","Latvia", "Liechtenstein", "Lithuania", "Luxembourg", "Macedonia", "Malta", "Moldova", "Monaco", 
               "Montenegro", "Netherlands", "Norway", "Poland", "Portugal", "Romania", "Russia", "San Marino", "Serbia", "Slovakia", "Slovenia", "Spain", 
               "Sweden", "Switzerland", "Ukraine", "United Kingdom")


### 0. LOAD DATA ####

#FirstRecords
#FirstRecords <- read_excel("dades/InputData/IAS/GlobalAlienSpeciesFirstRecordDatabase_v3.1_freedata.xlsx", sheet = "FirstRecords")
FirstRecords <- read_excel("dades/InputData/IAS/FirstRecord_QC.xlsx")
FirstRecords$Region[FirstRecords$Region=="Czechia"]="Czech Republic"
FirstRecords = filter(FirstRecords, TaxonName==isp)

#Country distance (km) Brian
geocountry_df <- read_excel("dades/InputData/EU_dist_roads.xlsx")
geocountry_df$Country_A[geocountry_df$Country_A=="Czechia"]="Czech Republic"; geocountry_df$Country_B[geocountry_df$Country_B=="Czechia"]="Czech Republic"

# geocountry_df <- geocountry_df %>%
#   mutate(across(c(Country_A, Country_B), ~pmin(., .[match(., c(Country_A, Country_B))]))) %>%
#   distinct(Country_A, Country_B, .keep_all = TRUE)


#WBD
wbd_df <- read.csv("dades/InputData/wbd.csv",stringsAsFactor=F)

wbd_mean_df = wbd_df %>% group_by(country) %>%
  summarise(gdp_mean = mean(gdp, na.rm=T),
            TotalImports_mean = mean(TotalImports, na.rm=T),
            PopDensity_mean = mean(PopDensity, na.rm=T),
            TerrProtArea_percent_mean = mean(TerrProtArea_percent, na.rm=T),
            SurfaceArea_mean = mean(SurfaceArea, na.rm=T),
            IntTourists_mean = mean(IntTourists, na.rm=T),
            LandBorders_km_mean = mean(LandBorders_km, na.rm=T),
            No.LandNeighbours_mean = mean(No.LandNeighbours, na.rm=T))


#Tourism data
tourism_df <- read.csv("dades/InputData/tourism_data.csv",stringsAsFactor=F)
tourism_df$country[tourism_df$country=="Czechia"]="Czech Republic"

tourism_mean_df = tourism_df %>%
  group_by(country) %>%
  summarise(tourism_eurostats_AnualMean = mean(total_values, na.rm = TRUE))

tourismpaired_df = read.csv("dades/InputData/passengers_paired.csv",stringsAsFactor=F)


#Paired trade
trade_df <- read.csv("dades/InputData/trade.csv",stringsAsFactor=F)

trade_mean_df = trade_df %>%
  group_by(reporter_iso) %>%
  summarise(imports_AnualMean=mean(total_imports, na.rm=T),exports_AnualMean=mean(total_exports, na.rm=T))
colnames(trade_mean_df)[1] = "country"

trade_yearlytotal_df = trade_df %>%
  group_by(reporter_iso, year) %>%
  summarise(imports_YearlyTotal=sum(total_imports, na.rm=T),exports_AnualMean=sum(total_exports, na.rm=T))
colnames(trade_yearlytotal_df)[1] = "country"


#Sampling effort #coming from Dowson 2017
Survey <- read_excel("dades/InputData/Dawson_etal_multitaxon_NEE.xlsx")
Survey$TDWG_name[Survey$TDWG_name=="Czech_Republic"]="Czech Republic"
Survey$TDWG_name[Survey$TDWG_name=="Bosnia-Herzegovina"]="Bosnia and Herzegovina"
Survey$TDWG_name[Survey$TDWG_name=="San_Marino"]="San Marino"
Survey$TDWG_name[Survey$TDWG_name=="East_European_Russia"]="Russia"
Survey$TDWG_name[Survey$TDWG_name=="Great_Britain"]="United Kingdom"

Survey[, c(24:28)] <- lapply(Survey[, c(24:28)], as.numeric)
Survey$Survey <- rowMeans(Survey[, c(24,26,27, 28)], na.rm = TRUE)
Survey$SurveyVert <- rowMeans(Survey[, c(26,27, 28)], na.rm = TRUE)
Survey2 <- as.data.frame(Survey)

# Terrestrial Passengers
passengers_df <- read_excel("dades/InputData/ERF_European_Road_Statistics_2010-46.xlsx")

# Management
invacost_df <- read.csv("dades/InputData/Invacost/InvaCost_edited.csv",stringsAsFactor=F)
invacost_df = rename(invacost_df, country = Official_country)
invacost_df$country[invacost_df$country=="Czechia"]="Czech Republic"

# invacost_df <- read.csv("dades/InputData/Invacost/mgmtSonigo.csv",stringsAsFactor=F) #Management based on Sonigo
# invacost_df$country[invacost_df$country=="Czechia"]="Czech Republic"


# Distances of observations
dist_df <- read.csv(paste0("dades/InputData/DistObs_",isp.v2,".csv"),stringsAsFactor=F)
DispCapability = read_excel("dades/InputData/DispersalCapability.xlsx")

# SDM
sdm_df <- read.csv(paste0("dades/InputData/SDM/SDMcountry_",isp.v2,".csv"),stringsAsFactor=F)
sdm_df$country[sdm_df$country=="Czechia"]="Czech Republic"
sdm_df$country[sdm_df$country=="Republic of Serbia"]="Serbia"

#Habitat suitability
Cyd_hab = read.csv2("dades/InputData/BuxusFreq.csv", header = T, sep = ","); Cyd_hab$admin[Cyd_hab$admin=="Czechia"]="Czech Republic"; colnames(Cyd_hab)=c("country","Habitat")
Haly_hab = read.csv2("dades/InputData/CORINE/HabSuit_HalyoHaly.csv", header=T, sep=","); Haly_hab$admin[Haly_hab$admin=="Czechia"]="Czech Republic"; colnames(Haly_hab)=c("country","Habitat")

# Historical invasions
common_sp = read.csv2("dades/InputData/IAS/common_sp.csv", header = T, sep = ","); common_sp$Country_A[common_sp$Country_A=="Czechia"]="Czech Republic"; common_sp$Country_B[common_sp$Country_B=="Czechia"]="Czech Republic"
directed_sp = read.csv2("dades/InputData/IAS/directed_sp.csv", header = T, sep = ","); directed_sp$Country_A[directed_sp$Country_A=="Czechia"]="Czech Republic"; directed_sp$Country_B[directed_sp$Country_B=="Czechia"]="Czech Republic"



### 1. InvHist ####

#
FirstRecords2 = filter(FirstRecords, Region %in% countries & TaxonName==isp)
FirstRecords2$FirstRecord = as.numeric(FirstRecords2$FirstRecord)

#
years <- seq(min(na.omit(FirstRecords2$FirstRecord)), max(na.omit(FirstRecords2$FirstRecord)))
InvHist <- expand.grid(country = countries, year = seq(min(na.omit(FirstRecords2$FirstRecord)), max(na.omit(FirstRecords2$FirstRecord)))) 
InvHist$presence <- 0
for (i in 1:nrow(InvHist)) {
  if (InvHist$year[i] %in% FirstRecords2$FirstRecord[FirstRecords2$Region == InvHist$country[i]]) {
    InvHist$presence[i] <- 1
  }
}

country_presence <- unique(InvHist$country[InvHist$presence == 1])
for (co in country_presence) {
  any_min <- min(InvHist$year[InvHist$country == co & InvHist$presence == 1])
  InvHist <- InvHist[!(InvHist$country == co & InvHist$year > any_min), ]
}

InvHist <- InvHist %>% filter(!(year == min(years) & presence == 0))




### 2. Co-variables ####

#Variables: minima distancia[de paisos amb presence==1 el mateix any o anteriors], suma shared border [de paisos amb presence==1 el mateix any o anteriors]; 
#            suma de trade [de paisos amb presence==1 el mateix any o anteriors]; TotalImport[any]; gdp[any]
#            surfacearea[any]; popdensity[any]; protarea[any]; survey; 
#            max SDM[any?]; management[any]

#Variables reals: dist?; TotalImport[any]; gdp[any]; surfacearea[any]; popdensity[any]; survey; max SDM[any?]; management[any]


## Distance
InvHist2 = left_join(InvHist, dist_df[, -which(names(dist_df) %in% "presence")], by=c("country","year"))
InvHist2$min_dist = ifelse(InvHist2$min_dist==Inf, InvHist2$min_dist_FirstRecord, InvHist2$min_dist)
InvHist2$min_dist2 = ifelse(is.na(InvHist2$min_dist_FirstRecord),  InvHist2$min_dist, InvHist2$min_dist_FirstRecord)

DispCap = DispCapability$FunctionalDistance[DispCapability$TaxonName==isp]*1000
InvHist2$min_dist_binomial = ifelse(InvHist2$min_dist<DispCap, 1, 0)


## SDM
InvHist3 = left_join(InvHist2, sdm_df, by=c("country"))%>%
  mutate(SDMmax = ifelse(SDMmax == -Inf, NA, SDMmax))

## Management PRE
InvHist4 <- left_join(InvHist3,
  invacost_df %>% select(country, PRE_Raw_cost_estimate_2017_USD_exchange_rate),
  by = "country") %>% 
  replace_na(list(PRE_Raw_cost_estimate_2017_USD_exchange_rate = 0)) %>% 
  rename(PRE_mgmt = PRE_Raw_cost_estimate_2017_USD_exchange_rate)

## Sampling effort
Survey2$country = Survey2$TDWG_name
InvHist5 = left_join(InvHist4, Survey2[,c("country","Survey")], by=c("country"))%>%
  mutate(Survey = ifelse(Survey == "NaN", NA, Survey))

## WBD
InvHist6 <- left_join(InvHist5, wbd_df[, c(2:11)], by = c("country","year")) %>%
  mutate_all(~ifelse(. == "NaN", NA, .))

#Tourism Eurostats
tourism_df$tourism_eurostats = tourism_df$total_values
InvHist7 <- left_join(InvHist6, tourism_df[, c("country","year","tourism_eurostats")], by = c("country","year"))
InvHist7 <- left_join(InvHist7, tourism_mean_df[, c("country","tourism_eurostats_AnualMean")], by = c("country"))

## Paired variables: Tourism, Geocountry, Trade, Invasion history, Post-management
InvHist7$AirTourism_paired=NA
InvHist7$SharedKm_paired=NA
InvHist7$nRoads_paired=NA
InvHist7$import_paired=NA
InvHist7$export_paired=NA
InvHist7$b2004_common=NA
InvHist7$b2004_direct=NA
InvHist7$POST_mgmt=NA
  
for (i in seq_len(nrow(InvHist))) {
  year_i <- InvHist$year[i]
  country_i <- InvHist$country[i]

  kk <- InvHist$country[InvHist$presence == 1 & InvHist$year < year_i]
  
  InvHist7$AirTourism_paired[i] <- sum(na.omit(tourismpaired_df$air_passengers[tourismpaired_df$CountryA == country_i & tourismpaired_df$CountryB %in% kk]))
  InvHist7$SharedKm_paired[i] <- sum(na.omit(geocountry_df$Shared_km[geocountry_df$Country_A == country_i & geocountry_df$Country_B %in% kk]))
  InvHist7$nRoads_paired[i] <- sum(na.omit(geocountry_df$nRoads[geocountry_df$Country_A == country_i & geocountry_df$Country_B %in% kk]))
  InvHist7$import_paired[i] <- sum(na.omit(trade_df$total_imports[trade_df$reporter_iso == country_i & trade_df$partner_iso %in% kk]))
  InvHist7$export_paired[i] <- sum(na.omit(trade_df$total_exports[trade_df$reporter_iso == country_i & trade_df$partner_iso %in% kk]))
  InvHist7$b2004_common[i] <- sum(na.omit(common_sp$shared_IAS[common_sp$Country_A == country_i & common_sp$Country_B %in% kk]))
  InvHist7$b2004_direct[i] <- sum(na.omit(directed_sp$n_directed[common_sp$Country_A == country_i & common_sp$Country_B %in% kk]))
  InvHist7$POST_mgmt[i] <- sum(na.omit(invacost_df$POST_Raw_cost_estimate_2017_USD_exchange_rate[invacost_df$country %in% kk]))/length(kk) #Mean of emiting countries
}

InvHist8 <- left_join(InvHist7, trade_yearlytotal_df, by = c("country","year"))  

## Habitat  
InvHist9 = left_join(InvHist8, Cyd_hab, by=c("country")); InvHist9$Habitat[is.na(InvHist9$Habitat)]=0
InvHist9 = left_join(InvHist8, Haly_hab, by=c("country")); InvHist9$Habitat[is.na(InvHist9$Habitat)]=0
InvHist9 = InvHist8; InvHist9$Habitat = 0





#Save
write.csv(InvHist9, file = paste0("dades/ModelData/modeldata_",isp.v2,".csv"), row.names = FALSE)







### 3. Problematic countries, years and variables ####
#load
data_df <- read.csv(paste0("dades/ModelData/modeldata_",isp.v2,".csv"),stringsAsFactor=F)


#MinDist
data_df %>%  filter(is.na(min_dist)) %>% dplyr::select(country, year)
##!!Macedonia out

#SDM
data_df %>%  filter(is.na(SDMmax)) %>% dplyr::select(country, year)
##!! Macedonia, Monaco, Cyprus out

print(paste(nlevels(factor(data_df %>% filter(is.na(SDMmax)) %>% pull(country))), "of", length(unique(data_df$country))))
print(paste(nlevels(factor(data_df %>% filter(SDMarea_th5==0) %>% pull(country))), "of", length(unique(data_df$country))))
print(paste(nlevels(factor(data_df %>% filter(SDMarea_th25==0) %>% pull(country))), "of", length(unique(data_df$country))))
print(paste(nlevels(factor(data_df %>% filter(SDMarea_th50==0) %>% pull(country))), "of", length(unique(data_df$country))))
print(paste(nlevels(factor(data_df %>% filter(SDMarea_th75==0) %>% pull(country))), "of", length(unique(data_df$country))))
##!!Usar SDMMax o SDMth5

#Habitat
data_df %>%  filter(is.na(Habitat)) %>% dplyr::select(country, year)


#Management
unique(data_df %>%  filter(MGMT_Raw_cost_estimate_2017_USD_exchange_rate==0) %>% dplyr::select(country))
unique(data_df %>%  filter(MGMT_Raw_cost_estimate_2017_USD_PPP==0) %>% dplyr::select(country))
unique(data_df %>%  filter(MGMT_Cost_estimate_per_year_2017_USD_exchange_rate==0) %>% dplyr::select(country))
unique(data_df %>%  filter(MGMT_Cost_estimate_per_year_2017_USD_PPP==0) %>% dplyr::select(country))
##!!Usar _exchange_rate en comptes de PPP
##!! total i per_year son igual de funcionals
unique(data_df %>%  filter(PREV_Raw_cost_estimate_2017_USD_exchange_rate==0) %>% dplyr::select(country))
unique(data_df %>%  filter(PREV_Cost_estimate_per_year_2017_USD_exchange_rate==0) %>% dplyr::select(country))
##!!PREV té menys registres que MGMT, però també és interessant analitzar-lo

#Survey
unique(data_df %>%  filter(is.na(Survey)) %>% dplyr::select(country))
unique(data_df %>%  filter(is.na(Survey)) %>% dplyr::select(country))
##!!Cyprus and Monaco out

#WBD
unique(data_df %>%  filter(is.na(gdp)) %>% dplyr::select(country, year))
##!!Kosovo, Liechenstein and San Marino out
##!!Only data to 2022. Think what to do with 2023 and 2024 (probably same or similar to 2022)
data_df %>%  filter(is.na(PopDensity)) %>% dplyr::select(country, year)
##!!Kosovo out. 
##!!Only data to 2021. Copy info for 2022:2024
data_df %>%  filter(is.na(TerrProtArea_percent)) %>% dplyr::select(country, year)
unique(data_df %>%  filter(TerrProtArea_percent>1) %>% dplyr::select(country))
##Many problems. Remove info or opperate with the max value accross years.
data_df %>%  filter(is.na(SurfaceArea)) %>% dplyr::select(country, year)
##!!Kosovo out. 
##!!Only data to 2021. Copy info for 2022:2024
data_df %>%  filter(is.na(LandBorders_km)) %>% dplyr::select(country, year)
##!!Macedonia out. 
##!!Only data to 2023. Copy info for 2024
data_df %>%  filter(is.na(No.LandNeighbours)) %>% dplyr::select(country, year)
##!!Macedonia out. 
##!!Only data to 2023. Copy info for 2024


#Comparison Imports
data_df %>%  filter(is.na(TotalImports)) %>% dplyr::select(country, year)
##!!Missing Andorra; Kosovo, Liechestein, Monaco, San Marino out
##!!!Only data to 2022
data_df %>%  filter(is.na(imports_YearlyTotal)) %>% dplyr::select(country, year)
##!!Kosovo, Liechestein, Monaco, Cyprus, out
##!!!Only data to 2020
plot(data_df$imports_YearlyTotal, data_df$TotalImports, pch=19)
#
data_df %>%  filter(is.na(import_paired)) %>% dplyr::select(country, year)
hist(data_df$import_paired, breaks=100)
hist(data_df$import_paired[data_df$presence==1], breaks=100)
##!!Use import_paired or Total Imports


#Comparison Tourism
data_df %>%  filter(is.na(IntTourists)) %>% dplyr::select(country, year)
##!!Kosovo, Slovakia, Greece
##!!!Only data to 2020
data_df %>%  filter(is.na(tourism_eurostats)) %>% dplyr::select(country, year)
##!!Many missings
data_df %>%  filter(is.na(AirTourism_paired)) %>% dplyr::select(country, year)
##!!Use AirTourism_paired or IntTourists and copy 2019 to missing years



### Arrange table

#Incomplete countries out
data_df2 = data_df %>% filter(!(country %in% c("Cyprus", "Monaco", "Macedonia", "Kosovo", "San Marino", "Liechtenstein")))

#Completing NA values
extrapolate_missing_values <- function(df, column_name) {
  df <- df %>%
    group_by(country) %>%
    group_modify(~ {
      # Filtrar només les dades fins a 2019 pel Covid
      historical_data <- .x %>% filter(!(year %in% c(2020, 2021)))
      # Comprovar si hi ha prou dades per ajustar el model
      if (sum(!is.na(historical_data[[column_name]])) > 1) {
        # Ajustar el model lineal amb les dades fins a 2019
        mod <- lm(as.formula(paste(column_name, "~ year")), data = historical_data, na.action = na.exclude)
        
        # Predir els valors per als anys que falten en tot .x
        .x %>%
          mutate(!!sym(column_name) := ifelse(is.na(!!sym(column_name)), predict(mod, newdata = .x), !!sym(column_name)))
      } else {
        .x
      }
    }) %>%
    ungroup()
  
  return(df)
}


# Aplicar la funció
data_df2 <- extrapolate_missing_values(data_df2, "gdp")
data_df2 <- extrapolate_missing_values(data_df2, "PopDensity")
data_df2 <- extrapolate_missing_values(data_df2, "TotalImports")
data_df2 <- extrapolate_missing_values(data_df2, "IntTourists")


#Copiar l'últim valor vàlid
# Funció 
fill_missing_values_with_last_valid <- function(df, column_name) {
  df <- df %>%
    arrange(country, year) %>%  # Ordenar el dataframe per país i any
    group_by(country) %>%
    fill(!!sym(column_name), .direction = "downup") %>%  # Omplir els NA amb l'últim valor vàlid
    ungroup()
  
  return(df)
}

data_df2 <- fill_missing_values_with_last_valid(data_df2, "SurfaceArea")
data_df2 <- fill_missing_values_with_last_valid(data_df2, "LandBorders_km")
data_df2 <- fill_missing_values_with_last_valid(data_df2, "No.LandNeighbours")


#Logaritmes
#data_df2[, 4:ncol(data_df2)] <- lapply(data_df2[, 4:ncol(data_df2)], as.numeric)
data_df2[, paste0(names(data_df2)[4:ncol(data_df2)], "_log")] <- log(data_df2[, 4:ncol(data_df2)] + 1)


#Save
write.csv(data_df2, file = paste0("dades/ModelData/modeldataclean_",isp.v2,".csv"), row.names = FALSE)




### 4. Atemporal df ####
data_df2 <- read.csv(paste0("dades/ModelData/modeldataclean_",isp.v2,".csv"),stringsAsFactor=F)

df = filter(data_df2, presence==1)
df2 = filter(data_df2, year == 2022 & !(country %in% df$country))

# Anual paired values
totals <- data_df2 %>%
  group_by(country) %>%
  summarise(
    total_AirTourism_paired = sum(AirTourism_paired, na.rm = TRUE),
    total_import_paired = sum(import_paired, na.rm = TRUE),
    total_export_paired = sum(export_paired, na.rm = TRUE),
    total_nRoads_paired = max(nRoads_paired, na.rm = TRUE),
    total_SharedKm_paired = max(SharedKm_paired, na.rm = TRUE)
  )

df2 <- df2 %>%
  left_join(totals, by = "country") %>%
  mutate(
    AirTourism_paired = total_AirTourism_paired,
    import_paired = total_import_paired,
    export_paired = total_export_paired,
    total_nRoads_paired = total_nRoads_paired,
    total_SharedKm_paired = total_SharedKm_paired
  ) %>%
  dplyr::select(-total_AirTourism_paired,-total_import_paired, -total_export_paired, -total_nRoads_paired, -total_SharedKm_paired)

#Logaritmes
df3 = df2 %>% dplyr::select(-AirTourism_paired_log, -import_paired_log, -export_paired_log, -nRoads_paired_log, -SharedKm_paired_log)
df3[, paste0(c("AirTourism_paired","import_paired", "export_paired", "nRoads_paired", "SharedKm_paired"),"_log")] <- 
  log(data_df2[, c("AirTourism_paired","import_paired", "export_paired", "nRoads_paired", "SharedKm_paired")] + 1)




#atemp_df
atemp_df = rbind(df, df3)

#save
write.csv(atemp_df, file = paste0("dades/ModelData/modeldataatemp_",isp.v2,".csv"), row.names = FALSE)


