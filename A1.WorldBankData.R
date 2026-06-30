############################-
### A1. World Bank Data ###

library(wbstats); library(readxl); library(eurostat); library(countrycode); library(dplyr); library(tidyr); library(readr)

# Països
alldat_count_list = c("Albania", "Andorra", "Austria", "Belarus", "Belgium", "Bosnia and Herzegovina","Bulgaria", "Croatia", "Cyprus", "Czech Republic", "Denmark", "Estonia", "Finland", 
                      "France", "Germany", "Greece", "Hungary", "Iceland", "Ireland", "Italy", "Kosovo","Latvia", "Liechtenstein","Lithuania", "Luxembourg", "Macedonia", "Malta", "Moldova", "Monaco", 
                      "Montenegro", "Netherlands", "Norway", "Poland", "Portugal", "Romania", "Russia", "San Marino", "Serbia", "Slovakia", "Slovenia", "Spain", 
                      "Sweden", "Switzerland", "Ukraine", "United Kingdom")

# Codi ISO-2 dels països
country_codes <- c("AL", "AD", "AT", "BY", "BE", "BA", "BG", "HR", "CY", "CZ", "DK", "EE", "FI", "FR", "DE", "GR", "HU", "IS", "IE", "IT", "XK", "LV", "LI","LT", "LU", "MK", "MT", "MD", "MC", 
                   "ME", "NL", "NO", "PL", "PT", "RO", "RU", "SM", "RS", "SK", "SI", "ES", "SE", "CH", "UA", "GB")

#Country mapping
country_mapping <- data.frame(country_code = country_codes,country = alldat_count_list,stringsAsFactors = FALSE)



#### 1. Download data from WBD ####
# Variables
variables <- c("NY.GDP.MKTP.CD", "NE.IMP.GNFS.CD","EN.POP.DNST","ER.LND.PTLD.ZS","AG.LND.TOTL.K2","ST.INT.ARVL")
#variables <- c("SP.POP.TOTL", "SP.URB.TOTL.IN.ZS", "AG.SRF.TOTL.K2", "EN.POP.DNST", "ER.LND.PTLD.ZS", "ER.MRN.PTMR.ZS", "AG.LND.TOTL.K2","NY.GDP.MKTP.CD", "NE.EXP.GNFS.CD", "NE.IMP.GNFS.CD", "NE.TRD.GNFS.CD","ST.INT.ARVL")

wb_search("^(?=.*ST.INT.ARVL).*", perl = TRUE)


# Funció per obtenir dades del World Bank
get_wb_data <- function(country, indicator, start = 1990, end = 2023) {
  data <- wb(country = country, indicator = indicator, startdate = start, enddate = end)
  data <- subset(data, select = c(country, date, value))
  names(data) <- c("country", "year", indicator)
  return(data)
}

# Crear un dataframe buit
country_data1 = data.frame(country=alldat_count_list, country_code = country_codes)
country_data <- expand.grid(country_code = country_codes, year = seq(1990, 2023))
country_data = merge(country_data1, country_data, by="country_code", all.x=T, all.y=T)
country_data[variables] <- NA

# Omplir el dataframe amb les dades corresponents
for (var in variables) {
  for (cou in country_codes) {
    data <- get_wb_data(cou, var)
    # Comprovar si s'han obtingut dades vàlides per a cada any
    for (year in unique(data$year)) {
      subset_data <- data[data$year == year, ]
      if (nrow(subset_data) == 0) {
        country_data[country_data$country_code == cou & country_data$year == year, var] <- NA
      } else {
        country_data[country_data$country_code == cou & country_data$year == year, var] <- subset_data[, var]
      }
    }
  }
}
#country_data[country_data == 0] <- NA


#GeoData obtained from wikipedia in December 2023: https://en.wikipedia.org/wiki/List_of_countries_and_territories_by_number_of_land_borders
LandBordersNeighbours <- read_excel("dades/InputData/LandBordersNeighbours.xlsx"); colnames(LandBordersNeighbours)[1]="country"
LandBordersNeighbours$country[LandBordersNeighbours$country=="Czechia"]="Czech Republic"
LandBordersNeighbours$country[LandBordersNeighbours$country=="BosniaandHerzegovina"]="Bosnia and Herzegovina"
LandBordersNeighbours$country[LandBordersNeighbours$country=="SanMarino"]="San Marino"
LandBordersNeighbours$country[LandBordersNeighbours$country=="Kosovo[c]"]="Kosovo"

country_data = left_join(country_data, LandBordersNeighbours[,-c(3,4)], by="country")

#names
colnames(country_data) = c("country_code","country","year","gdp","TotalImports","PopDensity","TerrProtArea_percent","SurfaceArea","IntTourists","LandBorders_km","No.LandNeighbours")


#save
write.csv(country_data, file = "dades/InputData/wbd.csv", row.names = FALSE)




#### 2. Tourism per country and year EUROSTATS ####

# Busca i descarrega dades sobre turisme (paquet eurostats)
tourism_datasets <- search_eurostat("tour") #tourism, etc
t_data = get_eurostat("tour_dem_totot")

# Filtra 
t_filtered <- t_data %>%
  filter(c_dest == "FOR" & unit == "NR") %>%
  mutate(year = as.numeric(format(as.Date(TIME_PERIOD), "%Y"))) %>% # Extraure l'any de TIME_PERIOD
  group_by(geo, year) %>%
  summarise(total_values = sum(values, na.rm = TRUE)) # %>%
  # group_by(geo) %>%
  # summarise(anual_mean = mean(total_values, na.rm = TRUE))

t_filtered <- t_filtered %>%
  mutate(country = countrycode(geo, origin = 'iso2c', destination = 'country.name'))

t_filtered$country[t_filtered$geo=="EL"] = "Greece"
t_filtered$country[t_filtered$geo=="UK"] = "United Kingdom"


write.csv(t_filtered, file = "dades/InputData/tourism_data.csv", row.names = FALSE)



#### 3. Tourism per country and year EUROSTATS (Downloaded from web)####

### Per year
#Load
rail <- read.delim("dades/InputData/Tourism and trade/rail transport/estat_rail_pa_intgong.tsv", sep = "\t", header = TRUE, stringsAsFactors = FALSE)
rail <- rail |> separate(freq.unit.train.partner.geo.TIME_PERIOD, into = c("freq","unit","train","partner","geo"), sep = ",", fill = "right")
names(rail) <- gsub("^X", "", names(rail))

mar <- read.delim("dades/InputData/Tourism and trade/maritime transport/estat_tran_r_mapa_nm.tsv", sep = "\t", header = TRUE, stringsAsFactors = FALSE)
mar <- mar |> separate(freq.tra_meas.unit.geo.TIME_PERIOD, into = c("freq","tra_meas","unit","geo"), sep = ",", fill = "right")
names(mar) <- gsub("^X", "", names(mar))

air <- read.delim("dades/InputData/Tourism and trade/air transport/estat_tran_r_avpa_nm.tsv", sep = "\t", header = TRUE, stringsAsFactors = FALSE)
air <- air |> separate(freq.tra_meas.unit.geo.TIME_PERIOD, into = c("freq","tra_meas","unit","geo"), sep = ",", fill = "right")
names(air) <- gsub("^X", "", names(air))


#Air
air2 <- air %>%
  filter(geo %in% country_codes & tra_meas == "PAS_CRD_ARR") %>%
  pivot_longer(cols = `1993`:`2022`,names_to = "year", values_to = "air_passengers") %>%
  mutate(year = as.numeric(year),
         air_passengers = as.numeric(air_passengers),
         country_code = geo) %>%
  select(country_code, year, air_passengers)

air2 <- air2 %>%
  left_join(country_mapping, by = "country_code") %>%
  select(country_code, country, year, air_passengers)


#Mar
mar2 = mar %>%  
  filter(geo %in% country_codes & tra_meas=="PAS_DEMB") %>%
  pivot_longer(cols = `1997`:`2022`,names_to = "year", values_to = "mar_passengers") %>%
  mutate(year = as.numeric(year),
         mar_passengers = as.numeric(mar_passengers),
         country_code = geo) %>%
  select(country_code, year, mar_passengers)


#Rail  
rail2 = rail %>%  
  filter(geo %in% country_codes & partner=="WORLD") %>%
  pivot_longer(cols = `2004`:`2022`,names_to = "year",values_to = "rail_passengers") %>%
  mutate(year = as.numeric(year),
         rail_passengers = as.numeric(rail_passengers),
         country_code = geo) %>%
  select(country_code, year, rail_passengers)


#All passengers
transport <- air2 %>%
  full_join(mar2, by = c("country_code", "year")) %>%
  full_join(rail2, by = c("country_code", "year"))

#Save
write.csv(transport, file = "dades/InputData/passengers.csv", row.names = FALSE)


### Per year and country pair. air and rail

#Load 1 country
# air <- read.delim("dades/InputData/Tourism and trade/airport pairs/estat_avia_par_es.tsv", sep = "\t", header = TRUE, stringsAsFactors = FALSE)
# air <- air |> separate(freq.unit.tra_meas.airp_pr.TIME_PERIOD, into = c("freq","unit","tra_meas","airp_pr"), sep = ",", fill = "right")
# air <- air |> separate(airp_pr, into = c("CountryA","AirportA","CountryB","AirportB"), sep = "_", fill = "right")
# names(air) <- gsub("^X", "", names(air))

#Load all .tsv
files <- list.files("dades/InputData/Tourism and trade/airport pairs/", pattern = "\\.tsv$", full.names = TRUE)
process_file <- function(file) {
  read.delim(file, sep = "\t", header = TRUE, stringsAsFactors = FALSE) %>%
    separate(freq.unit.tra_meas.airp_pr.TIME_PERIOD, into = c("freq", "unit", "tra_meas", "airp_pr"), sep = ",", fill = "right") %>%
    separate(airp_pr, into = c("CountryA", "AirportA", "CountryB", "AirportB"), sep = "_", fill = "right") %>%
    rename_with(~ gsub("^X", "", .x)) # Treure 'X' de les columnes d'anys
}
air <- bind_rows(lapply(files, process_file))

#Modifications
air2 = air %>%
  filter(tra_meas == "CAF_PAS_ARR") %>%
  select("freq","unit","tra_meas","CountryA","AirportA","CountryB","AirportB","1993","1994","1995","1996","1997","1998","1999","2000","2001","2002","2003","2004","2005","2006","2007","2008","2009","2010","2011","2012",
         "2013","2014","2015","2016","2017","2018","2019","2020","2021","2022","2023") %>%
  pivot_longer( cols = starts_with("1993"):starts_with("2023"),
                names_to = "year",
                values_to = "value")%>%
  mutate(year = as.numeric(year),
         value = as.numeric(value))%>%
  group_by(CountryA, CountryB, year)%>%
  summarise(pass_arr = sum(na.omit(value)), .groups = "drop") 

air3 = air2 %>%
  rename(country_code = CountryB) %>%
  left_join(country_mapping, by = "country_code") %>%
  rename(CountryB_code=country_code, CountryB = country, CountryA_code = CountryA)%>%
  
  
  mutate(CountryA = country_mapping$country[country_mapping$country_code==unique(air2$CountryA)] )%>%
  select(CountryA, CountryB, CountryA_code, CountryB_code,year, pass_arr) %>%
  filter(!is.na(CountryB) & !is.na(CountryA))

air3 = air2 %>%
  rename(CountryB_code = CountryB, CountryA_code = CountryA) %>%
  mutate(CountryA = country_mapping$country[match(CountryA_code, country_mapping$country_code)],
         CountryB = country_mapping$country[match(CountryB_code, country_mapping$country_code)]) %>%
  select(CountryA, CountryB, CountryA_code, CountryB_code,year, air_passengers) %>%
  filter(!is.na(CountryB) & !is.na(CountryA))


#Rail
rail <- read.delim("dades/InputData/Tourism and trade/rail transport/estat_rail_pa_intgong.tsv", sep = "\t", header = TRUE, stringsAsFactors = FALSE)
rail <- rail |> separate(freq.unit.train.partner.geo.TIME_PERIOD, into = c("freq","unit","train","partner","geo"), sep = ",", fill = "right")
names(rail) <- gsub("^X", "", names(rail))

rail2 = rail %>%  
  filter(geo %in% country_codes & partner %in% country_codes) %>%
  pivot_longer(cols = `2004`:`2023`,names_to = "year",values_to = "rail_passengers") %>%
  mutate(year = as.numeric(year),
         rail_passengers = as.numeric(rail_passengers),
         CountryA = country_mapping$country[match(geo, country_mapping$country_code)],
         CountryB = country_mapping$country[match(partner, country_mapping$country_code)]) %>%
  select(CountryA, CountryB, geo, partner,year, rail_passengers) %>%
  rename(CountryB_code = partner, CountryA_code = geo)

#All passengers paired
transport_paired <- air3 %>%
  full_join(rail2, by = c("CountryA", "CountryB", "CountryA_code", "CountryB_code","year"))

#Save
write.csv(transport_paired, file = "dades/InputData/passengers_paired.csv", row.names = FALSE)




#### 4. Trade per country and year ####

##Via Eurostats
trade <- search_eurostat("import")
t_data = get_eurostat("namq_10_exi")


## Via tradestatistics
library(tradestatistics)
european_countries <- c("alb", "and", "aut", "blr", "bel", "bih", "bgr", "hrv", "cze", "dnk", 
                        "est", "fro", "fin", "fra", "deu", "gib", "grc", "vat", "hun", "isl", 
                        "irl", "ita", "lva", "ltu", "lux", "mlt", "mne", "nld", "nor", "pol", 
                        "prt", "mda", "rou", "rus", "smr", "srb", "scg", "svk", "svn", "esp", 
                        "swe", "che", "mkd", "ukr", "gbr")

# Download
for (yr in 2002:2023){
  trade_yr <- ots_create_tidy_data(years = yr, reporters = european_countries, partners = european_countries, table = "yrpc")  
  
  if (exists("trade_df"))
    trade_df = rbind(trade_df, trade_yr)
  else
    trade_df = trade_yr
  
  print(yr)
}



#Edit table
trade_df2 <- trade_df %>%
  group_by(year, reporter_iso, partner_iso) %>%
  summarise(total_imports = sum(trade_value_usd_imp, na.rm = TRUE),
            total_exports = sum(trade_value_usd_exp, na.rm = TRUE))

# Country names
iso_to_country <- c(
  "alb" = "Albania", "and" = "Andorra", "aut" = "Austria", "blr" = "Belarus", "bel" = "Belgium", "bih" = "Bosnia and Herzegovina", "bgr" = "Bulgaria", 
  "hrv" = "Croatia", "cze" = "Czech Republic", "dnk" = "Denmark", "est" = "Estonia", "fro" = "Faroe Islands", "fin" = "Finland", "fra" = "France", "deu" = "Germany", 
  "gib" = "Gibraltar", "grc" = "Greece", "vat" = "Vatican City", "hun" = "Hungary", "isl" = "Iceland", "irl" = "Ireland", "ita" = "Italy", "lva" = "Latvia", 
  "ltu" = "Lithuania", "lux" = "Luxembourg", "mlt" = "Malta", "mne" = "Montenegro", "nld" = "Netherlands", "nor" = "Norway", "pol" = "Poland", "prt" = "Portugal", 
  "mda" = "Moldova", "rou" = "Romania", "rus" = "Russia", "smr" = "San Marino", "srb" = "Serbia", "scg" = "Serbia and Montenegro", "svk" = "Slovakia", 
  "svn" = "Slovenia", "esp" = "Spain", "swe" = "Sweden", "che" = "Switzerland", "mkd" = "Macedonia", "ukr" = "Ukraine", "gbr" = "United Kingdom"
)

# Convertir les columnes en factors si no ho són
trade_df2$reporter_iso <- as.factor(trade_df2$reporter_iso)
trade_df2$partner_iso <- as.factor(trade_df2$partner_iso)

# Utilitzar mutate per reemplaçar els valors
trade_df2 <- trade_df2 %>%
  mutate(reporter_iso = iso_to_country[as.character(reporter_iso)],
         partner_iso = iso_to_country[as.character(partner_iso)])


#save
write.csv(trade_df2, file = "dades/InputData/trade.csv", row.names = FALSE)





#### 5. Population density raster ####
# Carregar paquets
library(raster)
library(rgdal)

# Raster list
tif_files <- list.files("dades/InputData/popdensity/", pattern = ".tif$", full.names = TRUE)
rasters <- lapply(tif_files, raster)

#Resample
resampled_rasters <- lapply(rasters, function(r) {
  aggregate(r, fact=10, fun=sum, expand=TRUE)
})

# Merge raster
merged_raster_resampled <- do.call(merge, resampled_rasters)

merged_raster_resampled
plot(merged_raster_resampled)

# Save
writeRaster(merged_raster_resampled, filename = file.path("dades/InputData/popdensity/", "EU_PopDensity.tif"), format = "GTiff", overwrite = TRUE)






