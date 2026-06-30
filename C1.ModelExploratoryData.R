############################-
### C1. Model: Exploratory data ###

#Library
library(readxl); library(dplyr); library(tidyr);library(ggplot2); library(gridExtra);library(ggrepel); library(RColorBrewer);library(purrr)

#Sp
isp = "Vespa velutina"; isp.v2 = "VesVel"
isp = "Cydalima perspectalis"; isp.v2 = "CydPer"
isp = "Halyomorpha halys"; isp.v2 = "HalyoHaly"
# isp = "Dreissena polymorpha"; isp.v2 = "DreiPoly"
# isp = "Ambrosia artemisiifolia"; isp.v2 = "Ambrosia"
# isp = "Procyon lotor"; isp.v2 = "Racoon"
# isp = "Agave americana"; isp.v2 = "Agave"
# isp = "Fallopia baldschuanica"; isp.v2 = "Fallopia"

#load
source("scripts/funcs.R")
data_df <- read.csv(paste0("dades/ModelData/modeldataclean_",isp.v2,".csv"),stringsAsFactor=F)



#### 1. Check normality and qqplot ####
#function
create_density_qqplot <- function(data, variable) {
  if (!is.numeric(data[[variable]])) {
    print("La variable no és numèrica.")
    return(NULL)
  }
  # Crear gràfic de densitat
  density_plot <- ggplot(data, aes_string(x = variable)) +
    geom_density(fill = "skyblue", color = "black") +
    labs(x = variable, y = "Densitat") +
    ggtitle("Gràfic de densitat")
  # Crear Q-Q plot
  qq_plot <- ggplot(data, aes(sample = .data[[variable]])) +
    geom_qq() +
    labs(x = "Quantils teòrics", y = "Quantils observats") +
    ggtitle("Q-Q plot")
  # Mostrar els dos gràfics de costat
  grid.arrange(density_plot, qq_plot, ncol = 2)
}


#DirData
sort(names(data_df))

create_density_qqplot(data_df, "min_dist")
create_density_qqplot(data_df, "min_dist_log")
create_density_qqplot(data_df, "min_dist_FirstRecord")
create_density_qqplot(data_df, "min_dist_FirstRecord_log")

create_density_qqplot(data_df, "SDMmax")
create_density_qqplot(data_df, "SDMmax_log")
create_density_qqplot(data_df, "SDMarea_th5")
create_density_qqplot(data_df, "SDMarea_th5_log")
create_density_qqplot(data_df, "SDMarea_th25")
create_density_qqplot(data_df, "SDMarea_th25_log")
create_density_qqplot(data_df, "SDMarea_th50")
create_density_qqplot(data_df, "SDMarea_th50_log")
create_density_qqplot(data_df, "SDMarea_th75")
create_density_qqplot(data_df, "SDMarea_th75_log")
create_density_qqplot(data_df, "SDMFirstRecord")
create_density_qqplot(data_df, "SDMFirstRecord_log")

create_density_qqplot(data_df, "Habitat")
create_density_qqplot(data_df, "Habitat_log")

create_density_qqplot(data_df, "MGMT_Raw_cost_estimate_2017_USD_exchange_rate")
create_density_qqplot(data_df, "MGMT_Raw_cost_estimate_2017_USD_exchange_rate_log")
create_density_qqplot(data_df, "MGMT_Raw_cost_estimate_2017_USD_PPP")
create_density_qqplot(data_df, "MGMT_Raw_cost_estimate_2017_USD_PPP_log")
create_density_qqplot(data_df, "MGMT_Cost_estimate_per_year_2017_USD_exchange_rate")
create_density_qqplot(data_df, "MGMT_Cost_estimate_per_year_2017_USD_exchange_rate_log")
create_density_qqplot(data_df, "MGMT_Cost_estimate_per_year_2017_USD_PPP")
create_density_qqplot(data_df, "MGMT_Cost_estimate_per_year_2017_USD_PPP_log")
create_density_qqplot(data_df, "PREV_Raw_cost_estimate_2017_USD_exchange_rate")
create_density_qqplot(data_df, "PREV_Raw_cost_estimate_2017_USD_exchange_rate_log")
create_density_qqplot(data_df, "PREV_Raw_cost_estimate_2017_USD_PPP")
create_density_qqplot(data_df, "PREV_Raw_cost_estimate_2017_USD_PPP_log")
create_density_qqplot(data_df, "PREV_Cost_estimate_per_year_2017_USD_exchange_rate")
create_density_qqplot(data_df, "PREV_Cost_estimate_per_year_2017_USD_exchange_rate_log")
create_density_qqplot(data_df, "PREV_Cost_estimate_per_year_2017_USD_PPP")
create_density_qqplot(data_df, "PREV_Cost_estimate_per_year_2017_USD_PPP_log")

create_density_qqplot(data_df, "Survey")
create_density_qqplot(data_df, "Survey_log")

create_density_qqplot(data_df, "gdp")
create_density_qqplot(data_df, "gdp_log")
create_density_qqplot(data_df, "TotalImports")
create_density_qqplot(data_df, "TotalImports_log")
create_density_qqplot(data_df, "PopDensity")
create_density_qqplot(data_df, "PopDensity_log")
create_density_qqplot(data_df, "TerrProtArea_percent")
create_density_qqplot(data_df, "TerrProtArea_percent_log")
create_density_qqplot(data_df, "SurfaceArea")
create_density_qqplot(data_df, "SurfaceArea_log")
create_density_qqplot(data_df, "IntTourists")
create_density_qqplot(data_df, "IntTourists_log")
create_density_qqplot(data_df, "LandBorders_km")
create_density_qqplot(data_df, "LandBorders_km_log")
create_density_qqplot(data_df, "No.LandNeighbours")
create_density_qqplot(data_df, "No.LandNeighbours_log")

create_density_qqplot(data_df, "tourism_eurostats")
create_density_qqplot(data_df, "tourism_eurostats_log")
create_density_qqplot(data_df, "tourism_eurostats_AnualMean")
create_density_qqplot(data_df, "tourism_eurostats_AnualMean_log")
create_density_qqplot(data_df, "AirTourism_paired")
create_density_qqplot(data_df, "AirTourism_paired_log")

create_density_qqplot(data_df, "SharedKm_paired")
create_density_qqplot(data_df, "SharedKm_paired_log")
create_density_qqplot(data_df, "nRoads_paired")
create_density_qqplot(data_df, "nRoads_paired_log")
create_density_qqplot(data_df, "import_paired")
create_density_qqplot(data_df, "import_paired_log")
create_density_qqplot(data_df, "export_paired")
create_density_qqplot(data_df, "export_paired_log")
create_density_qqplot(data_df, "imports_AnualMean")
create_density_qqplot(data_df, "imports_AnualMean_log")
create_density_qqplot(data_df, "exports_AnualMean")
create_density_qqplot(data_df, "exports_AnualMean_log")

create_density_qqplot(data_df, "b2004_common")
create_density_qqplot(data_df, "b2004_common_log")
create_density_qqplot(data_df, "b2004_direct")
create_density_qqplot(data_df, "b2004_direct_log")


