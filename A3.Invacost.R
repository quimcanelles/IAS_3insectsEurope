############################-
### A3. InvaCost ###

library(readxl); library(dplyr);library(stringr); library(tidyr)

#Load
InvaCost <- read_excel("dades/InputData/Invacost/InvaCost_database_v4.1.xlsx")

#Splitting countries
InvaCost2 <- InvaCost %>%
  separate_rows(Official_country, sep = "/")

#Arrange
IC_pre = InvaCost2 %>% 
  filter(Type_of_cost_merged=="Management") %>%
  filter(Management_type=="Pre-invasion_management") %>% #!! Decidir si fer o no aquest filtratge
  filter(Type_of_cost!="Eradication") %>% #!! Decidir si fer o no aquest filtratge
  group_by(Official_country) %>%
  summarize(PRE_Raw_cost_estimate_2017_USD_exchange_rate=sum(na.omit(Raw_cost_estimate_2017_USD_exchange_rate)),
            PRE_Raw_cost_estimate_2017_USD_PPP = sum(na.omit(Raw_cost_estimate_2017_USD_PPP)),
            PRE_Cost_estimate_per_year_2017_USD_exchange_rate=sum(na.omit(Cost_estimate_per_year_2017_USD_exchange_rate)),
            PRE_Cost_estimate_per_year_2017_USD_PPP=sum(na.omit(Cost_estimate_per_year_2017_USD_PPP)))



IC_post = InvaCost2 %>% 
  filter(Type_of_cost_merged=="Management") %>%
  filter(Management_type=="Post-invasion_management") %>% #!! Decidir si fer o no aquest filtratge
  group_by(Official_country) %>%
  summarize(POST_Raw_cost_estimate_2017_USD_exchange_rate=sum(na.omit(Raw_cost_estimate_2017_USD_exchange_rate)),
            POST_Raw_cost_estimate_2017_USD_PPP = sum(na.omit(Raw_cost_estimate_2017_USD_PPP)),
            POST_Cost_estimate_per_year_2017_USD_exchange_rate=sum(na.omit(Cost_estimate_per_year_2017_USD_exchange_rate)),
            POST_Cost_estimate_per_year_2017_USD_PPP=sum(na.omit(Cost_estimate_per_year_2017_USD_PPP)))

#Merge
InvaCost3 = merge(IC_pre,IC_post, by="Official_country", all.x=T, all.y=T)

#Save
write.csv(InvaCost3, file = "dades/InputData/Invacost/InvaCost_edited.csv", row.names = FALSE)



#Arrange for sp
sp ="Vespa velutina" #sp="Procyon lotor"; sp="Halyomorpha halys"

IC_mgmt_sp = InvaCost2 %>% 
  filter(Type_of_cost_merged=="Management" & Species==sp) %>%
  group_by(Official_country) %>%
  summarize(MGMT_Raw_cost_estimate_2017_USD_exchange_rate=sum(na.omit(Raw_cost_estimate_2017_USD_exchange_rate)),
            MGMT_Raw_cost_estimate_2017_USD_PPP = sum(na.omit(Raw_cost_estimate_2017_USD_PPP)),
            MGMT_Cost_estimate_per_year_2017_USD_exchange_rate=sum(na.omit(Cost_estimate_per_year_2017_USD_exchange_rate)),
            MGMT_Cost_estimate_per_year_2017_USD_PPP=sum(na.omit(Cost_estimate_per_year_2017_USD_PPP)))



IC_prevention_sp = InvaCost2 %>% 
  filter(Management_type=="Pre-invasion_management" & Species==sp)%>%
  group_by(Official_country) %>%
  summarize(PREV_Raw_cost_estimate_2017_USD_exchange_rate=sum(na.omit(Raw_cost_estimate_2017_USD_exchange_rate)),
            PREV_Raw_cost_estimate_2017_USD_PPP = sum(na.omit(Raw_cost_estimate_2017_USD_PPP)),
            PREV_Cost_estimate_per_year_2017_USD_exchange_rate=sum(na.omit(Cost_estimate_per_year_2017_USD_exchange_rate)),
            PREV_Cost_estimate_per_year_2017_USD_PPP=sum(na.omit(Cost_estimate_per_year_2017_USD_PPP)))

#Merge
InvaCost4 = merge(IC_mgmt_sp,IC_prevention_sp, by="Official_country", all.x=T, all.y=T)


#Save
write.csv(InvaCost4, file = "dades/InputData/Invacost/InvaCost_VesVel.csv", row.names = FALSE)



#Proves amb Sonigo mgmt
manage_data <- read.csv("C:/Users/quimc/OneDrive - udl.cat/UdG/Brian paper/Brian data_scripts/EU_managementscore_NRP.csv",stringsAsFactor=F)
colnames(manage_data)[1] = "country"


kk <- manage_data %>% 
  mutate(PRE_Raw_cost_estimate_2017_USD_exchange_rate = rowSums(select(., c(3:33, 41:60)),na.rm = TRUE),
         POST_Raw_cost_estimate_2017_USD_exchange_rate = rowSums(select(., 34:40),na.rm = TRUE))

write.csv(kk, file = "dades/InputData/Invacost/mgmtSonigo.csv", row.names = FALSE)
