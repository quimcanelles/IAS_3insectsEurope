############################-
### A5. Historic IAS ###



#fill dates
fill_dates<-function(inv,s)
{
  #s=s[s$Region %in% alldat_count_list,]
  s=s[s$Island != "yes",]
  s$TaxonName=gsub(" ","_",s$TaxonName)
  s=s[s$TaxonName %in% colnames(inv),]
  inv2=as.matrix(inv[,-1])
  pos= which(inv2 == 1)
  s$combo=paste(s$Region,s$TaxonName)
  fr= tapply(s$FirstRecord,paste(s$Region,s$TaxonName),function(x){return(x)})
  rn=pos %% nrow(inv2)
  rn[rn==0]=nrow(inv2)
  cn= floor((pos-1)/nrow(inv))+1
  lst=paste(inv$Country[rn],colnames(inv2)[cn])
  pos2=which(lst %in% names(fr))
  inv2[pos[pos2]]=fr[lst[pos2]]
  return(inv2)
}


#Common species
common_species <- function(dataset, year_limit,unknown_as_present = TRUE) {
  
  countries <- dataset$Country
  spp <- dataset[, -1]
  
  pairs <- expand.grid(Country_A = countries,Country_B = countries,stringsAsFactors = FALSE)
  
  pairs <- pairs[pairs$Country_A != pairs$Country_B, ]
  
  result <- numeric(nrow(pairs))
  
  for(i in seq_len(nrow(pairs))) {
    
    A <- which(countries == pairs$Country_A[i])
    B <- which(countries == pairs$Country_B[i])
    
    x <- as.numeric(spp[A, ])
    y <- as.numeric(spp[B, ])
    
    if(unknown_as_present) {
      presentA <- (!is.na(x)) & ((x == 1) | (x < year_limit))
      presentB <- (!is.na(y)) & ((y == 1) | (y < year_limit))
    } else {
      presentA <- (!is.na(x)) & (x > 1) & (x < year_limit)
      presentB <- (!is.na(y)) & (y > 1) & (y < year_limit)
    }
    
    result[i] <- sum(presentA & presentB)
  }
  
  pairs$shared_IAS <- result
  
  return(pairs)
}


#Common directed species
directed_species <- function(dataset,year_limit,unknown_to_na = TRUE) {
  
  countries <- dataset$Country
  spp <- dataset[, -1]
  
  pairs <- expand.grid(Country_A = countries,Country_B = countries,stringsAsFactors = FALSE)
  
  pairs <- pairs[pairs$Country_A != pairs$Country_B, ]
  
  result <- numeric(nrow(pairs))
  
  for(i in seq_len(nrow(pairs))) {
    
    A <- which(countries == pairs$Country_A[i])
    B <- which(countries == pairs$Country_B[i])
    
    x <- as.numeric(spp[A, ])
    y <- as.numeric(spp[B, ])
    
    if(unknown_to_na) {
      x[x == 1] <- NA
      y[y == 1] <- NA
    }
    
    valid <- !is.na(x) &
      !is.na(y) &
      x < year_limit &
      y < year_limit
    
    result[i] <- sum(x[valid] < y[valid])
  }
  
  pairs$n_directed <- result
  
  return(pairs)
}




###Codi
all <- read.csv("C:/Users/quimc/OneDrive - udl.cat/UdG/Brian paper/Brian data_scripts/European_mainland_All.csv",stringsAsFactor=F); colnames(all)[1] = "Country"
sight_data <- readRDS("C:/Users/quimc/OneDrive - udl.cat/UdG/Brian paper/dades/first_sightings_full.rds")
sight_data$Region[sight_data$Region=="Czech Republic"]="Czechia"

sight_data_IAS = sight_data %>% filter(PresentStatus %in% c("invasive","Invasive"))

#all= all[all$Country %in% alldat_count_list,] #No cal ja que volem tots els paisos
all=all[order(all$Country),]
all=all[,-2]
all[all==0]=NA
all[,-1]=fill_dates(all,sight_data)


#Common species
commonsp = common_species(all, 2003)

#Directed common specie
directedsp = directed_species(all, 2003)


#Save
write.csv(commonsp, file = paste0("dades/InputData/IAS/common_sp.csv"), row.names = FALSE)
write.csv(directedsp, file = paste0("dades/InputData/IAS/directed_sp.csv"), row.names = FALSE)
