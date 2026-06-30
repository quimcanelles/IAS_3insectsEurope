FirstRecords <- read_excel("dades/InputData/IAS/GlobalAlienSpeciesFirstRecordDatabase_v3.1_freedata.xlsx", sheet = "FirstRecords")

countries <- c("Albania", "Andorra", "Austria", "Belarus", "Belgium", "Bosnia and Herzegovina","Bulgaria", "Croatia", "Cyprus", "Czech Republic", "Denmark", "Estonia", "Finland", 
               "France", "Germany", "Greece", "Hungary", "Iceland", "Ireland", "Italy", "Kosovo","Latvia", "Liechtenstein", "Lithuania", "Luxembourg", "Macedonia", "Malta", "Moldova", "Monaco", 
               "Montenegro", "Netherlands", "Norway", "Poland", "Portugal", "Romania", "Russia", "San Marino", "Serbia", "Slovakia", "Slovenia", "Spain", 
               "Sweden", "Switzerland", "Ukraine", "United Kingdom")

FirstRecords2 = filter(FirstRecords, Region %in% countries)%>%
  group_by(TaxonName, LifeForm) %>%
  summarise(ncountries=n(),yearmax=max(FirstRecord),yearmin=min(FirstRecord)) %>%
  filter(ncountries>15)

FirstRecords3 = filter(FirstRecords, Region %in% countries)%>%
  group_by(TaxonName, LifeForm) %>%
  summarise(ncountries=n(),yearmax=max(FirstRecord),yearmin=min(FirstRecord)) %>%
  filter(ncountries>10) %>%
  filter(LifeForm=="Vascular plants")


