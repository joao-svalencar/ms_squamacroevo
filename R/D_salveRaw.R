# loading and simplifying SALVE database ----------------------------------
library(readxl)

dataFiles <- c(dir(here::here("data", "distribution", "salve-raw")))

my_data <- read_excel(here::here("data", "distribution", "salve-raw", dataFiles[1]))

names(my_data)

for(i in 2:length(dataFiles))
{
  my_data2 <- read_excel(here::here("data", "distribution", "salve-raw", dataFiles[i]))
  my_data <- as.data.frame(rbind(my_data, my_data2))
}

# checking for nomenclature issues between distribution and assess --------
unique(my_data$Espécie)[which(!unique(my_data$Espécie) %in% unique(list$Reptile.Database))] 

#three species with wrong nomenclature: Apostolepis tertulianobeui, Liotyphlops beui and Liotyphlops sousai
my_data$Espécie[my_data$Espécie=="Apostolepis tertulianobeui"] <- "Apostolepis assimilis" #Following Reptile Database
my_data$Espécie[my_data$Espécie%in%c("Liotyphlops beui","Liotyphlops sousai")] <- "Liotyphlops ternetzii" #Following Reptile Database

unique(my_data$Espécie)[which(!unique(my_data$Espécie) %in% unique(list$salve))] #all fixed between distribution data and list of species

db <- my_data[,c(7,11,12)] #Espécie, Latitude, Longitude
names(db) <- c("species", "latitude", "longitude")
str(db) #coordinates read as character.

# fixing coordinates data attribute as numeric ----------------------------

coords <- db[,c(2,3)] #extracting coordinates
str(coords) #coordinates read as character
coords$lat <- gsub(",", ".", coords$latitude) #substitution of commas to dot as decimal separator
coords$long <- gsub(",", ".", coords$longitude) #substitution of commas to dot as decimal separator

coords$lat <- round(as.numeric(coords$lat), 6) #treating as numeric and rounding
coords$long <- round(as.numeric(coords$long), 6) #treating as numeric and rounding
str(coords)

db$latitude <- coords$lat
db$longitude <- coords$long

head(db)
str(db) #coordinates corrected

# loading Micrurus obscurus data from Nogueira et al. 2019 ----------------
mobscurus <- read.csv(here::here("data", "distribution", "added_spp", "m_obscurus_atlas.csv"))
head(mobscurus)
db <- rbind(db, mobscurus) #merging SALVE records with M. obscurus records. total = 181,574 records

# loading Micrurus carvalhoi data from Terribile et al. (2018) ------------
mcarvalhoi <- read.csv(here::here("data", "distribution", "added_spp","m_carvalhoi_terribile.csv"))
head(mcarvalhoi)
db <- rbind(db, mcarvalhoi) # extra records added manually from Pires et al. (2021)

# matching nomenclature with Uetz -----------------------------------------
nomenclature <- list[,c(2, 3)]

length(unique(list$salve)) # one missing species to be processed: Amnesteophis melanauchen
length(unique(db$species))

sum(unique(list$salve) %in% unique(db$species))
sum(unique(db$species) %in% unique(list$salve))

list[which(!unique(list$salve) %in% unique(db$species)),] # missing Amnesteophis melanauchen

unique(db$species)[which(!unique(db$species) %in% unique(list$salve))] # all species in the db are in the SALVE list
unique(db$species)[which(unique(db$species) %in% list$Reptile.Database == 0)] # db species with nomenclature issues according to Uetz (27)

db <- merge(db, nomenclature, by.x="species", by.y="salve", all.x = TRUE) # merging current nomenclature to database

head(db)

###########################################################################
# save short database -----------------------------------------------------
write.table(db, here::here("data", "distribution", "salve-combined", "dbSalve_short.txt"), fileEncoding = "utf-8", sep=",", row.names = FALSE) #seems to work!
###########################################################################

# proceed to select only unique records -----------------------------------
db <- db_unique 
db$unique <- paste(db$species, db$latitude, db$longitude, sep=",")

head(db)

uniquerec <- data.frame(unique(db$unique)) #Seleciona combinacoes unicas de spp+lat+long da coluna combinada
#83622 unique records

head(uniquerec)

db_unique <- tidyr::separate(data=uniquerec, col="unique.db.unique.", 
                     into=c("species", "latitude", "longitude"), sep=",",
                     convert=TRUE) #funcao de separacao

head(db_unique)
db_unique <- db_unique[order(db_unique$species),]

###########################################################################
# save unique records database --------------------------------------------
write.csv(db_unique, here::here("data", "distribution", "salve-combined", "db_unique.csv"), row.names = FALSE)
###########################################################################
