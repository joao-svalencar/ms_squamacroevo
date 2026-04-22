###########################################################################
# Description -------------------------------------------------------------
# Script dedicated to select interest variables and to merge datasets and species list
###########################################################################

names(repttraits_br)
names(squambase_br)

names(repttraits_br)[1] <- "species"

rept_filter <- repttraits_br[,c(1, 11,16, 21, 35)]
#1 - species name
#10 - microhabitat
#11 - habitat type

#16 - seasonality preciptation coeff variation
#21 - active time
#35 - reproductive mode
rept_filter

sum(is.na(rept_filter$Habitat.type)) #122/792
sum(is.na(rept_filter$Seasonality.Precipitation..coefficient.of.variation...100.)) #152/792
sum(is.na(rept_filter$Active.time)) #449/792
sum(is.na(rept_filter$Reproductive.mode)) #118/792

squam_filter <- squambase_br[,c(1, 21, 60, 70)]
#1 - species name
#21 - limbs
#60 - mode of reproduction
#70 - major biome
squam_filter

sum(is.na(squam_filter$Limbs)) #0/792 woohooo!
sum(is.na(squam_filter$Mode.of.reproduction)) #184/792
sum(is.na(squam_filter$Major.Biome..GARD.1.7.)) #42/792

sum(rept_filter$Species %in% squam_filter$species) #all match.

traits_merge <- merge(squam_filter, rept_filter, by = "species")

head(traits_merge)

traits_merge <- merge(list, traits_merge, by = "species", all = TRUE)

write.csv(traits_merge, here::here("data", "processed", "traits", "traits_merge.csv"), row.names = FALSE)
