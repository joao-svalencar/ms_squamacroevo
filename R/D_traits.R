# ReptTraits filtering ----------------------------------------------------
head(repttraits_raw)

#comparing species in datasets
length(repttraits_raw$Species[which(repttraits_raw$Species %in% list$species)]) #781 species
reptCompare(repttraits_raw$Species, list$species, compareDataset = TRUE)

# reviewing nomenclature --------------------------------------------------
review <- reptCompare(repttraits_raw$Species, filter = "review") #165 spp
sync <- reptSync(review, solveAmbiguity = TRUE, cores = 9)


pattern <- paste(list$species, collapse = "|")
repttraits_sync <- sync[grepl(pattern, sync$RDB), ] # selecting from species of interest from synced names

repttraits_sync$RDB[repttraits_sync$query == "Leposternon microcephalum"] <- "Leposternon microcephalus"
repttraits_sync$status[repttraits_sync$query == "Leposternon microcephalum"] <- "updated"

repttraits_taxonomy <- repttraits_raw

repttraits_taxonomy$Species[which(repttraits_taxonomy$Species %in% repttraits_sync$query)] <- repttraits_sync$RDB[repttraits_sync$query %in% repttraits_taxonomy$Species[which(repttraits_taxonomy$Species %in% repttraits_sync$query)]]

length(repttraits_taxonomy$Species[which(repttraits_taxonomy$Species %in% list$species)]) #792 species

repttraits_br <- repttraits_taxonomy[which(repttraits_taxonomy$Species %in% list$species),] #792 species

write.table(repttraits_br, here::here("data", "processed", "traits", "repttraits-br.txt"),
            fileEncoding = "UTF8",
            sep= "\t",
            row.names = FALSE)

# SquamBase filtering -----------------------------------------------------
head(squambase_raw)

#comparing species in datasets
length(squambase_raw$species[which(squambase_raw$species %in% list$species)]) #781 species
reptCompare(squambase_raw$species, list$species, compareDataset = TRUE)

# reviewing nomenclature --------------------------------------------------
review <- reptCompare(squambase_raw$species, filter = "review") #169 spp
sync <- reptSync(review, solveAmbiguity = TRUE, cores = 9)

pattern <- paste(list$species, collapse = "|")
squambase_sync <- sync[grepl(pattern, sync$RDB), ] # selecting from species of interest from synced names

squambase_sync$RDB[squambase_sync$query == "Leposternon microcephalum"] <- "Leposternon microcephalus"
squambase_sync$status[squambase_sync$query == "Leposternon microcephalum"] <- "updated"

squambase_taxonomy <- squambase_raw

squambase_taxonomy$species[which(squambase_taxonomy$species %in% squambase_sync$query)] <- squambase_sync$RDB[squambase_sync$query %in% squambase_taxonomy$species[which(squambase_taxonomy$species %in% squambase_sync$query)]]

length(squambase_taxonomy$species[which(squambase_taxonomy$species %in% list$species)]) #792 species

squambase_br <- squambase_taxonomy[which(squambase_taxonomy$species %in% list$species),] #792 species

write.table(squambase_br, here::here("data", "processed", "traits", "squambase-br.txt"),
            fileEncoding = "UTF8",
            sep= "\t",
            row.names = FALSE)



# phylo -------------------------------------------------------------------
tree_pruned$tip.label <- gsub("_", " ", tree_pruned$tip.label) #substitution of _ to "space" for matching

length(squambase_br$species[which(squambase_br$species %in% tree_pruned$tip.label)]) #507 species


