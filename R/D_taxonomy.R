###########################################################################
# Description -------------------------------------------------------------
# Script dedicated to harmonize the nomenclature and filter datasets information
###########################################################################

library(letsRept)

###########################################################################
# Brazilian species list --------------------------------------------------
###########################################################################
review <- reptCompare(list_simple$RDB, filter = "review")
matched <- reptCompare(list_simple$species, filter = "matched")

# checking unmatched names ------------------------------------------------
sync <- reptSync(review, solveAmbiguity = TRUE, cores = 9)
table(sync$status)

# solving "not_found" -----------------------------------------------------
reptTidySyn(sync, filter = "not_found")

sync$RDB[sync$query=="Dactyloa neglecta"] <- "Anolis neglectus"
sync$status[sync$query=="Dactyloa neglecta"] <- "updated"

table(sync$status)

# merging original query and reviewed nomenclature ------------------------

matched <- data.frame(query=matched, RDB=matched, status = "up_to_date")
rdb <- rbind(sync, matched)

list_review <- merge(rdb, list_simple, by.x="query",by.y="species")

head(list_review)

write.table(list_review, here::here("data", "processed", "lists", "salve-squamata-taxonomy.txt"),
            fileEncoding = "UTF8",
            sep= "\t",
            row.names = FALSE)

# checking Brazilian list according to The Reptile Database ---------------
br_link <- reptAdvancedSearch(location = "Brazil", higher = "Squamata")
br_sp <- reptSpecies(br_link, taxonomicInfo = TRUE, cores = 9)

# species in SALVE but not considered to occur in Brazil according to RDB
list[!list$species %in% br_sp$species,]

reptSearch("Apostolepis ambiniger", getRef = TRUE) #removed
reptSearch("Neusticurus medemi", getRef = TRUE) #kept
reptSearch("Plica plica", getRef = TRUE) #kept

###########################################################################
# ReptTraits --------------------------------------------------------------
###########################################################################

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


###########################################################################
# SquamBase ---------------------------------------------------------------
###########################################################################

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

###########################################################################
# Phylogeny (Title et al. 2024) -------------------------------------------
###########################################################################

library(ape)
library(picante)

tree_raw$tip.label <- gsub("_", " ", tree_raw$tip.label) #substitution of _ to "space" for matching
phylo_spp <- tree_raw$tip.label


length(phylo_spp[which(phylo_spp%in%unique(list$species))]) #483 species

review <- letsRept::reptCompare(phylo_spp, filter = "review")
tree_sync <- letsRept::reptSync(review, solveAmbiguity = TRUE, cores = 9)

table(tree_sync$status)

tree_sync$RDB[which(tree_sync$RDB%in%unique(list$species))]

padrao <- paste(unique(list$species), collapse = "|")
a <- tree_sync[grepl(padrao, tree_sync$RDB), ] # selecting from species of interest from synced names

reptTidySyn(a)

a$RDB[a$query == "Taeniophallus occipitalis"] <- "Adelphostigma occipitalis"
a$status[a$query == "Taeniophallus occipitalis"] <- "updated"

a$RDB[a$query == "Leptodeira polysticta"] <- "Leptodeira annulata"
a$status[a$query == "Leptodeira polysticta"] <- "updated"

a$RDB[a$query == "Leposternon microcephalum"] <- "Leposternon microcephalus"
a$status[a$query == "Leposternon microcephalum"] <- "updated"

reptSearch("Leptodeira annulata") # Leptodeira polysticta ambiguity: not the Brazilian species. Drop.

sum(phylo_spp=="Leptodeira annulata") # already in the tree
sum(phylo_spp=="Adelphostigma occipitalis") # not in the tree
sum(phylo_spp=="Leposternon microcephalus") # not in the tree

phylo_spp[phylo_spp %in% a$RDB]

a <- a[!a$RDB %in% c("Leptodeira annulata", "Liotyphlops ternetzii"),] # dropping species existing in the tree

tree_taxonomy <- tree_raw

tree_taxonomy$tip.label[which(tree_taxonomy$tip.label%in%a$query)] <- a$RDB[a$query %in% tree_taxonomy$tip.label[which(tree_taxonomy$tip.label %in% a$query)]] # updating tip.labels

length(tree_taxonomy$tip.label[which(tree_taxonomy$tip.label %in% unique(list$species))]) #507 species (with updated nomenclature)

#filtering tree:
species_to_keep <- intersect(unique(list$species), tree_taxonomy$tip.label)
tree_pruned <- ape::keep.tip(tree_taxonomy, species_to_keep)

# saving pruned tree with Brazilian species --------------------------------
ape::write.tree(tree_pruned, file = here::here("data", "processed","phylogeny", "title_pruned_br.tre"))


