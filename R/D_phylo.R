library(letsRept)
library(ape)
library(picante)

# checking the match between distribution and phylogeny -------------------

tree$tip.label <- gsub("_", " ", tree$tip.label) #substitution of _ to "space" for matching
phylo_spp <- tree$tip.label

length(phylo_spp[which(phylo_spp%in%unique(list$salve))]) #184 species only (with previous nomenclature)
length(phylo_spp[which(phylo_spp%in%unique(db_unique$species))]) #223 species only (with updated nomenclature)

review <- letsRept::reptCompare(phylo_spp, filter = "review")
tree_sync <- letsRept::reptSync(review, solveAmbiguity = TRUE, cores = 9)

table(tree_sync$status)

padrao <- paste(unique(db_unique$species), collapse = "|")
a <- tree_sync[grepl(padrao, tree_sync$RDB), ] # selecting from species of interest from synced names

a$RDB[a$query == "Taeniophallus occipitalis"] <- "Adelphostigma occipitalis"
a$status[a$query == "Taeniophallus occipitalis"] <- "updated"

reptSearch("Leptodeira annulata") # Leptodeira polysticta ambiguity: not the Brazilian species. Drop.

a <- a[a$query!=c("Liotyphlops beui","Leptodeira polysticta"),] # also dropping L. beui (synonym of L. ternetzii, already in the tree)

tree$tip.label[which(tree$tip.label%in%a$query)] <- a$RDB[a$query%in%tree$tip.label[which(tree$tip.label%in%a$query)]] # updating tip.labels

length(tree$tip.label[which(tree$tip.label%in%unique(db_unique$species))]) #241 species (with updated nomenclature)

#filtering tree:
species_to_keep <- intersect(unique(db_unique$species), tree$tip.label)
tree_pruned <- ape::keep.tip(tree, species_to_keep)

# saving pruned tree with Brazilian snakes --------------------------------
ape::write.tree(tree_pruned, file = here::here("data", "phylogenetic", "title_pruned_br.tre"))

ape::plot.phylo(tree_pruned,
                type = "fan",       # fan, phylogram, cladogram
                cex = 0.6,          # tip label size
                no.margin = TRUE,
                label.offset = 0.5) # space between tips and labels


ape::plot.phylo(tree,
                type = "fan",       # fan, phylogram, cladogram
                cex = 0.6,          # tip label size
                no.margin = TRUE,
                label.offset = 0.5)

library(ggtree)

meta <- unique(spp_list[c("Reptile.Database", "family")])
meta <- meta[match(tree_pruned$tip.label, meta$Reptile.Database), ]

p <- ggtree(tree_pruned, layout = "circular") %<+% meta +
  geom_tippoint(aes(color = family), size = 1) +
  geom_tiplab(aes(label = label), size = 2, show.legend = FALSE) +
  theme_tree() +
  theme(
    legend.title = element_text(size = 10, face = "bold"),
    legend.text  = element_text(size = 8),
    legend.key   = element_rect(fill = "white", color = NA),
    legend.key.size = unit(0.6, "lines"),
    legend.position = "right"
  )

p



# Learning with phylogenetic data -----------------------------------------
plot(tree, type="fan")
str(tree)               # Shows the internal structure
tree$tip.label          # List of taxa (species) names
tree$edge               # Matrix of edges (connections between nodes)
tree$edge.length        # Lengths of branches

summary(tree)
ape::Ntip(tree)              # Number of tips (taxa)
ape::Nnode(tree)             # Number of internal nodes
ape::is.rooted(tree)         # Check if the tree is rooted

# root the tree
tree_rooted <- root(tree, outgroup = "OutgroupName", resolve.root = TRUE) 

#drop taxa
tree_pruned <- drop.tip(tree, c("Taxon1", "Taxon2")) 

#extract a clade
clade <- extract.clade(tree, node = 15) 
plot(clade)

#annotate the tree
ape::tiplabels()                 # Add labels to tips
nodelabels()                # Add labels to nodes
edgelabels(tree$edge.length)  # Show branch lengths

# to calculate phylogenetic diversity (Faith's) ---------------------------

comm_matrix <- "data on communities"

pd_result <- pd(comm_matrix, tree)
print(pd_result)

#optional: visualize
barplot(pd_result$PD, main = "Phylogenetic Diversity per Site", ylab = "PD", col = "skyblue")



