library(letsRept)
library(ape)
library(picante)

# checking the match between distribution and phylogeny -------------------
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

ape::plot.phylo(tree_pruned,
                type = "fan",       # fan, phylogram, cladogram
                cex = 0.6,          # tip label size
                no.margin = TRUE,
                label.offset = 0.5) # space between tips and labels




meta <- unique(list[c("species", "family")])
meta <- meta[match(tree_pruned$tip.label, meta$species), ]

library(ggtree)
library(ggplot2)

p <- ggtree(tree_pruned) %<+% meta +
  geom_tiplab(aes(color = family), size = 3)

p

library(viridis)

p <- ggtree(tree_pruned, layout = "circular") %<+% meta +
  geom_tippoint(aes(color = family), size = 1.5) +
  geom_tiplab(aes(color = family),
              size = 2,
              align = TRUE,
              linetype = "dotted") +
  scale_color_viridis_d(option = "turbo", name = "Family") +
  theme(
    legend.position = "right",
    plot.margin = margin(10, 10, 10, 10)
  )

p

p <- ggtree(tree_pruned, layout = "circular") %<% meta +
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



