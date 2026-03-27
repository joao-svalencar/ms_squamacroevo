list_raw <- read.csv(here::here("data", "raw", "lists", "salve-publico-exportacao-fichas-planilha26-03-2026-13-05-15.csv"), encoding = "UTF8") 
list_simple <- read.table(here::here("data", "processed", "lists", "salve-squamata-simplified.txt"), h = T, sep = "\t")

list <- read.table(here::here("data", "processed", "lists", "salve-squamata-taxonomy-reviewed.txt"), h = T, sep = "\t")

tree <- ape::read.tree(here::here("data", "phylogenetic", "title_pruned_br.tre")) #phylogenetic tree (title et al 2024)