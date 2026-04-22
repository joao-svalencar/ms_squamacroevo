#list_raw <- read.csv(here::here("data", "raw", "lists", "salve-publico-exportacao-fichas-planilha26-03-2026-13-05-15.csv"), encoding = "UTF8") 
#list_simple <- read.table(here::here("data", "processed", "lists", "salve-squamata-simplified.txt"), h = T, sep = "\t")

list <- read.table(here::here("data", "processed", "lists", "salve-squamata-taxonomy-reviewed.txt"), h = T, sep = "\t")

#tree_raw <- ape::read.tree(here::here("data", "raw","phylogeny", "main_title.tre")) #phylogenetic tree (title et al 2024)
tree_pruned <- ape::read.tree(here::here("data", "processed","phylogeny", "title_br.tre")) #pruned to SALVE species

#repttraits_raw <- read.csv(here::here("data", "raw","traits", "repttraits-raw.csv"))
#squambase_raw <- read.csv(here::here("data", "raw","traits", "squambase-raw.csv"))

repttraits_br <- read.table(here::here("data", "processed","traits", "repttraits-br.txt"), header = TRUE)
squambase_br <- read.table(here::here("data", "processed","traits", "squambase-br.txt"), header = TRUE)


