###########################################################################
#               Script roteiro para preparação de inputs da               #
#                     análise de Elementos Bióticos                       #
#                João Paulo dos Santos Vieira de Alencar                  #
#                            Julho de 2025                                #
###########################################################################

# Instalando os pacotes necessários ---------------------------------------
install.packages("here")
install.packages("terra")

# Lendo os pacotes necessários --------------------------------------------
# A leitura de novos pacotes se dará nos momentos em que forem requisitados

library(here)
library(terra)

# Lendo os dados de entrada da análise ------------------------------------
s <- terra::vect(here::here("data", "shapes", "Cerrado.shp")) # area de estudo
terra::plot(s, main = "Área de estudo", box=FALSE)

r <- terra::rast(ext = c(-62.443771477, -40.443771477, -25.713894298, -4.713894298),
                 crs = terra::crs(s),
                 resolution = 1)

terra::values(r) <- 1:terra::ncell(r)

grid <- terra::as.polygons(r)
names(grid) <- "id"

terra::plot(grid,
            add = TRUE)

# Manter apenas células que tocam/intersectam a area de estudo ------------

grid_cerrado <- grid[terra::relate(grid, s, "intersects")]

terra::plot(s, main = "Area de estudo", box=FALSE)
terra::plot(grid_cerrado, add = TRUE)

# Carregando a base de dados ----------------------------------------------
pts <- read.csv(here::here("data", "end_squamata.csv"))
head(pts)

pts <- pts[,c(4, 11, 12)]
head(pts)

# Espacializando a base de dados ------------------------------------------
db <- terra::vect(pts, geom = c("Longitude", "Latitude"), crs = terra::crs(s))
terra::plot(db, add=T, cex=0.5, pch=16)

# Extraindo apenas as células que têm registros ---------------------------

pts_grid <- terra::extract(grid_cerrado, db)
head(pts_grid)

sample <- data.frame(species = pts$Species[pts_grid$id.y],
                     sample = pts_grid$id)

sample <- sample[!is.na(sample$sample),]

head(sample)
grid_sample <- grid_cerrado[grid_cerrado$id %in% sample$sample]

terra::plot(s, main = "Area de estudo", box=FALSE)

terra::plot(grid_cerrado,
       add = TRUE)

terra::plot(grid_sample,
       add = TRUE,
       col = rgb(1,0,0,0.5))

# Excluir células desconectadas -------------------------------------------
# Criar matriz de vizinhança: apenas pelos lados (rook)
adj <- terra::adjacent(grid_sample, pairs = TRUE, type = "rook")
adj

plot(grid_sample[159],
     add = T, col="blue")

plot(grid_sample[c(144,158,160,175)],
     add = T, col="green")

plot(grid_sample[161],
     add = T, col="blue")

plot(grid_sample[c(162,176)],
     add = T, col="green")

plot(grid_sample[9],
     add = T, col="blue")

g <- igraph::graph_from_edgelist(as.matrix(adj), directed = FALSE)

comps <- igraph::components(g)
comps

main_comp <- which(comps$membership %in% which.max(comps$csize))
grid_squamata <- grid_sample[main_comp, ]

terra::plot(s, main = "Area de estudo", box=FALSE)
terra::plot(grid_sample,
            add = T, col=rgb(1,0,0,1))

terra::plot(grid_squamata,
            add = T, col=rgb(0,0,1,1))

pa_squamata <- terra::extract(grid_squamata, db)
head(pa_squamata)

pa_squamata <- pa_squamata[!is.na(pa_squamata$id),]
pa_table <- data.frame(species = pts$Species[pa_squamata$id.y],
                       sample = pa_squamata$id)

head(pa_table) #informações de presença e ausência

# Determinando o centróide das células ------------------------------------
centroides <- terra::centroids(grid_squamata)
terra::plot(centroides, add=T, pch=16, cex=0.5)

centro <- terra::crds(centroides, df = TRUE)

# Devem ter o mesmo número de entradas: As células do grid e as coordenadas de seus centroides
terra::ncell(grid_squamata)
nrow(centro)


# Para salvar os arquivos gerados -----------------------------------------
terra::writeVector(grid_squamata,
                   here::here("data", "shapes", "grid_squamata.shp"),
                   filetype = "ESRI Shapefile")

write.csv(centro,
          here::here("data","coords.csv"),
          row.names = FALSE)

write.csv(pa_table,
          here::here("data","sppsample.csv"),
          row.names = FALSE)

################################################################################
########################## inputs da análise prontos! ##########################
################################################################################

