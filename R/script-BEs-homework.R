###########################################################################
#         Script roteiro para análise de Elementos Bióticos               #
#             João Paulo dos Santos Vieira de Alencar                     #
#                         Julho de 2025                                   #
###########################################################################

# Instalando os pacotes necessários ---------------------------------------

install.packages("here")
install.packages("terra")
install.packages("sf")

install.packages("spdep")
install.packages("prabclus")
install.packages("tidyverse")

install.packages("devtools")

# Lendo os pacotes necessários --------------------------------------------
# A leitura de novos pacotes se dará nos momentos em que forem requisitados

library(here)
library(terra)

# Lendo os dados de entrada da análise ------------------------------------

cerrado <- terra::vect(here::here("data", "shapes", "Cerrado.shp")) # area de estudo
grid_squamata <- terra::vect(here::here("data", "shapes", "grid_squamata.shp")) # grid para analise

pa_table <- read.csv(here("data", "sppsample.csv")) # tabela com informação para matriz de presença e ausência
centro <- read.csv(here("data", "coords.csv"), header=TRUE) # tabela com as coordenadas dos centroides

# Lendo os pacotes necessários --------------------------------------------

library(spdep)
library(prabclus)
library(tidyverse)

###########################################################################
# Análise de regionalização por Elementos Bióticos ------------------------
###########################################################################

# Ajustando os arquivos iniciais ------------------------------------------

head(centro) # conferindo a estrutura do arquivo
centro <- centro[, c(6,7)] # selecionando apenas as colunas necessárias (QGIS). Dispensável se o objeto centro foi feito no R

head(pa_table) # conferindo a estrutura do arquivo
names(pa_table) <- c("species", "sample") # necessário apenas se objeto foi feito no QGIS

dim(centro)[1] # conferindo o número de centroides; deve ser igual ao número de células do grid
length(unique(pa_table$sample)) # conferindo o número de células do grid
length(unique(pa_table$species)) # conferindo o número de espécies sendo analisadas

# Criando a matriz de presença e ausência ---------------------------------

attach(pa_table)
mpa <-as.matrix(table(pa_table$species, pa_table$sample)) # transforma a tabela de sp x celula do grid em uma matriz
mpa <- 1*(mpa>0) # paga todos os valores maiores que zero (presença) e atribui o valor 1

# para salvar a matriz de presença e ausencia como possivel material suplementar:
# write.csv(mpa, here::here("outputs", "tables", "SuppInfo_mpa.csv"), row.names = TRUE)

U <- mpa
colnames(U) <- NULL # remove o nome das colunas da matriz
rownames(U) <- NULL # remove o nome das linhas da matriz

# Criando a lista de vizinhanças: função poly2nb --------------------------
?spdep::poly2nb # a função poly2nb recebe obj nas classes SpatialPolygons ou sf ou sfc, vamos conferir a classe do nosso grid:
class(grid_squamata) 

grid_squamata <- sf::st_as_sf(grid_squamata) #transformando para objeto do tipo sf.
#Uma alternativa seria ler o arquivo diretamente com sf::st_read no começo do script.

class(grid_squamata) # Agora sim!

nblist <- spdep::poly2nb(grid_squamata) # cria a lista de vizinhanças
nblist # confere as informações da lista. "number of regions" deve ser igual ao número de celulas do grid

# Criando a matriz de distância -------------------------------------------

ff<- coord2dist(file="centro", coordmatrix=centro[1:dim(centro)[1],], file.format="decimal2",output.dist=TRUE)
class(ff)

# prabinit ----------------------------------------------------------------
# aqui a gente junta tudo: 
## a. matriz de presença e ausência; 
## b. lista de células vizinhas; e
## c. matriz de distância entre células:

x <- prabinit(prabmatrix=U, rows.are.species=TRUE, neighborhood=nblist,
              geodist=ff, distance="geco", gtf=0.2)

# para mais informações confira o help da função prabinit:
?prabinit
# note, por exemplo, as opções disponíveis para o argumento "distance"
class(x) # objeto da classe 'prab' necessário tanto em 'prabtest' quanto em 'cdn'

# prabtest ----------------------------------------------------------------

set.seed(42)

# Teste propriamente dito:
# Para fins didáticos usaremos apenas 100 simulações. Mesmo assim, talvez tenha tempo pra um banheiro ou cafézinho.
test <- prabtest(x, times=100, pdfnb = TRUE) 
summary(test) # resumo do resultado do teste!

#capture.output(summary(test), file = here::here("outputs", "tests", "prabtest.txt"))     #para salvar o output em .txt
#saveRDS(object= test, file = here::here("outputs", "tests", "prabtest.rds"))             #para salvar o output em .rds para leitura e processamento futuro no R
#test <- readRDS(here::here("outputs", "tests", "prabtest.rds")) # original result        #para ler um output salvo em .rds

# Carregando a função 'mapar' ---------------------------------------------

library(devtools)

# Importando o pacote a partir do repositório remoto ----------------------

devtools::install_github("joao-svalencar/mapar", ref="main", force=TRUE)
library(mapar)

# Criando um objeto com a lista de espécies analisadas --------------------

spp <- as.data.frame(rownames(mpa))
names(spp) <- 'binomial'
head(spp)

# Preparando uma tabela para escolha de parâmetros ------------------------

# conferindo os resultados de diferentes combinações dos parâmetros nnout e cutdist
cdn.table <- cdn(x, spp_list = spp, n=c(1,4)) 

# para salvar essa tabela como possível material suplementar:
# capture.output(cdn.table, file = here::here("outputs", "tables", "SuppInfo_cdn.csv"))

###########################################################################
# A escolha da combinação de parâmetros -----------------------------------
###########################################################################

# Menor cutdist com o maior números de BEs tentando preservar a contiguidade das unidades

# Método de agrupamento hierárquico ---------------------------------------

# OBS: pare ver outros resultados de agrupamento, os parâmetros nnout e cutdist devem ser modificados aqui:
hclust <- hprabclust(x, cutdist=0.15, cutout=1, method="average", nnout=2, mdsplot=TRUE, mdsmethod="classical")

# para mais informações confira o help da função hprabclust:
?hprabclust
# note, por exemplo, as opções disponíveis para o argumento "method"

# Criando uma tabela com o resultado --------------------------------------

BEs <- cbind(spp, hclust$rclustering) #combina lista de spp com BEs

names(BEs) <- c("species", "BEs") # renomeando colunas
BEs
table(BEs[2]) # conferindo numero de espécies no "noise component (0)" e nos BEs

# para salvar a lista de espécies por BEs:
# write.csv(BEs, here::here("outputs", "tables", "BEs.csv"), row.names = FALSE)

# Preparando os objetos para pré-visualização dos resultados --------------

# ATTENCIONE PICKPOCKET!!!
# Para visualizar os BEs a gente remove da matriz as espécies que ficaram alocadas no noise component
# No entanto, para visualizar outras combinações de nnout e cutdist é necessário voltar essas espécies
# para a matriz para o caso de alguma ser realocada para algum BE. NESSE CASO é necessário "recarregar"
# a matriz com as espécies removidas usando os comandos abaixo:

#mpa <-as.matrix(table(pa_table$species, pa_table$sample)) # Apenas se for repetir com outras combinações de cutdist e nnout
#mpa <- 1*(mpa>0) # Apenas se for repetir com outras combinações de cutdist e nnout

# Removendo as espécies "noise" da matriz e da tabela ---------------------

mpa <- mpa[BEs[,1][BEs[,2]!=0],] # removendo da matrix
BEs <- BEs[BEs[2]!=0,] # removendo da tabela

# Só pela estética: 'nomeando' as áreas -----------------------------------

for(i in 1:length(unique(BEs[,2]))) # looping para renomear
{
  BEs[2][BEs[2]==i] <- paste('BE', i, sep=' ')
}

# Pré-visualizando os resultados ------------------------------------------

# ATTENCIONE PICKPOCKET [2]!!!
# A mapar é uma função interativa!
# Ao rodar o comando abaixo, veja a mensagem no console (janela abaixo da do script)
# Você deve escolher um número entre 1 e o total de áreas detectadas
# O número escolhido é referência à área que aparecerá na janela plot (ao lado)

units <- mapar(grid = grid_squamata, lsp = BEs, mpa = mpa, plot = TRUE, prop = FALSE, shp = cerrado, nsp = 1) # para salvar as áreas individualmente
#units <- mapar(grid = dd, lsp = BEs, mpa = mpa, plot = FALSE, prop = TRUE, shp = s, nsp = 1, grp = TRUE) # para salvar um unico arquivo com todas as áreas

# Criando um resumo com os resultados pré-visualizados --------------------

# ATTENCIONE PICKPOCKET [3]!!!
# A função pdf abre um dispositivo gráfico onde as imagens serão salvas.
# Para que isso aconteça é necessário rodar tudo até a função dev.off() que fecha o dispositivo gráfico.
# Depois de rodar a função dev.off() abra a pasta "outputs" depois "figures" e veja o arquivo pdf gerado.

pdf(here("outputs", "figures", "n2_cd015.pdf")) # abre um dispositivo gráfico (nesse caso: pdf)
par(mar=c(1,1,1,1), mfrow=c(2,1)) # parametros de visualização

for(i in 1:length(units[[2]])) # loop para exportação
{
  terra::plot(s, main=paste("BE", i))
  terra::plot(units[[2]][[i]], 
              col=rgb(1,0,0, alpha=units[[3]][[i]][match(units[[2]][[i]]$id, 
                                                   names(units[[3]][[i]]))]), add=TRUE)
}

dev.off() # fecha o dispositivo gráfico

###########################################################################
# Resultados da primeira premissa da vicariância finalizados --------------
###########################################################################

###########################################################################
# Se preparando para o teste da segunda premissa da vicariância -----------
###########################################################################

BEs.no.noise <- BEs[BEs$BEs!=0,] # removendo as espécies noise da tabela (caso tenham recarregado)
head(BEs.no.noise) # verificando o objeto criado
BEs.no.noise$binomial <- BEs.no.noise$species # duplicando a lista de espécies

# Para a segunda premissa, precisamos dividir o nome da espécie em "gênero" e "epiteto"
# É o que a função 'separate' faz:
a <- separate(data=BEs.no.noise, col="binomial", into=c("genus", "epithet"), sep=" ")
a

# Teste do qui-quadrado para o teste da segunda premissa ------------------

set.seed(42)
chisq <- comp.test(a$genus, a$BEs) #teste propriamente dito

# Para exportar o resultado do teste:
capture.output(chisq, file = here("outputs", "tests", "chisq_tet_genus.txt"))


# Acabou por aqui ---------------------------------------------------------