# Cargamos las librerías necesarias.
# Se incluyen paquetes para:
# - manipulación y visualización
# - clustering particional y jerárquico
# - métricas de validación
# - representación gráfica de dendrogramas
list.of.packages <- c(
  "dplyr", "fpc", "reshape2", "tidyr", "ggplot2", "stats", 
  "cluster", "factoextra", "colorspace", "patchwork", 
  "tidyverse", "ggpubr", "NbClust", "HDclassif", "clustMixType", 
  "clusterSim", "pracma", "DataVisualizations", "entropy",
  "clevr", "dendextend", "ggdendro", "gridExtra"
)

new.packages <- list.of.packages[!(list.of.packages %in% installed.packages()[, "Package"])]
if (length(new.packages) > 0) {
  install.packages(new.packages)
}

invisible(lapply(list.of.packages, require, character.only = TRUE))
rm(list.of.packages, new.packages)

##############################################################

#READ BD
setwd("C:/Users/Usuario/Downloads");
dades <- read.csv("spotify_songs_preprocessed.csv",header=T,sep=",");
attach(dades)

# Identificamos el tipo de las variables para separar correctamente
# las cuantitativas de las categóricas.
tipo <- sapply(dades, class)

varNum <- names(tipo)[which(tipo %in% c("integer", "numeric"))]
varNum <- varNum[which(!varNum %in% c("Customer.ID"))]

varCat <- names(tipo)[which(tipo %in% c("character", "factor"))]

# Creamos una copia de trabajo
data <- dades

##############################################################
##############################################################

# MÉTODOS PARTICIONALES

# Escalamos las variables numéricas para que todas contribuyan de forma comparable.
# Este paso es especialmente importante en métodos basados en distancias.
data <- scale(data[, varNum], center = TRUE, scale = TRUE)
str(data)

##############################################################

# Calcular distancia euclídea
mat_dist <- dist(x = data, method = "euclidean")
round(as.matrix(mat_dist)[1:5, 1:5], 2)

# Calcular la distancia basada en la correlación de Pearson
mat_dist <- get_dist(x = data, method = "pearson")
round(as.matrix(mat_dist)[1:5, 1:5], 2)

# Esto es equivalente a 1 - correlación de Pearson
# round(1 - cor(x = t(data), method = "pearson"), 2)[1:5, 1:5]

##############################################################

# KMEANS
set.seed(1624)
(km_clusters <- kmeans(x = data, centers = 4, nstart = 50, trace = FALSE))

##############################################################

# Determinar y visualizar el número óptimo de clusters
# Método del codo
fviz_nbclust(data, kmeans, method = "wss") +  
  labs(subtitle = "Elbow method")


# Método de la silueta
fviz_nbclust(data, kmeans, method = "silhouette") + 
  labs(subtitle = "Silhouette method")

sil <- silhouette(km_clusters[["cluster"]], dist(data))
fviz_silhouette(sil)


# Método de Calinski-Harabasz
(CH4 <- calinhara(data, km_clusters[["cluster"]]))

##############################################################

# KMEANS, repetido para K diferente según graficos (K =  3)
set.seed(1624)
(km_clusters <- kmeans(x = data, centers = 3, nstart = 50, trace = FALSE))

# Método de la silueta
sil <- silhouette(km_clusters[["cluster"]], dist(data))
fviz_silhouette(sil)

# Método de Calinski-Harabasz
(CH4 <- calinhara(data, km_clusters[["cluster"]]))

##############################################################

# Recuperamos PCA para la representación gráfica
#VARIABLES FOR PCA (NUMERIC)
variables <- c("danceability", "energy", "loudness",
"speechiness", "acousticness", "instrumentalness", "liveness",
"valence", "tempo", "duration_ms")
dcon<-dades[,variables]

#ASSUMING THERE ARE NO MISSING VALUES
#PCA for dcon
pc1 <- prcomp(dcon, scale=TRUE)

#DIMENSIONS 80% OF INERCIA
nd = 8

#PREPARING PCA DATA FOR REPRESENTATION
Psi = pc1$x[,1:nd]
iden = row.names(dcon)
etiq = names(dcon)
ze = rep(0,length(etiq))
Phi = cor(dcon,Psi)

##############################################################

eje1 <- 1
eje2 <- 2

# Representación gráfica
fviz_cluster(
  #list(data = data, cluster = km_clusters[["cluster"]]), 
  list(data = Psi[,c(eje1,eje2)], cluster = km_clusters[["cluster"]]), 
  ellipse.type = "norm",
  geom = "point",
  stand = FALSE,
  palette = "jco", 
  ggtheme = theme_classic()
) 

##############################################################

# Automatización de la detección del número de clusters
#NbClust::NbClust(data, diss = NULL, distance = "euclidean", min.nc = 2, 
#                 max.nc = 15, method = "kmeans")


##############################################################
##############################################################

# MÉTODOS JERÁRQUICOS DATOS NUMÉRICOS

# Calcular distancia euclídea
dataNum <- dades[, varNum]
distancia <- dist(dataNum, method = "euclidean")

##############################################################

### Función para convertir hclust a ggplot
plot_dendrogram <- function(hclust_obj, method_name) {
  dendro_data <- ggdendro::dendro_data(hclust_obj)
  
  ggplot(ggdendro::segment(dendro_data)) +
    geom_segment(aes(x = x, y = y, xend = xend, yend = yend)) +
    theme_minimal() +
    ggtitle(method_name) +
    theme(
      axis.text = element_blank(),
      axis.ticks = element_blank(),
      axis.title = element_blank(),
      panel.grid = element_blank()
    )
}

# Generar agrupaciones
agrSingle <- hclust(distancia, method = "single")
agrComplete <- hclust(distancia, method = "complete")
agrAverage <- hclust(distancia, method = "average")
agrMcquitty <- hclust(distancia, method = "mcquitty")
agrMedian <- hclust(distancia, method = "median")
agrCentroid <- hclust(distancia, method = "centroid")
agrWard <- hclust(distancia, method = "ward.D2")

### Lista de dendrogramas con nombres
dendrograms <- list(
  plot_dendrogram(agrSingle, "Single"),
  plot_dendrogram(agrComplete, "Complete"),
  plot_dendrogram(agrAverage, "Average"),
  plot_dendrogram(agrMcquitty, "McQuitty"),
  plot_dendrogram(agrMedian, "Median"),
  plot_dendrogram(agrCentroid, "Centroid"),
  plot_dendrogram(agrWard, "Ward.D2")
)

### Mostrar todos los dendrogramas en una cuadrícula
gridExtra::grid.arrange(grobs = dendrograms, ncol = 3)

##############################################################

# Representación gráfica de la agrupación WARD.D2
plot(agrWard, main = "H.Clustering with euclidean distance and method WARD")
rect.hclust(agrWard, k = 3, border = 3)
plot(agrWard, main = "H.Clustering with euclidean distance and method WARD")
rect.hclust(agrWard, k = 7, border = 3)

##############################################################
##############################################################

# MÉTODOS JERÁRQUICOS DATOS MIXTOS

for (vC in varCat) {
  dades[, vC] <- as.factor(as.character(dades[, vC]))
}

dissimMatrix <- daisy(dades[, c(varNum, varCat)], metric = "gower", stand = TRUE)

distMatrix <- dissimMatrix^2

##############################################################

# Generar agrupaciones
agrSingle <- hclust(distMatrix, method = "single")
agrComplete <- hclust(distMatrix, method = "complete")
agrAverage <- hclust(distMatrix, method = "average")
agrMcquitty <- hclust(distMatrix, method = "mcquitty")
agrMedian <- hclust(distMatrix, method = "median")
agrCentroid <- hclust(distMatrix, method = "centroid")
agrWard <- hclust(distMatrix, method = "ward.D2")

### Lista de dendrogramas con nombres
dendrograms <- list(
  plot_dendrogram(agrSingle, "Single"),
  plot_dendrogram(agrComplete, "Complete"),
  plot_dendrogram(agrAverage, "Average"),
  plot_dendrogram(agrMcquitty, "McQuitty"),
  plot_dendrogram(agrMedian, "Median"),
  plot_dendrogram(agrCentroid, "Centroid"),
  plot_dendrogram(agrWard, "Ward.D2")
)

### Mostrar todos los dendrogramas en una cuadrícula
gridExtra::grid.arrange(grobs = dendrograms, ncol = 3)

##############################################################

info <- data.frame(metricas = c("Single", "Complete", "Average", "McQuitty", "Median", 
                        "Centroid", "Ward"), 
           correlaciones = c(cor(distMatrix, cophenetic(agrSingle)), 
                             cor(distMatrix, cophenetic(agrComplete)), 
                             cor(distMatrix, cophenetic(agrAverage)), 
                             cor(distMatrix, cophenetic(agrMcquitty)), 
                             cor(distMatrix, cophenetic(agrMedian)), 
                             cor(distMatrix, cophenetic(agrCentroid)), 
                             cor(distMatrix, cophenetic(agrWard))))

(info <- info[order(info$correlaciones, decreasing = TRUE), ])

##############################################################

# De los resultados, representar gráficamente Average con K=3 y Ward con K=7
plot(agrAverage, main = "H.Clustering with Gower distance and method Average")
rect.hclust(agrAverage, k = 3, border = 3)
plot(agrWard, main = "H.Clustering with Gower distance and method WARD")
rect.hclust(agrWard, k = 7, border = 3)

##############################################################

# Cortar dendogramas

# Con gràfica
d <- daisy(dades[, c(varNum, varCat)], metric = "gower", stand = TRUE)^2
h1 <- hclust(d, method = "ward.D2")
plot(h1)
abline(h = 0.975, col = "red", lty = 2)
abline(h = 1.3, col = "green", lty = 2)
abline(h = 1.75, col = "blue", lty = 2)

##############################################################

# Con heurística
head(h1[["height"]], n = 20)
barplot(h1[["height"]])

suggested.level <- function(hc, min = 3, max = 10){
  if(min < 2) stop("Min should be equal or higher than 2")
  intra <- rev(cumsum(hc[["height"]]))
  quot <- intra[min:(max)]/intra[(min - 1):(max - 1)]
  nb.clust <- which.min(quot) + min - 1
  return(nb.clust)
}

suggested.level(h1)

# Sugerido K=3
plot(h1)
abline(h = 1.75, col = "blue", lty = 2)

##############################################################

# Etiquetado de los resultados del clustering (con K=3 sugerido)
as.dendrogram(h1) %>% set("branches_k_color", k = 3) %>% plot()

k <- 3
cut_k <- cutree(h1, k)
head(cut_k, n = 40)

##############################################################

# Validación de los cortes realizados (NO válido sobre datos mixtos)
fpc::cluster.stats(d, clustering = as.numeric(cut_k))

##############################################################

# Sugerido para Ward K=7
plot(h1)
abline(h = 0.975, col = "blue", lty = 2)

##############################################################

# Etiquetado de los resultados del clustering (con K=7 sugerido para Ward)
as.dendrogram(h1) %>% set("branches_k_color", k = 7) %>% plot()

k <- 7
cut_k <- cutree(h1, k)
head(cut_k, n = 40)

##############################################################




