library(ggplot2)
library(flexclust)
library(factoextra)

data("iris")

iristrain <- iris[, -5]

ggplot() +
  geom_point(data = iris,
             aes(Sepal.Length, Sepal.Width, colour = Species)) +
  labs(x = "Sepal Length", y = "Sepal Width", title = "Raw data")

fviz_nbclust(iristrain, FUNcluster = kmeans, method = "wss", k.max = 10) +
  geom_vline(xintercept = 3, linetype = 2)

kmeansfitfinal <- kmeans(iristrain, centers = 3, nstart = 100)

centroids <- as.data.frame(kmeansfitfinal$centers)
cluster_map <- data.frame(
  cluster = kmeansfitfinal$cluster,
  species = iris[, "Species"]
)
majority_species <- table(cluster_map$cluster, cluster_map$species)
centroids$Species <- apply(majority_species, 1, function(x) colnames(majority_species)[which.max(x)])

ggplot() +
  geom_point(data = iris,
             aes(Sepal.Length, Sepal.Width, colour = Species)) +
  geom_point(data = centroids,
             aes(Sepal.Length, Sepal.Width, colour = Species),
             shape = 24, size = 4, stroke = 1.5) +
  labs(x = "Sepal Length", y = "Sepal Width", title = "K-means Clustering applied", subtitle = "Centroids are shown below using triangles")

majority_species

iter <- list(iter = 100)

kmediansfitfinal <- stepFlexclust(iristrain,
                                  k = 3,
                                  nrep = 100,
                                  family = kccaFamily("kmedians"),
                                  control = iter)

str(kmediansfitfinal)

medcentroids <- as.data.frame(kmediansfitfinal@centers)
cluster_map_med <- data.frame(
  cluster = kmediansfitfinal@cluster,
  species = iris[, "Species"]
)
majority_species_med <- table(cluster_map_med$cluster, cluster_map_med$species)
medcentroids$Species <- apply(majority_species_med, 1, function(x) colnames(majority_species_med)[which.max(x)])

ggplot() +
  geom_point(data = iris,
             aes(Sepal.Length, Sepal.Width, colour = Species)) +
  geom_point(data = medcentroids,
             aes(Sepal.Length, Sepal.Width, colour = Species),
             shape = 24, size = 4, stroke = 1.5) +
  labs(x = "Sepal Length", y = "Sepal Width", title = "K-medians Clustering applied", subtitle = "Centroids are shown below using triangles")


get_kmedians_cost <- function(k) {
  model <- stepFlexclust(iristrain, 
                         k = k, 
                         nrep = 10,
                         family = kccaFamily("kmedians"), 
                         control = list(iter = 100),
                         verbose = FALSE)
  
  return(info(model, "distsum"))
}

# k = 1 case; flexclust does not allow you to input this
median <- apply(iristrain, 2, median)
loss_k1 <- sum(abs(sweep(iristrain, 2, median, "-")))

set.seed(2025)
k_values <- 2:10
tot.man.dists <- sapply(k_values, get_kmedians_cost)

elbow <- data.frame(k = c(1, k_values), cost = c(loss_k1, tot.man.dists))

ggplot(elbow, aes(x = k, y = cost)) +
  geom_line(colour = "steelblue", linewidth = 1.2) +
  geom_vline(xintercept = 3, linetype = 2) +
  scale_x_continuous(breaks = 1:10) +
  labs(title = "Optimal number of clusters", y = "Total Within Manhattan Distances", x = "Number of clusters k") +
  theme_minimal()

majority_species_med
