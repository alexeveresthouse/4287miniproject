library(ggplot2)
library(flexclust)
library(factoextra)

load("tumor_tissue.rda")

tumor_tissue[, 2:2001] <- scale(tumor_tissue[, 2:2001])
tumortrain <- tumor_tissue[, -1]

ggplot() +
  geom_point(data = tumor_tissue,
             aes(X1, X2, colour = Y)) +
  labs(x = "x1", y = "x2", title = "Raw tumour data")

fviz_nbclust(tumortrain, FUNcluster = kmeans, method = "wss", k.max = 10) +
  geom_vline(xintercept = 5, linetype = 2)

kmeansfitfinal <- kmeans(tumortrain, centers = 5, nstart = 100)

centroids <- as.data.frame(kmeansfitfinal$centers)
cluster_map <- data.frame(
  cluster = kmeansfitfinal$cluster,
  type = tumor_tissue[, 1]
)
majority_type <- table(cluster_map$cluster, cluster_map$type)
centroids$type <- apply(majority_type, 1, function(x) colnames(majority_type)[which.max(x)])

tumor_tissue$predicted <- centroids$type[kmeansfitfinal$cluster]
conf_matrix <- table(Predicted = tumor_tissue$predicted, Actual = tumor_tissue$Y)
conf_matrix
