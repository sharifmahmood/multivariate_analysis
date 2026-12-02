# setwd(~/Desktop)
measure <- read.csv("measure.csv", header = T)

measure_scaled <- scale(measure[, c("chest", "waist", "hips")])

dm <- dist(measure_scaled[, c("chest", "waist", "hips")])
round(dm, 2)

# Hierarchical clustering
cs <- hclust(dm, method = "single")
cs
rect.hclust(cc, k=3)
plot(cs, xlab = "Observations", ylab = "Height", sub = "", cex = 0.6)
rect.hclust(cs, k=2)
cc <- hclust(dm, method = "complete")
plot(cc, xlab = "Observations", ylab = "Height", sub = "", cex = 0.6)
rect.hclust(cc, k=2)
plot(ca <- hclust(dm, method = "average"))
rect.hclust(ca, k=2)

# Divide dendrogram into 3 clusters
cs_clusters <- cutree(cs, 3)
cs_clusters
table(cs_clusters)

cc_clusters <- cutree(cc, 3)
cc_clusters
ca_clusters <- cutree(ca, 2)
ca_clusters


###########################
# Standardize the variables

# Apply K-means clustering with 3 clusters
set.seed(123)

km <- kmeans(measure_scaled,
             centers = 3,
             nstart = 25)

# Display results
km
# Cluster membership
km$cluster

# Cluster centers
km$centers

# Number of observations in each cluster
km$size

# Within-cluster sum of squares
km$tot.withinss

# Calculate WSS for K = 1 to 10
set.seed(123)

wss <- sapply(1:10, function(k) {
  kmeans(measure_scaled,
         centers = k,
         nstart = 25)$tot.withinss
})

# Plot the Elbow Method
plot(1:10, wss,
     type = "b",
     pch = 19,
     xlab = "Number of Clusters (K)",
     ylab = "Within-Cluster Sum of Squares",
     main = "Elbow Method")

########################################################################
########################################################################
## 2nd example

# Standardize variables
set.seed(123)
data(USArrests) # Load data
arrests_scaled <- scale(USArrests) # scale

# Standardize variables
arrests_scaled <- scale(USArrests)
arrests_km <- kmeans(arrests_scaled, centers = 4, nstart = 25)

arrests_km$cluster # Examine cluster membership
arrests_km$size # Compare cluster sizes
arrests_km$centers # Examine cluster centers

# Compare clusters with state characteristics
aggregate(USArrests, by = list(Cluster = arrests_km$cluster), FUN = mean)

wss <- sapply(1:10, function(k) {
  kmeans(arrests_scaled, centers = k, nstart = 25)$tot.withinss
})

# Plot the Elbow Method
plot(1:10, wss, type = "b", pch = 19,
     xlab = "Number of Clusters (K)",
     ylab = "Within-Cluster Sum of Squares",
     main = "Elbow Method")

#####################
#####################
library(cluster)
library(fpc)
# Standardize the USArrests data
arrests_scaled <- scale(USArrests)

# Calculate Euclidean distance matrix
d <- dist(arrests_scaled)
library(cluster)
library(fpc)

set.seed(123)

k <- 2:10

# Create storage for results
silhouette_avg <- numeric(length(k))
dunn_index <- numeric(length(k))

d <- dist(arrests_scaled) # Calculate Euclidean distance matrix

# Evaluate each clustering solution
for (i in seq_along(k)) {
  k_i <- k[i]
  arrests_km <- kmeans(arrests_scaled, centers = k_i,
                       nstart = 25)   # K-means clustering
  sil <- silhouette(arrests_km$cluster, d)   # Silhouette index
  silhouette_avg[i] <- mean(sil[, 3])
  
  stats <- cluster.stats(d, arrests_km$cluster) # Dunn index
  dunn_index[i] <- stats$dunn
}

# Combine results
cluster_results <- data.frame(
  Clusters = k,
  Silhouette = silhouette_avg,
  Dunn = dunn_index
)

print(cluster_results)

par(mfrow = c(1, 2))

plot(k, silhouette_avg,
     type = "b", pch = 19, col = "blue",
     xlab = "Number of Clusters (K)",
     ylab = "Average Silhouette Width",
     main = "Silhouette Index")

plot(k, dunn_index,
     type = "b", pch = 19, col = "red",
     xlab = "Number of Clusters (K)",
     ylab = "Dunn Index",
     main = "Dunn Index")

par(mfrow = c(1, 1))

## Interpretation
# Silhouette: Select the K with the largest average silhouette value.
# Dunn: Select the K with the largest Dunn index.
# Elbow: Look for the point where additional clusters produce diminishing reductions in within-cluster variation.

