# setwd()
rm(list = ls())
X <- iris[, 1:4]
X_scaled <- scale(X)

# Calculate pairwise Euclidean distances
D <- dist(X_scaled)
as.matrix(D)[1:5, 1:5]

mds_classical <- cmdscale(D, k = 2, eig = TRUE)
mds_points <- as.data.frame(mds_classical$points)
colnames(mds_points) <- c("Dim1", "Dim2")
mds_points

mds_points$Species <- iris$Species

library(ggplot2)

ggplot(mds_points, aes(x = Dim1, y = Dim2, color = Species)) +
  geom_point(size = 3, alpha = 0.8) +
  labs(
    title = "Classical MDS: Iris Data",
    x = "MDS Dimension 1",
    y = "MDS Dimension 2",
    color = "Species"
  ) + theme_minimal() 

# Eigenvalues from classical MDS
mds_classical$eig
eig <- mds_classical$eig
positive_eig <- eig[eig > 0]

positive_eig / sum(positive_eig)
sum(positive_eig[1:2]) / sum(positive_eig)

################################################################################################
################################################################################################
library(ggplot2)

eurodist

# Classical MDS
mds_classical <- cmdscale(eurodist, k = 2, eig = TRUE)
delta <- as.vector(as.dist(eurodist)) # Original distances
# Extract 2-dimensional coordinates
mds_coordinates <- mds_classical$points
d <- as.vector(dist(mds_coordinates)) # Distances in the 2-dimensional configuration

# Calculate Stress-1
stress_classical <- sqrt(
  sum((d - delta)^2) / sum(d^2)
)
stress_classical

# Create data frame
mds_data <- as.data.frame(mds_classical$points)
colnames(mds_data) <- c("Dim1", "Dim2")
mds_data$City <- attr(eurodist, "Labels")

# Plot
ggplot(mds_data, aes(x = Dim1, y = Dim2)) +
  geom_point(color = "green", size = 2) +
  geom_text(aes(label = City),
            size = 3,
            vjust = -0.8) +
  labs(
    title = "Classical MDS",
    x = "Dimension 1",
    y = "Dimension 2"
  ) +
  theme_minimal() 

##########
library(MASS)

# Nonmetric MDS
mds_nonmetric <- isoMDS(eurodist, k = 2)

mds_nonmetric$stress
# Create data frame
nonmds_data <- as.data.frame(mds_nonmetric$points)
colnames(nonmds_data) <- c("Dim1", "Dim2")
nonmds_data$City <- attr(eurodist, "Labels")
mds_nonmetric$stress

# Plot
ggplot(nonmds_data, aes(x = Dim1, y = Dim2)) +
  geom_point(color = "blue", size = 2) +
  geom_text(aes(label = City),
            size = 3,
            vjust = -0.8) +
  labs(title = "Nonmetric MDS", x = "Dimension 1", y = "Dimension 2") +
  theme_minimal() 
