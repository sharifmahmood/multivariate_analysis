library(MASS)

attach(iris)

cor(iris[,1:4])

tapply(Sepal.Length, Species, mean)

agg <- aggregate(iris[,1:4], by = list(iris[,5]), FUN = mean)

agg

species_colors <- c("black", "red", "green")

parcoord(agg[, 2:5], lty = 1, col = species_colors)


parcoord( agg[, 2:5], col = 1:3, lty = 1)

legend( "topright", legend = agg$Group.1, col = 1:3, lty = 1)

species_colors <- c("black", "red", "green")

plot(iris$Sepal.Length, iris$Sepal.Width, 
     pch = 20, col = as.numeric(iris$Species), 
     xlab = "Sepal Length", ylab = "Sepal Width",
     main = "Sepal Length vs Sepal Width (Colored by Species)")

legend("topright", legend = levels(iris$Species), 
       col = 1:3, pch = 20, title = "Species")


iris_means <- aggregate(. ~ Species, data = iris, FUN = mean)



library(MASS)
parcoord(iris[,1:4], col = as.numeric(iris$Species), lty = 1)
legend("topright", legend=levels(iris$Species), col=1:3, lty=1)

library(scatterplot3d)

# 3D Scatter Plot with Petal.Length, Petal.Width, Sepal.Length
scatterplot3d(iris$Petal.Length, iris$Petal.Width, iris$Sepal.Length,
              color = as.numeric(iris$Species), pch = 19,
              main = "3D Scatterplot of Iris Dataset",
              xlab = "Petal Length", ylab = "Petal Width", zlab = "Sepal Length")



##################
# Compute means
iris_means <- aggregate(. ~ Species, data = iris, FUN = mean)

# Profile plot
matplot(t(iris_means[-1]), type = "b", lty = 1, pch = 19, col = 1:3,
        xaxt = "n", xlab = "Variable", ylab = "Mean Value",
        main = "Profile Plot of Iris Dataset")


# Add labels & legend
axis(1, at = 1:4, labels = colnames(iris_means)[-1])
legend("topright", legend = iris_means$Species, col = 1:3, lty = 1, pch = 19)

###################

species_colors <- c("black", "red", "green")

# Create the pairplot with species colors
pairs(iris[1:4], pch=21, bg=species_colors[unclass(iris$Species)])

# Allow plotting outside margins
par(xpd = TRUE)

# Manually specify coordinates to place the legend outside
legend("bottomright", inset = c(0.01, 0.01), bty = "n",
       legend = levels(iris$Species), col = species_colors, pch = 19)

#############

library(ggplot2)
library(dplyr)
library(tidyr)

# Compute mean values for each species
iris_means <- iris %>%
  group_by(Species) %>%
  summarise(across(where(is.numeric), mean)) %>%
  pivot_longer(-Species, names_to = "Variable", values_to = "Mean_Value")

# Profile plot
ggplot(iris_means, aes(x = Variable, y = Mean_Value, group = Species, color = Species)) +
  geom_line(size = 1) +
  geom_point(size = 3) +
  theme_minimal() +
  labs(title = "Profile Plot of Iris Dataset",
       x = "Variable",
       y = "Mean Value")


# Load necessary libraries
library(ggplot2)
library(class)  # For KNN
library(dplyr)  # For data manipulation

# Load iris dataset
data(iris)

# Prepare data: Only Sepal.Length and Sepal.Width for 2D visualization
iris_subset <- iris[, c("Sepal.Length", "Sepal.Width", "Species")]

# Scale features (optional but recommended for KNN)
iris_scaled <- iris_subset %>%
  mutate(across(c(Sepal.Length, Sepal.Width), scale))

# Create a grid for decision boundary
x_min <- min(iris_scaled$Sepal.Length) - 0.5
x_max <- max(iris_scaled$Sepal.Length) + 0.5
y_min <- min(iris_scaled$Sepal.Width) - 0.5
y_max <- max(iris_scaled$Sepal.Width) + 0.5

# Generate a fine grid of points
grid <- expand.grid(Sepal.Length = seq(x_min, x_max, length.out = 100),
                    Sepal.Width = seq(y_min, y_max, length.out = 100))

# Predict class for each grid point using KNN
knn_pred <- knn(train = iris_scaled[, 1:2], 
                test = grid, 
                cl = iris_scaled$Species, 
                k = 5)  # k = 5

# Convert prediction results to a dataframe
grid_df <- cbind(grid, Species = knn_pred)

# Plot decision boundary using ggplot2
ggplot() +
  geom_tile(data = grid_df, aes(x = Sepal.Length, y = Sepal.Width, fill = Species), alpha = 0.3) +
  geom_point(data = iris_scaled, aes(x = Sepal.Length, y = Sepal.Width, color = Species), size = 2) +
  scale_fill_manual(values = c("red", "blue", "green")) +
  scale_color_manual(values = c("red", "blue", "green")) +
  labs(title = "KNN Classification on Iris Dataset (k = 5)",
       x = "Sepal Length (scaled)",
       y = "Sepal Width (scaled)") +
  theme_minimal()


################

# library
library(rgl)

# This is to output a rgl plot in a rmarkdown document.
# setupKnitr()

# Data: the iris data is provided by R
data <- iris

# Add a new column with color
mycolors <- c('royalblue1', 'darkcyan', 'oldlace')
data$color <- mycolors[ as.numeric(data$Species) ]

# Plot
plot3d( 
  x=data$`Sepal.Length`, y=data$`Sepal.Width`, z=data$`Petal.Length`, 
  col = data$color, 
  type = 's', 
  radius = .1,
  xlab="Sepal Length", ylab="Sepal Width", zlab="Petal Length")

# To display in an R Markdown document:
# rglwidget()

# To save to a file:
htmlwidgets::saveWidget(rglwidget(width = 520, height = 520), 
                        file = "HtmlWidget/3dscatter.html",
                        libdir = "libs",
                        selfcontained = FALSE
)


## Staked Bar Plot
agg <- aggregate(iris[, 1:4], by = list(Species = iris$Species),
                 FUN = mean)

agg

barplot(
  t(agg[, 2:5]),
  beside = TRUE,
  col = 2:5, 
  names.arg = agg$Species,
  main = "Mean Iris Measurements by Species",
  xlab = "Species",
  ylab = "Mean Measurement"
)

legend(
  "topright",
  legend = colnames(agg[, 2:5]),
  fill = 2:5
)

