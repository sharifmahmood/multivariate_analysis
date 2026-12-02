# Load necessary libraries
library(ggplot2)
library(readr)

# Set working directory and read the data
sales <- read.csv("sales.csv")

# Define the two variable sets
X <- sales[, c("growth", "profit", "new")]
Y <- sales[, c("create", "mech", "abs", "math")]

# Perform canonical correlation analysis
cca_result <- cancor(X, Y)

?cancor

# View canonical correlations
print(cca_result$cor)

# Canonical correlations
cca_result$cor

# Canonical coefficients for X
cca_result$xcoef

# Canonical coefficients for Y
cca_result$ycoef

# Calculate canonical variates
U <- as.matrix(X) %*% cca_result$xcoef

V <- as.matrix(Y) %*% cca_result$ycoef

# Display first few observations
head(U)
head(V)

# Correlation between canonical variates
round(cor(U, V), 3)

# Combine into a data frame for plotting
canout <- data.frame(sales1 = sales_canon[,1], scores1 = scores_canon[,1])

# Plot the first canonical variates
ggplot(canout, aes(x = scores1, y = sales1)) +
  geom_point() +
  theme_minimal() +
  labs(title = "Canonical Correlation Analysis - Sales Data",
       x = "Test Scores Canonical Variable 1",
       y = "Sales Canonical Variable 1")

# Note: The first canonical correlation does not mean that every variable
# in Set X is strongly correlated with every variable in Set Y. 
# It measures the strongest relationship between two optimally constructed 
# linear combinations of the sets.

# Install package if necessary
# install.packages("CCP")
library(CCP)

# Canonical correlation significance tests
p.asym(
  rho = cca_result$cor,
  N = nrow(X),
  p = ncol(X),
  q = ncol(Y),
  tstat = "Wilks"
)

# Create plotting data
cca_data <- data.frame(
  U1 = U[, 1],
  V1 = V[, 1]
)

# Plot
library(ggplot2)

# Create plotting data
cca_data <- data.frame(
  U1 = U[, 1],
  V1 = V[, 1]
)

ggplot(cca_data, aes(x = U1, y = V1)) +
  geom_point(size = 3, color = "blue") +
  geom_smooth(method = "lm", se = FALSE,
              color = "red") +
  labs(
    title = "First Pair of Canonical Variates",
    x = "First Canonical Variate (U1)",
    y = "First Canonical Variate (V1)"
  ) +
  theme_minimal()


# Canonical loadings
loadings_X <- cor(X, U)
loadings_Y <- cor(Y, V)

loadings_X
loadings_Y

#########

## signs of results are random
pop <- LifeCycleSavings[, 2:3]
oec <- LifeCycleSavings[, -(2:3)]
cancor(pop, oec)

#########

butterfly <- read.csv("Butterfly colonies.csv", header = T)
butterfly$PFPGi0.40_60 <- butterfly$PFPGi0.40 + butterfly$PFPGi0.60

head(butterfly)
## X1 = altitude, X2 = annual precipitation, 
# X3 = annual maximum temperature, and X4 = annual minimum temperature

X_vars <- butterfly[, c("Altitude", "Ann.Prec", "Max.Temp","Min.Temp")]
Y_vars <- butterfly[,c("PFPGi0.40_60","PFPGi0.80","PFPGi1.00",
                       "PFPGi1.16")]

A = cor(X_vars, X_vars)
C = cor(X_vars, Y_vars)
B = cor(Y_vars, Y_vars)

# Perform canonical correlation analysis
cca_result <- cancor(X_vars, Y_vars)
cca_result

# Compute canonical variates (scores)
X_canon <- as.matrix(X_vars) %*% cca_result$xcoef
Y_canon <- as.matrix(Y_vars) %*% cca_result$ycoef

plot(X_canon[,1], Y_canon[,1], pch = 20, 
     xlab = expression(U[1]), ylab = expression(V[1]))

# Add labels to each point
text(X_canon[,1], Y_canon[,1], labels = butterfly[,1], 
     pos = 4, cex = 0.7, col = "darkblue")

cor(X_canon, X_vars)
cor(Y_canon, Y_vars)

## You may also use cca 
library(yacca)
cca(X_vars, Y_vars, xscale=TRUE, yscale=TRUE)
