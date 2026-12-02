# Multivariate Statistical Methods: A Primer. 4th Edition
# Chapter 5. Measuring and testing multivariate distances
# Example 5.3: More on distances between samples of Egyptian skulls
# Mantel tests: 1) for the comparison between Penrose distances
# and time distances, and 2) for the comparison between Mahalanobis
# distances and time distances

# install.packages("biotools")   # Run once
library(biotools)
# install.packages("smsets")
library(smsets)

egyptian_skulls <- read.csv("Egyptian skulls.csv",header=TRUE)
attach(egyptian_skulls)
#  Creates a list containing the means of each variable, by Period
means.df <- aggregate(as.matrix(egyptian_skulls[,2:5]),list(Period), mean)
# Creates a list carrying the covariance matrix for all the variables, by Period
# Remark: Compared to Table 5.3, the ordering of samples here is:  3, 1, 2, 4, 5
covs.list <- by(egyptian_skulls[,2:5],Period,cov)
covs.list  
n <- nrow(egyptian_skulls)       ## Number of sampling units
p <- ncol(egyptian_skulls) - 1   ## Number of variables
Period <- as.factor(Period)
m <- nlevels(Period)    ## Number of groups
Period.list <- table(Period)  # Number of observations per Period
V.pool <- boxM(egyptian_skulls[,2:5], Period)$pooled  # Pooled Covariance matrix (Table 5.3)
V.pool   
P <- matrix(rep(0,m*m),nrow=m,ncol=m)  # Initializing Penrose's distance matrix
for (j in 1:m) 
    { for (i in 1:m) 
          { if (i==j) {P[i,i]=0 }  else
               { for (k in 1:p) {
                      P[i,j] <- P[i,j]+(((means.df[i,(k+1)]-means.df[j,(k+1)])^2)/(p*V.pool[k,k]))
                                }
               }
          }
}



# install.packages("smsets")
skulls_df <- as.data.frame(egyptian_skulls)
p_dist <- Penrose.dist(x = egyptian_skulls, group = "Period")
p_dist <- Penrose.dist(x = skulls_df, group = skulls_df$Period)
print(p_dist)


library(smsets)

# Calculate Penrose distances
p_dist <- Penrose.dist(
  x = egyptian_skulls,
  group = "Period"
)

# In order to get the same ordering of rows and columns as in Table 5.4
# the next four lines must be run once
P <- P[,c(2,3,1,4,5)]
P <- P[c(2,3,1,4,5),]
colnames(P) <- levels(Period)[c(2,3,1,4,5)]
rownames(P) <- levels(Period)[c(2,3,1,4,5)]
(P.Dist <- as.dist(P)) # Penrose distances (Table 5.4 (a))
#
#
# Mahalanobis distances, using function D2.dist from package "stats"
mahalanobis.dist <- as.matrix(D2.dist(means.df[,2:5], V.pool))
mahalanobis.dist <- mahalanobis.dist[c(2,3,1,4,5),]
mahalanobis.dist <- mahalanobis.dist[, c(2,3,1,4,5)]
colnames(mahalanobis.dist)=levels(Period)[c(2,3,1,4,5)]
rownames(mahalanobis.dist)=levels(Period)[c(2,3,1,4,5)]
(D.Dist <- as.dist(mahalanobis.dist)) # Mahalanobis distances (Table 5.4 (b))
#
# Creating the time matrix
T.Dist <- matrix(c(0.0,0.70,2.15,3.80,4.15,
                   0.70,0.0,1.45,3.10,3.45,
                   2.15,1.45,0.0,1.65,2.00,
                   3.80,3.10,1.65,0.0,0.35,
                   4.15,3.45,2.00,0.35,0.0),nrow=5,ncol=5)
colnames(T.Dist)=levels(Period)[c(2,3,1,4,5)]
rownames(T.Dist)=levels(Period)[c(2,3,1,4,5)]
T.Dist <- as.dist(T.Dist)
T.Dist
#
# Mantel test (generating all the elements of the randomization distribution)
# Function mantel from package "vegan"
# Before running library(vegan) make sure you have installed the package
library(vegan)
# Mantel test between Penrose and time distances with function mantel from vegan package
mantel(P.Dist, T.Dist)
# Mantel test between Mahalanobis and time distances with function mantel from vegan package
mantel(D.Dist, T.Dist)
#
# Mantel test (sampling the randomization distribution)
# Function mantel.rtest from package "ade4"
# Before running library(ade4) make sure you have installed the package
library(ade4)
# Mantel test between Penrose and time distances with function mantel.rtest from ade4 package
r1 <- mantel.rtest(P.Dist,T.Dist, nrepet = 9999)                                            
plot(r1, main="Mantel's test of Penrose distances vs. Time differences")
r1
# Mantel test between Mahalanobis and time distances with function mantel.rtest from ade4 package
r2 <- mantel.rtest(D.Dist,T.Dist, nrepet = 9999)                                            
plot(r2, main="Mantel's test of Mahalanobis distances vs. Time differences")
r2




# 1. Define the custom Penrose distance calculation function
penrose_distance <- function(data, group_var) {
  # Separate numeric variables and the grouping variable
  group_factor <- as.factor(data[[group_var]])
  numeric_data <- data[, sapply(data, is.numeric), drop = FALSE]
  
  # Calculate group means for each numeric variable
  group_means <- aggregate(. ~ group_factor, data = numeric_data, FUN = mean)
  rownames(group_means) <- group_means$group_factor
  group_means$group_factor <- NULL
  
  # Calculate overall common variance (pooled/average variance across groups)
  # Penrose's distance assumes independent variables with common variance Vk
  variances <- aggregate(. ~ group_factor, data = numeric_data, FUN = var)
  variances$group_factor <- NULL
  V_k <- colMeans(variances, na.rm = TRUE)
  
  # Setup the distance matrix output
  levels_list <- levels(group_factor)
  n_groups <- length(levels_list)
  p <- ncol(numeric_data) # number of variables
  dist_matrix <- matrix(0, nrow = n_groups, ncol = n_groups, 
                        dimnames = list(levels_list, levels_list))
  
  # Loop to calculate the Penrose distance between all pairs
  for (i in 1:n_groups) {
    for (j in i:n_groups) {
      diff_sq <- (group_means[i, ] - group_means[j, ])^2
      p_dist <- sum(diff_sq / (p * V_k))
      dist_matrix[i, j] <- p_dist
      dist_matrix[j, i] <- p_dist # symmetric
    }
  }
  
  return(as.dist(dist_matrix))
}

# 2. Test it using your skulls data
library(smsets)
data(skulls)

# Compute the matrix cleanly without internal package errors
p_dist_clean <- penrose_distance(data = skulls, group_var = "Period")
print(p_dist_clean)


##
install.packages("vegan")
library(vegan)
# Setup reproducible dummy data (10 sites)
set.seed(42)
species_data <- matrix(rpois(100, lambda = 5), nrow = 10)
env_data     <- data.frame(temperature = rnorm(10, mean = 20, sd = 2),
                           pH = rnorm(10, mean = 7, sd = 0.5))

# Calculate distance matrices
# 1. Species dissimilarity using Bray-Curtis
spec_dist <- vegdist(species_data, method = "bray")

# 2. Environmental distance using Euclidean distance
env_dist  <- dist(env_data, method = "euclidean")

# Run a standard Pearson Mantel test with 999 permutations
mantel_result <- mantel(spec_dist, env_dist, method = "pearson", permutations = 999)

# View the output
print(mantel_result)


