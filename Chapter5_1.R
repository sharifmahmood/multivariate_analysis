# Multivariate Statistical Methods: A Primer. 4th Edition
# Chapter 5. Measuring and testing multivariate distances
# Example 5.1: Distances between dogs and related species
#
canines <- read.csv("Prehistoric dogs.csv",header=TRUE)
attach(canines)
# Standardization of the canine data
matstdcan <- scale(canines[,-1])      # scale function standaridizes data
stdcanprt <- round(matstdcan, digits=2)
stdcanprt

dist1can <- dist(matstdcan, method = "euclidean")
# class of dist1can is "dist". It needs to be converted into "matrix" class
Stddistmat1 <- print(as.matrix(dist1can), digits=2) 
#
detach(canines)
# 
# End of the sript