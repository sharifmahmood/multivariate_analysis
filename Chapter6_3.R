
euroemp <- read.csv("Euroemp.csv",header=TRUE)
attach(euroemp)
# Correlations between the nine industry groups (variables) (Table 6.5)
cor(euroemp[-c(1,2)])

euroemp_pca <- prcomp(euroemp[-c(1,2)],scale=TRUE)
summary(euroemp_pca)

# Extract the eigenvalues from the PCA object
eigenvalues <- euroemp_pca$sdev^2

# Create a scree plot
plot(eigenvalues, type = "b",
     xlab = "Principal Component",
     ylab = "Eigenvalue")

# Add a line at y = 1 to indicate the elbow
abline(v = 6, col = "red")

#
# A table containing eigenvalues and %'s accounted, follows
(eigen_euroemp <- euroemp_pca$sdev^2)            # Eigenvalues are the sdev^2
names(eigen_euroemp) <- paste("PC",1:9,sep="")
eigen_euroemp
sumlambdas <- sum(eigen_euroemp)
propvar <- eigen_euroemp/sumlambdas
cumvar_euroemp <- cumsum(propvar)
matlambdas <- rbind(eigen_euroemp,propvar,cumvar_euroemp)
rownames(matlambdas) <- c("Eigenvalues","Prop. variance","Cum. prop. variance")
# Printing table of eigenvalues and their contribution to the total variance
round(matlambdas,4)
# Showing the eigenvectors    
euroemp_pca$rotation
# The print method below is the same as  euroemp_pca$sdev and 
# euroemp_pca$rotation printed together
print(euroemp_pca)     #
# Sample scores stored in euroemp_pca$x
euroemp_pca$x
# Identifying the scores by country
eurotyp_pca <- data.frame(euroemp_pca$x)
eurotyp_pca
# Plotting the scores for the first and second components
# This plot is similar to Figure 6.2
plot(eurotyp_pca$PC1, eurotyp_pca$PC2, type="n", 
     xlab="PC1", ylab="PC2", main="Figure 6.2 (signs reversed)")
text(eurotyp_pca$PC1, eurotyp_pca$PC2,labels=rownames(euroemp), cex=0.5)
abline(h=0)
abline(v=0)
#
detach(euroemp)
# End of script
