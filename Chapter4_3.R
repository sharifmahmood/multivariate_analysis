# Multivariate Statistical Methods: A Primer. 4th Edition
# Chapter 4. Tests of significance with multivariate data
#
# Example 4.3 Comparison of samples of Egyptian skulls
#
skulls <- read.csv("Egyptian skulls.csv",header=TRUE)
#
# One-way ANOVA tests: comparing univariate means
skulls.aovMB <- aov(Maximum.breadth ~ Period, data=skulls)
summary(skulls.aovMB)
skulls.aovBH <- aov(Basibregmatic.height ~ Period, data=skulls)
summary(skulls.aovBH)
skulls.aovBL <- aov(Basialveolar.length ~ Period, data=skulls)
summary(skulls.aovBL)
skulls.aovNH <- aov(Nasal.height ~ Period, data=skulls)
summary(skulls.aovNH) 
#
# Comparing multivariate means (One-way MANOVA)
skulls.mnv <- manova(as.matrix(skulls[,-1])~ Period, data=skulls)
# F-tests after the One-way MANOVA
summary.manova(skulls.mnv) # Pillai's trace statistic is the default in R
summary.manova(skulls.mnv,test="Wilks")
summary.manova(skulls.mnv,test="Hotelling-Lawley")
summary.manova(skulls.mnv,test="Roy")
#
# Box's M test applied to the Egyptian skulls data
# Using function boxM from package biotools
# This function produces a Box's M test based on a chi-square statistic
# Before running library(biotools) make sure you have installed the package
library(biotools)

# Extract grouping variable and response variables
groups <- as.factor(skulls[, 1])  # Ensure groups are treated as factors
vars <- skulls[, -1]              # Extract dependent variables

# Perform Box's M test
chitest.boxM <- boxM(vars, groups)

# Get sample size and number of groups
n <- nrow(skulls)     
m <- nlevels(groups)  
p <- ncol(skulls) - 1  

# Initialize variables
logM <- 0
ni <- numeric(m)  # Proper initialization

# Compute logM
for (i in 1:m) {
  group_label <- levels(groups)[i]  # Get actual group label
  ni[i] <- sum(groups == group_label)  # Count occurrences of this group
  
  if (!is.na(chitest.boxM$logDet[i])) {  # Ensure logDet exists
    logM <- logM + ((ni[i] - 1) / 2) * chitest.boxM$logDet[i]
  } else {
    stop(paste("Missing logDet for group", group_label))
  }
}

# Check if pooled determinant is valid
pooled_det <- det(chitest.boxM$pooled)
if (pooled_det <= 0) stop("Pooled covariance matrix is singular or has a zero determinant.")

logM <- logM - ((n - m) / 2) * log(pooled_det)

# Compute Box's M statistic
BoxM.stat <- exp(logM)
names(BoxM.stat) <- "Box's M"

c1 <- (2*p^2 + 3*p - 1)*(sum(1/(ni-1))-(1/(n-m)))/(6*(p+1)*(m-1))
c2 <- (p-1)*(p+2)*(sum(1/(ni-1)^2)-(1/(n-m)^2))/(6*(m-1))
v1 <- p*(p+1)*(m-1)/2
v2 <- (v1+2)/(c2-c1^2)
b <-  (1 - c1 - v1/v2)/v1
b
b1 <- (1 - c1 - 2/v2)/v2
F.BoxM <- ifelse(c2 > c1^2, -2*b*logM, (-2*b1*v2*logM)/(v1+2*b1*v1*logM))
F.BoxM
Pvalue <- pf(F.BoxM, v1, v2, lower=FALSE)
Pvalue
# End of the script

