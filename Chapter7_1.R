library(psych)
library(HSAUR2)
library("MVA")

# Read the data 

druguse <- read.csv("druguse.csv", header = T)
life <- read.csv("life.csv", header = T)

## factorial analysis
factanal(life, factors = 3, method ="mle")

sapply(1:3, function(f) 
       factanal(life, factors = f, method ="mle")$PVAL)



library(mvnormtest)
result <- mshapiro.test(t(life))
result
#Sample Adequacy
KMO(cor(life))

cortest.bartlett(cor(life), n = 31) #Bartlett chisquare test

det(cor(life)) #determinant of covraince matrix

scores <- factanal(life, factors = 3, method = "mle",
                                         scores = "regression")$scores

scores
###################################################

cex <- 0.8

plot(scores[,1], scores[,2], type = "n", xlab = "Factor 1", ylab = "Factor 2")
text(scores[,1], scores[,2], abbreviate(rownames(life), 5), cex = cex)

plot(scores[,1], scores[,3], type = "n", xlab = "Factor 1", ylab = "Factor 3")
text(scores[,1], scores[,3], abbreviate(rownames(life), 5), cex = cex)

plot(scores[,2], scores[,3], type = "n", xlab = "Factor 2", ylab = "Factor 3")
text(scores[,2], scores[,3], abbreviate(rownames(life), 5), cex = cex)

 ###################################################

