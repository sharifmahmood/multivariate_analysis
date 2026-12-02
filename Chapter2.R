
# Lec 2 -------------------------------------------------------------------

nutrition <- read.csv("nutrient.csv", header = T)
head(nutrition)

nutrition_sub <- nutrition[,c(2,3,4,5,6)]
names(nutrition_sub)

sapply(nutrition_sub, mean)
sapply(nutrition_sub, sd)
cov(nutrition_sub)
cor(nutrition_sub)

# ---------------

zero = matrix(c(0,0,0,0,0,0,0,0,0), ncol = 3, nrow =3)

zero

diag(3) *5

X = matrix(c(2,4,7, 3,5,8,1,6,9), ncol=3)
X
# Load the psych library
library(psych)

tr(X)

A = matrix(c(5,7,6,8), ncol=2)
B = matrix(c(1,3,2,4), ncol=2)
A+B

A-B

det(A)
# ------ inverse
A = matrix(c(2,3,1,4), ncol=2)
solve(A)
det(A)


## Eigen values & Eigen vectors

A = matrix(c(4,1,2,3), ncol=2)
eig = eigen(A)
eig$values
eig$vectors

## Transpose
A
t(t(A))

## Column means
X <- matrix(c(2, 3, 5, 7, 11, 1, 4, 6, 8, 10, 9, 6, 3, 5,2), 
            ncol = 3)

Y = matrix(1:12, nrow=3)

X %*%Y

dim(X)
colMeans(X)
cov(X)
cor(X)

# Lec 3 -------------------------------------------------------------------


sparrow <-  read.csv("Bumpus_sparrows.csv", header = T)
head(sparrow)
dim(sparrow)

X = sparrow[,2:6]
sapply(X, mean)
cov(X)


a = matrix(c(2,1), ncol=1)
mu = matrix(c(2,3),ncol = 1)
sigma = matrix(c(2,3,3,5),ncol=2)

# Y = 2X_1 + X_2

mu_Y = t(a)%*%mu
mu_Y

var_Y = t(a) %*% sigma %*% a
var_Y
