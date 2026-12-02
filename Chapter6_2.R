library(psych)

setwd(~/Desktop)

## Read Headsize Data First son's head length (mm) vs Second son's head length
read.csv("headsize.csv", header = T)

head_dat <- headsize[, c("head1", "head2")]

#Column means
colMeans(head_dat)

#Covariance Matrix
cov(head_dat)
cor(head_dat)

#Principal component of Head length data set
head_pca <- princomp(x=head_dat, scale = T)
print(summary(head_pca), loadings = T)

attach(head_dat)
#Variance of the two components.
0.693^2*var(head1)+0.721^2*var(head2)+2*0.693*0.721*cov(head1,head2)
0.721^2*var(head1)+0.693^2*var(head2)-2*0.693*0.721*cov(head1,head2)

#Variance of the two components.
s1 <- round(diag(cov(head_pca$scores))[1], 3)
s2 <- round(diag(cov(head_pca$scores))[2], 3)

#Coefficients / loadings
s <- summary(head_pca)
l1 <- round(s$loadings[,1], 2)
l2 <- round(s$loadings[,2], 2)


#plot
a1<-183.84-0.721*185.72/0.693
b1<-0.721/0.693
a2<-183.84-(-0.693*185.72/0.721)
b2<- -0.693/0.721

#plot 1
plot(head_dat, xlab = "First son's head length (mm)",ylab = "Second son's head length")
abline(a1, b1)
abline(a2, b2, lty = 2)


#Components z1
z1 <- 0.693 * (head1 - mean(head1)) + 0.721 * (head2 - mean(head2))

#Components z2
z2 <- -0.721 * (head1 - mean(head1)) + 0.693 * (head2 - mean(head2))

components <- head_pca$scores

#plot 2
xlim <- range(head_pca$scores[,1])
plot(head_pca$scores, xlim = xlim, ylim = xlim)


#Assumptions

#paf.head_dat <- paf(cor(head_dat), eigcrit = 1)
KMO(cor(head_dat))
cortest.bartlett(cor(head_dat), n= 25)


#Number of components
#Using eigenvalue
head_pcacor$sdev^2
?principal

#Using scree-plot
#Method 1
fa.parallel(cor(head_dat), n.obs = 25, fm = "pa", fa = "pc")

#Method 2
head_pcacor <- princomp(covmat = cor(head_dat))
plot(head_pcacor$sdev^2, xlab = "Component number", ylab = "Component Variance", type = "l",
     main = "Scree Plot")

plot(log(head_pcacor$sdev^2), xlab = "Component number", ylab = "Log(Component Variance)",
     type = "l", main = "Log(eigenvalue) diagram")


#--------------------------Olympic data--------------------------------------------
library(HSAUR2)
heptathlon_test <- heptathlon
?heptathlon

#
heptathlon_test$hurdles <- with(heptathlon_test, max(hurdles)-hurdles)
heptathlon_test$run200m <- with(heptathlon_test, max(run200m)-run200m)
heptathlon_test$run800m <- with(heptathlon_test, max(run800m)-run800m)

#Assumptions

score <- which(colnames(heptathlon_test) == "score")
heptathlon_test_cor <- cor(heptathlon_test[,-score])
round(cor(heptathlon_test[,-score]), 2)

plot(heptathlon_test[,-score])
cortest.bartlett(heptathlon_test_cor, n= 25)

KMO(heptathlon_test_cor)


#paf.heptathlon_dat <- paf(heptathlon_test_cor, eigcrit = 1, convcrit=.001)

# Assessment of data 

heptathlon_test <- heptathlon_test[-grep("PNG", rownames(heptathlon_test)),]
score <- which(colnames(heptathlon_test) == "score")
round(cor(heptathlon_test[,-score]), 2)



#Assumptions

heptathlon_test_cor <- cor(heptathlon_test[,-score])
KMO(heptathlon_test_cor)
plot(heptathlon_test[,-score], pch = ".", cex = 1.5)
cortest.bartlett(heptathlon_test_cor, n= 25)

#PCA
op <- options(digits = 2)
heptathlon_test_pca <- prcomp(heptathlon_test[, -score], scale = TRUE)
print(heptathlon_test_pca)
summary(heptathlon_test_pca)

#Number of components
#Using eigenvalue
principal(heptathlon_test_cor, rotate = "none", nfactors = 7)

#Using scree-plot
#Method 1
fa.parallel(heptathlon_test_cor, n.obs = 25, fm = "pa", fa = "pc")

#Method 2
hepta_pcacor <- princomp(covmat = heptathlon_test_cor)
plot(hepta_pcacor$sdev^2, xlab = "Component number", ylab = "Component Variance", type = "l",
     main = "Scree Plot")

plot(log(hepta_pcacor$sdev^2), xlab = "Component number", ylab = "Log(Component Variance)",
     type = "l", main = "Log(eigenvalue) diagram")



a1 <- heptathlon_test_pca$rotation[,1]

center <- heptathlon_test_pca$center

scale <- heptathlon_test_pca$scale

hm <- as.matrix(heptathlon_test[,-score])

drop(scale(hm, center = center, scale = scale) %*% 
            heptathlon_test_pca$rotation[,1])

predict(heptathlon_test_pca)[,1]


cor(heptathlon_test$score, heptathlon_test_pca$x[,1])
plot(heptathlon_test$score, heptathlon_test_pca$x[,1])

#This implies that the first principal component is in good agreement with the
#score assigned to the athletes by official Olympic rules; a scatterplot of the
#official score and the first principal component is given in Figure 3.7. (The
#fact that the correlation is negative is unimportant here because of the arbitrariness
#of the signs of the coeffecients defining the first principal component;
#it is the magnitude of the correlation that is important.)
heptathlon_test_cor <- cor(heptathlon_test[,-score])
prcomp(heptathlon_test[,-score], center = T, scale. = T)
princomp( heptathlon_test[,-score],scores = T, cor = T)$loadings



#Biplot
tmp <- heptathlon_test[,-score]

rownames(tmp) <- abbreviate(gsub(" \\(.*", "", rownames(tmp)))

biplot(prcomp(tmp, scale = TRUE), col = c("black", "darkgray"), xlim =
         c(-0.5, 0.7), cex = 0.7)
pc <- prcomp(heptathlon_test[,-score], center = T, scale. = T)

library(devtools)
install_github("ggbiplot", "vqv")
library(ggbiplot)
g <- ggbiplot(pc,
              obs.scale = 1,
              var.scale = 1,
              ellipse = T,
              circle = T,
              ellipse.prob = 0.68 )
g <- g + scale_color_discrete(name = "")
g <- g + theme(legend.direction = "horizontal",
               legend.position = "top")

sparrows <- read.csv("Desktop/UCA/UCA_Teaching/Fall 2018/Math 3392/Presentation/Chapter 6/R-Code/Bumpus_sparrows.csv")
pc <- prcomp(sparrows[,-1], center = T, scale. = T)

g <- ggbiplot(pc,
              obs.scale = 1,
              var.scale = 1,
              groups = sparrows$Survivorship,
              ellipse = T,
              circle = F,
              ellipse.prob = 0.68)
g <- g + scale_color_discrete(name = "")
g <- g + theme(legend.direction = "horizontal",
               legend.position = "top")
pc


