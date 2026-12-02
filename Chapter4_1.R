strength<-c(655.5, 788.3, 734.3, 721.4, 679.1, 699.4,
            789.2, 772.5, 786.9, 686.1, 732.1, 774.8,
            737.1, 639.0, 696.3, 671.7, 717.2, 727.1,
            535.1, 628.7, 542.4, 559.0, 586.9, 520)
mean(strength)
fac <- gl(4, 6, labels = c("box1", "box2", "box3", "box4"))

mydat<- data.frame(strength, fac)
tapply(strength, fac, mean)
tapply(strength, fac, sd)


fit1 <- lm(strength~fac)

anova(lm(strength~fac))

pf(25.094, 3, 20, lower.tail = F)

boxplot(strength~fac, horizontal = T)


# Multivariate Statistical Methods: A Primer. 4th Edition
# Chapter 4. Tests of significance with multivariate data
#
# Example 4.1 Testing mean values for Bumpus' female sparrows
#
sparrows <- read.csv("Bumpus_sparrows.csv",header=TRUE)

head(sparrows)

var(sparrows[2:6])

agg <- aggregate(sparrows[,2:5], by = list(sparrows[,1]), FUN = mean)
agg

#
# t-tests, one by one. Survivors vs. Non survivors
with(data=sparrows,t.test(Total_length[Survivorship=="S"],
                          Total_length[Survivorship=="NS"],var.equal=TRUE))
with(data=sparrows,t.test(Alar_extent[Survivorship=="S"],
                          Alar_extent[Survivorship=="NS"],var.equal=TRUE))
with(data=sparrows,t.test(L_beak_head[Survivorship=="S"],
                          L_beak_head[Survivorship=="NS"],var.equal=TRUE))
with(data=sparrows,t.test(L_humerous[Survivorship=="S"],
                          L_humerous[Survivorship=="NS"],var.equal=TRUE))
with(data=sparrows,t.test(L_keel_sternum[Survivorship=="S"],
                          L_keel_sternum[Survivorship=="NS"],var.equal=TRUE))
# Hotelling's T2 test. Comparing multivariate means 
# between survivor and non-survivor sparrows
# Uses libraries "Hotelling"
# Before running library(Hotelling) make sure you have installed the package
library(Hotelling)  
#  Hotelling's test is generated through a formula. The result is a list
t2testsparr <- hotelling.test(Total_length + Alar_extent + L_beak_head + 
                              L_humerous + L_keel_sternum ~ Survivorship, data=sparrows)
#  T2 statistic is located in the first element of the list "stat" 
cat("T2 statistic =",t2testsparr$stat[[1]],"\n")
# Output of the function hotelling.test is given
t2testsparr
detach(sparrows)
#
# End of the script
