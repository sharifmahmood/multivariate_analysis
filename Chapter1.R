
# Lec1 --------------------------------------------------------------------

sparrow <-  read.csv("Bumpus_sparrows.csv", header = T)

sparrow_survived = sparrow [1:21,]
sparrow_nonsurvived = sparrow [22:49,]

sparrow_survived


sapply(sparrow_survived[2:6], mean)
sapply(sparrow_nonsurvived[2:6], mean)

