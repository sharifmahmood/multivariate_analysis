setwd("~Desktop/MATH3392")

load("heart.Rdata")
names(heart)
pairs(heart)
table(heart$chd)
colors <- ifelse(heart$chd == 0, "red", "cyan")
# Create the pairs plot with coloring
pairs(heart, col = colors, pch = 19)

heart_glm <- glm(chd ~ .,data = heart, family = binomial)
glm_prob <- predict(heart_glm, type = "response")
#glm_class <- ifelse(glm_prob > 0.5,  "CHD", "No_CHD")
glm_class <- ifelse(glm_prob > 0.5, 1, 0)

heartfit$fitted.values
head(cbind(heart, heartfit$fitted.values))
summary(heartfit)

pairs(heart[sapply(heart, is.numeric)])
heart$target <- as.numeric(heart$target)  # example for one column
pairs(heart)

#############
## LDA for heart data
library(MASS)
heart_lda <- lda(chd ~ ., data = heart)
heart_lda
heart_lda$prior
heart_lda$means
heart_lda$scaling
# predictions
# Predict using LDA
lda_pred <- predict(heart_lda)
lda_pred$class
head(lda_pred$posterior)
head(lda_pred$x)

head(lda_pred$posterior[, 1])

# Confusion matrix
table(Actual = heart$chd, Predicted = lda_pred$class)

# Classification accuracy
mean(lda_pred$class == heart$chd)


## Fit QDA model
heart_qda <- qda(chd ~ ., data = heart)
heart_qda
qda_pred <- predict(heart_qda)
# Confusion matrix
table(Actual = heart$chd,
      Predicted = qda_pred$class)

# Classification accuracy
mean(qda_pred$class == heart$chd)

# LDA accuracy
lda_accuracy <- mean(lda_pred$class == heart$chd)

# QDA accuracy
qda_accuracy <- mean(qda_pred$class == heart$chd)

# Logistic regression accuracy
glm_accuracy <- mean(glm_class == heart$chd)

# Comparison
accuracy <- data.frame(
  Method = c("Logistic Regression", "LDA", "QDA"),
  Accuracy = c(glm_accuracy, lda_accuracy, qda_accuracy)
)

accuracy


## Plot
lda_data <- data.frame(
  LD1 = lda_pred$x[, 1],
  CHD = heart$chd
)

plot(heart_lda, col = c("red", "cyan"), main = "Linear Discriminant Analysis")
hist(lda_pred$x[, 1],  col = "lightblue",  main = "LDA Discriminant Scores",
     xlab = "Linear Discriminant Score")


ggplot(lda_data, aes(x = LD1, fill = CHD)) +
  geom_density(alpha = 0.4) +
  labs(
    title = "Distribution of LDA Scores by Heart Disease Status",
    x = "Linear Discriminant 1 (LD1)",
    y = "Density",
    fill = "Heart Disease"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5)
  )


centroids <- aggregate(LD1 ~ CHD, data = lda_data, FUN = mean)

ggplot(lda_data, aes(x = LD1, fill = CHD)) +
  geom_density(alpha = 0.35) +
  geom_vline(data = centroids,
             aes(xintercept = LD1, color = CHD),
             linetype = "dashed",
             linewidth = 1) +
  labs(
    title = "LDA Scores and Group Means",
    x = "Linear Discriminant 1 (LD1)",
    y = "Density",
    fill = "CHD Status",
    color = "Group Mean"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))





### LDA for Fisher Data

library(MASS) # Load the necessary library
library(ggplot2)
library(dplyr)

data(iris) # Use the built-in iris dataset

attach(iris)
pairs(iris[,-5])

pairs(iris[, -5], col = 3:5,pch = 19)
par(xpd = TRUE)
legend("bottomright", legend = levels(iris$Species), col = 3:5, pch = 19)
par(xpd = F)


lda_model <- lda(Species ~ ., data = iris) # Perform LDA
print(lda_model)
lda_pred <- predict(lda_model) # Predict using the LDA model

# View predictions
head(lda_pred$class)      # Predicted class labels
head(lda_pred$posterior)  # Posterior probabilities
head(lda_pred$x)          # LDA linear discriminants

# Add predictions to original dataset (optional)
iris$LDA_Pred <- lda_pred$class

# Confusion matrix
table(Predicted = lda_pred$class, Actual = iris$Species)

lda_data <- data.frame(lda_pred$x, Species = iris$Species)

centroids <- lda_data %>%
  group_by(Species) %>%
  summarize(across(c(LD1, LD2), mean), .groups = "drop")

# Plot with group means
ggplot(lda_data, aes(x = LD1, y = LD2, color = Species)) +
  geom_point(size = 3, alpha = 0.8) +
#  stat_ellipse(type = "norm", linetype = "dashed") +
  geom_point(data = centroids, aes(x = LD1, y = LD2, color = Species),
             shape = 17, size = 4, stroke = 2) +  # triangle symbol for centroids
  geom_text(data = centroids, aes(label = Species),
            color = "black", fontface = "bold", vjust = -1.2) +
  labs(title = "LDA of Iris Dataset with Group Separation and Centroids",
       x = "Linear Discriminant 1 (LD1)",
       y = "Linear Discriminant 2 (LD2)") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

