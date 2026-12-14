#Load dataset

iris_df <- read.csv("iris.csv", sep = ",")
head(iris_df)
str(iris_df)

#preprocess

iris_df <- na.omit(iris_df)
iris_df$species <- as.factor(iris_df$species)

set.seed(123)
rows <- sample(1:nrow(iris_df), 0.7 * nrow(iris_df))
train <- iris_df[rows, ]
test <- iris_df[-rows, ]

#logistic regression like linear reg

install.packages("nnet")
library(nnet)

log_model <- multinom(species ~ ., data = train)

summary(log_model)

predictions <- predict(log_model, newdata = test)

# Model eva - Confusion matrix
conf_matrix <- table(Predicted = predictions, Actual = test$species)
print(conf_matrix)

accuracy <- mean(predictions == test$species)
cat("Accuracy:", round(accuracy * 100, 2), "%\n")


#naive bayes model

install.packages("e1071")
library(e1071)

install.packages("naivebayes")
library(naivebayes)

nb_model <- naive_bayes(species ~ ., data = train)

print(nb_model)

nb_predictions <- predict(nb_model, newdata = test)

#model eva (confusion)

nb_conf_matrix <- table(Predicted = nb_predictions, Actual = test$species)
print(nb_conf_matrix)

nb_accuracy <- mean(nb_predictions == test$species)
cat("Naive Bayes Accuracy:", round(nb_accuracy * 100, 2), "%\n")

#ANN

install.packages("neuralnet")

library(neuralnet)

ann <- neuralnet(species ~ ., data = train, hidden = c(5, 3), act.fct = "logistic", linear.output = FALSE)
plot(ann)

pred <- predict(ann, test)
ann_pred <- levels(train$species)[max.col(pred)]

#Model eva - Confusion Matrix
table(Predicted = ann_pred, Actual = test$species)
mean(ann_pred == test$species) * 100

ann_accuracy <- mean(ann_pred == test$species)

results <- data.frame(
  Model = c("Logistic Regression", "Naive Bayes", "ANN"),
  Accuracy_Percent = round(c(accuracy, nb_accuracy, ann_accuracy) * 100, 2)
)

results <- results[order(-results$Accuracy_Percent), ]
print(results)

