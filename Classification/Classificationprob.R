#Load dataset

iris_df <- read.csv("iris.csv", sep = ",")
head(iris_df)
str(iris_df)

#preprocess

iris_df <- na.omit(iris_df)
iris_df$species <- as.factor(iris_df$species)

iris_df$sepal_length <- (iris_df$sepal_length - min(iris_df$sepal_length)) /
  (max(iris_df$sepal_length) - min(iris_df$sepal_length))
iris_df$sepal_width <- (iris_df$sepal_width - min(iris_df$sepal_width)) /
  (max(iris_df$sepal_width) - min(iris_df$sepal_width))
iris_df$petal_length <- (iris_df$petal_length - min(iris_df$petal_length)) /
  (max(iris_df$petal_length) - min(iris_df$petal_length))
iris_df$petal_width <- (iris_df$petal_width - min(iris_df$petal_width)) /
  (max(iris_df$petal_width) - min(iris_df$petal_width))

set.seed(123)
rows <- sample(1:nrow(iris_df), 0.7 * nrow(iris_df))
train <- iris_df[rows, ]
test <- iris_df[-rows, ]

#logistic regression like linear reg


#model eva (confusion matrix)

#naive bayes model


#model eva (confusion)

