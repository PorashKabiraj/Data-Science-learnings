#Missing values
#Data types and  Conversion
#Transformation
### min max normalization

# Load iris data set

iris_df<-read.csv("Lab5/iris.csv",sep=",")

op <- par(mfrow = c(2, 2))
hist(iris_df$sepal_length,main = "sepal length",xlab = "sepal length")
hist(iris_df$sepal_width)
hist(iris_df$petal_length)
hist(iris_df$petal_width)
par(op)


plot(iris_df$sepal_length,iris_df$sepal_width)


pairs(~sepal_length + sepal_width + petal_length + petal_width, data = iris_df,
      main = "Scatterplot Matrix")

str(iris_df)
summary(iris_df)
#Missing values
colSums(is.na(iris_df))
iris_df$sepal_length[is.na(iris_df$sepal_length)]<-mean(iris_df$sepal_length,
                                                        na.rm = TRUE)
colSums(is.na(iris_df))


iris_df$sepal_length<-(iris_df$sepal_length-min(iris_df$sepal_length))/
  (max(iris_df$sepal_length)-min(iris_df$sepal_length))
