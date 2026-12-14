
getwd()
df_iris<-read.csv("Lab6/iris.csv",sep=",")
head(df_iris)

barplot(table(df_iris$species))

str(df_iris)

df_iris$species<- as.factor(df_iris$species)


plot(df_iris$species,horiz=TRUE)



barplot(df_iris$sepal_length)




pie(table(df_iris$species))

slices<-table(df_iris$species)
lbls<-c(names(table(df_iris$species)))
pct <- round(slices/sum(slices)*100)
lbls2 <- paste(lbls, " ", pct, "%", sep="")
pie(slices, labels=lbls2, col=rainbow(length(lbls2)),
    main="Pie Chart with Percentages")

par(mfrow=c(1,2))
hist(df_iris$sepal_length)
hist(df_iris$sepal_width)

par(mfrow=c(2,1))
hist(df_iris$petal_length)
hist(df_iris$petal_width)

par(mfrow=c(2,1))
df_iris<-na.omit(df_iris)
x <- df_iris$sepal_length
h<-hist(x, breaks=10,
        col="red",
        xlab="sepal length",
        main="Histogram with normal curve and box")

xfit<-seq(min(x,na.rm=TRUE), max(x,na.rm=TRUE), length=40)
yfit<-dnorm(xfit, mean=mean(x), sd=sd(x))
yfit <- yfit*diff(h$mids[1:2])*length(x)
lines(xfit, yfit, col="blue", lwd=2)
box()

x <- df_iris$sepal_width
h<-hist(x, breaks=10,
        col="red",
        xlab="sepal length",
        main="Histogram with normal curve and box")

xfit<-seq(min(x,na.rm=TRUE), max(x,na.rm=TRUE), length=40)
yfit<-dnorm(xfit, mean=mean(x), sd=sd(x))
yfit <- yfit*diff(h$mids[1:2])*length(x)
lines(xfit, yfit, col="blue", lwd=2)
box()



df_iris<-na.omit(df_iris)
x <- df_iris$sepal_length
hist(x,freq=FALSE,
     breaks=12,
     col="red",
     xlab="Miles Per Gallon",
     main="Histogram, rug plot, density curve")
rug(jitter(x))
lines(density(x), col="blue", lwd=2)

plot(density(df_iris$sepal_length))




d <- density(df_iris$sepal_length)
plot(d, main="Kernel Density of Miles Per Gallon")
polygon(d, col="red", border="blue")
#rug(df_iris$sepal_length, col="brown")

boxplot(df_iris$sepal_length)


boxplot(df_iris$sepal_length ~ df_iris$sepal_width,
        notch=TRUE,
        varwidth=TRUE,
        col="red",
        main="Car Mileage Data",
        xlab="Number of Cylinders",
        ylab="Miles Per Gallon")



credit_taken<-c(12,NA,15)
study_hours<-c(5,6,6)
cgpa<-c(3.5,3.6,NA)
scholarship<-c(NA,"yes","No")
student_df<-data.frame(credit_taken,study_hours,cgpa,scholarship)


# handle missing value, invalid value
# Explotory data Aalysis
# visualization
# univariate visualization--- barplot, histogram,boxplot
# multivariate visualization-- scatterplot
plot(df_iris$sepal_length,df_iris$sepal_width)
# create regression problem
# Linear Regression
y<-df_iris$sepal_length
x_1<-df_iris$sepal_width
x_2<-df_iris$petal_length
model<-lm(y~x_1+x_2)
summary(model)

sepal_width_t<-c(4,3.5)
petal_length_t<-c(4,3.5)
new_data<-data.frame(sepal_width_t,petal_length_t)

# Predict values with a 95% confidence interval
predictions <- predict(model, newdata = new_data, interval = "confidence")
print(predictions)

