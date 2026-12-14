getwd()
df_iris<-read.csv("Lab/",sep=",")
head(df_iris)



barplot(table(df_iris$species))

str(df_iris)

df_iris$species<- as.factor(df_iris$species)

plot (df_iris$species,horiz=TRUE)

barplot(df_iris$sepal_length)

pie(table(df_iris$species))

slices<-table(df_iris$species)

pct <- round(slices/sum(slices)*100)
lbls2 <- paste(lbls," ",pct, "%", sep="")
pie(slices, labels=lbls2, col=rainbow(length(lbls2)),main="piechart with percentage")

par(mfrow=c(2,2))
hist(df_iris$sepal_length)
hist(df_iris$sepal_width)

par(mfrow=c(1,2))
hist(df_iris$sepal_length)
hist(df_iris$sepal_width)

par(mfrow=c(2,1))
hist(df_iris$sepal_length)
hist(df_iris$sepal_width)

min(df_iris$sepal_length)


df_iris<-na.omit(df_iris)

x<-df_iris$sepal_length
h<-hist(x,
        breaks=12,
        col="red",
        xlab="sepal length",
        main="Histogram dfdffd")

xfit<-seq(min(x,na.rm = TRUE),max(x,na.rm = TRUE),length=40)
yfit<-dnorm((xfit, mean=mean(x), sd=sd(x))
yfit<-yfit*diff(h$mids[1:2])*length(x)  
lines(xfit,yfit,col="blue", lwd=2)
box()


df_iris<-na.omit(df_iris)






boxplot(df_iris$sepal_length)

boxplot(sepal_length ~ pet, data=df_iris,
        notch=TRUE,
        varwidth=TRUE,
        col="red",
        main="Car",
        )